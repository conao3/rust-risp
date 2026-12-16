use crate::types::*;

const MAX_PARSE_DEPTH: usize = 128;

pub fn tokenize(expr: String) -> Vec<String> {
    tokenize_text(&expr)
}

fn tokenize_text(expr: &str) -> Vec<String> {
    let mut tokens = Vec::new();
    for line in expr.lines() {
        let code = line.split(';').next().unwrap_or_default();
        let mut atom = String::new();
        for ch in code.chars() {
            if matches!(ch, '(' | ')' | '\'') || ch.is_whitespace() {
                if !atom.is_empty() {
                    tokens.push(std::mem::take(&mut atom));
                }
                if !ch.is_whitespace() {
                    tokens.push(ch.to_string());
                }
            } else {
                atom.push(ch);
            }
        }
        if !atom.is_empty() {
            tokens.push(atom);
        }
    }
    tokens
}

pub fn parse1(tokens: &[String]) -> Result<(RispExp, &[String]), RispErr> {
    parse_at(tokens, 0)
}

fn parse_at(tokens: &[String], depth: usize) -> Result<(RispExp, &[String]), RispErr> {
    if depth > MAX_PARSE_DEPTH {
        return Err(RispErr::Reason("reader nesting limit exceeded".to_string()));
    }
    let (token, rest) = tokens
        .split_first()
        .ok_or_else(|| RispErr::Incomplete("expected an expression".to_string()))?;

    match token.as_str() {
        "(" => {
            let mut forms = Vec::new();
            let mut remaining = rest;
            loop {
                match remaining.first().map(String::as_str) {
                    Some(")") => return Ok((RispExp::list(forms), &remaining[1..])),
                    None => return Err(RispErr::Incomplete("missing ')'".to_string())),
                    _ => {
                        let (form, tail) = parse_at(remaining, depth + 1)?;
                        forms.push(form);
                        remaining = tail;
                    }
                }
            }
        }
        ")" => Err(RispErr::Reason("unexpected ')'".to_string())),
        "'" => {
            let (form, tail) = parse_at(rest, depth + 1)?;
            Ok((RispExp::list([RispExp::symbol("quote"), form]), tail))
        }
        "true" => Ok((RispExp::Bool(true), rest)),
        "false" => Ok((RispExp::Bool(false), rest)),
        _ => Ok((
            token
                .parse::<f64>()
                .map_or_else(|_| RispExp::symbol(token.clone()), RispExp::Number),
            rest,
        )),
    }
}

/// Read exactly one expression, rejecting any remaining tokens.
pub fn parse(tokens: Vec<String>) -> Result<RispExp, RispErr> {
    let (exp, rest) = parse1(&tokens)?;
    if !rest.is_empty() {
        return Err(RispErr::Reason(format!(
            "Unconsumed token remains: {}",
            rest.join(", ")
        )));
    }
    Ok(exp)
}

pub fn read(expr: String) -> Result<RispExp, RispErr> {
    parse(tokenize(expr))
}

/// Read every expression in a submission. Blank and comment-only input is empty.
pub fn read_all(expr: &str) -> Result<Vec<RispExp>, RispErr> {
    let tokens = tokenize_text(expr);
    let mut rest = tokens.as_slice();
    let mut values = Vec::new();
    while !rest.is_empty() {
        let (value, remaining) = parse1(rest)?;
        values.push(value);
        rest = remaining;
    }
    Ok(values)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn tokenizes_delimiters_unicode_and_comments() {
        assert_eq!(
            tokenize("('λ\u{2003}-1) ; ignore (\n(+ 10 5)".to_string()),
            ["(", "'", "λ", "-1", ")", "(", "+", "10", "5", ")"]
        );
    }

    #[test]
    fn reads_atoms_and_nested_forms() {
        assert!(matches!(
            read("false".to_string()),
            Ok(RispExp::Bool(false))
        ));
        assert!(matches!(read("-1.25e2".to_string()), Ok(RispExp::Number(n)) if n == -125.0));
        let value = read("(if (< 1 2) (+ 10 5) 1)".to_string()).unwrap();
        assert_eq!(value.to_string(), "(if (< 1 2) (+ 10 5) 1)");
        assert_eq!(read("()".to_string()).unwrap().to_string(), "()");
    }

    #[test]
    fn quote_desugars_to_a_form() {
        assert_eq!(read("'x".to_string()).unwrap().to_string(), "(quote x)");
        assert_eq!(
            read("''(1 2)".to_string()).unwrap().to_string(),
            "(quote (quote (1 2)))"
        );
    }

    #[test]
    fn distinguishes_incomplete_invalid_and_trailing_input() {
        for source in ["", "(+ 1", "'", "(a '"] {
            assert!(
                matches!(read(source.to_string()), Err(RispErr::Incomplete(_))),
                "expected incomplete input: {}",
                source
            );
        }
        for source in [")", "(')", "(+ 10 5) 3"] {
            assert!(
                matches!(read(source.to_string()), Err(RispErr::Reason(_))),
                "expected invalid input: {}",
                source
            );
        }
    }

    #[test]
    fn reads_all_forms_before_returning() {
        assert!(read_all("  ; no forms").unwrap().is_empty());
        let values = read_all("1 ; ignore rest\ntrue (x)").unwrap();
        assert_eq!(values.len(), 3);
        assert_eq!(
            values.iter().map(ToString::to_string).collect::<Vec<_>>(),
            ["1", "true", "(x)"]
        );
        assert!(matches!(read_all("1 ("), Err(RispErr::Incomplete(_))));
        assert!(matches!(read_all("1 )"), Err(RispErr::Reason(_))));
    }

    #[test]
    fn rejects_excessive_nesting() {
        let source = "'".repeat(MAX_PARSE_DEPTH + 1) + "x";
        assert_eq!(
            read(source).unwrap_err().to_string(),
            "reader nesting limit exceeded"
        );
    }
}
