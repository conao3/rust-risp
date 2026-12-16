use crate::types::*;
use std::collections::HashMap;

pub fn default_env() -> RispEnv {
    macro_rules! basic_op {
        ($op:expr) => {
            |args: &[RispExp]| -> Result<RispExp, RispErr> {
                let numbers = parse_list_of_floats(args)?;
                let (first, rest) = split_numbers(&numbers)?;
                Ok(RispExp::Number(rest.iter().fold(*first, $op)))
            }
        };
    }
    macro_rules! pred {
        ($test:expr) => {
            |args: &[RispExp]| -> Result<RispExp, RispErr> {
                let numbers = parse_list_of_floats(args)?;
                Ok(RispExp::Bool(numbers.windows(2).all(|w| $test(w[0], w[1]))))
            }
        };
    }

    let mut data = HashMap::new();

    data.insert("+".to_string(), RispExp::Func(basic_op!(|acc, a| acc + a)));
    data.insert("-".to_string(), RispExp::Func(basic_op!(|acc, a| acc - a)));
    data.insert("*".to_string(), RispExp::Func(basic_op!(|acc, a| acc * a)));
    data.insert("/".to_string(), RispExp::Func(divide));
    data.insert(">".to_string(), RispExp::Func(pred!(|a, b| a > b)));
    data.insert("<".to_string(), RispExp::Func(pred!(|a, b| a < b)));
    data.insert(">=".to_string(), RispExp::Func(pred!(|a, b| a >= b)));
    data.insert("<=".to_string(), RispExp::Func(pred!(|a, b| a <= b)));
    data.insert(
        "=".to_string(),
        RispExp::Func(pred!(
            |a: f64, b: f64| a == b || (a - b).abs() < f64::EPSILON
        )),
    );
    data.insert(
        "list".to_string(),
        RispExp::Func(|args| Ok(RispExp::list(args))),
    );

    RispEnv::new(data)
}

fn split_numbers(numbers: &[f64]) -> Result<(&f64, &[f64]), RispErr> {
    numbers
        .split_first()
        .ok_or_else(|| RispErr::Reason("expected at least one number".to_string()))
}

fn divide(args: &[RispExp]) -> Result<RispExp, RispErr> {
    let numbers = parse_list_of_floats(args)?;
    let (first, rest) = split_numbers(&numbers)?;
    if rest.contains(&0.0) {
        return Err(RispErr::Reason("division by zero".to_string()));
    }
    Ok(RispExp::Number(rest.iter().fold(*first, |acc, n| acc / n)))
}

pub fn parse_list_of_floats(args: &[RispExp]) -> Result<Vec<f64>, RispErr> {
    args.iter()
        .map(|exp| match exp {
            RispExp::Number(value) => Ok(*value),
            _ => Err(RispErr::Reason("expected a number".to_string())),
        })
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{eval::eval, parser::read};

    fn run(source: &str) -> Result<String, RispErr> {
        eval(&read(source.to_string())?, &mut default_env()).map(|value| value.to_string())
    }

    #[test]
    fn arithmetic_folds_left_and_comparisons_check_every_pair() {
        for (source, result) in [
            ("(+ 1 2 3)", "6"),
            ("(- 10 3 2)", "5"),
            ("(* 2 3 4)", "24"),
            ("(/ 24 3 2)", "4"),
            ("(/ 7)", "7"),
            ("(> 3 2 1)", "true"),
            ("(< 1 2 2)", "false"),
            ("(>= 3 3 1)", "true"),
            ("(<= 1 3 2)", "false"),
            ("(= 1 1 2)", "false"),
        ] {
            assert_eq!(run(source).unwrap(), result, "{}", source);
        }
    }

    #[test]
    fn rejects_bad_numeric_arguments_without_panicking() {
        for (source, error) in [
            ("(+)", "expected at least one number"),
            ("(/ 12 2 0)", "division by zero"),
            ("(/ 12 -0.0)", "division by zero"),
            ("(+ 1 false)", "expected a number"),
            ("(< 1 '(2))", "expected a number"),
        ] {
            assert_eq!(run(source).unwrap_err().to_string(), error, "{}", source);
        }
    }

    #[test]
    fn list_constructor_accepts_values_and_an_empty_list() {
        assert_eq!(run("(list)").unwrap(), "()");
        assert_eq!(run("(list (+ 1 2) 'x false)").unwrap(), "(3 x false)");
    }
}
