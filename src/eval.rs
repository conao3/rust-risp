use crate::types::*;
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

const MAX_EVAL_DEPTH: usize = 128;

pub fn eval_if_args(arg_forms: &[RispExp], env: &mut RispEnv) -> Result<RispExp, RispErr> {
    eval_if_at(arg_forms, env, 0)
}

fn eval_if_at(arg_forms: &[RispExp], env: &mut RispEnv, depth: usize) -> Result<RispExp, RispErr> {
    match arg_forms {
        [condition, consequent, alternative] => {
            let branch = if bool::from(eval_at(condition, env, depth)?) {
                consequent
            } else {
                alternative
            };
            eval_at(branch, env, depth)
        }
        _ => Err(arity_error("if", 3, arg_forms.len())),
    }
}

pub fn eval_set_args(arg_forms: &[RispExp], env: &mut RispEnv) -> Result<RispExp, RispErr> {
    eval_set_at(arg_forms, env, 0)
}

fn eval_set_at(arg_forms: &[RispExp], env: &mut RispEnv, depth: usize) -> Result<RispExp, RispErr> {
    match arg_forms {
        [RispExp::Symbol(symbol), value] => {
            let value = eval_at(value, env, depth)?;
            env.define(symbol.clone(), value.clone());
            Ok(value)
        }
        [_, _] => Err(RispErr::Reason("set: expected a symbol".to_string())),
        _ => Err(arity_error("set", 2, arg_forms.len())),
    }
}

pub fn eval_lambda_args(arg_forms: &[RispExp], env: &mut RispEnv) -> Result<RispExp, RispErr> {
    match arg_forms {
        [params, body] => {
            symbol_names(params)?;
            Ok(RispExp::Lambda(RispLambda {
                params_exp: Rc::new(params.clone()),
                body_exp: Rc::new(body.clone()),
                scope: env.capture(),
            }))
        }
        _ => Err(arity_error("lambda", 2, arg_forms.len())),
    }
}

pub fn eval_forms(arg_forms: &[RispExp], env: &mut RispEnv) -> Result<Vec<RispExp>, RispErr> {
    eval_forms_at(arg_forms, env, 0)
}

fn eval_forms_at(
    arg_forms: &[RispExp],
    env: &mut RispEnv,
    depth: usize,
) -> Result<Vec<RispExp>, RispErr> {
    arg_forms
        .iter()
        .map(|form| eval_at(form, env, depth))
        .collect()
}

pub fn env_get(key: &str, env: &RispEnv) -> Option<RispExp> {
    env.lookup(key)
}

pub fn parse_list_of_symbol_strings(form: Rc<RispExp>) -> Result<Vec<String>, RispErr> {
    Ok(symbol_names(&form)?
        .into_iter()
        .map(str::to_owned)
        .collect())
}

fn symbol_names(form: &RispExp) -> Result<Vec<&str>, RispErr> {
    let params = match form {
        RispExp::List(params) => params,
        _ => {
            return Err(RispErr::Reason(
                "lambda: expected a parameter list".to_string(),
            ))
        }
    };
    let mut seen = HashSet::new();
    params
        .iter()
        .map(|param| {
            let symbol = match param {
                RispExp::Symbol(symbol) => symbol.as_str(),
                _ => {
                    return Err(RispErr::Reason(
                        "lambda: expected symbols in the parameter list".to_string(),
                    ))
                }
            };
            if !seen.insert(symbol) {
                return Err(RispErr::Reason(format!(
                    "lambda: duplicate parameter '{}'",
                    symbol
                )));
            }
            Ok(symbol)
        })
        .collect()
}

pub fn env_for_lambda(
    params: Rc<RispExp>,
    arg_forms: &[RispExp],
    outer_env: &mut RispEnv,
) -> Result<RispEnv, RispErr> {
    let bindings = bind_arguments(&params, arg_forms, outer_env, 0)?;
    Ok(outer_env.child(bindings, outer_env.scope()))
}

fn bind_arguments(
    params: &RispExp,
    arg_forms: &[RispExp],
    caller: &mut RispEnv,
    depth: usize,
) -> Result<HashMap<String, RispExp>, RispErr> {
    let names = symbol_names(params)?;
    if names.len() != arg_forms.len() {
        return Err(arity_error("lambda", names.len(), arg_forms.len()));
    }
    let values = eval_forms_at(arg_forms, caller, depth)?;
    Ok(names.into_iter().map(str::to_owned).zip(values).collect())
}

pub fn eval(exp: &RispExp, env: &mut RispEnv) -> Result<RispExp, RispErr> {
    eval_at(exp, env, 0)
}

fn eval_at(exp: &RispExp, env: &mut RispEnv, depth: usize) -> Result<RispExp, RispErr> {
    if depth > MAX_EVAL_DEPTH {
        return Err(RispErr::Reason(
            "evaluation nesting limit exceeded".to_string(),
        ));
    }
    let next = depth + 1;

    match exp {
        RispExp::Symbol(symbol) => env_get(symbol, env)
            .ok_or_else(|| RispErr::Reason(format!("unbound symbol '{}'", symbol))),
        RispExp::Bool(_) | RispExp::Number(_) | RispExp::Func(_) | RispExp::Lambda(_) => {
            Ok(exp.clone())
        }
        RispExp::List(forms) => {
            let (operator, args) = forms
                .split_first()
                .ok_or_else(|| RispErr::Reason("expected a non-empty call".to_string()))?;
            match operator {
                RispExp::Symbol(name) if name == "if" => eval_if_at(args, env, next),
                RispExp::Symbol(name) if name == "set" => eval_set_at(args, env, next),
                RispExp::Symbol(name) if name == "lambda" => eval_lambda_args(args, env),
                RispExp::Symbol(name) if name == "quote" => match args {
                    [form] => Ok(form.clone()),
                    _ => Err(arity_error("quote", 1, args.len())),
                },
                _ => match eval_at(operator, env, next)? {
                    RispExp::Func(function) => function(&eval_forms_at(args, env, next)?),
                    RispExp::Lambda(lambda) => {
                        let scope = lambda.scope.upgrade().ok_or_else(|| {
                            RispErr::Reason(
                                "lambda's defining environment is no longer available".to_string(),
                            )
                        })?;
                        let bindings = bind_arguments(&lambda.params_exp, args, env, next)?;
                        eval_at(&lambda.body_exp, &mut env.child(bindings, scope), next)
                    }
                    _ => Err(RispErr::Reason("invalid function".to_string())),
                },
            }
        }
    }
}

fn arity_error(form: &str, expected: usize, actual: usize) -> RispErr {
    RispErr::Reason(format!(
        "{}: expected {} arguments, got {}",
        form, expected, actual
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{env::default_env, parser::read};

    fn run(env: &mut RispEnv, source: &str) -> Result<String, RispErr> {
        eval(&read(source.to_string())?, env).map(|value| value.to_string())
    }

    #[test]
    fn lambdas_use_definition_scope_but_evaluate_arguments_in_the_caller() {
        let mut env = default_env();
        run(&mut env, "(set x 10)").unwrap();
        run(&mut env, "(set add-x (lambda (y) (+ x y)))").unwrap();
        assert_eq!(run(&mut env, "((lambda (x) (add-x x)) 5)").unwrap(), "15");
        run(&mut env, "(set x 20)").unwrap();
        assert_eq!(run(&mut env, "(add-x 5)").unwrap(), "25");
    }

    #[test]
    fn escaping_closures_keep_separate_lexical_frames() {
        let mut env = default_env();
        run(
            &mut env,
            "(set make-adder (lambda (a) (lambda (b) (+ a b))))",
        )
        .unwrap();
        run(&mut env, "(set add-two (make-adder 2))").unwrap();
        run(&mut env, "(set add-seven (make-adder 7))").unwrap();
        assert_eq!(
            run(&mut env, "(list (add-two 4) (add-seven 4))").unwrap(),
            "(6 11)"
        );
        assert!(run(&mut env, "a").is_err());
    }

    #[test]
    fn local_set_shadows_outer_bindings_and_updates_captured_locals() {
        let mut env = default_env();
        run(&mut env, "(set x 9)").unwrap();
        let source = "((lambda (x) (list (set f (lambda () x)) (set x 2) (f))) 1)";
        assert_eq!(run(&mut env, source).unwrap(), "(Lambda {} 2 2)");
        assert_eq!(run(&mut env, "x").unwrap(), "9");
    }

    #[test]
    fn recursive_bindings_do_not_keep_the_session_alive() {
        let scope = {
            let mut env = default_env();
            let value = eval(
                &read("((lambda () (set loop (lambda () (loop)))))".to_string()).unwrap(),
                &mut env,
            )
            .unwrap();
            match value {
                RispExp::Lambda(lambda) => {
                    assert!(lambda.scope.upgrade().is_some());
                    lambda.scope
                }
                _ => panic!("expected a closure"),
            }
        };
        assert!(scope.upgrade().is_none());
    }

    #[test]
    fn supports_global_and_local_recursion_but_bounds_evaluation_depth() {
        let mut env = default_env();
        let body = "(lambda (n) (if (= n 0) 1 (* n (factorial (- n 1)))))";
        assert_eq!(
            run(
                &mut env,
                &format!("((lambda () ((set factorial {}) 5)))", body)
            )
            .unwrap(),
            "120"
        );
        run(&mut env, &format!("(set factorial {})", body)).unwrap();
        assert_eq!(run(&mut env, "(factorial 5)").unwrap(), "120");
        run(&mut env, "(set forever (lambda () (forever)))").unwrap();
        assert_eq!(
            run(&mut env, "(forever)").unwrap_err().to_string(),
            "evaluation nesting limit exceeded"
        );
        assert_eq!(run(&mut env, "(+ 2 3)").unwrap(), "5");
    }

    #[test]
    fn validates_parameters_and_arity_before_evaluating_arguments() {
        let mut env = default_env();
        for (source, message) in [
            ("(lambda 1 2)", "lambda: expected a parameter list"),
            (
                "(lambda (1) 2)",
                "lambda: expected symbols in the parameter list",
            ),
            ("(lambda (a a) a)", "lambda: duplicate parameter 'a'"),
            (
                "((lambda () 1) (set x 5))",
                "lambda: expected 0 arguments, got 1",
            ),
            ("(set 8 2)", "set: expected a symbol"),
            ("(if true 1)", "if: expected 3 arguments, got 2"),
            ("(1 2)", "invalid function"),
            ("()", "expected a non-empty call"),
        ] {
            assert_eq!(run(&mut env, source).unwrap_err().to_string(), message);
        }
        assert!(run(&mut env, "x").is_err());
    }

    #[test]
    fn quote_and_conditionals_do_not_evaluate_unused_forms() {
        let mut env = default_env();
        assert_eq!(
            run(&mut env, "'(missing (set x 3))").unwrap(),
            "(missing (set x 3))"
        );
        assert_eq!(run(&mut env, "(quote missing)").unwrap(), "missing");
        assert_eq!(run(&mut env, "(if '() missing 42)").unwrap(), "42");
        assert_eq!(run(&mut env, "(if true 17 (set x 5))").unwrap(), "17");
        assert_eq!(
            run(&mut env, "(quote)").unwrap_err().to_string(),
            "quote: expected 1 arguments, got 0"
        );
        assert!(run(&mut env, "x").is_err());
    }
}
