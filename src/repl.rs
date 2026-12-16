use crate::eval;
use crate::types::*;

pub fn repl_eval(
    read_res: Result<RispExp, RispErr>,
    env: &mut RispEnv,
) -> Result<RispExp, RispErr> {
    eval::eval(&read_res?, env)
}

pub fn repl_print(eval_res: Result<RispExp, RispErr>) {
    match eval_res {
        Ok(res) => println!(";;=> {}", res),
        Err(error) => println!(";;[ERROR]=> {}", error),
    }
}
