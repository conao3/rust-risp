use risp::env::default_env;
use risp::parser::read_all;
use risp::repl::{repl_eval, repl_print};
use risp::types::RispErr;
use rustyline::{error::ReadlineError, DefaultEditor};
use std::io::{self, IsTerminal};
use std::process::ExitCode;

const HISTORY_PATH: &str = "history.txt";

fn run() -> Result<(), ReadlineError> {
    let interactive = io::stdin().is_terminal() && io::stdout().is_terminal();
    let mut editor = DefaultEditor::new()?;
    if interactive {
        if let Err(error) = editor.load_history(HISTORY_PATH) {
            if !matches!(&error, ReadlineError::Io(io_error) if io_error.kind() == io::ErrorKind::NotFound)
            {
                eprintln!("risp: couldn't load history: {}", error);
            }
        }
    }

    let mut env = default_env();
    let mut pending = String::new();
    loop {
        let prompt = if !interactive {
            ""
        } else if pending.is_empty() {
            "risp> "
        } else {
            "....> "
        };
        match editor.readline(prompt) {
            Ok(line) => {
                pending.push_str(&line);
                pending.push('\n');
                let result = read_all(&pending);
                if matches!(result, Err(RispErr::Incomplete(_))) {
                    continue;
                }

                if interactive && !matches!(&result, Ok(forms) if forms.is_empty()) {
                    if let Err(error) = editor.add_history_entry(pending.trim_end()) {
                        eprintln!("risp: couldn't add history: {}", error);
                    }
                }
                pending.clear();

                match result {
                    Ok(forms) => {
                        for form in forms {
                            repl_print(repl_eval(Ok(form), &mut env));
                        }
                    }
                    Err(error) => repl_print(Err(error)),
                }
            }
            Err(ReadlineError::Interrupted) => pending.clear(),
            Err(ReadlineError::Eof) => {
                if let Err(error) = read_all(&pending) {
                    repl_print(Err(error));
                }
                break;
            }
            Err(error) => return Err(error),
        }
    }

    if interactive {
        if let Err(error) = editor.save_history(HISTORY_PATH) {
            eprintln!("risp: couldn't save history: {}", error);
        }
    }
    Ok(())
}

fn main() -> ExitCode {
    if let Err(error) = run() {
        eprintln!("risp: {}", error);
        ExitCode::FAILURE
    } else {
        ExitCode::SUCCESS
    }
}
