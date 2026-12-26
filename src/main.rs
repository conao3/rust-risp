use risp::env::default_env;
use risp::parser::read_all;
use risp::repl::{repl_eval, repl_print};
use risp::types::RispErr;
use rustyline::{error::ReadlineError, DefaultEditor};
use std::io::{self, IsTerminal};
use std::process::ExitCode;

const HISTORY_PATH: &str = "history.txt";
// Must not exceed the reader's nesting limit, so depth errors are still reported at once.
const MAX_DEFERRED_DEPTH: usize = 128;

/// Track open lists across `text`, or return `None` when only the reader can
/// tell whether the submission is incomplete.
fn track_open_lists(open: Option<usize>, text: &str) -> Option<usize> {
    let mut open = open?;
    // A bracketed paste can hold several physical lines, each with its own comment.
    for line in text.lines() {
        for ch in line.split(';').next().unwrap_or_default().chars() {
            match ch {
                '(' if open < MAX_DEFERRED_DEPTH => open += 1,
                ')' => open = open.checked_sub(1)?,
                '(' | '\'' => return None,
                _ => {}
            }
        }
    }
    Some(open)
}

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
    let mut open_lists = Some(0);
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
                if pending.is_empty() {
                    open_lists = Some(0);
                }
                open_lists = track_open_lists(open_lists, &line);
                pending.push_str(&line);
                pending.push('\n');
                // Reparsing every unfinished prefix is quadratic in the input length.
                if matches!(open_lists, Some(1..)) {
                    continue;
                }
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

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scans_comments_on_each_pasted_line() {
        assert_eq!(track_open_lists(Some(0), "(+ 1 ; note )\n2"), Some(1));
        assert_eq!(track_open_lists(Some(0), "(+ 1 ; note\n2)"), Some(0));
    }

    #[test]
    fn defers_only_input_the_reader_finds_incomplete() {
        for source in [
            "(".repeat(MAX_DEFERRED_DEPTH),
            "(".repeat(MAX_DEFERRED_DEPTH) + "x",
            "(set x 1) (".to_string(),
        ] {
            assert!(matches!(track_open_lists(Some(0), &source), Some(1..)));
            assert!(matches!(read_all(&source), Err(RispErr::Incomplete(_))));
        }
        for source in ["(".repeat(MAX_DEFERRED_DEPTH + 1).as_str(), ") (", "('"] {
            assert_eq!(track_open_lists(Some(0), source), None);
        }
        assert_eq!(track_open_lists(None, "("), None);
    }
}
