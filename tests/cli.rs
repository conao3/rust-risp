use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{self, Command, Stdio};
use std::sync::atomic::{AtomicUsize, Ordering};

struct SessionDir(PathBuf);

impl SessionDir {
    fn new() -> Self {
        static NEXT_ID: AtomicUsize = AtomicUsize::new(0);
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("target");
        fs::create_dir_all(&root).unwrap();
        loop {
            let path = root.join(format!(
                "cli-test-{}-{}",
                process::id(),
                NEXT_ID.fetch_add(1, Ordering::Relaxed)
            ));
            match fs::create_dir(&path) {
                Ok(()) => return Self(path),
                Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => continue,
                Err(error) => panic!("could not create test directory: {}", error),
            }
        }
    }
}

impl Drop for SessionDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn run(input: &str) -> String {
    let directory = SessionDir::new();
    let mut child = Command::new(env!("CARGO_BIN_EXE_risp"))
        .current_dir(&directory.0)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(input.as_bytes())
        .unwrap();
    let output = child.wait_with_output().unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "stderr: {}", stderr);
    assert!(stderr.is_empty(), "stderr: {}", stderr);
    assert!(!directory.0.join("history.txt").exists());
    String::from_utf8(output.stdout).unwrap()
}

#[test]
fn accepts_multiline_comments_multiple_forms_and_closures() {
    let stdout = run(concat!(
        "\n; comments and blank lines don't produce output\n",
        "(set make-adder\n",
        "  (lambda (a) (lambda (b) (+ a b)))) ; complete\n",
        "(set add-five (make-adder 5)) (add-five 3)\n",
        "'(one\n",
        "  two) (list (+ 4 5) 'x)\n",
    ));
    assert_eq!(
        stdout,
        ";;=> Lambda {}\n;;=> Lambda {}\n;;=> 8\n;;=> (one two)\n;;=> (9 x)\n"
    );
}

#[test]
fn recovers_after_parse_and_eval_errors_without_partial_parse_side_effects() {
    let stdout = run("(set x 1) )\nx\n(/ 2 0) (+ 2 3)\n41\n");
    assert_eq!(
        stdout,
        concat!(
            ";;[ERROR]=> unexpected ')'\n",
            ";;[ERROR]=> unbound symbol 'x'\n",
            ";;[ERROR]=> division by zero\n",
            ";;=> 5\n",
            ";;=> 41\n",
        )
    );
}

#[test]
fn reports_a_pending_expression_once_at_eof() {
    assert_eq!(run("(+ 1\n"), ";;[ERROR]=> missing ')'\n");
    assert_eq!(run("'"), ";;[ERROR]=> expected an expression\n");
    assert_eq!(run("; nothing to do"), "");
}

#[test]
fn bounds_the_depth_of_accumulated_lists_without_ending_the_session() {
    let wrap = format!(
        "(if (set x {}x{}) 'ok 'empty)\n",
        "(list ".repeat(100),
        ")".repeat(100)
    );
    let stdout = run(&format!("(set x 1)\n{}(+ 1 2)\n", wrap.repeat(200)));
    let lines: Vec<_> = stdout.lines().collect();
    assert_eq!(lines.len(), 202);
    assert_eq!(lines[1], ";;=> ok");
    assert_eq!(lines[200], ";;[ERROR]=> list nesting limit exceeded");
    assert_eq!(lines[201], ";;=> 3");
}
