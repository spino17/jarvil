// Transpiler corpus.
//
// Two assertions per program, and they do different jobs:
//
//   - the snapshot pins the emitted Python, so a diff shows exactly *what*
//     changed about code generation
//   - executing that Python and checking its output proves the program still
//     *means* the same thing, which a snapshot alone cannot tell you
//
// The execution half needs an interpreter, so it is skipped rather than failed
// when `python3` is absent -- a missing Python is not a compiler regression.

mod common;

use common::{python3_available, run_python, transpile};
use std::fs;

// A final line without a newline has no NEWLINE token to carry its comment.
#[test]
fn trailing_comment_with_and_without_a_final_newline() {
    for ending in ["", "\n"] {
        let source = format!("def main():\n    print(1)\n    # This is a comment{ending}");
        let python = transpile(&source).unwrap();

        assert_eq!(
            python,
            format!(
                "def main_0_func():\n    print(1)\n    # This is a comment{ending}\n\nmain_0_func()"
            )
        );
    }
}

#[test]
fn trailing_comments_keep_their_order_and_indentation() {
    let source = "def main():\n    if True:\n        print(1)\n        // first\n# second";
    let python = transpile(source).unwrap();

    assert_eq!(
        python,
        "def main_0_func():\n    if True:\n        print(1)\n        # first\n# second\n\nmain_0_func()"
    );
}

#[test]
fn trailing_comment_text_stays_commented_in_python() {
    let source = "def main():\n    print(1)\n/* first\nprint(2) */\n// last\rprint(3)\0";
    let python = transpile(source).unwrap();

    assert!(python.ends_with("# /* first\n# print(2) */\n# last\\rprint(3)\\0\n\nmain_0_func()"));
    if python3_available() {
        assert_eq!(run_python(&python), "1\n");
    }
}

#[test]
fn statement_terminators_are_not_repeated_at_eof() {
    for (suffix, expected) in [("", ""), ("\n", "\n"), (" # inline", " \n")] {
        let source = format!("def main():\n    print(1){suffix}");
        let python = transpile(&source).unwrap();

        assert_eq!(
            python,
            format!("def main_0_func():\n    print(1){expected}\n\nmain_0_func()")
        );
    }
}

#[test]
fn transpiles_to_expected_python() {
    insta::glob!("corpus/codegen/*.jv", |path| {
        let source = fs::read_to_string(path).unwrap();

        match transpile(&source) {
            Ok(py_code) => insta::assert_snapshot!(py_code),
            Err(diagnostics) => panic!(
                "expected {} to compile cleanly, but analysis reported:\n{}",
                path.display(),
                diagnostics
            ),
        }
    });
}

#[test]
fn generated_python_produces_expected_output() {
    if !python3_available() {
        eprintln!("skipping: `python3` not found on PATH");

        return;
    }

    insta::glob!("corpus/codegen/*.jv", |path| {
        let source = fs::read_to_string(path).unwrap();

        let py_code = match transpile(&source) {
            Ok(py_code) => py_code,
            Err(diagnostics) => panic!(
                "expected {} to compile cleanly, but analysis reported:\n{}",
                path.display(),
                diagnostics
            ),
        };

        insta::assert_snapshot!(run_python(&py_code));
    });
}
