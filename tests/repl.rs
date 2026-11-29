//! # REPL
//!
//! The built binary's `repl` over a vdir home: each line runs a command
//! with the session's flags, `--json` on a line switching that line
//! alone, and what cannot finish inside the session is refused by name.

#![cfg(feature = "vdir")]

use std::{
    fs,
    io::Write,
    path::Path,
    process::{Command, Stdio},
};

use serde_json::Value;
use tempfile::TempDir;

/// A home holding the empty tasklist `tasks`, the account's default.
fn home() -> TempDir {
    let home = TempDir::new().unwrap();
    fs::create_dir_all(home.path().join("vdir").join("tasks")).unwrap();

    let config = format!(
        "[accounts.a]\ndefault = true\nvdir.root = \"{}\"\ntasklist.default = \"tasks\"\n",
        home.path().join("vdir").display()
    );
    fs::write(home.path().join("config.toml"), config).unwrap();
    home
}

/// Runs a session over `home` reading `lines`, and answers its stdout
/// and stderr.
fn session(home: &Path, lines: &[&str]) -> (String, String) {
    let mut child = Command::new(env!("CARGO_BIN_EXE_unfog"))
        .arg("-c")
        .arg(home.join("config.toml"))
        .arg("repl")
        .env("HOME", home)
        .env("XDG_CONFIG_HOME", home)
        .env("XDG_DATA_HOME", home)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();

    let mut stdin = child.stdin.take().unwrap();
    for line in lines {
        writeln!(stdin, "{line}").unwrap();
    }
    drop(stdin);

    let output = child.wait_with_output().unwrap();
    assert!(output.status.success());
    let stdout = String::from_utf8(output.stdout).unwrap();
    let stderr = String::from_utf8(output.stderr).unwrap();
    (stdout, stderr)
}

/// A line writes, the next one reads what it wrote, as JSON when it asks.
#[test]
fn each_line_runs_with_the_sessions_flags() {
    let home = home();
    let lines = ["task add --summary \"Call Bob\"", "--json task list"];
    let (stdout, stderr) = session(home.path(), &lines);

    let mut answers = stdout.lines();
    assert!(
        answers.next().unwrap().contains("successfully created"),
        "{stdout}{stderr}"
    );
    let listed: Value = serde_json::from_str(answers.next().unwrap()).unwrap();
    assert_eq!(listed["tasks"][0]["summary"], "Call Bob", "{listed}");
}

/// What cannot finish inside the session is refused by its code: stdin,
/// the composer and the interactive clarification.
#[test]
fn what_needs_the_terminal_is_refused() {
    let home = home();
    let lines = [
        "--json task add -",
        "--json task add -i --summary x",
        "--json gtd clarify",
        "--json gtd capture",
    ];
    let (stdout, _) = session(home.path(), &lines);

    let codes: Vec<Value> = stdout
        .lines()
        .map(|line| serde_json::from_str::<Value>(line).unwrap()["code"].clone())
        .collect();
    assert_eq!(codes, ["stdin-taken"; 4], "{stdout}");
    assert_eq!(
        fs::read_dir(home.path().join("vdir/tasks"))
            .unwrap()
            .count(),
        0
    );
}

/// A session flag set on a line, and a nested session, are refused by
/// name, the refusal printed as every answer is, on stdout.
#[test]
fn the_session_flags_stay_the_sessions() {
    let home = home();
    let lines = ["-a other task list", "-b vdir task list", "repl"];
    let (stdout, _) = session(home.path(), &lines);

    for refusal in [
        "Cannot set `-a` inside a session",
        "Cannot set `-b` inside a session",
        "Cannot start a session inside a session",
    ] {
        assert!(stdout.contains(refusal), "{refusal}: {stdout}");
    }
}
