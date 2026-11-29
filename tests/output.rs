//! # Output
//!
//! The built binary over a vdir home: every key of unfog's own types
//! prints, `null` when absent; iCalendar content travels as text beside
//! its `encoding`; a receipt says whether the write is queued; and a text
//! a file provides is defused before it reaches the terminal.

#![cfg(feature = "vdir")]

use std::{
    fs,
    path::Path,
    process::{Command, Output, Stdio},
};

use serde_json::Value;
use tempfile::TempDir;

/// A home holding the tasklist `tasks` with a task whose summary carries
/// an escape sequence, and a configuration over it.
fn home() -> TempDir {
    let home = TempDir::new().unwrap();
    let tasks = home.path().join("vdir").join("tasks");
    fs::create_dir_all(&tasks).unwrap();

    let task = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//other//client//EN\r\n\
        BEGIN:VTODO\r\nUID:4c1e-0001\r\nDTSTAMP:20261001T080000Z\r\n\
        SUMMARY:Pay \x1b[31mnow\x1b[0m\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";
    fs::write(tasks.join("4c1e-0001.ics"), task).unwrap();

    let config = format!(
        "[accounts.a]\ndefault = true\nvdir.root = \"{}\"\ntasklist.default = \"tasks\"\n",
        home.path().join("vdir").display()
    );
    fs::write(home.path().join("config.toml"), config).unwrap();
    home
}

fn run(home: &Path, args: &[&str]) -> Output {
    let config = home.join("config.toml");
    Command::new(env!("CARGO_BIN_EXE_unfog"))
        .args(["-c", config.to_str().unwrap()])
        .args(args)
        .env("HOME", home)
        .env("XDG_CONFIG_HOME", home)
        .env("XDG_DATA_HOME", home)
        .stdin(Stdio::null())
        .output()
        .unwrap()
}

fn json(home: &Path, args: &[&str]) -> Value {
    let output = run(home, &[&["--json"][..], args].concat());
    let stdout = String::from_utf8_lossy(&output.stdout);
    assert!(output.status.success(), "{args:?}: {stdout}");
    serde_json::from_str(&stdout).unwrap()
}

/// A field the task does not carry prints `null`, never goes missing.
#[test]
fn a_task_row_prints_every_key() {
    let home = home();
    let listed = json(home.path(), &["task", "list"]);
    let task = &listed["tasks"][0];

    for key in [
        "due", "start", "status", "priority", "parent", "url", "created", "mid",
    ] {
        assert!(task.get(key).is_some_and(Value::is_null), "{key}: {task}");
    }
    assert_eq!(task["contacts"], Value::Array(Vec::new()), "{task}");
}

/// The stored bytes travel as the text they are, `encoding` saying so.
#[test]
fn a_read_task_carries_its_encoding() {
    let home = home();
    let read = json(home.path(), &["task", "read", "4c1e"]);

    assert_eq!(read["encoding"], "utf-8", "{read}");
    assert!(read["contents"].as_str().unwrap().contains("UID:4c1e-0001"));
}

/// A receipt says whether a sync engine applies the write later: on a
/// vdir home it is made at once, `task create` a hidden alias of `task add`.
#[test]
fn a_receipt_says_whether_the_write_is_queued() {
    let home = home();
    let created = json(home.path(), &["task", "add", "--summary", "Call Bob"]);
    assert_eq!(created["queued"], false, "{created}");

    let aliased = json(home.path(), &["task", "create", "--summary", "Call Ann"]);
    assert_eq!(
        aliased["queued"], false,
        "the former verb stays a hidden alias: {aliased}"
    );

    let done = json(home.path(), &["task", "done", "4c1e"]);
    assert_eq!(done["queued"], false, "{done}");
}

/// A summary a file holds reaches the terminal with its control
/// characters replaced, and the JSON keeps them exact.
#[test]
fn a_text_listing_defuses_what_a_file_holds() {
    let home = home();
    let output = run(home.path(), &["task", "list"]);
    let stdout = String::from_utf8_lossy(&output.stdout);

    assert!(output.status.success(), "{stdout}");
    assert!(!stdout.contains('\x1b'), "{stdout:?}");
    assert!(stdout.contains("Pay \u{fffd}[31mnow"), "{stdout:?}");

    let listed = json(home.path(), &["task", "list"]);
    let summary = listed["tasks"][0]["summary"].as_str().unwrap();
    assert!(summary.contains('\x1b'), "{summary:?}");
}
