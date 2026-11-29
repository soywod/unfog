//! # Scope
//!
//! The built binary over a scope spanning a vdir account and a CalDAV
//! one no server answers: a view lists what the first holds and names the
//! second in its errors, a task not found names it too, and the dead
//! account alone fails. The only binary suite reaching a socket, a
//! refused loopback port, as spec/packaging.md keeps such tests off the
//! unit tests.

#![cfg(all(feature = "vdir", feature = "caldav"))]

use std::{
    fs,
    path::Path,
    process::{Command, Output, Stdio},
};

use serde_json::Value;
use tempfile::TempDir;

/// A home holding a task in the vdir tasklist `tasks`, the vdir account
/// the default, beside the CalDAV account `dead`.
fn home() -> TempDir {
    let home = TempDir::new().unwrap();
    let tasks = home.path().join("vdir").join("tasks");
    fs::create_dir_all(&tasks).unwrap();

    let task = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//x//y//EN\r\nBEGIN:VTODO\r\n\
                UID:aaaa1111\r\nDTSTAMP:20261001T080000Z\r\nSUMMARY:Here\r\n\
                CATEGORIES:Next\r\nEND:VTODO\r\nEND:VCALENDAR\r\n";
    fs::write(tasks.join("aaaa1111.ics"), task).unwrap();

    let config = format!(
        "[accounts.local]\ndefault = true\nvdir.root = \"{}\"\ntasklist.default = \"tasks\"\n\
         [accounts.dead]\ncaldav.server = \"http://127.0.0.1:9/dav/\"\n\
         caldav.auth.basic.username = \"x\"\ncaldav.auth.basic.password.raw = \"x\"\n",
        home.path().join("vdir").display()
    );
    fs::write(home.path().join("config.toml"), config).unwrap();
    home
}

fn run(home: &Path, args: &[&str]) -> Output {
    let config = home.join("config.toml");
    Command::new(env!("CARGO_BIN_EXE_unfog"))
        .args(["--json", "-c", config.to_str().unwrap()])
        .args(args)
        .env("HOME", home)
        .env("XDG_CONFIG_HOME", home)
        .env("XDG_DATA_HOME", home)
        .stdin(Stdio::null())
        .output()
        .unwrap()
}

fn json(output: &Output) -> Value {
    serde_json::from_slice(&output.stdout).unwrap()
}

/// A dead account leaves the others listed, named in the errors, exit 3.
#[test]
fn an_unreached_account_hides_nothing_else() {
    let home = home();
    let output = run(home.path(), &["gtd", "next"]);

    assert_eq!(output.status.code(), Some(3));
    let next = json(&output);
    assert_eq!(next["tasks"][0]["uid"], "aaaa1111", "{next}");
    let unreached = &next["errors"][0];
    assert_eq!(unreached["kind"], "unreached", "{next}");
    assert_eq!(unreached["account"], "dead", "{next}");
    assert_eq!(unreached["id"], Value::Null, "{next}");
}

/// A task not found while an account was unreached is refused naming it.
#[test]
fn a_task_not_found_names_the_unreached_account() {
    let home = home();
    let output = run(home.path(), &["gtd", "clarify", "zzzz", "--next"]);

    assert_eq!(output.status.code(), Some(1));
    let json = json(&output);
    assert_eq!(json["code"], "task-not-found", "{json}");
    assert!(json["error"].as_str().unwrap().contains("dead"), "{json}");
}

/// Alone, the dead account fails the view.
#[test]
fn the_dead_account_alone_fails() {
    let home = home();
    let output = run(home.path(), &["-a", "dead", "gtd", "next"]);
    assert_eq!(output.status.code(), Some(1));
}
