//! # Codes
//!
//! The built binary over a vdir home, under `--json`: each refusal a
//! caller acts on carries its stable code in the failure object, exit 1.

#![cfg(feature = "vdir")]

use std::{
    fs,
    path::Path,
    process::{Command, Stdio},
};

use serde_json::Value;
use tempfile::TempDir;

/// A task of `uid` other clients wrote.
fn task(uid: &str) -> String {
    format!(
        "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//other//client//EN\r\nBEGIN:VTODO\r\n\
         UID:{uid}\r\nDTSTAMP:20261001T080000Z\r\nSUMMARY:Task {uid}\r\nEND:VTODO\r\n\
         END:VCALENDAR\r\n"
    )
}

/// A home holding the tasklists `tasks` and `more`, three tasks in the
/// first, and a configuration over it holding `extra`.
fn home(extra: &str) -> TempDir {
    let home = TempDir::new().unwrap();
    let root = home.path().join("vdir");

    for (tasklist, uids) in [
        ("tasks", &["4c1e-0001", "4c1e-0002", "9f00-0003"][..]),
        ("more", &[][..]),
    ] {
        fs::create_dir_all(root.join(tasklist)).unwrap();
        for uid in uids {
            fs::write(root.join(tasklist).join(format!("{uid}.ics")), task(uid)).unwrap();
        }
    }

    let config = format!(
        "[accounts.a]\ndefault = true\nvdir.root = \"{}\"\n{extra}",
        root.display()
    );
    fs::write(home.path().join("config.toml"), config).unwrap();
    home
}

/// Runs the binary under `--json` with `args`, failing unless it exits
/// 1, and answers its failure object.
fn failure(home: &Path, args: &[&str]) -> Value {
    let config = home.join("config.toml");
    let output = Command::new(env!("CARGO_BIN_EXE_unfog"))
        .args(["--json", "-c", config.to_str().unwrap()])
        .args(args)
        .env("HOME", home)
        .env("XDG_CONFIG_HOME", home)
        .env("XDG_DATA_HOME", home)
        .stdin(Stdio::null())
        .output()
        .unwrap();
    let stdout = String::from_utf8_lossy(&output.stdout);

    assert_eq!(output.status.code(), Some(1), "{args:?}: {stdout}");
    serde_json::from_str(&stdout).unwrap()
}

#[test]
fn a_task_no_id_names_is_not_found() {
    let home = home("");
    let json = failure(home.path(), &["task", "read", "ffff"]);
    assert_eq!(json["code"], "task-not-found", "{json}");
}

#[test]
fn a_prefix_naming_several_tasks_is_ambiguous() {
    let home = home("");
    let json = failure(home.path(), &["task", "done", "4c1e"]);
    assert_eq!(json["code"], "task-ambiguous", "{json}");
    let error = json["error"].as_str().unwrap();
    assert!(
        error.contains("4c1e-0001") && error.contains("4c1e-0002"),
        "{error}"
    );
}

#[test]
fn a_tasklist_created_twice_is_a_duplicate() {
    let home = home("");
    let json = failure(home.path(), &["tasklist", "create", "tasks", "Tasks"]);
    assert_eq!(json["code"], "tasklist-duplicate", "{json}");
}

#[test]
fn a_create_naming_no_tasklist_needs_a_default() {
    let home = home("");
    let json = failure(home.path(), &["task", "add", "--summary", "Call Bob"]);
    assert_eq!(json["code"], "tasklist-default-missing", "{json}");
}

#[test]
fn a_capture_into_one_of_several_tasklists_needs_a_default() {
    let home = home("");
    let json = failure(home.path(), &["gtd", "capture", "Call Bob"]);
    assert_eq!(json["code"], "tasklist-default-missing", "{json}");
}

#[test]
fn a_source_holding_two_tasks_is_invalid() {
    let home = home("tasklist.default = \"more\"\n");
    let two = format!("{}{}", task("a-1"), task("a-2"));
    let json = failure(home.path(), &["task", "add", &two]);
    assert_eq!(json["code"], "task-invalid", "{json}");
}
