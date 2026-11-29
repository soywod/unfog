//! # Backend
//!
//! The built binary's `--backend`: a value no backend is spelled is a
//! refused command line, a backend the build leaves out is refused naming
//! its cargo feature, and `auto` stops on such a block rather than passes
//! it over, an account of a scope spanning several kept as an item error.

use std::{
    fs,
    path::Path,
    process::{Command, Output, Stdio},
};

use serde_json::Value;
use tempfile::TempDir;

fn run(home: &Path, config: &str, args: &[&str]) -> Output {
    let path = home.join("config.toml");
    fs::write(&path, config).unwrap();

    Command::new(env!("CARGO_BIN_EXE_unfog"))
        .args(["--json", "-c", path.to_str().unwrap()])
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

/// A value no backend is spelled is refused before anything loads.
#[test]
fn an_unknown_backend_is_a_refused_command_line() {
    let home = TempDir::new().unwrap();
    let output = run(home.path(), "", &["-b", "nope", "tasklist", "list"]);

    assert_eq!(output.status.code(), Some(2));
    assert_eq!(json(&output)["code"], "usage-invalid");
}

/// A backend the build leaves out is refused by the command line, naming
/// the cargo feature bringing it back.
#[cfg(not(feature = "pimdir"))]
#[test]
fn a_backend_left_out_of_the_build_is_refused_naming_its_feature() {
    let home = TempDir::new().unwrap();
    let output = run(home.path(), "", &["-b", "pimdir", "tasklist", "list"]);

    assert_eq!(output.status.code(), Some(2));
    let json = json(&output);
    assert_eq!(json["code"], "usage-invalid", "{json}");
    assert!(json.to_string().contains("--features pimdir"), "{json}");
}

/// `auto` stops on the pimdir block this build leaves out rather than
/// reaching the CalDAV block after it, naming the way to that one.
#[cfg(all(not(feature = "pimdir"), feature = "caldav"))]
#[test]
fn auto_never_passes_over_a_block_left_out_of_the_build() {
    let home = TempDir::new().unwrap();
    let config = "[accounts.a]\ndefault = true\npimdir.root = \"/nowhere\"\n\
                  caldav.server = \"http://127.0.0.1:1/dav/\"\n";
    let output = run(home.path(), config, &["tasklist", "list"]);

    assert_eq!(output.status.code(), Some(1));
    let json = json(&output);
    assert_eq!(json["code"], "backend-not-built", "{json}");
    let error = json["error"].as_str().unwrap();
    assert!(error.contains("--features pimdir"), "{error}");
    assert!(error.contains("--backend caldav"), "{error}");
}

/// A view spanning a vdir account and one whose CalDAV backend the build
/// leaves out lists the first and names the second in its errors.
#[cfg(all(feature = "vdir", not(feature = "caldav")))]
#[test]
fn a_view_keeps_an_account_left_out_of_the_build_as_an_error() {
    let home = TempDir::new().unwrap();
    let tasks = home.path().join("vdir").join("tasks");
    fs::create_dir_all(&tasks).unwrap();
    let task = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//x//y//EN\r\nBEGIN:VTODO\r\n\
                UID:here-1\r\nDTSTAMP:20261001T080000Z\r\nSUMMARY:Here\r\nCATEGORIES:Inbox\r\n\
                END:VTODO\r\n\
                END:VCALENDAR\r\n";
    fs::write(tasks.join("here-1.ics"), task).unwrap();

    let config = format!(
        "[accounts.local]\ndefault = true\nvdir.root = \"{}\"\n\
         [accounts.remote]\ncaldav.server = \"http://127.0.0.1:1/dav/\"\n",
        home.path().join("vdir").display()
    );
    let output = run(home.path(), &config, &["gtd", "inbox"]);

    assert_eq!(output.status.code(), Some(3));
    let json = json(&output);
    assert_eq!(json["tasks"][0]["uid"], "here-1", "{json}");
    let error = &json["errors"][0];
    assert_eq!(error["account"], "remote", "{json}");
    assert_eq!(error["code"], "backend-not-built", "{json}");
}

/// `account check` reports a block of a backend the build leaves out as a
/// failed row coded `backend-not-built`, then exits 3, rather than
/// skipping it.
#[cfg(not(feature = "vdir"))]
#[test]
fn a_check_reports_a_backend_left_out_of_the_build() {
    let home = TempDir::new().unwrap();
    let config = "[accounts.a]\ndefault = true\nvdir.root = \"/nowhere\"\n";
    let output = run(home.path(), config, &["account", "check"]);

    assert_eq!(output.status.code(), Some(3));
    let json = json(&output);
    let row = &json["accounts"][0]["backends"][0];
    assert_eq!(row["backend"], "vdir", "{json}");
    assert_eq!(row["ok"], false, "{json}");
    assert_eq!(row["code"], "backend-not-built", "{json}");
}
