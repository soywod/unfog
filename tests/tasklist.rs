//! # Tasklist
//!
//! The built binary over a vdir home: `tasklist update` changes the
//! fields it names alone, an empty value clearing one, and refuses a
//! tasklist the account does not hold.

#![cfg(feature = "vdir")]

use std::{
    fs,
    path::Path,
    process::{Command, Output, Stdio},
};

use serde_json::Value;
use tempfile::TempDir;

/// A home holding the tasklist `tasks`, named `Tasks` and described, and
/// a configuration over it.
fn home() -> TempDir {
    let home = TempDir::new().unwrap();
    let tasks = home.path().join("vdir").join("tasks");
    fs::create_dir_all(&tasks).unwrap();
    fs::write(tasks.join("displayname"), "Tasks").unwrap();
    fs::write(tasks.join("description"), "Mine").unwrap();
    fs::write(tasks.join("color"), "#112233").unwrap();

    let config = format!(
        "[accounts.a]\ndefault = true\nvdir.root = \"{}\"\n",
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

fn tasklist(home: &Path) -> Value {
    let output = run(home, &["tasklist", "list"]);
    assert!(output.status.success());
    json(&output)["tasklists"][0].clone()
}

/// Each flag changes its own field, an omitted one left as it is.
#[test]
fn an_update_changes_the_fields_it_names() {
    let home = home();
    let output = run(
        home.path(),
        &["tasklist", "update", "tasks", "-n", "Chores"],
    );
    assert!(output.status.success(), "{}", json(&output));
    assert_eq!(json(&output)["id"], "tasks");

    let tasklist = tasklist(home.path());
    assert_eq!(tasklist["name"], "Chores", "{tasklist}");
    assert_eq!(tasklist["description"], "Mine", "{tasklist}");
    assert_eq!(tasklist["color"], "#112233", "{tasklist}");
}

/// An empty value clears an optional field.
#[test]
fn an_empty_value_clears_a_field() {
    let home = home();
    let args = ["tasklist", "update", "tasks", "-d", "", "--color", ""];
    let output = run(home.path(), &args);
    assert!(output.status.success(), "{}", json(&output));

    let tasklist = tasklist(home.path());
    assert_eq!(tasklist["name"], "Tasks", "{tasklist}");
    assert!(tasklist["description"].is_null(), "{tasklist}");
    assert!(tasklist["color"].is_null(), "{tasklist}");
}

/// A tasklist the account does not hold is refused coded, nothing
/// written.
#[test]
fn an_update_of_no_tasklist_is_not_found() {
    let home = home();
    let output = run(home.path(), &["tasklist", "update", "nope", "-n", "X"]);
    assert_eq!(output.status.code(), Some(1));
    assert_eq!(json(&output)["code"], "tasklist-not-found");
    assert!(!home.path().join("vdir").join("nope").exists());
}
