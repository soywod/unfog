//! # Pimdir queue
//!
//! The built binary over a pimdir store: a task added lists in the queue
//! by its handle, with the link id and summary it carries, shows
//! `pending`, and cancels once, the queue then empty and the row unknown;
//! with no terminal, a cancellation needs `--yes`.

#![cfg(feature = "pimdir")]

use std::{
    fs,
    path::Path,
    process::{Command, Output, Stdio},
};

use io_pimdir::client::PimdirStore;
use serde_json::Value;
use tempfile::TempDir;

/// Runs the binary with `args` under `--json` over the account in
/// `home`, its stdin closed.
fn run(home: &Path, args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_unfog"))
        .arg("-c")
        .arg(home.join("config.toml"))
        .arg("--json")
        .args(args)
        .env("HOME", home)
        .env("XDG_CONFIG_HOME", home)
        .env("XDG_DATA_HOME", home)
        .stdin(Stdio::null())
        .output()
        .unwrap()
}

/// The JSON a run printed, failing unless it exited with `status`.
fn json(home: &Path, args: &[&str], status: i32) -> Value {
    let out = run(home, args);
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert_eq!(out.status.code(), Some(status), "{args:?}: {stdout}");
    serde_json::from_slice(&out.stdout).unwrap_or_else(|err| panic!("{err}: {stdout}"))
}

/// A pimdir account over a store holding the tasklist `cal`, its
/// default.
fn account() -> TempDir {
    let home = TempDir::new().unwrap();
    let root = home.path().join("store");
    fs::create_dir(&root).unwrap();
    let store = PimdirStore::open(&root).unwrap();
    store.ensure_collection("cal", "text/calendar").unwrap();
    drop(store);

    let config = format!(
        "[accounts.a]\ndefault = true\npimdir.root = \"{}\"\ntasklist.default = \"cal\"\n",
        root.display()
    );
    fs::write(home.path().join("config.toml"), config).unwrap();
    home
}

#[test]
fn a_queued_add_lists_shows_and_cancels_once() {
    let home = account();
    let added = json(home.path(), &["task", "add", "--summary", "Call Bob"], 0);
    assert_eq!(added["queued"], true, "{added}");

    let listed = json(home.path(), &["pimdir", "queue", "list"], 0);
    let rows = listed["actions"].as_array().unwrap();
    assert_eq!(rows.len(), 1, "{listed}");
    let row = &rows[0];
    assert_eq!(row["kind"], "add", "{row}");
    assert_eq!(row["collection"], "cal", "{row}");
    assert_eq!(row["linkId"], added["id"], "{row}");
    assert_eq!(row["summary"], "Call Bob", "{row}");
    assert_eq!(listed["errors"], Value::Array(Vec::new()), "{listed}");
    let handle = row["handle"].as_str().unwrap();

    let shown = json(home.path(), &["pimdir", "queue", "show", handle], 0);
    assert_eq!(shown["state"], "pending", "{shown}");
    assert_eq!(shown["handle"], handle, "{shown}");

    let cancel = ["pimdir", "queue", "cancel", handle];
    let refused = json(home.path(), &cancel, 1);
    assert_eq!(refused["code"], "confirmation-required", "{refused}");

    let yes = ["pimdir", "queue", "cancel", handle, "--yes"];
    let cancelled = json(home.path(), &yes, 0);
    assert_eq!(cancelled["kind"], "add", "{cancelled}");
    assert_eq!(cancelled["handle"], handle, "{cancelled}");

    let listed = json(home.path(), &["pimdir", "queue", "list"], 0);
    assert_eq!(listed["actions"], Value::Array(Vec::new()), "{listed}");
    let inbox = json(home.path(), &["task", "list"], 0);
    assert_eq!(inbox["tasks"], Value::Array(Vec::new()), "{inbox}");

    let again = json(home.path(), &yes, 1);
    assert_eq!(again["code"], "row-not-found", "{again}");
}

/// A tasklist the store does not hold has no queue to list.
#[test]
fn the_queue_of_an_unknown_tasklist_is_refused() {
    let home = account();
    let args = ["pimdir", "queue", "list", "-l", "nope"];
    let refused = json(home.path(), &args, 1);
    assert_eq!(refused["code"], "tasklist-not-found", "{refused}");
}
