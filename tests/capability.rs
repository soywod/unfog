//! # Capability
//!
//! The built binary's capability tables: a verb the backend does not
//! serve is refused before anything opens, `account capability` lists
//! what the resolved backend serves, and the help of a unified leaf names
//! the backends by level.

use std::{
    fs,
    path::Path,
    process::{Command, Output, Stdio},
};

#[cfg(feature = "pimdir")]
use serde_json::Value;
use tempfile::TempDir;

fn run(home: &Path, config: &str, args: &[&str]) -> Output {
    let path = home.join("config.toml");
    fs::write(&path, config).unwrap();

    Command::new(env!("CARGO_BIN_EXE_unfog"))
        .args(["-c", path.to_str().unwrap()])
        .args(args)
        .env("HOME", home)
        .env("XDG_CONFIG_HOME", home)
        .env("XDG_DATA_HOME", home)
        .stdin(Stdio::null())
        .output()
        .unwrap()
}

#[cfg(feature = "pimdir")]
fn json(output: &Output) -> Value {
    serde_json::from_slice(&output.stdout).unwrap()
}

/// A tasklist write on pimdir is refused coded `capability-missing`
/// before the store opens: the store named does not even exist, and the
/// account's vdir backend is named as the one serving it.
#[cfg(all(feature = "pimdir", feature = "vdir"))]
#[test]
fn a_verb_the_backend_does_not_serve_is_refused_before_anything_opens() {
    let home = TempDir::new().unwrap();
    let config = format!(
        "[accounts.a]\ndefault = true\npimdir.root = \"{}\"\nvdir.root = \"{}\"\n",
        home.path().join("no-store").display(),
        home.path().join("vdir").display(),
    );
    let args = ["--json", "-b", "pimdir", "tasklist", "create", "x", "X"];
    let output = run(home.path(), &config, &args);

    assert_eq!(output.status.code(), Some(1));
    let json = json(&output);
    assert_eq!(json["code"], "capability-missing", "{json}");
    let error = json["error"].as_str().unwrap();
    assert!(error.contains("`tasklist.create`"), "{error}");
    assert!(error.ends_with("(`--backend vdir`)"), "{error}");
    assert!(!home.path().join("no-store").exists());
}

/// `account capability` lists every capability of the backend the account
/// resolves to, without reaching it.
#[cfg(feature = "pimdir")]
#[test]
fn account_capability_lists_the_resolved_backend() {
    let home = TempDir::new().unwrap();
    let config = "[accounts.a]\ndefault = true\npimdir.root = \"/nowhere\"\n";
    let output = run(home.path(), config, &["--json", "account", "capability"]);

    assert!(output.status.success());
    let json = json(&output);
    assert_eq!(json["account"], "a", "{json}");
    let rows = json["capabilities"].as_array().unwrap();
    let row = |name: &str| rows.iter().find(|row| row["name"] == name).unwrap().clone();

    let create = row("tasklist.create");
    assert_eq!(create["backend"], "pimdir", "{create}");
    assert_eq!(create["level"], "none", "{create}");
    assert!(create["detail"].as_str().unwrap().contains("offline cache"));

    let read = row("task.read");
    assert_eq!(read["level"], "full", "{read}");
    assert!(read["detail"].is_null(), "{read}");
}

/// The help of a unified leaf ends on the backends serving it by level,
/// and a meta command carries no such footer.
#[test]
fn a_unified_leaf_names_its_backends_in_its_help() {
    let home = TempDir::new().unwrap();
    let output = run(home.path(), "", &["task", "add", "--help"]);
    let help = String::from_utf8_lossy(&output.stdout);

    assert!(output.status.success(), "{help}");
    assert!(help.contains("Backends:\n  task.add: "), "{help}");
    assert!(help.contains("partial on pimdir"), "{help}");

    let output = run(home.path(), "", &["account", "list", "--help"]);
    let help = String::from_utf8_lossy(&output.stdout);
    assert!(!help.contains("Backends:"), "{help}");
}
