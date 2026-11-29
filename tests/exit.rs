//! # Exit contract
//!
//! The built binary's exit statuses beyond success and failure: a command
//! line the grammar refuses exits 2, its failure object coded
//! `usage-invalid` under `--json`, and clap refuses it before any
//! configuration is read. A command that printed its result without fully
//! succeeding exits 3: a failed `account check` printing its report.

use std::{
    path::Path,
    process::{Command, Output, Stdio},
};

use serde_json::{Value, json};
use tempfile::TempDir;

/// Runs the binary with `args` in `home`, its stdin closed.
fn run(home: &Path, args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_unfog"))
        .args(args)
        .env("HOME", home)
        .env("XDG_CONFIG_HOME", home)
        .env_remove("XDG_CONFIG_DIRS")
        .stdin(Stdio::null())
        .output()
        .unwrap()
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).into_owned()
}

#[test]
fn a_refused_command_line_under_json_prints_the_usage_failure_object() {
    let home = TempDir::new().unwrap();
    let output = run(home.path(), &["--json", "--nope", "tasklist", "list"]);
    let stdout = text(&output.stdout);

    assert_eq!(output.status.code(), Some(2), "{stdout}");
    assert_eq!(stdout.lines().count(), 1, "{stdout}");

    let json: Value = serde_json::from_str(&stdout).unwrap();
    let error = json["error"].as_str().unwrap();
    assert_eq!(json["code"], "usage-invalid", "{json}");
    assert!(error.starts_with("unexpected argument '--nope'"), "{error}");
    assert!(!error.contains('\x1b'), "{error}");
    assert_eq!(json["sources"], json!([]), "{json}");
    assert_eq!(json["backtrace"], Value::Null, "{json}");
    assert!(output.stderr.is_empty(), "{}", text(&output.stderr));
}

#[test]
fn a_refused_command_line_without_json_is_clap_rendering_on_stderr() {
    let home = TempDir::new().unwrap();
    let output = run(home.path(), &["--nope", "tasklist", "list"]);
    let stderr = text(&output.stderr);

    assert_eq!(output.status.code(), Some(2), "{stderr}");
    assert!(output.stdout.is_empty(), "{}", text(&output.stdout));
    assert!(stderr.starts_with("error: unexpected argument"), "{stderr}");
}

/// A `--json` after `--` is a positional, not the flag.
#[test]
fn a_json_word_after_the_separator_leaves_the_refusal_on_stderr() {
    let home = TempDir::new().unwrap();
    let output = run(home.path(), &["task", "list", "--nope", "--", "--json"]);

    assert_eq!(output.status.code(), Some(2));
    assert!(output.stdout.is_empty(), "{}", text(&output.stdout));
    assert!(!output.stderr.is_empty());
}

/// `completion`, `manual` and `json-schema` with no argument are a refused
/// command line: clap's usage error, exit 2, rather than their help.
#[test]
fn a_standard_command_without_its_argument_is_a_refused_command_line() {
    let home = TempDir::new().unwrap();

    for command in ["completion", "manual", "json-schema"] {
        let output = run(home.path(), &[command]);
        let stdout = text(&output.stdout);
        let stderr = text(&output.stderr);

        assert_eq!(output.status.code(), Some(2), "{command}: {stderr}");
        assert!(stdout.is_empty(), "{command}: {stdout}");
        assert!(stderr.contains("--dir"), "{command}: {stderr}");
    }
}

/// A check with a backend that does not answer prints every row, then
/// exits 3: the report is the result, short of a full success.
#[cfg(feature = "vdir")]
#[test]
fn a_failed_account_check_prints_its_report_and_exits_three() {
    let home = TempDir::new().unwrap();
    let config = home.path().join("config.toml");
    let missing = home.path().join("missing");
    let toml = format!(
        "[accounts.a]\ndefault = true\nvdir.root = \"{}\"\n",
        missing.display()
    );
    std::fs::write(&config, toml).unwrap();

    let args = ["--json", "-c", config.to_str().unwrap(), "account", "check"];
    let output = run(home.path(), &args);
    let stdout = text(&output.stdout);

    assert_eq!(output.status.code(), Some(3), "{stdout}");
    assert_eq!(stdout.lines().count(), 1, "{stdout}");
    let json: Value = serde_json::from_str(&stdout).unwrap();
    let row = &json["accounts"][0]["backends"][0];
    assert_eq!(row["backend"], "vdir", "{json}");
    assert_eq!(row["ok"], false, "{json}");
    assert!(row["error"].as_str().unwrap().contains("missing"), "{json}");
    assert_eq!(row["tls"], Value::Null, "{json}");
}

/// A CalDAV row names the TLS it was configured with, `null` over a
/// cleartext `http` server, whether the server answered or not.
#[test]
#[cfg(feature = "caldav")]
fn a_caldav_check_row_names_its_tls() {
    let home = TempDir::new().unwrap();

    for (server, tls) in [
        (
            "https://127.0.0.1:1/dav/",
            json!({"provider": "rustls", "crypto": null, "cert": null, "clientCert": null}),
        ),
        ("http://127.0.0.1:1/dav/", Value::Null),
    ] {
        let config = home.path().join("config.toml");
        let toml = format!(
            "[accounts.a]\ndefault = true\ntls.provider = \"rustls\"\ncaldav.server = \"{server}\"\n"
        );
        std::fs::write(&config, toml).unwrap();

        let args = ["--json", "-c", config.to_str().unwrap(), "account", "check"];
        let output = run(home.path(), &args);
        let stdout = text(&output.stdout);

        assert_eq!(output.status.code(), Some(3), "{stdout}");
        let json: Value = serde_json::from_str(&stdout).unwrap();
        let row = &json["accounts"][0]["backends"][0];
        assert_eq!(row["backend"], "caldav", "{json}");
        assert_eq!(row["tls"], tls, "{server}: {json}");
    }
}
