//! # First run
//!
//! The built binary run with and without a configuration, its stderr a
//! pipe, so it answers as a script sees it: the help when a configuration
//! exists, the missing configuration otherwise, never the welcome, which
//! only a person at a terminal meets.

use std::{
    fs,
    path::{Path, PathBuf},
    process::{Command, Output, Stdio},
};

use serde_json::Value;
use tempfile::TempDir;

/// The documented sample a missing configuration points at.
const SAMPLE_URL: &str = "https://github.com/pimalaya/unfog/blob/master/config.sample.toml";

/// Runs the binary with `args` in `home`, which holds no configuration of
/// its own.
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

/// A home and the path of a configuration file in it holding `toml`, or
/// none when `toml` is `None`.
fn home(toml: Option<&str>) -> (TempDir, PathBuf) {
    let home = TempDir::new().unwrap();
    let path = home.path().join("config.toml");

    if let Some(toml) = toml {
        fs::write(&path, toml).unwrap();
    }

    (home, path)
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).into_owned()
}

#[test]
fn a_bare_invocation_prints_the_help_when_a_configuration_exists() {
    let (home, path) = home(Some("[accounts.a]\ndefault = true\n"));
    let output = run(home.path(), &["-c", path.to_str().unwrap()]);

    assert!(output.status.success(), "{}", text(&output.stdout));
    assert!(text(&output.stdout).contains("Usage: unfog"));
}

/// A broken file is still a configuration, its error left to the first
/// command reading it.
#[test]
fn a_bare_invocation_prints_the_help_over_a_broken_configuration() {
    let (home, path) = home(Some("[accounts.a\n"));
    let output = run(home.path(), &["-c", path.to_str().unwrap()]);

    assert!(output.status.success(), "{}", text(&output.stdout));
    assert!(text(&output.stdout).contains("Usage: unfog"));
}

/// A JSON caller giving no command gets a refused command line, not the
/// help, whether a configuration exists or not.
#[test]
fn a_bare_json_invocation_is_a_refused_command_line() {
    for toml in [Some("[accounts.a]\ndefault = true\n"), None] {
        let (home, path) = home(toml);
        let output = run(home.path(), &["--json", "-c", path.to_str().unwrap()]);
        let stdout = text(&output.stdout);

        assert_eq!(output.status.code(), Some(2), "{stdout}");
        let json: Value = serde_json::from_str(&stdout).unwrap();
        assert_eq!(json["code"], "usage-invalid", "{json}");
    }
}

#[test]
fn a_bare_invocation_without_configuration_names_the_missing_path() {
    let (home, path) = home(None);
    let output = run(home.path(), &["-c", path.to_str().unwrap()]);
    let (stdout, stderr) = (text(&output.stdout), text(&output.stderr));

    assert_eq!(output.status.code(), Some(1));
    let missing = format!("No configuration found at {}", path.display());
    assert!(stdout.contains(&missing), "{stdout}");
    assert!(!stdout.contains("Usage:"), "{stdout}");
    assert!(!stderr.contains("Welcome"), "{stderr}");
}

#[test]
fn a_command_without_configuration_names_the_path_and_the_sample() {
    let (home, path) = home(None);
    let missing = format!(
        "No configuration found at {}, start from the sample: {SAMPLE_URL}",
        path.display()
    );

    for command in [
        &["account", "list"][..],
        &["account", "check"],
        &["tasklist", "list"],
        &["gtd", "inbox"],
        &["task", "status"],
    ] {
        let args = [&["-c", path.to_str().unwrap()][..], command].concat();
        let output = run(home.path(), &args);
        let (stdout, stderr) = (text(&output.stdout), text(&output.stderr));

        assert_eq!(output.status.code(), Some(1), "{command:?}: {stdout}");
        assert!(stdout.contains(&missing), "{command:?}: {stdout}");
        assert!(!stderr.contains("Welcome"), "{command:?}: {stderr}");
        assert!(!stderr.contains("Welcome"), "{command:?}: {stderr}");
    }
}

#[test]
fn a_json_caller_gets_the_missing_configuration_as_the_failure_object() {
    let (home, path) = home(None);
    let args = ["--json", "-c", path.to_str().unwrap(), "account", "list"];
    let output = run(home.path(), &args);

    assert_eq!(output.status.code(), Some(1));
    let json: Value = serde_json::from_slice(&output.stdout).unwrap();
    let error = json["error"].as_str().unwrap();
    assert!(error.contains(&path.display().to_string()), "{error}");
    assert!(error.contains("config.sample.toml"), "{error}");
    assert!(output.stderr.is_empty(), "{}", text(&output.stderr));
}

/// An account pimalaya-config cannot take is refused coded, the codes the
/// family shares: an unknown name, no default, several defaults.
#[test]
fn an_account_that_cannot_be_taken_is_refused_coded() {
    let cases = [
        (
            "[accounts.a]\ndefault = true\n",
            &["-a", "nope"][..],
            "account-missing",
        ),
        ("[accounts.a]\n", &[][..], "account-default-missing"),
        (
            "[accounts.a]\ndefault = true\n[accounts.b]\ndefault = true\n",
            &[][..],
            "account-default-several",
        ),
    ];

    for (toml, flags, code) in cases {
        let (home, path) = home(Some(toml));
        let args = [
            &["--json", "-c", path.to_str().unwrap()][..],
            flags,
            &["account", "check"],
        ]
        .concat();
        let output = run(home.path(), &args);
        let stdout = text(&output.stdout);

        assert_eq!(output.status.code(), Some(1), "{code}: {stdout}");
        let json: Value = serde_json::from_str(&stdout).unwrap();
        assert_eq!(json["code"], code, "{json}");
    }
}
