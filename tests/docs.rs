//! # README tests
//!
//! The README's budgets of the guidelines: the Features bullets and the
//! section order (readme-008, readme-007), and its terminal block printing
//! what it shows (readme-006).

use std::fs;
#[cfg(feature = "vdir")]
use std::process::{Command, Stdio};

#[cfg(feature = "vdir")]
use serde_json::Value;
#[cfg(feature = "vdir")]
use tempfile::TempDir;

/// The README, read from the repository root.
fn readme() -> String {
    fs::read_to_string(concat!(env!("CARGO_MANIFEST_DIR"), "/README.md")).unwrap()
}

/// The README's `## ` sections, in order.
fn readme_sections(readme: &str) -> Vec<&str> {
    readme
        .lines()
        .filter_map(|line| line.strip_prefix("## "))
        .collect()
}

#[test]
fn the_readme_features_are_eight_short_bullets_at_most() {
    let readme = readme();
    let features: Vec<&str> = readme
        .split("\n## Features\n")
        .nth(1)
        .expect("a Features section")
        .split("\n## ")
        .next()
        .unwrap()
        .lines()
        .filter(|line| line.starts_with("- "))
        .collect();

    assert!(!features.is_empty() && features.len() <= 8, "{features:#?}");
    for feature in features {
        assert!(feature.chars().count() <= 120, "{feature}");
    }
}

#[test]
fn the_readme_sections_follow_the_cli_order() {
    assert_eq!(
        readme_sections(&readme()),
        [
            "Table of contents",
            "Features",
            "RFC coverage",
            "Installation",
            "Configuration",
            "Usage",
            "Alternatives",
            "License",
            "Social",
            "Sponsoring",
        ]
    );
}

/// The task of the vdir tasklist the README's header block lists, by
/// file name.
#[cfg(feature = "vdir")]
const README_VDIR: [(&str, &str); 1] = [(
    "call-ada.ics",
    "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//example//EN\r\nBEGIN:VTODO\r\nUID:call-ada\r\nDTSTAMP:20261101T000000Z\r\nCREATED:20261101T000000Z\r\nSUMMARY:Call Ada about the lease\r\nCATEGORIES:Inbox\r\nEND:VTODO\r\nEND:VCALENDAR\r\n",
)];

/// The content of the first fenced block of `lang` in `text`, and the
/// rest of `text` after it.
#[cfg(feature = "vdir")]
fn fenced<'a>(text: &'a str, lang: &str) -> (&'a str, &'a str) {
    let open = format!("```{lang}\n");
    let start = text.find(&open).expect("a fenced block") + open.len();
    let end = start + text[start..].find("\n```").expect("a closing fence");
    (&text[start..end], &text[end + 4..])
}

/// The command line under the description, run over a vdir tasklist
/// holding one task, prints the JSON shown after it.
#[cfg(feature = "vdir")]
#[test]
fn the_readme_header_block_prints_what_it_shows() {
    let readme = readme();
    let (command, rest) = fenced(&readme, "sh");
    let (shown, _) = fenced(rest, "json");
    let args: Vec<&str> = command
        .strip_prefix("$ unfog ")
        .expect("an unfog command line")
        .split_whitespace()
        .collect();

    let dir = TempDir::new().unwrap();
    let tasklist = dir.path().join("vdir").join("tasks");
    fs::create_dir_all(&tasklist).unwrap();
    for (name, task) in README_VDIR {
        fs::write(tasklist.join(name), task).unwrap();
    }

    let config = dir.path().join("config.toml");
    let toml = format!(
        "[accounts.home]\ndefault = true\nvdir.root = {:?}\ntasklist.default = \"tasks\"\n",
        dir.path().join("vdir").display().to_string(),
    );
    fs::write(&config, toml).unwrap();

    let output = Command::new(env!("CARGO_BIN_EXE_unfog"))
        .arg("-c")
        .arg(&config)
        .args(&args)
        .env("HOME", dir.path())
        .env("XDG_CONFIG_HOME", dir.path())
        .env("XDG_DATA_HOME", dir.path())
        .env("TZ", "UTC")
        .stdin(Stdio::null())
        .output()
        .unwrap();

    assert!(output.status.success(), "{output:?}");
    let printed: Value = serde_json::from_slice(&output.stdout).unwrap();
    let shown: Value = serde_json::from_str(shown).unwrap();
    assert_eq!(printed, shown);
}
