//! # Fastmail live suite
//!
//! The binary against Fastmail's CalDAV server, the one test provider
//! storing to-dos. Every test is ignored unless `--ignored` is given, and
//! CI runs them weekly and by hand, never on push.
//!
//! The `anonymous` tests use a made-up user on a reserved domain and
//! touch no account. The `credentialed` ones read `UNFOG_FASTMAIL_USER`
//! and `UNFOG_FASTMAIL_PASSWORD` (an app password), and work in one
//! long-lived tasklist, `pimalaya-live-unfog-tasks`, created when absent
//! and never deleted, clearing the tasks they own at their start and end.
//! `UNFOG_FASTMAIL_SERVER` points them at another CalDAV server, a local
//! Radicale (tests/radicale.sh) among them. No assertion prints a secret,
//! nor what a listing holds beside the suite's own tasks.
//!
//! Run with `cargo test --test fastmail -- --ignored`.

#![cfg(feature = "caldav")]

use std::{
    fs,
    path::{Path, PathBuf},
    process::{Command, Output, Stdio},
};

use serde_json::Value;

/// Fastmail's CalDAV root.
const SERVER: &str = "https://caldav.fastmail.com/dav/";

/// What unfog says of a request the server refuses its credentials for.
const REFUSED: &str = "HTTP 401";

/// Writes a configuration in `dir` holding the default account `live`
/// over `server`, `user` and the password the variable `password_var`
/// holds, and returns its path.
fn write_config(dir: &Path, server: &str, user: &str, password_var: &str) -> PathBuf {
    let toml = format!(
        "[accounts.live]\ndefault = true\ncaldav.server = {server:?}\n\
         caldav.auth.basic.username = {user:?}\n\
         caldav.auth.basic.password.command = [\"printenv\", {password_var:?}]\n"
    );
    let config = dir.join("config.toml");
    fs::write(&config, toml).unwrap();
    config
}

/// Runs the binary under `--json` over `config`, `password` in the
/// variable the configuration reads it from, its stdin closed.
fn run(config: &Path, password: &str, args: &[&str]) -> Output {
    let home = config.parent().unwrap();
    Command::new(env!("CARGO_BIN_EXE_unfog"))
        .arg("-c")
        .arg(config)
        .arg("--json")
        .args(args)
        .env("HOME", home)
        .env("XDG_CONFIG_HOME", home)
        .env("XDG_DATA_HOME", home)
        .env("UNFOG_TEST_PASSWORD", password)
        .stdin(Stdio::null())
        .output()
        .unwrap()
}

/// The JSON a run printed, failing unless it exited with `code`, naming
/// the arguments and the exit status alone.
fn json(out: &Output, code: i32, args: &[&str]) -> Value {
    assert_eq!(out.status.code(), Some(code), "unfog {args:?}");
    serde_json::from_slice(&out.stdout).unwrap()
}

mod anonymous {
    use tempfile::TempDir;

    use super::*;

    /// A user no Fastmail account bears, example.org being reserved
    /// (RFC 2606).
    const USER: &str = "alice@example.org";

    #[test]
    #[ignore = "requires network and --ignored"]
    fn caldav_account_check_refused() {
        let dir = TempDir::new().unwrap();
        let config = write_config(dir.path(), SERVER, USER, "UNFOG_TEST_PASSWORD");

        let args = ["account", "check"];
        let report = json(&run(&config, "made-up", &args), 3, &args);
        let row = &report["accounts"][0]["backends"][0];
        assert_eq!(row["backend"], "caldav");
        assert_eq!(row["ok"], false);
        assert!(row["error"].as_str().unwrap().contains(REFUSED));
    }

    #[test]
    #[ignore = "requires network and --ignored"]
    fn caldav_tasklist_list_refused() {
        let dir = TempDir::new().unwrap();
        let config = write_config(dir.path(), SERVER, USER, "UNFOG_TEST_PASSWORD");

        let args = ["tasklist", "list"];
        let failure = json(&run(&config, "made-up", &args), 1, &args);
        assert!(failure["error"].as_str().unwrap().contains(REFUSED));
    }
}

mod credentialed {
    use std::{
        env,
        sync::{Mutex, MutexGuard},
    };

    use tempfile::TempDir;

    use super::*;

    /// Held by every test for its length: they share one tasklist.
    static SERIAL: Mutex<()> = Mutex::new(());

    /// The long-lived tasklist the suite works in.
    const TASKLIST: &str = "pimalaya-live-unfog-tasks";

    /// The prefix of the summary of every task the suite owns.
    const OWNED: &str = "pimalaya-live-unfog ";

    /// The suite's account: a configuration over the server and the user
    /// the variables name, and the password to run it with.
    struct Live {
        _dir: TempDir,
        config: PathBuf,
        password: String,
        _serial: MutexGuard<'static, ()>,
    }

    impl Live {
        /// The account the variables name, the long-lived tasklist
        /// created when the server lists none of that id, and the tasks
        /// the suite owns cleared.
        fn new() -> Self {
            let serial = SERIAL
                .lock()
                .unwrap_or_else(|poisoned| poisoned.into_inner());
            let var = |name: &str| {
                env::var(name).unwrap_or_else(|_| panic!("set {name} to run this suite"))
            };
            let user = var("UNFOG_FASTMAIL_USER");
            let password = var("UNFOG_FASTMAIL_PASSWORD");
            let server = env::var("UNFOG_FASTMAIL_SERVER").unwrap_or_else(|_| SERVER.into());

            let dir = TempDir::new().unwrap();
            let config = write_config(dir.path(), &server, &user, "UNFOG_TEST_PASSWORD");
            let live = Self {
                _dir: dir,
                config,
                password,
                _serial: serial,
            };

            let args = ["tasklist", "list"];
            let listed = live.json(&args, 0);
            let tasklists = listed["tasklists"].as_array().unwrap();
            if !tasklists.iter().any(|tasklist| tasklist["id"] == TASKLIST) {
                live.json(&["tasklist", "create", TASKLIST, TASKLIST], 0);
            }

            live.clear();
            live
        }

        fn json(&self, args: &[&str], code: i32) -> Value {
            json(&run(&self.config, &self.password, args), code, args)
        }

        /// The tasks of the tasklist the suite owns, by id and summary.
        fn owned(&self) -> Vec<(String, Value)> {
            let listed = self.json(&["task", "list", "-l", TASKLIST], 0);
            let tasks = listed["tasks"].as_array().unwrap();
            let owned = tasks.iter().filter(|task| {
                let summary = task["summary"].as_str().unwrap_or_default();
                summary.starts_with(OWNED)
            });
            owned
                .map(|task| (task["uid"].as_str().unwrap().to_owned(), task.clone()))
                .collect()
        }

        /// Deletes every task the suite owns.
        fn clear(&self) {
            for (uid, _) in self.owned() {
                self.json(&["task", "delete", "-l", TASKLIST, &uid], 0);
            }
        }
    }

    impl Drop for Live {
        fn drop(&mut self) {
            if !std::thread::panicking() {
                self.clear();
            }
        }
    }

    #[test]
    #[ignore = "requires the Fastmail test account and --ignored"]
    fn caldav_account_check_answers() {
        let live = Live::new();

        let report = live.json(&["account", "check"], 0);
        let row = &report["accounts"][0]["backends"][0];
        assert_eq!(row["backend"], "caldav");
        assert_eq!(row["ok"], true);
    }

    /// A task added reads back, is marked done, and is deleted, each step
    /// read again from the server.
    #[test]
    #[ignore = "requires the Fastmail test account and --ignored"]
    fn a_task_round_trips() {
        let live = Live::new();
        let summary = format!("{OWNED}round trip");

        let add = ["task", "add", "-l", TASKLIST, "--summary", &summary];
        let added = live.json(&add, 0);
        assert_eq!(added["queued"], false);

        let owned = live.owned();
        assert_eq!(owned.len(), 1, "one owned task after the add");
        let (uid, task) = &owned[0];
        assert_eq!(task["summary"], summary.as_str());

        live.json(&["task", "done", "-l", TASKLIST, uid], 0);
        let read = live.json(&["task", "read", "-l", TASKLIST, uid], 0);
        assert_eq!(read["task"]["status"], "COMPLETED");

        live.json(&["task", "delete", "-l", TASKLIST, uid], 0);
        assert!(live.owned().is_empty(), "no owned task after the delete");
    }
}
