//! Time tracking over offline fixtures: vdir homes and pimdir stores in
//! temporary directories.

use clap::Parser;
use jiff::Timestamp;

use crate::{
    config::Config,
    testing::Kept,
    time::{
        collect,
        track::{StartCommand, StopCommand},
        worktime::WorktimeCommand,
    },
};

fn at(time: &str) -> Timestamp {
    format!("2026-10-28T{time}:00Z").parse().unwrap()
}

fn start(config: &Config, task: &str, time: &str) -> serde_json::Value {
    let mut printer = Kept::default();
    StartCommand::try_parse_from(["start", task])
        .unwrap()
        .execute_at(&mut printer, crate::testing::scope(config), at(time))
        .unwrap();
    printer.last().clone()
}

fn stop(config: &Config, time: &str) -> serde_json::Value {
    let mut printer = Kept::default();
    StopCommand::try_parse_from(["stop"])
        .unwrap()
        .execute_at(&mut printer, crate::testing::scope(config), at(time))
        .unwrap();
    printer.last().clone()
}

fn worktime(config: &Config, args: &[&str]) -> serde_json::Value {
    let report = WorktimeCommand::try_parse_from([&["worktime"], args].concat())
        .unwrap()
        .report(crate::testing::scope(config), at("23:00"))
        .unwrap();
    serde_json::to_value(report).unwrap()
}

/// The tasks running, by `UID`.
fn running(config: &Config) -> Vec<String> {
    let mut scope = crate::testing::scope(config);
    let mut uids: Vec<String> = collect(&mut scope)
        .unwrap()
        .running()
        .into_iter()
        .map(|found| found.entry.task)
        .collect();
    uids.sort();
    uids
}

#[cfg(feature = "vdir")]
mod vdir {
    use std::{fs, path::Path};

    use pimalaya_cli::error::code_of;

    use crate::time::track::StatusCommand;

    use super::*;
    use crate::{
        backend::Backend,
        error::ErrorCode,
        scope::Scope,
        testing::{config, gtd_fixture, timed, vdir_account, vdir_items},
    };

    /// An account over the GTD fixture, its time kept in the tasklist
    /// `time` of its home.
    fn account(dir: &Path) -> crate::config::AccountConfig {
        let home = dir.join("home");
        let account = vdir_account(&home, &["tasks", "time"]);
        if fs::read_dir(home.join("tasks")).unwrap().next().is_none() {
            vdir_items(&home, "tasks", &gtd_fixture());
        }
        timed(account, "time")
    }

    fn fixture(dir: &Path) -> Config {
        config(vec![("personal", account(dir))])
    }

    /// The bodies a directory holds.
    fn bodies(dir: &Path) -> Vec<String> {
        match fs::read_dir(dir) {
            Ok(entries) => entries
                .map(|entry| fs::read_to_string(entry.unwrap().path()).unwrap())
                .collect(),
            Err(_) => Vec::new(),
        }
    }

    /// A start adds an event without an end, the stop the finished entry
    /// beside it, and nothing is edited: the start's bytes stay as they
    /// were written until the next start or stop removes it, closed.
    #[test]
    fn a_start_and_a_stop_append_two_entries() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path());
        let time = dir.path().join("home/time");

        let started = start(&config, "next-1", "09:00");
        assert_eq!(started["started"]["task"], "next-1");
        assert_eq!(running(&config), ["next-1"]);
        let begun = bodies(&time);
        assert_eq!(begun.len(), 1);
        assert!(!begun[0].contains("DTEND"), "{}", begun[0]);
        assert!(
            begun[0].contains("UID:next-1-1793178000-start\r\n"),
            "{}",
            begun[0]
        );

        let stopped = stop(&config, "10:30");
        assert_eq!(stopped["stopped"][0]["seconds"], 5400);
        assert!(running(&config).is_empty());

        let kept = bodies(&time);
        assert_eq!(kept.len(), 2, "{kept:?}");
        assert!(kept.contains(&begun[0]), "{kept:?}");
        let finished = kept.iter().find(|body| body.contains("DTEND")).unwrap();
        assert!(finished.contains("UID:next-1-1793178000\r\n"), "{finished}");
        assert!(
            finished.contains("DTSTART:20261028T090000Z\r\n"),
            "{finished}"
        );
        assert!(
            finished.contains("DTEND:20261028T103000Z\r\n"),
            "{finished}"
        );
        assert!(finished.contains("TRANSP:TRANSPARENT\r\n"), "{finished}");
        assert!(finished.contains("RELATED-TO:next-1\r\n"), "{finished}");

        let report = worktime(&config, &[]);
        assert_eq!(report["seconds"], 5400);
        assert_eq!(report["tasks"][0]["uid"], "next-1");
        assert_eq!(report["categories"][0]["category"], "home");

        start(&config, "next-2", "11:00");
        let swept = bodies(&time);
        assert_eq!(swept.len(), 2, "{swept:?}");
        assert!(!swept.contains(&begun[0]), "{swept:?}");
        assert!(swept.contains(finished), "{swept:?}");
        assert_eq!(running(&config), ["next-2"]);
    }

    /// A stop that ran to its end and died before answering left the
    /// finished entry: the start it closes no longer runs, so the stop
    /// run again writes nothing twice.
    #[test]
    fn a_stop_run_again_writes_nothing_twice() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path());

        start(&config, "next-1", "09:00");
        stop(&config, "10:00");
        let again = stop(&config, "10:05");

        assert!(again["stopped"].as_array().unwrap().is_empty(), "{again}");
        let finished: Vec<String> = bodies(&dir.path().join("home/time"))
            .into_iter()
            .filter(|body| body.contains("DTEND"))
            .collect();
        assert_eq!(finished.len(), 1, "{finished:?}");
        assert_eq!(worktime(&config, &[])["seconds"], 3600);
    }

    /// A start another machine wrote, which a sync brought, runs here:
    /// `task status` lists it and a stop closes it.
    #[test]
    fn a_start_from_another_machine_runs_here() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path());
        let start = at("08:00");
        let begun = crate::time::entry::event(
            &crate::time::entry::start_uid("next-1", start),
            "next-1",
            "Paint the hallway",
            start,
            None,
            start,
        );
        fs::write(dir.path().join("home/time/elsewhere.ics"), begun).unwrap();

        let mut printer = Kept::default();
        StatusCommand
            .execute(&mut printer, crate::testing::scope(&config))
            .unwrap();
        assert_eq!(printer.last()["running"][0]["task"], "next-1");

        let stopped = stop(&config, "09:00");
        assert_eq!(stopped["stopped"][0]["seconds"], 3600);
        assert!(running(&config).is_empty());
    }

    /// One task runs per person: a start in one account stops what runs
    /// in another.
    #[test]
    fn a_start_stops_the_running_entry() {
        let dir = tempfile::tempdir().unwrap();
        let other = tempfile::tempdir().unwrap();
        let config = config(vec![
            ("personal", account(dir.path())),
            ("work", {
                let home = other.path().join("home");
                let account = vdir_account(&home, &["tasks", "time"]);
                vdir_items(
                    &home,
                    "tasks",
                    &[crate::testing::task("work-1", "SUMMARY:Review the PR\r\n")],
                );
                timed(account, "time")
            }),
        ]);

        start(&config, "next-1", "09:00");
        let started = start(&config, "work-1", "10:00");

        assert_eq!(started["stopped"][0]["task"], "next-1");
        assert_eq!(started["stopped"][0]["seconds"], 3600);
        assert_eq!(running(&config), ["work-1"]);
        assert_eq!(bodies(&other.path().join("home/time")).len(), 1);

        let mut printer = Kept::default();
        let again = StartCommand::try_parse_from(["start", "work-1"])
            .unwrap()
            .execute_at(&mut printer, crate::testing::scope(&config), at("10:05"));
        assert!(again.unwrap_err().to_string().contains("runs since"));

        let stopped = stop(&config, "10:30");
        assert_eq!(stopped["stopped"][0]["task"], "work-1");
        assert_eq!(worktime(&config, &[])["seconds"], 5400);
    }

    /// A meeting relating to a document, sharing `time.collection`.
    const MEETING: &str = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//other//client//EN\r\n\
        BEGIN:VEVENT\r\nUID:meeting-1\r\nDTSTAMP:20261027T080000Z\r\n\
        DTSTART:20261027T090000Z\r\nDURATION:PT1H\r\nSUMMARY:Agenda review\r\n\
        RELATED-TO:agenda-doc-42\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n";

    /// An event that is not one of unfog's entries is never read as one,
    /// nor rewritten nor removed by a start or a stop.
    #[test]
    fn a_meeting_in_the_time_collection_is_left_alone() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path());
        let path = dir.path().join("home/time/meeting.ics");
        fs::write(&path, MEETING).unwrap();
        let foreign = MEETING
            .replace("meeting-1", "meeting-2")
            .replace("DURATION:PT1H\r\n", "TRANSP:TRANSPARENT\r\n");
        let foreign_path = dir.path().join("home/time/foreign.ics");
        fs::write(&foreign_path, &foreign).unwrap();

        assert!(running(&config).is_empty());

        let started = start(&config, "next-1", "09:00");
        assert!(started["stopped"].as_array().unwrap().is_empty());
        stop(&config, "10:00");
        start(&config, "next-2", "11:00");
        stop(&config, "11:30");

        assert_eq!(fs::read_to_string(&path).unwrap(), MEETING);
        assert_eq!(fs::read_to_string(&foreign_path).unwrap(), foreign);
        assert_eq!(worktime(&config, &[])["seconds"], 5400);
    }

    /// A VJOURNAL is no time entry, the shape 1.x logged and a `journal`
    /// strategy once wrote: it runs nothing, counts nothing and keeps its
    /// bytes.
    #[test]
    fn a_journal_counts_nothing() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path());
        let journal = "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//other//client//EN\r\n\
            BEGIN:VJOURNAL\r\nUID:mark-1\r\nDTSTAMP:20261028T090000Z\r\n\
            DTSTART:20261028T090000Z\r\nCATEGORIES:start\r\nRELATED-TO:next-1\r\n\
            END:VJOURNAL\r\nEND:VCALENDAR\r\n";
        let path = dir.path().join("home/time/mark.ics");
        fs::write(&path, journal).unwrap();

        assert!(running(&config).is_empty());
        assert_eq!(worktime(&config, &[])["seconds"], 0);
        start(&config, "next-1", "10:00");
        stop(&config, "10:30");
        start(&config, "next-2", "11:00");
        assert_eq!(fs::read_to_string(&path).unwrap(), journal);
    }

    /// A `DURATION` ends an entry as a `DTEND` does.
    #[test]
    fn an_entry_ended_by_a_duration_is_finished() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path());
        let entry = MEETING
            .replace("RELATED-TO:agenda-doc-42", "RELATED-TO:next-1")
            .replace(
                "DURATION:PT1H\r\n",
                "DURATION:PT1H\r\nTRANSP:TRANSPARENT\r\n",
            );
        fs::write(dir.path().join("home/time/entry.ics"), entry).unwrap();

        assert!(running(&config).is_empty());
        assert_eq!(worktime(&config, &[])["seconds"], 3600);
    }

    #[test]
    fn worktime_folds_the_categories() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path());
        fs::write(
            dir.path().join("home/tasks/cased.ics"),
            crate::testing::task("cased-1", "SUMMARY:Plan Q4\r\nCATEGORIES:Work,WORK\r\n"),
        )
        .unwrap();

        start(&config, "next-2", "09:00");
        start(&config, "cased-1", "10:00");
        stop(&config, "10:30");

        let report = worktime(&config, &[]);
        let work: Vec<&serde_json::Value> = report["categories"]
            .as_array()
            .unwrap()
            .iter()
            .filter(|row| {
                row["category"]
                    .as_str()
                    .unwrap()
                    .eq_ignore_ascii_case("work")
            })
            .collect();
        assert_eq!(work.len(), 1, "{report}");
        assert_eq!(work[0]["seconds"], 3600 + 1800, "{report}");
    }

    /// A running start counts up to the report's instant.
    #[test]
    fn worktime_counts_a_running_start_up_to_now() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path());

        start(&config, "next-1", "22:00");
        assert_eq!(worktime(&config, &[])["seconds"], 3600);
    }

    /// `time.account` keeps the entries in another account's calendar,
    /// reached even while `-a` narrows the scope to the task's account.
    #[test]
    fn time_entries_live_in_the_account_time_account_names() {
        let dir = tempfile::tempdir().unwrap();
        let mut personal = account(dir.path());
        personal.time.account = Some("calendars".into());
        let calendars = vdir_account(&dir.path().join("other"), &["time"]);
        let config = config(vec![("personal", personal), ("calendars", calendars)]);
        let narrowed = || Scope::new(config.clone(), Some("personal"), Backend::Auto).unwrap();

        StartCommand::try_parse_from(["start", "next-1"])
            .unwrap()
            .execute_at(&mut Kept::default(), narrowed(), at("09:00"))
            .unwrap();
        StopCommand::try_parse_from(["stop"])
            .unwrap()
            .execute_at(&mut Kept::default(), narrowed(), at("09:45"))
            .unwrap();

        assert!(bodies(&dir.path().join("home/time")).is_empty());
        let kept = bodies(&dir.path().join("other/time"));
        assert_eq!(kept.len(), 2);
        assert!(
            kept.iter()
                .all(|body| body.contains("RELATED-TO:next-1\r\n"))
        );

        let report = WorktimeCommand::try_parse_from(["worktime"])
            .unwrap()
            .report(narrowed(), at("23:00"))
            .unwrap();
        assert_eq!(serde_json::to_value(report).unwrap()["seconds"], 2700);
        assert_eq!(worktime(&config, &[])["seconds"], 2700);
    }

    /// Time is kept in a calendar of a backend alone: an account naming
    /// none refuses a start, coded, and nothing is written anywhere.
    #[test]
    fn tracking_time_needs_a_time_collection() {
        let dir = tempfile::tempdir().unwrap();
        let mut config = fixture(dir.path());
        config.accounts.get_mut("personal").unwrap().time.collection = None;

        let err = StartCommand::try_parse_from(["start", "next-1"])
            .unwrap()
            .execute_at(
                &mut Kept::default(),
                crate::testing::scope(&config),
                at("09:00"),
            )
            .unwrap_err();
        assert_eq!(
            code_of(&err),
            Some(ErrorCode::TimeCollectionMissing),
            "{err:#}"
        );
        assert!(err.to_string().contains("time.collection"), "{err}");
        assert!(bodies(&dir.path().join("home/time")).is_empty());
        assert!(running(&config).is_empty());
    }
}

#[cfg(feature = "pimdir")]
mod pimdir {
    use io_pimdir::client::{TIME_COLLECTION, reader::PimdirReader};

    use super::*;
    use crate::testing::{config, gtd_fixture, pimdir_account, timed};

    /// The bodies of the creates `collection` queued.
    fn queued(root: &std::path::Path, collection: &str) -> Vec<String> {
        let reader = PimdirReader::open(root).unwrap();
        reader
            .pending_creates(collection)
            .unwrap()
            .into_iter()
            .map(|pending| {
                let hash = pending.action.object_hash().unwrap().clone();
                String::from_utf8(reader.blobs().get(&hash).unwrap().unwrap()).unwrap()
            })
            .collect()
    }

    /// The kinds of the actions the queue of `collection` holds.
    fn pending(root: &std::path::Path, collection: &str) -> Vec<String> {
        let reader = PimdirReader::open(root).unwrap();
        reader
            .pending_actions(collection)
            .unwrap()
            .into_iter()
            .map(|pending| pending.action.kind().to_owned())
            .collect()
    }

    /// A start and a stop with no sync between are two queued adds,
    /// counted at once, and unfog never writes the store as its owner:
    /// nothing lands in the local time collection a former strategy kept.
    #[test]
    fn a_start_and_a_stop_on_pimdir_need_no_sync() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let config = config(vec![("personal", timed(account, "cal"))]);

        start(&config, "next-1", "09:00");
        assert_eq!(running(&config), ["next-1"]);

        let started = start(&config, "next-2", "10:00");
        assert_eq!(started["stopped"][0]["task"], "next-1");
        assert_eq!(running(&config), ["next-2"]);

        let stopped = stop(&config, "10:30");
        assert_eq!(stopped["stopped"][0]["task"], "next-2");
        assert!(running(&config).is_empty());

        let queued = queued(dir.path(), "cal");
        assert_eq!(queued.len(), 4, "{queued:?}");
        assert_eq!(
            queued.iter().filter(|body| body.contains("DTEND:")).count(),
            2,
            "{queued:?}"
        );
        assert_eq!(pending(dir.path(), "cal"), ["add", "add", "add", "add"]);
        assert_eq!(worktime(&config, &[])["seconds"], 3600 + 1800);

        let reader = PimdirReader::open(dir.path()).unwrap();
        assert!(
            reader
                .list_summaries(TIME_COLLECTION, None, 10)
                .unwrap()
                .is_empty()
        );
    }

    /// A closed start is removed only once a sync applied both it and
    /// its finished entry: a remove of a queued create cannot be staged.
    #[test]
    fn a_closed_start_is_swept_once_both_are_synced() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let config = config(vec![("personal", timed(account, "cal"))]);

        start(&config, "next-1", "09:00");
        stop(&config, "10:00");
        start(&config, "next-2", "10:30");
        assert_eq!(pending(dir.path(), "cal"), ["add", "add", "add"]);

        crate::testing::drain(dir.path());
        stop(&config, "11:00");

        assert_eq!(pending(dir.path(), "cal"), ["add", "remove"]);
        assert_eq!(worktime(&config, &[])["seconds"], 3600 + 1800);

        crate::testing::drain(dir.path());
        assert!(running(&config).is_empty());
        assert!(
            stop(&config, "11:05")["stopped"]
                .as_array()
                .unwrap()
                .is_empty()
        );
        assert_eq!(pending(dir.path(), "cal"), ["remove"]);

        crate::testing::drain(dir.path());
        assert!(running(&config).is_empty());
        assert_eq!(worktime(&config, &[])["seconds"], 3600 + 1800);
    }
}
