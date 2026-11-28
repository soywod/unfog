//! Time tracking over offline fixtures: vdir homes and pimdir stores in
//! temporary directories.

use clap::Parser;
use jiff::Timestamp;

use crate::{
    config::Config,
    testing::Kept,
    time::{
        collect,
        migrate::TimeMigrateCommand,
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

/// The tasks whose entries run, by `UID`.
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

    use super::*;
    use crate::{
        backend::Backend,
        config::TimeStrategy,
        scope::Scope,
        testing::{config, gtd_fixture, timed, vdir_account, vdir_items},
    };

    /// An account over the GTD fixture, its time kept by `strategy`, its
    /// `time.collection` the tasklist `time`, its local directory beside.
    fn account(dir: &Path, strategy: TimeStrategy) -> crate::config::AccountConfig {
        let home = dir.join("home");
        let account = vdir_account(&home, &["tasks", "time"]);
        if fs::read_dir(home.join("tasks")).unwrap().next().is_none() {
            vdir_items(&home, "tasks", &gtd_fixture());
        }
        timed(account, strategy, Some("time"), &dir.join("local"))
    }

    fn fixture(dir: &Path, strategy: TimeStrategy) -> Config {
        config(vec![("personal", account(dir, strategy))])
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

    #[test]
    fn each_strategy_round_trips() {
        for strategy in [
            TimeStrategy::Local,
            TimeStrategy::Event,
            TimeStrategy::Journal,
        ] {
            let dir = tempfile::tempdir().unwrap();
            let config = fixture(dir.path(), strategy);

            let started = start(&config, "next-1", "09:00");
            assert_eq!(started["started"]["task"], "next-1", "{strategy}");
            assert_eq!(running(&config), ["next-1"], "{strategy}");

            let stopped = stop(&config, "10:30");
            assert_eq!(stopped["stopped"][0]["seconds"], 5400, "{strategy}");
            assert!(running(&config).is_empty(), "{strategy}");

            let report = worktime(&config, &[]);
            assert_eq!(report["seconds"], 5400, "{strategy}");
            assert_eq!(report["tasks"][0]["uid"], "next-1", "{strategy}");
            assert_eq!(report["categories"][0]["category"], "home", "{strategy}");

            let local = bodies(&dir.path().join("local"));
            let synced = bodies(&dir.path().join("home/time"));

            match strategy {
                TimeStrategy::Local => {
                    assert_eq!(local.len(), 1);
                    assert!(synced.is_empty());
                    assert!(local[0].contains("BEGIN:VEVENT\r\n"), "{}", local[0]);
                    assert!(
                        local[0].contains("DTEND:20261028T103000Z\r\n"),
                        "{}",
                        local[0]
                    );
                    assert!(local[0].contains("TRANSP:TRANSPARENT\r\n"), "{}", local[0]);
                    assert!(local[0].contains("RELATED-TO:next-1\r\n"), "{}", local[0]);
                }
                TimeStrategy::Event => {
                    assert!(local.is_empty());
                    assert_eq!(synced.len(), 1);
                    assert!(synced[0].contains("DTEND:20261028T103000Z\r\n"));
                }
                TimeStrategy::Journal => {
                    assert!(local.is_empty());
                    assert_eq!(synced.len(), 2);
                    assert!(
                        synced
                            .iter()
                            .all(|body| body.contains("BEGIN:VJOURNAL\r\n"))
                    );
                    assert!(
                        synced
                            .iter()
                            .any(|body| body.contains("CATEGORIES:start\r\n"))
                    );
                    assert!(
                        synced
                            .iter()
                            .any(|body| body.contains("CATEGORIES:stop\r\n"))
                    );
                }
            }
        }
    }

    /// One entry runs per person: a start in one account stops what runs
    /// in another, whatever their strategies.
    #[test]
    fn a_start_stops_the_running_entry() {
        let dir = tempfile::tempdir().unwrap();
        let other = tempfile::tempdir().unwrap();
        let config = config(vec![
            ("personal", account(dir.path(), TimeStrategy::Local)),
            ("work", {
                let home = other.path().join("home");
                let account = vdir_account(&home, &["tasks", "time"]);
                vdir_items(
                    &home,
                    "tasks",
                    &[crate::testing::task("work-1", "SUMMARY:Review the PR\r\n")],
                );
                timed(
                    account,
                    TimeStrategy::Journal,
                    Some("time"),
                    &other.path().join("local"),
                )
            }),
        ]);

        start(&config, "next-1", "09:00");
        let started = start(&config, "work-1", "10:00");

        assert_eq!(started["stopped"][0]["task"], "next-1");
        assert_eq!(started["stopped"][0]["seconds"], 3600);
        assert_eq!(running(&config), ["work-1"]);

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
    /// nor rewritten by a start or a stop.
    #[test]
    fn a_meeting_in_the_time_collection_is_left_alone() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path(), TimeStrategy::Event);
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

        assert_eq!(fs::read_to_string(&path).unwrap(), MEETING);
        assert_eq!(fs::read_to_string(&foreign_path).unwrap(), foreign);
        assert_eq!(worktime(&config, &[])["seconds"], 3600);
    }

    /// A `DURATION` ends an entry as a `DTEND` does.
    #[test]
    fn an_entry_ended_by_a_duration_is_finished() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path(), TimeStrategy::Event);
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

    /// The entries written under three strategies, one after another.
    fn three_strategies(dir: &Path) -> Config {
        let local = fixture(dir, TimeStrategy::Local);
        start(&local, "next-1", "09:00");
        stop(&local, "10:00");

        let event = fixture(dir, TimeStrategy::Event);
        start(&event, "next-2", "11:00");
        stop(&event, "11:30");

        let journal = fixture(dir, TimeStrategy::Journal);
        start(&journal, "next-1", "14:00");
        stop(&journal, "14:15");

        journal
    }

    #[test]
    fn worktime_sums_across_strategies() {
        let dir = tempfile::tempdir().unwrap();
        let config = three_strategies(dir.path());

        let report = worktime(&config, &[]);
        assert_eq!(report["seconds"], 3600 + 1800 + 900);
        assert_eq!(report["tasks"][0]["uid"], "next-1");
        assert_eq!(report["tasks"][0]["seconds"], 4500);
        assert_eq!(report["tasks"][1]["seconds"], 1800);

        let categories: Vec<(String, i64)> = report["categories"]
            .as_array()
            .unwrap()
            .iter()
            .map(|row| {
                (
                    row["category"].as_str().unwrap().to_owned(),
                    row["seconds"].as_i64().unwrap(),
                )
            })
            .collect();
        assert_eq!(
            categories,
            [
                ("home".to_owned(), 4500),
                ("q3".to_owned(), 1800),
                ("work".to_owned(), 1800)
            ]
        );

        assert_eq!(worktime(&config, &["-C", "Work"])["seconds"], 1800);
        assert_eq!(
            worktime(
                &config,
                &[
                    "--since",
                    "2026-10-28T09:30:00Z",
                    "--until",
                    "2026-10-28T14:05:00Z"
                ]
            )["seconds"],
            1800 + 1800 + 300
        );
    }

    #[test]
    fn a_migration_moves_every_entry_and_keeps_the_worktime() {
        let dir = tempfile::tempdir().unwrap();
        let config = three_strategies(dir.path());
        let before = worktime(&config, &[]);

        let mut printer = Kept::default();
        TimeMigrateCommand::try_parse_from(["migrate", "--to", "event"])
            .unwrap()
            .execute_at(&mut printer, crate::testing::scope(&config), at("22:00"))
            .unwrap();
        assert_eq!(printer.last()["moved"], 2);
        assert_eq!(printer.last()["kept"], 1);

        assert!(bodies(&dir.path().join("local")).is_empty());
        let synced = bodies(&dir.path().join("home/time"));
        assert_eq!(synced.len(), 3);
        assert!(synced.iter().all(|body| body.contains("BEGIN:VEVENT\r\n")));

        let after = worktime(&config, &[]);
        assert_eq!(after["seconds"], before["seconds"]);
        assert_eq!(after["tasks"], before["tasks"]);
    }

    /// A migration cut short after its copy, before its removal, resumes
    /// without a second copy.
    #[test]
    fn a_migration_cut_short_resumes() {
        let dir = tempfile::tempdir().unwrap();
        let config = three_strategies(dir.path());
        let before = worktime(&config, &[]);

        let local = dir.path().join("local");
        let copied = fs::read_dir(&local).unwrap().next().unwrap().unwrap();
        fs::copy(copied.path(), dir.path().join("home/time/copied.ics")).unwrap();
        assert_eq!(worktime(&config, &[])["seconds"], before["seconds"]);

        let mut printer = Kept::default();
        TimeMigrateCommand::try_parse_from(["migrate", "--to", "event"])
            .unwrap()
            .execute_at(&mut printer, crate::testing::scope(&config), at("22:00"))
            .unwrap();

        assert!(bodies(&local).is_empty());
        let synced = bodies(&dir.path().join("home/time"));
        assert_eq!(synced.len(), 3, "{synced:#?}");
        assert_eq!(worktime(&config, &[])["seconds"], before["seconds"]);

        // NOTE: run again, a migration finds everything in place.
        let mut printer = Kept::default();
        TimeMigrateCommand::try_parse_from(["migrate", "--to", "event"])
            .unwrap()
            .execute_at(&mut printer, crate::testing::scope(&config), at("22:30"))
            .unwrap();
        assert_eq!(printer.last()["moved"], 0);
        assert_eq!(printer.last()["kept"], 3);
        assert_eq!(bodies(&dir.path().join("home/time")).len(), 3);
    }

    /// Two spellings of a category are one row of the report.
    #[test]
    fn worktime_folds_the_categories() {
        let dir = tempfile::tempdir().unwrap();
        let config = fixture(dir.path(), TimeStrategy::Local);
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

    /// `time.account` keeps the entries in another account's calendar,
    /// reached even while `-a` narrows the scope to the task's account.
    #[test]
    fn time_entries_live_in_the_account_time_account_names() {
        let dir = tempfile::tempdir().unwrap();
        let mut personal = account(dir.path(), TimeStrategy::Event);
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
        assert!(bodies(&dir.path().join("local")).is_empty());
        let kept = bodies(&dir.path().join("other/time"));
        assert_eq!(kept.len(), 1);
        assert!(kept[0].contains("RELATED-TO:next-1\r\n"), "{}", kept[0]);

        let report = WorktimeCommand::try_parse_from(["worktime"])
            .unwrap()
            .report(narrowed(), at("23:00"))
            .unwrap();
        assert_eq!(serde_json::to_value(report).unwrap()["seconds"], 2700);
        assert_eq!(worktime(&config, &[])["seconds"], 2700);
    }

    #[test]
    fn the_event_strategy_needs_a_collection() {
        let dir = tempfile::tempdir().unwrap();
        let mut config = fixture(dir.path(), TimeStrategy::Event);
        config.accounts.get_mut("personal").unwrap().time.collection = None;

        let err = StartCommand::try_parse_from(["start", "next-1"])
            .unwrap()
            .execute_at(
                &mut Kept::default(),
                crate::testing::scope(&config),
                at("09:00"),
            )
            .unwrap_err();
        assert!(err.to_string().contains("time.collection"), "{err}");
    }
}

#[cfg(feature = "pimdir")]
mod pimdir {
    use io_pimdir::client::{TIME_COLLECTION, reader::PimdirReader};
    use pimalaya_cli::error::code_of;

    use super::*;
    use crate::{
        config::TimeStrategy,
        error::ErrorCode,
        testing::{config, gtd_fixture, pimdir_account, timed},
    };

    /// The local strategy on pimdir keeps its entries in the store's local
    /// time collection, written by the owner and never queued for a sync.
    #[test]
    fn the_local_strategy_writes_the_pimdir_time_collection() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let config = config(vec![(
            "personal",
            timed(
                account,
                TimeStrategy::Local,
                None,
                &dir.path().join("unused"),
            ),
        )]);

        start(&config, "next-1", "09:00");
        assert_eq!(running(&config), ["next-1"]);
        stop(&config, "10:30");

        let reader = PimdirReader::open(dir.path()).unwrap();
        let items = reader.list_summaries(TIME_COLLECTION, None, 10).unwrap();
        assert_eq!(items.len(), 1);
        assert!(reader.list_pending_actions().unwrap().is_empty());
        assert!(
            reader
                .collection_sources(TIME_COLLECTION)
                .unwrap()
                .is_empty()
        );
        let body = reader
            .blobs()
            .get(items[0].object.as_ref().unwrap())
            .unwrap()
            .unwrap();
        let body = String::from_utf8(body).unwrap();
        assert!(body.contains("DTEND:20261028T103000Z\r\n"), "{body}");
        assert!(!dir.path().join("unused").exists());

        assert_eq!(worktime(&config, &[])["seconds"], 5400);
    }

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

    /// Under a strategy writing to a synced calendar, a running entry
    /// waits in the local time collection, so a start is seen before any
    /// sync, and only finished entries are queued.
    #[test]
    fn a_running_entry_on_pimdir_is_seen_before_any_sync() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let config = config(vec![(
            "personal",
            timed(
                account,
                TimeStrategy::Event,
                Some("cal"),
                &dir.path().join("unused"),
            ),
        )]);

        start(&config, "next-1", "09:00");
        assert_eq!(running(&config), ["next-1"]);
        assert!(queued(dir.path(), "cal").is_empty());

        let started = start(&config, "next-2", "10:00");
        assert_eq!(started["stopped"][0]["task"], "next-1");
        assert_eq!(running(&config), ["next-2"]);

        let stopped = stop(&config, "10:30");
        assert_eq!(stopped["stopped"][0]["task"], "next-2");
        assert!(running(&config).is_empty());

        let queued = queued(dir.path(), "cal");
        assert_eq!(queued.len(), 2, "{queued:?}");
        assert!(
            queued.iter().all(|body| body.contains("DTEND:")),
            "{queued:?}"
        );

        // NOTE: each stop staged an add superseding the running entry,
        // which reads as gone once the queue is folded in.
        let reader = PimdirReader::open(dir.path()).unwrap().with_pending();
        assert!(
            reader
                .list_summaries(TIME_COLLECTION, None, 10)
                .unwrap()
                .is_empty()
        );

        assert_eq!(worktime(&config, &[])["seconds"], 3600 + 1800);

        // NOTE: a second stop finds nothing running, and a sync applying
        // the queue leaves the worktime as it was.
        assert!(
            stop(&config, "11:00")["stopped"]
                .as_array()
                .unwrap()
                .is_empty()
        );
        crate::testing::drain(dir.path());
        assert_eq!(worktime(&config, &[])["seconds"], 3600 + 1800);
    }

    /// The `UID` of the one entry of the local time collection.
    fn local_uid(root: &std::path::Path) -> String {
        let reader = PimdirReader::open(root).unwrap();
        let items = reader.list_summaries(TIME_COLLECTION, None, 10).unwrap();
        assert_eq!(items.len(), 1);
        let body = reader
            .blobs()
            .get(items[0].object.as_ref().unwrap())
            .unwrap()
            .unwrap();
        crate::time::entry::uid_of(&body).unwrap()
    }

    /// Runs `migrate`, answering its JSON output and the text it prints.
    fn migrate(config: &Config, to: &str) -> anyhow::Result<(serde_json::Value, String)> {
        let mut printer = Kept::default();
        TimeMigrateCommand::try_parse_from(["migrate", "--to", to])
            .unwrap()
            .execute_at(&mut printer, crate::testing::scope(config), at("22:00"))?;
        Ok((printer.last().clone(), printer.last_text().to_owned()))
    }

    /// A migration into a pimdir calendar moves an entry of the store as
    /// one add superseding it: an add the owner parks removes nothing.
    #[test]
    fn a_parked_migration_keeps_the_entry() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let local = config(vec![(
            "personal",
            timed(
                account.clone(),
                TimeStrategy::Local,
                Some("cal"),
                dir.path(),
            ),
        )]);
        start(&local, "next-1", "09:00");
        stop(&local, "10:30");
        let uid = local_uid(dir.path());

        let event = config(vec![(
            "personal",
            timed(account, TimeStrategy::Event, Some("cal"), dir.path()),
        )]);
        let (_, text) = migrate(&event, "event").unwrap();
        assert!(text.contains("1 entries are queued"), "{text}");
        assert_eq!(worktime(&event, &[])["seconds"], 5400);

        crate::testing::unread(dir.path(), "cal", &uid);
        crate::testing::drain(dir.path());
        let reader = PimdirReader::open(dir.path()).unwrap();
        assert_eq!(reader.parked_actions().unwrap().len(), 1);
        assert_eq!(worktime(&event, &[])["seconds"], 5400);
    }

    /// A migration onto a `UID` the calendar holds is refused before it is
    /// staged, the entry left where it was.
    #[test]
    fn a_migration_onto_a_held_uid_is_refused() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let local = config(vec![(
            "personal",
            timed(
                account.clone(),
                TimeStrategy::Local,
                Some("cal"),
                dir.path(),
            ),
        )]);
        start(&local, "next-1", "09:00");
        stop(&local, "10:30");
        crate::testing::unread(dir.path(), "cal", &local_uid(dir.path()));

        let event = config(vec![(
            "personal",
            timed(account, TimeStrategy::Event, Some("cal"), dir.path()),
        )]);
        let err = migrate(&event, "event").unwrap_err();
        assert_eq!(code_of(&err), Some(ErrorCode::Pimdir("item-duplicate")));
        assert!(format!("{err:#}").contains("it was left in"), "{err:#}");
        assert!(queued(dir.path(), "cal").is_empty());
        assert_eq!(worktime(&event, &[])["seconds"], 5400);
    }

    /// A migration into a pimdir calendar lands at the next sync, the
    /// local time collection emptied by it.
    #[test]
    fn a_migration_into_a_pimdir_calendar_lands_at_the_sync() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let local = config(vec![(
            "personal",
            timed(
                account.clone(),
                TimeStrategy::Local,
                Some("cal"),
                dir.path(),
            ),
        )]);
        start(&local, "next-1", "09:00");
        stop(&local, "10:30");

        let event = config(vec![(
            "personal",
            timed(account, TimeStrategy::Event, Some("cal"), dir.path()),
        )]);
        let (migrated, text) = migrate(&event, "event").unwrap();
        assert_eq!(migrated["moved"], 0, "{migrated}");
        assert!(migrated.get("queued").is_none(), "{migrated}");
        assert!(text.contains("1 entries are queued"), "{text}");
        assert_eq!(worktime(&event, &[])["seconds"], 5400);

        // NOTE: a second run before the sync moves nothing twice.
        let (_, again) = migrate(&event, "event").unwrap();
        assert!(again.contains("1 entries are queued"), "{again}");
        assert_eq!(queued(dir.path(), "cal").len(), 1);

        crate::testing::drain(dir.path());
        let reader = PimdirReader::open(dir.path()).unwrap();
        assert!(reader.parked_actions().unwrap().is_empty());
        assert!(
            reader
                .list_summaries(TIME_COLLECTION, None, 10)
                .unwrap()
                .is_empty()
        );
        assert_eq!(worktime(&event, &[])["seconds"], 5400);

        let (landed, _) = migrate(&event, "event").unwrap();
        assert_eq!(landed["kept"], 1, "{landed}");
    }

    /// A stop whose finished entry the owner parks keeps the entry
    /// running where it was.
    #[test]
    fn a_parked_stop_keeps_the_running_entry() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let config = config(vec![(
            "personal",
            timed(account, TimeStrategy::Event, Some("cal"), dir.path()),
        )]);
        start(&config, "next-1", "09:00");
        let uid = local_uid(dir.path());

        stop(&config, "10:30");
        assert!(running(&config).is_empty());

        crate::testing::unread(dir.path(), "cal", &uid);
        crate::testing::drain(dir.path());
        let reader = PimdirReader::open(dir.path()).unwrap();
        assert_eq!(reader.parked_actions().unwrap().len(), 1);
        assert_eq!(running(&config), ["next-1"]);
    }

    /// A stop whose finished entry names a `UID` the calendar holds is
    /// refused before it is staged, the entry still running.
    #[test]
    fn a_stop_onto_a_held_uid_is_refused() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let config = config(vec![(
            "personal",
            timed(account, TimeStrategy::Event, Some("cal"), dir.path()),
        )]);
        start(&config, "next-1", "09:00");
        crate::testing::unread(dir.path(), "cal", &local_uid(dir.path()));

        let err = StopCommand::try_parse_from(["stop"])
            .unwrap()
            .execute_at(
                &mut Kept::default(),
                crate::testing::scope(&config),
                at("10:30"),
            )
            .unwrap_err();
        assert_eq!(code_of(&err), Some(ErrorCode::Pimdir("item-duplicate")));
        assert!(queued(dir.path(), "cal").is_empty());
        assert_eq!(running(&config), ["next-1"]);
    }

    /// A stop under `journal` on pimdir stages the start superseding the
    /// running entry, then the stop; the sync lands the pair.
    #[test]
    fn a_stop_into_a_pimdir_journal_lands_the_pair() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let config = config(vec![(
            "personal",
            timed(account, TimeStrategy::Journal, Some("cal"), dir.path()),
        )]);
        start(&config, "next-1", "09:00");
        stop(&config, "10:30");

        assert!(running(&config).is_empty());
        assert_eq!(queued(dir.path(), "cal").len(), 2);
        assert_eq!(worktime(&config, &[])["seconds"], 5400);

        crate::testing::drain(dir.path());
        let reader = PimdirReader::open(dir.path()).unwrap();
        assert!(reader.parked_actions().unwrap().is_empty());
        assert!(
            reader
                .list_summaries(TIME_COLLECTION, None, 10)
                .unwrap()
                .is_empty()
        );
        assert!(running(&config).is_empty());
        assert_eq!(worktime(&config, &[])["seconds"], 5400);
    }

    /// A conversion between an event and a journal pair cannot ride one
    /// superseding add, so into a pimdir calendar it is refused whole.
    #[test]
    fn a_conversion_into_a_pimdir_calendar_is_refused() {
        let dir = tempfile::tempdir().unwrap();
        let account = pimdir_account(dir.path(), &["cal"], &gtd_fixture());
        let config = config(vec![(
            "personal",
            timed(account, TimeStrategy::Local, Some("cal"), dir.path()),
        )]);
        start(&config, "next-1", "09:00");
        stop(&config, "10:30");

        let err = migrate(&config, "journal").unwrap_err().to_string();
        assert!(err.contains("nothing was moved"), "{err}");
        assert!(queued(dir.path(), "cal").is_empty());
        assert_eq!(worktime(&config, &[])["seconds"], 5400);
    }
}

#[cfg(all(feature = "vdir", feature = "pimdir"))]
mod across {
    use super::*;
    use crate::{
        config::TimeStrategy,
        testing::{config, gtd_fixture, pimdir_account, timed, vdir_account, vdir_items},
    };

    /// An entry of a vdir directory cannot ride a superseding add into a
    /// pimdir calendar, and its copy there would only be queued: the
    /// migration is refused before anything is written.
    #[test]
    fn a_migration_from_outside_the_store_into_it_is_refused() {
        let dir = tempfile::tempdir().unwrap();
        let home = dir.path().join("home");
        let vdir = vdir_account(&home, &["tasks"]);
        vdir_items(&home, "tasks", &gtd_fixture());
        let store = dir.path().join("store");
        let pimdir = pimdir_account(&store, &["cal"], &[]);

        let mut vdir = timed(
            vdir,
            TimeStrategy::Local,
            Some("cal"),
            &dir.path().join("local"),
        );
        vdir.time.account = Some("store".into());
        let config = config(vec![("personal", vdir), ("store", pimdir)]);

        start(&config, "next-1", "09:00");
        stop(&config, "10:30");

        let mut printer = Kept::default();
        let err = TimeMigrateCommand::try_parse_from(["migrate", "--to", "event"])
            .unwrap()
            .execute_at(&mut printer, crate::testing::scope(&config), at("22:00"))
            .unwrap_err()
            .to_string();
        assert!(err.contains("nothing was moved"), "{err}");

        let reader = io_pimdir::client::reader::PimdirReader::open(&store).unwrap();
        assert!(reader.list_pending_actions().unwrap().is_empty());
        assert_eq!(
            std::fs::read_dir(dir.path().join("local")).unwrap().count(),
            1
        );
        assert_eq!(worktime(&config, &[])["seconds"], 5400);
    }
}

#[test]
fn a_duration_reads_as_hours_and_minutes() {
    use crate::time::duration;

    assert_eq!(duration(59), "0m");
    assert_eq!(duration(45 * 60), "45m");
    assert_eq!(duration(2 * 3600 + 5 * 60 + 30), "2h05");
}
