//! # Time entries
//!
//! A time entry is a VEVENT tied to its task by `RELATED-TO` its `UID`,
//! the default `PARENT` relation, carrying the task's `SUMMARY` and
//! `TRANSP:TRANSPARENT`, so it never reads as busy. It is read two ways:
//! a start, which states no end, and a finished entry, which does. unfog
//! keeps no timer: `task start` appends a start, `task stop` appends the
//! finished entry beside it, and what runs is a start no finished entry
//! closes, as 1.x read it from its log.

use anyhow::Result;
use ical::{
    component::{IcalComponent, IcalComponentKind, IcalComponentName},
    param::IcalParam,
    prop::{IcalProp, IcalPropKind},
    tree::cst::IcalCst,
    value::IcalValue,
};
use jiff::{Timestamp, civil::DateTime, tz::TimeZone};

use crate::shared::{
    ical::calendar,
    task::fields::{prop, text, utc_stamp},
};

/// A stored item, as a time place lists it.
#[derive(Clone, Debug, Default)]
pub struct RawItem {
    /// The handle the place addresses it by, `None` for a pimdir create
    /// queued for the next sync.
    pub id: Option<String>,
    /// Its version, for the places that keep one.
    pub etag: Option<String>,
    /// Its bytes.
    pub contents: Vec<u8>,
}

/// One time entry: a start, or a finished span of work on a task.
#[derive(Clone, Debug)]
pub struct TimeEntry {
    /// The entry's `UID`.
    pub uid: String,
    /// The `UID` of the task.
    pub task: String,
    /// The `SUMMARY` it was written with, the task's at the time.
    pub summary: String,
    /// When the work started.
    pub start: Timestamp,
    /// When it stopped, `None` for a start.
    pub end: Option<Timestamp>,
    /// The item holding it.
    pub item: RawItem,
}

impl TimeEntry {
    /// Whether this is a start, an entry stating no end.
    pub fn is_start(&self) -> bool {
        self.end.is_none()
    }

    /// Whether `finished` closes this start: a finished entry of the
    /// same task started at the same instant.
    pub fn is_closed_by(&self, finished: &TimeEntry) -> bool {
        self.is_start()
            && !finished.is_start()
            && finished.task == self.task
            && finished.start == self.start
    }
}

/// The `UID` of the finished entry of `task` started at `start`: the
/// task's `UID` and the start in Unix seconds, so a write repeated after
/// a crash names the entry it already wrote.
pub fn entry_uid(task: &str, start: Timestamp) -> String {
    format!("{task}-{}", start.as_second())
}

/// The `UID` of the start of `task` at `start`, the finished entry's
/// followed by `-start`.
pub fn start_uid(task: &str, start: Timestamp) -> String {
    format!("{}-start", entry_uid(task, start))
}

/// The time entries `items` hold, in no particular order.
///
/// A VEVENT is an entry when it is transparent and relates to a task, its
/// `DTEND`, else its `DURATION`, its end, a start when it states neither.
/// An opaque event is someone's time, never an entry, whatever it relates
/// to; an event whose end does not read (a whole day, a duration naming a
/// year) is left alone rather than read as running. Every other
/// component, a VJOURNAL included, is no entry, and whether the related
/// task exists is the caller's question.
pub fn parse(items: Vec<RawItem>) -> Vec<TimeEntry> {
    let mut entries = Vec::new();

    for item in items {
        let Ok(cst) = IcalCst::parse(&item.contents) else {
            continue;
        };
        let ical = cst.decode();

        let Some(component) = ical.components.iter().find(|component| {
            component
                .name
                .eq_ignore_ascii_case(&IcalComponentKind::VEvent)
        }) else {
            continue;
        };

        let Some(task) = value(component, "RELATED-TO") else {
            continue;
        };

        if !value(component, "TRANSP")
            .is_some_and(|transp| transp.eq_ignore_ascii_case("TRANSPARENT"))
        {
            continue;
        }

        let Some(start) = component
            .props
            .iter()
            .find(|p| p.name.eq_ignore_ascii_case("DTSTART"))
            .and_then(instant)
        else {
            continue;
        };

        let Ok(end) = end(component, start) else {
            continue;
        };

        entries.push(TimeEntry {
            uid: value(component, "UID").unwrap_or_default(),
            task,
            summary: value(component, "SUMMARY").unwrap_or_default(),
            start,
            end,
            item: item.clone(),
        });
    }

    entries
}

/// The end of an event started at `start`: its `DTEND`, else its start
/// plus its `DURATION`, `None` for a start. An end the event states but
/// that does not read is an error.
fn end(component: &IcalComponent<'_>, start: Timestamp) -> Result<Option<Timestamp>, ()> {
    let find = |name: &str| {
        component
            .props
            .iter()
            .find(|prop| prop.name.eq_ignore_ascii_case(name))
    };

    if let Some(dtend) = find("DTEND") {
        return instant(dtend).map(Some).ok_or(());
    }

    let Some(duration) = find("DURATION") else {
        return Ok(None);
    };

    let IcalValue::Duration(duration) = &duration.value else {
        return Err(());
    };

    let seconds = duration.seconds().ok_or(())?;
    start
        .checked_add(jiff::SignedDuration::from_secs(seconds))
        .map(Some)
        .map_err(|_| ())
}

/// The first value of the property `name` of a component, as text.
fn value(component: &IcalComponent<'_>, name: &str) -> Option<String> {
    let prop = component
        .props
        .iter()
        .find(|prop| prop.name.eq_ignore_ascii_case(name))?;

    let value = match &prop.value {
        IcalValue::Text(text) => text.0.to_string(),
        IcalValue::TextList(list) => list.0.join(","),
        IcalValue::Uri(uri) => uri.0.to_string(),
        _ => return None,
    };

    let value = value.trim().to_owned();
    (!value.is_empty()).then_some(value)
}

/// The instant a date-time property names: UTC with a trailing `Z`, in
/// its `TZID` zone, else in the local zone. A whole day names none.
pub fn instant(prop: &IcalProp<'_>) -> Option<Timestamp> {
    let IcalValue::DateTime(value) = &prop.value else {
        return None;
    };

    let value = value.0.trim();
    let (civil, utc) = match value.strip_suffix(['Z', 'z']) {
        Some(civil) => (civil, true),
        None => (value, false),
    };

    let civil = DateTime::strptime("%Y%m%dT%H%M%S", civil).ok()?;

    let zone = match utc {
        true => TimeZone::UTC,
        false => prop
            .params
            .iter()
            .find_map(|param| match param {
                IcalParam::TzId(tzid) => TimeZone::get(tzid.trim_start_matches('/')).ok(),
                _ => None,
            })
            .unwrap_or_else(TimeZone::system),
    };

    zone.to_ambiguous_zoned_datetime(civil)
        .compatible()
        .ok()
        .map(|zoned| zoned.timestamp())
}

/// A time entry of `uid` for the task `task` of summary `summary`,
/// started at `start`, finished at `end` or a start without one, stamped
/// at `now`.
pub fn event(
    uid: &str,
    task: &str,
    summary: &str,
    start: Timestamp,
    end: Option<Timestamp>,
    now: Timestamp,
) -> Vec<u8> {
    let mut props = vec![
        text(IcalPropKind::Uid, uid),
        prop(IcalPropKind::DtStamp, Vec::new(), utc_stamp(now)),
        prop(IcalPropKind::DtStart, Vec::new(), utc_stamp(start)),
    ];

    if let Some(end) = end {
        props.push(prop(IcalPropKind::DtEnd, Vec::new(), utc_stamp(end)));
    }

    props.extend([
        text(IcalPropKind::Summary, summary),
        text(IcalPropKind::Transp, "TRANSPARENT"),
        text(IcalPropKind::RelatedTo, task),
    ]);

    let component = IcalComponent {
        name: IcalComponentName::Kind(IcalComponentKind::VEvent),
        props,
        components: Vec::new(),
    };

    IcalCst::from(calendar(vec![component])).to_bytes()
}

/// The `UID` of the first component of `contents`.
pub fn uid_of(contents: &[u8]) -> Option<String> {
    let cst = IcalCst::parse(contents).ok()?;
    let ical = cst.decode();
    ical.components
        .iter()
        .find_map(|component| value(component, "UID"))
}

#[cfg(test)]
mod tests {
    use jiff::Timestamp;

    use crate::{
        shared::ical::check,
        time::entry::{RawItem, entry_uid, event, parse, start_uid},
    };

    fn at(stamp: &str) -> Timestamp {
        stamp.parse().unwrap()
    }

    fn raw(id: &str, contents: Vec<u8>) -> RawItem {
        RawItem {
            id: Some(id.into()),
            etag: None,
            contents,
        }
    }

    /// A start states no end, the finished entry beside it its end, and
    /// the finished entry closes the start: same task, same instant.
    #[test]
    fn a_finished_entry_closes_the_start_of_its_instant() {
        let start = at("2026-10-28T09:00:00Z");
        let end = at("2026-10-28T10:30:00Z");

        let begun = event(
            &start_uid("task-1", start),
            "task-1",
            "Write",
            start,
            None,
            start,
        );
        let text = String::from_utf8(begun.clone()).unwrap();
        assert!(check(&begun).is_empty(), "{:?}", check(&begun));
        assert!(text.contains("TRANSP:TRANSPARENT\r\n"), "{text}");
        assert!(text.contains("RELATED-TO:task-1\r\n"), "{text}");
        assert!(!text.contains("DTEND"), "{text}");

        let uid = entry_uid("task-1", start);
        let finished = event(&uid, "task-1", "Write", start, Some(end), end);
        let uid = entry_uid("task-1", end);
        let later = event(&uid, "task-1", "Write", end, Some(end), end);

        let entries = parse(vec![
            raw("s.ics", begun),
            raw("f.ics", finished),
            raw("l.ics", later),
        ]);
        assert_eq!(entries.len(), 3);
        assert!(entries[0].is_start());
        assert_eq!(entries[0].uid, "task-1-1793178000-start");
        assert_eq!(entries[1].end, Some(end));
        assert!(entries[0].is_closed_by(&entries[1]));
        assert!(!entries[0].is_closed_by(&entries[2]));
    }

    /// A VJOURNAL is no entry, whatever it relates to and carries: the
    /// shape 1.x logged and 2.x no longer writes.
    #[test]
    fn a_journal_is_no_time_entry() {
        let journal = b"BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//x//y//EN\r\n\
            BEGIN:VJOURNAL\r\nUID:j\r\nDTSTAMP:20261028T080000Z\r\n\
            DTSTART:20261028T090000Z\r\nCATEGORIES:start\r\nRELATED-TO:task-1\r\n\
            END:VJOURNAL\r\nEND:VCALENDAR\r\n";

        assert!(parse(vec![raw("j.ics", journal.to_vec())]).is_empty());
    }

    #[test]
    fn an_event_relating_to_nothing_is_no_time_entry() {
        let meeting = b"BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//x//y//EN\r\n\
            BEGIN:VEVENT\r\nUID:m\r\nDTSTAMP:20261028T080000Z\r\n\
            DTSTART:20261028T090000Z\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n";

        assert!(parse(vec![raw("m.ics", meeting.to_vec())]).is_empty());
    }

    #[test]
    fn an_opaque_event_relating_to_a_task_is_no_time_entry() {
        let meeting = b"BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//x//y//EN\r\n\
            BEGIN:VEVENT\r\nUID:m\r\nDTSTAMP:20261028T080000Z\r\n\
            DTSTART:20261028T090000Z\r\nRELATED-TO:task-1\r\n\
            END:VEVENT\r\nEND:VCALENDAR\r\n";

        assert!(parse(vec![raw("m.ics", meeting.to_vec())]).is_empty());
    }

    #[test]
    fn a_duration_ends_an_event_and_an_unreadable_end_leaves_it_alone() {
        let entry = |end: &str| {
            format!(
                "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//x//y//EN\r\n\
                 BEGIN:VEVENT\r\nUID:d\r\nDTSTAMP:20261028T080000Z\r\n\
                 DTSTART:20261028T090000Z\r\n{end}TRANSP:transparent\r\n\
                 RELATED-TO:t\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n"
            )
            .into_bytes()
        };

        let entries = parse(vec![raw("d.ics", entry("DURATION:PT1H30M\r\n"))]);
        assert_eq!(entries[0].end, Some(at("2026-10-28T10:30:00Z")));

        assert!(parse(vec![raw("d.ics", entry("DTEND;VALUE=DATE:20261029\r\n"))]).is_empty());
        assert!(parse(vec![raw("d.ics", entry("DURATION:P1Y\r\n"))]).is_empty());
    }

    #[test]
    fn a_zoned_start_reads_in_its_zone() {
        let entry = b"BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//x//y//EN\r\n\
            BEGIN:VEVENT\r\nUID:z\r\nDTSTAMP:20261028T080000Z\r\n\
            DTSTART;TZID=Europe/Paris:20261028T100000\r\n\
            DTEND;TZID=Europe/Paris:20261028T110000\r\n\
            TRANSP:TRANSPARENT\r\nRELATED-TO:t\r\nEND:VEVENT\r\nEND:VCALENDAR\r\n";

        let entries = parse(vec![raw("z.ics", entry.to_vec())]);
        assert_eq!(entries[0].start, at("2026-10-28T09:00:00Z"));
        assert_eq!(entries[0].end, Some(at("2026-10-28T10:00:00Z")));
    }
}
