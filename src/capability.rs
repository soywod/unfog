//! # Capabilities
//!
//! What each backend serves of the unified API.
//!
//! A capability is named after the unified command it stands for,
//! `<noun>.<verb>` (`task.add`, `tasklist.update`), or
//! `<noun>.<verb>.<argument>` for a flag of that command a backend may
//! not serve (`tasklist.update.color`, `gtd.clarify.to`), never in the
//! store's vocabulary. A backend declares a capability only when it gives
//! the result every other declarer gives; a different result stays
//! protocol-specific.
//!
//! A verb or a flag the backend does not serve fails before connecting,
//! with the `capability-missing` code. The tables are plain data keyed by
//! backend name and compiled into every build, compiled-out backends
//! included, so the `--help` they annotate reads the same in every build.

use std::fmt;

use anyhow::Result;
use pimalaya_cli::capability::CapabilityLevel;

use crate::error::{ErrorCode, coded};

use Capability as C;
use Support::{Full, None as Not, Partial, Server};

/// A unified capability, named by [`Capability::name`].
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Capability {
    /// Listing the tasklists.
    TasklistList,
    /// Creating a tasklist.
    TasklistCreate,
    /// Renaming a tasklist.
    TasklistUpdate,
    /// Setting a tasklist's description.
    TasklistDescription,
    /// Setting a tasklist's colour.
    TasklistColor,
    /// Deleting a tasklist and the tasks it holds.
    TasklistDelete,
    /// Listing a tasklist's tasks.
    TaskList,
    /// Reading a task.
    TaskRead,
    /// Adding a task to a tasklist.
    TaskAdd,
    /// Changing a task.
    TaskUpdate,
    /// Marking a task done or undone.
    TaskDone,
    /// Deleting a task.
    TaskDelete,
    /// Keeping the time spent on a task.
    TaskStart,
    /// Moving a task to another tasklist as it is clarified.
    GtdClarifyTo,
    /// The weekly review, the replies to a waiting task's message among
    /// it.
    GtdReview,
}

impl Capability {
    /// Every capability, in the order the listings print them.
    pub const ALL: [Self; 15] = [
        C::TasklistList,
        C::TasklistCreate,
        C::TasklistUpdate,
        C::TasklistDescription,
        C::TasklistColor,
        C::TasklistDelete,
        C::TaskList,
        C::TaskRead,
        C::TaskAdd,
        C::TaskUpdate,
        C::TaskDone,
        C::TaskDelete,
        C::TaskStart,
        C::GtdClarifyTo,
        C::GtdReview,
    ];

    /// The capability's name: the unified command it stands for, plus the
    /// long flag when it is an argument of that command.
    pub fn name(self) -> &'static str {
        match self {
            Self::TasklistList => "tasklist.list",
            Self::TasklistCreate => "tasklist.create",
            Self::TasklistUpdate => "tasklist.update",
            Self::TasklistDescription => "tasklist.update.description",
            Self::TasklistColor => "tasklist.update.color",
            Self::TasklistDelete => "tasklist.delete",
            Self::TaskList => "task.list",
            Self::TaskRead => "task.read",
            Self::TaskAdd => "task.add",
            Self::TaskUpdate => "task.update",
            Self::TaskDone => "task.done",
            Self::TaskDelete => "task.delete",
            Self::TaskStart => "task.start",
            Self::GtdClarifyTo => "gtd.clarify.to",
            Self::GtdReview => "gtd.review",
        }
    }
}

impl fmt::Display for Capability {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(self.name())
    }
}

/// How well a backend serves a capability, pimdir's levels plus the one
/// the server decides.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Support {
    /// Served with the result every declarer gives.
    Full,
    /// Served, the detail saying what differs or is missing.
    Partial(&'static str),
    /// Served when the server allows it, the detail saying what it may
    /// refuse; refused by the server otherwise.
    Server(&'static str),
    /// Not served, the detail saying why and what serves it instead.
    None(&'static str),
}

impl Support {
    /// The level, as the help and `account capability` print it.
    pub fn level(self) -> CapabilityLevel {
        match self {
            Self::Full => CapabilityLevel::Full,
            Self::Partial(_) => CapabilityLevel::Partial,
            Self::Server(_) => CapabilityLevel::Server,
            Self::None(_) => CapabilityLevel::None,
        }
    }

    /// What the level leaves out, `None` for a full one.
    pub fn detail(self) -> Option<&'static str> {
        match self {
            Self::Full => None,
            Self::Partial(detail) | Self::Server(detail) | Self::None(detail) => Some(detail),
        }
    }
}

/// One declared capability of a backend.
type Row = (Capability, Support);

/// The backends declaring capabilities, by the name `--backend` takes, in
/// the order `auto` tries them.
pub const BACKENDS: [&str; 3] = crate::backend::ALL;

/// What `backend` declares, nothing for a name serving no unified verb.
pub fn declared(backend: &str) -> &'static [Row] {
    match backend {
        "vdir" => VDIR,
        "pimdir" => PIMDIR,
        "caldav" => CALDAV,
        _ => &[],
    }
}

/// How `backend` serves `capability`, `none` for a row it does not
/// declare.
pub fn support(backend: &str, capability: Capability) -> Support {
    declared(backend)
        .iter()
        .find(|(declared, _)| *declared == capability)
        .map_or(Not("not declared"), |(_, support)| *support)
}

/// Fails with `capability-missing` on the first of `capabilities` that
/// `backend` does not serve, naming it, why, and the first of the
/// account's `configured` backends serving it, before anything connects.
pub fn require(backend: &str, configured: &[&str], capabilities: &[Capability]) -> Result<()> {
    for capability in capabilities {
        let Not(detail) = support(backend, *capability) else {
            continue;
        };

        let mut message = format!("The {backend} backend does not serve `{capability}`: {detail}");

        let serving = configured
            .iter()
            .find(|other| **other != backend && !matches!(support(other, *capability), Not(_)));

        if let Some(other) = serving {
            message.push_str(&format!(
                "; this account's {other} backend serves it (`--backend {other}`)"
            ));
        }

        return Err(coded(ErrorCode::CapabilityMissing, message));
    }

    Ok(())
}

/// The capabilities a unified leaf reaches, flag-dependent ones included.
const LEAVES: &[(&str, &str, &[Capability])] = &[
    ("tasklist", "list", &[C::TasklistList]),
    (
        "tasklist",
        "create",
        &[C::TasklistCreate, C::TasklistDescription, C::TasklistColor],
    ),
    (
        "tasklist",
        "update",
        &[C::TasklistUpdate, C::TasklistDescription, C::TasklistColor],
    ),
    ("tasklist", "delete", &[C::TasklistDelete]),
    ("task", "list", &[C::TaskList]),
    ("task", "read", &[C::TaskRead]),
    ("task", "add", &[C::TaskAdd]),
    ("task", "update", &[C::TaskUpdate]),
    ("task", "done", &[C::TaskDone]),
    ("task", "undone", &[C::TaskDone]),
    ("task", "delete", &[C::TaskDelete]),
    ("task", "start", &[C::TaskStart]),
    ("task", "stop", &[C::TaskStart]),
    ("gtd", "capture", &[C::TaskAdd]),
    ("gtd", "clarify", &[C::TaskUpdate, C::GtdClarifyTo]),
    ("gtd", "review", &[C::GtdReview]),
];

/// Whether `backend` serves the leaf `group leaf` at all, its first
/// capability being the verb itself. A leaf the tables do not list
/// reaches no backend, so it is served.
pub fn serves(backend: &str, group: &str, leaf: &str) -> bool {
    let leaf = LEAVES
        .iter()
        .find(|(known_group, known_leaf, _)| *known_group == group && *known_leaf == leaf);

    leaf.and_then(|(_, _, capabilities)| capabilities.first())
        .is_none_or(|capability| !matches!(support(backend, *capability), Not(_)))
}

/// The `--help` footer of `group leaf`: for each capability it reaches,
/// the backends declaring it by level, then what each detail says.
///
/// Generated from the tables, so it never drifts from what the commands
/// enforce. Empty for a leaf reaching no backend.
pub fn help(group: &str, leaf: &str) -> String {
    let Some((_, _, capabilities)) = LEAVES
        .iter()
        .find(|(known_group, known_leaf, _)| *known_group == group && *known_leaf == leaf)
    else {
        return String::new();
    };

    let mut help = String::from("Backends:");

    for capability in *capabilities {
        let mut levels: Vec<(CapabilityLevel, Vec<&str>)> = Vec::new();
        let mut details: Vec<(&str, Vec<&str>)> = Vec::new();

        for backend in BACKENDS {
            let support = support(backend, *capability);
            group_by(&mut levels, support.level(), backend);

            if let Some(detail) = support.detail() {
                group_by(&mut details, detail, backend);
            }
        }

        let levels: Vec<String> = levels
            .into_iter()
            .map(|(level, backends)| format!("{level} on {}", backends.join(", ")))
            .collect();

        help.push_str(&format!("\n  {capability}: {}", levels.join("; ")));

        for (detail, backends) in details {
            help.push_str(&format!("\n    {}: {detail}", backends.join(", ")));
        }
    }

    help
}

/// Pushes `item` under `key`, opening the group on first sight so the
/// groups keep the order they were met in.
fn group_by<'a, K: PartialEq>(groups: &mut Vec<(K, Vec<&'a str>)>, key: K, item: &'a str) {
    match groups.iter_mut().find(|(known, _)| *known == key) {
        Some((_, items)) => items.push(item),
        None => groups.push((key, vec![item])),
    }
}

/// Why a pimdir store takes no tasklist write.
const PIMDIR_TASKLIST: &str = "the store is an offline cache whose tasklists come from the sync \
     engine filling it: run the change against the account it syncs, then sync again";

/// What a queued pimdir write leaves to the store.
const PIMDIR_QUEUED: &str = "queued for the next sync, and refused when a source of the store \
     does not support it";

/// Why a backend keeping no mail reads no reply.
const NO_MAIL: &str = "no waiting task is found replied to: the replies are read from the mail \
     of a pimdir store";

/// vdir, a directory per tasklist.
const VDIR: &[Row] = &[
    (C::TasklistList, Full),
    (C::TasklistCreate, Full),
    (C::TasklistUpdate, Full),
    (C::TasklistDescription, Full),
    (C::TasklistColor, Full),
    (C::TasklistDelete, Full),
    (C::TaskList, Full),
    (C::TaskRead, Full),
    (C::TaskAdd, Full),
    (C::TaskUpdate, Full),
    (C::TaskDone, Full),
    (C::TaskDelete, Full),
    (C::TaskStart, Full),
    (
        C::GtdClarifyTo,
        Partial(
            "a create in the target then a removal of the source, two writes: one failing \
             between them leaves the task in both",
        ),
    ),
    (C::GtdReview, Partial(NO_MAIL)),
];

/// A pimdir store a sync engine fills.
const PIMDIR: &[Row] = &[
    (C::TasklistList, Full),
    (C::TasklistCreate, Not(PIMDIR_TASKLIST)),
    (C::TasklistUpdate, Not(PIMDIR_TASKLIST)),
    (C::TasklistDescription, Not(PIMDIR_TASKLIST)),
    (C::TasklistColor, Not(PIMDIR_TASKLIST)),
    (C::TasklistDelete, Not(PIMDIR_TASKLIST)),
    (C::TaskList, Full),
    (C::TaskRead, Full),
    (C::TaskAdd, Partial(PIMDIR_QUEUED)),
    (C::TaskUpdate, Partial(PIMDIR_QUEUED)),
    (C::TaskDone, Partial(PIMDIR_QUEUED)),
    (C::TaskDelete, Partial(PIMDIR_QUEUED)),
    (C::TaskStart, Partial(PIMDIR_QUEUED)),
    (
        C::GtdClarifyTo,
        Partial(
            "queued as an add into the target superseding the source, removed once the sync \
             pushed the add",
        ),
    ),
    (C::GtdReview, Full),
];

/// CalDAV (RFC 4791).
const CALDAV: &[Row] = &[
    (C::TasklistList, Full),
    (
        C::TasklistCreate,
        Server("the server may refuse to create a calendar (`MKCALENDAR`, RFC 4791 section 5.3.1)"),
    ),
    (C::TasklistUpdate, Full),
    (C::TasklistDescription, Full),
    (C::TasklistColor, Full),
    (
        C::TasklistDelete,
        Server("the server may refuse to delete a calendar"),
    ),
    (C::TaskList, Full),
    (C::TaskRead, Full),
    (
        C::TaskAdd,
        Server(
            "refused coded `unsupported` into a calendar whose \
             `supported-calendar-component-set` takes no VTODO",
        ),
    ),
    (C::TaskUpdate, Full),
    (C::TaskDone, Full),
    (C::TaskDelete, Full),
    (C::TaskStart, Full),
    (
        C::GtdClarifyTo,
        Partial(
            "a WebDAV `MOVE` then a write of the clarified task in the target; a server that \
             cannot move (Google answers 404) takes a create in the target then a removal of \
             the source",
        ),
    ),
    (C::GtdReview, Partial(NO_MAIL)),
];

#[cfg(test)]
mod tests {
    use pimalaya_cli::error::code_of;

    use crate::{
        capability::{BACKENDS, Capability, LEAVES, declared, help, require},
        error::ErrorCode,
    };

    /// Every backend declares every capability once, so `account
    /// capability` and the help never fall back to "not declared".
    #[test]
    fn every_backend_declares_every_capability() {
        for backend in BACKENDS {
            for capability in Capability::ALL {
                let declared = declared(backend).iter().filter(|(c, _)| *c == capability);
                assert_eq!(declared.count(), 1, "{backend} {capability}");
            }
        }
    }

    /// Every capability is reached by a leaf, so none is declared that
    /// no help names.
    #[test]
    fn every_capability_is_reached_by_a_leaf() {
        for capability in Capability::ALL {
            let reached = LEAVES.iter().any(|(_, _, caps)| caps.contains(&capability));
            assert!(reached, "{capability}");
        }
    }

    #[test]
    fn an_unserved_verb_is_refused_naming_the_backend_serving_it() {
        let capabilities = [Capability::TasklistCreate];

        let err = require("pimdir", &["pimdir", "caldav"], &capabilities).unwrap_err();
        assert_eq!(code_of(&err), Some(ErrorCode::CapabilityMissing));
        let message = err.to_string();
        assert!(message.starts_with("The pimdir backend"), "{message}");
        assert!(message.contains("`tasklist.create`"), "{message}");
        let named = "caldav backend serves it (`--backend caldav`)";
        assert!(message.ends_with(named), "{message}");

        let alone = require("pimdir", &["pimdir"], &capabilities).unwrap_err();
        assert!(!alone.to_string().contains("--backend"), "{alone}");

        assert!(require("vdir", &["vdir"], &capabilities).is_ok());
    }

    /// The footer names each capability a leaf reaches, the backends by
    /// level, and what a detail says.
    #[test]
    fn the_help_footer_names_the_levels_and_details() {
        let footer = help("tasklist", "update");
        assert!(
            footer.starts_with("Backends:\n  tasklist.update: "),
            "{footer}"
        );
        assert!(footer.contains("none on pimdir"), "{footer}");
        assert!(
            footer.contains("    pimdir: the store is an offline cache"),
            "{footer}"
        );
        assert!(help("account", "list").is_empty());
    }
}
