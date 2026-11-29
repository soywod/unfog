//! # Backend
//!
//! The `--backend` selector, naming which backend the unified commands
//! target and how `auto` resolves.

use std::{fmt, str::FromStr};

use anyhow::{Error, bail};
use clap::{
    Parser,
    builder::{PossibleValue, PossibleValuesParser, TypedValueParser},
};

/// Every backend unfog knows, as `--backend` and its cargo feature spell
/// it, in the order `auto` tries them.
pub const ALL: [&str; 3] = ["vdir", "pimdir", "caldav"];

/// Why nothing reaches `backend`, one of [`ALL`] this build leaves out.
pub fn not_built(backend: &str) -> String {
    format!("This build leaves out the `{backend}` backend, rebuild with `--features {backend}`")
}

/// The parser of `--backend`: `auto` and every backend unfog knows,
/// built in or not, each with its help, so the help lists them and a
/// value none is spelled is refused listing them, as calendula's is. A
/// backend this build leaves out is refused naming its cargo feature.
pub fn parser() -> impl TypedValueParser<Value = Backend> {
    let auto = PossibleValue::new("auto")
        .help("Take the first backend the account configures, in this order");
    let values = ALL.map(|name| {
        let label = match name {
            "caldav" => "CalDAV",
            name => name,
        };
        PossibleValue::new(name).help(format!("Pin the command to the account's {label} backend"))
    });

    PossibleValuesParser::new([auto].into_iter().chain(values))
        .try_map(|backend| Backend::from_str(&backend))
}

/// Selects which backend a cross-protocol command targets.
///
/// [`Auto`](Self::Auto) takes the first configured backend of unfog's
/// priority order (vdir, pimdir, CalDAV): a local store before a network
/// round-trip, one this build leaves out refused rather than passed
/// over. A named variant pins that one instead.
#[derive(Clone, Copy, Debug, Default, Parser, PartialEq, Eq)]
pub enum Backend {
    /// The first configured backend, in unfog's priority order.
    #[default]
    Auto,
    /// CalDAV only.
    #[cfg(feature = "caldav")]
    Caldav,
    /// The local pimdir store only.
    #[cfg(feature = "pimdir")]
    Pimdir,
    /// The local vdir home only.
    #[cfg(feature = "vdir")]
    Vdir,
}

impl Backend {
    /// Whether the CalDAV arm of a unified command may run.
    #[cfg(feature = "caldav")]
    pub fn allows_caldav(self) -> bool {
        matches!(self, Self::Auto | Self::Caldav)
    }

    /// Whether the pimdir arm of a unified command may run.
    #[cfg(feature = "pimdir")]
    pub fn allows_pimdir(self) -> bool {
        matches!(self, Self::Auto | Self::Pimdir)
    }

    /// Whether the vdir arm of a unified command may run.
    #[cfg(feature = "vdir")]
    pub fn allows_vdir(self) -> bool {
        matches!(self, Self::Auto | Self::Vdir)
    }
}

impl FromStr for Backend {
    type Err = Error;

    fn from_str(backend: &str) -> Result<Self, Self::Err> {
        match backend {
            "auto" => Ok(Self::Auto),
            #[cfg(feature = "caldav")]
            "caldav" => Ok(Self::Caldav),
            #[cfg(feature = "pimdir")]
            "pimdir" => Ok(Self::Pimdir),
            #[cfg(feature = "vdir")]
            "vdir" => Ok(Self::Vdir),
            backend if ALL.contains(&backend) => bail!(not_built(backend)),
            backend => bail!("Invalid backend `{backend}`"),
        }
    }
}

impl fmt::Display for Backend {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Auto => write!(f, "auto"),
            #[cfg(feature = "caldav")]
            Self::Caldav => write!(f, "caldav"),
            #[cfg(feature = "pimdir")]
            Self::Pimdir => write!(f, "pimdir"),
            #[cfg(feature = "vdir")]
            Self::Vdir => write!(f, "vdir"),
        }
    }
}

#[cfg(test)]
mod tests {
    use std::str::FromStr;

    use crate::backend::Backend;

    #[test]
    #[cfg_attr(
        not(any(feature = "vdir", feature = "caldav", feature = "pimdir")),
        allow(clippy::single_element_loop)
    )]
    fn every_named_backend_round_trips_through_its_wire_spelling() {
        for backend in [
            Backend::Auto,
            #[cfg(feature = "caldav")]
            Backend::Caldav,
            #[cfg(feature = "pimdir")]
            Backend::Pimdir,
            #[cfg(feature = "vdir")]
            Backend::Vdir,
        ] {
            let spelling = backend.to_string();
            assert_eq!(Backend::from_str(&spelling).unwrap(), backend);
        }
    }

    #[test]
    fn auto_allows_every_arm_and_a_named_backend_allows_only_its_own() {
        #[cfg(feature = "vdir")]
        {
            assert!(Backend::Auto.allows_vdir());
            assert!(Backend::Vdir.allows_vdir());
            #[cfg(feature = "caldav")]
            assert!(!Backend::Vdir.allows_caldav());
        }

        assert!(Backend::from_str("nonsense").is_err());
    }
}
