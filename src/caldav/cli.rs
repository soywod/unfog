//! # CalDAV CLI
//!
//! The `caldav` command family: one command per WebDAV and CalDAV method
//! unfog runs on its own, each handed a connected [`CaldavClient`].

use anyhow::Result;
use clap::Subcommand;
use pimalaya_cli::printer::Printer;

use crate::caldav::{
    client::CaldavClient, discover::CaldavDiscoverCommand, mkcalendar::CaldavMkcalendarCommand,
    propfind::CaldavPropfindCommand, rmcol::CaldavRmcolCommand,
};

/// CalDAV-specific API.
///
/// The WebDAV and CalDAV methods (RFC 4918, 4791) run directly against
/// the active account's endpoint, plus the discovery chain. Each command
/// is named after its protocol counterpart and surfaces what the unified
/// `tasklist` API hides: the change tags, the sync tokens and the
/// component kinds a calendar takes.
#[derive(Debug, Subcommand)]
#[command(rename_all = "kebab-case")]
pub enum CaldavCommand {
    Discover(CaldavDiscoverCommand),
    #[command(aliases = ["list", "ls"])]
    Propfind(CaldavPropfindCommand),
    #[command(alias = "create")]
    Mkcalendar(CaldavMkcalendarCommand),
    Rmcol(CaldavRmcolCommand),
}

impl CaldavCommand {
    pub fn execute(self, printer: &mut impl Printer, client: CaldavClient) -> Result<()> {
        match self {
            Self::Discover(cmd) => cmd.execute(printer, client),
            Self::Propfind(cmd) => cmd.execute(printer, client),
            Self::Mkcalendar(cmd) => cmd.execute(printer, client),
            Self::Rmcol(cmd) => cmd.execute(printer, client),
        }
    }
}
