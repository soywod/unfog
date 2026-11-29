//! # Pimdir CLI
//!
//! The `pimdir` command family, over the local store the account reads
//! from: what it holds, and the writes it queues for its sync engine.

use anyhow::Result;
use clap::Subcommand;
use pimalaya_cli::printer::Printer;

use crate::pimdir::{
    backend::PimdirBackend, queue::PimdirQueueCommand, status::PimdirStatusCommand,
};

/// pimdir-specific API.
///
/// Direct access to the local pimdir store behind the account: what it
/// holds, how much of it is downloaded, and the queue of writes waiting
/// for its sync engine, which `queue cancel` is the one way to retract.
///
/// The store's own operator tooling, the `pimdir` binary io-pimdir
/// ships, covers the rest, including the retained items.
#[derive(Debug, Subcommand)]
#[command(rename_all = "kebab-case")]
pub enum PimdirCommand {
    Status(PimdirStatusCommand),
    #[command(subcommand)]
    Queue(PimdirQueueCommand),
}

impl PimdirCommand {
    pub fn execute(self, printer: &mut impl Printer, backend: PimdirBackend) -> Result<()> {
        match self {
            Self::Status(cmd) => cmd.execute(printer, backend),
            Self::Queue(cmd) => cmd.execute(printer, backend),
        }
    }
}
