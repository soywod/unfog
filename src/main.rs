//! # Unfog
//!
//! A CLI to manage tasks, one VTODO (RFC 5545 3.6.2) each, wherever a
//! backend keeps them: a CalDAV server, a vdir folder, a pimdir store. No
//! library target, no protocol or storage logic of its own: a thin shell
//! driving the sans-I/O libraries below and owning the cross-protocol
//! abstraction over them.
//!
//! This header is the architecture document of the crate. The living
//! specification, the in-flight proposals and the landed history are in
//! the cairn folder, one file per capability under cairn/spec.
//!
//! ## The stack below
//!
//! [`io_webdav`] carries the CalDAV coroutines (RFC 4791 over RFC 4918),
//! [`io_vdir`] the local vdir filesystem, [`io_pimdir`] the offline store
//! and the sync engine that fills it.
//!
//! [`io_http`] is the request and response state machines WebDAV runs on
//! and the `.well-known/caldav` probe, and `ical` the iCalendar parser and
//! editor.
//!
//! The `pimalaya_cli`, `pimalaya_config` and `pimalaya_stream` toolkits
//! supply the clap scaffolding, the TOML loading and secrets, and the
//! blocking transport. Every coroutine lives in those libraries and unfog
//! implements none.
//!
//! ## The cross-protocol layer unfog owns
//!
//! There is no aggregator crate between the CLI and the io-* libraries.
//! unfog owns its own unified types
//! ([`shared::tasklist::Tasklist`], [`shared::item::TaskItem`]) and its own
//! dispatcher ([`shared::client::TaskClient`]), holding exactly one
//! backend. The shape is calendula's, copied rather than shared.
//!
//! Each protocol module carries a backend submodule adapting that library
//! to the unified surface. The unified API is the union of what the
//! backends serve, each declaring its level per capability
//! ([`capability`]): a verb a backend does not serve is refused coded
//! `capability-missing` before anything connects, and `account capability`
//! lists them. The three backends speak iCalendar natively and store a
//! task's bytes verbatim.
//!
//! ## Tasks, GTD, and time entries
//!
//! unfog reads and writes VTODO components, and drops every other kind a
//! task listing meets. A field flag rewrites the property it names and
//! leaves every other line of a task byte for byte, so whatever another
//! client keeps on a task survives unfog.
//!
//! GTD is the convention pimdir conventions/gtd.md §1 states: three
//! reserved `CATEGORIES` values, `inbox`, `waiting` and `someday`, every
//! other category the person's own ([`shared::task::gtd`]). The views
//! ([`gtd`]) span every account of the [`scope`], and a writer edits only
//! the three values.
//!
//! Time tracking ([`time`]) is the one place unfog writes another kind: a
//! time entry is a VEVENT tied to its task by `RELATED-TO`, kept in the
//! calendar `time.collection` names. A start and a stop are two appended
//! events and what runs is read from them: no timer is kept, and nothing
//! lives outside the backends.
//!
//! A task is addressed by its item's handle or by a prefix of its `UID`,
//! dashes ignored, as unfog 1.x did ([`shared::task::find`]).
//!
//! ## Five command families
//!
//! The command tree ([`cli`]) is split into five groups, in this order.
//! The `gtd` family (`capture`, `inbox`, `next`, `waiting`, `someday`,
//! `clarify`, `review`) is the method unfog serves, across every
//! account. The unified API (`tasklist`, `task`, `worktime`,
//! `import`) is the portable surface, `task start`, `task stop` and
//! `task status` tracking time across every account.
//! The protocol-specific APIs (`caldav`, `pimdir`, `vdir`) each expose what
//! only one backend has, gated behind its own cargo feature. The sessions
//! ([`repl`], [`mcp`]) run the commands over stdin, on pimalaya-cli's
//! shared cores. The meta commands (`account`, `completion`, `manual`,
//! `json-schema`) inspect the configuration and generate the shell
//! integration.
//!
//! ## Backend selection
//!
//! The unified commands target the backend the global `--backend` flag
//! picks ([`backend::Backend`]). Its default, `auto`, takes the first
//! configured backend in the order vdir, pimdir, CalDAV, a local read
//! before a network round-trip, and stops on one this build leaves out
//! (`backend-not-built`) rather than passes it over.
//!
//! ## Import of the 1.x store
//!
//! unfog 1.x kept its tasks in an append-only log of Haskell `Show` values.
//! [`import`] folds it into one VTODO per task, its project a plain
//! category, and pairs its starts and stops into time entries in the
//! account's `time.collection`.
//!
//! ## Configuration
//!
//! Configuration is loaded by pimalaya-config from every existing
//! canonical path, each a layer deep-merged on the ones before, or from
//! `-c`, one path per flag. The schema is multi-account: a top-level block
//! plus named account blocks, each carrying an optional sub-block per
//! backend, and the global block is folded under the selected account.
//! Every block refuses a key it does not read.
//!
//! unfog never writes a configuration: a missing one meets a person with
//! pimalaya-cli's welcome, naming the path and the shipped sample, and a
//! script with a failure saying the same.
//!
//! ## Output
//!
//! All data and errors go to stdout through the printer, with `--json`
//! switching every command to JSON; stderr carries logs and prompts only.
//! A command returns a `Serialize + Display` value rather than printing
//! inline, and each command's doc comment is its help text. A run exits
//! 0 on success, 1 on a failure, 2 on a refused command line and 3 on a
//! partial outcome (a listing leaving an account out, a failed check),
//! each failure coded by [`error::ErrorCode`].

mod account;
mod backend;
#[cfg(feature = "caldav")]
mod caldav;
mod capability;
mod cli;
mod config;
mod error;
mod gtd;
mod import;
mod json_schema;
mod mcp;
#[cfg(feature = "pimdir")]
mod pimdir;
mod repl;
mod scope;
mod shared;
#[cfg(all(test, any(feature = "vdir", feature = "pimdir")))]
mod testing;
mod time;
#[cfg(feature = "vdir")]
mod vdir;

use std::process;

use anyhow::Result;
use clap::CommandFactory;
use pimalaya_cli::{
    clap::{meet_bare_invocation, parse},
    error::{EXIT_FAILURE, ErrorReport},
    log::Logger,
    printer::StdoutPrinter,
    welcome::{is_wanted, shipped_sample},
};
use pimalaya_config::toml::{ConfigMissingError, TomlConfig};
use simd_cpu::SimdCpu;

use crate::{cli::UnfogCli, config::Config, error::ErrorCode};

fn main() {
    let _ = SimdCpu::install_detected();

    let cli: UnfogCli = parse();
    let mut printer = StdoutPrinter::new(&cli.json);
    let config_paths = cli.config.paths.clone();
    let result = run(cli, &mut printer);

    if let Err(err) = &result
        && let Some(missing) = err.downcast_ref::<ConfigMissingError>()
        && is_wanted(&printer)
    {
        let sample = shipped_sample("unfog");
        let welcome = cli::welcome(&missing.path, &config_paths, sample.as_deref());
        eprint!("{welcome}");
        process::exit(EXIT_FAILURE);
    }

    ErrorReport::<ErrorCode>::eval_coded(&mut printer, result);
}

fn run(cli: UnfogCli, printer: &mut StdoutPrinter) -> Result<()> {
    Logger::try_init(&cli.log)?;

    let config_paths = cli.config.paths.as_ref();
    let account = cli.account.name.as_deref();
    let backend = cli.backend;

    let Some(command) = cli.command else {
        let config_missing = || {
            let config = Config::load(config_paths);
            config.err().filter(|err| err.is::<ConfigMissingError>())
        };
        return meet_bare_invocation(printer, UnfogCli::command(), config_missing);
    };

    command.execute(printer, config_paths, account, backend)
}
