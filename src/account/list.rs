//! # Account list
//!
//! The `account list` command, printing every account the configuration
//! declares, as the family prints its accounts.

use std::path::PathBuf;

use anyhow::Result;
use clap::Parser;
use pimalaya_cli::{
    account::{AccountListOutput, AccountRow},
    printer::Printer,
};

use crate::{cli::load_config, config::AccountConfig};

/// List the accounts declared in the configuration.
///
/// Each row shows the account name, the backends it carries a
/// configuration block for, and whether it is the default account.
///
/// JSON output: `{"accounts": [{"name", "default", "backends",
/// "notBuilt"}]}`.
#[derive(Debug, Parser)]
pub struct AccountListCommand;

impl AccountListCommand {
    pub fn execute(self, printer: &mut impl Printer, config_paths: &[PathBuf]) -> Result<()> {
        let config = load_config(config_paths)?;

        let mut accounts: Vec<AccountRow> = config
            .accounts
            .iter()
            .map(|(name, account)| account_row(name, account))
            .collect();
        accounts.sort_by(|a, b| a.name.cmp(&b.name));

        printer.out(AccountListOutput { accounts })
    }
}

/// The row of one account: the backends it carries a block for.
#[cfg_attr(
    not(any(feature = "vdir", feature = "pimdir", feature = "caldav")),
    allow(unused_variables, unused_mut)
)]
fn account_row(name: &str, account: &AccountConfig) -> AccountRow {
    let mut backends = Vec::new();

    #[cfg(feature = "vdir")]
    if account.vdir.is_some() {
        backends.push("vdir");
    }

    #[cfg(feature = "pimdir")]
    if account.pimdir.is_some() {
        backends.push("pimdir");
    }

    #[cfg(feature = "caldav")]
    if account.caldav.is_some() {
        backends.push("caldav");
    }

    AccountRow {
        name: name.to_owned(),
        default: account.default,
        backends,
        not_built: Vec::new(),
    }
}
