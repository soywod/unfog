//! # Account check
//!
//! The `account check` command: every backend of the account opened as
//! a command would open it, one row each.

use std::path::PathBuf;

use anyhow::{Result, bail};
use clap::Parser;
#[cfg(feature = "caldav")]
use pimalaya_cli::account::BackendCheckTls;
use pimalaya_cli::{
    account::{AccountCheck, AccountCheckOutput, BackendCheck},
    error::PartialOutcome,
    printer::Printer,
};
#[cfg(feature = "caldav")]
use pimalaya_config::secret::SecretResolver;
use pimalaya_config::toml::TomlConfig;

use crate::{backend::Backend, cli::load_config, config::AccountConfig, error::ErrorCode};

/// Validate the account configuration.
///
/// Loads the configuration, picks the active account, then exercises
/// every backend the `--backend` flag allows: a local backend is
/// checked against the filesystem, CalDAV by opening the connection and
/// resolving the calendar home-set.
///
/// A backend that does not answer prints its row and exits 3.
///
/// JSON output: `{"accounts": [{"account", "backends": [{"backend",
/// "ok", "code", "error", "tls"}]}]}`.
#[derive(Debug, Parser)]
pub struct AccountCheckCommand;

impl AccountCheckCommand {
    pub fn execute(
        self,
        printer: &mut impl Printer,
        config_paths: &[PathBuf],
        account_name: Option<&str>,
        backend: Backend,
    ) -> Result<()> {
        let mut config = load_config(config_paths)?;
        let (name, account_config) = config.take_account(account_name)?;
        let backends = check_account(&account_config, backend);

        if backends.is_empty() {
            bail!("No backend matching `{backend}` is configured for this account");
        }

        let account = AccountCheck {
            account: name,
            backends,
        };

        let output = AccountCheckOutput {
            accounts: vec![account],
        };
        let failed = !output.ok();
        printer.out(output)?;

        if failed {
            return Err(PartialOutcome::default().into());
        }

        Ok(())
    }
}

/// Exercises every backend of `account_config` that `backend` allows,
/// one report row each.
///
/// The credentials go through one resolver for the whole account, so an
/// account whose blocks name the same command twice unlocks a
/// `pass` or `gpg` entry once rather than once per backend. It is
/// dropped with the check, holding plaintext while it lives.
#[cfg_attr(
    not(any(feature = "vdir", feature = "pimdir", feature = "caldav")),
    allow(unused_variables, unused_mut)
)]
fn check_account(account_config: &AccountConfig, backend: Backend) -> Vec<BackendCheck<ErrorCode>> {
    let mut checks = Vec::new();

    #[cfg(feature = "caldav")]
    let mut resolver = SecretResolver::new();

    #[cfg(feature = "vdir")]
    if backend.allows_vdir()
        && let Some(config) = account_config.vdir.clone()
    {
        checks.push(BackendCheck::new("vdir", check_vdir(config)));
    }

    #[cfg(feature = "pimdir")]
    if backend.allows_pimdir()
        && let Some(config) = account_config.pimdir.clone()
    {
        checks.push(BackendCheck::new("pimdir", check_pimdir(config)));
    }

    #[cfg(feature = "caldav")]
    if backend.allows_caldav()
        && let Some(config) = account_config.caldav.clone()
    {
        let tls = caldav_tls(&config);
        let mut check = BackendCheck::new("caldav", check_caldav(config, &mut resolver));
        check.tls = tls;
        checks.push(check);
    }

    if backend == Backend::Auto {
        let not_built = account_config.not_built().into_iter();
        checks.extend(not_built.map(left_out));
    }

    checks
}

/// The vdir home has to be a directory that exists: everything else is
/// a per-collection concern a command reports on its own.
///
/// The path arrives shell-expanded, `VdirConfig::root` doing it at
/// deserialize.
#[cfg(feature = "vdir")]
fn check_vdir(config: crate::config::VdirConfig) -> Result<()> {
    if !config.root.is_dir() {
        bail!(
            "vdir home `{}` does not exist or is not a directory",
            config.root.display()
        );
    }

    Ok(())
}

/// Opens the store as a reader, which creates nothing, so a path holding
/// no store, or one this build cannot read, fails it; then probes a
/// producer, which takes and releases the staging lock and the database's
/// write lock without writing anything, so a store a write cannot reach
/// fails here rather than on the first write.
#[cfg(feature = "pimdir")]
fn check_pimdir(config: crate::config::PimdirConfig) -> Result<()> {
    use anyhow::Context;

    let root = config.root.clone();
    crate::pimdir::client::PimdirClient::new(config)?
        .producer()?
        .probe()
        .map_err(crate::error::pimdir)
        .with_context(|| format!("Probe pimdir store `{}` as a producer", root.display()))
}

/// Connecting and resolving the calendar home-set exercises DNS,
/// TLS, authentication and the home-set walk in one go.
#[cfg(feature = "caldav")]
fn check_caldav(config: crate::config::CaldavConfig, resolver: &mut SecretResolver) -> Result<()> {
    crate::caldav::client::connect(&config, resolver)?;
    Ok(())
}

/// The TLS of a CalDAV block, as `tls` configures it, a field the build's
/// default answers `None`; none at all when its home or server names a
/// cleartext `http` URL.
#[cfg(feature = "caldav")]
fn caldav_tls(config: &crate::config::CaldavConfig) -> Option<BackendCheckTls> {
    use crate::config::{RustlsCryptoConfig, TlsProviderConfig};

    let cleartext = match (&config.home, &config.server) {
        (Some(home), _) => home.scheme() == "http",
        (None, Some(server)) => server
            .split_once("://")
            .is_some_and(|(scheme, _)| scheme.eq_ignore_ascii_case("http")),
        (None, None) => false,
    };

    if cleartext {
        return None;
    }

    let tls = &config.tls;
    let provider = tls.provider.as_ref().map(|provider| match provider {
        TlsProviderConfig::Rustls => "rustls",
        TlsProviderConfig::NativeTls => "native-tls",
    });
    let crypto = tls.rustls.crypto.as_ref().map(|crypto| match crypto {
        RustlsCryptoConfig::Aws => "aws",
        RustlsCryptoConfig::Ring => "ring",
    });

    Some(BackendCheckTls {
        provider: provider.map(String::from),
        crypto: crypto.map(String::from),
        cert: tls.cert.as_ref().map(|cert| cert.display().to_string()),
        client_cert: tls
            .client
            .as_ref()
            .map(|client| client.cert.display().to_string()),
    })
}

#[cfg(all(test, feature = "pimdir"))]
mod tests {
    use std::fs::{self, OpenOptions};

    use io_pimdir::client::PimdirStore;
    use pimalaya_cli::error::code_of;

    use crate::{account::check::check_pimdir, config::PimdirConfig, error::ErrorCode};

    /// A collector holding the staging lock fails the check at once with
    /// `store-busy`, a store the reader opens being one a write may still
    /// not reach, and the check stages nothing into the blob tree.
    #[test]
    fn a_held_staging_lock_fails_the_check_as_busy() {
        let dir = tempfile::tempdir().unwrap();
        PimdirStore::open(dir.path())
            .unwrap()
            .ensure_collection("tasks", "text/calendar")
            .unwrap();
        let collector = OpenOptions::new()
            .create(true)
            .truncate(false)
            .write(true)
            .open(dir.path().join("objects.lock"))
            .unwrap();
        collector.try_lock().unwrap();

        let config = PimdirConfig {
            root: dir.path().to_path_buf(),
            account: None,
        };
        let err = check_pimdir(config.clone()).unwrap_err();
        assert_eq!(code_of(&err), Some(ErrorCode::StoreBusy), "{err:#}");

        drop(collector);
        check_pimdir(config).unwrap();

        let objects = dir.path().join("objects");
        let left: Vec<_> = match fs::read_dir(&objects) {
            Ok(entries) => entries.map(|entry| entry.unwrap().path()).collect(),
            Err(_) => Vec::new(),
        };
        assert!(left.is_empty(), "{left:?}");
    }
}

/// The row of `backend`, a backend this build leaves out: `auto` reports
/// it rather than skips it, as it refuses it for a unified command.
fn left_out(backend: &'static str) -> BackendCheck<ErrorCode> {
    BackendCheck {
        backend,
        ok: false,
        code: Some(ErrorCode::BackendNotBuilt),
        error: Some(crate::backend::not_built(backend)),
        tls: None,
    }
}
