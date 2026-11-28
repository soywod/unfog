//! # Configuration
//!
//! The TOML schema: a top-level block of command options, plus one
//! `[accounts.<name>]` block per account carrying a sub-block per
//! backend.
//!
//! The global block is folded under the selected account at load time,
//! so a value set once at the top applies everywhere it is not
//! overridden.
//!
//! `deny_unknown_fields` is set on the leaf blocks but deliberately not
//! on [`Config`] and [`AccountConfig`], so a front end reading the same
//! file can add its own sections without breaking this one.

use std::{collections::HashMap, fmt, path::PathBuf};

use clap::ValueEnum;
#[cfg(feature = "caldav")]
use pimalaya_config::secret::Secret;
use pimalaya_config::toml::opt_shell_expanded_path;
#[cfg(any(feature = "vdir", feature = "pimdir"))]
use pimalaya_config::toml::shell_expanded_path;
#[cfg(feature = "caldav")]
use pimalaya_config::toml::shell_expanded_string;
use pimalaya_config::{command::CommandConfig, toml::TomlConfig};
#[cfg(feature = "caldav")]
use pimalaya_stream::tls::{Rustls, RustlsCrypto, Tls, TlsProvider, TlsServer};
use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
#[cfg(feature = "caldav")]
use url::Url;

/// The whole configuration file: global options and every account.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct Config {
    /// `tasklist` command options.
    #[serde(default)]
    pub tasklist: TasklistConfig,
    /// `task` command options.
    #[serde(default)]
    pub task: TaskConfig,
    /// `capture` options.
    #[serde(default)]
    pub capture: CaptureConfig,
    /// Time tracking options.
    #[serde(default)]
    pub time: TimeConfig,
    /// One `[accounts.<name>]` block per account.
    #[serde(default)]
    pub accounts: HashMap<String, AccountConfig>,
}

impl TomlConfig for Config {
    type Account = AccountConfig;

    fn project_name() -> &'static str {
        env!("CARGO_PKG_NAME")
    }

    fn sample_url() -> &'static str {
        "https://github.com/pimalaya/unfog/blob/master/config.sample.toml"
    }

    fn accounts(&self) -> impl Iterator<Item = (&str, bool)> {
        let accounts = self.accounts.iter();
        accounts.map(|(name, account)| (name.as_str(), account.default))
    }

    fn take_named_account(&mut self, name: &str) -> Option<(String, Self::Account)> {
        self.accounts.remove_entry(name)
    }
}

/// One account: the backends it reads tasks from, plus whatever it
/// overrides of the global options.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "kebab-case")]
pub struct AccountConfig {
    /// Whether a command given no `-a/--account` picks this account.
    #[serde(default)]
    pub default: bool,
    /// `tasklist` command options.
    #[serde(default)]
    pub tasklist: TasklistConfig,
    /// `task` command options.
    #[serde(default)]
    pub task: TaskConfig,
    /// `capture` options.
    #[serde(default)]
    pub capture: CaptureConfig,
    /// Time tracking options.
    #[serde(default)]
    pub time: TimeConfig,
    /// vdir backend: one local directory per tasklist.
    #[cfg(feature = "vdir")]
    pub vdir: Option<VdirConfig>,
    /// pimdir backend: a local store a sync engine fills.
    #[cfg(feature = "pimdir")]
    pub pimdir: Option<PimdirConfig>,
    /// CalDAV backend: a remote calendar home-set.
    #[cfg(feature = "caldav")]
    pub caldav: Option<CaldavConfig>,
}

/// Tasklist-level options.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct TasklistConfig {
    /// Tasklist id the `task` commands use when their `-l/--tasklist`
    /// flag is omitted.
    pub default: Option<String>,
}

/// Task-level options.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct TaskConfig {
    /// Command a task is edited through, spawned on the path of a
    /// temporary iCalendar file it edits in place.
    ///
    /// A shell line or an argv list, the path appended as its last
    /// argument: `composer = "tcal edit"` runs `tcal edit <PATH>`.
    pub composer: Option<CommandConfig>,
}

/// `capture` options.
#[derive(Clone, Debug, Default, Eq, PartialEq, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct CaptureConfig {
    /// Tasklist `capture` writes to, before `tasklist.default` and the
    /// tasklist the backend marks as the default one.
    pub tasklist: Option<String>,
}

/// Time tracking options.
#[derive(Clone, Debug, Default, Eq, PartialEq, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct TimeConfig {
    /// Where `task start` writes a time entry, `local` by default.
    pub strategy: Option<TimeStrategy>,
    /// The calendar the `event` and `journal` strategies write finished
    /// entries to, and `worktime` reads: a collection of the account
    /// `time.account` names, else of this one. Best a calendar of its own,
    /// holding nothing but time entries.
    pub collection: Option<String>,
    /// The account holding `time.collection`, when not this one: tasks on
    /// one server, time entries in another's calendar.
    pub account: Option<String>,
    /// The directory the `local` strategy writes to outside the pimdir
    /// backend, `$XDG_DATA_HOME/unfog/time` by default. Shell-expanded
    /// at load.
    #[serde(default, deserialize_with = "opt_shell_expanded_path")]
    pub directory: Option<PathBuf>,
}

/// Where a time entry goes (pimdir conventions/gtd.md §2).
#[derive(
    Clone, Copy, Debug, Default, Eq, PartialEq, Deserialize, Serialize, JsonSchema, ValueEnum,
)]
#[serde(rename_all = "kebab-case")]
pub enum TimeStrategy {
    /// A VEVENT, `DTEND` set on stop, in `time.collection`.
    Event,
    /// A pair of VJOURNALs, `CATEGORIES:start` then `stop`, in
    /// `time.collection`.
    Journal,
    /// The event shape kept on the device: the local time collection of
    /// a pimdir store, else a vdir directory. Never synced.
    #[default]
    Local,
}

impl fmt::Display for TimeStrategy {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Event => write!(f, "event"),
            Self::Journal => write!(f, "journal"),
            Self::Local => write!(f, "local"),
        }
    }
}

/// vdir backend configuration.
#[cfg(feature = "vdir")]
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct VdirConfig {
    /// Filesystem path of the vdir home: the directory holding one
    /// subdirectory per tasklist. Shell-expanded at load, so `~` and
    /// environment variables both work.
    #[serde(deserialize_with = "shell_expanded_path")]
    pub home_dir: PathBuf,
}

/// pimdir backend configuration.
///
/// A pimdir store is an offline cache a sync engine fills, not a
/// server: unfog reads what the store holds and stages its writes
/// for the next sync to push.
#[cfg(feature = "pimdir")]
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct PimdirConfig {
    /// The store directory, holding the SQLite index and the blob
    /// tree. Shell-expanded at load.
    #[serde(deserialize_with = "shell_expanded_path")]
    pub root: PathBuf,
    /// The account whose collections this client reads, the name the
    /// sync engine groups them under (pimdir STORAGE §9.2).
    ///
    /// Left unset for a store synced by one account, read as that one.
    /// Required for a store several accounts share: opening one with it
    /// unset is refused, one CLI account reading one account of a store.
    #[serde(default)]
    pub account: Option<String>,
}

/// CalDAV backend configuration.
///
/// Locating the calendar home-set takes one of two routes: `server`
/// names the context root to walk from, `home` pins the home-set.
#[cfg(feature = "caldav")]
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct CaldavConfig {
    /// DAV context root. Principal and calendar-home-set discovery
    /// start here, after the `.well-known/caldav` probe of a bare
    /// `https` origin.
    ///
    /// Accepts a full URL, a bare domain or `domain:port`, a bare
    /// authority defaulting to `https`.
    pub server: Option<String>,
    /// Pre-resolved calendar home-set URL, skipping every discovery
    /// step.
    pub home: Option<Url>,
    /// TLS configuration.
    #[serde(default)]
    pub tls: TlsConfig,
    /// Authentication configuration.
    pub auth: CaldavAuthConfig,
}

/// CalDAV authentication configuration.
#[cfg(feature = "caldav")]
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub enum CaldavAuthConfig {
    /// No credentials, for a server that asks for none.
    None,
    /// HTTP Basic (RFC 7617), the usual username and password, often
    /// an app password.
    Basic {
        /// The login to present.
        #[serde(deserialize_with = "shell_expanded_string")]
        username: String,
        /// The password, read from the configuration or from the
        /// standard output of a command.
        password: Secret,
    },
    /// HTTP Bearer (RFC 6750), a provider-issued API token.
    Bearer {
        /// The token, read from the configuration or from the standard
        /// output of a command. An OAuth 2.0 token broker is a command
        /// like any other.
        token: Secret,
    },
}

/// SSL/TLS configuration.
#[cfg(feature = "caldav")]
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct TlsConfig {
    /// TLS implementation. Unset takes the first compiled in, rustls
    /// before native-tls.
    pub provider: Option<TlsProviderConfig>,
    /// rustls options, ignored when native-tls is the provider.
    #[serde(default)]
    pub rustls: RustlsConfig,
    /// PEM certificate to trust, shell-expanded at load.
    ///
    /// Pinned to the server's leaf under rustls and taken as a root
    /// certificate under native-tls.
    #[serde(default, deserialize_with = "opt_shell_expanded_path")]
    pub cert: Option<PathBuf>,
}

/// Which TLS implementation carries the connection.
#[cfg(feature = "caldav")]
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub enum TlsProviderConfig {
    /// The pure-Rust rustls stack.
    Rustls,
    /// The platform's own TLS stack.
    NativeTls,
}

/// rustls-specific options.
#[cfg(feature = "caldav")]
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct RustlsConfig {
    /// Crypto provider. Unset prefers ring, else aws-lc-rs.
    pub crypto: Option<RustlsCryptoConfig>,
}

/// Which cryptographic provider backs rustls.
#[cfg(feature = "caldav")]
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub enum RustlsCryptoConfig {
    /// The aws-lc-rs provider.
    Aws,
    /// The ring provider.
    Ring,
}

#[cfg(feature = "caldav")]
impl TlsConfig {
    /// Builds the runtime [`Tls`] handle the connect helpers expect,
    /// folding in the protocol-level `alpn` list.
    ///
    /// An empty list skips ALPN, so every caller says what it
    /// negotiates.
    pub fn into_tls(self, alpn: Vec<String>) -> Tls {
        Tls {
            provider: self.provider.map(|provider| match provider {
                TlsProviderConfig::Rustls => TlsProvider::Rustls,
                TlsProviderConfig::NativeTls => TlsProvider::NativeTls,
            }),
            rustls: Rustls {
                crypto: self.rustls.crypto.map(|crypto| match crypto {
                    RustlsCryptoConfig::Aws => RustlsCrypto::Aws,
                    RustlsCryptoConfig::Ring => RustlsCrypto::Ring,
                }),
                alpn,
            },
            server: self.cert.map(|cert| TlsServer { cert }),
            client: None,
        }
    }
}

#[cfg(test)]
mod tests {
    use std::env::var;

    use super::*;

    /// The home directory the tilde in a test path stands for.
    fn home() -> PathBuf {
        PathBuf::from(var("HOME").expect("HOME must be set to expand a tilde"))
    }

    /// Expansion happens at deserialize, so no call site can read a
    /// literal `./~/…` directory under the current one.
    #[cfg(feature = "vdir")]
    #[test]
    fn a_vdir_home_expands_its_tilde_at_deserialize() {
        let config: VdirConfig = toml::from_str(r#"home-dir = "~/calendars""#).unwrap();
        assert_eq!(config.home_dir, home().join("calendars"));
    }

    #[cfg(feature = "pimdir")]
    #[test]
    fn a_pimdir_root_expands_its_tilde_at_deserialize() {
        let config: PimdirConfig = toml::from_str(r#"root = "~/store""#).unwrap();
        assert_eq!(config.root, home().join("store"));
    }

    /// The optional path takes the same treatment, and an absent key
    /// still reaches `None` rather than the deserializer.
    #[cfg(feature = "caldav")]
    #[test]
    fn a_tls_certificate_expands_its_tilde_and_stays_optional() {
        let config: TlsConfig = toml::from_str(r#"cert = "~/ca.pem""#).unwrap();
        assert_eq!(config.cert, Some(home().join("ca.pem")));

        let config: TlsConfig = toml::from_str("").unwrap();
        assert_eq!(config.cert, None);
    }

    /// Every spelling a CalDAV endpoint is written in round-trips: a
    /// full URL stays one, and a bare authority is kept verbatim for
    /// the client to resolve.
    #[cfg(feature = "caldav")]
    #[test]
    fn a_caldav_server_takes_a_url_or_a_bare_authority() {
        for spelling in [
            "https://dav.example.org/dav/",
            "http://dav.example.org:8008/",
            "example.org",
            "dav.example.org:8443",
        ] {
            let document = format!("server = \"{spelling}\"\nauth = \"none\"");
            let config: CaldavConfig = toml::from_str(&document).unwrap();
            assert_eq!(config.server.as_deref(), Some(spelling));
        }
    }

    /// The discovery route left with the wizard: the key is now unknown.
    #[cfg(feature = "caldav")]
    #[test]
    fn a_caldav_discover_key_is_unknown() {
        let document = "discover = \"example.org\"\nauth = \"none\"";
        let err = toml::from_str::<CaldavConfig>(document).unwrap_err();
        assert!(err.to_string().contains("discover"), "{err}");
    }

    #[test]
    fn the_sample_configuration_parses() {
        let config: Config = toml::from_str(include_str!("../config.sample.toml")).unwrap();
        assert!(config.accounts["example"].default);
    }
}
