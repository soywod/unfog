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
//! Every block sets `deny_unknown_fields`, so a typo fails the load. The
//! block of a backend left out of the build loads unread into
//! [`AccountConfig`], so one file serves every build. A key or a table
//! unfog does not read fails as any unknown one does.

use std::collections::HashMap;
#[cfg(any(feature = "vdir", feature = "pimdir", feature = "caldav"))]
use std::path::PathBuf;

#[cfg(feature = "caldav")]
use anyhow::{Result, bail};
#[cfg(feature = "caldav")]
use pimalaya_config::secret::{Secret, SecretResolver};
#[cfg(feature = "caldav")]
use pimalaya_config::toml::opt_shell_expanded_path;
#[cfg(any(feature = "vdir", feature = "pimdir", feature = "caldav"))]
use pimalaya_config::toml::shell_expanded_path;
#[cfg(feature = "caldav")]
use pimalaya_config::toml::shell_expanded_string;
use pimalaya_config::{command::CommandConfig, toml::TomlConfig};
#[cfg(feature = "caldav")]
use pimalaya_stream::{
    proxy::{Proxy, ProxyAuth},
    tls::{Rustls, RustlsCrypto, Tls, TlsClient, TlsProvider, TlsServer},
};
#[cfg(feature = "caldav")]
use secrecy::SecretString;
use serde::Deserialize;
#[cfg(not(all(feature = "vdir", feature = "pimdir", feature = "caldav")))]
use serde::de::IgnoredAny;
#[cfg(feature = "caldav")]
use serde::{Deserializer, de::Error as _};
#[cfg(feature = "caldav")]
use url::{ParseError, Url};

/// The whole configuration file: global options and every account,
/// refusing a key it does not know.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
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
        let entry = self.accounts.remove_entry(name);

        #[cfg(feature = "caldav")]
        let entry = entry.map(|(name, mut account)| {
            account.inherit_network();
            (name, account)
        });

        entry
    }
}

/// One account: the backends it reads tasks from, plus whatever it
/// overrides of the global options, refusing a key it does not know.
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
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
    /// Proxy every network backend of this account goes through, unless
    /// its own block names one.
    #[cfg(feature = "caldav")]
    #[serde(default)]
    pub proxy: Option<ProxyConfig>,
    /// TLS every network backend of this account uses, each field its own
    /// `tls` leaves unset taking the account's.
    #[cfg(feature = "caldav")]
    pub tls: Option<TlsConfig>,
    /// vdir backend: one local directory per tasklist.
    #[cfg(feature = "vdir")]
    pub vdir: Option<VdirConfig>,
    /// pimdir backend: a local store a sync engine fills.
    #[cfg(feature = "pimdir")]
    pub pimdir: Option<PimdirConfig>,
    /// CalDAV backend: a remote calendar home-set.
    #[cfg(feature = "caldav")]
    pub caldav: Option<CaldavConfig>,
    /// The vdir block, loaded unread by a build without vdir.
    #[cfg(not(feature = "vdir"))]
    #[serde(default)]
    pub vdir: Option<IgnoredAny>,
    /// The pimdir block, loaded unread by a build without pimdir.
    #[cfg(not(feature = "pimdir"))]
    #[serde(default)]
    pub pimdir: Option<IgnoredAny>,
    /// The CalDAV block, loaded unread by a build without CalDAV.
    #[cfg(not(feature = "caldav"))]
    #[serde(default)]
    pub caldav: Option<IgnoredAny>,
    /// The account proxy, loaded unread by a build with no network backend.
    #[cfg(not(feature = "caldav"))]
    #[serde(default)]
    #[allow(dead_code)]
    pub proxy: Option<IgnoredAny>,
    /// The account TLS, loaded unread by a build with no network backend.
    #[cfg(not(feature = "caldav"))]
    #[serde(default)]
    #[allow(dead_code)]
    pub tls: Option<IgnoredAny>,
}

impl AccountConfig {
    /// The backends the account carries a block for, as `--backend`
    /// spells them, in the order `auto` tries them, each with whether this
    /// build serves it.
    pub fn blocks(&self) -> Vec<(&'static str, bool)> {
        let blocks = [
            ("vdir", self.vdir.is_some(), cfg!(feature = "vdir")),
            ("pimdir", self.pimdir.is_some(), cfg!(feature = "pimdir")),
            ("caldav", self.caldav.is_some(), cfg!(feature = "caldav")),
        ];
        let carried = blocks.into_iter().filter(|(_, carried, _)| *carried);
        carried.map(|(name, _, built)| (name, built)).collect()
    }

    /// The backends the account carries a block for and this build serves,
    /// in the order `auto` tries them.
    pub fn backends(&self) -> Vec<&'static str> {
        let blocks = self.blocks().into_iter();
        blocks
            .filter_map(|(name, built)| built.then_some(name))
            .collect()
    }

    /// The backends the account carries a block for and this build leaves
    /// out, in the order `auto` tries them.
    pub fn not_built(&self) -> Vec<&'static str> {
        let blocks = self.blocks().into_iter();
        blocks
            .filter_map(|(name, built)| (!built).then_some(name))
            .collect()
    }

    /// Hands the account `proxy` to the CalDAV block naming none of its
    /// own, and the account `tls` to it field by field.
    #[cfg(feature = "caldav")]
    fn inherit_network(&mut self) {
        let Some(caldav) = self.caldav.as_mut() else {
            return;
        };

        if let Some(proxy) = &self.proxy {
            caldav.proxy.get_or_insert_with(|| proxy.clone());
        }

        if let Some(tls) = &self.tls {
            caldav.tls.inherit(tls);
        }
    }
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
    /// The calendar time entries are kept in, and `worktime` reads: a
    /// collection of the account `time.account` names, else of this one,
    /// taking VEVENT. Best a calendar of its own, holding nothing but time
    /// entries. Unset, `task start` and `import` refuse to track time.
    pub collection: Option<String>,
    /// The account holding `time.collection`, when not this one: tasks on
    /// one server, time entries in another's calendar.
    pub account: Option<String>,
}

/// vdir backend configuration.
#[cfg(feature = "vdir")]
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct VdirConfig {
    /// Filesystem path of the vdir home: the directory holding one
    /// subdirectory per tasklist. Shell-expanded at load, so `~` and
    /// environment variables both work, as in `pimdir.root`.
    #[serde(deserialize_with = "shell_expanded_path")]
    pub root: PathBuf,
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
    /// authority defaulting to `https`. The host is ASCII, an
    /// internationalised one written in Punycode.
    pub server: Option<String>,
    /// Pre-resolved calendar home-set URL, skipping every discovery
    /// step. The host is ASCII, as for `server`.
    #[serde(default, deserialize_with = "ascii_url")]
    pub home: Option<Url>,
    /// TLS configuration, each field it leaves unset taking the account's
    /// `tls`.
    #[serde(default)]
    pub tls: TlsConfig,
    /// ALPN identifiers offered during the TLS handshake, unset offering
    /// [`default_caldav_alpn`].
    pub alpn: Option<Vec<String>>,
    /// Proxy the CalDAV connection goes through, overriding the account's
    /// `proxy`, and then the `all_proxy` and `https_proxy` environment
    /// variables.
    pub proxy: Option<ProxyConfig>,
    /// Authentication configuration, absent sending no credential.
    #[serde(default)]
    pub auth: CaldavAuthConfig,
}

/// ALPN identifiers CalDAV offers when `caldav.alpn` names none, pinning
/// the HTTP/1.1 io-http speaks.
#[cfg(feature = "caldav")]
pub fn default_caldav_alpn() -> Vec<String> {
    vec![String::from("http/1.1")]
}

/// Parses `input` into a URL, a host that is not ASCII refused with the
/// way out: its Punycode form.
#[cfg(feature = "caldav")]
pub fn parse_url(input: &str) -> Result<Url> {
    let host = host_of(input);

    if !host.is_ascii() {
        bail!("Host `{host}` is not ASCII: write it in its Punycode form (xn--...)");
    }

    match Url::parse(input) {
        Err(ParseError::IdnaError) => {
            bail!("Host `{host}` is not ASCII: write it in its Punycode form (xn--...)")
        }
        result => Ok(result?),
    }
}

/// Deserializes an optional URL through [`parse_url`].
#[cfg(feature = "caldav")]
fn ascii_url<'de, D: Deserializer<'de>>(deserializer: D) -> Result<Option<Url>, D::Error> {
    let input = String::deserialize(deserializer)?;
    let url = parse_url(&input).map_err(D::Error::custom)?;
    Ok(Some(url))
}

/// The host `input` names, as written: what follows the scheme, short of
/// the path, the user info and the port.
#[cfg(feature = "caldav")]
fn host_of(input: &str) -> &str {
    let rest = input.split_once("://").map_or(input, |(_, rest)| rest);
    let authority = rest.split(['/', '?', '#']).next().unwrap_or(rest);
    let host = authority
        .rsplit_once('@')
        .map_or(authority, |(_, host)| host);

    match host.rsplit_once(':') {
        Some((name, port)) if port.bytes().all(|b| b.is_ascii_digit()) => name,
        _ => host,
    }
}

/// CalDAV authentication configuration.
#[cfg(feature = "caldav")]
#[derive(Clone, Debug, Default, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub enum CaldavAuthConfig {
    /// No credentials, for a server that asks for none: no `auth` at all
    /// reads as this.
    #[default]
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

/// Proxy configuration.
///
/// `url` is a `socks5://`, `socks5h://` or `http://` proxy URL. Its user
/// info authenticates too, but `username` and `password` keep the secret
/// out of the URL.
#[cfg(feature = "caldav")]
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct ProxyConfig {
    /// The proxy URL.
    pub url: String,
    /// The proxy username, required by `password`.
    pub username: Option<String>,
    /// The proxy password, read from the configuration or from the
    /// standard output of a command.
    pub password: Option<Secret>,
}

#[cfg(feature = "caldav")]
impl ProxyConfig {
    /// Resolves an optional configuration, an absent one reading the
    /// environment at connect time.
    pub fn resolve(config: Option<Self>, resolver: &mut SecretResolver) -> Result<Proxy> {
        match config {
            Some(config) => config.try_into_proxy(resolver),
            None => Ok(Proxy::System),
        }
    }

    /// Resolves the configuration into a runtime [`Proxy`], the password
    /// going through `resolver`.
    pub fn try_into_proxy(self, resolver: &mut SecretResolver) -> Result<Proxy> {
        let mut proxy = Proxy::from_url(&self.url)?;

        let auth = match (self.username, self.password) {
            (None, None) => return Ok(proxy),
            (None, Some(_)) => bail!("Proxy password requires a username"),
            (Some(user), pass) => ProxyAuth {
                user,
                pass: match pass {
                    Some(pass) => resolver.resolve(pass)?,
                    None => SecretString::default(),
                },
            },
        };

        match &mut proxy {
            Proxy::Socks5 { auth: slot, .. } | Proxy::Http { auth: slot, .. } => {
                *slot = Some(auth);
            }
            Proxy::None | Proxy::System => {}
        }

        Ok(proxy)
    }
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
    /// A client certificate, presented when the server asks for one.
    pub client: Option<TlsClientConfig>,
}

#[cfg(feature = "caldav")]
impl TlsConfig {
    /// Takes from `account` each field this block leaves unset: the
    /// provider, the rustls crypto, the trusted certificate and the
    /// client certificate.
    pub fn inherit(&mut self, account: &TlsConfig) {
        if self.provider.is_none() {
            self.provider.clone_from(&account.provider);
        }
        if self.rustls.crypto.is_none() {
            self.rustls.crypto.clone_from(&account.rustls.crypto);
        }
        if self.cert.is_none() {
            self.cert.clone_from(&account.cert);
        }
        if self.client.is_none() {
            self.client.clone_from(&account.client);
        }
    }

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
            client: self.client.map(|client| TlsClient {
                cert: client.cert,
                key: client.key,
            }),
        }
    }
}

/// Client certificate configuration, both in PEM format.
#[cfg(feature = "caldav")]
#[derive(Clone, Debug, Deserialize)]
#[serde(rename_all = "kebab-case", deny_unknown_fields)]
pub struct TlsClientConfig {
    /// The certificate, optionally followed by its intermediates.
    #[serde(deserialize_with = "shell_expanded_path")]
    pub cert: PathBuf,
    /// The private key, PKCS#8 under native-tls.
    #[serde(deserialize_with = "shell_expanded_path")]
    pub key: PathBuf,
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

#[cfg(test)]
mod tests {
    use super::*;

    /// The home directory the tilde in a test path stands for.
    #[cfg(any(feature = "vdir", feature = "pimdir", feature = "caldav"))]
    fn home() -> PathBuf {
        PathBuf::from(std::env::var("HOME").expect("HOME must be set to expand a tilde"))
    }

    /// Expansion happens at deserialize, so no call site can read a
    /// literal `./~/…` directory under the current one.
    #[cfg(feature = "vdir")]
    #[test]
    fn a_vdir_root_expands_its_tilde_at_deserialize() {
        let config: VdirConfig = toml::from_str(r#"root = "~/tasks""#).unwrap();
        assert_eq!(config.root, home().join("tasks"));
    }

    /// The vdir home took calendula's spelling: the former key is
    /// unknown.
    #[cfg(feature = "vdir")]
    #[test]
    fn a_vdir_home_dir_is_unknown() {
        let err = toml::from_str::<VdirConfig>(r#"home-dir = "~/tasks""#).unwrap_err();
        assert!(err.to_string().contains("home-dir"), "{err}");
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
            let document = format!("server = \"{spelling}\"");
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

    /// A CalDAV home naming a host that is not ASCII is refused at load,
    /// naming the host and the way out.
    #[cfg(feature = "caldav")]
    #[test]
    fn a_home_with_a_unicode_host_is_refused() {
        let document = r#"home = "https://bücher.example/dav/""#;
        let err = toml::from_str::<CaldavConfig>(document).unwrap_err();
        let message = err.to_string();
        assert!(message.contains("bücher.example"), "{message}");
        assert!(message.contains("Punycode"), "{message}");

        let document = r#"home = "https://xn--bcher-kva.example/dav/""#;
        toml::from_str::<CaldavConfig>(document).unwrap();
    }

    /// The account `tls` and `proxy` reach the CalDAV block, its own
    /// fields winning one by one.
    #[cfg(feature = "caldav")]
    #[test]
    fn the_account_network_options_fill_the_caldav_block() {
        let document = r#"
            [accounts.work]
            default = true
            proxy.url = "socks5h://localhost:1080"
            tls.provider = "rustls"
            tls.cert = "/account.pem"
            caldav.server = "dav.example.org"
            caldav.tls.cert = "/own.pem"
        "#;
        let mut config: Config = toml::from_str(document).unwrap();
        let (_, account) = config.take_account(None).unwrap();
        let caldav = account.caldav.unwrap();

        assert!(matches!(
            caldav.tls.provider,
            Some(TlsProviderConfig::Rustls)
        ));
        assert_eq!(caldav.tls.cert, Some(PathBuf::from("/own.pem")));
        assert_eq!(caldav.proxy.unwrap().url, "socks5h://localhost:1080");
    }

    /// A key unfog does not read fails the load at every level, the top
    /// and the account included.
    #[test]
    fn an_unknown_key_fails_at_every_level() {
        for document in [
            "table.preset = \"x\"",
            "[accounts.a]\ntasklst.default = \"x\"",
            "[accounts.a]\ntask.list.table.id-color = \"red\"",
        ] {
            assert!(toml::from_str::<Config>(document).is_err(), "{document}");
        }
    }

    /// The block of a backend this build leaves out loads unread, so one
    /// file serves every build.
    #[cfg(not(feature = "caldav"))]
    #[test]
    fn a_block_of_a_backend_left_out_loads_unread() {
        let document = "[accounts.a]\ncaldav.server = \"x\"\ncaldav.unknown = 1";
        let config: Config = toml::from_str(document).unwrap();
        assert_eq!(config.accounts["a"].not_built(), ["caldav"]);
    }

    /// The time strategies left with the place they wrote to: their keys
    /// fail the load as any unknown one does.
    #[test]
    fn a_time_strategy_or_directory_is_unknown() {
        for document in ["strategy = \"local\"", "directory = \"~/time\""] {
            let err = toml::from_str::<TimeConfig>(document).unwrap_err();
            let key = document.split(' ').next().unwrap();
            assert!(err.to_string().contains(key), "{err}");
        }
    }

    #[test]
    fn the_sample_configuration_parses() {
        let config: Config = toml::from_str(include_str!("../config.sample.toml")).unwrap();
        assert!(config.accounts["example"].default);
    }
}
