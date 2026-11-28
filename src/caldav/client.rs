//! # CalDAV client
//!
//! unfog's wrapper around [`io_webdav`]'s std client. Builds a
//! connected client from a [`CaldavConfig`], leaving its discovery
//! caches populated so a command runs no extra round-trip.

use std::{
    io::{Read, Write},
    ops::{Deref, DerefMut},
    path::PathBuf,
};

use anyhow::{Result, anyhow, bail};
use io_http::{
    coroutine::{HttpCoroutine, HttpCoroutineState, HttpYield},
    rfc6750::bearer::HttpAuthBearer,
    rfc7617::basic::HttpAuthBasic,
    rfc8615::well_known::{Http11WellKnown, Http11WellKnownOutput},
    rfc9110::request::HttpRequest,
};
use io_webdav::{
    client::{WebdavClientStd, WebdavClientStdConnectOptions},
    rfc4918::WebdavAuth,
};
use log::warn;
use pimalaya_config::{secret::SecretResolver, toml::TomlConfig};
use pimalaya_stream::{
    proxy::Proxy,
    stream::{Stream, TlsConnectOptions},
    tls::Tls,
};
use secrecy::ExposeSecret;
use url::Url;

use crate::{
    cli::load_config,
    config::{CaldavAuthConfig, CaldavConfig, ProxyConfig, default_caldav_alpn, parse_url},
};

/// A connected CalDAV client, for the protocol-specific subcommands.
pub struct CaldavClient {
    inner: WebdavClientStd,
}

impl Deref for CaldavClient {
    type Target = WebdavClientStd;

    fn deref(&self) -> &Self::Target {
        &self.inner
    }
}

impl DerefMut for CaldavClient {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.inner
    }
}

/// Opens a connected CalDAV client and walks the discovery chain,
/// resolving the credential through `resolver` so a command another
/// backend of the same account names too is spawned once.
///
/// Follows whichever route the config sets: `home` pins the home-set
/// and skips discovery, `server` names the context root the principal
/// walk starts from, after the `.well-known/caldav` probe of a bare
/// `https` origin (RFC 6764 §5).
pub fn connect(config: &CaldavConfig, resolver: &mut SecretResolver) -> Result<WebdavClientStd> {
    let auth = build_auth(&config.auth, resolver)?;
    let tls = build_tls(config);
    let proxy = ProxyConfig::resolve(config.proxy.clone(), resolver)?;

    if config.home.is_some() && config.server.is_some() {
        bail!("The CalDAV block names both `server` and `home`; keep one");
    }

    if let Some(home) = &config.home {
        let opts = WebdavClientStdConnectOptions { tls, proxy };
        let mut client = WebdavClientStd::connect(home, auth, opts)?;
        client.calendar_home_set = Some(home.clone());
        return Ok(client);
    }

    let server = config
        .server
        .as_ref()
        .ok_or_else(|| anyhow!("CalDAV config needs `server` or `home`"))?;
    let server = parse_server(server)?;

    let server = match server.path() {
        "" | "/" if server.scheme() == "https" => {
            probe_caldav_context_root(&server, &tls, &proxy).unwrap_or(server)
        }
        _ => server,
    };

    let opts = WebdavClientStdConnectOptions { tls, proxy };
    let mut client = WebdavClientStd::connect(&server, auth, opts)?;
    client.calendar_home_set()?;

    Ok(client)
}

/// Probes `.well-known/caldav` (RFC 6764 §5) on a bare-origin `server`
/// with a GET.
///
/// Returns the context-root redirect target when the server publishes
/// one over `https`. Silent: a failed probe or a response without a
/// redirect leaves the origin as is.
///
/// The credential goes wherever the target points, so a redirect to any
/// other scheme (`http`, which would send it in clear) is ignored with a
/// warning, whoever serves the domain's web root.
fn probe_caldav_context_root(server: &Url, tls: &Tls, proxy: &Proxy) -> Option<Url> {
    let host = server.host_str()?;
    let port = server.port_or_known_default()?;
    let request = Http11WellKnown::prepare_request(server.as_str(), "caldav").ok()?;
    let output = run_well_known(host, port, request, tls, proxy).ok()?;
    https_only(output.redirect_url?)
}

/// `target` when its scheme is `https`, none otherwise.
fn https_only(target: Url) -> Option<Url> {
    if target.scheme() == "https" {
        return Some(target);
    }

    warn!("ignore the .well-known/caldav redirect to {target}: it is not https");
    None
}

/// Runs a prepared `.well-known` request over a fresh TLS stream.
fn run_well_known(
    host: &str,
    port: u16,
    request: HttpRequest,
    tls: &Tls,
    proxy: &Proxy,
) -> Result<Http11WellKnownOutput> {
    let opts = TlsConnectOptions {
        tls: tls.clone(),
        proxy: proxy.clone(),
        ..Default::default()
    };
    let mut stream = Stream::connect_tls(host, port, opts)?;
    let mut coroutine = Http11WellKnown::new(request);
    let mut buf = [0u8; 8 * 1024];
    let mut arg: Option<&[u8]> = None;

    loop {
        match coroutine.resume(arg.take()) {
            HttpCoroutineState::Complete(Ok(output)) => return Ok(output),
            HttpCoroutineState::Complete(Err(err)) => return Err(err.into()),
            HttpCoroutineState::Yielded(HttpYield::WantsWrite(bytes)) => {
                stream.write_all(&bytes)?;
            }
            HttpCoroutineState::Yielded(HttpYield::WantsRead) => {
                let n = stream.read(&mut buf)?;
                arg = Some(&buf[..n]);
            }
        }
    }
}

/// Parses a `server` config string into a [`Url`].
///
/// Accepts a full `http` or `https` URL, a bare domain, or `domain:port`.
/// A value naming no scheme (no `://`) is read as `https://` followed by
/// it, since `url` would otherwise read the leading label of
/// `domain:port` as the scheme. A value naming a scheme is read as
/// written: one that does not parse, or names another scheme, is refused
/// rather than prefixed. A host that is not ASCII is refused, naming its
/// Punycode form ([`parse_url`]).
pub fn parse_server(server: &str) -> Result<Url> {
    if !server.contains("://") {
        return parse_url(&format!("https://{server}"));
    }

    let url = parse_url(server)?;

    if !matches!(url.scheme(), "http" | "https") {
        bail!("Cannot read CalDAV server `{server}`: its scheme is not http nor https");
    }

    Ok(url)
}

/// The TLS profile CalDAV connects with.
///
/// The account's `caldav.alpn` wins, else [`default_caldav_alpn`] pins the
/// HTTP/1.1 io-http is the only client for.
fn build_tls(config: &CaldavConfig) -> Tls {
    let alpn = config.alpn.clone().unwrap_or_else(default_caldav_alpn);
    config.tls.clone().into_tls(alpn)
}

/// Resolves the configured credentials into the auth io-webdav sends.
///
/// A secret backed by a command is run here, at first use, unless
/// `resolver` already holds what that same command answered.
fn build_auth(config: &CaldavAuthConfig, resolver: &mut SecretResolver) -> Result<WebdavAuth> {
    Ok(match config {
        CaldavAuthConfig::None => WebdavAuth::None,
        CaldavAuthConfig::Basic { username, password } => WebdavAuth::Basic(HttpAuthBasic {
            username: username.clone(),
            password: resolver.resolve(password.clone())?,
        }),
        CaldavAuthConfig::Bearer { token } => {
            let token = resolver.resolve(token.clone())?;
            WebdavAuth::Bearer(HttpAuthBearer::new(token.expose_secret()))
        }
    })
}

/// Loads the configuration, picks the active account, then connects.
///
/// Bails when the account carries no `[caldav]` block.
pub fn build_caldav_client(
    config_paths: &[PathBuf],
    account_name: Option<&str>,
) -> Result<CaldavClient> {
    let mut config = load_config(config_paths)?;
    let (name, mut account_config) = config.take_account(account_name)?;

    let caldav_config = account_config
        .caldav
        .take()
        .ok_or_else(|| anyhow!("CalDAV configuration is missing for account `{name}`"))?;

    let inner = connect(&caldav_config, &mut SecretResolver::new())?;

    Ok(CaldavClient { inner })
}

#[cfg(test)]
mod tests {
    use super::parse_server;

    /// Every spelling a user writes a context root in resolves, and a
    /// bare authority takes `https` rather than reading its first label
    /// as a scheme.
    #[test]
    fn a_bare_authority_defaults_to_https_and_a_full_url_is_kept() {
        let parsed = |server| parse_server(server).unwrap().to_string();

        assert_eq!(
            parsed("https://dav.example.org/dav/"),
            "https://dav.example.org/dav/"
        );
        assert_eq!(
            parsed("http://dav.example.org:8008/"),
            "http://dav.example.org:8008/"
        );
        assert_eq!(parsed("example.org"), "https://example.org/");
        assert_eq!(
            parsed("dav.example.org:8443"),
            "https://dav.example.org:8443/"
        );
    }

    /// A scheme named is read as written, never prefixed: another one
    /// than http and https is refused, and so is a host that is not ASCII.
    #[test]
    fn a_server_of_another_scheme_or_a_unicode_host_is_refused() {
        let err = parse_server("ftp://dav.example.org/").unwrap_err();
        assert!(err.to_string().contains("scheme"), "{err}");

        let err = parse_server("bücher.example").unwrap_err();
        assert!(err.to_string().contains("Punycode"), "{err}");
    }
}
