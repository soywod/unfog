---
cairn: log
change: the-configuration-follows-the-family
landed: 2026-11-29
---

# The configuration follows the family

Step 4 of the-family-standards, its proposal being that change's step section. `-c` taking one path per flag (`ConfigFlags`), the loader and `take_account` landed with published-dependencies; this step brings the rest of calendula's configuration contract.

- **Every key checked** (src/config.rs): `deny_unknown_fields` on `Config` and `AccountConfig` too, so a top-level `table.preset` or an account's `tasklst.default` fails the load. The blocks of a backend the build leaves out, and the account `tls` and `proxy` of a build with no network backend, load unread (`IgnoredAny`), and `AccountConfig::blocks`, `backends` and `not_built` tell them apart: `account list` now fills `notBuilt`.
- **The family's keys**: `vdir.root` for `vdir.home-dir`; the `caldav` block takes `alpn`, `proxy`, `tls.client.cert` and `tls.client.key`, an absent `auth` sending no credential; the account `tls` fills the block's own field by field and the account `proxy` a block naming none (`inherit_network`, at `take_named_account`). src/caldav/client.rs resolves the proxy (`ProxyConfig::resolve`, the environment when unset), offers `caldav.alpn`, and parses `server` as calendula does: a value naming a scheme read as written, `ftp://` refused, a non-ASCII host refused naming its Punycode form (`parse_url`, `home` at load too).
- **The welcome** (src/main.rs, src/cli.rs): a missing configuration meets a person at a terminal with pimalaya-cli's `Welcome` on stderr (the shipped sample found by `shipped_sample`, else downloaded), exit 1, and a script or a JSON caller with the failure object naming the path and the sample; a bare `unfog` goes through `meet_bare_invocation`, a bare `--json` run failing `usage-invalid`, exit 2.
- **Codes** (src/error.rs): `account-missing`, `account-default-missing` and `account-default-several`, read from pimalaya-config's `AccountError` by `error::code` and handed to the failure object by `with_code` in `UnfogCommand::execute`; `store-account-ambiguous` and `store-account-unknown` for `pimdir.account` (src/pimdir/client.rs `resolve_account`, calendula's, an account holding no calendar not counted, an unknown name refused where it was accepted).

Tests: tests/first_run.rs, ported from calendula's (help over an existing or broken configuration, a bare `--json` run refused, the missing path named, the path and the sample named under four commands, the JSON failure object), plus `an_account_that_cannot_be_taken_is_refused_coded`; src/config.rs `an_unknown_key_fails_at_every_level`, `a_vdir_home_dir_is_unknown`, `a_home_with_a_unicode_host_is_refused`, `the_account_network_options_fill_the_caldav_block`, `a_block_of_a_backend_left_out_loads_unread` (builds without caldav); src/caldav/client.rs `a_server_of_another_scheme_or_a_unicode_host_is_refused`; `a_store_of_several_accounts_needs_one_named` now checks both codes. Red against the step 3 binary (2f940a5, black box, a scratchpad home): a bare `--json` run printed the help with exit 0, `-a nope` failed with `code: null`, and a top-level `table.preset` loaded.

Verified: `cargo fmt`, `cargo test --all-features` (159 unit tests, 7 first-run tests), `cargo test` over `rustls-ring,vdir` alone (112), tests/caldav.rs against a local Radicale (8 of 8), clippy `-D warnings` with the default features, `--all-features` and each backend alone.

Capabilities moved: config (rewritten), backends (CalDAV locates its home-set two ways).
