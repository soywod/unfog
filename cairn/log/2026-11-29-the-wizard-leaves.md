---
cairn: log
change: the-wizard-leaves
landed: 2026-11-29
---

# The wizard leaves

Step 1 of the-family-standards, its proposal being that change's step section; the owner decided on 2026-11-08 that the family drops its wizards, and pimalaya-cli no longer ships the `wizard`, `caldav` and `spinner` features this one stood on.

- src/wizard/ (7 files, 1,354 lines) is gone, with `configure` and its `wizard` alias, the `wizard` cargo feature, both `offer_configuration`, the `unfog-configure` schema, `AccountConfig::render`, `RENDER_ORDER`, `ENDPOINT_KEYS`, `is_default`, `NO_CONFIG_HINT` and every `Serialize` derive of a configuration type.
- A bare `unfog` prints the help. A missing configuration fails through pimalaya-config's `ConfigMissingError`, naming the path looked at and the sample; the kit's welcome comes with step 4.
- `load_config`, `resolve_account`, `Scope::resolve`, `TaskClient::resolve` and the backend builders no longer take the printer, which only the offer needed.
- io-pim-discovery leaves whole with `caldav.discover`: unfog resolves no domain through DNS. A `caldav.server` naming a bare `https` origin is probed at `.well-known/caldav` (RFC 6764 §5), calendula's code, a redirect off `https` ignored with a warning; a block naming both `server` and `home` is refused. `caldav.discover` now fails the load as an unknown field (`a_caldav_discover_key_is_unknown`).

Verified with published-dependencies, the crate building again only once both landed.

Capabilities moved: config (Configuration), commands (The command tree), backends (added CalDAV locates its home-set two ways).
