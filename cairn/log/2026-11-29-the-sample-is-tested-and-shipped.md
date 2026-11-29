---
cairn: log
change: the-sample-is-tested-and-shipped
landed: 2026-11-29
---

# The sample is tested and shipped

Step 9 of the-family-standards, its proposal being that change's step section.

- **The sample** is on calendula's shape: one `[accounts.example]`, dotted keys, every line commented but `default = true`, one tab-aligned note per key with the other values it takes in brackets, `exit 127` for every secret command. The global section and the long prose go, the notes carrying the rules.
- **The test** `the_sample_configuration_parses_with_each_variant`, calendula's, replaces `the_sample_configuration_parses`: the sample loads through `Config::load` as written, then once per rank fully uncommented, each key taking each value in turn, `caldav.auth.bearer` replacing `caldav.auth.basic` from the second rank, every variant declaring the vdir, pimdir and CalDAV blocks. Checked against a sample whose commented `caldav.auth.bearer.tokn.command` it refused.
- **Shipped**: package.nix installs share/doc/unfog/config.sample.toml (checked on `nix build`), the release archives carry it with the package's share/, and install.sh, now calendula's POSIX one, copies it under its prefix when the archive holds it.

Capabilities moved: config (One sample configuration, tested and shipped), packaging (The sample ships beside the binary).
