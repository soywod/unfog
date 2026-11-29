# ⏱ Unfog [![Matrix](https://img.shields.io/badge/chat-%23pimalaya-blue?style=flat&logo=matrix&logoColor=white)](https://matrix.to/#/#pimalaya:matrix.org) [![Mastodon](https://img.shields.io/badge/news-%40pimalaya-blue?style=flat&logo=mastodon&logoColor=white)](https://fosstodon.org/@pimalaya) [![Sponsor](https://img.shields.io/badge/sponsor-pink?style=flat&logo=github-sponsors&logoColor=white)](https://pimalaya.org/sponsor/)

CLI to manage tasks

```sh
$ unfog gtd inbox --json
```

```json
{
  "view": "inbox",
  "query": "kind:task -status:completed -status:cancelled category:inbox",
  "tasks": [
    {
      "shortId": "call",
      "account": "home",
      "tasklist": "tasks",
      "waitedDays": null,
      "id": "call-ada",
      "queued": false,
      "uid": "call-ada",
      "summary": "Call Ada about the lease",
      "description": null,
      "start": null,
      "due": null,
      "status": null,
      "completed": null,
      "priority": null,
      "percentComplete": null,
      "categories": [
        "Inbox"
      ],
      "parent": null,
      "url": null,
      "alarms": [],
      "created": "20261101T000000Z",
      "stamp": "20261101T000000Z",
      "contacts": [],
      "mid": null
    }
  ],
  "errors": []
}
```

> [!NOTE]
> Unfog 2 is a rewrite in Rust, not released yet: its tasks are plain iCalendar tasks wherever an account keeps them. [MIGRATION.md](./MIGRATION.md) says how a 1.x store comes along.

## Table of contents

- [Features](#features)
- [RFC coverage](#rfc-coverage)
- [Installation](#installation)
- [Configuration](#configuration)
  - [Fastmail](#fastmail)
  - [Local stores](#local-stores)
- [Usage](#usage)
- [Alternatives](#alternatives)
- [AI policy](https://github.com/pimalaya/.github/blob/master/AI_POLICY.md)
- [License](#license)
- [Social](#social)
- [Contributing](./CONTRIBUTING.md)
- [Sponsoring](#sponsoring)

## Features

- **Getting Things Done**: capture, clarify, the Inbox, Next, Waiting and Someday views, the weekly review
- **Plain iCalendar tasks** (VTODO) other clients read and write, across every configured account
- **Backends**: CalDAV, vdir, and pimdir, the offline store [Neverest](https://github.com/pimalaya/neverest) syncs
- **Time tracking** kept as events in a calendar of your own: start, stop, status and worktime
- **Unified API** for tasklists and tasks, each backend declaring what it serves
- **REPL** and **MCP server** over the configured accounts
- **JSON output** of every command, described by `unfog json-schema`
- **TLS** via Rustls (`rustls-ring` default, `rustls-aws`) or Native TLS (`native-tls`)

## RFC coverage

| RFC    | What is covered                                                                              |
|--------|----------------------------------------------------------------------------------------------|
| [4791] | CalDAV: calendar collections taking VTODO, calendar object resources, the calendar-query report |
| [4918] | WebDAV: the PROPFIND, PROPPATCH, MOVE, GET, PUT and DELETE methods CalDAV builds on           |
| [5397] | Current-user-principal, the first step of the CalDAV discovery walk                           |
| [5545] | iCalendar: tasks (VTODO) and their relations, time entries as transparent events (VEVENT)     |
| [6750] | HTTP Bearer authentication, for a provider-issued or broker-refreshed API token               |
| [6764] | The `.well-known/caldav` context root a CalDAV server is probed at                            |
| [7617] | HTTP Basic authentication                                                                     |

[4791]: https://www.rfc-editor.org/rfc/rfc4791
[4918]: https://www.rfc-editor.org/rfc/rfc4918
[5397]: https://www.rfc-editor.org/rfc/rfc5397
[5545]: https://www.rfc-editor.org/rfc/rfc5545
[6750]: https://www.rfc-editor.org/rfc/rfc6750
[6764]: https://www.rfc-editor.org/rfc/rfc6764
[7617]: https://www.rfc-editor.org/rfc/rfc7617

## Installation

Unfog 2 is not released yet: install it from the `master` branch.

<details>
  <summary>Cargo</summary>

  ```sh
  cargo install --locked --git https://github.com/pimalaya/unfog.git
  ```
</details>

<details>
  <summary>Nix</summary>

  ```sh
  nix profile install github:pimalaya/unfog
  ```
</details>

<details>
  <summary>Sources</summary>

  Requires [Rust](https://www.rust-lang.org/tools/install) 1.89 or later:

  ```sh
  git clone https://github.com/pimalaya/unfog
  cd unfog
  cargo build --release --locked
  ```

  The binary lands at target/release/unfog.
</details>

Once released, the installer will fetch the latest release, its sample configuration beside it:

```sh
curl -sSL https://raw.githubusercontent.com/pimalaya/unfog/master/install.sh | PREFIX=~/.local sh
```

## Configuration

A TOML configuration is loaded from every existing path among the following, each one deep-merged on top of the ones before:

- `$XDG_CONFIG_HOME/unfog/config.toml`
- `$HOME/.config/unfog/config.toml`
- `$HOME/.unfogrc`

Override the path with `-c <PATH>`, repeated to merge several files. Unfog never writes it: run `unfog` once to be shown how to start one.

> [!TIP]
> See [config.sample.toml](./config.sample.toml) for a complete configuration of one example account with commented fields; rename the account and uncomment what you need.

Tasks and time entries live in the account's backends, nowhere else. `time.collection` names the calendar time entries go to, which must take events: a tasklist `unfog tasklist create` makes takes tasks alone.

### Fastmail

Standard CalDAV with an [app password](https://www.fastmail.help/hc/en-us/articles/360058752854). `unfog tasklist list` names the tasklist ids `tasklist.default` takes.

```toml
[accounts.fastmail]

caldav.server = "https://caldav.fastmail.com/dav/"
caldav.auth.basic.username = "example@fastmail.com"
caldav.auth.basic.password.command = "pass show fastmail"
tasklist.default = "<TASKLIST-ID>"
```

### Local stores

An account reads a vdir home, a directory per tasklist, or the pimdir store Neverest syncs, with no server. A write on pimdir is queued for the next sync, `unfog pimdir queue list` showing what waits.

```toml
[accounts.local]

vdir.root = "~/Tasks"
tasklist.default = "tasks"
```

## Usage

**Step 1**: once your first account is configured, check that every backend answers:

```sh
unfog account check
```

**Step 2**: capture what comes to mind:

```sh
unfog gtd capture Call Ada about the lease
```

**Step 3**: clarify the Inbox, one task at a time, then act on what is next:

```sh
unfog gtd clarify
unfog gtd next
```

Every view spans every configured account unless `-a` names one, and each command's `--help` details its flags, exit codes and JSON output. More use cases:

```sh
# Clarify a task without a prompt, by the short id a view prints
unfog gtd clarify call --next -C phone

# Walk the weekly review
unfog gtd review

# Keep the time spent on a task, then report the week
unfog task start call
unfog task stop
unfog worktime --since 2026-11-23

# Bring the tasks and the time of a 1.x store
unfog import ~/.config/unfog/store

# Serve the accounts to an AI agent, writes allowed
unfog mcp --allow-write
```

## Alternatives

- [Taskwarrior](https://taskwarrior.org/): a task manager in its own format, synced through its own server
- [todoman](https://github.com/pimutils/todoman): a CLI for the VTODOs of a vdir, a sync tool such as vdirsyncer reaching the server
- [todo.txt](https://github.com/todotxt/todo.txt-cli): tasks as lines of a plain text file

## License

This project is licensed under either of:

- [MIT license](LICENSE-MIT)
- [Apache License, Version 2.0](LICENSE-APACHE)

## Social

- Chat on [Matrix](https://matrix.to/#/#pimalaya:matrix.org)
- News on [Mastodon](https://fosstodon.org/@pimalaya) or [RSS](https://fosstodon.org/@pimalaya.rss)
- Mail at [pimalaya.org@posteo.net](mailto:pimalaya.org@posteo.net)

## Sponsoring

[![nlnet](https://nlnet.nl/logo/banner-160x60.png)](https://nlnet.nl/)

Special thanks to the [NLnet foundation](https://nlnet.nl/) and the [European Commission](https://www.ngi.eu/) that have been financially supporting the project for years:

- 2022 → 2023: [NGI Assure](https://nlnet.nl/project/Himalaya/)
- 2023 → 2024: [NGI Zero Entrust](https://nlnet.nl/project/Pimalaya/)
- 2024 → 2026: [NGI Zero Core](https://nlnet.nl/project/Pimalaya-PIM/)
- 2026 → 2027: [NGI Zero Commons Fund](https://nlnet.nl/project/Pimalaya-pimdir/)

This program is part of Pimalaya, free software funded entirely by grants and donations. If you find it useful, consider [sponsoring](https://pimalaya.org/sponsor/) its development:

[![GitHub](https://img.shields.io/badge/-GitHub%20Sponsors-fafbfc?logo=GitHub%20Sponsors)](https://github.com/sponsors/soywod)
[![Ko-fi](https://img.shields.io/badge/-Ko--fi-ff5e5a?logo=Ko-fi&logoColor=ffffff)](https://ko-fi.com/pimalaya)
[![Buy Me a Coffee](https://img.shields.io/badge/-Buy%20Me%20a%20Coffee-ffdd00?logo=Buy%20Me%20A%20Coffee&logoColor=000000)](https://www.buymeacoffee.com/pimalaya)
[![Liberapay](https://img.shields.io/badge/-Liberapay-f6c915?logo=Liberapay&logoColor=222222)](https://liberapay.com/pimalaya)
[![thanks.dev](https://img.shields.io/badge/-thanks.dev-000000?logo=data:image/svg+xml;base64,PHN2ZyB3aWR0aD0iMjQuMDk3IiBoZWlnaHQ9IjE3LjU5NyIgY2xhc3M9InctMzYgbWwtMiBsZzpteC0wIHByaW50Om14LTAgcHJpbnQ6aW52ZXJ0IiB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciPjxwYXRoIGQ9Ik05Ljc4MyAxNy41OTdINy4zOThjLTEuMTY4IDAtMi4wOTItLjI5Ny0yLjc3My0uODktLjY4LS41OTMtMS4wMi0xLjQ2Mi0xLjAyLTIuNjA2di0xLjM0NmMwLTEuMDE4LS4yMjctMS43NS0uNjc4LTIuMTk1LS40NTItLjQ0Ni0xLjIzMi0uNjY5LTIuMzQtLjY2OUgwVjcuNzA1aC41ODdjMS4xMDggMCAxLjg4OC0uMjIyIDIuMzQtLjY2OC40NTEtLjQ0Ni42NzctMS4xNzcuNjc3LTIuMTk1VjMuNDk2YzAtMS4xNDQuMzQtMi4wMTMgMS4wMjEtMi42MDZDNS4zMDUuMjk3IDYuMjMgMCA3LjM5OCAwaDIuMzg1djEuOTg3aC0uOTg1Yy0uMzYxIDAtLjY4OC4wMjctLjk4LjA4MmExLjcxOSAxLjcxOSAwIDAgMC0uNzM2LjMwN2MtLjIwNS4xNTYtLjM1OC4zODQtLjQ2LjY4Mi0uMTAzLjI5OC0uMTU0LjY4Mi0uMTU0IDEuMTUxVjUuMjNjMCAuODY3LS4yNDkgMS41ODYtLjc0NSAyLjE1NS0uNDk3LjU2OS0xLjE1OCAxLjAwNC0xLjk4MyAxLjMwNXYuMjE3Yy44MjUuMyAxLjQ4Ni43MzYgMS45ODMgMS4zMDUuNDk2LjU3Ljc0NSAxLjI4Ny43NDUgMi4xNTR2MS4wMjFjMCAuNDcuMDUxLjg1NC4xNTMgMS4xNTIuMTAzLjI5OC4yNTYuNTI1LjQ2MS42ODIuMTkzLjE1Ny40MzcuMjYuNzMyLjMxMi4yOTUuMDUuNjIzLjA3Ni45ODQuMDc2aC45ODVabTE0LjMxNC03LjcwNmgtLjU4OGMtMS4xMDggMC0xLjg4OC4yMjMtMi4zNC42NjktLjQ1LjQ0NS0uNjc3IDEuMTc3LS42NzcgMi4xOTVWMTQuMWMwIDEuMTQ0LS4zNCAyLjAxMy0xLjAyIDIuNjA2LS42OC41OTMtMS42MDUuODktMi43NzQuODloLTIuMzg0di0xLjk4OGguOTg0Yy4zNjIgMCAuNjg4LS4wMjcuOTgtLjA4LjI5Mi0uMDU1LjUzOC0uMTU3LjczNy0uMzA4LjIwNC0uMTU3LjM1OC0uMzg0LjQ2LS42ODIuMTAzLS4yOTguMTU0LS42ODIuMTU0LTEuMTUydi0xLjAyYzAtLjg2OC4yNDgtMS41ODYuNzQ1LTIuMTU1LjQ5Ny0uNTcgMS4xNTgtMS4wMDQgMS45ODMtMS4zMDV2LS4yMTdjLS44MjUtLjMwMS0xLjQ4Ni0uNzM2LTEuOTgzLTEuMzA1LS40OTctLjU3LS43NDUtMS4yODgtLjc0NS0yLjE1NXYtMS4wMmMwLS40Ny0uMDUxLS44NTQtLjE1NC0xLjE1Mi0uMTAyLS4yOTgtLjI1Ni0uNTI2LS40Ni0uNjgyYTEuNzE5IDEuNzE5IDAgMCAwLS43MzctLjMwNyA1LjM5NSA1LjM5NSAwIDAgMC0uOTgtLjA4MmgtLjk4NFYwaDIuMzg0YzEuMTY5IDAgMi4wOTMuMjk3IDIuNzc0Ljg5LjY4LjU5MyAxLjAyIDEuNDYyIDEuMDIgMi42MDZ2MS4zNDZjMCAxLjAxOC4yMjYgMS43NS42NzggMi4xOTUuNDUxLjQ0NiAxLjIzMS42NjggMi4zNC42NjhoLjU4N3oiIGZpbGw9IiNmZmYiLz48L3N2Zz4=)](https://thanks.dev/u/gh/soywod)
[![PayPal](https://img.shields.io/badge/-PayPal-0079c1?logo=PayPal&logoColor=ffffff)](https://www.paypal.com/paypalme/soywod)
