---
cairn: change
change: the-family-standards
---

# Journal of the night run, 2026-11-29

Owner's grant: unsigned local commits on master, no push, no tag, no publish, no live run. Defaults taken where the plan leaves a choice, one line each.

## Summary

(written at the end of the run)

## Lines

- 00:00 D7 details taken as written in the proposal: the stop carries the whole span, a closed start is swept once both are live.
- 00:00 `import` kept in scope.
- 00:25 step 2: a CalDAV listing the server truncated, or whose items came without data, is logged as a warning (io-webdav 0.14 reports both); step 5 turns them into item errors.
- 00:25 step 2: a pimdir `task delete` now names the body it read (`Remove.if_match`, new in io-pimdir 1.0), so the owner parks a delete of a task a sync changed since, as calendula's `event delete` does.
- 00:25 step 2: io-pimdir 1.0 refuses a store file other users can read as `store-exposed` before reading it; `a_store_failing_to_open_carries_its_code` now writes its garbage database 0600 in a 0700 directory to reach the `sql` refusal it tests.
- 00:25 step 2: the build with no backend (`--no-default-features --features rustls-ring`) fails clippy -D warnings on 21 unread arguments and stand-ins, left for step 10 (every-feature-set-builds-clean) as calendula left its own.
- 00:25 steps 1 and 2 land as one commit with two log entries: neither builds without the other, and the tree at 116ec9f built neither. Each step logs under its own id, its proposal being the umbrella's step section, rather than a change folder of its own.
- 00:41 step 3: the red check of the old binary's `task start` with no `time.collection` wrote a running entry into ~/.local/share/unfog/time, the default `local` place, outside the scratchpad; the directory did not exist before (created at the same second), so the file and both directories were removed. The other red checks ran in the scratchpad.
- 00:56 step 5 lands in parts, each a commit logged under the-outputs-follow-the-family: exit statuses first, then the codes, then the shapes and item errors, then the text.
- 01:03 step 5 codes: a task create or update given a source holding two tasks of different UIDs wrote both into one item (found writing `a_source_holding_two_tasks_is_invalid`); such a source is now refused `task-invalid` as the field flags already refused it.
- 01:11 step 5 shapes: a CalDAV listing the server truncated, or whose items came without data, stays a logged warning, not an item error: it would take `errors` through `TaskClient::list_items` and every backend; parked for a later change. `tasklist create` and `delete` keep `{id}`, never queued (pimdir refuses both).
- 01:13 step 5 done: tests/account.rs and tests/write.rs not written as named; the check and receipt cases they would hold live in tests/exit.rs and tests/output.rs. `Listing` not taken: unfog's lists print no `Account:` header, a scope spanning several accounts carrying a TASKLIST and ACCOUNT column instead; left for step 6 if the family asks.
- 01:19 step 6 verbs: `tasklist update` prints `{id}` (`IdReceipt`), not calendula's `{id, queued}`: unfog's `tasklist create` and `delete` print `{id}` and pimdir refuses all three, so `queued` would always be false. Found: pimdir's `tasklist create|delete` refusal carried no code; now `unsupported` (red: `code_of` None on 82559dc). `rmcol` takes no `delete` alias: calendula's `caldav delete` is the item DELETE, and unfog may take it later. Struct `TaskCreateCommand` keeps its name under `Add`, as calendula's `EventCreateCommand`.
- 01:23 step 6 selection: an account of a scope whose backend is not built is kept as an item error `kind: unreached`, `code: backend-not-built` (calendula has no multi-account scope to copy); a scope of such accounts alone fails with the first refusal. Red on 82559dc built `vdir,caldav` and `vdir` alone: `auto` reached CalDAV past the pimdir block (`connect 127.0.0.1:1`), `-b pimdir` said `Invalid backend`, a view dropped the CalDAV account silently and exited 0.
- 01:28 step 6 capabilities: 15 capabilities, named after the unified leaves; `require` is called by the tasklist writes alone, the one verb family a backend declares `none` (pimdir), the scope verbs reaching every backend. Levels checked against the code: `gtd.clarify.to` partial on vdir (create then remove) and on CalDAV (MOVE then a PUT, the 404 fallback), `gtd.review` partial off pimdir (replies read from its mail), `task.add` server on CalDAV (a VEVENT-only calendar). The "GTD verbs none on a backend holding no categories" rule has no backend to apply to yet. tests/help.rs not written: the footer test lives in tests/capability.rs. The module `shared` keeps its name: renaming the path is churn with no reader gain; the prose says unified. Red on 82559dc: `-b pimdir tasklist create` opened the store (`store-uncreated`), `account capability` did not exist, no footer.
- 01:37 step 10 taken before steps 7, 8 and 9: it gates every later commit, and the build with no backend failed clippy. Found: `account check` in a build leaving out an account's only backend failed `No backend matching` instead of reporting the row; it now reports `backend-not-built` under `auto`, as calendula. The unit test reaching 127.0.0.1:9 moved to tests/scope.rs; `a_quote_in_a_category_filter_is_refused_before_listing` keeps its dead account, reached only if the refusal breaks. No tests/proxy.rs: unfog has no proxy test reaching a socket. tests/pimdir-path.sh kept, not run: it needs a neverest built beside the checkout, which would touch the sibling repo; its verbs and keys match the new contract. tests/radicale.sh kept, the local server the CalDAV suite runs on. tests/live.sh and live-guard.py wait for step 11. tests/docs.rs moves to step 12, the README it checks being rewritten there. The configuration's `IgnoredAny` twins stay, the spec's loads-unread rule.
- 01:39 step 9: the sample drops its global section and its long prose for calendula's shape, the notes carrying the rules; `time.account` set to `example` so every variant loads, the loader resolving it at command time. The variant test was checked against a sample whose commented `caldav.auth.bearer.tokn.command` it then refused. install.sh is calendula's, renamed: the old one was the Haskell-era bash script.
