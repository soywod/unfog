---
cairn: change
id: provider-tests-posteo-google
status: abandoned
created: 2026-10-29
---

# The Posteo and Google cases of the CalDAV suite

## Abandoned

Abandoned on 2026-10-30: Posteo is never used in live tests, in any form. The Posteo part is dropped, and the `posteo` target left tests/live.sh with a-body-is-staged-under-the-lock. The Google part continues unchanged in cairn/changes/provider-tests-google.

## Why

cairn/changes/gtd-hardening landed on 2026-10-29 with two provider boxes of its track E open (its tasks.md Notes). The Posteo box asked for a second lent calendar; the Google box for a bearer token in the suite.

## What

- Posteo: dropped.
- Google: moved to provider-tests-google.
