---
cairn: change
id: provider-tests-google
status: active
created: 2026-10-30
---

# The Google cases of the CalDAV suite

The Google part of provider-tests-posteo-google, abandoned on 2026-10-30 when its Posteo part was dropped (Posteo is never used in live tests).

## Why

cairn/changes/archive/gtd-hardening landed on 2026-10-29 with its Google provider box open. io-webdav now addresses a secondary calendar by its path, an event lands in the calendar named, every calendar states VEVENT alone and `MOVE` answers 404 (io-webdav's own live test). unfog's suite authenticates with HTTP Basic only, so it has never run against Google itself.

## What

A bearer token in the suite's `Server` (minted as io-webdav's tests/google.rs does, from the pimalaya.org service account), then the cases on scratch calendars made and deleted through the Calendar API: the task capture refused as "takes no tasks", the `event` strategy into a secondary calendar, RELATED-TO dropped, no ETag on PUT, a move falling back from the 404 to a create then a remove.

Live runs only on the pimalaya.org Google test account, with the user's go.
