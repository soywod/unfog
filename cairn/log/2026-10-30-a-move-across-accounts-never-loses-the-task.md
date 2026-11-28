---
cairn: log
change: a-move-across-accounts-never-loses-the-task
landed: 2026-10-30
---

# A move across accounts never loses the task

`gtd clarify --to-account` decides by the target (src/gtd/clarify.rs `apply`):

- two accounts over one pimdir store (`TaskClient::shares_store`, roots compared resolved): one `add` superseding the source, staged by the target account (`PimdirBackend::move_item_from_account`), no remove of its own;
- a target whose writes land as they are made (CalDAV, vdir): create there, then remove the source, as before;
- any other move into a pimdir target: refused before anything is written, the create being only queued.

Tests in src/gtd/tests.rs `moves`: the same-store move (failing on the old code: an add and a remove were staged) and its drain landing the task in the other account; the vdir-to-pimdir refusal (failing on the old code: the move succeeded and the vdir file was removed); the pimdir-to-vdir move creating then queueing the remove.

Capabilities moved: gtd (MODIFIED Clarify).
