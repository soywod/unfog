---
cairn: delta
change: a-body-is-staged-under-the-lock
---

## ADDED Requirements

### Requirement: pimdir writes hold the staging lock

A pimdir write SHALL open the store as a producer before it writes the body, write the body through that producer's blob store and enqueue the action naming it on the same producer, so the shared staging lock on objects.lock spans the body and its row (pimdir STORAGE §8) and no collector unlinks a body before its row pins it.

#### Scenario: A collector runs while a capture is staged
- GIVEN a pimdir store whose collector holds objects.lock
- WHEN `unfog gtd capture Call Bob` stages its add
- THEN no body is written until the collector lets go, and the add then lands with its body
