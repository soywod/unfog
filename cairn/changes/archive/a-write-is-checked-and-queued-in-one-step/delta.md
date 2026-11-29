---
cairn: change
change: a-write-is-checked-and-queued-in-one-step
---

# Delta

## MODIFIED Requirements

### Requirement: pimdir writes hold the staging lock

A pimdir write carrying a body SHALL hand the body and the action naming it to one producer call (`PimdirProducer::enqueue_with_body_checked`), which runs the capability gate and, for an `add`, the duplicate check on the bytes in hand, then writes the body and enqueues the action under that producer's shared staging lock on objects.lock (pimdir STORAGE §8): no collector unlinks a body before its row pins it, and a refused write leaves no body in objects/. The partial supports the gate passed the action with, those the body asks for (`calendar.scheduling` for a task naming an `ORGANIZER` and an `ATTENDEE`) included, SHALL each be logged as a warning.

#### Scenario: A collector runs while a capture is staged
- GIVEN a pimdir store whose collector holds objects.lock
- WHEN `unfog gtd capture Call Bob` stages its add
- THEN no body is written until the collector lets go, and the add then lands with its body

#### Scenario: A refused create leaves nothing behind
- GIVEN a pimdir calendar holding a task
- WHEN `unfog task create` stages another body carrying that task's `UID`
- THEN the command fails with `item-duplicate`, and objects/ holds what it held before
