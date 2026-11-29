//! # Unified API
//!
//! The cross-protocol surface: unfog's own unified types, the dispatcher
//! over the backends, and the command families built on them.
//!
//! The surface is the union of what the backends serve, each declaring
//! its level per capability (src/capability.rs); a verb whose result
//! differs on one backend lives in that backend's protocol module.

pub mod arg;
pub mod client;
pub mod composer;
pub mod ical;
pub mod item;
pub mod receipt;
pub mod task;
pub mod tasklist;
pub mod uuid;
