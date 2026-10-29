//! Liveness checks for the processes the watchdog supervises: a probe that
//! asks a local HTTP endpoint whether it answers, a monitor that turns a
//! series of probe outcomes into a verdict, and a budget that bounds how
//! often a verdict may restart a process. Only `peers` is specific to a process:
//! it judges the cardano-node's peer count.

pub mod budget;
pub mod monitor;
pub mod peers;
pub mod probe;
