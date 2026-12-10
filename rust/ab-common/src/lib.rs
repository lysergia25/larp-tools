//! What the A/B tools (`translate-ab`, `pipeline-ab`) share: running children so that a stop ends
//! them and the tool cleanly, a run's own folder and worktrees, and a cache of files by key. It
//! has no dependencies.

pub mod process;
pub mod store;
pub mod work;
