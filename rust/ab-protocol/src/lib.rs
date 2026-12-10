//! What the adapters print and the tools that run them read. `translate-native` prints the
//! lines `translate-ab` reads: the printer (`lines`) and the parser (`listing`) live in one crate
//! that both programs link, so they cannot drift apart. `shader-info` prints JSON lines
//! (`json`, `info`) that `larp-tools shader info` reads; both sides test against one fixture
//! file (`fixtures/shader-info.jsonl`).

/// The lines the `shader-info` adapter prints and `larp-tools shader info` reads
/// (`LarpTools.Shader.Protocol`): JSON objects, one per line, each with its `type`. A run
/// prints `hello` first, then a `program` or `missing` per program asked for (in no set order:
/// programs are translated in parallel), then `done`. A run that stops early has no `done`.
/// Both sides are tested on `fixtures/shader-info.jsonl`: this side prints its lines, the
/// other reads them and prints them back.
pub mod info;
/// JSON values as the adapters print them: one object per line, keys in the order given. Larp's
/// lock file has no JSON crate, and the adapters build offline from it, so this writes JSON
/// itself; `larp-tools` reads it with aeson.
pub mod json;
pub mod lines;
pub mod listing;
