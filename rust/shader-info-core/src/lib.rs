//! The parts of the `shader-info` adapter (`rust/adapters/shader-info`) that need none of
//! larp's crates, so the workspace tests them: the loop nests of a program's control flow and
//! their worst case (`loops`), the translator settings a run asks for (`settings`), what a
//! revision's sources say (`sources`: per-stage iteration limits, the loop budget, the rule
//! tables by hash), and the SHA-256 of a translation (`sha256`).

/// A program's loops as larp's lowering finds them (`Lower::run` in
/// `crates/larp-shader/src/emit/lower.rs`): a header is a reachable block with a predecessor
/// at or after it in reverse postorder (the block that predecessor ends with is a back edge,
/// its latch), and the loop is the header's natural loop (what reaches a latch without passing
/// the header). One loop nests in another when its header lies in the other's loop.
///
/// Each loop has a cap: the passes it makes per entry at most. A loop that counts to a literal
/// (`emit/counted.rs`) makes the passes its code states; every other loop is cut at the
/// lowering's iteration limit for the stage. What a lane can run in the worst case is the
/// product of the caps along a chain of nested loops ([`worst_case`]): every loop runs to its
/// cap on every pass of the loops around it.
pub mod loops;
/// What a run of the adapter is asked for, from its command line. The caller
/// (`larp-tools shader info`) decides every setting, so none has a default here: a missing one
/// is an error, and the adapter cannot translate under settings nobody chose.
pub mod settings;
/// SHA-256 (FIPS 180-4), for the digest of a translation: larp's lock file has no SHA-256
/// crate, and the adapter builds offline from that lock.
pub mod sha256;
/// What a larp revision's sources say that its crates do not export: the lowering's iteration
/// limit per stage, its loop budget, and the rule tables by hash. The adapter's build script
/// reads them from the worktree it builds in ([`revision_facts`]) and writes them as constants
/// ([`render`]), so a run reports what that revision does.
///
/// Each reader accepts only the shape it knows and fails naming what it did not find: a
/// revision that words these otherwise must not be reported with another revision's numbers.
pub mod sources;
