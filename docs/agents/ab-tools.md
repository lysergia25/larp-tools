# The Rust A/B tools, and what is not built yet (read AGENTS.md first)

## The A/B tools

`rust/translate-ab/README.md` and `rust/pipeline-ab/README.md` describe
them. They run from a larp checkout (`nix run <larp-tools>#translate-ab --
...`).

- A run never deletes or writes over a path it did not create. Its folder
  exists only inside `ab_common::work::Cleanup` (`Cleanup::start` makes
  both), so a run that stops early removes it; a `--keep --work` folder
  must be empty or carry the `.<tool>-work` mark a kept run left; an
  existing worktree folder is checked out only if git's top level for it
  is the folder itself; the cache trims only folders whose name is the
  digest of their key file. Each rule has a test with a decoy user file
  or folder beside a positive control: keep them when changing `ab-common`.
- `translate-native` translates as the game does by default
  (`emit::translate`, with its 64-lane -> 32-lane retry) and as
  `larp translate --list` does with `--direct`. `emit::translate` has had
  its signature since larp's first commit, so the default needs no
  per-revision guard; a revision without the retry reports what its game
  does. The adapters in `rust/adapters/` link larp's crates and build only
inside a larp worktree; `pipeline-ab` copies its bench in. `translate-ab`
builds each revision's own `tools/translate-ab`, so it works only on
revisions that carry that directory. The workspace pins larp's toolchain
(`rust/rust-toolchain.toml`) and rustfmt settings.

## Not built yet

Triage. `mutate`: a mutant of several edits (one file each), and a
build cache shared between copies (setup can copy one today). In
`rust/`: copying `translate-native` into each revision's worktree
(`shader info` does it for its own adapter), and the typed JSON protocol
for `translate-native` and `pipeline-bench` (`shader-info`'s is built,
with a fixture both languages test). The CPU policy covers `shader info`
and `mutate` only: the Rust A/B tools (`translate-ab --jobs`,
`pipeline-ab`) do not take it yet.
