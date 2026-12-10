# translate-ab

Which shader programs does a change translate differently? `translate-ab` translates the
title's shader file with a base and a head revision and tells you which programs emit different
DXIL (how many bytes more or less), which no longer translate, and which newly do: the "DXIL byte
delta" a `shader` PR needs, for both wave32 (NVIDIA, the default) and wave64 (AMD). With `--time`
it also times the changed programs, against a sample of unchanged ones that shows the noise.

It is part of larp-tools' Rust workspace (`rust/`). What it shares with pipeline-ab is in
`ab-common` (children that Ctrl-C ends, a run's own folder and worktrees, the cache of entries by
key); the lines `translate-native` prints and this tool reads are in `ab-protocol`. It needs your
own copy of the game's shader file (never commit it) and a larp checkout. It builds each
revision's `translate-native` from that revision's own `tools/translate-ab`, so both revisions
you compare must carry that directory.

```sh
# From a larp checkout:
nix run .#translate-ab -- \
    --base main --head HEAD /path/to/shaders.bin
# Wave64 as well, or only:
... --host both     # nvidia first, then amd
... --host amd
# Time the changed programs (three alternating runs per revision) and sample unchanged ones:
... --time
# Under `git bisect run`: exit 1 when the head's changed + sampled programs take > 10% longer
... --time --fail-if-slower 10%
```

The report is markdown for the PR: the passes' wall times, the programs whose output changed
(count and the largest 20 with sizes), failures gained and lost with the reason, and with `--time`
the timing of the changed programs and of the sample (median, min - max, and how far unchanged
programs moved by themselves: a change within that is not one).

The paths given may be files or folders; links inside folders are followed only to files. A
path the tool cannot read (missing, unreadable, or a link that leads nowhere) stops the run with
an error naming it, rather than counting as a file with no programs.

## Cost

Measured on the title's whole shader file on a 32-thread desktop, the tool held to
16 of its threads, otherwise idle at the start:

- a docs-only head (`--host both --time`): 0.5 s, nothing built or run;
- a head that changes `larp-game` only, so both sides are built and translated, nothing cached
  (`--host both --time`): 7 min 27 s; of that, each full pass 1 min 37-38 s (four), the timed
  runs 9 s (nvidia) and 13 s (amd), both builds about 35 s;
- one executable on both sides (`--base-exe`/`--head-exe`, `--host both`, nothing built):
  6 min 34 s;
- cached: 0.3 s, before the shader file was keyed by its bytes; reading them for the key adds
  0.27-0.55 s (BLAKE3 on one thread over the whole file, five reads, the first the slowest) to
  every run the keys alone do not settle, cached or not.

Each side is one full translation plus a build of `translate-native` in a worktree of the
revision, into a target folder of its own (`--locked`, so by the revision's own lock file).
`--time` adds `--runs` x 2 translations of the changed programs and 20 sampled ones.

Passes are kept on disk (`--cache <dir>`, default `translate-ab` in your cache folder, `--no-cache`
to skip) by two keys read from the revision's files with git, without building it:

- the key larp's own shader cache goes by: the translator's sources (`larp_shader::sources()`),
  `shader_cache.rs`, the version, and the rules by hash;
- the build key: git's ids of what `translate-native` is built from besides those (`larp-game`,
  which finds and unpacks the containers, `larp-core`, `larp-formats`, `larp-tracy`,
  `crates/larp-shader/Cargo.toml`, this directory with its `Cargo.lock`, `rust-toolchain.toml`
  and the root `Cargo.toml`);

plus the host, `--jobs`, the `LARP_*` and `RUSTFLAGS` variables, and the shader file's path and
BLAKE3 digest of its bytes (not its size and modification time: a `touch` is the same input, other
bytes of the same length written within a second are not). So:

- two revisions with both keys equal (a docs, app or test-only change outside those crates) are
  reported "translation unchanged (same shader key ..., same build inputs)" in a fraction of a
  second, with nothing built or run; when only the build key differs (a `larp-game` change, say)
  both sides are built and run;
- a revision that translates and builds as one you already ran is not translated or built again
  (the second PR against the same `main` costs one pass).

Times in a cached pass are those of the run that made it.

## The translator it runs

`translate-native` (`../adapters/translate-native`; today a revision still builds its own copy
from `tools/translate-ab/src/bin/translate-native.rs`, until the tool copies the adapter in) is
larp's shader translation as a plain program that builds on Linux and Windows: it reads the same
containers and runs the same `larp-shader` code with the same host profile
(`LARP_HOST_MAX_WAVE`). It prints, per program, a `time` line and a `dxil <bytes> B <hash>`
line, and takes `--only <file>` (the containers to translate).

By default it translates as the game does: `emit::translate` on each container, as larp-gpu's
shader cache calls it, with every retry that function makes. On a 64-lane host (`--host amd`)
that includes the game's second try with the 32-lane forms for a program the 64-lane forms
refuse, so a wave64 report lists what the game refuses, not what one pass of the stages does.
On a revision whose `emit::translate` has no such retry, it reports what that revision's game
does. `--direct` translates as `larp translate --list` does instead: each program stage by
stage, which names the stage a program stopped at (`emit: ...`, `resources: ...`) and counts IR
instructions, but without the game's retries. The two count differently: by default "programs
translated" is the programs that emitted, with `--direct` those whose IR was built. Compare
passes of one route only.

It does not replace shaders, validate, or create host pipelines, so a change to the replacement
shaders alone (`shaders/`) shows no difference here. Compared with a `larp.exe` patched to print
the same lines (not upstream's) under Wine on the title's shader file, every program the direct
route emitted had the same size and hash, and the failures were the same. Keep the direct route
in step with `apps/larp/src/translate.rs` when that changes what is translated.

Why not `larp.exe` itself: under Wine its allocations serialize on the process heap (a full pass
used about 6 of 32 cores and took 821 s; natively 135 s). Timings from `translate-native` are
Linux's or Windows' own, not the game's.

`translate-native` translates every container and lists only byte-identical copies as
duplicates; a program is known by its container's hash, its code's hash and its stage. `larp
translate` translates one container per DXIL code, but most rules are keyed by the whole
container, so two containers with the same code can emit differently and both are compared. In
the title's shader file every container that shares its code with another is a byte-identical
copy, so this costs nothing there. To check that a pass is the same in every run
after changing `translate-native`, compare one executable with itself (an A/A run): the report
must say "0 of ... programs emitted by both changed" and no failures gained or lost.

```sh
# From a larp checkout that carries tools/translate-ab:
cargo build --release --manifest-path tools/translate-ab/Cargo.toml --bin translate-native
nix run .#translate-ab -- --base HEAD --head HEAD \
    --base-exe tools/translate-ab/target/release/translate-native \
    --head-exe tools/translate-ab/target/release/translate-native /path/to/shaders.bin
```

`--jobs` sets the worker threads of the full passes (default: all cores); `--bench-jobs` those of
the timed runs (default 4: fewer threads steady the times of single programs).

Each run puts its worktrees, builds and files in a new folder of its own,
`translate-ab-<pid>-<nanoseconds>` in `--work` (default: the temp folder), which it names on
start and removes whole at the end, also when it stops early; nothing else in `--work` is
touched. With `--keep` and `--work`, it uses `--work` itself and removes nothing, so the next
such run builds incrementally. It takes that folder only if it is empty or an earlier `--keep`
run of translate-ab took it (it leaves a `.translate-ab-work` file there): a folder holding
anything else is refused, so the tool never writes over your files. A worktree folder there that
is no longer a worktree (after `git worktree prune`, say) stops the run rather than being checked
out, since git would act on the checkout around it.
Ctrl-C and `kill` end the builds and runs the tool started and remove its worktrees and folder
(Unix). A second Ctrl-C, a `kill -9`, or any stop on Windows leaves them: delete the folder it
named and run `git worktree prune`.

The cache keeps the 20 passes and the 20 executables used last and removes older ones; delete the
folder to empty it. It removes only folders it wrote (named by the digest of the key file in
them), so a folder of yours in `--cache` stays.

`translate-native` builds for Windows (`cargo xwin build --target x86_64-pc-windows-msvc`), and
the Windows `translate-native.exe`, run under Wine from the Linux tool with
`--base-exe`/`--head-exe`, gives the same A/A result as on Linux. The tool itself has not been run
on Windows: under Wine it cannot drive a Linux `git`, and it has no Ctrl-C handling there (see
above).
