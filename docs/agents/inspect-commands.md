# Inspect commands: log removal, shader info and mutate (read AGENTS.md first)

## log removal

`LarpTools.PlayLog` (with `.Line`, `.Parse`, `.Scan`, `.Removal`,
`.Render`, `.Json`). `larp-tools log removal [--json] [--before SECS]
PLAY_LOG` reads each host GPU device removal in a larp play log. The one
effect is `foldLines`; everything else is pure.

- Lines (`.Line`): ANSI colour codes and a final carriage return go,
  then a tracing line (`TIME LEVEL TARGET: MESSAGE`) or the loader's
  `larp: host GPU failure: ...` echo becomes a typed `Event`, by larp's
  own wording (`crates/larp-gpu/src`: `host.rs` the frame line, card
  memory, flights, the removal's context and the failure; `cardzones.rs`
  the card times; `stall.rs` the stall reports). Bytes are decoded only
  for those messages. Only an ERROR line with `; device removed: ` is the
  failure. Notes are the failure's `list I of N, of its K: COMMAND` parts;
  other parts split at `; ` outside brackets.
- The scan (`.Scan`) is a strict fold: it keeps the last frame line and
  its memory line, the card-times lines within `--before` of the newest,
  the stall reports since the last frame line, and each burst of removal
  lines (opened by the first, closed by the next frame line or the end).
  Events are taken in fully evaluated (`deepseq`): a lazily parsed value
  keeps its whole line, which held 139 MB of a 117 MB log; forced, 4 MB.
- The analysis (`.Removal.analyse`, per burst): `dedupe` keeps one of the
  failure and its echo (the same text), of a flights line and of a
  flight's list (by submission and list); the stuck submission is the
  oldest unfinished, `finished + 1` from the context's counters, when a
  flight has that number, else the oldest flight said (with a warning
  when counters exist), never by line order (`chooseStuck`). The notes
  number every list of the landing flights in run order; they are placed
  only when the counts add up, and only the stuck one's are shown. The
  stop is the context's time less its `for N ms`, else the last frame
  line; the card times are the lines in the `--before` seconds up to it.
  A burst without a failure or a context (a diagnostics build's
  `unfinished` flights) is no removal.
- Output: text (`.Render`) at most 80 columns of printable ASCII (the
  owner's terminal font has little else): the failure, the submitting
  thread, the flights, the stuck one's lists with their counts, passes
  and noted commands, its programs once each grouped by the lists that
  bind them, the last frame line, the stalls, and of the card times the
  queues' totals, the twelve heaviest zones and the four that grew most
  in the last seven lines. `--json` prints the whole typed result
  (`removalsJson`). With colour (cli.md, "Colour"; `--color`) the stuck
  submission's `<- stuck` and `stuck:` are magenta; JSON never is.
- Exits (`removalExitCode`): 0 found, 1 the log could not be read, 2
  usage (`--config` and `--host` are refused), 3 no device removal found.
- Tests: `test/fixtures/playlog-removal.log` is synthetic (larp's line
  formats, invented values; testers' logs are private and never copied)
  and `playlog-removal.txt` its golden report.

## shader info

`LarpTools.Shader.Info` (with `.Protocol`, `.Settings`, `.Adapter`,
`.Render`) and `LarpTools.Cpu`. `larp-tools shader info [--rev REV]
[--base REV] [--settings K=V,...] [--json] [--cores auto|all|e|LIST]
[--repo DIR] [--shaders FILE] (--all | HASH...)` answers what a larp
revision's translator makes of the title's shader programs. It uses no
forge; the config is optional (`[shader]` file and repo, `[cpu]`).

- The Rust core is the adapter `rust/adapters/shader-info`, with the
  workspace crate `rust/shader-info-core` (what needs none of larp's
  crates: `loops`, `settings`, `sha256`, `sources`) and `ab-protocol`'s
  `json` and `info`. The adapter takes those files by `include!` (their
  module docs live on the `pub mod` lines, so the files carry no inner
  attributes), and larp's own `emit/counted.rs` through `build.rs`
  (module docs stripped) against shims for the three private items it
  reaches. It takes nothing from crates.io that larp's lock lacks (no
  serde: `json.rs` writes JSON; `sha256.rs`), so it builds `--offline`
  from the revision's own `Cargo.lock`.
- Per program (by its 16-hex hash: BLAKE3 of the container): the names
  the shader file gives its records, the stage of the program the game
  translates (`emit::translate`'s pick), the loops of that program's IR
  as the lowering finds them (`shader-info-core::loops`: headers by
  reverse postorder, natural loops, nesting by header) with each cap
  (`counted.rs`' own count, else `Lower::iteration_limit` for the
  stage), the worst nest (the largest product of caps along a chain),
  all loops (every chain summed: what today's DXIL analysis called the
  worst case), whether `LOOP_BUDGET` applies (the budget branch's own
  condition, including its walk that counts a one-block loop as holding
  what reaches it: `budget_nesting`), the rule tables by hash that name
  it, the revision's replacement shader, and the SHA-256 of
  `emit::translate`'s output under the settings.
- What larp does not export is read from the revision's sources by
  `build.rs` (`shader-info-core::sources`): the per-stage limits, the
  budget and its condition, the rule tables (`const NAME: TYPE =
  include!("by_hash/F.rs")`, classified by `TYPE`). Each reader takes
  only the shape it knows and fails the build naming what it missed;
  public functions a revision may lack are probed (`cfg(larp_has_*)`),
  and a setting the revision cannot take stops the run.
- The protocol (`ab-protocol/src/info.rs` writes, `.Protocol` reads):
  JSON lines `hello` (version 1, the revision's limits and budget, the
  settings the translator took), `program`, `missing`, `done` (counts).
  Every object is read with exactly its fields; a run without `hello`
  first or `done` last, or whose counts differ, is refused.
  `rust/ab-protocol/fixtures/shader-info.jsonl` is printed by the Rust
  test and read back by the Haskell one; both check every message kind
  is in it. Change both sides and the fixture in one commit.
- `.Adapter`: `resolveRevision` (git `rev-parse`), `prepareAdapter` (the
  cache entry `$XDG_CACHE_HOME/larp-tools/shader-info/<commit12>-<key12>`,
  keyed by the commit and `sourcesKey` of the installed files; else a
  build in a folder of the run's own: a worktree of the commit, the
  files in `.larp-tools/`, `cargo build --release --offline`, the program
  and `git ls-tree` of `shaders/replace` kept; the worktree removed
  through git, the folder removed), `runAdapter` (the environment
  without `LARP_*` and `XAB_*`). The installed files are cabal data files
  (`adapterFiles`; a test checks they cover every `include!`).
- Settings (`.Settings`): `--settings` names some of wave, vendor, wine,
  single-return, point-loads, loop-exit, join-edges; the rest follow as
  the game sets them (default: wave 32, NVIDIA, Wine). The adapter gets
  every value; `hello` reports what the translator took, and a run whose
  settings differ stops (`SettingsNotTaken`).
- The CPU policy (`LarpTools.Cpu`, the one place it lives; `mutate` uses
  it too):
  `decidePlacement` from `--cores` (or `[cpu] default`), the game check
  (`[cpu] game-running`: exit 0 runs, 1 does not) and the machine's CPUs
  (efficiency cores from `/sys/devices/cpu_atom/cpus`). `auto`: the
  efficiency cores at nice 19 while the game runs or when that cannot be
  told, every core otherwise. `placeCommand` wraps the build and the run
  in `nice` and `taskset`; the adapter runs one thread per CPU taken.
- Output: text (`.Render`) at most 80 columns of printable ASCII: per
  hash a block (translation, names, the change against the base,
  replacement, rules, loops with their chain products, the budget);
  `--all` a table by stage, the ten worst nests and the changes.
  With colour (`--color`) a `CHANGED` against the base, and each changed
  program's row in the summary, is magenta. `--json` prints the whole
  report, never coloured.
- Exits: 0 done, 1 a revision, build, run or protocol failure (or
  settings not taken), 2 usage or config, 3 a hash is in no container.
- Needs `git`, `cargo` (rustup, for larp's toolchain), `taskset` and
  `nice` on the PATH, and the cargo registry larp builds from.

## mutate

`LarpTools.Mutate` (with `.Plan`, `.Verdict`, `.Work`, `.Render`) and
`LarpTools.Pool`. `larp-tools mutate [--cores auto|all|e|LIST] [--jobs N]
[--timeout SECS] [--keep] [--json] PLAN.toml` proves that tests catch real
faults, in any repository (Haskell, Rust, shell): each mutant is one exact
edit, made in a copy of its own, then built and tested. It uses no forge;
the config is optional (`[cpu]`).

- The plan (`.Plan`, TOML, unknown keys refused, every problem named):
  `folder` (from the plan file's folder), `test` (an argv, no shell),
  optional `setup` (a list of argvs) and `build`, optional `test-one` (an
  argv with `{test}`), and `[[mutant]]`s: `id` (letters, digits, `.`,
  `_`, `-`; at most 24), `file` (relative, no `..`), `from`, `to`, and
  `expect` (`"killed"`, the default, or `{ test = "NAME" }`: that test,
  run alone through `test-one`, must fail). `applyMutant` is pure: `from`
  must occur exactly once (overlaps counted), else the mutant is refused
  with the file and the count, and nothing runs (exit 2).
- Order (`mutate`): the snapshot; every mutant's edit worked out against
  the original's files; the baseline (the unmutated copy: setup, build,
  test, then every named test the plan expects); then the mutants side by
  side (`Pool.forEachAtOnce`, results in the plan's order). A failing
  baseline stops the run (exit 3): every verdict would be meaningless.
- Copies (`.Work.runWorkIO`): the original's files are only read. In a
  git repository the working tree is committed through an index of the
  run's own (a copy of the repository's, so `git add -N` files work,
  which `git stash create` refuses), every file but the ignored ones; each
  copy is a worktree of that commit (hooks off), removed through git. A
  folder outside git is copied whole (`cp -a`). Copies and logs live in
  the run's own folder under `$TMPDIR`, removed at the end unless
  `--keep`. Steps see `MUTATE_ORIGINAL`, `MUTATE_COPY` and `MUTATE_ID`
  (setup can fetch a build cache).
- Steps run placed by the CPU policy (`placeCommand`), each in a process
  group of its own, killed at the limit (TERM, 5 s, KILL) and when the
  step ends. The limit covers a mutant's steps together: `--timeout`, or
  ten times the baseline's time and a minute (`defaultTimeout`); the
  baseline is limited only by `--timeout`. Mutants at once: `--jobs`, or
  a quarter of the placement's CPUs (`defaultJobs`).
- Verdicts (`classify`, pure over the steps run, which stop at the first
  that fails): killed (the test or the named test failed), survived,
  no compile (the build failed: never a kill; without a `build` command a
  compile failure fails the tests and counts as killed, and the report
  says so), timed out (with the step), refused, broken (copy, edit or
  setup failed, or a program could not start).
- Output (`.Render`): a table and, per mutant not killed, why, its edit and
  the end of its output; at most 80 columns of printable ASCII. With
  colour (`--color`) `killed` is green, `SURVIVED` and the other bad
  verdicts and a `FAILED` baseline red. `--json`, never coloured,
  prints the whole outcome (logs named only with `--keep`). Progress lines
  go to stderr.
- Exits (`outcomeExitCode`, a function of the verdicts alone): 0 every
  mutant killed, 1 one survived, did not compile, timed out or broke, 2
  usage, a bad plan or a refused mutant, 3 the baseline failed.
- Tests: `PlanTest` and `VerdictTest` are pure (with properties: the exit
  code ignores order; every line fits); `MutateTest` runs `mutate` on a
  fake world with real threads, and once for real on a scratch git
  repository with a shell test.
