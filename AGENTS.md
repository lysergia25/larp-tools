# larp-tools

Tooling for working on larp: a Haskell client for the Forgejo host that
serves larp, and the Rust A/B tools (`rust/`). Nix builds and checks both.

- Repository: this checkout; remote `origin` is
  `https://larp.exzotikfruit.com/user01/larp-tools.git` (Forgejo).
- The forges: the config names several hosts (`[hosts.<id>]`) and a
  `default-host`; `--host ID` picks another for one run. Today `exzotik`
  (`https://larp.exzotikfruit.com`: upstream `larpcity/larp`, the owner's
  fork `user01/larp`) is the default, and `gtahub` (`https://git.gtahub.st`:
  upstream `gamingwithhomie69/larpcity`, fork `Lysergia/larpcity`) is the
  other. API under `/api/v1` on each.
- `README.md` is for people installing and running the tool; keep its
  command list and install steps current too.
- Keep this file current in the same commit as any change it describes.

## Rules

- The token is never shown. It lives in an environment variable named by
  the config (`LARP_TOKEN`), never in the config, argv, a log, an error or
  test output. In code it exists only as `Token`
  (`LarpTools.Config.Token`), which has no `Show`, `Eq` or JSON instance;
  its one use is `authorization`, a header req redacts when a request is
  shown. Shell work that needs it sources `~/.zshrc.local` in a subshell,
  without `set -x`.
- Every request carries the honest User-Agent `larp-tools/<version>`.
  Cloudflare in front of the host challenges curl's default agent, no
  agent, and browser agents (`cf-mitigated: challenge`, HTTP 403). Never
  send a browser-like agent; config validation refuses one.
- Forgejo only: one host per run, one `ForgeNumber`. No GitHub API, no
  number mapping. gtahub renumbered imported pull requests above GitHub's
  #4064 by +1 (exzotik keeps GitHub's numbers); no command needs that yet,
  so the config has no field for it. A command that turns imported text's
  numbers into links adds a per-host field then.
- Writes to the forge (POST, PATCH, PUT, DELETE) need the owner's go. Live
  checks are GETs, few, spaced at least 0.3 s apart.

## Layout

```
flake.nix  flake.lock        every build, check, formatter and the dev shell
package.yaml                 hpack; larp-tools.cabal is generated and committed
config.example.toml          every config key, with its meaning
README.md                    for people: commands, install, configure
app/Main.hs                  calls Console.LarpTools.Main.run
src/                         the library (tour below)
test/                        one tasty suite; fixtures in test/fixtures/
rust/                        Cargo workspace: ab-common, ab-protocol,
                             translate-ab, pipeline-ab; adapters/ (not built here)
```

## Architecture, top down

- `Console.LarpTools.Main`: parse the command line (`LarpTools.Cli`), load
  the config (`LarpTools.Config`), select the host (`selectHost`: `--host`
  or `default-host`; an unknown id lists the known ones), read that host's
  token, build the real interpreters, run the command, print, exit (0 ok,
  1 a check failed, 2 usage or config error).
- Commands are functions over effects. `LarpTools.Doctor.doctor` needs
  `Server` and `Git` and nothing else, so it cannot touch pulls, reviews or
  releases. Commands return typed reports; rendering is a separate pure
  function.
- Effects (effectful, one per capability): `Pulls` (with the `.diff`),
  `Reviews` (with each review's diff-line comments), `Issues` (threads
  updated since a time, conversation comments), `Timeline`, `Releases`,
  `Server` in `LarpTools.Forge.Effect.*`, plus `Git` (`LarpTools.Git`) and
  `Log` (`LarpTools.Log`). Each has a real interpreter (`run*Http`,
  `runGitProcess`, `runLogStderr`) and a fake in `test/LarpTools/Fake.hs`.
- `LarpTools.Forge.Http` makes every request: a GET under `/api/v1`,
  spaced by an injected `Clock`, no redirect followed, every reply
  classified by `LarpTools.Forge.Http.Status.classify` before decoding.
  Listings follow `Link: rel="next"` only under the API root and check the
  count against `x-total-count`. `LarpTools.Forge.Http.Retry` decides
  retries: reads only, gateway errors and broken connections, never a
  challenge.
- `LarpTools.Forge.Wire` decodes JSON into the closed types of
  `LarpTools.Forge.Pull`, `.Review`, `.Issue`, `.Timeline`, `.Release` and
  `.Types`. Timeline types come from Forgejo's own list (`commentStrings`
  in `models/issues/comment.go`); the ones no command acts on are the
  closed `OtherKind`, and an unknown type fails by name. A diff-line
  comment sits on a new-file line (`position`) or a removed one
  (`original_position`), never both.
- Failures: `ApiFailure` (`LarpTools.Forge.Error`) for every API call;
  each command wraps it in its own error type only where it calls the API.

## Where a change goes

- A command: a constructor in `LarpTools.Cli.Command`, its record in
  `Args` and its annotation beside `doctorAnnotation` (added to the parent
  mode in `argsMode`), a module `LarpTools.<Command>` with a function over
  the effects it needs and a typed result, a case in
  `Console.LarpTools.Main`, and tests on the fakes. Help text lives in the
  annotation.
- An endpoint: a constructor in the effect's GADT, its smart constructor,
  the case in the real interpreter (path from `repoSegments`, `getOne` or
  `getPages`), a decoder in `LarpTools.Forge.Wire` with a fixture in
  `test/fixtures/` shaped like the real reply, the case in the fake, and
  a parity case in `test/LarpTools/Forge/EffectsTest.hs`.
- An effect: a module under `LarpTools.Forge.Effect` (GADT,
  `type instance DispatchOf`, smart constructors, `run*Http`), a fake in
  `Fake.hs`, and a parity test. Writes get their own effect, so read-only
  commands cannot write.
- An adapter message (A/B tools): the line format is in `rust/ab-protocol`
  (`lines.rs` prints, `listing.rs` parses); change both in one commit with
  their tests.

## Invariants the types enforce

- `Token`: no instance can print it; only `authorization` uses it.
- `UserAgent`, `BaseUrl`, `Sha`, `RepoRef`, `Spacing`: built only by
  validating constructors (`mkUserAgent`; `mkBaseUrl`, https or a loopback
  host; `mkSha`, full ids only; `parseRepoRef`; `spacing-ms`, at least
  300).
- `ApiPath` holds path segments only: no host, query or credentials, so it
  is safe in logs and errors. `LogEvent` holds paths, counts and durations
  only.
- `PrState` folds `state` and `merged` (open-and-merged fails decoding);
  `Head` separates branch heads, frozen imports (`refs/pull/N/head`) and
  heads whose repository is gone; `Publication` and `Channel` are the two
  independent release flags. Unknown enum values fail decoding by name.
- Config keys are closed: an unknown key is an error, not a warning.
  `Hosts` is built only by `mkHosts`, so the default is always a host.
  The first single-host shape (`[host]` with `id`, and `[repos]`) still
  parses, as one host that is the default; a file mixing both shapes is
  refused.

## Checks

- `nix flake check`: the Haskell suite (in the package build, with
  `-Werror`), hlint, fourmolu, hpack freshness (the committed .cabal
  matches package.yaml), the Rust tests, clippy (all targets, warnings
  denied), rustfmt on every .rs file (adapters included), nixfmt, and
  markdownlint (`.markdownlint.jsonc`, tuned for raw-text reading).
- `nix fmt`: fourmolu, rustfmt and nixfmt, in place.
- `nix build .#larp-tools .#translate-ab .#pipeline-ab`. Flakes see only
  tracked files: `git add` new files first.
- Dev loop: `nix develop`, then `hpack && cabal build all --enable-tests`
  and `cabal test`; in `rust/`, `cargo test --workspace` and
  `cargo clippy --workspace --all-targets -- -D warnings`. GHC does not
  recompile for a flag change: add `-fforce-recomp` when checking with
  `--ghc-options=-Werror` locally.
- Live: `larp-tools doctor --all-hosts --config config.example.toml` (per
  host, two GETs and one `git ls-remote`).

## Tests

- tasty with hunit and hedgehog. Assertions match constructors or text
  fragments (`test/LarpTools/Assert.hs`), never whole rendered output.
- Fakes (`Fake.hs`) answer like the forge: a missing object is
  `NotFound` at the path the real interpreter asks; `blockedBy` fails
  every call, as a challenged host does. They share a `World` in a state
  effect (`runFake` returns the result, the world after, and the calls) and
  log each call as a typed `FakeCall`, so tests count calls by
  constructor.
- Fixtures are real replies (GET on the configured hosts) with their keys
  and shapes kept and every value made neutral: the repository is public,
  so no real login, title, body or host appears in them. `EffectsTest` runs each program
  through the real interpreter on a local server and through the fake, and
  requires equal results.
- The fixture server (`Fixture.hs`, warp) records every request, so tests
  check headers and count calls with no timing. Spacing runs on a fake
  clock; nothing sleeps.
- Every refusal has a positive control beside it, and worlds carry decoys
  the code must ignore (another number, another state).
- New tests are mutation-checked: flip the guard they cover in a scratch
  copy, run the suite, see it fail. A mutation that does not compile does
  not count. A bug fix shows its test failing on the code before the fix.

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

Every write, and the commands after `doctor` (watch, review post,
releases, notes, triage). In `rust/`: copying
`translate-native` into each revision's worktree, and the typed JSON
adapter protocol with fixtures shared by both languages.
