# larp-tools

Tooling for working on larp: a Haskell client for the forges that serve
larp (Forgejo and GitHub), and the Rust A/B tools (`rust/`). Nix builds
and checks both.

- Repository: this checkout; remote `github` is
  `git@github.com:lysergia25/larp-tools.git` (primary), and `origin` is a
  Forgejo mirror.
- The forges: the config names several hosts (`[hosts.<id>]`) and a
  `default-host`; `--host ID` picks another for one run. `github`
  (`kind = "github"`, `https://github.com`: upstream `larpcity/larp`, fork
  `lysergia25/larp`) is the default: API at `https://api.github.com`, the
  token from gh. Forgejo hosts (`kind = "forgejo"`, the API under `/api/v1`)
  stay supported for mirrors.
- `README.md` introduces the repository to people new to it: what the
  tools are for, a quick start, the command groups, install and
  configure. It lists no flags (`--help` does); keep its groups,
  install and configure steps current.
- An agent keeps the file it changed current (this file, or the
  `docs/agents/` file that describes what it changed), in the same
  commit as the change it describes.
- A new `docs/agents/` topic file adds its row to "Read before you act"
  below, in the same commit that adds the file.

## Read before you act

The rest of this file is for every task. Before a change of one of these
kinds, also read its file, which holds that topic's rules and facts.

| Before you change or run | Read first |
| --- | --- |
| a forge command (`watch`, `review post`, `pr open`, `pr ready`, `comment`, `review request`, `review dismiss`) or text the tool posts | `docs/agents/forge-commands.md` |
| a build or release command (`fetch-base`, `release`, `publish`, `package`) or `spec/releases.toml` | `docs/agents/build-commands.md` |
| an inspect command (`log removal`, `shader info`, `mutate`) | `docs/agents/inspect-commands.md` |
| the architecture or the types: a layer, a module, an effect or its interpreters, an error type | `docs/agents/architecture.md` |
| a test, a fake, a fixture or a mutate plan | `docs/agents/testing.md` |
| the Rust A/B tools (`rust/`) | `docs/agents/ab-tools.md` |
| Haskell code (`src/`, `app/`, `test/`) | `docs/agents/haskell.md` |
| a doc, a comment, a commit message or history | `docs/agents/writing.md` |
| a command's options, output, messages or waiting, for developers or testers | `docs/agents/cli.md` |

## Rules

- The token is never shown. It comes from one source per host
  (`TokenSource`, `LarpTools.Config.Token`): an environment variable
  named by the config (`token-env`, such as `LARP_TOKEN`), or on a GitHub
  host the GitHub CLI's stored login (`gh-user`: `gh auth token --hostname
  H --user U`, an argv, no shell, no prompt, no `GH_TOKEN`, once per
  command); never in the config, argv, a log, an error or test output.
  When gh is missing or not logged in, the command stops naming `gh auth
  login`. In code the token exists only as `Token`
  (`LarpTools.Config.Token`), which has no `Show`, `Eq` or JSON instance;
  its uses are `authorization`, a header req redacts when a request is
  shown, and `gitAuth`, the push's `http.<forge>/.extraHeader`, which
  reaches git only through its environment (`gitAuthEnvironment`). Shell work that needs it sources `~/.zshrc.local` in a subshell,
  without `set -x`.
- Every request carries the honest User-Agent `larp-tools/<version>`.
  Cloudflare in front of the host challenges curl's default agent, no
  agent, and browser agents (`cf-mitigated: challenge`, HTTP 403). Never
  send a browser-like agent; config validation refuses one.
- Two forges, chosen per host by `kind` (`LarpTools.Forge.Kind`:
  `forgejo`, the default, or `github`); one host per run, one
  `ForgeNumber`. Each effect has an interpreter per forge, and the client
  knows the forge's roots, auth scheme (`token` or `Bearer`), headers and
  paging. Git pushes to GitHub go over ssh (the host's `fork-remote`); the
  token never reaches git there. If a month passes with no write to a
  Forgejo host, the Forgejo interpreters are deleted (the owner's
  tripwire, 2026-12-11). gtahub renumbered imported pull requests and issues from GitHub's #4065
  on by +1 (exzotik keeps GitHub's numbers): a host's `number-shift`
  (`LarpTools.Publish.Numbers`) says so, and `toForge` is the one place an
  imported number (a local `upstream-pr/N` ref, a `harden-N` branch, the
  switches file, `#N` in imported text) becomes the host's.
- Writes to the forge (POST, PATCH, PUT, DELETE) need the owner's go. Live
  checks are GETs, few, spaced at least 0.3 s apart (on GitHub a write
  waits at least a second after the previous request, as GitHub's best
  practices ask). Live write checks on GitHub go to
  `lysergia25/larp-tools` only, and are cleaned up.
- The CLI is one typed definition per command; no parallel untyped
  records. The command line's types (`Invocation`: the shared options in
  one `Common` record, and the `Command`) are `LarpTools.Cli.Types`.
  Each command is a `Spec` in a module of `LarpTools.Cli` by what it is
  about (`.Check`: doctor, watch; `.Threads`: review, pr, comment;
  `.Releases`: fetch-base, release, publish, package; `.Local`: log,
  shader, mutate), and `LarpTools.Cli.program` lists them: its flags and
  arguments parse into their real types as cmdargs (Explicit only, never
  Implicit or Annotate) reads them, an error names the flag or argument,
  and `finish` checks the required values in one place and makes the
  typed `Command`.

## Layout

```
flake.nix  flake.lock        every build, check, formatter and the dev shell
package.yaml                 hpack; larp-tools.cabal is generated and committed
.hlint.yaml                  the module fences (docs/agents/architecture.md, Module rules)
config.example.toml          every config key, with its meaning
spec/releases.toml           release knowledge as data (installed as a data file)
README.md                    for people: what it is for, quick start, install, configure
app/Main.hs                  calls Console.LarpTools.Main.run
src/                         the library (tour in docs/agents/architecture.md)
docs/agents/                 topic files for agents (see Read before you act)
test/                        one tasty suite; fixtures in test/fixtures/;
                             mutation plans in test/mutants/
rust/                        Cargo workspace: ab-common, ab-protocol,
                             shader-info-core, translate-ab, pipeline-ab;
                             adapters/ (not built here)
```

## Where a change goes

- A command: a constructor in `Command` (`LarpTools.Cli.Types`) with
  its options record, its `Spec` in its `LarpTools.Cli.*` module (help
  text, flags, arguments, and a small draft record when a value is required, which only `finish`
  turns into the options), listed under its group in `program`; a row in
  `CliTest`'s parse table and the round trip's `render`; a module
  `LarpTools.<Command>` with a function over the effects it needs and a
  typed result, a runner `Console.LarpTools.Command.<Command>` and its
  line in `Console.LarpTools.Main`'s dispatch, and tests on the fakes. A group (`group`) has `--help` and `--version` like a command.
- An endpoint: a constructor in the effect's GADT, its smart constructor,
  the case in the real interpreter (path from `repoSegments`, `getOne` or
  `getPages`), a decoder in `LarpTools.Forge.Wire` with a fixture in
  `test/fixtures/` shaped like the real reply, the case in the fake, and
  a parity case in `test/LarpTools/Forge/EffectsTest.hs`.
- An effect: a module under `LarpTools.Forge.Effect` (GADT,
  `type instance DispatchOf`, smart constructors, `run*Http`), a fake in
  `Fake.hs`, and a parity test. Writes get their own effect, so read-only
  commands cannot write (`ReviewWrites` is the first: POST through
  `LarpTools.Forge.Http.postOne`, never retried).
- An adapter message (A/B tools): the line format is in `rust/ab-protocol`
  (`lines.rs` prints, `listing.rs` parses); change both in one commit with
  their tests. For `shader-info`, `info.rs` prints,
  `LarpTools.Shader.Protocol` reads, and the shared fixture changes with
  them.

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
