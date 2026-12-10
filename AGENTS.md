# larp-tools

Tooling for working on larp: the Rust A/B tools (`rust/`), built and
checked by Nix. A Haskell client for the Forgejo host that serves larp
comes next.

- Repository: this checkout; remote `origin` is
  `https://larp.exzotikfruit.com/user01/larp-tools.git` (Forgejo).
- The forge: `https://larp.exzotikfruit.com`, API under `/api/v1`. Upstream
  is `larpcity/larp`, the owner's fork `user01/larp`.
- Keep this file current in the same commit as any change it describes.

## Rules

- The token is never shown. It lives in the environment variable
  `LARP_TOKEN`, never in a file, argv, a log, an error or test output.
  Shell work that needs it sources `~/.zshrc.local` in a subshell, without
  `set -x`.
- Every request carries the honest User-Agent `larp-tools/<version>`.
  Cloudflare in front of the host challenges curl's default agent, no
  agent, and browser agents (`cf-mitigated: challenge`, HTTP 403). Never
  send a browser-like agent.
- Forgejo only: one host, one `ForgeNumber`. No GitHub API, no number
  mapping.
- Writes to the forge (POST, PATCH, PUT, DELETE) need the owner's go. Live
  checks are GETs, few, spaced at least 0.3 s apart.

## Layout

```
flake.nix  flake.lock        every build, check, formatter and the dev shell
rust/                        Cargo workspace: ab-common, ab-protocol,
                             translate-ab, pipeline-ab; adapters/ (not built here)
```

## Checks

- `nix flake check`: the Rust tests, clippy (all targets, warnings
  denied), rustfmt on every .rs file (adapters included), nixfmt, and
  markdownlint (`.markdownlint.jsonc`, tuned for raw-text reading).
- `nix fmt`: rustfmt and nixfmt, in place.
- `nix build .#translate-ab .#pipeline-ab`. Flakes see only tracked files:
  `git add` new files first.
- Dev loop: `nix develop`, then in `rust/`: `cargo test --workspace` and
  `cargo clippy --workspace --all-targets -- -D warnings`.

## The A/B tools

`rust/translate-ab/README.md` and `rust/pipeline-ab/README.md` describe
them. They run from a larp checkout (`nix run <larp-tools>#translate-ab --
...`). The adapters in `rust/adapters/` link larp's crates and build only
inside a larp worktree; `pipeline-ab` copies its bench in. `translate-ab`
builds each revision's own `tools/translate-ab`, so it works only on
revisions that carry that directory. The workspace pins larp's toolchain
(`rust/rust-toolchain.toml`) and rustfmt settings.

## Not built yet

The Haskell Forgejo client. In `rust/`: copying `translate-native` into
each revision's worktree, and the typed JSON adapter protocol with fixtures
shared by both languages.
