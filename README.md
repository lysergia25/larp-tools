# larp-tools

Tools for working on larp: a command-line client for the forges that
serve larp (Forgejo and GitHub), and the Rust A/B tools (`rust/`). It talks to a forge
with an honest `larp-tools/<version>` User-Agent and never shows the
token.

## Commands

- `larp-tools doctor [--host ID | --all-hosts]`: check the config, the
  token, git and the API, and report a Cloudflare challenge.
- `larp-tools watch [--wait SECS] [--watchlist FILE] [N...]`: what is new
  on our pull requests and the watched threads since the last check
  (comments, reviews, pushes, state changes, a head past our review,
  conflicts); `--wait` checks until there is news, and keeps trying
  (with a growing pause, said on stderr) while the host cannot be
  reached.
- `larp-tools review post [--seen-after TIME] [--dry-run] PR EVENT HEAD
  BODY [COMMENTS]`: post a review safely: privacy scan, the pull request
  open and at HEAD, each comment on a line of the diff, no newer activity;
  posted pending, read back, submitted, read back. Needs `[review]
  privacy-terms` in the config, as do `pr open`, `comment` and `review
  dismiss`.
- `larp-tools pr open --head BRANCH --base BASE --title T --body FILE
  --commit SHA [--draft] [--dry-run]`: open a pull request from a branch
  of the fork into upstream (a draft is a `WIP: ` title on Forgejo, the
  draft flag on GitHub), after the
  privacy scan and checks that the branch is at SHA and nothing is open
  from it; read back. `pr ready N` makes a draft of ours ready.
- `larp-tools comment --body FILE [--seen-after TIME] [--dry-run] N`:
  comment on issue or pull request N: privacy scan, one line per
  paragraph, not locked, no newer activity; read back.
- `larp-tools review request [--dismissed-by-push] PR USER...` and
  `review dismiss --message FILE PR REVIEW-ID`: ask for reviews (never
  voiding an approval that stands) and dismiss a review on our own pull
  request; each read back. A 403 is reported as not permitted for this
  account.
- `larp-tools fetch-base --into DIR [--only full|update] TAG`: download
  upstream's official Linux zips of release TAG from the host, without
  the token, and keep each only if the release's checksum file and notes
  vouch for it. Prints `KIND PATH SHA256 SOURCES` per zip.
- `larp-tools release create|update|verify --tag T --title T --body FILE
  --zip FILE --commit SHA ...`: our release of a snapshot on the fork:
  create it (`--target BRANCH`), update it in place (`--target BRANCH
  --repo DIR`: same tag, the tag's commit an ancestor of the new commit,
  play unchanged), or read it back only. Every run ends with a read-back
  of the title, notes, asset, download, Latest and the tag's commit.
- `larp-tools publish [--unplayed] [--update] [--lead FILE] [--time T]
  [--dry-run] check|inputs|package|notes|push|release|all`: publish the
  play build as a release on the fork, in steps (the checks, the inputs
  commit, the UPDATE zip, the notes, the push, the release); `all` runs
  them in order, and `--dry-run` stops short of the push and the
  release. A release also deletes the test builds its play holds. Needs
  the config's `[publish]` table and the host's `fork-remote`.
- `larp-tools publish --tester NAME [--play DIR] [--dry-run]
  check|inputs|package|upload|all`: a test build instead of a release:
  the installed build (any branch on top of play, built clean) packaged
  as a release would be, its `BUILD.txt` and `INSTALL-UPDATE.txt`
  headed `TEST BUILD (not a release)` with the branch and commit, and
  kept as version `NAME-<commit's 12 digits>`: on Forgejo of the fork
  owner's generic package `larp-test` (no tag, branch or release); on
  GitHub as a pre-release of the fork tagged `test-<version>` at the
  build's branch, which must be pushed first. The upload is downloaded
  again without the token and compared; the download URL and the quota
  are printed.
- `larp-tools package list` and `package rm [--dry-run] VERSION`: the
  test builds (the fork owner's registry on Forgejo, with the quota; the
  fork's test pre-releases on GitHub), and removing one (on GitHub with
  its tag and `test/` branch; read back as gone).
- `larp-tools log removal [--json] [--before SECS] PLAY_LOG`: read each
  host GPU device removal in a larp play log: the error and its HRESULT,
  how long the submitting thread was between submissions, the
  submissions in flight, the stuck one (the oldest unfinished) with its
  lists, programs and last noted commands, the last frame line, the
  stall reports and the card times before the stop. Reads no config and
  no forge; exits 3 when the log has no removal.
- `larp-tools shader info [--rev REV] [--base REV] [--settings K=V,...]
  [--json] [--cores auto|all|e|LIST] (--all | HASH...)`: what a larp
  revision's translator makes of the title's shader programs: name and
  stage, loops with their caps and nesting and the worst case a lane can
  run, whether the loop budget applies, rules by hash, the replacement
  shader, and the translation's SHA-256; with `--base`, which programs
  translate differently. It builds a small adapter against the revision
  in a worktree (kept in your cache folder) and runs it on the
  efficiency cores at low priority while the game runs (`[cpu]` in the
  config). Needs `git`, `cargo` (rustup), `taskset` and `nice`, and the
  title's shader file (`--shaders` or `[shader] file`). Exits 3 when a
  hash is in no container of the file.
- `larp-tools mutate [--cores auto|all|e|LIST] [--jobs N] [--timeout
  SECS] [--keep] [--json] PLAN.toml`: do the tests catch real faults?
  Each mutant of the plan (one exact edit of one file) is built and
  tested in a copy of its own (a git worktree of the folder as it is
  now, or a plain copy), side by side where the CPU policy says, after
  the unmutated baseline passes. Reports each mutant as killed,
  survived, no compile (the build failed: not a kill), timed out,
  refused (its `from` text is not in the file exactly once) or broken.
  Exits 0 when every mutant is killed, 1 when one is not, 2 for a bad
  plan, 3 when the baseline fails. The plan:

  ```toml
  folder = "../.."            # from the plan file's folder
  setup = [["hpack"]]         # optional
  build = ["cabal", "build", "--enable-tests"]   # optional
  test = ["cabal", "test"]
  test-one = ["cabal", "test", "--test-option=-p", "--test-option=/{test}/"]

  [[mutant]]
  id = "game-runs-everywhere"
  file = "src/LarpTools/Cpu.hs"
  from = "GameRuns -> efficiency ForTheGame"
  to = "GameRuns -> everything ForTheGame"
  # expect = { test = "NAME" }   # optional: this test must fail
  ```

- `larp-tools --help`, `larp-tools COMMAND --help` and, for the groups,
  `larp-tools review|pr|release|package|log|shader --help` list the commands and every
  option; `--version` works at every level. `--host ID` picks a
  configured host for one run.

## Install and upgrade

Nix is the install path; there is no Makefile.

```sh
nix profile add git+https://larp.exzotikfruit.com/user01/larp-tools#larp-tools
# or from a local checkout:
nix profile add git+file:///path/to/larp-tools#larp-tools
# later:
nix profile upgrade larp-tools
```

## Configure

1. Copy `config.example.toml` to `~/.config/larp-tools/config.toml` and
   edit it. It lists every host (`[hosts.<id>]`), each with its
   repositories, and `default-host`. Unknown keys are errors.
2. Each host has a `kind` (`forgejo`, the default, or `github`). Put a
   Forgejo host's token in the environment variable its `token-env`
   names, either exported in the shell or in `~/.zshrc.local` (read when
   `token-from` lists `zshrc-local`). A GitHub host can instead name the
   account the GitHub CLI holds a token for (`gh-user`); log in once with
   `gh auth login --hostname github.com`. The token never goes in the
   config. Pushes to a GitHub host go over ssh.
   `git-user` names the account the token belongs to (it makes our
   releases); it defaults to the fork's owner.
3. For `publish`, add the `[publish]` table (this machine's paths: the
   larp checkout, the play list, the install template, the switches file)
   and each host's `fork-remote`; a host that renumbered GitHub's imports
   gets `number-shift`. `zip` and `unzip` must be on the PATH (the Nix
   package brings its own as a fallback).
4. For `shader info`, add the `[shader]` table (the shader file, the
   larp checkout); for it and `mutate`, the `[cpu]` table
   (`game-running`: a program that exits 0 while the game runs).
5. Run `larp-tools doctor` (or `doctor --all-hosts`): every line should
   say `OK`.

## Contributing

`AGENTS.md` is the guide for contributors and agents: the rules, the
architecture, where a change goes, and the checks (`nix flake check`).
