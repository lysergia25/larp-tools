# larp-tools

Helper tools for people who work on [larp](https://github.com/larpcity/larp): the
contributors and maintainers who review and send pull requests, build and hand out test
builds, and check how a change affects the title's shaders and pipelines.

larp itself is a compatibility layer. Nothing here runs the game or ships with it; these
tools work around larp: its forge (GitHub, or a Forgejo mirror), its git checkout, its
build outputs, and its logs.

## What it helps with

**Pull requests, safely.** Opening a PR, commenting, posting a review, asking for or
dismissing reviews. Each command checks before it acts: the PR is still at the commit you
reviewed, nothing newer has been posted, your text holds no private terms. Then it reads
the result back from the forge, so a half-posted review never goes unnoticed. The token is
never printed, logged or put on a command line.

**Keeping up with PRs.** `watch` says what's new on the pull requests and threads you
follow: comments, reviews, pushes, merges, conflicts. With `--wait`, it blocks until
there's news, which makes it usable as a notification.

**Test builds and releases.** Fetch upstream's official Linux release as a base, publish a
build of your own on a fork as a release or a tester package, and check that what was
uploaded is what you built.

**Shaders and pipelines.** `shader info` shows what a larp revision's translator makes of
each of the title's shader programs: their loops and caps, rules, replacements, and
whether a change alters the output. The Rust A/B tools in `rust/` compare two revisions:

- `translate-ab`: which programs a change translates differently, and how much slower or
  faster.
- `pipeline-ab`: whether a change makes warm starts slower.

**Logs and tests.** `log removal` explains a GPU device loss in a larp `play.log`: the
error, what was in flight, and which submission was stuck. `mutate` runs mutation tests,
to check that tests actually fail when the code they cover is broken.

## Quick start

1. Install with Nix:

   ```sh
   nix profile add github:lysergia25/larp-tools#larp-tools
   ```

2. Configure: copy `config.example.toml` to `~/.config/larp-tools/config.toml` and
   follow its comments (which forge, which repositories, where the token comes from).
   See [Configure](#configure) below for the details.
3. Check the setup:

   ```sh
   larp-tools doctor
   ```

   Every line should say `OK`.
4. Try something read-only, for example:

   ```sh
   larp-tools watch
   ```

## Finding your way around

The commands come in a few groups. `--help` lists every command and option, so it's the
reference this page leaves out:

```sh
larp-tools --help             # every command
larp-tools review --help      # a group: review, pr, release, package, log, shader
larp-tools pr open --help     # one command, with all its options
```

| Group | Commands | For |
|---|---|---|
| Setup | `doctor` | checking the config, token, git and forge access |
| Following PRs | `watch` | news on pull requests and threads |
| Posting | `pr`, `comment`, `review` | opening PRs, comments, reviews and review requests |
| Builds | `fetch-base`, `publish`, `release`, `package` | official bases, test builds, releases |
| Inspecting | `shader`, `log`, `mutate` | shader translations, play logs, mutation tests |

Most commands that post something take `--dry-run`, which shows what would be sent;
`--help` says which.

## Install and upgrade

Nix is the install path; there is no Makefile.

```sh
nix profile add github:lysergia25/larp-tools#larp-tools
# or from a local checkout:
nix profile add git+file:///path/to/larp-tools#larp-tools
# later:
nix profile upgrade larp-tools
```

## Configure

1. Copy `config.example.toml` to `~/.config/larp-tools/config.toml` and edit it. It lists
   every host (`[hosts.<id>]`), each with its repositories, and `default-host`. Unknown
   keys are errors.
2. Each host has a `kind` (`forgejo`, the default, or `github`).
   - A Forgejo host's token goes in the environment variable its `token-env` names,
     exported in the shell or in `~/.zshrc.local` (read when `token-from` lists
     `zshrc-local`).
   - A GitHub host can instead name the account the GitHub CLI holds a token for
     (`gh-user`); log in once with `gh auth login --hostname github.com`.
   - The token never goes in the config. Pushes to a GitHub host go over ssh. `git-user`
     names the account the token belongs to; it defaults to the fork's owner.
3. For `publish`, add the `[publish]` table (the larp checkout, the play list, the install
   template, the switches file) and each host's `fork-remote`. A host that renumbered
   GitHub's imports gets `number-shift`. `zip` and `unzip` must be on the PATH; the Nix
   package brings its own as a fallback.
4. For `shader info`, add the `[shader]` table (the shader file and the larp checkout).
   For it and `mutate`, add the `[cpu]` table: `game-running`, a program that exits 0 while
   the game runs, so heavy work moves to spare cores.
5. Run `larp-tools doctor` (or `doctor --all-hosts`): every line should say `OK`.

## Contributing

`AGENTS.md` is the guide for contributors and agents: the rules, where a change goes, and the
checks (`nix flake check`); its "Read before you act" table points to the topic files in
`docs/agents/` (the architecture, the commands, the tests, the A/B tools). The A/B tools have
their own READMEs in `rust/translate-ab/` and `rust/pipeline-ab/`.

## License

GPL-3.0-or-later, the same as larp. The full text is in `LICENSE`.
