# Build and release commands: fetch-base, release, publish, package and the release spec (read AGENTS.md first)

## fetch-base

`LarpTools.Release.FetchBase` replaces the base-zip download of the
orchestrator's `install-play.sh` and `publish-play.sh`. `larp-tools
fetch-base --into DIR [--only full|update] [--upstream OWNER/NAME] TAG`:

- The release is the host's upstream's release of TAG. `planFetch` picks,
  per kind, the one asset whose name a spec pattern gives for the tag
  (`candidateNames`: the patterns' names in order, each once; none or
  several is an error, and none lists the names looked for) and the first
  of the spec's checksum files the release carries. From 1.4 on upstream
  puts the channel between the version and the pre-release part, while
  the tag names no channel: `v1.4-rc.1` holds
  `larp-v1.4-linux-rc.1-linux-FULL.zip` and `...-UPDATE.zip`; older
  releases keep the channel after the tag (`v1.3.1-linux-rc.3`,
  `v1.3.0`'s `-linux-linux-`).
- Checksums (`LarpTools.Release.Checksum`): the checksum file
  (`sha256sum` format; one damaged line makes it unreadable) and the
  notes' `NAME  HEX` lines, in the spec's order. `checksumPlan` refuses a
  zip no source names before anything big is downloaded. `verifyFile`
  takes a `NonEmpty` of sources and refuses a file when they disagree
  among themselves or with its bytes.
- A zip downloads to `.NAME.part` in DIR, is verified, and only then
  moves to NAME (`promote`); a failure removes the part. A file already at
  NAME stops the run before any zip download; nothing is replaced.
- Output: `KIND PATH SHA256 SOURCES` per zip, such as `update
  /dir/x.zip 1afe... sums-file SHA256SUMS.txt,body-line`.
- Exits (`fetchExitCode`): 0 fetched, 1 a forge, download or disk
  failure, 2 usage, no folder, or a zip already there, 3 the release lacks
  a zip or a checksum, 4 a checksum refused a zip.

## release

`LarpTools.Release.Publish` replaces the release and read-back steps of
the orchestrator's `publish-play.sh` (and `forge.py`'s writes). `larp-tools
release create|update|verify --tag T --title T --body FILE --zip FILE
--commit SHA [--fork OWNER/NAME]`, on the selected host's fork:

- `create --target BRANCH`: no release and no tag of T yet and BRANCH at
  SHA (`planCreate`); then POST the release (published, not a
  pre-release, the tag made at BRANCH), upload the zip under its file
  name, read back.
- `update --target BRANCH --repo DIR [--release-id N]`: the release and
  tag exist, BRANCH is at SHA (`planUpdateRefs`); in DIR, git says the
  tag's commit is an ancestor of SHA and the trees match outside the
  spec's `inputs-dir` (`planUpdate`). Then upload the new zip first (a
  failed upload leaves the release as it was), delete the other assets,
  PATCH title and body, read back. The tag stays where it was.
- `verify`: the read-back only; it runs without `ReleaseWrites`, so it
  cannot write.
- The read-back (`compareRelease`): tag, title, body (CRLF and trailing
  white space do not count), author (the host's `git-user`), published
  and stable, the assets exactly the zip's name and size, the asset's
  download hashed against the zip, `releases/latest` this tag, and the
  tag's commit (SHA for create and verify, the old commit for update).
- No write is retried. After a failure past the first write the error
  names the release and what is left; nothing is deleted to undo it.
- Exits (`releaseExitCode`): 0 done, 1 nothing written and a read failed
  (or `verify` found differences), 2 usage, config or no token for a
  write, 3 a gate refused before any write, 5 a write happened (or may
  have) and the release is not as planned: fix it by hand. The messages
  keep `publish-play.sh`'s wording where its tests read it (`release N
  (TAG) exists on FORK: clean it up by hand; nothing was deleted`, `is
  partly updated (new asset ...)`, `is unchanged`).

## publish

`LarpTools.Publish` (with `LarpTools.Publish.*`) replaces the
orchestrator's `publish-play.sh` and `release-notes.py` (the script
stays as a wrapper that maps its variables to flags). `larp-tools publish
[--unplayed] [--update] [--lead FILE] [--time YYYYMMDDTHHMMSSZ] [--out
DIR] [--play DIR] [--list FILE] [--base-zip FILE] [--dry-run]
check|inputs|package|notes|push|release|all`; paths come from the config's
`[publish]` table (this machine's: keep it in the local config) and the
host's `fork-remote` and `number-shift`.

- The steps, each reading what the earlier ones left in the out folder's
  `publish.env` (`Publish.State`: one typed record, rewritten whole):
  `check` (play's commit; unless `--unplayed`, the played install is a
  clean install-play.sh build of play's tree with the `larp.exe` it
  recorded; the list's `base:` line is an official Linux release whose
  tag, or pin, is the base's commit, and play contains it; the list is
  what play merged; the fork has no snapshot branch or tag, or with
  `--update` has both, the tag on the branch, play's tree unchanged, and
  the release; upstream's release has one Linux UPDATE zip its checksums
  vouch for, built from the base; whose compiled shaders the zip takes),
  `inputs` (the facts, and the inputs commit: play's tree plus
  `.github/fork-release/` holding release.env, facts.json, forge.env,
  INSTALL.md, larp-tools.txt and lead.md; no ref moves), `package`,
  `notes`, `push` (the snapshot branch to `fork-remote`, the token as a
  header when the remote is on the forge, read back through the API),
  `release` (`release create` or `update`, in process). `--unplayed` and
  `--update` must be repeated for push and release. Each step is a module
  of `Publish.Steps`; `runPublish` runs them in order.
- Each step gathers, decides with pure functions (`flagRules`,
  `judgeInstall`, `baseRelease`, `matchList`, `planChanges`,
  `planPackage`, `checkListing`, the renderers), then carries out.
  `--dry-run` runs every step, but push and release print what they
  would do; its runner gives it write interpreters that refuse pushes and
  release writes.
- The facts (`Publish.Facts`, also `facts.json`) are typed: the change
  list (an upstream branch at a commit with its count; a pull request
  with its title, the fork's plus or hardening, and what its line adds to
  the base; an extra change's subjects), the switches that apply, the
  cache label. `Publish.Changes` gathers them in rounds (git per line;
  the pull request each line is about; then the titles the list needs)
  and `planChanges` decides, as release-notes.py did: each pull request
  once, at the line about it or else the first line carrying it; one the
  base or an upstream branch holds whole never; a hardened branch carries
  nothing else. A pull request read whose head label names a mirror's
  GitHub number (`.../gh-N`) other than its shifted number stops the run.
- The texts (`Publish.Notes`) are pure: the body, `BUILD.txt` (CRLF) and
  `INSTALL-UPDATE.txt` (`Publish.PlainText`: Python's textwrap at 72
  columns, URLs whole). Imported text is cleaned into pieces
  (`Publish.Markup`: no `@`, every `#N` and `owner/repo#N` a link) and
  rendered as markdown or plain text. The 56d release's three texts
  regenerate byte for byte for both hosts (`GoldenTest`).
- Public text (`Publish.PublicText`): the body never notifies upstream
  (checked again before release, as notes.md may be edited); our own
  words (the lead, the template, the switches' texts, our commits'
  subjects) never say "game", never use the first person, name none of
  our logins; no text holds `/home/` or a `[publish] public-text-terms`
  term outside the host's URLs.
- Exits (`publishExitCode`): 0 done, 1 refused or failed with nothing
  public written, 2 usage or config, 5 pushed, released or uploaded and
  not as planned (fix by hand).
- Test builds (`--tester NAME`, `LarpTools.Publish.Tester`): the
  installed build (`--play`) of any branch is packaged as a release
  would be and kept, as version `NAME-<commit's 12 hex digits>`, where
  the host keeps test builds (`LarpTools.TestStore`): on Forgejo the
  fork owner's generic package `larp-test` (no tag, branch or release);
  on GitHub, which has no generic packages ("Introduction to GitHub
  Packages"), a pre-release of the fork tagged `test-<version>` at the
  build's branch, the zip its one asset (up to 1000 assets a release,
  each under 2 GiB, no total or bandwidth limit: "About releases"),
  titled `Test build: NAME on the play stack, COMMIT` with notes from
  `testReleaseNotes` (not a release, its base and branch, how to
  install, its source link). The steps are check, inputs, package and `upload` (`all`
  runs those); notes, push and release refuse a test build, and upload
  refuses a release's snapshot (`flagRules`; the command line refuses
  them, and `--unplayed`, `--update` and `--lead`, too). Check reads
  the install instead of play: a clean build with its exe the one
  recorded, its commit in the repository (`judgeBuild`; play's tree
  check does not apply); the list must describe play where the branch
  leaves it (the merge base); the base release, the shader inputs and
  the base zip as for a release; and the version not yet in the
  registry. Inputs makes no commit and no records: the facts are those
  of that play, with the branch's own commits as one extra change and
  its own cache label (`testerFacts`). `BUILD.txt` and
  `INSTALL-UPDATE.txt` start with `TEST BUILD (not a release): BRANCH
  at COMMIT` (`testHeader`). Upload PUTs the zip, downloads it again
  without the token and compares the SHA-256 (a difference is exit 5),
  then prints the download URL, whether the fork has the branch at the
  commit (Source in `BUILD.txt` links it; a warning, not a gate), the
  quota (`GET /user/quota`; a 404 means the host keeps none) and the
  versions. On GitHub, upload needs the branch pushed to the fork at the
  build's commit (the tag is made at its tip: a gate, naming the `git
  push`; pushes go over ssh, never with the token) and no release of
  the test tag; it checks the notes for the configured terms, makes the
  pre-release, attaches the zip raw to the upload host (a failure there
  is exit 5, naming `package rm`), downloads the asset without the token
  and compares, and prints GitHub's asset rules for the quota.
- At release time, after the release is made, the release step lists
  the test builds and deletes each one whose commit (its 12 digits,
  resolved in the local repository) is the released play or its
  ancestor (`planPrune`); the rest stay and are listed with why. On
  GitHub a deletion is the pre-release, its tag, and its branch when
  that is a `test/` branch still at the tag's commit (`planDeletion`:
  a branch that moved on, or play's or a pull request's, stays, said
  why). A failed listing or delete is a warning, never a failed release.
  A dry run prints the plan.
- A warning prints as `STEP: WARN: ...`, the `WARN` yellow with colour
  (cli.md, "Colour"; `--color`); the files the run writes never carry
  colour.
- Links in the texts follow the host's forge (`Site.forge`): a pull
  request is `/pulls/N` on Forgejo and `/pull/N` on GitHub, a branch
  `/src/branch/B` and `/tree/B`; the rest are alike. The web root is the
  host's `url`, so a GitHub host's texts link `github.com`.

## package

`LarpTools.TestBuilds`, over `LarpTools.TestStore`. `larp-tools package
list` prints the test builds, newest first (on GitHub the fork's
pre-releases whose tag is `test-<version>`), and the quota (on GitHub its
asset rules), a quota it cannot read as a `WARN:` line (yellow with
`--color`); `package rm [--dry-run] VERSION` deletes one (on GitHub the
pre-release, its tag and its `test/` branch as at release time; a dry
run says what would go) and reads back that it is gone. Exits
(`removeExitCode`): 1 a read failed or it is still there, 2 usage,
config or no token, 3 no such version or the delete refused, 5 the
delete may have happened.

## The release spec

`spec/releases.toml`, decoded by `LarpTools.Release.Spec` into closed
types (unknown keys refused): the Linux zips' name patterns per kind
(`{tag}` once, or `{version}` then `{pre}` once each: `splitTag` cuts a
tag into `v` and its numbers, and the rest), the checksum files, the checksum source order
(`sums-file`, `body-line`), upstream's `BUILD.txt` (header lines, then
fields; `LarpTools.Release.BuildTxt` parses and renders it in CRLF), the
cache-label rules (`cacheLabel`: path prefixes to `full` or
`partial-or-full`, else "probably none"; release-notes.py's rules), and
the snapshot's `inputs-dir`, the `shader-inputs` (when none differs from
the base, the zip keeps the official compiled shaders) and the
`packaging` files taken from the base release's zip. It installs as a
cabal data file
(`defaultSpecPath`); the flake's source set includes `spec/`.
