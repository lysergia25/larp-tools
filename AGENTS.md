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
- Keep this file current in the same commit as any change it describes.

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
.hlint.yaml                  the module fences (see Module rules)
config.example.toml          every config key, with its meaning
spec/releases.toml           release knowledge as data (installed as a data file)
README.md                    for people: what it is for, quick start, install, configure
app/Main.hs                  calls Console.LarpTools.Main.run
src/                         the library (tour below)
test/                        one tasty suite; fixtures in test/fixtures/;
                             mutation plans in test/mutants/
rust/                        Cargo workspace: ab-common, ab-protocol,
                             shader-info-core, translate-ab, pipeline-ab;
                             adapters/ (not built here)
```

## The three-layer cake (house rule)

The owner's rule, after Matt Parsons' "Three Layer Haskell Cake", applied
at every level:

- Layer 1, IO wiring: the effects' real interpreters (`run*Http` over
  `LarpTools.Forge.Http`, `runGitProcess`, `runFilesIO`, `runLogStderr`),
  clock access, config and spec loading, and `Console.LarpTools.*`.
  Thin: no decisions.
- Layer 2, capabilities: the effects in `LarpTools.Forge.Effect.*`, `Git`,
  `Files` and `Log`, the mockable interface commands are written against.
- Layer 3, pure logic, which holds every decision: status classification,
  paging verdicts (`pageStep`), request spacing (`nextStart`), whether
  `doctor` asks `/user` (`skipUser`), decoding, diff parsing and `locate`, watch-state
  transitions and what counts as news, exit codes, the privacy scan,
  read-back comparison, asset picking and checksum judging, release
  gates, rendering.
- Inside each command the same shape repeats: gather facts through
  effects, decide with a pure function over the typed facts (a plan or a
  verdict), then carry the plan out through effects. `watchOnce` gathers
  in two rounds, each planned purely (`pollPlan`, then `reviewsToExpand`
  and `headCheck`), and `diffState` decides the report and the next state
  from the `Observed` facts.
- Tests follow the layers: the pure layer gets the properties and most
  unit tests, with no fakes; the effect layer gets scenario tests on the
  fakes; the interpreters get the fixture-server tests.

## Errors

- One error type per operation, and one function that renders it; a
  caller handles only what its call can raise.
- A message, for a person and for an agent, says what went wrong, where
  (the input, flag, file, host or path), why, and the next step. Each
  line on stderr starts `larp-tools: COMMAND: `.
- No library exception or its wording passes the boundary that caught
  it: IO errors become `LarpTools.IOProblem`, a failed connection a
  `Transport`, a file the command line names an `InputError`
  (`LarpTools.Input`, read by the runners).

## Module rules

A module is one idea behind a narrow interface. The rules, each with
what checks it:

- Dependency direction: `LarpTools.*` (capabilities and logic) never
  imports `Console.*` (the app layer: wiring, setup, exit). `.hlint.yaml`
  fences `Console.**` to itself and the executable's Main.
- Main is a dispatch table: `Console.LarpTools.Main` parses the command
  line and hands each `Command` to its runner, nothing else.
  `ModuleRulesTest` fails when it passes 150 lines or imports any of
  this package's modules but the runners (`Console.LarpTools.Command.*`),
  `Console.LarpTools.Exit`, `LarpTools.Cli` and `LarpTools.Cli.Types`.
- One runner per command (`Console.LarpTools.Command.<Command>`): it
  reads what its command needs (`Console.LarpTools.Setup`), runs it under
  the one stack builder (`Console.LarpTools.Stack.runForge`; never a copy
  of the interpreter wiring), prints and exits (`Console.LarpTools.Exit`).
- Types in small modules, parsed once: a value with rules (a hash, a
  CPU set, a step, an asset kind, a review event, a config's terms) gets
  a module of its own with its smart constructor or parser beside it
  (`LarpTools.Cli.Types`, `Cpu.CoreChoice`, `Publish.Step`,
  `Shader.ProgramHash`, `Shader.Selection`, `Release.AssetKind`), so an
  importer pulls in the type, not an implementation; the rest of the code
  takes the parsed type. A closed set is a type, never a string.
- A function tied to one type lives beside it (`parseReviewEvent` in
  `Forge.Review`, `floorSeconds` in `Review.Activity`,
  `requirePrivacyTerms` in `Config`); a helper two commands share gets a
  module of its own (`LarpTools.Body`, `LarpTools.Terminal`), never an
  import of one command by another.
- An implementation detail several modules of X share goes in
  `X.Internal` (or `X.Internal.*`), which only X and X's own modules
  import. `.hlint.yaml` fences each one (the flake's hlint check enforces
  it), and `ModuleRulesTest` fails when an Internal module has no fence.
  Today: `LarpTools.Cli.Internal.*` (the cmdargs machinery and the
  values flags take) and `LarpTools.Publish.Internal` (the step monad
  and helpers; `.Base`, the played install and the base zip as check and
  package read them, and a test build's install; `.Snapshot`, the
  snapshot's branch and tag, and a test build's version in the
  registry).
- Explicit export lists that expose only the module's purpose (GHC's
  `-Wmissing-export-lists`), explicit import lists (or qualified ones),
  every export documented, a short module header; a module reads
  top-down (the entry first, then what it uses).
- Large modules split by what their parts are about, not by size alone:
  `LarpTools.Cli.*` by command group, `LarpTools.Publish.Steps.*` by
  step.
- Each function asks for the effects it uses and no more (its
  constraints); a new abstraction names its consumers when it is added.

## Architecture, top down

- `Console.LarpTools.Main`: parse the command line (`LarpTools.Cli`) and
  hand the invocation to its command's runner, a dispatch table and
  nothing else.
- `Console.LarpTools.Command.<Command>`: one runner per command. `log
  removal` reads no config; `shader info` and `mutate` read the config
  only if there is one (`Console.LarpTools.Setup.optionalConfig`); the
  forge commands load it and select the host (`Setup.forHost`:
  `selectHost`, `--host` or `default-host`; an unknown id lists the known
  ones), read their input files, get a client (`Console.LarpTools.Stack`:
  `readClient`, or `writeClient`, which needs the token unless the run is
  dry), run the command under `runForge`, print, and exit
  (`Console.LarpTools.Exit`: 0 ok, 1 a check or the command failed, 2
  usage or config error; each command's own codes come from a total
  function over its error type).
- `Console.LarpTools.Stack.runForge` is the one place a forge command's
  effects get their interpreters: every read effect, `Files`, `Git` and
  `Log`. A command's own constraints still limit it to what it asks for;
  each write effect stays with its runner, which picks the sending or the
  refusing interpreter (`--dry-run`).
- Commands are functions over effects. `LarpTools.Doctor.doctor` needs
  `Server` and `Git` and nothing else, so it cannot touch pulls, reviews or
  releases. Commands return typed reports; rendering is a separate pure
  function.
- Effects (effectful, one per capability): `Pulls` (with the `.diff`, and
  a listing by head branch name), `Reviews` (with each review's diff-line
  comments), `Issues` (one thread, threads updated since a time,
  conversation comments, one comment by id), `Timeline`, `Releases` (by
  tag, the listing, `releases/latest`), `Refs` (a tag's commit, a
  branch's tip), `Server`, and the writes `ReviewWrites`, `ReleaseWrites`
  (create, upload, delete an asset, edit title and body, delete a
  release), `PullWrites` (open a pull request, edit its title, mark a
  draft ready), `CommentWrites` (a conversation comment),
  `ReviewerWrites` (ask for reviews, dismiss a review) and `RefWrites`
  (delete a tag, delete a branch) in
  `LarpTools.Forge.Effect.*`, and the package registry's `Packages` (an
  owner's versions of one generic package, one version, the quota) and
  `PackageWrites` (PUT a file as a version, delete a version);
  each write effect has a `run*Refused`
  interpreter that sends nothing, for `--dry-run`; `Downloads` (public URLs, never the
  token); plus `Git` (`LarpTools.Git`: a remote's HEAD, and in a local
  repository whether one commit is an ancestor of another and whether two
  trees match outside some paths), `Files` (`LarpTools.Files`: hash,
  size, exists, move, remove, read, fold a file's lines one at a time,
  write, copy and list files, make and remove folders) and `Log` (`LarpTools.Log`). Each has a real
  interpreter (`run*Http`, `runGitProcess`, `runFilesIO`, `runLogStderr`)
  and a fake in `test/LarpTools/Fake.hs`. A forge effect's `run*Http`
  picks its interpreter by the client's forge: `run*Forgejo` or
  `run*GitHub` (shared plumbing in `LarpTools.Forge.Effect.Internal`).
  GitHub's answer can take more than one request where its shapes
  differ: a pull request listing filtered by poster or head branch is a
  search (`/search/issues`, `searchQuery`) and a read per match kept only
  when exact; reviews carry no comment count, so their comments are
  counted; a review's comments are the pull request's comments
  (`pulls/N/comments`) of that review, read whole only for it
  (`decodeReviewCommentOf`), as the per-review listing is GitHub's
  "Legacy Review Comment" with no `line` or `side`; a tag is its git ref, peeled through annotated tags; marking
  ready reads the `node_id` and posts GraphQL's
  `markPullRequestReadyForReview`; the timeline takes no time, so its
  window, a merge's own close (`joinMergeCloses`) and the events no
  command acts on are applied after reading it. GitHub has no generic
  package registry: there `Packages` and `PackageWrites` answer
  `Unsupported` and send nothing. The fake's `World` has a `forge`
  (`onGitHub`) for the writes whose ways differ (a draft flag, requests
  outside the reviews, a dismissal's `DISMISSED`). Publishing adds `Repo` and
  `RepoWrites` (`LarpTools.Repo`: one local checkout's history read, and
  the inputs commit, a fetch and a push written) and `Archive`
  (`LarpTools.Archive`: zip and unzip); these have no fake, and their
  tests run the real programs on scratch repositories and folders.
- `LarpTools.Forge.Http` makes every request: a GET (or a write: POST,
  PATCH, PUT, DELETE, a multipart or raw upload, a GraphQL mutation)
  under one of the forge's roots (`rootsFor`: Forgejo's `/api/v1` and
  `/api/packages`; GitHub's `api.github.com`, `uploads.github.com` and
  `/graphql`, or GitHub Enterprise's `/api/v3` layout on another host,
  which the tests use), with the forge's `Accept` (and on GitHub
  `X-GitHub-Api-Version: 2022-11-28`), spaced by an injected `Clock`
  (`requestSpacing`), no redirect followed, every reply classified by
  `LarpTools.Forge.Http.Status.classify` before decoding. `download` is
  the other kind: a public URL with the User-Agent and the spacing but no
  token, following up to five redirects, each to an https URL (loopback
  http for tests); its log event drops the query (a storage host's
  redirect may carry a signature there).
  Listings follow `Link: rel="next"` only under the API root and check the
  count against the stated total (`x-total-count` on Forgejo, a search's
  `total_count` on GitHub, whose listings state none; a search that timed
  out is refused); Forgejo pages by `limit`/`page` (50), GitHub by
  `per_page` (100). The verdict per page is the pure
  `LarpTools.Forge.Http.Paging.pageStep`, and request spacing the pure
  `nextStart`. `LarpTools.Forge.Http.Retry` decides
  retries: reads only, gateway errors and broken connections, never a
  challenge. GitHub's rate limits (`LarpTools.Forge.RateLimit`; a 403 or
  429 with `retry-after`, or `x-ratelimit-remaining: 0` and
  `x-ratelimit-reset`, or a bare 429: a minute) are `RateLimited`; a read
  is retried after the stated wait (doubling, twice at most) only when
  the wait is at most two minutes (`rateLimitRetry`), else it fails
  naming when to try again; a write never is (`NotWritten`).
- `LarpTools.Forge.Wire` decodes Forgejo's JSON, and
  `LarpTools.Forge.Wire.GitHub` GitHub's, into the same closed types of
  `LarpTools.Forge.Pull`, `.Review`, `.Issue`, `.Timeline`, `.Release` and
  `.Types` (shared readers in `LarpTools.Forge.Wire.Internal`). Forgejo's
  timeline types come from its own list (`commentStrings` in
  `models/issues/comment.go`); the ones no command acts on are the closed
  `OtherKind`, and an unknown type fails by name. GitHub's list of event
  names is open (replies carry `added_to_merge_queue` and
  `auto_merge_enabled`, which its "Issue event types" page does not
  list), so its decoder reads the events commands act on (`commented`,
  `reviewed`, `head_ref_force_pushed`, `closed`, `reopened`, `merged`)
  and leaves the rest out; `committed` entries are left out too (no id,
  no pusher, the commit's date). A Forgejo diff-line comment sits on a
  new-file line (`position`) or a removed one (`original_position`),
  never both; GitHub's on `line` of its `side` from `start_line`
  (`original_line` once outdated), on the whole file (`OnFile`), or,
  when the reply names neither line, on a line not given
  (`OnUnknownLine`: the schema makes both optional; never a failure).
  GitHub's pull request says `locked` and `merged_at` (a listing has no
  `merged` or `mergeable`: `MergeNotComputed`, as is its `null` while it
  computes); its review state `DISMISSED` keeps no verdict
  (`DismissedVerdict`); its reviews carry no `stale`.
- Failures: `ApiFailure` (`LarpTools.Forge.Error`) for every API call;
  each command wraps it in its own error type only where it calls the API.
  A failed write is sorted by `LarpTools.Forge.WriteFailure.classifyWrite`:
  403 is `NotPermitted` ("not permitted for this account"), 401, 404,
  409, 422 and a challenge are `NotWritten` (both exit 3), anything else
  `MaybeWritten` (exit 5: check by hand).
- No reply at all is `Network path transport`: the client boundary
  (`LarpTools.Forge.Http.Transport`) reads the HTTP library's exception
  into a `Transport` (`LarpTools.Forge.Transport`: the host, and a closed
  `TransportProblem`: the name does not resolve, refused, no route, a
  timeout, closed, TLS, or the system's short reason), so no request dump
  or library text reaches a message. Downloads do the same.
- A listing the forge answers with a bare `null` (the timeline does when
  nothing matches) is an empty page; its `x-total-count` is still checked.

## watch

`LarpTools.Watch` (with `LarpTools.Watch.State`) replaces the
orchestrator's `pr-watch.sh` and `pr-wait.sh`. `larp-tools watch [--wait
SECS] [--watchlist FILE] [--since TIME] [N...]`:

- Ours are the fork owner's open pull requests into upstream (listed by
  `poster`), plus the owner's pull requests in the updated listing (a
  close). The watchlist file (`--watchlist`; one number first on a line,
  the rest a note) and `N...` add others' threads. Only watched threads
  that `issues?since=` lists as updated are read further.
- Per polled thread: the timeline since the window's start (others'
  comments and pushes, every close, merge and reopen with who made it);
  for a pull request, the reviews (others' new ones, each with its
  diff-line comments when it has any, and our latest one); and the pull
  request itself only when the head rule applies.
- Head rule (ported as is): the head is compared with the commit of our
  latest review when it approved or asked for changes (or, if that review
  has no commit, the sha in the thread's watchlist note); with a note
  sha, with the commit of a latest review that only commented, or with
  the note's sha when we have no review. Each new head is reported once.
- Conflicts: on every run, each of our open pull requests with
  `mergeable` false is listed; two false reads in a row are `CONFLICTS
  with <base>`, a first one `mergeability unknown (ask again)` (the
  forge's `mergeable` is a bool, and it may still be working it out).
- The window starts at `--since`, else the last check's start, else a
  day back. The state file is `$XDG_STATE_HOME/larp-tools/watch-<host
  id>.json`: the last start, the ids already reported (the newest 5000;
  an entry can fall in two windows), the heads reported as moved, and the
  last `mergeable` reads. A failed check leaves the file as it was; a file
  that does not decode stops the run.
- `--wait SECS` repeats the check until one is news, then prints that
  check and exits 0: any thread with news, or (after the first check) a
  pull request that conflicts and did not before. A standing or cleared
  conflict, and an unknown one, do not wake it. Quiet checks print
  nothing. A check that cannot reach the host (`transientWatchError`: no
  connection but a failed TLS handshake, or a gateway error 502, 503 or
  504 that outlasted the request's own retries) is tried again, not
  ended: one line on stderr per retry (the error, then `trying again in
  N s (retry K)`), 15 s, doubling, at most the larger of SECS and five
  minutes (`retryDelay`); the count starts over after a check that
  worked. Any other failure ends the wait as before. Without `--wait`, a
  failed check exits 1.
- Output keeps `pr-watch.sh`'s lines, which `pr-wait.sh`'s callers read:
  `== #N`, then `comment TIME LOGIN: BODY` (400 characters, one line),
  `review TIME LOGIN STATE: BODY` (300; GitHub's state names APPROVED,
  CHANGES_REQUESTED, COMMENTED), `line TIME LOGIN PATH:N: BODY` (a removed
  line is `PATH:N (old)`, a file comment `PATH (file)`, a line not given
  `PATH (line unknown)`), `head moved OLD -> NEW since our STATE` or
  `since the sha in our note`, `state closed TIME by LOGIN`; or `nothing
  new since TIME (watched: N ...)`; then `== merge conflicts` and `#N
  CONFLICTS with BASE: TITLE` or `#N mergeability unknown (ask again):
  TITLE`. New: `push TIME LOGIN: K commit(s)[, forced]` for others'
  pushes, and `state merged` and `state reopened`.
- Exit codes (`watchExitCode`): 0 a report was printed, 1 the check failed
  (API, state file), 2 usage or config.
- Not covered: a reply added later to an old review's thread (inline
  comments are read for new reviews only).

## review post

`LarpTools.Review.Post` (with `.Diff`, `.Comments`, `.Privacy`) replaces
the orchestrator's `post-review.sh` and `review-comments.py`. `larp-tools
review post [--seen-after TIME] [--dry-run] [--allow TERM] PR EVENT HEAD
BODY [COMMENTS]` takes the script's arguments in its order; EVENT is
`APPROVE`, `REQUEST_CHANGES` or `COMMENT`, HEAD the head's first 7+ hex
digits, COMMENTS the script's JSON array (`path`, `line`, `side`
`RIGHT`/`LEFT`, `body`, and `start_line` for a range).

- Order: the privacy scan (before any request); the pull request open,
  unlocked and at HEAD; then, from `/user`, the `.diff` (only with
  comments), the conversation comments, the reviews and the diff-line
  comments of others' reviews, `planReview` decides: no approval or change
  request on our own pull request (the forge refuses it), every comment
  placed by `locate`, no pending review of ours already there (Forgejo's
  `SubmitReview` reuses it, `models/issues/review.go`), and nothing by
  others since the body file's mtime unless `--seen-after` covers it.
- Posting: the head is read again; the review is created PENDING with
  `commit_id` and its comments (`new_position` or `old_position`, and
  `extra_lines_count` for the lines after the first: Forgejo's
  `CreatePullReviewComment`); read back and compared (`compareReadBack`:
  state, body, commit, each comment's path, line, side, extra lines and
  body, in any order; carriage returns, trailing spaces and end blank
  lines do not count); the head is read once more; it is submitted with
  the event (`eventWire`, the one place the spellings `APPROVED`,
  `REQUEST_CHANGES`, `COMMENT` live; Forgejo turns any other spelling into
  a pending review silently); read back again (`compareSubmitted`).
- `DiffPosition` is abstract: only `locate` builds one, from a `PrDiff`
  parsed at a head, and it carries that head; `stillAt` refuses to write
  when the pull request's head is not the positions' head.
- `--dry-run` runs every check and prints the two requests it would send;
  its runner gives it `runReviewWritesRefused`, so it cannot write.
- Privacy terms are config (`[review] privacy-terms`), never source: the
  repository is public. `--allow TERM` lets one configured term through,
  spelled as configured (the script's `POST_REVIEW_ALLOW` named a regex).
- Exits (`postExitCode`): 0 posted (prints `STATE URL`), 2 usage, a bad
  comments file or an approval of our own pull request, 3 closed, locked,
  moved or a pending review in the way (nothing public posted), 4
  privacy, 5 posted or maybe posted and not as planned (fix by hand), 6 a
  comment's line is not in the diff, 7 newer activity or activity that
  could not be read.
- Left: the login cache (`/user` is asked each run), and suggestion
  blocks' rendering on Forgejo is unverified (they post as text).

## pr open and pr ready

`LarpTools.Pull.Open` (with `LarpTools.Pull.Draft`). `larp-tools pr open
--head BRANCH --base BASE --title T --body FILE --commit SHA [--draft]
[--dry-run]` opens a pull request from the host's fork into its upstream;
`pr ready [--dry-run] N` turns a draft of ours into a ready one.

- Drafts: Forgejo has no draft field on create
  (`CreatePullRequestOption`, `modules/structs/pull.go`); a pull request
  is a draft when its title starts with one of the instance's prefixes,
  by default `WIP:` and `[WIP]` without case
  (`modules/setting/repository.go`, `HasWorkInProgressPrefix` in
  `models/issues/pull.go`), and its `draft` field is that reading. `--draft`
  puts `WIP: ` before the title; `ready` removes a default prefix and the
  spaces after it. The read-back of `draft` catches an instance with
  other prefixes. GitHub has a draft flag: `--draft` sends `draft: true`
  with the title as given ("REST API endpoints for pull requests",
  create), and the REST update has no `draft` field, so `ready` posts
  GraphQL's `markPullRequestReadyForReview(input: {pullRequestId})` on
  the pull request's `node_id` ("Mutations", GraphQL reference) and
  checks the answer's `isDraft` is false.
- `open`, before any request (`checkText`): the title on one line, no
  spaces around it, no draft prefix of its own; the body one line per
  paragraph; the privacy scan on both. Then (`planOpen`): the branch on
  the fork at `--commit`, the base on the upstream, and no open pull
  request from the fork's branch (the forge's `head=` filter matches the
  name in any repository, imports included, so only `FromBranch` heads of
  the fork count). The head goes as `owner:branch`.
- `ready` (`planReady`, by the host's forge): open, ours (`/user`),
  `draft` true; on Forgejo a default prefix with something after it, and
  the PATCH sends the title only (the forge ignores an empty title
  silently: `RetitleTo`); on GitHub the flag is cleared
  (`ClearDraftFlag`). A dry run prints the request it would send.
- Read-back (`comparePull`): state open, author, head (repository,
  branch, commit), base, title, body (as `normalizeBody`), and `draft`.
- Output: `PR #N draft|ready SHA BASE URL`. Exits (`pullExitCode`): 1 a
  read failed (nothing written), 2 usage or a bad title or body, 3
  refused (a gate, or the forge: nothing written), 4 privacy, 5 written
  or maybe written and not as planned.

## comment

`LarpTools.Comment`. `larp-tools comment --body FILE [--seen-after TIME]
[--dry-run] N` comments on issue or pull request N on the upstream.

- Before any request: one line per paragraph, the privacy scan. Then the
  thread (`issues/N`) must not be locked (the forge lets only writers
  comment then), and others' activity since the body file's mtime must be
  covered by `--seen-after`, as for `review post`
  (`LarpTools.Review.Activity`: conversation comments, and on a pull
  request reviews and others' diff-line comments).
- Posted, then read back by id (`issues/comments/{id}`): ours, the body
  as written. Output `COMMENT ID URL`. Exits (`commentExitCode`): 1 the
  thread could not be read, 2 usage or a wrapped body, 3 locked or
  refused, 4 privacy, 5 posted and not as written, 7 newer or unreadable
  activity.

## review request and review dismiss

`LarpTools.Review.Request` and `LarpTools.Review.Dismiss`, on the
upstream; both take `--dry-run`.

- `review request [--dismissed-by-push] PR USER...`: asking a user again
  clears the official mark of their earlier reviews (`AddReviewRequest`,
  `models/issues/review.go`), so a user whose latest verdict (newest
  approval, change request or request, dismissed or not, by id, as
  `GetReviewByIssueIDAndUserID`) is a live approval is refused. With
  `--dismissed-by-push` that verdict must be an approval or change
  request that is stale or dismissed. The pull request must be open; its
  author is refused (the forge says 422). Every refused user is named.
- Its read-back: each user in the pull request's `requested_reviewers`
  and, on Forgejo, their latest verdict a request. Forgejo's
  `requested_reviewers` alone lists approvers too
  (`LoadRequestedReviewers`), so it cannot fail for them. GitHub keeps
  requests out of the reviews and lists only those still asked
  ("REST API endpoints for review requests": "Once a requested reviewer
  submits a review, they are no longer considered a requested
  reviewer"), so there being listed is the read-back. GitHub's
  `DISMISSED` review (`DismissedVerdict`) counts as a dismissed approval
  or change request for `--dismissed-by-push`; the live-approval rule
  stays on GitHub too (whether a request voids an approval there is not
  documented; not asking keeps it either way).
  Output `REQUESTED USER... URL`.
- `review dismiss --message FILE PR REVIEW-ID`: only on our open pull
  requests, an approval or change request not yet dismissed (the forge
  answers 403 for the others, so those are checked first and a 403 means
  the account: only repository admins may dismiss, `dismissReview` in
  `routers/api/v1/repo/pull_review.go`). The message: not empty, one
  line per paragraph, the privacy scan. Read back `dismissed: true`.
  On GitHub the dismissal is `PUT .../dismissals` with `event: DISMISS`
  ("REST API endpoints for pull request reviews"), and the review reads
  back `DISMISSED`. Output `DISMISSED ID URL`.
- Exits (`requestExitCode`, `dismissExitCode`): 1 a read failed, 2 usage
  or a bad message, 3 refused (a rule, or the forge; a 403 is "not
  permitted for this account"), 4 privacy, 5 sent and not as asked.

## Text the tool posts

- The privacy scan (`LarpTools.Review.Privacy`) covers every text the
  tool sends: review bodies and comments, comments, pull request titles
  and bodies, dismissal messages.
- `LarpTools.Review.Wrap` refuses a body (not a review's, yet) whose
  paragraphs are wrapped: Forgejo keeps a comment's line breaks. Fenced
  and indented code, list items, quotes, headings, tables, rules and
  HTML start their own lines; a plain line after prose, a list item or a
  quote is a wrap.

## fetch-base

`LarpTools.Release.FetchBase` replaces the base-zip download of the
orchestrator's `install-play.sh` and `publish-play.sh`. `larp-tools
fetch-base --into DIR [--only full|update] [--upstream OWNER/NAME] TAG`:

- The release is the host's upstream's release of TAG. `planFetch` picks,
  per kind, the one asset whose name a spec pattern gives for the tag
  (none or several is an error) and the first of the spec's checksum
  files the release carries.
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
- Links in the texts follow the host's forge (`Site.forge`): a pull
  request is `/pulls/N` on Forgejo and `/pull/N` on GitHub, a branch
  `/src/branch/B` and `/tree/B`; the rest are alike. The web root is the
  host's `url`, so a GitHub host's texts link `github.com`.

## package

`LarpTools.TestBuilds`, over `LarpTools.TestStore`. `larp-tools package
list` prints the test builds, newest first (on GitHub the fork's
pre-releases whose tag is `test-<version>`), and the quota (on GitHub its
asset rules); `package rm [--dry-run] VERSION` deletes one (on GitHub the
pre-release, its tag and its `test/` branch as at release time; a dry
run says what would go) and reads back that it is gone. Exits
(`removeExitCode`): 1 a read failed or it is still there, 2 usage,
config or no token, 3 no such version or the delete refused, 5 the
delete may have happened.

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
  (`removalsJson`).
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
  `--json` prints the whole report.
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
  the end of its output; at most 80 columns of printable ASCII. `--json`
  prints the whole outcome (logs named only with `--keep`). Progress lines
  go to stderr.
- Exits (`outcomeExitCode`, a function of the verdicts alone): 0 every
  mutant killed, 1 one survived, did not compile, timed out or broke, 2
  usage, a bad plan or a refused mutant, 3 the baseline failed.
- Tests: `PlanTest` and `VerdictTest` are pure (with properties: the exit
  code ignores order; every line fits); `MutateTest` runs `mutate` on a
  fake world with real threads, and once for real on a scratch git
  repository with a shell test.

## The release spec

`spec/releases.toml`, decoded by `LarpTools.Release.Spec` into closed
types (unknown keys refused): the Linux zips' name patterns per kind
(`{tag}` once), the checksum files, the checksum source order
(`sums-file`, `body-line`), upstream's `BUILD.txt` (header lines, then
fields; `LarpTools.Release.BuildTxt` parses and renders it in CRLF), the
cache-label rules (`cacheLabel`: path prefixes to `full` or
`partial-or-full`, else "probably none"; release-notes.py's rules), and
the snapshot's `inputs-dir`, the `shader-inputs` (when none differs from
the base, the zip keeps the official compiled shaders) and the
`packaging` files taken from the base release's zip. It installs as a
cabal data file
(`defaultSpecPath`); the flake's source set includes `spec/`.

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

## Invariants the types enforce

- `Token`: no instance can print it; only `authorization` uses it.
- `UserAgent`, `BaseUrl`, `Sha`, `RepoRef`, `Spacing`: built only by
  validating constructors (`mkUserAgent`; `mkBaseUrl`, https or a loopback
  host; `mkSha`, full ids only; `parseRepoRef`; `spacing-ms`, at least
  300).
- `TokenSource` is one of `FromEnvVar` (a variable and where to look) or
  `FromGh` (gh's account); the parser refuses both, neither, `gh-user`
  on a Forgejo host and `token-from` with `gh-user`.
- `ApiPath` holds path segments only, under one of the forge's roots
  (`apiPath`, `packagesPath`, `uploadsPath`, `graphqlPath`; the client
  resolves the root for the host's forge): no host, query or credentials,
  so it is safe in logs and errors. `LogEvent` holds paths, counts and durations
  only, and download URLs without their query.
- `NewPull` has a title without a draft prefix and a draft flag; the
  Forgejo encoder writes a draft as its title (`storedTitle`), GitHub's
  as `draft: true`. `NewRelease` carries its `Channel` (a release is
  stable, a test build a pre-release).
- `MergeState` is `MergesCleanly`, `HasConflicts` or `MergeNotComputed`;
  watch counts only `HasConflicts` reads, and a read not computed keeps
  the one before.
- `Verified` (`LarpTools.Release.Checksum`) has no exported constructor:
  only `verifyFile` (a `NonEmpty` of checksum sources, so never none) and
  `promote` make one. `DownloadUrl` is built only by `mkDownloadUrl`
  (https, or loopback http; no user info), and a redirect's target is
  checked the same way. `NewRelease` has no draft field.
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
  every call, as a challenged host does. The world also holds tags and
  branches, what each download URL serves (`failDownloads` fails one), a
  local disk (`files`, `dirs`) and a local git history (`commits`:
  parents and a tree name), so release commands run end to end in memory;
  a create makes the tag at the branch, an upload serves the file's bytes
  at the asset's URL.
- `LarpTools.GitTest` runs the real git on a scratch repository (the
  flake adds git, zip and unzip to the suite's tools).
  `LarpTools.Publish.StepsTest` runs the publish steps on a scratch larp
  repository (bare upstream and fork repositories beside it, a played
  install, a base zip) with the real `Repo`, `Files` and `Archive` and
  the fake forge; a push there also moves the fake forge's branch. They share a `World` in a state
  effect (`runFake` returns the result, the world after, and the calls) and
  log each call as a typed `FakeCall`, so tests count calls by
  constructor.
- The fake forge's writes behave as Forgejo's (a create joins our
  pending review if there is one; only a pending review can be
  submitted; an open pull request reads as a draft by its title; a
  request skips a user already asked; a dismissal takes only approvals and
  change requests); `quirks` make a stored review, title, comment, request
  or dismissal differ from what was sent, and
  `failOn` fails one kind of call, for the read-back and error paths. The
  fixture server records request bodies, so tests check POST payloads.
- Fixtures are real replies (GET on the configured hosts) with their keys
  and shapes kept and every value made neutral: the repository is public,
  so no real login, title, body or host appears in them; the play-log
  fixtures are written from larp's line formats with invented values. The one
  exception is `publish-56d-*`: the 56d release's texts and inputs as
  published on both hosts (already public), kept whole for the goldens. `EffectsTest` runs each program
  through the real interpreter on a local server and through the fake, and
  requires equal results.
- The fixture server (`Fixture.hs`, warp) records every request, so tests
  check headers and count calls with no timing. Spacing runs on a fake
  clock; nothing sleeps.
- Every refusal has a positive control beside it, and worlds carry decoys
  the code must ignore (another number, another state).
- New tests get a mutate plan: a `test/mutants/<topic>.toml` whose mutants
  flip the guards the tests cover, committed with them; run it with
  `larp-tools mutate test/mutants/<topic>.toml` and quote its table in the
  commit message. Every mutant must be killed; one that does not compile
  does not count (the plan's `build` step tells it apart). A bug fix shows
  its test failing on the code before the fix.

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
