# Architecture: the three-layer cake, errors, module rules, the module tour and the invariants the types enforce (read AGENTS.md first)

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

## Design laws

These hold for every change; the sections below are their forms in this
repository.

- Make invalid states unrepresentable: a value that can be wrong gets a
  type that can't hold the wrong value; a runtime check is only a bug
  trap behind the type.
- One source: when two things must agree, derive one from the other.
  Never store a value that can be computed; never keep two copies equal
  by hand or by a test that compares them.
- The callee owns a precondition every caller needs; a field every
  variant of a sum type carries moves up into the record that holds it.
- Ask for the least access: constraints over a concrete monad, a record
  of what's needed over the whole config.
- Name what the code does, with no metaphors. Before adding an
  abstraction, or removing one, name its consumers and show their code
  with and without it.

Accepted: `parseReviewEvent :: Text -> Either Text ReviewEvent`
(`LarpTools.Forge.Review`), where the rest of the code takes
`ReviewEvent`.

Rejected: passing the event as `Text` and checking it where it's used.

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
- Colour is one shared path (cli.md, "Colour"): a renderer returns a
  `LarpTools.Styled` report, its words with typed marks (`Failure`,
  `Warning`, `Success`, `Focus`); `LarpTools.Colour` decides from
  `--color`, `NO_COLOR` and the terminal and paints the marks in the
  terminal's palette; the runner prints with
  `Console.LarpTools.Print.putStyled`. Only that printer paints
  (`.hlint.yaml` fences `paint`), so JSON, logs and files never carry an
  escape.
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
