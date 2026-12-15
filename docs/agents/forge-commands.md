# Forge commands: watch, review post, pr open and pr ready, comment, review request and review dismiss, and the text the tool posts (read AGENTS.md first)

## watch

`LarpTools.Watch` (with `LarpTools.Watch.State`) replaces the
orchestrator's `pr-watch.sh` and `pr-wait.sh`. `larp-tools watch [--wait
SECS [--wake decisions|ours|all]] [--watchlist FILE] [--since TIME]
[N...]`:

- Ours are the fork owner's open pull requests into upstream (listed by
  `poster`), plus the owner's pull requests in the updated listing (a
  close); `isOurs` is the one test of a thread. The watchlist file (`--watchlist`; one number first on a line,
  the rest a note) and `N...` add others' threads. Only watched threads
  that `issues?since=` lists as updated are read further.
- Per polled thread: the timeline since the window's start (others'
  comments and pushes, every close, merge and reopen with who made it;
  a push or state change by the fork owner or the signed-in user is ours,
  `Actor`'s `Us`, and our own pushes as the signed-in user are not news);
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
- Readiness (GitHub only): on every run, one GraphQL query reads each of
  our open pull requests' `reviewDecision` (`REVIEW_REQUIRED`,
  `APPROVED`, `CHANGES_REQUESTED`, or null for none) and
  `mergeStateStatus` (`BEHIND`, `BLOCKED`, `CLEAN`, `DIRTY`, `DRAFT`,
  `HAS_HOOKS`, `UNSTABLE`; `UNKNOWN` is no reading and keeps the last one)
  (`getReadiness`, `readinessQuery`; GraphQL `PullRequest` in
  <https://docs.github.com/en/graphql/reference/pulls>; REST's pull
  request has no review decision, and its `mergeable_state` appears only
  in examples). A change from the last read is a readiness line
  (`readinessLines`); a first read has none. Forgejo has no such reading:
  `getReadiness` answers `Nothing` without a request, and the report's
  `readiness` is `Nothing`.
- The window starts at `--since`, else the last check's start, else a
  day back. The state file is `$XDG_STATE_HOME/larp-tools/watch-<host
  id>.json`: the last start, the ids already reported (the newest 5000;
  an entry can fall in two windows), the heads reported as moved, the
  last `mergeable` reads, and the last readiness per open pull request of
  ours. A failed check leaves the file as it was; a file
  that does not decode stops the run. An item is marked reported only in
  the check that prints it (`Checked`: `printed`, the state after a
  printed report; `held`, after a quiet check of `--wait`, which marks
  nothing and keeps that check's window start, so the next check reads
  its news again; only the `mergeable` reads move on, and readiness is
  remembered only for pull requests read for the first time, so a change
  waits for the report that prints it). A wait stopped between checks
  leaves the held news to the next check, and each item is still reported
  once. The file is version 2 (`stateVersion`), which added the
  readiness; a version 1 file reads as one with none, and is written back
  as version 2, so an older larp-tools stops at the file rather than
  dropping the readiness when it rewrites it.
- `--wait SECS` repeats the check until one wakes it, then prints that
  check and exits 0. `--wake` chooses what wakes it (`wakes`, `wakeFor`,
  `newsWakes`). At every level our own push, close, merge or reopen
  (`byUs`) never wakes it, and is still reported. `decisions`, the
  default (`defaultWake`), wakes on our pull requests only on a readiness
  line, a close, merge or reopen by someone else, or a new conflict;
  others' comments, reviews and pushes on ours wait. On a forge that
  cannot tell readiness (Forgejo) it waits as `ours`. `ours` wakes on any
  news on our pull requests (others' comments, reviews and pushes, a
  close, merge or reopen by someone else) but not on a readiness line
  alone. `all` wakes on any news and on a readiness line. At `decisions`
  and `ours`, others' threads wake only on a close, merge or reopen by
  someone else or a head that moved past our review. At every level,
  after the first check a pull request of ours that conflicts and did not
  before wakes it; a standing or cleared conflict, and an unknown one, do
  not. The other news waits, unreported, and is in the report that ends
  the wait. Quiet checks print nothing. `--wake`
  without `--wait` is refused. A plain `watch` reports all news. A check that cannot reach the host (`transientWatchError`: no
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
  new since TIME (watched: N ...)`; then `== merge readiness` and `#N
  review decision OLD -> NEW: TITLE` (`none` for no decision) or `#N merge
  state OLD -> NEW: TITLE`; then `== merge conflicts` and `#N
  CONFLICTS with BASE: TITLE` or `#N mergeability unknown (ask again):
  TITLE`. New: `push TIME LOGIN: K commit(s)[, forced]` for others'
  pushes, and `state merged` and `state reopened`. With colour
  (cli.md, "Colour"; `--color`) each `== #N` header and `CONFLICTS` are
  magenta; the state file never is.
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
