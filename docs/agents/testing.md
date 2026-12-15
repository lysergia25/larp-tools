# Tests: the suite, the fakes, fixtures and mutate plans (read AGENTS.md first)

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
- Four laws of `cli.md` are checked, each beside the code it checks:
  every run the render tests make prints printable ASCII
  (`assertPlainAscii`, in each command's run helper); a command that
  writes to the forge takes `--dry-run` (its parse-table row with
  `--dry-run` added parses), and every command's `--help` gives its exit
  codes (`CliTest`, over the commands the help lists, through
  `parseArgs`, with the writers named by a total function over
  `Command`); and only `LarpTools.Forge.Http`'s clock calls
  `threadDelay` (a function ban in `.hlint.yaml`). A case the code
  already breaks is a `lawCase` marked expected to fail, by name and
  why, or for the ban a module named in its `within` list; mend the code
  and the mark must come off.
- Colour (`cli.md`, "Colour") is checked where each report is: with
  colour forced on (`paint Coloured`), the marked word is in its colour
  and taking the escapes out gives exactly the plain report
  (`assertColoured`, `test/LarpTools/ColourAssert.hs`); `ColourTest`
  holds the decision as a table over `--color`, `NO_COLOR` and the
  terminal. JSON and the files a run writes are checked to have no
  escape, beside a painted report that has one; only the printer calls
  `paint` (a function ban in `.hlint.yaml`). `test/mutants/colour.toml`
  flips the guards.
- Test each case a producer can emit through its consumer too, not only
  at the producer.
- One example per decision the code makes; more examples than decisions
  add nothing.
- Production code doesn't change to make a test easier: add a test helper
  or a fake instead.
- Tests never flake: no timing, no shared global capture. Collect typed
  values (a collector type, the fake's `FakeCall`s) and assert on them,
  not on rendered text; check existence when order doesn't matter.
- New tests get a mutate plan: a `test/mutants/<topic>.toml` whose mutants
  flip the guards the tests cover, committed with them; run it with
  `larp-tools mutate test/mutants/<topic>.toml` and quote its table in the
  commit message. Every mutant must be killed; one that does not compile
  does not count (the plan's `build` step tells it apart). The suite
  (`LarpTools.Mutate.PlansTest`) reads every plan as `mutate` does and
  fails, naming the plan, the mutant and its file, when a `from` no
  longer occurs exactly once in its `file`: when code moves, repair the
  mutant to flip the same guard, or remove it if the guard is gone. A bug
  fix shows its test failing on the code before the fix.
