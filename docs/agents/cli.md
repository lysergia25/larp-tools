# The command line: how people use the tools (read AGENTS.md first)

Four of these laws are checked by the suite and hlint (`testing.md`): ASCII output, waits through the clock,
`--dry-run` on forge writes, and exit codes in `--help`.

Two kinds of people run these tools. Developers know the code and want options, exact output and
scripting. Testers play the game, know none of the code, and need one command that works. Every
command is written for one of them first.

## For everyone

- Lead with the answer: the first line of a report is the verdict or the thing asked for; details
  follow. Structure over prose: tables, one item per line, aligned columns.
- ASCII in output: `OK`, `FAIL`, `WARN`, `[x]` and `[ ]`, `->`, `-`. No emoji, no check-mark
  glyphs, no box drawing. Many terminals render those badly or not at all, and they break columns.
- Plain words: no internal jargon or coinage a reader hasn't been told. A term the docs define
  (a float, a stamp) is fine.
- A command a person should run next is shown whole, on its own line, runnable as is: no
  placeholders to fill in, no "see the other file". People triple-click a line to copy it.
- An error says what went wrong, where (the input, flag, file, host or path), why, and the next
  step (`architecture.md`, "Errors").
- A verdict over many items (which branches, which programs, which pull requests) ships as a
  command or script that produces it, not as a list to read and trust.
- Waiting: a command that waits says what it waits for, and ends on the event (a reply, a process
  exiting, a line in a log), never after a fixed sleep.
- The game comes first: heavy work (builds, translations, mutation runs) checks whether the game
  is running and then uses only the spare cores at the lowest priority (the `[cpu]` policy). A
  tool never slows down someone who is playing.

## Colour

- Colour adds emphasis, never meaning: the word stays (`FAIL` is still the word `FAIL`), so a
  log, a pipe or a reader who can't see colour loses nothing.
- Only when stdout is a terminal, off when `NO_COLOR` is set, and `--color=auto|always|never`
  overrides both.
- The terminal's 16-colour palette, never fixed RGB, so the user's theme decides the shades: red
  for `FAIL`, yellow for `WARN`, green for `OK`, and magenta for the one thing to look at (a
  verdict, a moved head, a conflict).
- Never in tester output, `--json`, `-v` request logs or anything written to a file. The ASCII
  check applies to the text with colour stripped.
- Where it applies: `doctor`'s `OK`, `FAIL` and `SKIP` (yellow); `watch`'s `== #N` headers and
  `CONFLICTS`; `mutate`'s verdicts (`killed` green, `SURVIVED` and the other bad verdicts red) and
  a failed baseline; `log removal`'s stuck submission; `shader info`'s `CHANGED` and changed rows
  against `--base`; the `WARN` of `package list` and `publish`.
- Built once: a renderer returns `LarpTools.Styled` (words with typed marks), `LarpTools.Colour`
  holds the decision and the palette, and the runner prints with
  `Console.LarpTools.Print.putStyled`, the only caller of `paint`.

## For developers

- Every option is in `--help`; the README lists none (`--help` is the reference).
- A command that changes anything outside the machine (a post, a push, a release) checks first,
  has `--dry-run` showing the exact requests it would send, and reads back what it wrote.
- A report has a typed form (`--json`, or the typed protocol of the A/B tools) and the text is
  rendered from it, so scripts never parse the human text.
- Exit codes are documented per command and distinguish "nothing to report" from "failed".
- Logs are written whole; a reader greps them after. Never cut a stream with `head` while it's
  being written.

## For testers

- One command with defaults that work: no flags to learn, nothing to configure first. What the
  tool can work out (the build, commit and `larp.exe` hash, Proton, the driver, the card) it
  collects itself, never asks for.
- Output a tester can paste into an issue or a feedback thread as is, without editing: no home
  paths, host names or account names; logs already trimmed of what isn't needed.
- Instructions for a test name the exact build, the save or place to start from, the settings to
  use, what to do, which logs to send, and what counts as "it happened" or "it didn't".
- A tester never has to read code, a stack trace or a log to know what to do next: the tool says
  it in a sentence.
