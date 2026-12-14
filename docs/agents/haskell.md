# Haskell: idioms and known traps (read AGENTS.md first)

How the design laws (`architecture.md`) look in this repository's Haskell, and the compiler and
tool behaviours that have bitten before.

## Idioms

- Parse, don't validate: a value with rules gets a small module with its type and its smart
  constructor or parser; the rest of the code takes the parsed type (`architecture.md`, "Module
  rules").
- No records inside the constructors of a sum type (their selectors are partial): give each
  constructor a separate record type.
- A newtype unwraps with a field named `un<Type>`.
- Small constraint signatures over a concrete monad: a function asks for the effects it uses.
- STM for mutable state: an `IORef` (or `MVar`) that could be a `TVar` is a violation.
- `HashMap` and `HashSet` for `Text` keys.
- `HasCallStack` on assert and throw helpers, so a failure points at the caller.
- `when`, never `unless` with a negated condition.
- Qualified imports postfix (`import Data.Text qualified as T`), as fourmolu keeps them.
- Command-line parsing is cmdargs' explicit mode throughout (`LarpTools.Cli.Internal.*`); never an
  implicit-mode definition embedded in explicit mode, which would describe each command twice.

## Traps (GHC 9.10/9.12, hlint, haddock)

- hlint reports a false "Redundant id" on a record-dot `.id`.
- hlint module fences need the `X.**` form to cover submodules; hlint function bans match
  qualified names.
- A blank line or a plain `--` line between a haddock comment and its declaration detaches it;
  `-- |` on a `let` or `where` binding fails `-Winvalid-haddock`.
- `iso8601Show` output doesn't sort as text.
- `-Wall`'s name-shadowing warning is silent for record selectors.
- Record dot syntax needs `Type(..)` in scope and doesn't work on rank-2 fields; an ambiguous bare
  record update is an error.
- `RecordWildCards` plus a parameter with a field's name gives an unused-match warning.
- `bracket` and `finally` cleanup runs masked, and threads forked there inherit the mask.
- mtl 2.3.1's `Control.Monad.Except` no longer re-exports `lift`.
- Merge Template Haskell splices with `$(fold [...])`.
