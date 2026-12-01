# AGENTS.md

## Building and testing

- `nix develop` gives a shell with GHC, cabal-install, ormolu, and HLS.
  Run the commands below inside it, or prefix each with `nix develop -c`.
- `cabal build all` builds every package; `cabal test all` runs every
  test suite. A bare `cabal test` fails, because the project root holds
  no package.
- `nix build` builds the core package and runs its tests.
- `cabal.project` adds `-Werror` for local builds. The `.cabal` files do
  not, so that users who build from Hackage are not affected.

## Style

- Format with
  `ormolu --mode inplace $(git ls-files --cached --others --exclude-standard '*.hs')`
  before every commit, and check with `--mode check` over the same list,
  which must report nothing. The list includes untracked files, which a
  plain `git ls-files` would miss.
- 2-space indentation, explicit export lists, qualified imports of
  containers and text modules.
- Errors are algebraic data types, never strings. No partial functions
  in library code, and no record fields in sum types.
- Object-capability style: effects reach code as explicit capabilities.
  The core places no constraint on the monad in which migrations run.
- Documentation of a function states its preconditions, inputs, outputs,
  and side effects, in plain subject-verb-object sentences. It describes
  semantics, not history. Only actors act: code, a run, an adapter, a
  person; never data, rules, or documents ("the run records the row", not
  "the table records the migration").

## Plans

- Plans and specifications live in `.plans/`. The user's global
  gitignore excludes that directory, so it is never committed; do not add
  it to `.gitignore`. Refer to a plan by its full path.
