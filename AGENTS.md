# AGENTS.md

## Building and testing

- `nix develop` gives a shell with GHC, cabal-install, ormolu, HLS, and
  PostgreSQL. Run the commands below inside it, or prefix each with
  `nix develop -c`.
- `cabal build all` builds every package. A bare `cabal test` fails,
  because the project root holds no package.
- `scripts/with-test-postgres cabal test all` runs every test suite. The
  script starts a temporary PostgreSQL server and exports its connection
  string as `DAG_MIGRATIONS_TEST_DATABASE`. Without the script, the
  PostgreSQL adapter's suite fails with a message that names it.
- `nix build .#dag-migrations .#dag-migrations-conformance .#dag-migrations-postgresql-simple`
  builds the packages and runs their tests; the PostgreSQL package's
  check phase starts its own server through the script. A bare
  `nix build` builds only the core.
- `cabal.project` adds `-Werror` for local builds. The `.cabal` files do
  not, so that users who build from Hackage are not affected.

## Packages

- `dag-migrations`: the core. It depends on no database.
- `dag-migrations-conformance`: the suite that every adapter runs
  (`adapterConformance`), and an in-memory reference adapter that passes
  it. A change to the adapter contract in the core changes this suite and
  the reference adapter in the same commit.
- `dag-migrations-postgresql-simple`: the PostgreSQL adapter. Its test
  suite runs the conformance suite against PostgreSQL, and tests what is
  specific to PostgreSQL. Each test uses a database of its own.

## Documentation

- The guides in `*/docs/` quote definitions from the example project,
  `dag-migrations-postgresql-simple/test/Database/DagMigrations/PostgreSQL/Example.hs`
  and `Example/Migration.hs`, verbatim, and the PostgreSQL test suite runs
  that project. A change to a quoted definition changes the guides in the
  same commit. `scripts/check-guide-quotes`, which CI runs, finds a quote
  that no longer matches.
- `dag-migrations-postgresql-simple/docs/converting-from-dbmigrations.md`
  holds a complete conversion program. The author of a change to the
  program checks it against `dbm-postgresql` before committing it.
- CI (`.github/workflows/ci.yml`) builds and tests every package with GHC
  9.6 to 9.12 against PostgreSQL 19, with GHC 9.12 against PostgreSQL 13,
  and with GHC 9.6 and the oldest dependencies that the bounds allow. Its
  actions are pinned by commit hash.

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
