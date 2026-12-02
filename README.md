# dag-migrations

`dag-migrations` is a Haskell library for database migrations. Each
migration is a Haskell value that lists the identifiers of the migrations
that must run before it, so the migrations form a directed acyclic graph. A
project chooses the monad in which its migrations run.

The library's functions validate the graph, and plan each run in pure code.
The runner applies each migration in its own transaction, through an
adapter: a value that gives the library access to one kind of database.

## Packages

| Package | Contents |
|---|---|
| [`dag-migrations`](dag-migrations) | Migrations, validation, planning, and the runner. It depends on no database. |
| [`dag-migrations-postgresql-simple`](dag-migrations-postgresql-simple) | The adapter for PostgreSQL, built on `postgresql-simple`. It reads the table `installed_migrations`, in which [`dbmigrations`](https://hackage.haskell.org/package/dbmigrations) records applied migrations, and upgrades that table to its own format. |
| [`dag-migrations-conformance`](dag-migrations-conformance) | A test suite that the author of an adapter runs against the adapter's database, and an adapter that keeps its database in memory. |

## Guides

- [Writing Haskell migrations](dag-migrations/docs/writing-haskell-migrations.md)
  shows how a project defines its migrations, chooses their monad, and runs
  them. It also shows how a migration stays correct while the project's
  code changes.
- [Converting from `dbmigrations`](dag-migrations-postgresql-simple/docs/converting-from-dbmigrations.md)
  lists the steps with which an AI coding agent, or a person, converts a
  project's `dbmigrations` YAML files into Haskell values, and moves the
  project's databases to the PostgreSQL adapter.

## Building and testing

The repository is a Nix flake. Its development shell provides GHC,
cabal-install, ormolu, and PostgreSQL:

```sh
nix develop
cabal build all
scripts/with-test-postgres cabal test all
```

`scripts/with-test-postgres` starts a temporary PostgreSQL server, runs the
command that it is given against that server, and stops the server. The
PostgreSQL adapter needs PostgreSQL 9.6 or later. Its test suite needs
PostgreSQL 13 or later, and CI runs it on PostgreSQL 13 and 19.

## License

MIT. See the `LICENSE` file of each package.
