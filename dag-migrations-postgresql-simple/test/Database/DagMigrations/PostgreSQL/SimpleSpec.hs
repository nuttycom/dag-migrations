-- | The tests of what is specific to the PostgreSQL adapter, and the
-- 'Fixture' that runs the conformance suite against it.
module Database.DagMigrations.PostgreSQL.SimpleSpec
  ( postgresFixture,
    spec,
  )
where

import Control.Monad (void)
import Data.Text (Text)
import Database.DagMigrations.Conformance (Fixture (..))
import Database.DagMigrations.PostgreSQL.Simple
import Database.DagMigrations.PostgreSQL.TestDatabase
import Database.PostgreSQL.Simple (Connection, Only (..), execute, executeMany, execute_, query)
import Database.PostgreSQL.Simple.Types (Identifier (..))
import Test.Hspec

-- | The 'Fixture' over databases on the test server, with the default
-- settings. A marker is a table.
postgresFixture :: TestServer -> Fixture TestDatabase Transaction PgError
postgresFixture server =
  Fixture
    { withEmptyDatabase = withTestDatabase server,
      withAdapter = \database use -> withConnection database (use . postgresAdapter defaultAdapterSettings),
      createMarker = \tx name ->
        void (execute (transactionConnection tx) "CREATE TABLE ? ()" (Only (Identifier name))),
      dropMarker = \tx name ->
        void (execute (transactionConnection tx) "DROP TABLE ?" (Only (Identifier name))),
      markerExists = \database name -> withConnection database (`tableExists` name),
      failInLibrary = \tx -> executeSqlIn tx "SELECT 1 / 0",
      seedVersion0 = Just $ \database identifiers ->
        withConnection database (\connection -> seedVersion0Table connection (map Just identifiers))
    }

-- | The cases that are specific to PostgreSQL. It has none yet.
spec :: TestServer -> Spec
spec _ = describe "the PostgreSQL adapter" (pure ())

-- | Creates the table of @dbmigrations@, with these rows.
seedVersion0Table :: Connection -> [Maybe Text] -> IO ()
seedVersion0Table connection identifiers = do
  _ <- execute_ connection "CREATE TABLE installed_migrations (migration_id text)"
  void (executeMany connection "INSERT INTO installed_migrations (migration_id) VALUES (?)" (map Only identifiers))

-- | Returns whether a table with this name exists on the search path.
tableExists :: Connection -> Text -> IO Bool
tableExists connection table =
  (== [Only True]) <$> query connection "SELECT to_regclass(quote_ident(?)) IS NOT NULL" (Only table)
