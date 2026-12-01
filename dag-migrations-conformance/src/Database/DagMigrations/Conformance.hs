-- | A test suite that every adapter runs against its database, to show that
-- it satisfies the adapter contract of "Database.DagMigrations.Adapter".
-- An adapter's test suite builds a t'Fixture' for its database, and runs
-- 'adapterConformance' on it with hspec.
module Database.DagMigrations.Conformance
  ( Fixture (..),
    adapterConformance,
  )
where

import Data.Text (Text)
import Database.DagMigrations.Adapter (Adapter)
import Test.Hspec (Spec, describe)

-- | The operations that the suite needs from the database under test. @db@
-- is a handle to one database, @tx@ is the adapter's transaction value, and
-- @ae@ is the adapter's error type. The suite names its markers with short
-- lowercase ASCII words, such as @a@.
data Fixture db tx ae = Fixture
  { -- | Creates an empty database, passes it to the action, and removes the
    -- database when the action returns or throws.
    withEmptyDatabase :: forall a. (db -> IO a) -> IO a,
    -- | Opens a session on the database, passes the adapter over it to the
    -- action, and closes the session when the action returns or throws.
    -- The suite uses sessions from separate calls at the same time, on
    -- separate threads, to test the run lock. A session sets no limit on
    -- the wait for the run lock, such as PostgreSQL's @lock_timeout@, that
    -- is shorter than the suite's waits of five seconds.
    withAdapter :: forall a. db -> (Adapter tx ae -> IO a) -> IO a,
    -- | Creates the marker with this name inside the transaction. For an
    -- SQL database, a marker is a table. When the marker exists, the call
    -- throws the exception of the adapter's database library.
    createMarker :: tx -> Text -> IO (),
    -- | Drops the marker with this name inside the transaction. When the
    -- marker does not exist, the call throws the exception of the
    -- adapter's database library.
    dropMarker :: tx -> Text -> IO (),
    -- | Returns whether the database holds the marker with this name in
    -- committed state, as another session sees it.
    markerExists :: db -> Text -> IO Bool,
    -- | Throws the exception of the adapter's database library inside the
    -- transaction, as the library does when the database rejects a
    -- statement.
    failInLibrary :: tx -> IO (),
    -- | Commits a @dbmigrations@ tracking table that holds these rows, in a
    -- database that has no tracking table. 'Nothing' means that the
    -- adapter does not recognize that table, and the suite skips its
    -- version 0 cases.
    seedVersion0 :: Maybe (db -> [Text] -> IO ())
  }

-- | The specification that every adapter must pass. It has no cases yet.
adapterConformance :: Fixture db tx ae -> Spec
adapterConformance _ = describe "adapter conformance" (pure ())
