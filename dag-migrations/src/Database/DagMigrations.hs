-- | Database migrations that form a directed acyclic graph, and that run
-- in a monad that each project chooses.
--
-- A project registers its migrations, validates them with 'validate',
-- and runs them with 'migrate', through a t'Migrator' that holds an adapter
-- for its database and an interpreter for its monad.
module Database.DagMigrations
  ( -- * Migrations
    Migration (..),
    hoistMigration,
    Interpreter (..),
    IdentifierCodec (..),
    textIdentifiers,
    Fingerprint (..),

    -- * Validation
    MigrationGraph,
    validate,
    registeredIdentifiers,
    linearOrder,

    -- * Planning
    Target (..),
    PlanOptions (..),
    defaultPlanOptions,
    Step (..),
    Plan (..),
    planIdentifiers,
    plan,
    checkFingerprints,
    status,

    -- * Running
    Adapter,
    Migrator (..),
    RunSettings (..),
    defaultRunSettings,
    FingerprintPolicy (..),
    migrate,
    Inspection (..),
    appliedSet,
    inspect,
    acceptFingerprints,

    -- * Progress
    Progress (..),
    ProgressEvent (..),
    TrackingVersion (..),
    silentProgress,

    -- * Errors
    ValidationError (..),
    PlanError (..),
    FingerprintMismatch (..),
    AcceptError (..),
    Direction (..),
    RunError (..),
  )
where

import Database.DagMigrations.Adapter (Adapter)
import Database.DagMigrations.Error
import Database.DagMigrations.Graph
import Database.DagMigrations.Migration
import Database.DagMigrations.Plan
import Database.DagMigrations.Progress
import Database.DagMigrations.Run
