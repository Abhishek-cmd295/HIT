
{-# LANGUAGE OverloadedStrings #-}

module HIT.DB.Init
  ( openDb,
    initDb,
  )
where

import Data.ByteString.Char8 qualified as BS
import Data.Maybe (fromMaybe)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Database.PostgreSQL.Simple qualified as PG
import System.Environment (lookupEnv)

-- | Execute a SQL statement.
executeSql :: PG.Connection -> Text -> IO ()
executeSql conn sql =
  do
    _ <- PG.execute_ conn (fromString (T.unpack sql))
    pure ()

-- | Open a PostgreSQL database connection.
-- Uses DATABASE_URL environment variable, or defaults to local connection.
openDb :: IO PG.Connection
openDb = do
  mDatabaseUrl <- lookupEnv "DATABASE_URL"
  let connStr =
        fromMaybe
          "host=localhost port=5433 dbname=hit user=hit password=hit"
          mDatabaseUrl
  putStrLn "Connecting to PostgreSQL database..."
  PG.connectPostgreSQL (BS.pack connStr)

-- | Initialize PostgreSQL database schema.
initDb :: PG.Connection -> IO ()
initDb conn = do
  putStrLn "Initializing PostgreSQL database schema..."

  -- Enable UUID extension.
  executeSql conn $
    T.unlines
      [ "CREATE EXTENSION IF NOT EXISTS \"uuid-ossp\";"
      ]

  -- Create enum type for interval values.
  executeSql conn $
    T.unlines
      [ "DO $$",
        "BEGIN",
        "  IF NOT EXISTS (SELECT 1 FROM pg_type WHERE typname = 'interval_kind') THEN",
        "    CREATE TYPE interval_kind AS ENUM ('daily', 'weekly');",
        "  END IF;",
        "END;",
        "$$;"
      ]

  -- Create users table.
  executeSql conn $
    T.unlines
      [ "CREATE TABLE IF NOT EXISTS users (",
        "  id TEXT PRIMARY KEY,",
        "  email TEXT UNIQUE NOT NULL,",
        "  password_hash TEXT NOT NULL,",
        "  api_token TEXT UNIQUE NOT NULL,",
        "  created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  modified_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  CHECK (modified_at >= created_at)",
        ");"
      ]

  -- Create goals table.
  executeSql conn $
    T.unlines
      [ "CREATE TABLE IF NOT EXISTS goals (",
        "  id UUID PRIMARY KEY,",
        "  \"user\" TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,",
        "  name TEXT NOT NULL,",
        "  description TEXT NOT NULL,",
        "  number INTEGER NOT NULL,",
        "  color TEXT NOT NULL,",
        "  start_date DATE NOT NULL,",
        "  end_date DATE,",
        "  created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  modified_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  CHECK (end_date IS NULL OR end_date > start_date),",
        "  CHECK (length(trim(description)) > 0),",
        "  CHECK (modified_at >= created_at),",
        "  UNIQUE (\"user\", number)",
        ");"
      ]

  -- Create unified habits table.
  executeSql conn $
    T.unlines
      [ "CREATE TABLE IF NOT EXISTS habits (",
        "  id UUID PRIMARY KEY,",
        "  \"user\" TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,",
        "  name TEXT NOT NULL,",
        "  description TEXT,",
        "  interval TEXT NOT NULL,",
        "  sort JSON NOT NULL,",
        "  rate JSON NOT NULL,",
        "  deadline JSON NOT NULL,",
        "  created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  modified_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  CHECK (modified_at >= created_at)",
        ");"
      ]

  -- Create goal_habits mapping table.
  executeSql conn $
    T.unlines
      [ "CREATE TABLE IF NOT EXISTS goal_habits (",
        "  habit_id UUID NOT NULL REFERENCES habits(id) ON DELETE CASCADE,",
        "  goal_id UUID NOT NULL REFERENCES goals(id) ON DELETE CASCADE,",
        "  PRIMARY KEY (habit_id, goal_id)",
        ");"
      ]

  -- Create unified intentions table.
  executeSql conn $
    T.unlines
      [ "CREATE TABLE IF NOT EXISTS intentions (",
        "  id UUID PRIMARY KEY,",
        "  \"user\" TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,",
        "  name TEXT NOT NULL,",
        "  description TEXT,",
        "  interval TEXT NOT NULL,",
        "  rate JSON NOT NULL,",
        "  deadline JSON NOT NULL,",
        "  created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  modified_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  CHECK (modified_at >= created_at)",
        ");"
      ]

  -- Create goal_intentions mapping table.
  executeSql conn $
    T.unlines
      [ "CREATE TABLE IF NOT EXISTS goal_intentions (",
        "  intention_id UUID NOT NULL REFERENCES intentions(id) ON DELETE CASCADE,",
        "  goal_id UUID NOT NULL REFERENCES goals(id) ON DELETE CASCADE,",
        "  PRIMARY KEY (intention_id, goal_id)",
        ");"
      ]

  -- Create habit_logs table.
  -- The composite foreign key is added below.
  executeSql conn $
    T.unlines
      [ "CREATE TABLE IF NOT EXISTS habit_logs (",
        "  id UUID PRIMARY KEY DEFAULT gen_random_uuid(),",
        "  user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,",
        "  habit_id UUID NOT NULL,",
        "  completed_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  status TEXT NOT NULL DEFAULT 'completed',",
        "    CHECK (status IN ('completed', 'pending', 'skipped')),",
        "  notes TEXT,",
        "  created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  modified_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP",
        ");"
      ]

  -- Create notifications table.
  -- The composite foreign key is added below.
  executeSql conn $
    T.unlines
      [ "CREATE TABLE IF NOT EXISTS notifications (",
        "  id UUID PRIMARY KEY DEFAULT gen_random_uuid(),",
        "  user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,",
        "  habit_id UUID,",
        "  title TEXT NOT NULL CHECK (length(trim(title)) > 0),",
        "  message TEXT NOT NULL CHECK (length(trim(message)) > 0),",
        "  scheduled_at TIMESTAMP WITH TIME ZONE NOT NULL,",
        "  sent_at TIMESTAMP WITH TIME ZONE,",
        "  status TEXT NOT NULL DEFAULT 'pending',",
        "    CHECK (status IN ('pending', 'sent', 'failed', 'cancelled')),",
        "  created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  modified_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP,",
        "  CHECK (sent_at IS NULL OR sent_at >= created_at),",
        "  CHECK (modified_at >= created_at)",
        ");"
      ]

  -- Add modified_at to existing habit_logs tables.
  executeSql conn $
    "ALTER TABLE habit_logs \
    \ADD COLUMN IF NOT EXISTS modified_at TIMESTAMP WITH TIME ZONE \
    \NOT NULL DEFAULT CURRENT_TIMESTAMP;"

  -- Remove legacy single-column habit foreign keys, if present.
  -- The composite foreign keys below replace them.
  executeSql conn $
    "ALTER TABLE habit_logs \
    \DROP CONSTRAINT IF EXISTS habit_logs_habit_id_fkey;"

  executeSql conn $
    "ALTER TABLE notifications \
    \DROP CONSTRAINT IF EXISTS notifications_habit_id_fkey;"

  -- Ensure habits has a unique key for the composite foreign keys.
  executeSql conn $
    T.unlines
      [ "DO $$",
        "BEGIN",
        "  IF NOT EXISTS (",
        "    SELECT 1 FROM pg_constraint",
        "    WHERE conname = 'habits_user_id_id_key'",
        "      AND conrelid = 'habits'::regclass",
        "  ) THEN",
        "    ALTER TABLE habits",
        "      ADD CONSTRAINT habits_user_id_id_key UNIQUE (\"user\", id);",
        "  END IF;",
        "END;",
        "$$;"
      ]

  -- Add the composite foreign key to habit_logs.
  -- This ensures the log's user owns the referenced habit.
  executeSql conn $
    T.unlines
      [ "DO $$",
        "BEGIN",
        "  IF NOT EXISTS (",
        "    SELECT 1 FROM pg_constraint",
        "    WHERE conname = 'habit_logs_user_habit_fkey'",
        "      AND conrelid = 'habit_logs'::regclass",
        "  ) THEN",
        "    ALTER TABLE habit_logs",
        "      ADD CONSTRAINT habit_logs_user_habit_fkey",
        "      FOREIGN KEY (user_id, habit_id)",
        "      REFERENCES habits (\"user\", id)",
        "      ON DELETE CASCADE;",
        "  END IF;",
        "END;",
        "$$;"
      ]

  -- Add the composite foreign key to notifications.
  -- Only habit_id is set to NULL when a habit is deleted.
  executeSql conn $
    T.unlines
      [ "DO $$",
        "BEGIN",
        "  IF NOT EXISTS (",
        "    SELECT 1 FROM pg_constraint",
        "    WHERE conname = 'notifications_user_habit_fkey'",
        "      AND conrelid = 'notifications'::regclass",
        "  ) THEN",
        "    ALTER TABLE notifications",
        "      ADD CONSTRAINT notifications_user_habit_fkey",
        "      FOREIGN KEY (user_id, habit_id)",
        "      REFERENCES habits (\"user\", id)",
        "      ON DELETE SET NULL (habit_id);",
        "  END IF;",
        "END;",
        "$$;"
      ]

  -- Add interval CHECK constraints.
  executeSql conn $
    T.unlines
      [ "DO $$",
        "BEGIN",
        "  IF NOT EXISTS (",
        "    SELECT 1 FROM pg_constraint",
        "    WHERE conname = 'habits_interval_check'",
        "      AND conrelid = 'habits'::regclass",
        "  ) THEN",
        "    ALTER TABLE habits",
        "      ADD CONSTRAINT habits_interval_check",
        "      CHECK (interval IN ('daily', 'weekly'));",
        "  END IF;",
        "",
        "  IF NOT EXISTS (",
        "    SELECT 1 FROM pg_constraint",
        "    WHERE conname = 'intentions_interval_check'",
        "      AND conrelid = 'intentions'::regclass",
        "  ) THEN",
        "    ALTER TABLE intentions",
        "      ADD CONSTRAINT intentions_interval_check",
        "      CHECK (interval IN ('daily', 'weekly'));",
        "  END IF;",
        "END;",
        "$$;"
      ]

  -- Add the modified_at check to habit_logs.
  executeSql conn $
    T.unlines
      [ "DO $$",
        "BEGIN",
        "  IF NOT EXISTS (",
        "    SELECT 1 FROM pg_constraint",
        "    WHERE conname = 'habit_logs_modified_at_check'",
        "      AND conrelid = 'habit_logs'::regclass",
        "  ) THEN",
        "    ALTER TABLE habit_logs",
        "      ADD CONSTRAINT habit_logs_modified_at_check",
        "      CHECK (modified_at >= created_at);",
        "  END IF;",
        "END;",
        "$$;"
      ]

  -- Create or replace the timestamp trigger function.
  executeSql conn $
    T.unlines
      [ "CREATE OR REPLACE FUNCTION update_modified_at()",
        "RETURNS TRIGGER AS $$",
        "BEGIN",
        "  NEW.modified_at = CURRENT_TIMESTAMP;",
        "  RETURN NEW;",
        "END;",
        "$$ LANGUAGE plpgsql;"
      ]

  -- Recreate the six modified_at triggers.
  let triggerTables :: [Text]
      triggerTables =
        [ "users",
          "goals",
          "habits",
          "intentions",
          "habit_logs",
          "notifications"
        ]

  mapM_
    ( \tableName -> do
        executeSql conn $
          "DROP TRIGGER IF EXISTS "
            <> tableName
            <> "_modified_at_trigger ON "
            <> tableName
            <> ";"
        executeSql conn $
          "CREATE TRIGGER "
            <> tableName
            <> "_modified_at_trigger BEFORE UPDATE ON "
            <> tableName
            <> " FOR EACH ROW EXECUTE FUNCTION update_modified_at();"
    )
    triggerTables

  -- Indexes for goal mapping lookups.
  executeSql conn $
    "CREATE INDEX IF NOT EXISTS idx_goal_habits_goal_id \
    \ON goal_habits (goal_id);"

  executeSql conn $
    "CREATE INDEX IF NOT EXISTS idx_goal_intentions_goal_id \
    \ON goal_intentions (goal_id);"

  -- Indexes for efficient habit history retrieval.
  executeSql conn $
    "CREATE INDEX IF NOT EXISTS idx_habit_logs_user_completed_at \
    \ON habit_logs (user_id, completed_at DESC);"

  executeSql conn $
    "CREATE INDEX IF NOT EXISTS idx_habit_logs_habit_completed_at \
    \ON habit_logs (habit_id, completed_at DESC);"

  -- Indexes for habit and intention filtering.
  executeSql conn $
    "CREATE INDEX IF NOT EXISTS idx_habits_user_interval \
    \ON habits (\"user\", interval);"

  executeSql conn $
    "CREATE INDEX IF NOT EXISTS idx_intentions_user_interval \
    \ON intentions (\"user\", interval);"

  -- Indexes for scheduled notification retrieval.
  executeSql conn $
    "CREATE INDEX IF NOT EXISTS idx_notifications_user_scheduled_at \
    \ON notifications (user_id, scheduled_at);"

  executeSql conn $
    "CREATE INDEX IF NOT EXISTS idx_notifications_pending_scheduled_at \
    \ON notifications (scheduled_at) WHERE status = 'pending';"

  putStrLn "Database schema initialized successfully"
