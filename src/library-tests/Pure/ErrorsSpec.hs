module Pure.ErrorsSpec (spec) where

import Data.HashSet qualified as HashSet
import Hasql.Errors qualified as Errors
import Prelude
import Test.Hspec

spec :: Spec
spec = do
  describe "AcquireError" do
    describe "toMessage" do
      it "renders ConnectionAcquireError" do
        (Errors.toMessage (Errors.ConnectionAcquireError "timeout"))
          `shouldBe` "Failed to establish a connection to the database"

      it "renders ConnectionPasswordRequiredAcquireError" do
        (Errors.toMessage (Errors.ConnectionPasswordRequiredAcquireError "no password supplied"))
          `shouldBe` "The server demanded a password and none was available"

      it "renders VersionTooOldAcquireError" do
        (Errors.toMessage (Errors.VersionTooOldAcquireError 8 0 0))
          `shouldBe` "Server version is too old"

      it "renders InitializationConnectionLossAcquireError" do
        (Errors.toMessage (Errors.InitializationConnectionLossAcquireError "server closed the connection"))
          `shouldBe` "Connection lost while initializing the session"

      it "renders InitializationServerErrorAcquireError with the wrapped message" do
        (Errors.toMessage (Errors.InitializationServerErrorAcquireError (Errors.ServerError "42501" "permission denied" Nothing Nothing Nothing)))
          `shouldBe` "Server error"

    describe "toDetails" do
      it "includes reason for ConnectionAcquireError" do
        (Errors.toDetails (Errors.ConnectionAcquireError "connection timeout"))
          `shouldBe` [("reason", "connection timeout")]

      it "includes reason for ConnectionPasswordRequiredAcquireError" do
        (Errors.toDetails (Errors.ConnectionPasswordRequiredAcquireError "no password supplied"))
          `shouldBe` [("reason", "no password supplied")]

      it "includes the version for VersionTooOldAcquireError" do
        (Errors.toDetails (Errors.VersionTooOldAcquireError 8 1 5))
          `shouldBe` [("version", "8.1.5"), ("minimumVersion", "9.0.0")]

      it "includes reason for InitializationConnectionLossAcquireError" do
        (Errors.toDetails (Errors.InitializationConnectionLossAcquireError "server closed the connection"))
          `shouldBe` [("reason", "server closed the connection")]

      it "includes the wrapped server error's details for InitializationServerErrorAcquireError" do
        (Errors.toDetails (Errors.InitializationServerErrorAcquireError (Errors.ServerError "42501" "permission denied" Nothing Nothing Nothing)))
          `shouldBe` [("code", "42501"), ("message", "permission denied")]

    describe "toSqlState" do
      it "is Nothing for ConnectionAcquireError" do
        (Errors.toSqlState (Errors.ConnectionAcquireError "timeout"))
          `shouldBe` Nothing

      it "is Nothing for InitializationConnectionLossAcquireError" do
        (Errors.toSqlState (Errors.InitializationConnectionLossAcquireError "connection lost"))
          `shouldBe` Nothing

      it "digs the code out of InitializationServerErrorAcquireError" do
        (Errors.toSqlState (Errors.InitializationServerErrorAcquireError (Errors.ServerError "42501" "permission denied" Nothing Nothing Nothing)))
          `shouldBe` Just "42501"

    describe "toDetailedText" do
      it "renders ConnectionAcquireError with details" do
        (Errors.toDetailedText (Errors.ConnectionAcquireError "connection refused"))
          `shouldBe` "Failed to establish a connection to the database\n\
                     \  reason: connection refused"

  describe "ServerError" do
    describe "toMessage" do
      it "renders ServerError" do
        (Errors.toMessage (Errors.ServerError "42P01" "relation does not exist" Nothing Nothing Nothing))
          `shouldBe` "Server error"

    describe "toDetails" do
      it "includes all fields when provided" do
        (Errors.toDetails (Errors.ServerError "42P01" "relation \"users\" does not exist" (Just "The relation users does not exist.") (Just "Check your table name.") (Just 15)))
          `shouldBe` [ ("code", "42P01"),
                       ("message", "relation \"users\" does not exist"),
                       ("detail", "The relation users does not exist."),
                       ("hint", "Check your table name."),
                       ("position", "15")
                     ]

      it "excludes optional fields when not provided" do
        (Errors.toDetails (Errors.ServerError "42601" "syntax error" Nothing Nothing Nothing))
          `shouldBe` [ ("code", "42601"),
                       ("message", "syntax error")
                     ]

    describe "toSqlState" do
      it "is the code the server reported" do
        (Errors.toSqlState (Errors.ServerError "23505" "duplicate key value violates unique constraint" Nothing Nothing Nothing))
          `shouldBe` Just "23505"

    describe "toDetailedText" do
      it "renders ServerError with all details" do
        (Errors.toDetailedText (Errors.ServerError "42P01" "relation \"users\" does not exist" (Just "The relation users does not exist.") (Just "Check your table name.") (Just 15)))
          `shouldBe` "Server error\n\
                     \  code: 42P01\n\
                     \  message: relation \"users\" does not exist\n\
                     \  detail: The relation users does not exist.\n\
                     \  hint: Check your table name.\n\
                     \  position: 15"

  describe "CellError" do
    describe "toMessage" do
      it "renders UnexpectedNullCellError" do
        (Errors.toMessage Errors.UnexpectedNullCellError)
          `shouldBe` "Unexpected null value"

      it "renders DeserializationCellError" do
        (Errors.toMessage (Errors.DeserializationCellError "invalid integer format"))
          `shouldBe` "Failed to deserialize cell"

    describe "toDetails" do
      it "includes no details for UnexpectedNullCellError" do
        (Errors.toDetails Errors.UnexpectedNullCellError)
          `shouldBe` []

      it "includes reason for DeserializationCellError" do
        (Errors.toDetails (Errors.DeserializationCellError "expected integer, got text"))
          `shouldBe` [("reason", "expected integer, got text")]

    describe "toDetailedText" do
      it "renders DeserializationCellError with details" do
        (Errors.toDetailedText (Errors.DeserializationCellError "invalid timestamp format"))
          `shouldBe` "Failed to deserialize cell\n\
                     \  reason: invalid timestamp format"

  describe "RowError" do
    describe "toMessage" do
      it "renders CellRowError with nested message" do
        (Errors.toMessage (Errors.CellRowError 2 23 Errors.UnexpectedNullCellError))
          `shouldBe` "Unexpected null value"

      it "renders RefinementRowError" do
        (Errors.toMessage (Errors.RefinementRowError "age must be positive"))
          `shouldBe` "Refinement error"

    describe "toDetails" do
      it "includes column index, oid, and nested cell error details" do
        (Errors.toDetails (Errors.CellRowError 3 1043 (Errors.DeserializationCellError "invalid format")))
          `shouldBe` [ ("columnIndex", "3"),
                       ("oid", "1043"),
                       ("reason", "invalid format")
                     ]

    describe "toDetailedText" do
      it "renders CellRowError with all details" do
        (Errors.toDetailedText (Errors.CellRowError 2 1043 (Errors.DeserializationCellError "invalid text encoding")))
          `shouldBe` "Failed to deserialize cell\n  columnIndex: 2\n  oid: 1043\n  reason: invalid text encoding"

  describe "StatementError" do
    describe "toMessage" do
      it "renders ServerStatementError with nested message" do
        (Errors.toMessage (Errors.ServerStatementError (Errors.ServerError "42P01" "relation does not exist" Nothing Nothing Nothing)))
          `shouldBe` "Server error"

      it "renders UnexpectedRowCountStatementError" do
        (Errors.toMessage (Errors.UnexpectedRowCountStatementError 1 1 0))
          `shouldBe` "Unexpected number of rows"

      it "renders UnexpectedColumnTypeStatementError" do
        (Errors.toMessage (Errors.UnexpectedColumnTypeStatementError 1 23 1043))
          `shouldBe` "Unexpected column type"

    describe "toDetails" do
      it "includes expected and actual for UnexpectedRowCountStatementError" do
        (Errors.toDetails (Errors.UnexpectedRowCountStatementError 1 1 5))
          `shouldBe` [("expectedMin", "1"), ("expectedMax", "1"), ("actual", "5")]

      it "includes column index and oids for UnexpectedColumnTypeStatementError" do
        (Errors.toDetails (Errors.UnexpectedColumnTypeStatementError 2 23 1043))
          `shouldBe` [("columnIndex", "2"), ("expectedOid", "23"), ("actualOid", "1043")]

    describe "toSqlState" do
      it "digs the code out of ServerStatementError" do
        (Errors.toSqlState (Errors.ServerStatementError (Errors.ServerError "23505" "duplicate key" Nothing Nothing Nothing)))
          `shouldBe` Just "23505"

      it "is Nothing for a decoding failure" do
        (Errors.toSqlState (Errors.RowStatementError 3 (Errors.CellRowError 1 23 Errors.UnexpectedNullCellError)))
          `shouldBe` Nothing

      it "is Nothing for a row count mismatch" do
        (Errors.toSqlState (Errors.UnexpectedRowCountStatementError 1 1 0))
          `shouldBe` Nothing

    describe "toDetailedText" do
      it "renders UnexpectedRowCountStatementError with details" do
        (Errors.toDetailedText (Errors.UnexpectedRowCountStatementError 1 1 0))
          `shouldBe` "Unexpected number of rows\n  expectedMin: 1\n  expectedMax: 1\n  actual: 0"

      it "renders RowStatementError with nested details" do
        (Errors.toDetailedText (Errors.RowStatementError 3 (Errors.CellRowError 1 23 Errors.UnexpectedNullCellError)))
          `shouldBe` "Unexpected null value\n  rowIndex: 3\n  columnIndex: 1\n  oid: 23"

  describe "SessionError" do
    describe "toMessage" do
      it "renders StatementSessionError with nested message" do
        (Errors.toMessage (Errors.StatementSessionError 1 0 "SELECT 1" [] True (Errors.UnexpectedRowCountStatementError 1 1 0)))
          `shouldBe` "Unexpected number of rows"

      it "renders MissingTypesSessionError" do
        (Errors.toMessage (Errors.MissingTypesSessionError (HashSet.fromList [(Just "public", "custom_type"), (Nothing, "enum_type")])))
          `shouldBe` "Types not found in database"

    describe "toDetails" do
      it "includes statement context and nested error details" do
        (Errors.toDetails (Errors.StatementSessionError 3 1 "SELECT * FROM users WHERE id = $1" ["42"] True (Errors.ServerStatementError (Errors.ServerError "42P01" "relation does not exist" Nothing Nothing Nothing))))
          `shouldBe` [ ("totalStatements", "3"),
                       ("statementIndex", "1"),
                       ("sql", "SELECT * FROM users WHERE id = $1"),
                       ("parameters", "42"),
                       ("prepared", "true"),
                       ("code", "42P01"),
                       ("message", "relation does not exist")
                     ]

      it "includes multiple parameters" do
        (Errors.toDetails (Errors.StatementSessionError 1 0 "INSERT INTO users (name, age) VALUES ($1, $2)" ["Alice", "30"] False (Errors.UnexpectedRowCountStatementError 1 1 0)))
          `shouldBe` [ ("totalStatements", "1"),
                       ("statementIndex", "0"),
                       ("sql", "INSERT INTO users (name, age) VALUES ($1, $2)"),
                       ("parameters", "Alice, 30"),
                       ("prepared", "false"),
                       ("expectedMin", "1"),
                       ("expectedMax", "1"),
                       ("actual", "0")
                     ]

    describe "toSqlState" do
      it "digs the code out of StatementSessionError" do
        (Errors.toSqlState (Errors.StatementSessionError 1 0 "INSERT INTO users (email) VALUES ($1)" ["a@b.c"] True (Errors.ServerStatementError (Errors.ServerError "23505" "duplicate key" Nothing Nothing Nothing))))
          `shouldBe` Just "23505"

      it "digs the code out of ScriptSessionError" do
        (Errors.toSqlState (Errors.ScriptSessionError "DROP TABLE users" (Errors.ServerError "42P01" "relation does not exist" Nothing Nothing Nothing)))
          `shouldBe` Just "42P01"

      it "is Nothing for StatementSessionError wrapping a non-server error" do
        (Errors.toSqlState (Errors.StatementSessionError 1 0 "SELECT 1" [] True (Errors.UnexpectedRowCountStatementError 1 1 0)))
          `shouldBe` Nothing

      it "is Nothing for MissingTypesSessionError" do
        (Errors.toSqlState (Errors.MissingTypesSessionError (HashSet.fromList [(Just "public", "custom_type")])))
          `shouldBe` Nothing

    describe "toDetailedText" do
      it "renders StatementSessionError with all context" do
        (Errors.toDetailedText (Errors.StatementSessionError 1 0 "SELECT * FROM users" [] True (Errors.UnexpectedRowCountStatementError 1 1 10)))
          `shouldBe` "Unexpected number of rows\n\
                     \  totalStatements: 1\n\
                     \  statementIndex: 0\n\
                     \  sql: SELECT * FROM users\n\
                     \  parameters:\n\
                     \  prepared: true\n\
                     \  expectedMin: 1\n\
                     \  expectedMax: 1\n\
                     \  actual: 10"

  describe "ConnectionError" do
    describe "toMessage" do
      it "renders LocalConnectionError" do
        (Errors.toMessage (Errors.LocalConnectionError "connection lost"))
          `shouldBe` "Connection error"

      it "renders ServerConnectionError with the wrapped message" do
        (Errors.toMessage (Errors.ServerConnectionError (Errors.ServerError "57P01" "terminating connection due to administrator command" Nothing Nothing Nothing)))
          `shouldBe` "Server error"

    describe "toDetails" do
      it "includes reason for LocalConnectionError" do
        (Errors.toDetails (Errors.LocalConnectionError "connection lost"))
          `shouldBe` [("reason", "connection lost")]

      it "includes the wrapped server error's details for ServerConnectionError" do
        (Errors.toDetails (Errors.ServerConnectionError (Errors.ServerError "57P01" "terminating connection due to administrator command" Nothing Nothing Nothing)))
          `shouldBe` [("code", "57P01"), ("message", "terminating connection due to administrator command")]

    describe "toSqlState" do
      it "is Nothing for LocalConnectionError" do
        (Errors.toSqlState (Errors.LocalConnectionError "connection lost"))
          `shouldBe` Nothing

      it "delegates to the wrapped server error for ServerConnectionError" do
        (Errors.toSqlState (Errors.ServerConnectionError (Errors.ServerError "57P01" "terminating connection due to administrator command" Nothing Nothing Nothing)))
          `shouldBe` Just "57P01"

    describe "toDetailedText" do
      it "renders LocalConnectionError with details" do
        (Errors.toDetailedText (Errors.LocalConnectionError "connection lost"))
          `shouldBe` "Connection error\n\
                     \  reason: connection lost"

      it "renders ServerConnectionError without duplicating the wrapped message" do
        (Errors.toDetailedText (Errors.ServerConnectionError (Errors.ServerError "57P01" "terminating connection due to administrator command" Nothing Nothing Nothing)))
          `shouldBe` "Server error\n\
                     \  code: 57P01\n\
                     \  message: terminating connection due to administrator command"

  describe "UseError" do
    describe "toMessage" do
      it "renders SessionUseError with the wrapped message" do
        (Errors.toMessage (Errors.SessionUseError (Errors.StatementSessionError 1 0 "SELECT 1" [] True (Errors.UnexpectedRowCountStatementError 1 1 0))))
          `shouldBe` "Unexpected number of rows"

      it "renders ConnectionUseError with the local payload's message" do
        (Errors.toMessage (Errors.ConnectionUseError (Errors.LocalConnectionError "connection lost")))
          `shouldBe` "Connection error"

      it "renders ConnectionUseError with the server payload's message" do
        (Errors.toMessage (Errors.ConnectionUseError (Errors.ServerConnectionError (Errors.ServerError "57P01" "terminating connection due to administrator command" Nothing Nothing Nothing))))
          `shouldBe` "Server error"

    describe "toDetails" do
      it "includes reason for a locally observed ConnectionUseError" do
        (Errors.toDetails (Errors.ConnectionUseError (Errors.LocalConnectionError "connection lost")))
          `shouldBe` [("reason", "connection lost")]

      it "includes the server diagnostic for a server-announced ConnectionUseError" do
        (Errors.toDetails (Errors.ConnectionUseError (Errors.ServerConnectionError (Errors.ServerError "57P01" "terminating connection due to administrator command" Nothing Nothing Nothing))))
          `shouldBe` [("code", "57P01"), ("message", "terminating connection due to administrator command")]

    describe "toSqlState" do
      it "digs the code out of a wrapped SessionUseError" do
        (Errors.toSqlState (Errors.SessionUseError (Errors.ScriptSessionError "DROP TABLE users" (Errors.ServerError "42P01" "relation does not exist" Nothing Nothing Nothing))))
          `shouldBe` Just "42P01"

      it "is Nothing for a locally observed ConnectionUseError" do
        (Errors.toSqlState (Errors.ConnectionUseError (Errors.LocalConnectionError "connection lost")))
          `shouldBe` Nothing

      it "digs the code out of a server-announced ConnectionUseError" do
        (Errors.toSqlState (Errors.ConnectionUseError (Errors.ServerConnectionError (Errors.ServerError "57P01" "terminating connection due to administrator command" Nothing Nothing Nothing))))
          `shouldBe` Just "57P01"

  describe "toDetailedText with multiline values" do
    it "indents multiline detail values correctly" do
      (Errors.toDetailedText (Errors.ServerError "42601" "syntax error" (Just "Line 1: syntax error\nLine 2: near unexpected token\nLine 3: suggestion here") Nothing Nothing))
        `shouldBe` "Server error\n\
                   \  code: 42601\n\
                   \  message: syntax error\n\
                   \  detail:\n\
                   \    Line 1: syntax error\n\
                   \    Line 2: near unexpected token\n\
                   \    Line 3: suggestion here"

    it "indents multiline hint values correctly" do
      (Errors.toDetailedText (Errors.ServerError "42P01" "relation not found" Nothing (Just "Perhaps you meant:\n  users\n  user_accounts\n  user_profiles") Nothing))
        `shouldBe` "Server error\n\
                   \  code: 42P01\n\
                   \  message: relation not found\n\
                   \  hint:\n\
                   \    Perhaps you meant:\n\
                   \      users\n\
                   \      user_accounts\n\
                   \      user_profiles"

    it "handles multiline SQL in StatementSessionError" do
      (Errors.toDetailedText (Errors.StatementSessionError 1 0 "SELECT *\nFROM users\nWHERE id = $1" ["1"] False (Errors.UnexpectedRowCountStatementError 1 1 0)))
        `shouldBe` "Unexpected number of rows\n\
                   \  totalStatements: 1\n\
                   \  statementIndex: 0\n\
                   \  sql:\n\
                   \    SELECT *\n\
                   \    FROM users\n\
                   \    WHERE id = $1\n\
                   \  parameters: 1\n\
                   \  prepared: false\n\
                   \  expectedMin: 1\n\
                   \  expectedMax: 1\n\
                   \  actual: 0"
