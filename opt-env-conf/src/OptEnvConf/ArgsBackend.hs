{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE TypeFamilies #-}

-- | This module provides an abstraction for command-line argument parsing backends.
--
-- The 'ArgsBackend' type class allows swapping out the built-in argument parser
-- with alternatives like optparse-applicative while keeping environment variable
-- and configuration file parsing unchanged.
module OptEnvConf.ArgsBackend
  ( -- * Type class
    ArgsBackend (..),

    -- * Result type
    ArgsResult (..),
    argsResultToMaybe,
    argsResultIsError,
  )
where

import Data.List.NonEmpty (NonEmpty)
import OptEnvConf.Args (Dashed)
import OptEnvConf.Reader (Reader)

-- | Result of trying to parse command-line arguments for a setting
data ArgsResult a
  = -- | Parsing wasn't attempted (no relevant fields set)
    ArgsNotAttempted
  | -- | Attempted but nothing found (forgivable error)
    ArgsNotFound
  | -- | Successfully parsed a value
    ArgsFound a
  | -- | Parse error (unforgivable error)
    ArgsError String
  deriving (Show, Eq, Functor)

-- | Extract the value from an 'ArgsResult' if it was found
argsResultToMaybe :: ArgsResult a -> Maybe a
argsResultToMaybe (ArgsFound a) = Just a
argsResultToMaybe _ = Nothing

-- | Check if the result is an error
argsResultIsError :: ArgsResult a -> Bool
argsResultIsError (ArgsError _) = True
argsResultIsError _ = False

-- | Type class for command-line argument parsing backends.
--
-- This abstraction allows the same 'Setting' definitions to be parsed
-- using different argument parsing libraries while keeping environment
-- variable and configuration file parsing unchanged.
--
-- The built-in backend wraps the existing 'Args' module functionality.
-- Alternative backends (like optparse-applicative) can be implemented
-- in separate packages.
class ArgsBackend backend where
  -- | The state type maintained during parsing.
  --
  -- For the built-in backend, this is 'Args'.
  -- For optparse-applicative, this might be @[String]@ (remaining args).
  type ArgsState backend

  -- | Initialize backend state from raw command-line arguments.
  initArgsState :: backend -> [String] -> ArgsState backend

  -- | Try to consume a positional argument.
  --
  -- Returns all possible parse results (for non-deterministic parsing).
  -- Each result is a pair of (parsed value or nothing, updated state).
  parseArg ::
    backend ->
    [Reader a] ->
    ArgsState backend ->
    IO [(ArgsResult a, ArgsState backend)]

  -- | Try to consume an option (e.g., @--key value@ or @--key=value@).
  parseOpt ::
    backend ->
    [Dashed] ->
    [Reader a] ->
    ArgsState backend ->
    IO (ArgsResult a, ArgsState backend)

  -- | Try to consume a switch (e.g., @--flag@).
  parseSwitch ::
    backend ->
    [Dashed] ->
    a ->
    ArgsState backend ->
    IO (ArgsResult a, ArgsState backend)

  -- | Check for unconsumed arguments (leftovers).
  --
  -- Returns 'Nothing' if all arguments were consumed,
  -- or 'Just' with the list of leftover arguments.
  recogniseLeftovers ::
    backend ->
    ArgsState backend ->
    Maybe (NonEmpty String)
