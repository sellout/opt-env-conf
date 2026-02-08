{-# LANGUAGE TypeFamilies #-}

-- | Built-in argument parsing backend.
--
-- This module wraps the existing 'Args' module functionality as an
-- 'ArgsBackend' instance, providing backwards compatibility.
module OptEnvConf.ArgsBackend.Builtin
  ( BuiltinArgsBackend (..),
    defaultBuiltinBackend,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import OptEnvConf.Args (Args)
import qualified OptEnvConf.Args as Args
import OptEnvConf.ArgsBackend
import OptEnvConf.Reader (Reader, runReader)

-- | The built-in argument parsing backend.
--
-- This wraps the existing 'Args' module functionality.
data BuiltinArgsBackend = BuiltinArgsBackend
  deriving (Show, Eq)

-- | The default built-in backend instance.
defaultBuiltinBackend :: BuiltinArgsBackend
defaultBuiltinBackend = BuiltinArgsBackend

instance ArgsBackend BuiltinArgsBackend where
  type ArgsState BuiltinArgsBackend = Args

  initArgsState _ = Args.parseArgs

  parseArg _ readers args = pure $ case NE.nonEmpty readers of
    Nothing -> [(ArgsNotAttempted, args)]
    Just rs ->
      let consumePossibilities = Args.consumeArgument args
       in if null consumePossibilities
            then [(ArgsNotFound, args)]
            else map (processArgConsumption rs) consumePossibilities

  parseOpt _ dasheds readers args = pure $ case (dasheds, NE.nonEmpty readers) of
    ([], _) -> (ArgsNotAttempted, args)
    (_, Nothing) -> (ArgsNotAttempted, args)
    (ds, Just rs) -> case Args.consumeOption ds args of
      Nothing -> (ArgsNotFound, args)
      Just (s, args') ->
        case tryReaders rs s of
          Left errs -> (ArgsError (unlines $ NE.toList errs), args')
          Right a -> (ArgsFound a, args')

  parseSwitch _ dasheds val args = pure $ case dasheds of
    [] -> (ArgsNotAttempted, args)
    ds -> case Args.consumeSwitch ds args of
      Nothing -> (ArgsNotFound, args)
      Just args' -> (ArgsFound val, args')

  recogniseLeftovers _ = Args.recogniseLeftovers

-- | Process a single argument consumption possibility
processArgConsumption ::
  NonEmpty (Reader a) ->
  (Maybe String, Args) ->
  (ArgsResult a, Args)
processArgConsumption _ (Nothing, args') = (ArgsNotFound, args')
processArgConsumption rs (Just argStr, args') =
  case tryReaders rs argStr of
    Left errs -> (ArgsError (unlines $ NE.toList errs), args')
    Right a -> (ArgsFound a, args')

-- | Try the readers in order, returning the first success or all errors.
tryReaders :: NonEmpty (Reader a) -> String -> Either (NonEmpty String) a
tryReaders rs s = go rs
  where
    go (r :| rest) = case runReader r s of
      Right a -> Right a
      Left err -> case NE.nonEmpty rest of
        Nothing -> Left (err :| [])
        Just ne -> case go ne of
          Right a -> Right a
          Left errs -> Left (err NE.<| errs)
