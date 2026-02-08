{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

module OptEnvConf.Run
  ( -- * Running parsers
    runParserOn,
    runParserOnWith,
    runHelpParser,
  )
where

import Autodocodec
import Control.Arrow (left)
import Control.Monad
import Control.Monad.Reader hiding (Reader, reader, runReader)
import Control.Monad.State
import Data.Aeson (parseJSON, (.:?))
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as JSON
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..), (<|))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Traversable
import GHC.Stack (SrcLoc)
import OptEnvConf.Args (Args, Dashed, renderDashed)
import OptEnvConf.ArgsBackend
import OptEnvConf.ArgsBackend.Builtin
import OptEnvConf.Capability
import OptEnvConf.Doc
import OptEnvConf.EnvMap (EnvMap (..))
import qualified OptEnvConf.EnvMap as EnvMap
import OptEnvConf.Error
import OptEnvConf.NonDet
import OptEnvConf.Output
import OptEnvConf.Parser
import OptEnvConf.Reader (Reader, runReader)
import OptEnvConf.Setting
import OptEnvConf.Validation
import System.IO
import Text.Colour

-- | Run a parser on given arguments and environment instead of getting them
-- from the current process.
--
-- This uses the built-in argument parser. For using a custom backend,
-- see 'runParserOnWith'.
runParserOn ::
  Capabilities ->
  -- DebugMode
  Maybe TerminalCapabilities ->
  Parser a ->
  Args ->
  EnvMap ->
  Maybe JSON.Object ->
  IO (Either (NonEmpty ParseError) a)
runParserOn = runParserOnWith defaultBuiltinBackend

-- | Run a parser with a custom argument parsing backend.
--
-- This allows swapping out the built-in argument parser with alternatives
-- like optparse-applicative while keeping environment variable and
-- configuration file parsing unchanged.
runParserOnWith ::
  (ArgsBackend backend) =>
  backend ->
  Capabilities ->
  -- DebugMode
  Maybe TerminalCapabilities ->
  Parser a ->
  ArgsState backend ->
  EnvMap ->
  Maybe JSON.Object ->
  IO (Either (NonEmpty ParseError) a)
runParserOnWith backend capabilities mDebugMode parser args envVars mConfig = do
  let ppState =
        PPState
          { ppStateArgs = args,
            ppStateParsedSettings = M.empty
          }
  let ppEnv =
        PPEnv
          { ppEnvBackend = backend,
            ppEnvEnv = envVars,
            ppEnvConf = mConfig,
            ppEnvDebug = mDebugMode,
            ppEnvIndent = 0
          }
  let go' = do
        result <- go parser
        leftoverArgs <- gets ppStateArgs
        bkend <- asks ppEnvBackend
        case recogniseLeftovers bkend leftoverArgs of
          Nothing -> pure result
          Just leftovers -> ppError Nothing $ ParseErrorUnrecognised leftovers
  mTup <- runPPLazy go' ppState ppEnv
  case mTup of
    Nothing -> error "TODO figure out when this list can be empty"
    Just ((errOrRes, _), nexts) -> case errOrRes of
      Success a -> pure (Right a)
      Failure firstErrors ->
        let goNexts ns = do
              -- TODO: Consider keeping around all errors?
              mNext <- runNonDetTLazy ns
              case mNext of
                Nothing ->
                  pure $
                    Left $
                      -- Only show source locations in debug mode.
                      let f = case mDebugMode of
                            Nothing -> eraseErrorSrcLocs
                            Just _ -> id
                       in f firstErrors
                Just ((eOR, _), ns') -> case eOR of
                  Success a -> pure (Right a)
                  Failure _ -> goNexts ns'
         in goNexts nexts
  where
    go ::
      (ArgsBackend backend) =>
      Parser a ->
      PP backend a
    go = \case
      ParserPure a -> do
        debug [syntaxChunk "pure value"]
        pure a
      ParserAp ff fa -> do
        debug [syntaxChunk "Ap"]
        ppIndent $ go ff <*> go fa
      ParserEmpty mLoc -> do
        debug [syntaxChunk "Empty", ": ", mSrcLocChunk mLoc]
        ppError mLoc ParseErrorEmpty
      ParserSelect fe ff -> do
        debug [syntaxChunk "Select"]
        ppIndent $ select (go fe) (go ff)
      ParserAlt p1 p2 -> do
        debug [syntaxChunk "Alt"]
        ppIndent $ do
          debug ["Trying left side."]
          eor <- ppIndent $ tryPP (go p1)
          case eor of
            Just a -> do
              debug ["Left side succeeded."]
              pure a
            Nothing -> do
              debug ["Left side failed, trying right side."]
              ppIndent $ go p2
      ParserMany mLoc p' -> do
        debug [syntaxChunk "Many", ": ", mSrcLocChunk mLoc]
        ppIndent $ do
          eor <- tryPP $ go p'
          case eor of
            Nothing -> pure []
            Just a -> do
              as <- go (ParserMany mLoc p')
              pure (a : as)
      ParserSome mLoc p' -> do
        debug [syntaxChunk "Some", ": ", mSrcLocChunk mLoc]
        ppIndent $ do
          a <- go p'
          debug ["First element of some succeeded, continuing with Many"]
          as <- go (ParserMany mLoc p')
          pure (a :| as)
      ParserAllOrNothing mLoc p' -> do
        debug [syntaxChunk "AllOrNothing", ": ", mSrcLocChunk mLoc]
        ppIndent $ do
          e <- ask
          s <- get
          results <- liftIO $ runPP (go p') s e
          (result, s') <- ppNonDetList results
          put s'
          case result of
            Success a -> pure a
            Failure errs -> do
              if not $ all errorIsForgivable errs
                then ppErrors' errs
                else do
                  -- Settings available below
                  let settingsMap = parserSettingsMap p'
                  -- Settings that have been parsed
                  parsedMap <- gets ppStateParsedSettings
                  -- Settings that have been parsed below
                  let parsedSettingsMap = settingsMap `M.intersection` parsedMap
                  -- If any settings have been parsed below, and parsing still failed
                  -- (this is the case because we're in the failure branch)
                  -- with only forgivable errors
                  -- (this is the case because we're in the branch where that's been checked)
                  -- then this should be an unforgivable error.
                  if null parsedSettingsMap
                    then ppErrors' errs
                    else ppErrors' $ errs <> (ParseError mLoc (ParseErrorAllOrNothing parsedSettingsMap) :| [])
      ParserCheck mLoc forgivable requiredCapabilities f p' -> do
        debug [syntaxChunk "Parser with check", ": ", mSrcLocChunk mLoc]
        when (not (Set.null requiredCapabilities)) $
          debug $
            "Requires capabilities: "
              : capabilitiesChunks requiredCapabilities

        ppIndent $ do
          debug ["parser"]
          -- Definitely parse below
          a <- ppIndent $ go p'
          debug ["check"]
          -- Only perform the check (IO) if capabilities are sufficient
          ppIndent $
            withCapabilities mLoc requiredCapabilities capabilities $ do
              errOrB <- liftIO $ f a
              case errOrB of
                Left err -> do
                  debug ["failed, forgivable: ", chunk $ T.pack $ show forgivable]
                  ppError mLoc $ ParseErrorCheckFailed forgivable err
                Right b -> do
                  debug ["succeeded"]
                  pure b
      ParserCommands mLoc mDefault cs -> do
        debug [syntaxChunk "Commands", ": ", mSrcLocChunk mLoc]
        forM_ mDefault $ \d -> debug ["default:", chunk $ T.pack $ show d]
        ppIndent $ do
          result <- ppArg [str]
          let docsForErrors = map (void . commandParserDocs) cs
          case result of
            ArgsNotFound -> do
              debug ["No argument found for choosing a command."]
              let mDefaultCommand = do
                    d <- mDefault
                    find ((== d) . commandArg) cs
              case mDefaultCommand of
                Nothing -> ppError mLoc $ ParseErrorMissingCommand docsForErrors
                Just dc -> do
                  debug ["Choosing default command: ", commandChunk (commandArg dc)]
                  go $ commandParser dc
            ArgsNotAttempted -> do
              debug ["No argument found for choosing a command."]
              let mDefaultCommand = do
                    d <- mDefault
                    find ((== d) . commandArg) cs
              case mDefaultCommand of
                Nothing -> ppError mLoc $ ParseErrorMissingCommand docsForErrors
                Just dc -> do
                  debug ["Choosing default command: ", commandChunk (commandArg dc)]
                  go $ commandParser dc
            ArgsError _ -> do
              -- This shouldn't happen with str reader
              ppError mLoc $ ParseErrorMissingCommand docsForErrors
            ArgsFound s -> do
              case find ((== s) . commandArg) cs of
                Nothing -> ppError mLoc $ ParseErrorUnrecognisedCommand s docsForErrors
                Just c -> do
                  debug ["Set command to ", commandChunk (commandArg c)]
                  go $ commandParser c
      ParserWithConfig mLoc pc pa -> do
        debug [syntaxChunk "WithConfig", ": ", mSrcLocChunk mLoc]
        ppIndent $ do
          debug ["loading config"]
          mNewConfig <- ppIndent $ go pc
          debug ["with loaded config"]
          ppIndent $
            local (\e -> e {ppEnvConf = mNewConfig}) $
              go pa
      ParserSetting mLoc set@Setting {..} -> do
        debug [syntaxChunk "Setting", ": ", mSrcLocChunk mLoc]
        when (not (Set.null settingRequiredCapabilities)) $
          debug $
            "Requires capabilities: "
              : capabilitiesChunks settingRequiredCapabilities

        -- Any argument parsing needs to still try to consume the relevant arguments, so we need to put
        -- this helper function after that instead of arround the whole setting parsing.
        -- After all the arguments, options, and switches have been tried, the rest can have a blanket 'cap'.
        let cap = withCapabilities mLoc settingRequiredCapabilities capabilities

        ppIndent $ do
          let markParsed = do
                maybe
                  (pure ())
                  ( \loc -> modify' $ \s ->
                      s
                        { ppStateParsedSettings =
                            M.insert
                              (hashSetting set)
                              loc
                              (ppStateParsedSettings s)
                        }
                  )
                  mLoc
          let mOptDoc = settingOptDoc set

          mArg <-
            if settingTryArgument
              then do
                -- Require readers before finding the argument so the parser
                -- always fails if it's missing a reader.
                _ <- requireReaders settingReaders
                result <- ppArg settingReaders
                case result of
                  ArgsNotAttempted -> do
                    debug ["could not set based on argument: no readers"]
                    pure NotRun
                  ArgsNotFound -> do
                    debug ["could not set based on argument: no argument"]
                    pure NotFound
                  ArgsError errs -> cap $
                    ppError mLoc $ ParseErrorArgumentRead mOptDoc (errs :| [])
                  ArgsFound a -> cap $ do
                    debug ["set based on argument"]
                    pure $ Found a
              else pure NotRun

          case mArg of
            Found a -> do
              markParsed
              pure a
            _ -> do
              mSwitch <- case settingSwitchValue of
                Nothing -> pure NotRun
                Just switchVal -> do
                  result <- ppSwitch settingDasheds switchVal
                  case result of
                    ArgsNotAttempted -> pure NotRun
                    ArgsNotFound -> do
                      debug
                        [ "could not set based on switch, no switch: ",
                          chunk $ T.pack $ show $ map renderDashed settingDasheds
                        ]
                      pure NotFound
                    ArgsError _ -> pure NotFound -- Switches don't have parse errors
                    ArgsFound a -> cap $ do
                      debug ["set based on switch."]
                      pure $ Found a

              case mSwitch of
                Found a -> do
                  markParsed
                  pure a
                _ -> do
                  mOpt <-
                    if settingTryOption
                      then do
                        -- Require readers before finding the option so the parser
                        -- always fails if it's missing a reader.
                        _ <- requireReaders settingReaders
                        result <- ppOpt settingDasheds settingReaders
                        case result of
                          ArgsNotAttempted -> do
                            debug ["could not set based on options: no readers or dasheds"]
                            pure NotRun
                          ArgsNotFound -> do
                            debug
                              [ "could not set based on options, no option: ",
                                chunk $ T.pack $ show $ map renderDashed settingDasheds
                              ]
                            pure NotFound
                          ArgsError errs -> cap $
                            ppError mLoc $ ParseErrorOptionRead mOptDoc (errs :| [])
                          ArgsFound a -> cap $ do
                            debug ["set based on option"]
                            pure $ Found a
                      else pure NotRun

                  case mOpt of
                    Found a -> do
                      markParsed
                      pure a
                    _ -> do
                      let mEnvDoc = settingEnvDoc set
                      mEnv <- cap $ case settingEnvVars of
                        Nothing -> pure NotRun
                        Just ne -> do
                          -- Require readers before finding the env vars so the parser
                          -- always fails if it's missing a reader.
                          rs <- requireReaders settingReaders
                          es <- asks ppEnvEnv
                          let founds = mapMaybe ((`EnvMap.lookup` es) . envVarSettingVar) (NE.toList ne)
                          -- Run the parser on all specified env vars before
                          -- returning the first because we want to fail if any
                          -- of them fail, even if they wouldn't be the parse
                          -- result.
                          results <- for founds $ \varStr ->
                            case tryReaders rs varStr of
                              Left errs -> ppError mLoc $ ParseErrorEnvRead mEnvDoc errs
                              Right a -> do
                                debug
                                  [ "set based on env: ",
                                    chunk $ T.pack $ show varStr
                                  ]
                                pure a
                          case listToMaybe results of
                            Nothing -> do
                              debug
                                [ "could not set based on env vars, no var: ",
                                  chunk $ T.pack $ show $ maybe [] NE.toList settingEnvVars
                                ]
                              pure NotFound
                            Just a -> pure $ Found a

                      case mEnv of
                        Found a -> do
                          markParsed
                          pure a
                        _ -> do
                          let mConfDoc = settingConfDoc set
                          mConf <- case settingConfigVals of
                            Nothing -> pure NotRun
                            Just confSets -> do
                              mObj <- asks ppEnvConf
                              case mObj of
                                Nothing -> do
                                  debug ["no config object to set from"]
                                  pure NotFound
                                Just obj -> do
                                  let goConfSet ConfigValSetting {..} = do
                                        let jsonParser :: JSON.Object -> NonEmpty String -> JSON.Parser (Maybe JSON.Value)
                                            jsonParser o (k :| rest) = case NE.nonEmpty rest of
                                              Nothing -> do
                                                case KeyMap.lookup (Key.fromString k) o of
                                                  Nothing -> pure Nothing
                                                  Just v -> Just <$> parseJSON v
                                              Just neRest -> do
                                                mO' <- o .:? Key.fromString k
                                                case mO' of
                                                  Nothing -> pure Nothing
                                                  Just o' -> jsonParser o' neRest
                                        case JSON.parseEither (jsonParser obj) configValSettingPath of
                                          Left err -> ppError mLoc $ ParseErrorConfigRead mConfDoc err
                                          Right mV -> case mV of
                                            Nothing -> do
                                              debug
                                                [ "could not set based on config value, not configured: ",
                                                  chunk $ T.pack $ show $ NE.toList configValSettingPath
                                                ]
                                              pure Nothing
                                            Just v -> case JSON.parseEither (parseJSONVia configValSettingCodec) v of
                                              Left err -> ppError mLoc $ ParseErrorConfigRead mConfDoc err
                                              Right mA -> case mA of
                                                Nothing -> do
                                                  debug
                                                    [ "could not set based on config value, configured to nothing: ",
                                                      chunk $ T.pack $ show $ NE.toList configValSettingPath
                                                    ]
                                                  pure Nothing
                                                Just a -> do
                                                  debug
                                                    [ "set based on config value: ",
                                                      chunk $ T.pack $ show v
                                                    ]
                                                  pure $ Just a
                                  let toRes = \case
                                        Nothing -> NotFound
                                        Just a -> Found a
                                  let goConfSets (confSet :| rest) = case NE.nonEmpty rest of
                                        Nothing -> toRes <$> goConfSet confSet
                                        Just neRest -> do
                                          res <- goConfSet confSet
                                          case res of
                                            Just a -> pure $ Found a
                                            Nothing -> goConfSets neRest
                                  goConfSets confSets
                          case mConf of
                            Found a -> do
                              markParsed
                              pure a
                            _ ->
                              case settingDefaultValue of
                                Just (a, _) -> do
                                  debug ["set to default value"]
                                  pure a -- Don't mark as parsed
                                Nothing -> do
                                  let parseResultError e res = case res of
                                        NotRun -> Nothing
                                        NotFound -> Just e
                                        Found _ -> Nothing -- Should not happen.
                                  debug ["not found"]
                                  maybe (ppError mLoc ParseErrorEmptySetting) (ppErrors mLoc) $
                                    NE.nonEmpty $
                                      catMaybes
                                        [ parseResultError (ParseErrorMissingArgument mOptDoc) mArg,
                                          parseResultError (ParseErrorMissingSwitch mOptDoc) mSwitch,
                                          parseResultError (ParseErrorMissingOption mOptDoc) mOpt,
                                          parseResultError (ParseErrorMissingEnvVar mEnvDoc) mEnv,
                                          parseResultError (ParseErrorMissingConfVal mConfDoc) mConf
                                        ]

withCapabilities ::
  Maybe SrcLoc ->
  Set Capability ->
  Capabilities ->
  PP backend a ->
  PP backend a
withCapabilities mLoc requiredCapabilities capabilities func =
  case missingCapabilities capabilities requiredCapabilities of
    Just missings -> do
      debug $
        "Missing capabilities: "
          : capabilitiesChunks (Set.fromList (NE.toList missings))
      ppErrors mLoc $ NE.map ParseErrorMissingCapability missings
    Nothing -> func

data ParseResult a
  = NotRun
  | NotFound
  | Found a

requireReaders :: [Reader a] -> PP backend (NonEmpty (Reader a))
requireReaders rs = case NE.nonEmpty rs of
  Nothing -> ppError Nothing ParseErrorNoReaders
  Just ne -> pure ne

-- Try the readers in order
tryReaders :: NonEmpty (Reader a) -> String -> Either (NonEmpty String) a
tryReaders rs s = left NE.reverse $ go rs
  where
    go (r :| rl) = case runReader r s of
      Left err -> go' (err :| []) rl
      Right a -> Right a
    go' errs = \case
      [] -> Left errs
      (r : rl) -> case runReader r s of
        Left err -> go' (err <| errs) rl
        Right a -> Right a

runHelpParser ::
  -- DebugMode
  Maybe TerminalCapabilities ->
  Args ->
  Parser a ->
  IO (Either (NonEmpty ParseError) (Maybe ([String], CommandDoc (Maybe SetDoc))))
runHelpParser mDebugMode args parser = do
  let ppState =
        PPState
          { ppStateArgs = args,
            ppStateParsedSettings = M.empty
          }
  let ppEnv =
        PPEnv
          { ppEnvBackend = defaultBuiltinBackend,
            ppEnvEnv = EnvMap.empty,
            ppEnvConf = Nothing,
            ppEnvDebug = mDebugMode,
            ppEnvIndent = 0
          }
  mResOrNext <- runPPLazy (go' [] parser) ppState ppEnv
  case mResOrNext of
    Nothing -> pure $ Right Nothing
    Just ((result, _), _) -> pure $ case result of
      Failure errs -> Left errs
      Success mDocs -> Right mDocs
  where
    -- We try to parse the commands as deep as possible and ignore everything else.
    go' :: [String] -> Parser a -> PP BuiltinArgsBackend (Maybe ([String], CommandDoc (Maybe SetDoc)))
    go' path =
      let go :: Parser a -> PP BuiltinArgsBackend (Maybe ([String], CommandDoc (Maybe SetDoc)))
          go = go' path
       in \case
            ParserPure _ -> do
              debug [syntaxChunk "pure value"]
              pure Nothing
            ParserAp ff fa -> do
              debug [syntaxChunk "Ap"]
              ppIndent $ do
                mf <- go ff
                ma <- go fa
                pure $ ma <|> mf -- Reverse order
            ParserSelect fe ff -> do
              debug [syntaxChunk "Select"]
              ppIndent $ do
                me <- go fe
                mf <- go ff
                pure $ mf <|> me -- Reverse order
            ParserEmpty mLoc -> do
              debug [syntaxChunk "Empty", ": ", mSrcLocChunk mLoc]
              pure Nothing
            ParserAlt p1 p2 -> do
              debug [syntaxChunk "Alt"]
              ppIndent $ do
                debug ["Trying left side."]
                eor <- ppIndent $ tryPP (go p1)
                case eor of
                  Just a -> do
                    debug ["Left side succeeded."]
                    pure a
                  Nothing -> do
                    debug ["Left side failed, trying right side."]
                    ppIndent $ go p2
            ParserMany mLoc p' -> do
              debug [syntaxChunk "Many", ": ", mSrcLocChunk mLoc]
              ppIndent $ go p'
            ParserSome mLoc p' -> do
              debug [syntaxChunk "Some", ": ", mSrcLocChunk mLoc]
              ppIndent $ go p'
            ParserAllOrNothing mLoc p' -> do
              debug [syntaxChunk "AllOrNothing", ": ", mSrcLocChunk mLoc]
              ppIndent $ go p'
            ParserCheck mLoc _ _ _ p' -> do
              debug [syntaxChunk "Parser with check", ": ", mSrcLocChunk mLoc]
              ppIndent $ go p'
            ParserWithConfig mLoc pc pa -> do
              debug [syntaxChunk "WithConfig", ": ", mSrcLocChunk mLoc]
              ppIndent $ do
                mNewConfig <- go pc
                mRes <- go pa
                pure $ mRes <|> mNewConfig -- Reverse order
            ParserSetting mLoc _ -> do
              debug [syntaxChunk "Setting", ": ", mSrcLocChunk mLoc]
              pure Nothing
            ParserCommands mLoc mDefault cs -> do
              debug [syntaxChunk "Commands", ": ", mSrcLocChunk mLoc]
              forM_ mDefault $ \d -> debug ["default:", chunk $ T.pack $ show d]
              ppIndent $ do
                result <- ppArg [str]
                case result of
                  ArgsNotFound -> do
                    debug ["No argument found for choosing a command."]
                    pure Nothing
                  ArgsNotAttempted -> do
                    debug ["No argument found for choosing a command."]
                    pure Nothing
                  ArgsError _ -> do
                    debug ["Error parsing argument for choosing a command."]
                    pure Nothing
                  ArgsFound s -> do
                    case find ((== s) . commandArg) cs of
                      Nothing -> do
                        debug ["Argument found, but no matching command: ", chunk $ T.pack $ show s]
                        pure Nothing
                      Just c -> do
                        debug ["Set command to ", commandChunk (commandArg c)]
                        mRes <- go' (commandArg c : path) $ commandParser c
                        pure $ case mRes of
                          Nothing -> Just (reverse path, commandParserDocs c)
                          Just res -> pure res

newtype PP backend a = PP (ReaderT (PPEnv backend) (ValidationT ParseError (StateT (PPState backend) (NonDetT IO))) a)
  deriving
    ( Functor,
      Applicative,
      Selective,
      Monad,
      MonadIO,
      MonadReader (PPEnv backend),
      MonadState (PPState backend)
    )

runPP ::
  PP backend a ->
  PPState backend ->
  PPEnv backend ->
  IO [(Validation ParseError a, PPState backend)]
runPP (PP p) args envVars =
  runNonDetT (runStateT (runValidationT (runReaderT p envVars)) args)

runPPLazy ::
  PP backend a ->
  PPState backend ->
  PPEnv backend ->
  IO
    ( Maybe
        ( (Validation ParseError a, PPState backend),
          NonDetT IO (Validation ParseError a, PPState backend)
        )
    )
runPPLazy (PP p) args envVars =
  runNonDetTLazy (runStateT (runValidationT (runReaderT p envVars)) args)

tryPP :: PP backend a -> PP backend (Maybe a)
tryPP pp = do
  s <- get
  e <- ask
  results <- liftIO $ runPP pp s e
  (errOrRes, s') <- ppNonDetList results
  case errOrRes of
    Failure errs ->
      if all errorIsForgivable errs
        then do
          pure Nothing
        else ppErrors' errs
    Success a -> do
      put s' -- Only set state if parsing succeeded.
      pure $ Just a

ppNonDet :: NonDetT IO a -> PP backend a
ppNonDet = PP . lift . lift . lift

ppNonDetList :: [a] -> PP backend a
ppNonDetList = ppNonDet . liftNonDetTList

data PPState backend = PPState
  { ppStateArgs :: !(ArgsState backend),
    ppStateParsedSettings :: !(Map SettingHash SrcLoc)
  }

data PPEnv backend = PPEnv
  { ppEnvBackend :: !backend,
    ppEnvEnv :: !EnvMap,
    ppEnvConf :: !(Maybe JSON.Object),
    -- Nothing means "not debug mode"
    ppEnvDebug :: !(Maybe TerminalCapabilities),
    ppEnvIndent :: !Int
  }

debug :: [Chunk] -> PP backend ()
debug chunks = do
  debugMode <- asks ppEnvDebug
  forM_ debugMode $ \tc -> do
    i <- asks ppEnvIndent
    -- Debug mode needs to involve an impure print because parsers can run IO
    -- actions and we need to see their output interleaved with the debug
    -- output
    liftIO $
      hPutChunksLocaleWith tc stderr $
        (replicate i "  " ++ chunks)
          ++ [ "\n"
             ]

ppIndent :: PP backend a -> PP backend a
ppIndent =
  local
    (\e -> e {ppEnvIndent = succ (ppEnvIndent e)})

ppArg :: (ArgsBackend backend) => [Reader a] -> PP backend (ArgsResult a)
ppArg readers = do
  backend <- asks ppEnvBackend
  args <- gets ppStateArgs
  debug ["Trying to consume an argument"]
  consumePossibilities <- liftIO $ parseArg backend readers args
  if null consumePossibilities
    then debug ["Found no consume possibilities."]
    else do
      debug ["Found these possibilities to consume an argument:"]
      forM_ consumePossibilities $ \(res, _) ->
        debug [chunk $ T.pack $ showArgsResultConstructor res]
  (result, args') <- ppNonDetList consumePossibilities
  debug ["Considering this possibility: ", chunk $ T.pack $ showArgsResultConstructor result]
  modify' (\s -> s {ppStateArgs = args'})
  pure result

-- | Show the constructor name of an ArgsResult without needing Show a
showArgsResultConstructor :: ArgsResult a -> String
showArgsResultConstructor ArgsNotAttempted = "ArgsNotAttempted"
showArgsResultConstructor ArgsNotFound = "ArgsNotFound"
showArgsResultConstructor (ArgsFound _) = "ArgsFound <value>"
showArgsResultConstructor (ArgsError err) = "ArgsError: " ++ err

ppOpt :: (ArgsBackend backend) => [Dashed] -> [Reader a] -> PP backend (ArgsResult a)
ppOpt ds readers = do
  backend <- asks ppEnvBackend
  args <- gets ppStateArgs
  (result, args') <- liftIO $ parseOpt backend ds readers args
  modify' (\s -> s {ppStateArgs = args'})
  pure result

ppSwitch :: (ArgsBackend backend) => [Dashed] -> a -> PP backend (ArgsResult a)
ppSwitch ds val = do
  backend <- asks ppEnvBackend
  args <- gets ppStateArgs
  (result, args') <- liftIO $ parseSwitch backend ds val args
  modify' (\s -> s {ppStateArgs = args'})
  pure result

ppErrors' :: NonEmpty ParseError -> PP backend a
ppErrors' = PP . lift . ValidationT . lift . pure . Failure

ppErrors :: Maybe SrcLoc -> NonEmpty ParseErrorMessage -> PP backend a
ppErrors mLoc = ppErrors' . NE.map (ParseError mLoc)

ppError :: Maybe SrcLoc -> ParseErrorMessage -> PP backend a
ppError mLoc = ppErrors mLoc . NE.singleton
