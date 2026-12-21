{- |Command line parsing, use `runCli` to get CLI `Options`
-}

module Cli
  ( Options(..)
  , InitOptions(..)
  , RunOptions(..)
  -- , GlobalOptions(..)
  , Command(..)
  , runCli
  , getCfgPath
  , getInitDir
  ) where


import Prelude

import Control.Alt ((<|>))
import Control.Monad.Error.Class (throwError)
import Control.Monad.Except.Trans
  (runExceptT, except, withExceptT, mapExceptT, ExceptT)
import Effect.Class (liftEffect, class MonadEffect)
import Data.Int as Int
import Data.Maybe (Maybe(..), optional, maybe)
import Data.Either (Either(..))
import Data.Tuple.Nested ((/\))
-- import Data.Semigroup ((<>))
import Effect (Effect)
-- import Effect.Console (log)
import Pathy (AnyDir, AnyFile, AbsDir, rootDir, (</>), sandbox)
import Pathy.Parser (parseAbsDir, parseRelDir, parseAbsFile, parseRelFile)
import Pathy.Parser as PathyParser
import Options.Applicative as O
import Common as Common
import Const as Const
import Net as Net



-- |Common options
-- type GlobalOptions =
--   { config :: Maybe AbsFile
--   , verbose :: Boolean
--   }

type InitOptions =
  {
    -- |Initialize setup in this directory
    initDir :: AnyDir
  }

type RunOptions =
  {
    cfgFilePath :: Maybe AnyFile
  }

-- |Command-specific options
data Command
  = Init InitOptions
  | Run RunOptions

instance Show Command where
  show (Init args) = "Init { " <> show args <> " }"
  show (Run args) = "Run { " <> show args <> " }"


-- |Complete application options
type Options =
  { command :: Command
  -- , global :: GlobalOptions
  }


-- |Global options parser
-- globalOptionsP :: O.Parser GlobalOptions
-- globalOptionsP =
--   { config: _
--   , verbose: _
--   }
--   <$> optional
--       (O.option absFileReader
--         (O.long "config"
--       <> O.short 'c'
--       <> O.metavar "FILE"
--       <> O.help "Configuration file"
--         )
--       )
--   <*> O.switch
--         (O.long "verbose"
--       <> O.short 'v'
--       <> O.help "Enable verbose output"
--         )


anyDirReader :: O.ReadM AnyDir
anyDirReader = O.eitherReader \s -> do
  let r =  Left <$> parseAbsDir PathyParser.posixParser s
       <|> Right <$> parseRelDir PathyParser.posixParser s
  case r of
    Just p -> pure p
    Nothing ->
      Left $ "String cannot be used as a relative/absolute directory: " <> s

anyFileReader :: O.ReadM AnyFile
anyFileReader = O.eitherReader \s -> do
  let r =  Left <$> parseAbsFile PathyParser.posixParser s
       <|> Right <$> parseRelFile PathyParser.posixParser s
  case r of
    Just p -> pure p
    Nothing ->
      Left $ "String cannot be used as a relative/absolute file: " <> s

-- absFileReader :: O.ReadM AbsFile
-- absFileReader = O.eitherReader $
--   maybe (Left "String cannot be used as an absolute file") Right
--   <<< parseAbsFile PathyParser.posixParser


-- |Init command
initP :: O.Parser Command
initP =
  Init <<< { initDir: _ } -- same: (\s -> Init { initInDir: s })
    <$> O.option anyDirReader
          (O.long "in-dir"
        <> O.short 'd'
        <> O.metavar "DIRECTORY"
        <> O.help "Image board initial directory"
          )

-- portReader :: O.ReadM Net.Port
-- portReader = O.eitherReader \s -> do
--   n <- maybe (Left $ "String cannot be used as a port: " <> s) Right $ Int.fromString s
--   Net.mkPort n


-- |Run command
runP :: O.Parser Command
runP =
  Run <$>
    ( { cfgFilePath: _ }
      <$> optional
            (O.option anyFileReader
              (O.long "cfg"
            <> O.short 'c'
            <> O.metavar "FILE"
            -- <> O.value Const.defaultWebPort
            -- <> O.showDefault
            <> O.help "Configuration file"
              )
            )
    )

-- |Subcommands
commandP :: O.Parser Command
commandP =
  O.hsubparser
  (O.command "init"
     (O.info initP
        (O.progDesc "Create files needed for the board with default data")
     )
<> O.command "run"
     (O.info runP
        (O.progDesc "Run the application")
     )
  )


-- |Combine global options and subcommands
optionsP :: O.Parser Options
optionsP =
  { command: _
  -- , global: _
  }
  <$> commandP
  -- <$> globalOptionsP
  -- <*> commandP


-- |Top-level parser description
parserInfo :: O.ParserInfo Options
parserInfo =
  O.info
    (optionsP O.<**> O.helper)
    (O.fullDesc
  <> O.progDesc Const.appName
  <> O.header "Puretisan - simple Purescript imageboard"
    )


-- |Being evaludated, returns `Options` of the entered command line
-- |running the application
runCli :: Effect Options
runCli = O.execParser parserInfo


-- |Tries to return the `CfgPath` (path to config file) from `AnyFile`
-- |passed to CLI options if (if it was really passed). If it was not,
-- |the default config file name is used in the CWD
getCfgPath
  :: Maybe AnyFile -> ExceptT String Effect Common.CfgPath
getCfgPath mbAnyCfgFile = do
  cwd <- liftEffect $ Common.getCwd
  let
    (sandboxDir /\ plainCfgPath) =
      case mbAnyCfgFile of
        Just (Left f)  -> rootDir /\ f
        Just (Right f) -> cwd /\ (cwd </> f)
        Nothing        -> cwd /\ (cwd </> Const.cfgFileName)

    resCfgPath = sandbox sandboxDir plainCfgPath

  case resCfgPath of
    Nothing -> throwError
               $ "Cannot sandbox config path "
              <> Common.showPath plainCfgPath
              <> " in sandbox dir "
              <> Common.showPath sandboxDir
    Just r -> pure r


-- |Get init dir passed to CLI, but as `AbsDir`
getInitDir :: AnyDir -> Effect AbsDir
getInitDir anyInitDir = do
  cwd <- liftEffect $ Common.getCwd
  case anyInitDir of
    Left d -> pure d
    Right d -> pure $ cwd </> d


-- Application logic

-- runApp :: Options -> Effect Unit
-- runApp opts = do

--   when opts.global.verbose $
--     log "Verbose mode enabled"

--   case opts.global.config of
--     Just file ->
--       log $ "Configuration: " <> file

--     Nothing ->
--       pure unit

--   case opts.command of

--     Init args -> do
--       log $ "Initializing project: " <> args.name

--     Build args -> do
--       log "Building project"
--       when args.release $
--         log "Release mode enabled"

--     Run args -> do
--       log $ "Starting server on port " <> show args.port

-- -- Entry point

-- main :: Effect Unit
-- main = do
--   opts <- O.execParser parserInfo
--   runApp opts
