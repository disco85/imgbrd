{- |Command line parsing, use `runCli` to get CLI `Options`
-}

module Cli
  ( Options(..)
  , GlobalOptions(..)
  , Command(..)
  , runCli
  ) where


import Prelude

import Control.Alt ((<|>))
import Data.Int as Int
import Data.Maybe (Maybe(..), optional, maybe)
import Data.Either (Either(..))
-- import Data.Semigroup ((<>))
import Effect (Effect)
-- import Effect.Console (log)
import Pathy (AnyDir, AbsFile)
import Pathy.Parser (parseAbsDir, parseRelDir, parseAbsFile)
import Pathy.Parser as PathyParser
import Options.Applicative as O
import Const as Const
import Net as Net



-- |Common options
type GlobalOptions =
  { config :: Maybe AbsFile
  , verbose :: Boolean
  }


-- |Command-specific options
data Command
  = Init { initInDir :: AnyDir }
  | Run { port :: Net.Port }

instance Show Command where
  show (Init args) = "Init { " <> show args <> " }"
  show (Run args) = "Run { " <> show args <> " }"


-- |Complete application options
type Options =
  { global :: GlobalOptions
  , command :: Command
  }


-- |Global options parser
globalOptionsP :: O.Parser GlobalOptions
globalOptionsP =
  { config: _
  , verbose: _
  }
  <$> optional
      (O.option absFileReader
        (O.long "config"
      <> O.short 'c'
      <> O.metavar "FILE"
      <> O.help "Configuration file"
        )
      )
  <*> O.switch
        (O.long "verbose"
      <> O.short 'v'
      <> O.help "Enable verbose output"
        )


anyDirReader :: O.ReadM AnyDir
anyDirReader = O.eitherReader \s -> do
  let r =     Left <$> parseAbsDir PathyParser.posixParser s
          <|> Right <$> parseRelDir PathyParser.posixParser s
  case r of
    Just p -> pure p
    Nothing ->
      Left $ "String cannot be used as a relative/absolute directory: " <> s

absFileReader :: O.ReadM AbsFile
absFileReader = O.eitherReader $
  maybe (Left "String cannot be used as an absolute file") Right
  <<< parseAbsFile PathyParser.posixParser


-- |Init command
initP :: O.Parser Command
initP =
  Init <<< { initInDir: _ } -- same: (\s -> Init { initInDir: s })
    <$> O.option anyDirReader
          (O.long "in-dir"
        <> O.short 'd'
        <> O.metavar "DIRECTORY"
        <> O.help "Image board initial directory"
          )

portReader :: O.ReadM Net.Port
portReader = O.eitherReader \s -> do
  n <- maybe (Left $ "String cannot be used as a port: " <> s) Right $ Int.fromString s
  Net.mkPort n


-- |Run command
runP :: O.Parser Command
runP =
  Run <<< { port: _ }
    <$> O.option portReader
          (O.long "port"
        <> O.short 'p'
        <> O.metavar "PORT"
        <> O.value Const.defaultWebPort
        <> O.showDefault
        <> O.help "Server port"
          )

-- |Subcommands
commandP :: O.Parser Command
commandP =
  O.hsubparser
  (O.command "init"
     (O.info initP
        (O.progDesc "Initialize a project")
     )
<> O.command "run"
     (O.info runP
        (O.progDesc "Run the application")
     )
  )


-- |Combine global options and subcommands
optionsP :: O.Parser Options
optionsP =
  { global: _
  , command: _
  }
  <$> globalOptionsP
  <*> commandP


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
