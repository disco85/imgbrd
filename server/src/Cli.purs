{- |Command line parsing, use `runCli` to get CLI `Options`
-}

module Cli
  ( Options(..)
  , GlobalOptions(..)
  , Command(..)
  , runCli
  ) where


import Prelude

import Data.Int as Int
import Data.Maybe (Maybe(..), optional, maybe)
import Data.Either (Either(..))
-- import Data.Semigroup ((<>))
import Effect (Effect)
-- import Effect.Console (log)
import Options.Applicative as O
import Const as Const
import Net as Net



-- |Common options
type GlobalOptions =
  { config :: Maybe String
  , verbose :: Boolean
  }


-- |Command-specific options
data Command
  = Init { name :: String }
  | Run { port :: Net.Port }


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
      (O.strOption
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


-- |Init command
initP :: O.Parser Command
initP =
  Init <<< { name: _ } -- same: (\name -> Init { name: name })
    <$> O.strOption
          (O.long "name"
        <> O.short 'n'
        <> O.metavar "NAME"
        <> O.help "Project name"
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
