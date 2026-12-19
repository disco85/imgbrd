module Cli where


import Prelude

import Data.Maybe (Maybe, optional)
-- import Data.Semigroup ((<>))
-- import Effect (Effect)
-- import Effect.Console (log)
import Options.Applicative as O



-- |Common options
type GlobalOptions =
  { config :: Maybe String
  , verbose :: Boolean
  }

-- |Command-specific options
data Command
  = Init { name :: String }
  -- | Build { release :: Boolean }
  | Run { port :: Int }


-- |Complete application options
type Options =
  { global :: GlobalOptions
  , command :: Command
  }

-- |Global options parser
globalOptionsParser :: O.Parser GlobalOptions
globalOptionsParser =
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
initParser :: O.Parser Command
initParser =
  (\name -> Init { name: name })
    <$> O.strOption
          (O.long "name"
        <> O.short 'n'
        <> O.metavar "NAME"
        <> O.help "Project name"
          )

-- |Build command
-- buildParser :: O.Parser Command
-- buildParser =
--   (\release -> Build { release: release })
--     <$> O.switch
--         ( O.long "release"
--        <> O.help "Build in release mode"
--         )

-- |Run command
runParser :: O.Parser Command
runParser =
  (\port -> Run { port: port })
    <$> O.option O.int
          (O.long "port"
        <> O.short 'p'
        <> O.metavar "PORT"
        <> O.value 3000
        <> O.showDefault
        <> O.help "Server port"
          )

-- |Subcommands
commandParser :: O.Parser Command
commandParser =
  O.hsubparser
  (O.command "init"
     (O.info initParser
        (O.progDesc "Initialize a project")
     )
   -- <> O.command "build"
   --      ( O.info buildParser
   --          (O.progDesc "Build the project")
   --      )
<> O.command "run"
     (O.info runParser
        (O.progDesc "Run the application")
     )
  )


-- |Combine global options and subcommands
optionsParser :: O.Parser Options
optionsParser =
  { global: _
  , command: _
  }
  <$> globalOptionsParser
  <*> commandParser


-- |Top-level parser description
parserInfo :: O.ParserInfo Options
parserInfo =
  O.info
    (optionsParser O.<**> O.helper)
    (O.fullDesc
  <> O.progDesc "My PureScript application"
  <> O.header "myapp - example CLI application"
    )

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
