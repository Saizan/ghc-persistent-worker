{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Variant of the ghc-server executable that also runs the haskell-debugger DAP server
-- against the build server's 'WorkerState', reusing the worker's wiring from 'GhcWorker.HDB'.
--
-- This executable is deliberately not declared in @ops/packages.nix@, so the nix builds
-- do not require haskell-debugger; it is only built via cabal.
module Main where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, try, throwIO, Exception)
import Control.Monad (void)
import GhcServer.Build (newBuildState)
import GhcServer.Data.Config (ServerConfig)
import GhcServer.Run (runServerWith, serverConfigParser)
import GhcWorker.HDB (runHDBDAPServer)
import Options.Applicative (
  Parser,
  ParserInfo,
  auto,
  execParser,
  fullDesc,
  header,
  help,
  helper,
  info,
  long,
  metavar,
  option,
  progDesc,
  strOption,
  value,
  (<**>),
  )
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)
import Development.Debug.Session.Setup (DebugRunnerConf(..), SessionSetupLog (LogSetupMsg))
import GhcServer.Project (discoverProject)
import System.OsPath
import GhcServer.Data.Unit
import qualified Data.Map as Map
import System.Process
import System.Exit (ExitCode(..))
import Colog.Core
import qualified Data.Text as T

-- | CLI options: the regular server config plus debugger settings.
data HdbServerConfig =
  HdbServerConfig {
    server :: ServerConfig,
    hdbPath :: FilePath,
    hdbPort :: Int
  }

hdbServerConfigParser :: Parser HdbServerConfig
hdbServerConfigParser = do
  server <- serverConfigParser
  hdbPath <- strOption (long "hdb-path" <> metavar "PATH" <> value "hdb" <> help "Path to the hdb executable")
  hdbPort <- option auto (long "hdb-port" <> metavar "PORT" <> value 12345 <> help "TCP port for the DAP server")
  pure HdbServerConfig {..}

parserInfo :: ParserInfo HdbServerConfig
parserInfo =
  info (hdbServerConfigParser <**> helper)
    (fullDesc <> progDesc "Standalone GHC build server with the haskell-debugger DAP server" <> header "ghc-server-hdb - ghc-server with debugger")

data GHCClientFailure
  = GHCClientFailure {command :: String, errno :: Int}
  deriving stock Show
instance Exception GHCClientFailure

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  config <- execParser parserInfo
  stateVar <- newBuildState
  let
    ensureUnits logger drc@DebugRunnerConf{..} = do
      let doLog s msg = logger <& WithSeverity (LogSetupMsg msg) s
      doLog Debug ("DRC: " <> T.show drc)
      projectRoot <- encodeFS drcProjectRoot
      entryFile <- normalise . (projectRoot </>) <$> encodeFS drcEntryFile
      -- TODO: access the Project from the ghc-server.
      Project{..} <- discoverProject projectRoot
        (projectRoot </> unsafeEncodeUtf "output")
        (projectRoot </> unsafeEncodeUtf "tmp")
      let targets = [ uid | (UnitName uid,Unit{..}) <- Map.toList units
                    , entryFile `elem` sources ]
      doLog Debug ("Targets: " <> T.pack (unwords targets))
      let cmd = unwords $ ["cabal run ghc-client -- --wait", drcProjectRoot] ++ targets
      doLog Debug (T.pack cmd)
      e <- system cmd
      case e of
        ExitSuccess -> doLog Debug "Targets compiled."
        ExitFailure errno -> do
          doLog Error (T.pack $ unlines [ unwords $ ["ghc-client exited with code:", show errno ], "Command WAS: " ++ cmd])
          throwIO (GHCClientFailure cmd errno)
  void $ forkIO do
    try (runHDBDAPServer stateVar ensureUnits Nothing config.hdbPath config.hdbPort) >>= \case
      Left (err :: SomeException) -> hPutStrLn stderr ("hdb DAP server crashed: " ++ show err)
      Right () -> hPutStrLn stderr "hdb DAP server exited"
  runServerWith config.server stateVar
