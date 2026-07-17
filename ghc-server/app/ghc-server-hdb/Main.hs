{-# LANGUAGE ApplicativeDo #-}

-- | Variant of the ghc-server executable that also runs the haskell-debugger DAP server
-- against the build server's 'WorkerState', reusing the worker's wiring from 'GhcWorker.HDB'.
--
-- This executable is deliberately not declared in @ops/packages.nix@, so the nix builds
-- do not require haskell-debugger; it is only built via cabal.
module Main where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, try)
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

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  config <- execParser parserInfo
  stateVar <- newBuildState
  void $ forkIO do
    try (runHDBDAPServer stateVar Nothing config.hdbPath config.hdbPort) >>= \case
      Left (err :: SomeException) -> hPutStrLn stderr ("hdb DAP server crashed: " ++ show err)
      Right () -> hPutStrLn stderr "hdb DAP server exited"
  runServerWith config.server stateVar
