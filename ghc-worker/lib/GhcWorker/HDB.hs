{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE ViewPatterns #-}

module GhcWorker.HDB where

import Control.Concurrent (MVar)
import Data.Functor (void)
import Internal.State (loadMakeState)
import Types.Log (TraceId (..))
import Types.Log qualified as Logger (Logger (..))
import Types.State (WorkerState (..))
import Internal.Session (runSession)
import Types.Env (Env(..))
import System.Environment
import qualified Data.Map as Map
import Types.Args
import qualified Data.Text as T
import System.IO (stdout, hFlush)
import Data.Functor.Contravariant
import System.Directory (makeAbsolute, getCurrentDirectory)
import qualified GHC
import Control.Monad.IO.Class (liftIO)
import Control.Monad (forM_)
import GHC (DynFlags(generalFlags), moduleUnit)
import qualified GHC.Data.EnumSet as EnumSet
import Data.Maybe
import GHC.Plugins (hsc_HUG, text, IsLine ((<+>)), HscEnv (hsc_dflags))
import qualified GHC.Unit.Home.Graph as HUG
import GHC.Unit.Home.ModInfo
import GHC.Linker.Types

import GHC.Utils.Logger (defaultLogActionWithHandles)
import Colog.Core
import Development.Debug.Adapter.Handles (handleLogger)
import Development.Debug.Adapter.Server
import Development.Debug.Adapter.Init (DAPServerConf(..))
import Development.Debug.Session.Setup

import GHC.Debugger.Utils (showSDocUnsafe, ppr)
import GHC.Debugger.Utils qualified as Utils
import GHC.Runtime.Debugger.Breakpoints (makeModuleLineMap)

runHDBDAPServer :: MVar WorkerState -> Maybe TraceId -> FilePath -> Int -> IO ()
runHDBDAPServer state _traceId hdbPath0 port = do
  hdbPath <- makeAbsolute hdbPath0
  cwd <- getCurrentDirectory
  putStrLn $ "HDBDAP" ++ show (cwd,hdbPath)
  dapServerConfig <- getConfig port
  let
    conf = DAPServerConf
      { hdbProgram = hdbPath
      , getDebugRunner = \ logger
        DebugRunnerConf{drcProjectRoot,drcEntryFile = _,drcExtraGhcArgs} -> do
        e <- getEnvironment
        let
          debugRunner session = do
            let
              call =
                session drcProjectRoot drcExtraGhcArgs $ do
                  loadMakeState state
                  debug logger
              env = Env { log = beLogger logger
                        , state
                        , args = emptyArgs $ Map.fromList e
                        }
            void $ runSession env $ \ _extraArgs -> do
                  call >> return Nothing
          ghcI = GhcInvocation
              { gi_libdir = ""
              , gi_units = []
              , gi_args = []
              }
        return $ Right (ghcI,debugRunner)
      , dapServerConfig
      }
  LogAction handlelogger' <- handleLogger stdout
  let handlelogger = LogAction $ (>> hFlush stdout) . handlelogger'
  let logAct = logDAPLog (defaultLogActionWithHandles stdout stdout)
          handlelogger
          Debug
  runHDBServer logAct conf
  where
    beLogger (contramap (fmap LogSetupMsg) -> logger) = do
      let
        sLog = contramap (fmap T.pack) logger
        dLog = contramap (fmap showSDocUnsafe) sLog
      Logger.Logger {
                          setTarget = \ ts -> print ts,
                          debug = (sLog <&) . flip WithSeverity Debug,
                          debugD = (dLog <&) . flip WithSeverity Debug,
                          info = (sLog <&) . flip WithSeverity Info,
                          infoD = (dLog <&) . flip WithSeverity Info,
                          fatal = (dLog <&) . flip WithSeverity Error,
                          ghcAction = defaultLogActionWithHandles stdout stdout,
                          flush = do
                            hFlush stdout
                            pure []
                        }
    debug logger = do
        let
          gpwLog = beLogger logger
        hsc_env <- GHC.getSession
        let df = hsc_dflags hsc_env
        liftIO $ gpwLog.debug $ ("EXTENSIONS" ++) $ show $ (EnumSet.toList $ GHC.extensionFlags df, GHC.language df)
        let hug = hsc_HUG hsc_env
        liftIO $ gpwLog.debugD $ (text "HOME UNITS" <+>) $ ppr (HUG.allUnits hug)

        mss <- GHC.mgModSummaries <$> GHC.getModuleGraph
        forM_ mss $ \ms -> do
          let df1 = GHC.ms_hspp_opts ms
              nm = GHC.ms_mod_name ms
              gf = generalFlags df1
              modl = GHC.ms_mod ms
          hmi <- liftIO $ HUG.lookupHugByModule modl (hsc_HUG hsc_env)
          let    bc = homeModInfoByteCode =<< hmi
          mi <- GHC.getModuleInfo modl
          lm <- makeModuleLineMap modl
          liftIO $ gpwLog.debugD $ (text "HMI" <+>) $ Utils.hsep [
            text (show nm),
            text "lm" <+> ppr (isJust lm),
            text "isHugUnit" <+> ppr (HUG.memberHugUnit (moduleUnit modl) (hsc_HUG hsc_env)),
            text "hmi" <+> ppr (isJust hmi),
            text "linkableBCOs" <+> ppr (length . linkableBCOs <$> bc)
            ,
            text "mi" <+> ppr (isJust mi),
            text "IMBreaks" <+> ppr (isJust $ GHC.modInfoModBreaks =<< mi),
            text "backend" <+> text (show (GHC.backend df))
            ]
          liftIO $ gpwLog.debug $ ("BREAKP" ++) $ show $ (isJust mi,isJust $ GHC.modInfoModBreaks =<< mi )
          liftIO $ gpwLog.debug $ ("GFLAGS" ++) $ show $ (nm,EnumSet.toList gf)
          liftIO $ gpwLog.debug $ ("Extensions" ++) $ show $ (nm,EnumSet.toList $ GHC.extensionFlags df, GHC.language df)
