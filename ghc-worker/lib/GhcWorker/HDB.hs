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
import Control.Monad (forM_, unless)
import GHC (DynFlags(..), moduleUnit, ModSummary)
import qualified GHC.Data.EnumSet as EnumSet
import Data.Maybe
import GHC.Plugins (hsc_HUG, text, IsLine ((<+>)), HscEnv (hsc_dflags), hscActiveUnitId, hscSetFlags, InstantiatedUnit(..), GenInstantiatedUnit (instUnitInstanceOf), UnitId)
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
import GHC.Driver.Env (hscSetActiveUnitId)
import GHC.Driver.Monad (modifySession)
import qualified Data.Set as Set
import GHC.Debugger.Session (exposeModGraphUnitsInInteractiveGhcDebuggerUnit)
import GHC.Unit.Env
import qualified Data.Foldable as Foldable
import GHC.Driver.DynFlags (ways)
import GHC.Platform.Ways (addWay, Way (..), hostIsDynamic)
import GHC.Unit.Module.Graph
import qualified GHC.Driver.Ppr as Utils
import GHC.Unit.Home.PackageTable (hptCollectObjects)

instance Show UnitId where
  show = Utils.showPprUnsafe . ppr

deriving instance Show ModuleGraphNode
deriving instance Show ModuleNodeEdge
deriving instance Show ModuleNodeInfo
instance Show ModSummary where
  show = Utils.showPprUnsafe . ppr
instance Show ModNodeKeyWithUid where
  show = Utils.showPprUnsafe . ppr
instance Show NodeKey where
  show = Utils.showPprUnsafe . ppr
instance Show InstantiatedUnit where
  show u = Utils.showPprUnsafe $ ppr $ instUnitInstanceOf u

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
                  -- df <- GHC.getSessionDynFlags
                  -- logger' <- GHC.getLogger
                  -- (df',_,_) <- GHC.parseDynamicFlags logger' df (map GHC.noLoc drcExtraGhcArgs)
                  -- GHC.setSessionDynFlags df'
                  env <- GHC.getSession
                  let dflags0 = hsc_dflags env
                  liftIO $ putStrLn $ "WAYS" ++ show (ways dflags0)
                  GHC.setSession $ hscSetFlags (dflags0 {targetWays_ = Set.singleton WayDyn}) env
                  loadMakeState state
                  hug <- hsc_HUG <$> GHC.getSession
                  let logg = (beLogger logger)
                  forM_ (HUG.allUnits hug) $ \ uid -> do
                     objs <- maybe (pure []) liftIO $ hptCollectObjects . homeUnitEnv_hpt <$> HUG.lookupHugUnitId uid hug
                     liftIO $ logg.debugD $ ppr uid <+> ppr objs
                  ModuleGraph{..} <- GHC.getModuleGraph
                  liftIO $ logg.debugD (text "MG" <+> text (show mg_mss))
                  fixActiveUnit
                  liftIO $ print ("DYNAMIC"::String,hostIsDynamic)
                  debug logger
              wenv = Env { log = beLogger logger
                        , state
                        , args = emptyArgs $ Map.fromList e
                        }
            void $ runSession wenv $ \ _extraArgs -> do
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
    fixActiveUnit = do
      hsc_env <- GHC.getSession
      let hug = hsc_HUG hsc_env
      let allUnits = HUG.allUnits hug
      let active = hscActiveUnitId hsc_env
      -- unless (Set.member active allUnits) $ do
      exposeModGraphUnitsInInteractiveGhcDebuggerUnit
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
        liftIO $ gpwLog.debugD $ text "ACTIVE UNIT" <+> ppr (hscActiveUnitId hsc_env)
        hug_dflags <- fmap homeUnitEnv_dflags . Foldable.toList . hsc_HUG <$> GHC.getSession
        let uways = map (\ df -> ppr (GHC.homeUnitId_ df) <+> text (show $ ways df) ) hug_dflags
        liftIO $ gpwLog.debugD $ text "WAYS" <+> ppr uways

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
