{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE CPP #-}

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
import GHC (DynFlags(..))
import GHC.Plugins(hscSetFlags, HscEnv (..))
import GHC.Utils.Logger (defaultLogActionWithHandles)
import Colog.Core
import Development.Debug.Adapter.Handles (handleLogger)
import Development.Debug.Adapter.Server
import Development.Debug.Adapter.Init (DAPServerConf(..))
import Development.Debug.Session.Setup
import GHC.Debugger.Utils (showSDocUnsafe)
import qualified Data.Set as Set
import GHC.Debugger.Session (exposeModGraphUnitsInInteractiveGhcDebuggerUnit)
import GHC.Platform.Ways (Way (..))
import qualified GHC.Driver.Monad as GHCS

#if defined(DEBUG)
import qualified GHC
import Control.Monad.IO.Class (liftIO)
import Control.Monad (forM_)
import GHC (DynFlags(..), moduleUnit, ModSummary)
import qualified GHC.Data.EnumSet as EnumSet
import Data.Maybe
import GHC.Plugins (hsc_HUG, text, IsLine ((<+>)), HscEnv (hsc_dflags), hscActiveUnitId, hscSetFlags, InstantiatedUnit(..), GenInstantiatedUnit (instUnitInstanceOf), UnitId, PkgDbRef(..), UnitState(..), nonDetKeysUniqSet, closeUnitDeps)
import qualified GHC.Unit.Home.Graph as HUG
import GHC.Unit.Home.ModInfo
import GHC.Linker.Types
import GHC.Debugger.Utils (ppr)
import GHC.Debugger.Utils qualified as Utils
import GHC.Runtime.Debugger.Breakpoints (makeModuleLineMap)
import GHC.Unit.Env
import qualified Data.Foldable as Foldable
import GHC.Driver.DynFlags (ways, PackageDBFlag(..))
import GHC.Platform.Ways (hostIsDynamic)
import GHC.Unit.Module.Graph
import GHC.Unit.Home.PackageTable (hptCollectObjects)
import GHC.Types.Unique.Map (nonDetKeysUniqMap)
import qualified GHC.Data.Maybe as ME
import GHC.Unit (toUnitId)
#endif

runHDBDAPServer
  :: MVar WorkerState
  -> (LogAction IO (WithSeverity SessionSetupLog) -> DebugRunnerConf -> IO ())
  -> Maybe TraceId -> FilePath -> Int -> IO ()
runHDBDAPServer state ensureUnits _traceId hdbPath0 port = do
  hdbPath <- makeAbsolute hdbPath0
  cwd <- getCurrentDirectory
  putStrLn $ "HDBDAP" ++ show (cwd,hdbPath)
  dapServerConfig <- getConfig port
  let conf = DAPServerConf
        { hdbProgram = hdbPath
        , getDebugRunner
        , dapServerConfig
        }
  LogAction handlelogger' <- handleLogger stdout
  let handlelogger = LogAction $ (>> hFlush stdout) . handlelogger'
  let logAct =
        logDAPLog (defaultLogActionWithHandles stdout stdout)
                  handlelogger
                  Debug -- TODO: parameter
  runHDBServer logAct conf
  where
    mkEnv logger = do
      args <- emptyArgs . Map.fromList <$> getEnvironment
      pure Env { log = beLogger logger, .. }
    getDebugRunner logger drc@DebugRunnerConf{drcProjectRoot,drcEntryFile = _,drcExtraGhcArgs} = do

        -- Callback ensuring the necessary units are loaded.
        ensureUnits logger drc

        let
          ghcI = GhcInvocation
              { gi_libdir = ""
              , gi_units = []
              , gi_args = []
              }
        return $ Right . (ghcI,) $ \session ->  do
            wenv <- mkEnv logger
            void $ runSession wenv $ \ _extraArgs -> do
              session drcProjectRoot drcExtraGhcArgs $ do
                GHCS.modifySession $ \env ->
                  hscSetFlags ((hsc_dflags env) {targetWays_ = Set.singleton WayDyn}) env
                -- Loads any units from the worker state.
                loadMakeState state
                -- We need to override the default `main` unit, which likely doesn't exist.
                exposeModGraphUnitsInInteractiveGhcDebuggerUnit
              pure Nothing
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


#if defined(DEBUG)
    debug logger = do
        hug <- hsc_HUG <$> GHC.getSession
        let logg = (beLogger logger)
        forM_ (HUG.allUnits hug) $ \ uid -> do
          Just unit <- pure $ (HUG.lookupHugUnitId uid hug :: Maybe HomeUnitEnv)
          objs <- liftIO $ hptCollectObjects . homeUnitEnv_hpt $ unit
          liftIO $ logg.debugD $ ppr uid <+> ppr objs
          liftIO $ logg.debugD $ text "packageFlags" <+> ppr uid <+> ppr (packageFlags unit.homeUnitEnv_dflags)
          liftIO $ logg.debugD $ text "packageDBFlags" <+> ppr uid <+> text (show $ packageDBFlags unit.homeUnitEnv_dflags)
          liftIO $ logg.debugD $ text "unitDBs" <+> ppr uid <+> ppr (unit.homeUnitEnv_unit_dbs)
          let us = unit.homeUnitEnv_units :: UnitState
          liftIO $ logg.debugD $ text "unitInfoMap" <+> ppr uid <+> ppr (nonDetKeysUniqMap $ us.unitInfoMap)
          liftIO $ logg.debugD $ text "preloadClosure" <+> ppr uid <+> ppr (nonDetKeysUniqSet $ us.preloadClosure)
          liftIO $ logg.debugD $ text "explicitUnits" <+> ppr uid <+> ppr (us.explicitUnits)
          liftIO $ logg.debugD $ text "preloadUnits" <+> ppr uid <+> ppr (us.preloadUnits)
          ab <- pure $ closeUnitDeps us.unitInfoMap [(toUnitId dep,Just uid) | (dep,_) <- us.explicitUnits ]
          case ab of
            ME.Succeeded xs -> do
              liftIO $ logg.debugD $ text "my preloadUnits" <+> ppr uid <+> ppr xs
            _ -> return ()
        ModuleGraph{..} <- GHC.getModuleGraph
        liftIO $ logg.debugD (text "MG" <+> text (show mg_mss))
        liftIO $ print ("DYNAMIC"::String,hostIsDynamic)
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

deriving instance Show PackageDBFlag
deriving instance Show PkgDbRef
#endif