{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}

import Control.Exception (IOException, displayException, evaluate, finally, fromException, mask, mask_, onException, try)
import Control.Concurrent (ThreadId, forkIO, threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar)
import Control.Monad (forM, forM_, forever, void, when)
import Control.Monad.IO.Class
import Data.Aeson (toJSON)
import Data.Char (ord)
import Data.List (find)
import Data.IORef
import qualified Data.HashMap.Strict as HM
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Sequence (Seq, ViewL(..), (|>))
import Data.Version (showVersion)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>), dropTrailingPathSeparator, takeFileName)
import qualified System.FSNotify as FS
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

import Language.LSP.Protocol.Message
import Language.LSP.Protocol.Types hiding (Diagnostic, Position)
import qualified Language.LSP.Protocol.Types as LSP
import Language.LSP.Server

import qualified Acton.Compile as Compile
import qualified Acton.CommandLineParser as C
import qualified Acton.Completion as Completion
import qualified Acton.Embed as Embed
import qualified Acton.Env as Env
import qualified Acton.Project as Project
import qualified Acton.SourceProvider as Source
import qualified Acton.Syntax as S
import qualified InterfaceFiles
import qualified Paths_lsp_server_acton
import Utils (trySync)

import Error.Diagnose (Diagnostic)
import Error.Diagnose.Diagnostic (reportsOf)
import Error.Diagnose.Report (Marker(..), Note(..), Report(Warn, Err))
import Error.Diagnose.Position (Position(..))


type OverlayMap = HM.HashMap FilePath Source.SourceSnapshot
type UriMap = HM.HashMap FilePath Uri
type BackgroundCompilerLockMap = HM.HashMap FilePath Project.BackgroundCompilerLock
type BackgroundCompilerWarned = HM.HashMap FilePath ()
type CompletionStateMap = HM.HashMap FilePath CompletionState
type CompletionEnvCacheMap = HM.HashMap FilePath CompletionEnvCache
type ProjectBuildCacheMap = HM.HashMap FilePath ProjectBuildCache
type ProjectWatcherMap = HM.HashMap (FilePath, FilePath) ThreadId
type EmbeddedWatchMap = HM.HashMap FilePath (Set.Set FilePath, Set.Set FilePath)

data CompletionState = CompletionState
  { completionEnv :: Env.Env0
  , completionSearchPath :: [FilePath]
  , completionModuleName :: S.ModName
  , completionStateGen :: Int
  }

data CompletionEnvCache = CompletionEnvCache
  { cachedCompletionStateGen :: Int
  , cachedCompletionImportKey :: String
  , cachedCompletionEnv :: Env.Env0
  }

data ProjectBuildCache = ProjectBuildCache
  { cachedCompileContext :: Compile.CompileContext
  , cachedProjectMap :: M.Map FilePath Project.ProjCtx
  , cachedGlobalTasks :: [Compile.GlobalTask]
  , cachedDerivedSources :: M.Map FilePath InterfaceFiles.SourceFileMeta  -- derivedSources of the projects when the cache was made
  }

data PlanOrigin = PlanFromCache | PlanFromDiscovery deriving (Eq, Show)

data LspProgress = LspProgress
  { lspProgressToken :: ProgressToken
  , lspProgressQueue :: IORef (Seq T.Text)
  , lspProgressSignal :: MVar ()
  }

-- | Debounce delay (microseconds) before recompiling on edits.
debounceMicros :: Int
debounceMicros = 200000

progressIntervalMicros :: Int
progressIntervalMicros = 250000

progressQueueLimit :: Int
progressQueueLimit = 100

{-# NOINLINE overlaysRef #-}
-- | Global in-memory buffer map used as a source overlay.
overlaysRef :: IORef OverlayMap
overlaysRef = unsafePerformIO (newIORef HM.empty)

{-# NOINLINE uriByPathRef #-}
-- | Map canonical paths to the client-provided URIs for diagnostics.
uriByPathRef :: IORef UriMap
uriByPathRef = unsafePerformIO (newIORef HM.empty)

{-# NOINLINE backgroundCompilerLocksRef #-}
-- | Map project roots to held background-compiler locks.
backgroundCompilerLocksRef :: IORef BackgroundCompilerLockMap
backgroundCompilerLocksRef = unsafePerformIO (newIORef HM.empty)

{-# NOINLINE backgroundCompilerWarnedRef #-}
-- | Remember which projects have already warned about another background compiler.
backgroundCompilerWarnedRef :: IORef BackgroundCompilerWarned
backgroundCompilerWarnedRef = unsafePerformIO (newIORef HM.empty)

{-# NOINLINE completionStatesRef #-}
-- | Latest successful front-end environment for member completion.
completionStatesRef :: IORef CompletionStateMap
completionStatesRef = unsafePerformIO (newIORef HM.empty)

{-# NOINLINE completionEnvCacheRef #-}
completionEnvCacheRef :: IORef CompletionEnvCacheMap
completionEnvCacheRef = unsafePerformIO (newIORef HM.empty)

{-# NOINLINE projectBuildCachesRef #-}
projectBuildCachesRef :: IORef ProjectBuildCacheMap
projectBuildCachesRef = unsafePerformIO (newIORef HM.empty)

{-# NOINLINE projectWatchersRef #-}
projectWatchersRef :: IORef ProjectWatcherMap
projectWatchersRef = unsafePerformIO (newIORef HM.empty)

{-# NOINLINE embeddedWatchesRef #-}
-- | For each root project, the paths at which a file system event tells of
-- a change to an embedded file, and the directories that are watched for
-- such events.
embeddedWatchesRef :: IORef EmbeddedWatchMap
embeddedWatchesRef = unsafePerformIO (newIORef HM.empty)

{-# NOINLINE embeddedWatchManager #-}
-- | The file system watch of the directories that hold embedded files.
embeddedWatchManager :: FS.WatchManager
embeddedWatchManager = unsafePerformIO FS.startManager

{-# NOINLINE compileScheduler #-}
-- | Shared compile scheduler for LSP events and back jobs.  One scheduler
-- builds every project root this server serves: they share one module
-- cache and one Build.act stamp.  So two checkouts of one project read
-- each other's remembered hashes, and a fresh plan of one root fetches
-- the dependencies again and plans in full after a plan of another root
-- that completed a fetch of a Build.act with a different modification time.
compileScheduler :: Compile.CompileScheduler
compileScheduler = unsafePerformIO (Compile.newCompileScheduler lspGlobalOpts)

-- | Global compiler options for the LSP server (quiet, no color), naming
-- this build of the compiler by its version, which acton of the same build
-- shares: the two read and write the same out/ directory.
lspGlobalOpts :: C.GlobalOptions
lspGlobalOpts =
  C.defaultGlobalOptions
    { C.color = C.Never
    , C.quiet = True
    , C.noProgress = True
    , C.compilerIdentity = showVersion Paths_lsp_server_acton.version
    }

-- | Compile options for LSP runs (front passes only, no final build).
lspCompileOpts :: C.CompileOptions
lspCompileOpts =
  C.defaultCompileOptions
    { C.skip_build = True
    , C.only_build = False
    , C.test = False
    }


-- | SourceProvider that reads overlays first, then falls back to disk.
overlaySourceProvider :: IORef OverlayMap -> Source.SourceProvider
overlaySourceProvider ref =
  let disk = Source.diskSourceProvider
  in Source.SourceProvider
       { Source.spReadOverlay = \path -> HM.lookup path <$> readIORef ref
       , Source.spReadFile = Source.spReadFile disk
       , Source.spGetModTime = Source.spGetModTime disk
       }

-- | Update the in-memory overlay for a document.
updateOverlay :: FilePath -> T.Text -> IO ()
updateOverlay path txt =
  let snap = Source.SourceSnapshot
        { Source.ssText = T.unpack txt
        , Source.ssBytes = TE.encodeUtf8 txt
        }
  in atomicModifyIORef' overlaysRef $ \m -> (HM.insert path snap m, ())

-- | Remove a document overlay when it closes.
removeOverlay :: FilePath -> IO ()
removeOverlay path =
  atomicModifyIORef' overlaysRef $ \m -> (HM.delete path m, ())

-- | Publish diagnostics for a file to the LSP client.
publishDiagnosticsFor :: FilePath -> [LSP.Diagnostic] -> LspM () ()
publishDiagnosticsFor path diags = do
  uri <- liftIO $ lookupUri path
  sendNotification SMethod_TextDocumentPublishDiagnostics (PublishDiagnosticsParams uri Nothing diags)
rememberUri :: FilePath -> Uri -> IO ()
rememberUri path uri =
  atomicModifyIORef' uriByPathRef $ \m -> (HM.insert path uri m, ())

forgetUri :: FilePath -> IO ()
forgetUri path =
  atomicModifyIORef' uriByPathRef $ \m -> (HM.delete path m, ())

lookupUri :: FilePath -> IO Uri
lookupUri path = do
  m <- readIORef uriByPathRef
  return (fromMaybe (filePathToUri path) (HM.lookup path m))

-- | Take the long-running compiler lock of a project root unless the server
-- holds it. The lock is taken and recorded masked, so a cancel of the run
-- leaves none that releaseBackgroundCompilerLocks does not release.
ensureBackgroundCompilerLock :: FilePath -> IO Bool
ensureBackgroundCompilerLock projRoot = do
  locks <- readIORef backgroundCompilerLocksRef
  case HM.lookup projRoot locks of
    Just _ -> return True
    Nothing -> mask_ $ do
      mlock <- Project.tryBackgroundCompilerLock projRoot
      case mlock of
        Nothing -> return False
        Just lock -> do
          atomicModifyIORef' backgroundCompilerLocksRef $ \m -> (HM.insert projRoot lock m, ())
          atomicModifyIORef' backgroundCompilerWarnedRef $ \m -> (HM.delete projRoot m, ())
          return True

releaseBackgroundCompilerLocks :: IO ()
releaseBackgroundCompilerLocks = do
  locks <- readIORef backgroundCompilerLocksRef
  forM_ (HM.elems locks) Project.releaseBackgroundCompilerLock
  writeIORef backgroundCompilerLocksRef HM.empty

rememberCompletionStates :: Int -> Compile.CompilePlan -> Env.Env0 -> IO ()
rememberCompletionStates gen plan env = do
  entries <- forM (Compile.cpGlobalTasks plan) $ \t -> do
    let paths = Compile.gtPaths t
        mn = Compile.tkMod (Compile.gtKey t)
    path <- Project.normalizePathSafe (Compile.taskSourceFile t)
    return (path, CompletionState env (Project.searchPath paths) mn gen)
  atomicModifyIORef' completionStatesRef $ \m ->
    (foldr (uncurry HM.insert) m entries, ())

lookupCompletionState :: FilePath -> IO (Maybe CompletionState)
lookupCompletionState path = HM.lookup path <$> readIORef completionStatesRef

cacheCompletionState :: FilePath -> CompletionState -> IO ()
cacheCompletionState path state =
  atomicModifyIORef' completionStatesRef $ \m -> (HM.insert path state m, ())

loadDiskCompletionState :: FilePath -> IO CompletionState
loadDiskCompletionState path = do
  (paths, mn) <- Project.findPaths path lspCompileOpts
  env <- Env.initEnv (Project.sysTypes paths) False
  return CompletionState
    { completionEnv = env
    , completionSearchPath = Project.searchPath paths
    , completionModuleName = mn
    , completionStateGen = 0
    }

loadCompletionStateFor :: FilePath -> IO (Maybe CompletionState)
loadCompletionStateFor path = do
  mstate <- lookupCompletionState path
  case mstate of
    Just state -> return (Just state)
    Nothing -> do
      res <- trySync (loadDiskCompletionState path)
      case res of
        Right state -> do
          cacheCompletionState path state
          return (Just state)
        Left _ ->
          return Nothing

cacheCompilePlan :: Compile.CompilePlan -> IO ()
cacheCompilePlan plan = do
  let ctx = Compile.cpContext plan
      rootProj = Compile.ccRootProj ctx
  derived <- derivedSources ctx (Compile.cpProjMap plan)
  let cache = ProjectBuildCache
        { cachedCompileContext = ctx
        , cachedProjectMap = Compile.cpProjMap plan
        , cachedGlobalTasks = Compile.cpGlobalTasks plan
        , cachedDerivedSources = derived
        }
  atomicModifyIORef' projectBuildCachesRef $ \m ->
    (HM.insert rootProj cache m, ())
  ensureProjectWatchers rootProj (M.keys (Compile.cpProjMap plan))

invalidateProjectCache :: FilePath -> IO ()
invalidateProjectCache rootProj = do
  atomicModifyIORef' projectBuildCachesRef $ \m ->
    (HM.delete rootProj m, ())
  invalidateCompletionEnvCache

ensureProjectWatchers :: FilePath -> [FilePath] -> IO ()
ensureProjectWatchers rootProj roots =
  forM_ roots $ \watchedRoot -> do
    let key = (rootProj, watchedRoot)
    existing <- HM.lookup key <$> readIORef projectWatchersRef
    case existing of
      Just _ -> return ()
      Nothing -> do
        tid <- forkIO (watchProjectShape rootProj watchedRoot)
        atomicModifyIORef' projectWatchersRef $ \m ->
          (HM.insert key tid m, ())

watchProjectShape :: FilePath -> FilePath -> IO ()
watchProjectShape rootProj watchedRoot =
  FS.withManager $ \mgr -> do
    let srcRoot = Project.projectSrcDir watchedRoot
        invalidate _ = invalidateProjectCache rootProj
        isActEvent ev = Project.isActFile (FS.eventPath ev)
        isBuildActEvent ev = takeFileName (FS.eventPath ev) == "Build.act"
    srcExists <- doesDirectoryExist srcRoot
    when srcExists $
      void $ FS.watchTree mgr srcRoot isActEvent invalidate
    void $ FS.watchDir mgr watchedRoot isBuildActEvent invalidate
    forever $ threadDelay maxBound

-- | Watch the files that a plan looked at for embed (Compile.embeddedPaths).
-- An event that tells of a change to one of them, or to a directory on the
-- way to one, drops the cached plan of the root project, so that the next
-- compile looks at the embedded files of every module again.  The event
-- starts no compile.  The directories that hold these paths
-- (Embed.watchDirectories) are watched unless they are already.  A watched
-- directory that is removed is forgotten where the system tells of it, so
-- that the directory that takes its place is watched after a later compile.
-- A directory that cannot be watched is named on the standard error of the
-- server and tried again after the next compile.  A plan from the cache
-- looks only at the embedded files of the modules that it compiles, so the
-- paths of the plans before it stay.
ensureEmbeddedWatchers :: Compile.CompilePlan -> IO ()
ensureEmbeddedWatchers plan = do
  places <- M.keysSet <$> Compile.embeddedPaths plan
  dirs <- Embed.watchDirectories places
  fresh <- atomicModifyIORef' embeddedWatchesRef $ \m ->
    let (known, watched) = watchOf m
    in (HM.insert rootProj (Set.union known places, Set.union watched dirs) m, dirs Set.\\ watched)
  forM_ (Set.toList fresh) $ \dir -> do
    started <- try $ watch embeddedWatchManager dir (const True) $ \ev -> do
      case ev of
        FS.WatchedDirectoryRemoved{} -> forget dir
        _ -> return ()
      (known, _) <- watchOf <$> readIORef embeddedWatchesRef
      -- An event can name a directory with a separator at its end.
      when (Set.member (dropTrailingPathSeparator (FS.eventPath ev)) known) $
        invalidateProjectCache rootProj
    case started of
      Left e -> forget dir >> hPutStrLn stderr (Embed.cannotBeWatched dir e)
      Right _ -> return ()
  where
    rootProj = Compile.ccRootProj (Compile.cpContext plan)
    watchOf = HM.lookupDefault (Set.empty, Set.empty) rootProj
    watch = if Embed.watchesTrees then FS.watchTree else FS.watchDir
    forget dir = atomicModifyIORef' embeddedWatchesRef $ \m ->
      (HM.adjust (\(known, watched) -> (known, Set.delete dir watched)) rootProj m, ())

-- | The stat of the source file of every derived module of the projects of
-- a build.  A scratch build has no derived modules, and its root is the
-- working directory of the server, which can be a project that has some.
-- A file that is gone when it is looked at is left out.
derivedSources :: Compile.CompileContext -> M.Map FilePath Project.ProjCtx -> IO (M.Map FilePath InterfaceFiles.SourceFileMeta)
derivedSources ctx projects
  | Project.isTmp (Compile.ccPathsRoot ctx) = return M.empty
  | otherwise = M.fromList . concat <$> forM (M.keys projects) (\root -> do
      names <- Project.derivedModuleNames root
      catMaybes <$> forM (map (Project.derivedModuleFile root) (Set.toList names)) (\file ->
        either (const Nothing) (Just . (,) file) <$> (try (Compile.readSourceFileMeta file) :: IO (Either IOException InterfaceFiles.SourceFileMeta))))

-- | Whether the source file of every derived module of the projects of the
-- cache is the file that was there when the cache was made.  A build adds,
-- removes and writes source files under out/derived/src, and no watch
-- tells of it.
derivedModulesAsCached :: ProjectBuildCache -> IO Bool
derivedModulesAsCached cache =
  (== cachedDerivedSources cache) <$> derivedSources (cachedCompileContext cache) (cachedProjectMap cache)

prepareLspCompilePlan
  :: Source.SourceProvider
  -> C.GlobalOptions
  -> C.CompileOptions
  -> ([FilePath] -> IO ())
  -> FilePath
  -> LspM () (Either String (PlanOrigin, Compile.CompilePlan))
prepareLspCompilePlan sp gopts opts lockDependencies path = do
  planE <- liftIO (trySync $ do
    ctx0 <- Compile.prepareCompileContext opts [path]
    let ctx = ctx0 { Compile.ccLockDependencies = lockDependencies }
    path' <- Project.normalizePathSafe path
    mcache <- HM.lookup (Compile.ccRootProj ctx) <$> readIORef projectBuildCachesRef
    case mcache of
      Just cache
        | Compile.ccBuildStamp (cachedCompileContext cache) == Compile.ccBuildStamp ctx -> do
            asCached <- derivedModulesAsCached cache
            mplan <- if asCached then compilePlanFromCache ctx request path' cache else return Nothing
            case mplan of
              Just plan -> return (PlanFromCache, plan)
              Nothing -> freshPlan ctx
      _ -> freshPlan ctx
    )
  case planE of
    Left err ->
      case fromException err of
        Just (Project.ProjectError msg) -> return (Left msg)
        Nothing -> return (Left (displayException err))
    Right plan -> return (Right plan)
  where
    request = Compile.PlanRequest [path] Compile.SelectedFiles (Just [path])
    freshPlan ctx = do
      plan <- Compile.prepareCompilePlan sp gopts compileScheduler ctx request
      cacheCompilePlan plan
      return (PlanFromDiscovery, plan)

-- | Plan an edit from the cached project: the edited module is read again
-- and every other module is taken from the cache.  Nothing when the edited
-- source file no longer exists, when the cache does not hold the module or
-- when the module's imports changed.  The plan made then prunes the outputs
-- of a deleted source before it discovers the modules again.
compilePlanFromCache :: Compile.CompileContext -> Compile.PlanRequest -> FilePath -> ProjectBuildCache -> IO (Maybe Compile.CompilePlan)
compilePlanFromCache ctx request changedPath cache = do
  exists <- doesFileExist changedPath
  refreshed <- if exists
    then refreshChangedGlobalTask changedPath ctx cache
    else return Nothing
  case refreshed of
    Nothing -> return Nothing
    Just globalTasks -> do
      let projects = cachedProjectMap cache
          cache' = cache
            { cachedCompileContext = ctx
            , cachedGlobalTasks = globalTasks
            }
      plan <- Compile.selectPlan ctx projects globalTasks request
      -- A watcher that dropped the cache while this plan was made has the
      -- last word: the cache is not put back.
      atomicModifyIORef' projectBuildCachesRef $ \m ->
        (HM.adjust (const cache') (Compile.ccRootProj ctx) m, ())
      return (Just plan)

refreshChangedGlobalTask
  :: FilePath
  -> Compile.CompileContext
  -> ProjectBuildCache
  -> IO (Maybe [Compile.GlobalTask])
refreshChangedGlobalTask changedPath ctx cache =
  case find isChanged (cachedGlobalTasks cache) of
    Nothing -> return Nothing
    Just old -> do
      newTask <- Compile.readModuleTask
        (overlaySourceProvider overlaysRef)
        lspGlobalOpts
        (Compile.ccOpts ctx)
        (Compile.ccFiles ctx)
        (Compile.gtPaths old)
        (Compile.tkMod (Compile.gtKey old))
        changedPath
      let new = old { Compile.gtTask = newTask }
      if Compile.importsOf newTask /= Compile.importsOf (Compile.gtTask old)
        then return Nothing
        else return (Just [ if Compile.gtKey t == Compile.gtKey old then new else t | t <- cachedGlobalTasks cache ])
  where
    isChanged t = Compile.taskSourceFile t == changedPath

progressToken :: Int -> FilePath -> ProgressToken
progressToken gen path =
  ProgressToken (InR (T.pack ("acton-lsp-" ++ show gen ++ "-" ++ takeFileName path)))

newLspProgress :: Int -> FilePath -> IO LspProgress
newLspProgress gen path =
  LspProgress (progressToken gen path) <$> newIORef Seq.empty <*> newEmptyMVar

-- | Send the queued messages of a progress, one per progressIntervalMicros.
reportQueuedProgress :: LanguageContextEnv () -> LspProgress -> IO ()
reportQueuedProgress env progress =
    forever $ takeMVar (lspProgressSignal progress) >> drain
  where
    dequeue = atomicModifyIORef' (lspProgressQueue progress) $ \msgs ->
      case Seq.viewl msgs of
        EmptyL -> (msgs, Nothing)
        msg :< rest -> (rest, Just msg)
    drain = do
      mmsg <- dequeue
      case mmsg of
        Nothing -> return ()
        Just msg -> do
          runLspT env $ progressReportToken (lspProgressToken progress) msg Nothing
          threadDelay progressIntervalMicros
          drain

-- | Create the progress on the client and begin it.
beginLspProgress :: LspProgress -> FilePath -> LspM () ()
beginLspProgress progress path = do
  void $ sendRequest SMethod_WindowWorkDoneProgressCreate
    (WorkDoneProgressCreateParams (lspProgressToken progress))
    (\_ -> pure ())
  progressBegin progress (T.pack ("Acton: " ++ takeFileName path)) "Preparing diagnostics and completion"

progressBegin :: LspProgress -> T.Text -> T.Text -> LspM () ()
progressBegin progress title msg =
  sendNotification SMethod_Progress $
    ProgressParams (lspProgressToken progress) $
      toJSON (WorkDoneProgressBegin AString title (Just False) (Just msg) Nothing)

progressReportToken :: ProgressToken -> T.Text -> Maybe Int -> LspM () ()
progressReportToken token msg pct =
  sendNotification SMethod_Progress $
    ProgressParams token $
      toJSON (WorkDoneProgressReport AString (Just False) (Just msg) (fromIntegral <$> pct))

progressReport :: LspProgress -> T.Text -> Maybe Int -> LspM () ()
progressReport progress =
  progressReportToken (lspProgressToken progress)

clearProgressQueue :: LspProgress -> LspM () ()
clearProgressQueue progress =
  liftIO $ writeIORef (lspProgressQueue progress) Seq.empty

progressReportImmediate :: LspProgress -> T.Text -> Maybe Int -> LspM () ()
progressReportImmediate progress msg pct = do
  clearProgressQueue progress
  progressReport progress msg pct

progressReportQueued :: LspProgress -> T.Text -> LspM () ()
progressReportQueued progress msg =
  liftIO $ do
    atomicModifyIORef' (lspProgressQueue progress) $ \msgs ->
      let msgs' = msgs |> msg
      in (dropOldestProgress msgs', ())
    void $ tryPutMVar (lspProgressSignal progress) ()

dropOldestProgress :: Seq T.Text -> Seq T.Text
dropOldestProgress msgs =
  Seq.drop (max 0 (Seq.length msgs - progressQueueLimit)) msgs

progressEnd :: LspProgress -> T.Text -> LspM () ()
progressEnd progress msg =
  sendNotification SMethod_Progress $
    ProgressParams (lspProgressToken progress) $
      toJSON (WorkDoneProgressEnd AString (Just msg))

-- | The key's full module name, its project's name in front included.
keyModuleName :: Compile.TaskKey -> String
keyModuleName = S.modNameToString . Compile.tkMod

frontProgressMessage :: Compile.GlobalTask -> Compile.FrontPassProgress -> T.Text
frontProgressMessage task p =
  T.pack $
    passName (Compile.fppPass p) ++ " " ++ keyModuleName (Compile.gtKey task) ++ current
  where
    current =
      case Compile.fppCurrent p of
        Nothing -> ""
        Just label -> " (" ++ label ++ ")"
    passName Compile.FrontPassKinds = "Checking kinds for"
    passName Compile.FrontPassTypes = "Typechecking"
    passName Compile.FrontPassHash = "Hashing"

backProgressMessage :: Compile.BackJob -> Compile.BackJobResult -> T.Text
backProgressMessage job result =
  T.pack $
    case result of
      Compile.BackJobOk{} -> "Generated " ++ keyModuleName (Compile.bjKey job)
      Compile.BackJobFailed{} -> "Codegen failed for " ++ keyModuleName (Compile.bjKey job)

backPassProgressMessage :: Compile.BackJob -> Compile.BackPassProgress -> Maybe T.Text
backPassProgressMessage job p
  | Compile.bppEvent p == Compile.BackPassStarted =
      Just $
        T.pack ("Generating " ++ keyModuleName (Compile.bjKey job) ++ " (" ++ Compile.backPassName (Compile.bppPass p) ++ ")")
  | otherwise = Nothing

warnBackgroundCompilerLocked :: FilePath -> LspM () ()
warnBackgroundCompilerLocked projRoot = do
  first <- liftIO $ atomicModifyIORef' backgroundCompilerWarnedRef $ \m ->
    if HM.member projRoot m
      then (m, False)
      else (HM.insert projRoot () m, True)
  when first $
    sendNotification SMethod_WindowShowMessage
      (ShowMessageParams MessageType_Warning
        (T.pack ("Another long-running Acton compiler is already running in " ++ projRoot ++
                 "; LSP compilation is disabled until it exits.")))

-- | Run an action only if the compile generation is current.
whenCurrentGen :: Compile.Generation -> LspM () () -> LspM () ()
whenCurrentGen gen action = do
  current <- liftIO $ Compile.isCurrent gen
  when current action

-- | Show the client a compile error.
showCompileError :: String -> LspM () ()
showCompileError msg =
  sendNotification SMethod_WindowShowMessage
    (ShowMessageParams MessageType_Error (T.pack msg))

-- | Notify the client of a compile error for the current generation.
notifyCompileError :: Compile.Generation -> String -> LspM () ()
notifyCompileError gen = whenCurrentGen gen . showCompileError

-- | Convert Acton positions to LSP ranges with zero-based offsets.
reportRange :: Position -> Range
reportRange (Position (bl, bc) (el, ec) _) =
  let l0 = max 0 (bl - 1)
      c0 = max 0 (bc - 1)
      l1 = max 0 (el - 1)
      c1 = max 0 (ec - 1)
      endC = max c1 (c0 + 1)
  in mkRange (fromIntegral l0) (fromIntegral c0) (fromIntegral l1) (fromIntegral endC)

-- | Select a primary marker position for a diagnostic.
pickPosition :: [(Position, Marker msg)] -> Maybe Position
pickPosition markers =
  case [pos | (pos, This _) <- markers] of
    (p:_) -> Just p
    [] -> fmap fst (listToMaybe markers)

-- | Render notes and hints into a diagnostic message.
notesText :: [Note String] -> String
notesText [] = ""
notesText ns = "\n" ++ unlines (map noteLine ns)
  where
    noteLine (Hint h) = "Hint: " ++ h
    noteLine (Note n) = "Note: " ++ n

-- | Translate an Acton report into an LSP diagnostic.
reportToLsp :: Report String -> LSP.Diagnostic
reportToLsp rep =
  let (sev, msg, markers, notes) = case rep of
        Err _ m ms ns -> (DiagnosticSeverity_Error, m, ms, ns)
        Warn _ m ms ns -> (DiagnosticSeverity_Warning, m, ms, ns)
      pos = pickPosition markers
      range = maybe (mkRange 0 0 0 0) reportRange pos
      fullMsg = T.pack (msg ++ notesText notes)
  in LSP.Diagnostic
       { _range = range
       , _severity = Just sev
       , _code = Nothing
       , _codeDescription = Nothing
       , _source = Just "acton"
       , _message = fullMsg
       , _tags = Nothing
       , _relatedInformation = Nothing
       , _data_ = Nothing
       }

-- | Convert Diagnose diagnostics to LSP diagnostics.
lspDiagnosticsFrom :: [Diagnostic String] -> [LSP.Diagnostic]
lspDiagnosticsFrom diags = concatMap (map reportToLsp . reportsOf) diags

-- | Prepare a compile plan for a file, run it, and publish diagnostics. The
-- progress begins under a mask and ends however the run ends, once the
-- worker that sends its queued reports has stopped.
runCompile :: Compile.Generation -> FilePath -> LspM () ()
runCompile gen path = do
  env <- getLspEnv
  progress <- liftIO $ newLspProgress (Compile.generationNumber gen) path
  let body = do
        let gopts = lspGlobalOpts
            opts = lspCompileOpts
            sp = overlaySourceProvider overlaysRef
        rootProj <- liftIO $ resolveCompileRoot path opts
        lockOk <- liftIO $ ensureBackgroundCompilerLock rootProj
        if lockOk
          then do
            progressReportImmediate progress "Running Acton front passes" Nothing
            ok <- planAndCompile gen rootProj path sp gopts opts progress
            return (if ok then "Acton ready" else "Acton failed")
          else do
            progressReportImmediate progress "Waiting for another Acton compiler for this project" Nothing
            whenCurrentGen gen $ warnBackgroundCompilerLocked rootProj
            return "Acton blocked by another compiler"
      end = runLspT env . progressEnd progress
  liftIO $ mask $ \restore -> do
    runLspT env (beginLspProgress progress path)
    msg <- restore (withAsync (reportQueuedProgress env progress) (const (runLspT env body)))
             `onException` end "Acton stopped"
    end msg

-- | Resolve the project root used for compile locking.
resolveCompileRoot :: FilePath -> C.CompileOptions -> IO FilePath
resolveCompileRoot path opts = do
  mproj <- Project.findProjectDir path
  case mproj of
    Just proj -> Project.normalizePathSafe proj
    Nothing -> do
      (paths, _) <- Project.findPaths path opts
      Project.normalizePathSafe (Project.projPath paths)

-- | Prepare and run a compile while holding the per-run project work lock.
planAndCompile :: Compile.Generation -> FilePath -> FilePath -> Source.SourceProvider -> C.GlobalOptions -> C.CompileOptions -> LspProgress -> LspM () Bool
planAndCompile gen rootProj path sp gopts opts progress = do
  env <- getLspEnv
  -- runCompilePlan calls onEvent only while gen is current, so publishFor
  -- and progressForQueued, which only onEvent uses, do not check it.
  -- progressFor also reports the plan and completion state, so it does.
  let publishFor t diags =
        runLspT env $
          publishDiagnosticsFor (Compile.taskSourceFile t) diags
      progressFor msg =
        runLspT env $ whenCurrentGen gen $
          progressReportImmediate progress msg Nothing
      progressForQueued msg =
        runLspT env $
          progressReportQueued progress msg
      onEvent event = case event of
        Compile.Diagnostics t diags ->
          publishFor t (lspDiagnosticsFrom diags)
        Compile.ParseStarted t ->
          progressForQueued (T.pack ("Parsing " ++ keyModuleName (Compile.gtKey t)))
        Compile.ParseFinished t _ ->
          progressForQueued (T.pack ("Parsed " ++ keyModuleName (Compile.gtKey t)))
        -- Reported at once, which also drops the queued messages.
        Compile.FrontStarted t ->
          progressFor (T.pack ("Checking " ++ keyModuleName (Compile.gtKey t)))
        Compile.FrontProgressed t p ->
          progressForQueued (frontProgressMessage t p)
        Compile.FrontFinished t (Just _) ->
          publishFor t [] >>
          progressForQueued (T.pack ("Checked " ++ keyModuleName (Compile.gtKey t)))
        Compile.BackStarted job ->
          progressForQueued (T.pack ("Generating " ++ keyModuleName (Compile.bjKey job)))
        Compile.BackProgressed job p ->
          forM_ (backPassProgressMessage job p) progressForQueued
        Compile.BackFinished job result ->
          progressForQueued (backProgressMessage job result)
        _ -> return ()
  progressReportImmediate progress "Preparing Acton project" Nothing
  -- A plan locks the dependency projects as soon as it knows them, a plan
  -- from the cache before the run, and the run holds them to its end.
  let waitForDependency dir = progressFor (T.pack ("Waiting for compiler lock in " ++ dir))
  compileRes <- liftIO $
    Project.withProjectLock rootProj $
      Project.withDependencyLocks $ \locks -> do
        let lockDependencies = Project.lockDependencies locks waitForDependency
        planE <- runLspT env $
          prepareLspCompilePlan sp gopts opts lockDependencies path
        case planE of
          Left msg ->
            return (Left msg)
          Right (origin, plan) -> do
            lockDependencies (Compile.planDependencyDirs plan)
            progressFor $
              case origin of
                PlanFromCache -> "Acton cached project ready"
                PlanFromDiscovery -> "Acton compile plan ready"
            -- Also after a run that the next edit stops: the cached plan
            -- trusts what this plan saw of the embedded files.
            runRes <- Compile.runCompilePlan sp gopts compileScheduler gen plan onEvent
                        `finally` ensureEmbeddedWatchers plan
            case runRes of
              Left err ->
                return (Left (Compile.compileFailureMessage err))
              Right (envAcc, _) -> do
                rememberCompletionStates (Compile.generationNumber gen) plan envAcc
                progressFor "Completion ready"
                backFailure <- Compile.waitBackJobs compileScheduler gen
                case backFailure of
                  Just failure ->
                    return (Left (Compile.backPassFailureMessage failure))
                  Nothing ->
                    return (Right ())
  case compileRes of
    Left msg -> notifyCompileError gen msg >> return False
    Right () -> return True

-- | Schedule a compile run with a debounce delay.  An exception that ends the
-- run is shown as a compile error, as acton watch logs it.
scheduleCompile :: Int -> FilePath -> LspM () ()
scheduleCompile delay path = do
  env <- getLspEnv
  void $ liftIO $ Compile.startCompile compileScheduler delay (runLspT env . showCompileError . displayException) $ \gen ->
    runLspT env (runCompile gen path)

-- | Convert an LSP position to a source offset. LSP columns are UTF-16 code
-- units; parser/source offsets are Haskell character offsets.
positionToOffset :: String -> LSP.Position -> Int
positionToOffset src (LSP.Position line character) =
  goLine (fromIntegral line) 0 src
  where
    targetCol = fromIntegral character

    goLine 0 off rest = off + columnOffset targetCol rest
    goLine _ off [] = off
    goLine n off (c:cs)
      | c == '\n' = goLine (n - 1) (off + 1) cs
      | otherwise = goLine n (off + 1) cs

    columnOffset 0 _ = 0
    columnOffset _ [] = 0
    columnOffset col (c:cs)
      | c == '\n' = 0
      | units > col = 0
      | otherwise = 1 + columnOffset (col - units) cs
      where units = if ord c > 0xffff then 2 else 1

completionKindToLsp :: Completion.CompletionKind -> CompletionItemKind
completionKindToLsp kind =
  case kind of
    Completion.CompletionField -> CompletionItemKind_Field
    Completion.CompletionMethod -> CompletionItemKind_Method
    Completion.CompletionProperty -> CompletionItemKind_Property
    Completion.CompletionValue -> CompletionItemKind_Value
    Completion.CompletionKeyword -> CompletionItemKind_Keyword

lspCompletionItem :: Completion.Completion -> CompletionItem
lspCompletionItem item =
  CompletionItem
    { _label = T.pack (Completion.completionLabel item)
    , _labelDetails = Nothing
    , _kind = Just (completionKindToLsp (Completion.completionKind item))
    , _tags = Nothing
    , _detail = T.pack <$> Completion.completionDetail item
    , _documentation = Nothing
    , _deprecated = Nothing
    , _preselect = Nothing
    , _sortText = Nothing
    , _filterText = Nothing
    , _insertText = completionInsertText item
    , _insertTextFormat = completionInsertTextFormat item
    , _insertTextMode = Nothing
    , _textEdit = Nothing
    , _textEditText = Nothing
    , _additionalTextEdits = Nothing
    , _commitCharacters = Nothing
    , _command = completionCommand item
    , _data_ = Nothing
    }

completionInsertText :: Completion.Completion -> Maybe T.Text
completionInsertText item =
  case Completion.completionKind item of
    Completion.CompletionMethod ->
      Just (T.pack (Completion.completionLabel item ++ "($0)"))
    Completion.CompletionKeyword ->
      Just (T.pack (Completion.completionLabel item ++ "$0"))
    _ -> Nothing

completionInsertTextFormat :: Completion.Completion -> Maybe InsertTextFormat
completionInsertTextFormat item =
  case Completion.completionKind item of
    Completion.CompletionMethod -> Just InsertTextFormat_Snippet
    Completion.CompletionKeyword -> Just InsertTextFormat_Snippet
    _ -> Nothing

completionCommand :: Completion.Completion -> Maybe Command
completionCommand item =
  case Completion.completionKind item of
    Completion.CompletionMethod ->
      Just Command
        { _title = "Trigger parameter hints"
        , _command = "editor.action.triggerParameterHints"
        , _arguments = Nothing
        }
    _ -> Nothing

forceLspCompletions :: [Completion.Completion] -> [Completion.Completion]
forceLspCompletions items =
  sum [ length (Completion.completionLabel item)
      + maybe 0 length (Completion.completionDetail item)
      + completionKindCode (Completion.completionKind item)
      | item <- items
      ] `seq` items

forceLspSignatures :: [Completion.CallSignature] -> [Completion.CallSignature]
forceLspSignatures sigs =
  sum [ length (Completion.callSignatureLabel sig)
      + Completion.callSignatureActiveParameter sig
      + sum (map (length . Completion.signatureParameterLabel) (Completion.callSignatureParameters sig))
      | sig <- sigs
      ] `seq` sigs

forceLspHover :: Maybe Completion.HoverInfo -> Maybe Completion.HoverInfo
forceLspHover info =
  case info of
    Nothing -> Nothing
    Just hover ->
      length (Completion.hoverLabel hover)
      + length (Completion.hoverDetail hover)
      + maybe 0 length (Completion.hoverDocumentation hover) `seq` info

completionKindCode :: Completion.CompletionKind -> Int
completionKindCode kind =
  case kind of
    Completion.CompletionField -> 1
    Completion.CompletionMethod -> 2
    Completion.CompletionProperty -> 3
    Completion.CompletionValue -> 4
    Completion.CompletionKeyword -> 5

tryLspIO :: IO a -> IO (Maybe a)
tryLspIO action = either (const Nothing) Just <$> trySync action

signatureHelpFor :: FilePath -> LSP.Position -> LspM () (SignatureHelp |? Null)
signatureHelpFor path pos = do
  mstate <- liftIO $ loadCompletionStateFor path
  case mstate of
    Nothing -> return (InR Null)
    Just state -> do
      snapRes <- liftIO $
        (try (Source.readSource (overlaySourceProvider overlaysRef) path) :: IO (Either IOError Source.SourceSnapshot))
      case snapRes of
        Left _ -> return (InR Null)
        Right snap -> do
          let src = Source.ssText snap
              cursor = positionToOffset src pos
          msigs <- liftIO $
            tryLspIO $ do
              env <- completionEnvFor state path src
              evaluate (forceLspSignatures (Completion.callSignaturesWithEnv env src cursor))
          return $
            case msigs of
              Just (sig:_) -> InL (lspSignatureHelp sig)
              _ -> InR Null

hoverFor :: FilePath -> LSP.Position -> LspM () (Hover |? Null)
hoverFor path pos = do
  mstate <- liftIO $ loadCompletionStateFor path
  case mstate of
    Nothing -> return (InR Null)
    Just state -> do
      snapRes <- liftIO $
        (try (Source.readSource (overlaySourceProvider overlaysRef) path) :: IO (Either IOError Source.SourceSnapshot))
      case snapRes of
        Left _ -> return (InR Null)
        Right snap -> do
          let src = Source.ssText snap
              cursor = positionToOffset src pos
          minfo <- liftIO $
            tryLspIO $ do
              env <- completionEnvFor state path src
              evaluate (forceLspHover (Completion.hoverInfoWithEnv env src cursor))
          return $
            case minfo of
              Just (Just info) -> InL (lspHover info)
              _ -> InR Null

lspHover :: Completion.HoverInfo -> Hover
lspHover info =
  Hover
    { _contents = InL MarkupContent
        { _kind = MarkupKind_Markdown
        , _value = T.pack (hoverMarkdown info)
        }
    , _range = Nothing
    }
  where
    hoverMarkdown hover =
      "```acton\n"
      ++ Completion.hoverDetail hover
      ++ "\n```"
      ++ hoverDoc hover

    hoverDoc hover =
      case Completion.hoverDocumentation hover of
        Nothing -> ""
        Just doc -> "\n\n" ++ doc

lspSignatureHelp :: Completion.CallSignature -> SignatureHelp
lspSignatureHelp sig =
  SignatureHelp
    { _signatures = [lspSignatureInformation sig]
    , _activeSignature = Just 0
    , _activeParameter = active
    }
  where
    params = Completion.callSignatureParameters sig
    active =
      if null params
        then Nothing
        else Just (InL (fromIntegral (Completion.callSignatureActiveParameter sig)))

lspSignatureInformation :: Completion.CallSignature -> SignatureInformation
lspSignatureInformation sig =
  SignatureInformation
    { _label = T.pack (Completion.callSignatureLabel sig)
    , _documentation = Nothing
    , _parameters = Just (map lspParameterInformation (Completion.callSignatureParameters sig))
    , _activeParameter = active
    }
  where
    params = Completion.callSignatureParameters sig
    active =
      if null params
        then Nothing
        else Just (InL (fromIntegral (Completion.callSignatureActiveParameter sig)))

lspParameterInformation :: Completion.SignatureParameter -> ParameterInformation
lspParameterInformation param =
  ParameterInformation
    { _label = InL (T.pack (Completion.signatureParameterLabel param))
    , _documentation = Nothing
    }

completionEnvFor :: CompletionState -> FilePath -> String -> IO Env.Env0
completionEnvFor state path src = do
  importKey <- Completion.completionImportKey path src
  mcache <- HM.lookup path <$> readIORef completionEnvCacheRef
  case mcache of
    Just cache
      | cachedCompletionStateGen cache == completionStateGen state
      , cachedCompletionImportKey cache == importKey ->
          return (cachedCompletionEnv cache)
    _ -> do
      env <- Completion.prepareCompletionEnv
        (completionEnv state)
        (completionSearchPath state)
        (completionModuleName state)
        path
        src
      let cache = CompletionEnvCache
            { cachedCompletionStateGen = completionStateGen state
            , cachedCompletionImportKey = importKey
            , cachedCompletionEnv = env
            }
      atomicModifyIORef' completionEnvCacheRef $ \m ->
        (HM.insert path cache m, ())
      return env

invalidateCompletionEnvCache :: IO ()
invalidateCompletionEnvCache =
  writeIORef completionEnvCacheRef HM.empty

completionItemsFor :: FilePath -> LSP.Position -> LspM () [CompletionItem]
completionItemsFor path pos = do
  mstate <- liftIO $ loadCompletionStateFor path
  case mstate of
    Nothing -> return []
    Just state -> do
      snapRes <- liftIO $
        (try (Source.readSource (overlaySourceProvider overlaysRef) path) :: IO (Either IOError Source.SourceSnapshot))
      case snapRes of
        Left _ -> return []
        Right snap -> do
          let src = Source.ssText snap
              cursor = positionToOffset src pos
          mitems <- liftIO $
            tryLspIO $ do
              env <- completionEnvFor state path src
              let items =
                    Completion.memberCompletionsWithEnv env src cursor ++
                    Completion.argumentCompletionsWithEnv env src cursor
              evaluate (forceLspCompletions items)
          return (maybe [] (map lspCompletionItem) mitems)

-- | Resolve and normalize a document URI to a file path.
resolvePath :: Uri -> LspM () (Maybe FilePath)
resolvePath uri =
  case uriToFilePath uri of
    Nothing -> return Nothing
    Just path -> liftIO $ do
      tryLspIO (Project.normalizePathSafe path)

-- | LSP notification handlers for open/change/close events.
handlers :: Handlers (LspM ())
handlers =
  mconcat
    [ notificationHandler SMethod_Initialized $ \_ -> pure ()
    , notificationHandler SMethod_WorkspaceDidChangeConfiguration $ \_ -> pure ()
    , requestHandler SMethod_TextDocumentCompletion $ \(TRequestMessage _ _ _ params) respond -> do
        let CompletionParams (TextDocumentIdentifier uri) pos _ _ _ = params
        items <- resolvePath uri >>= \case
          Nothing -> return []
          Just path -> completionItemsFor path pos
        respond (Right (InL items))
    , requestHandler SMethod_TextDocumentSignatureHelp $ \(TRequestMessage _ _ _ params) respond -> do
        let SignatureHelpParams (TextDocumentIdentifier uri) pos _ _ = params
        help <- resolvePath uri >>= \case
          Nothing -> return (InR Null)
          Just path -> signatureHelpFor path pos
        respond (Right help)
    , requestHandler SMethod_TextDocumentHover $ \(TRequestMessage _ _ _ params) respond -> do
        let HoverParams (TextDocumentIdentifier uri) pos _ = params
        hover <- resolvePath uri >>= \case
          Nothing -> return (InR Null)
          Just path -> hoverFor path pos
        respond (Right hover)
    , notificationHandler SMethod_TextDocumentDidOpen $ \(TNotificationMessage _ _ (DidOpenTextDocumentParams doc)) -> do
        let TextDocumentItem{_uri=uri,_text=txt} = doc
        resolvePath uri >>= \case
          Nothing -> pure ()
          Just path -> do
            liftIO $ rememberUri path uri
            liftIO $ updateOverlay path txt
            scheduleCompile 0 path
    , notificationHandler SMethod_TextDocumentDidChange $ \(TNotificationMessage _ _ (DidChangeTextDocumentParams vdoc changes)) -> do
        let VersionedTextDocumentIdentifier{_uri=uri} = vdoc
        resolvePath uri >>= \case
          Nothing -> pure ()
          Just path ->
            case changes of
              [] -> pure ()
              cs -> do
                let TextDocumentContentChangeEvent change = last cs
                    txt = case change of
                      InL TextDocumentContentChangePartial{_text=txt'} -> txt'
                      InR TextDocumentContentChangeWholeDocument{_text=txt'} -> txt'
                liftIO $ rememberUri path uri
                liftIO $ updateOverlay path txt
                scheduleCompile debounceMicros path
    , notificationHandler SMethod_TextDocumentDidClose $ \(TNotificationMessage _ _ (DidCloseTextDocumentParams (TextDocumentIdentifier uri))) -> do
        resolvePath uri >>= \case
          Nothing -> pure ()
          Just path -> do
            liftIO $ removeOverlay path
            publishDiagnosticsFor path []
            liftIO $ forgetUri path
    ]

-- | Start the Acton LSP server with the configured handlers.
main :: IO Int
main =
  runServer serverDef `finally` releaseBackgroundCompilerLocks
  where
    serverDef =
      ServerDefinition
        { parseConfig = const $ const $ Right ()
        , onConfigChange = const $ pure ()
        , defaultConfig = ()
        , configSection = "acton"
        , doInitialize = \env _req -> pure $ Right env
        , staticHandlers = \_caps -> handlers
        , interpretHandler = \env -> Iso (runLspT env) liftIO
        , options = defaultOptions
            { optTextDocumentSync = Just syncOptions
            , optCompletionTriggerCharacters = Just ['.', '(', ',']
            , optSignatureHelpTriggerCharacters = Just ['(', ',']
            , optSignatureHelpRetriggerCharacters = Just [',']
            }
        }
    syncOptions = TextDocumentSyncOptions
      { _openClose = Just True
      , _change = Just TextDocumentSyncKind_Full
      , _willSave = Nothing
      , _willSaveWaitUntil = Nothing
      , _save = Nothing
      }
