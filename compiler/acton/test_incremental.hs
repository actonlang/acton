{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import           Control.Monad (filterM, foldM, forM, forM_, unless, void, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Text.Encoding as TE
import           Data.Char (isAlphaNum, isHexDigit, isSpace, toLower)
import           Data.Bits (shiftL, (.|.))
import           Data.Word (Word64)
import qualified Acton.Fingerprint as Fingerprint
import qualified Crypto.Hash.SHA256 as SHA256
import           Data.Function (on)
import           Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import           Data.List (elemIndex, find, groupBy, intercalate, isInfixOf, isPrefixOf, partition, sort, sortOn)
import qualified Data.Map.Strict as M
import           Data.Maybe (isJust, isNothing)
import           System.Directory
import           System.Environment (getEnvironment)
import           System.Exit
import           GHC.IO.Encoding (getFileSystemEncoding)
import           System.FilePath
import           System.IO (Handle, IOMode(ReadWriteMode), hSetFileSize, withFile)
import           System.IO.Temp (withSystemTempDirectory)
import           System.Posix.Files (deviceID, fileID, fileSize, getFileStatus, modificationTimeHiRes, statusChangeTimeHiRes)
import           System.Process
import           System.Timeout (timeout)
import           Data.Time.Clock        (addUTCTime, getCurrentTime)
import           Data.Time.Clock.POSIX  (posixSecondsToUTCTime)
import           System.Directory       (setModificationTime)
import qualified Control.Exception as E
import           Control.Concurrent     (newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay, tryPutMVar, yield)
import           Error.Diagnose (TabSize(..), WithUnicode(..), prettyDiagnostic)
import           Prettyprinter (unAnnotate)

import           Test.Tasty
import           Test.Tasty.Runners (NumThreads(..))
import           Test.Tasty (DependencyType(..), after, TestName)
import           Test.Tasty.Golden (goldenVsString)
import           Test.Tasty.HUnit
import qualified Acton.Compile as Compile
import qualified Acton.CommandLineParser as C
import qualified Acton.DocPrinter as DocP
import qualified Acton.SourceProvider as Source
import qualified Acton.NameInfo as I
import qualified Acton.Project as Project
import qualified Acton.Syntax as A
import qualified InterfaceFiles
import           Utils (SrcLoc(NoLoc), prstr, prstrs)

-- Paths ----------------------------------------------------------------------

projDir :: FilePath
projDir = "test" </> "rebuild"

srcDir :: FilePath
srcDir = projDir </> "src"

casesProjDir :: FilePath
casesProjDir = "test" </> "incremental_cases"

casesSrcDir :: FilePath
casesSrcDir = casesProjDir </> "src"

casesProjName :: String
casesProjName = "incremental_cases"

-- When running commands under compiler/acton/test, the acton binary at
-- repo-root/dist/bin/acton is four levels up.
actonExe :: FilePath
actonExe = ".." </> ".." </> ".." </> ".." </> "dist" </> "bin" </> "acton"

-- | Build an acton command line with fixed job count.
actonCmd :: String -> String
actonCmd args = actonExe ++ " " ++ args ++ " --jobs 1"

-- | The global options of the builds a test runs in process through the
-- library: no colour, quiet, one job.
quietGlobalOptions :: C.GlobalOptions
quietGlobalOptions = C.defaultGlobalOptions { C.color = C.Never, C.quiet = True, C.jobs = 1 }

-- | The compile options of a full build a test runs in process. The build
-- reads the system types of the dist tree that holds the suite's acton
-- binary. The modification time of the test binary must not decide reuse,
-- so the build ignores the compiler version.
inProcessCompileOptions :: IO C.CompileOptions
inProcessCompileOptions = do
  distDir <- distPath
  return C.defaultCompileOptions { C.syspath = distDir, C.ignore_compiler_version = True }

-- | Plan a build of the requested files on a scheduler, reading sources
-- through the given provider, as acton build and watch mode do.
planBuild :: Source.SourceProvider -> C.GlobalOptions -> Compile.CompileScheduler -> C.CompileOptions -> Compile.PlanRequest -> IO Compile.CompilePlan
planBuild sp gopts sched opts request = do
  ctx <- Compile.prepareCompileContext opts (Compile.requestFiles request)
  Compile.prepareCompilePlan sp gopts sched ctx request

-- | Plan and run one full build of every module of the project on a
-- scheduler, as `acton build` does, reading sources through the given
-- provider, with the given global options and event handler, then wait for
-- its back jobs. Returns the result line.
buildOnScheduler :: Source.SourceProvider -> C.GlobalOptions -> (Compile.BuildEvent -> IO ()) -> Compile.CompileScheduler -> FilePath -> C.CompileOptions -> IO String
buildOnScheduler sp gopts onEvent sched proj opts = do
  names <- sort . map dropExtension . filter Project.isActFile <$> listDirectory (proj </> "src")
  let srcFiles = map (sourcePath proj) names
  plan <- planBuild sp gopts sched opts (Compile.PlanRequest srcFiles Compile.WholeProject Nothing)
  gen <- Compile.currentGeneration sched
  res <- Compile.runCompilePlan sp gopts sched gen plan onEvent
  backFailure <- Compile.waitBackJobs sched gen
  return (buildResult res backFailure)

-- | How a build ended, in one line.
buildResult :: Either Compile.CompileFailure (a, Bool) -> Maybe Compile.BackPassFailure -> String
buildResult res backFailure =
  case (res, backFailure) of
    (Left failure, _)           -> "result failed: " ++ oneLine (Compile.compileFailureMessage failure)
    (Right _, Just failure)     -> "result failed: " ++ oneLine (Compile.backPassFailureMessage failure)
    (Right (_, True), Nothing)  -> "result errors"
    (Right (_, False), Nothing) -> "result ok"
  where
    oneLine = unwords . words

-- Utils ----------------------------------------------------------------------

-- | Atomically write UTF-8 text to a file.
writeFileUtf8 :: FilePath -> T.Text -> IO ()
writeFileUtf8 p t = do
  let tmp = p <.> "tmp"
  T.writeFile tmp t
  let handler :: IOError -> IO ()
      handler _ = do
        exists <- doesFileExist p
        let handler2 :: IOError -> IO (); handler2 _ = pure ()
        when exists $ E.catch (removeFile p) handler2
        renameFile tmp p
  E.catch (renameFile tmp p) handler

fingerprintForName :: String -> String
fingerprintForName name =
  let prefix = Fingerprint.fingerprintPrefixForName name
      fp = (fromIntegral prefix `shiftL` 32) .|. (1 :: Word64)
  in Fingerprint.formatFingerprint fp

-- | Update a file's modification time to now.
touch :: FilePath -> IO ()
touch p = do
  now <- getCurrentTime
  setModificationTime p now

-- | Reset the default rebuild project to a clean state.
ensureClean :: IO ()
ensureClean = do
  ensureCleanAt projDir

-- | Reset a project directory to a clean state.
ensureCleanAt :: FilePath -> IO ()
ensureCleanAt proj = do
  createDirectoryIfMissing True proj
  let src = proj </> "src"
  -- Reset src dir fully to avoid leftover temp/lock files
  let handler :: IOError -> IO (); handler _ = pure ()
  E.catch (removeDirectoryRecursive src) handler
  createDirectoryIfMissing True src
  let buildAct = proj </> "Build.act"
  exists <- doesFileExist buildAct
  unless exists $ writeBuildAct proj (takeFileName proj) []
  -- Remove previous build output if present
  let outDir = proj </> "out"
  outExists <- doesDirectoryExist outDir
  when outExists $ E.catch (removeDirectoryRecursive outDir) handler
  -- Remove potential leftover project lock file
  let lockFile = proj </> ".acton.lock"
  lockExists <- doesFileExist lockFile
  when lockExists $ E.catch (removeFile lockFile) handler
  let bgLockFile = proj </> ".acton.compile.lock"
  bgLockExists <- doesFileExist bgLockFile
  when bgLockExists $ E.catch (removeFile bgLockFile) handler

-- | Run a shell command in a directory and capture stdout+stderr.
runIn :: FilePath -> String -> IO (ExitCode, T.Text)
runIn cwd cmd = do
  (ec,out,err) <- readCreateProcessWithExitCode (shell cmd){ cwd = Just cwd } ""
  pure (ec, T.pack out <> T.pack err)

-- | Run a project build and return raw output.
buildOut :: IO T.Text
buildOut = do
  let cmd = actonCmd "build --color never --verbose"
  res <- runIn projDir cmd
  assertExitSuccess "project build" res
  pure (snd res)

-- | Run a single-file build and return raw output.
buildOutFile :: IO T.Text
buildOutFile = do
  let cmd = actonCmd "src/c.act --color never --verbose"
  res <- runIn projDir cmd
  assertExitSuccess "single-file build" res
  pure (snd res)

-- | Check whether build output reports typechecking for a module.
typechecked :: T.Text -> T.Text -> Bool
typechecked = doneReported "Type check done"

-- | Check whether build output reports compilation for a module.
compiled :: T.Text -> T.Text -> Bool
compiled = doneReported "Compilation done"

-- | Whether a line of the output reports the given done status for the module.
doneReported :: T.Text -> T.Text -> T.Text -> Bool
doneReported status out modName =
  any (\line -> status `T.isInfixOf` line && matchesModule line modName) (T.lines out)

-- | Check whether build output reports a module as fresh (hash matched, so the
-- cached .tydb is reused and nothing is rebuilt).
fresh :: T.Text -> T.Text -> Bool
fresh = statusReported "Fresh"

-- | Check whether build output reports a module as stale (it is being rebuilt).
stale :: T.Text -> T.Text -> Bool
stale = statusReported "Stale"

-- | Whether any line reports "<keyword> <module>:" for the given module. The
-- module name is anchored right after the keyword, so a module name that appears
-- later in some other line (e.g. an "{impl c missing}" codegen delta on a
-- different module's line) cannot cause a cross-module false match.
statusReported :: T.Text -> T.Text -> T.Text -> Bool
statusReported keyword out modName =
  any matches (T.lines out)
  where
    dotName = T.replace "/" "." modName
    matches line =
      case T.stripPrefix (keyword <> " ") (T.dropWhile (== ' ') line) of
        Just afterKw ->
          let tok = T.takeWhile (/= ':') afterKw
          in tok == dotName || ("." <> tok) `T.isSuffixOf` dotName
        Nothing -> False

-- | Match module labels across "proj/mod", "proj.mod", and bare de-prefixed
-- formats. A token matches when it equals the (dotted) module name or is a
-- dot-boundary suffix of it, so bare "main" matches "proj.main" and "sub.bar"
-- matches "proj.sub.bar" without falsely matching unrelated modules.
matchesModule :: T.Text -> T.Text -> Bool
matchesModule line modName =
  let dotName = T.replace "/" "." modName
      tokens = T.words line
      matchesTok tok = tok == modName || tok == dotName || ("." <> tok) `T.isSuffixOf` dotName
  in any matchesTok tokens

-- | Remove a file if it exists.
removeIfExists :: FilePath -> IO ()
removeIfExists p = do
  exists <- doesFileExist p
  when exists $ removeFile p

-- | Remove a directory if it exists.
removeDirIfExists :: FilePath -> IO ()
removeDirIfExists p = do
  exists <- doesDirectoryExist p
  when exists $ removeDirectoryRecursive p

artifactExists :: FilePath -> IO Bool
artifactExists p
  | takeExtension p == ".tydb" = doesDirectoryExist p
  | otherwise = doesFileExist p

assertArtifactsExist :: [FilePath] -> IO ()
assertArtifactsExist = mapM_ $ \p -> do
  exists <- artifactExists p
  assertBool ("expected generated " ++ p) exists

assertArtifactsGone :: [FilePath] -> IO ()
assertArtifactsGone = mapM_ $ \p -> do
  exists <- artifactExists p
  assertBool ("did not expect stale generated " ++ p) (not exists)

-- | Reset a project directory including deps and build outputs.
ensureCleanProjectAt :: FilePath -> IO ()
ensureCleanProjectAt proj = do
  ensureCleanAt proj
  removeDirIfExists (proj </> "deps")
  removeIfExists (proj </> ".acton.compile.lock")
  removeIfExists (proj </> ".acton.lock")

withBackgroundCompilerLockHeld :: FilePath -> IO a -> IO a
withBackgroundCompilerLockHeld proj =
  Project.withBackgroundCompilerLock proj
    (assertFailure ("failed to acquire .acton.compile.lock in " ++ proj))

-- | The name and fingerprint lines that start the Build.act of the project
-- 'name'.
buildActHeader :: String -> [T.Text]
buildActHeader name =
  [ T.pack ("name = \"" ++ name ++ "\"")
  , T.pack ("fingerprint = " ++ fingerprintForName name)
  ]

-- | Write a Build.act file with optional path deps.
writeBuildAct :: FilePath -> String -> [(String, FilePath)] -> IO ()
writeBuildAct proj name deps = do
  let depLines
        | null deps = []
        | otherwise =
            [ ""
            , "dependencies = {"
            ] ++
            [ T.pack ("  \"" ++ depName ++ "\": (path=\"" ++ depPath ++ "\")")
            | (depName, depPath) <- deps
            ] ++
            [ "}"
            ]
  writeFileUtf8 (proj </> "Build.act") (T.unlines (buildActHeader name ++ depLines))

-- | Create a dependency project under deps/.
ensureDepProject :: FilePath -> String -> IO FilePath
ensureDepProject proj depName = do
  let depDir = proj </> "deps" </> depName
  createDirectoryIfMissing True (depDir </> "src")
  writeBuildAct depDir depName []
  pure depDir

ensureCasesProject :: IO ()
ensureCasesProject = ensureCasesProjectWithDeps []

ensureCasesProjectWithDeps :: [(String, FilePath)] -> IO ()
ensureCasesProjectWithDeps deps = do
  ensureCleanProjectAt casesProjDir
  writeBuildAct casesProjDir casesProjName deps

-- | Replace the first line of a file with a new string.
rewriteFirstLine :: FilePath -> String -> IO ()
rewriteFirstLine path newLine = do
  content <- T.readFile path
  let rest = snd (T.breakOn "\n" content)
  T.writeFile path (T.pack newLine <> rest)

-- | Resolve the dist tree that holds the acton binary.
distPath :: IO FilePath
distPath = canonicalizePath (".." </> ".." </> "dist")

-- | Resolve the acton binary path.
actonPath :: IO FilePath
actonPath = (</> "bin" </> "acton") <$> distPath

-- | Run acton in a directory with fixed job count.
runActonIn :: FilePath -> [String] -> IO (ExitCode, T.Text)
runActonIn cwd args = do
  actonExe <- actonPath
  let args' = args ++ ["--jobs", "1"]
  (ec,out,err) <- readCreateProcessWithExitCode (proc actonExe args'){ cwd = Just cwd } ""
  pure (ec, T.pack out <> T.pack err)

runActonInEnv :: [(String, String)] -> FilePath -> [String] -> IO (ExitCode, T.Text)
runActonInEnv extraEnv cwd args = do
  actonExe <- actonPath
  env0 <- getEnvironment
  let args' = args ++ ["--jobs", "1"]
      keys = map fst extraEnv
      env' = extraEnv ++ filter (\(k, _) -> k `notElem` keys) env0
  (ec,out,err) <- readCreateProcessWithExitCode (proc actonExe args'){ cwd = Just cwd, env = Just env' } ""
  pure (ec, T.pack out <> T.pack err)

-- | Assert an exit success and include output on failure.
assertExitSuccess :: String -> (ExitCode, T.Text) -> IO ()
assertExitSuccess label (ec, out) =
  case ec of
    ExitSuccess -> pure ()
    ExitFailure c ->
      assertFailure (label ++ " failed (exit " ++ show c ++ ")\n" ++ T.unpack out)

-- | Assert a specific exit failure and include output on mismatch.
assertExitFailure :: String -> Int -> (ExitCode, T.Text) -> IO ()
assertExitFailure label code (ec, out) =
  case ec of
    ExitFailure c | c == code -> pure ()
    ExitFailure c ->
      assertFailure (label ++ " failed (expected exit " ++ show code ++ ", got " ++ show c ++ ")\n" ++ T.unpack out)
    ExitSuccess ->
      assertFailure (label ++ " unexpectedly succeeded\n" ++ T.unpack out)

-- | Run a verbose build in a project directory and return raw output.
buildOutIn :: FilePath -> IO T.Text
buildOutIn proj = do
  res@(ec, out) <- runActonIn proj ["build", "--color", "never", "--verbose"]
  assertExitSuccess ("build in " ++ proj) res
  pure out

-- | Run a verbose build with extra args and return raw output.
buildOutInArgs :: FilePath -> [String] -> IO T.Text
buildOutInArgs proj args = do
  res@(ec, out) <- runActonIn proj (["build", "--color", "never", "--verbose"] ++ args)
  assertExitSuccess ("build in " ++ proj) res
  pure out

buildTraceOutInArgs :: FilePath -> [String] -> IO T.Text
buildTraceOutInArgs proj args = do
  res@(ec, out) <- runActonInEnv [("ACTON_TYDB_TRACE_READS", "1")] proj (["build", "--color", "never", "--verbose"] ++ args)
  assertExitSuccess ("traced build in " ++ proj) res
  pure out

tydbTraceLines :: T.Text -> [T.Text]
tydbTraceLines =
  filter (T.isPrefixOf "tydb-read ") . T.lines

traceLinesForTydb :: String -> T.Text -> [T.Text]
traceLinesForTydb modName =
  filter (T.isInfixOf (T.pack ("out/types/" ++ modName ++ ".tydb"))) . tydbTraceLines

traceHasOp :: String -> [T.Text] -> Bool
traceHasOp op =
  any (T.isPrefixOf (T.pack ("tydb-read " ++ op ++ " ")))

assertTraceHas :: String -> String -> [T.Text] -> IO ()
assertTraceHas label op lines' =
  assertBool (label ++ " missing tydb-read " ++ op ++ "\n" ++ T.unpack (T.unlines lines'))
    (traceHasOp op lines')

assertTraceLacks :: String -> String -> [T.Text] -> IO ()
assertTraceLacks label op lines' =
  assertBool (label ++ " unexpectedly had tydb-read " ++ op ++ "\n" ++ T.unpack (T.unlines lines'))
    (not (traceHasOp op lines'))

-- | Format a module label for output comparisons.
modLabel :: FilePath -> String -> T.Text
modLabel proj mod = T.pack (takeFileName proj ++ "/" ++ mod)

-- | Build the default rebuild project.
buildProject :: IO ()
buildProject = do
  let cmd = actonCmd "build --color never"
  (ec,out) <- runIn projDir cmd
  case ec of
    ExitSuccess -> pure ()
    ExitFailure c -> assertFailure ("acton build failed: " ++ show c ++ "\n" ++ T.unpack out)

-- | Read name hashes from a .tydb file.
readTyNameHashes :: FilePath -> IO [InterfaceFiles.NameHashInfo]
readTyNameHashes tyPath = InterfaceFiles.storedNames <$> InterfaceFiles.readFile tyPath

-- | Read pub/impl dependency names for a binding in a .tydb file.
readTyDeps :: FilePath -> String -> IO ([String], [String])
readTyDeps tyPath nameLabel = do
  stored <- InterfaceFiles.readFile tyPath
  let matchName nh = prstr (InterfaceFiles.nhName nh) == nameLabel
  case find matchName (InterfaceFiles.storedNames stored) of
    Nothing -> do
      assertFailure ("missing name " ++ nameLabel ++ " in " ++ tyPath)
      pure ([], [])
    Just nh -> do
      deps <- forM (InterfaceFiles.storedDepModules stored) $ \depInfo -> do
        let depMn = InterfaceFiles.dmiModule depInfo
        depNames <- InterfaceFiles.readDepNames tyPath depMn
        forM depNames $ \depNameInfo -> do
          users <- InterfaceFiles.readDepUsers tyPath depMn (InterfaceFiles.dniName depNameInfo)
          let qn = prstr (A.GName depMn (InterfaceFiles.dniName depNameInfo))
              isPub = InterfaceFiles.nhName nh `elem` InterfaceFiles.duPubUsers users
              isImpl = InterfaceFiles.nhName nh `elem` InterfaceFiles.duImplUsers users
          pure (if isPub then [qn] else [], if isImpl then [qn] else [])
      let pubDeps = sort (concatMap fst (concat deps))
          implDeps = sort (concatMap snd (concat deps))
      pure (pubDeps, implDeps)

-- | Read pub/impl local dependency names for a binding in a .tydb file.
readTyLocalDeps :: FilePath -> String -> IO ([String], [String])
readTyLocalDeps tyPath nameLabel = do
  nameHashes <- readTyNameHashes tyPath
  let matchName nh = prstr (InterfaceFiles.nhName nh) == nameLabel
  case find matchName nameHashes of
    Nothing -> do
      assertFailure ("missing name " ++ nameLabel ++ " in " ++ tyPath)
      pure ([], [])
    Just nh -> do
      let pubDeps = sort (map prstr (InterfaceFiles.nhPubLocalDeps nh))
          implDeps = sort (map prstr (InterfaceFiles.nhImplLocalDeps nh))
      pure (pubDeps, implDeps)

-- | Generate a class-heavy module with the same shape as the
-- test/compiler/concurrent_typecheck_class_heavy fixture generator. Ported
-- here rather than invoking generate_heavy.py so the tests do not depend on
-- python3 being installed.
writeHeavyClassModule :: FilePath -> Int -> IO ()
writeHeavyClassModule outPath trees =
  writeFileUtf8 outPath (T.pack (heavyClassModule trees))

heavyClassModule :: Int -> String
heavyClassModule trees =
    unlines (header ++ concat (zipWith emitClass [1 ..] classSites))
  where
    header =
      [ "# Generated class-heavy fixture (Haskell port of generate_heavy.py)."
      , ""
      ]
    classSites = [ (tree, shape) | tree <- [0 .. trees - 1], shape <- shapes ]
    roots = "ABCDEFGH"
    shapes =
      [ ("", Nothing), ("1", Just ""), ("2", Just ""), ("2A", Just "2")
      , ("2A1", Just "2A"), ("2A2", Just "2A"), ("2B", Just "2")
      , ("3", Just ""), ("3A", Just "3"), ("3A1", Just "3A")
      ]
    pad w n = let str = show (n :: Int) in replicate (w - length str) '0' ++ str
    className tree suffix =
      "Node" ++ pad 3 (tree `div` length roots) ++ [roots !! (tree `mod` length roots)] ++ suffix
    emitClass n (tree, (suffix, parentSuffix)) =
      [ "class " ++ name ++ "(" ++ parent ++ "):" ]
      ++ (if rootClass then [ "    seed: int", "    total: int", "    weight: int" ] else [])
      ++
      [ "    " ++ branch ++ ": int"
      , "    " ++ extra ++ ": int"
      , "    __init__ : (int) -> None"
      , "    fold_" ++ method ++ " : (int, int, int) -> int"
      , "    score_" ++ method ++ " : (int) -> int"
      , ""
      , "    def __init__(self, seed):"
      ]
      ++ (if rootClass
            then [ "        self.seed = seed + " ++ show n
                 , "        self.total = self.seed + seed + " ++ show (n + 1)
                 , "        self.weight = self.total + self.seed + " ++ show (n + 2)
                 , "        self." ++ branch ++ " = seed + self.seed + self.total + " ++ show (n + 3)
                 , "        self." ++ extra ++ " = self." ++ branch ++ " + self.weight + " ++ show (n + 4)
                 ]
            else [ "        self." ++ branch ++ " = seed + " ++ show (n + 4)
                 , "        self." ++ extra ++ " = self." ++ branch ++ " + seed + " ++ show (n + 5)
                 , "        " ++ parent ++ ".__init__(self, seed + " ++ show (n + 1) ++ ")"
                 ])
      ++
      [ ""
      , "    def fold_" ++ method ++ "(self, x, y, z):"
      , "        v0: int = x + y + z + self.seed + " ++ show n
      ]
      ++ [ "        v" ++ show i ++ ": int = v" ++ show (i - 1) ++ " + self."
             ++ (if odd i then branch else extra) ++ " + self.total + " ++ show (n + i)
         | i <- [1 .. 14 :: Int]
         ]
      ++
      [ "        return v14"
      , ""
      , "    def score_" ++ method ++ "(self, bonus):"
      , "        r0: int = self.fold_" ++ method ++ "(self.seed, self.total, self.weight) + bonus"
      ]
      ++ [ "        r" ++ show i ++ ": int = r" ++ show (i - 1) ++ " + self."
             ++ (if odd i then extra else branch) ++ " + self.weight + " ++ show (n + i)
         | i <- [1 .. 10 :: Int]
         ]
      ++
      [ "        return r10"
      , ""
      , "_sep_" ++ pad 5 n ++ ": int = " ++ show n
      , ""
      ]
      where
        name = className tree suffix
        parent = maybe "object" (className tree) parentSuffix
        rootClass = parentSuffix == Nothing
        method = map toLower name
        branch = "branch_" ++ pad 5 n
        extra = "extra_" ++ pad 5 n

-- | The escape summaries stored in a .tydb file, so that rewriting another
-- part of the file keeps them.
readTyEscapeSummaries :: FilePath -> IO InterfaceFiles.EscapeSummaries
readTyEscapeSummaries tyPath =
  InterfaceFiles.openInterfaceDB tyPath >>= InterfaceFiles.readInterfaceDBEscapeSummaries

-- | Rewrite a .tydb file whole, in the given interface version, after a
-- change to its stored module.  The change sees each name's dependencies on
-- other modules restored from the dependency rows, and the escape summaries
-- are kept.
rewriteTy :: [Int] -> FilePath -> (InterfaceFiles.StoredModule -> InterfaceFiles.StoredModule) -> IO ()
rewriteTy version tyPath change = do
  stored <- InterfaceFiles.readFile tyPath
  nameHashes <- restoreExternalDeps tyPath (InterfaceFiles.storedDepModules stored) (InterfaceFiles.storedNames stored)
  escapeSummaries <- readTyEscapeSummaries tyPath
  let updated = change stored { InterfaceFiles.storedNames = nameHashes }
  InterfaceFiles.writeFileWithVersion version (InterfaceFiles.storedCompiler updated) tyPath
    (InterfaceFiles.storedSourceHash updated) (InterfaceFiles.storedPubHash updated) (InterfaceFiles.storedImplHash updated)
    (InterfaceFiles.storedSourceMeta updated) (InterfaceFiles.storedEmbeds updated) (InterfaceFiles.storedImports updated) (InterfaceFiles.storedSourceImports updated) (InterfaceFiles.storedDepModules updated)
    (InterfaceFiles.storedNames updated) escapeSummaries (InterfaceFiles.storedRoots updated) (InterfaceFiles.storedTests updated)
    (InterfaceFiles.storedDoc updated) (InterfaceFiles.storedInterface updated) (InterfaceFiles.storedTyped updated)

-- | Rewrite source hash and name-hash section of a .tydb file.
rewriteTySrcHashAndNameHashes :: FilePath -> B.ByteString -> ([InterfaceFiles.NameHashInfo] -> [InterfaceFiles.NameHashInfo]) -> IO ()
rewriteTySrcHashAndNameHashes tyPath srcHash' f =
  rewriteTy A.version tyPath $ \stored ->
    stored { InterfaceFiles.storedSourceHash = srcHash', InterfaceFiles.storedNames = f (InterfaceFiles.storedNames stored) }

rewriteTySourceMeta :: FilePath -> Maybe InterfaceFiles.SourceFileMeta -> IO ()
rewriteTySourceMeta tyPath sourceMeta' =
  rewriteTy A.version tyPath $ \stored -> stored { InterfaceFiles.storedSourceMeta = sourceMeta' }

rewriteTyVersion :: FilePath -> [Int] -> IO ()
rewriteTyVersion tyPath version' = rewriteTy version' tyPath id

readTySourceMeta :: FilePath -> IO (Maybe InterfaceFiles.SourceFileMeta)
readTySourceMeta tyPath = InterfaceFiles.summarySourceMeta <$> InterfaceFiles.readHeaderSummary tyPath

restoreExternalDeps :: FilePath -> [InterfaceFiles.DepModuleInfo] -> [InterfaceFiles.NameHashInfo] -> IO [InterfaceFiles.NameHashInfo]
restoreExternalDeps tyPath depModules nameHashes = do
  depMap <- foldM addModule M.empty depModules
  pure
    [ nh { InterfaceFiles.nhPubDeps = fst deps
         , InterfaceFiles.nhImplDeps = snd deps
         }
    | nh <- nameHashes
    , let deps = M.findWithDefault ([], []) (InterfaceFiles.nhName nh) depMap
    ]
  where
    addModule acc depInfo = do
      let depMn = InterfaceFiles.dmiModule depInfo
      depNames <- InterfaceFiles.readDepNames tyPath depMn
      foldM (addName depMn) acc depNames

    addName depMn acc depInfo = do
      users <- InterfaceFiles.readDepUsers tyPath depMn (InterfaceFiles.dniName depInfo)
      let qn = A.GName depMn (InterfaceFiles.dniName depInfo)
          pubDep = (qn, InterfaceFiles.dniPubHash depInfo)
          implDep = (qn, InterfaceFiles.dniImplHash depInfo)
          addPub m user =
            M.insertWith merge user ([pubDep | not (B.null (InterfaceFiles.dniPubHash depInfo))], []) m
          addImpl m user =
            M.insertWith merge user ([], [implDep | not (B.null (InterfaceFiles.dniImplHash depInfo))]) m
          merge (p1, i1) (p2, i2) = (p1 ++ p2, i1 ++ i2)
      pure (foldl addImpl (foldl addPub acc (InterfaceFiles.duPubUsers users)) (InterfaceFiles.duImplUsers users))

sourceFileMetaForPath :: FilePath -> IO InterfaceFiles.SourceFileMeta
sourceFileMetaForPath path = do
  st <- getFileStatus path
  pure InterfaceFiles.SourceFileMeta
    { InterfaceFiles.sfmMTimeNs = InterfaceFiles.posixNanoseconds (modificationTimeHiRes st)
    , InterfaceFiles.sfmCTimeNs = InterfaceFiles.posixNanoseconds (statusChangeTimeHiRes st)
    , InterfaceFiles.sfmSize = fromIntegral (fileSize st)
    , InterfaceFiles.sfmDevice = Just (fromIntegral (deviceID st))
    , InterfaceFiles.sfmInode = Just (fromIntegral (fileID st))
    }

-- | The embedded files that a .tydb records.
readTyEmbeds :: FilePath -> IO [InterfaceFiles.EmbeddedFile]
readTyEmbeds tyPath = InterfaceFiles.summaryEmbeds <$> InterfaceFiles.readHeaderSummary tyPath

-- | A file below a project root as a .tydb records an embedded file: its
-- path with the size, the SHA-256 and the stat that the file has now.
embeddedNow :: FilePath -> FilePath -> IO InterfaceFiles.EmbeddedFile
embeddedNow proj path = do
  stat <- sourceFileMetaForPath (proj </> path)
  sha <- Compile.hashOfFile (proj </> path)
  pure (InterfaceFiles.EmbeddedFile path (InterfaceFiles.sfmSize stat) sha stat)

setFileMTimeNs :: FilePath -> Integer -> IO ()
setFileMTimeNs path mtimeNs =
  setModificationTime path (posixSecondsToUTCTime (fromRational (toRational mtimeNs / 1000000000)))

-- | Drop a qualified dependency label from all stored pub/impl dep lists.
dropTyDepByLabel :: String -> [InterfaceFiles.NameHashInfo] -> [InterfaceFiles.NameHashInfo]
dropTyDepByLabel depLabel =
  map dropFromInfo
  where
    keepDep (qn, _h) = prstr qn /= depLabel
    dropFromInfo nh =
      nh { InterfaceFiles.nhPubDeps  = filter keepDep (InterfaceFiles.nhPubDeps nh)
         , InterfaceFiles.nhImplDeps = filter keepDep (InterfaceFiles.nhImplDeps nh)
         }

-- | Assert that a dependency list includes all expected names.
assertDepsContain :: String -> [String] -> [String] -> IO ()
assertDepsContain label expected actual =
  let missing = filter (`notElem` actual) expected
  in unless (null missing) $
       assertFailure (label ++ " missing deps: " ++ show missing ++ "\nactual: " ++ show actual)

-- | Run a project binary and capture stdout.
runBinaryIn :: FilePath -> String -> IO T.Text
runBinaryIn proj name = do
  let bin = "out" </> "bin" </> name
  (ec,out,err) <- readCreateProcessWithExitCode (proc bin []){ cwd = Just proj } ""
  case ec of
    ExitSuccess -> pure (T.pack out)
    ExitFailure c -> assertFailure ("Binary failed (exit " ++ show c ++ ") stderr: " ++ err)

runBinary :: String -> IO T.Text
runBinary = runBinaryIn projDir

-- Project scenario steps ------------------------------------------------------

p01_init :: TestTree
p01_init = testCase "01-init" $ do
  ensureClean
  writeFileUtf8 (srcDir </> "a.act") "aaa = 123\n"
  writeFileUtf8 (srcDir </> "b.act") $ T.unlines
    [ "import a"
    , "def baa():"
    , "    return a.aaa"
    , ""
    , "class DocInfo:"
    , "    def get(self) -> int:"
    , "        \"get value\""
    , "        return 1"
    ]
  writeFileUtf8 (srcDir </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(b.baa())"
    , "        env.exit(0)"
    ]

p02_initial_build :: TestTree
p02_initial_build = testCase "02-initial-build" $ do
  out <- buildOut
  -- Initial build: every module is stale and gets type-checked and compiled.
  assertBool "expected a to be stale" (stale out "rebuild/a")
  assertBool "expected b to be stale" (stale out "rebuild/b")
  assertBool "expected c to be stale" (stale out "rebuild/c")
  assertBool "expected a to type check" (typechecked out "rebuild/a")
  assertBool "expected b to type check" (typechecked out "rebuild/b")
  assertBool "expected c to type check" (typechecked out "rebuild/c")
  assertBool "expected a to compile" (compiled out "rebuild/a")
  assertBool "expected b to compile" (compiled out "rebuild/b")
  assertBool "expected c to compile" (compiled out "rebuild/c")

p03_up_to_date :: TestTree
p03_up_to_date = testCase "03-up-to-date" $ do
  out <- buildOut
  -- No changes: every module is fresh (cache hit); nothing re-type-checks.
  assertBool "expected a fresh" (fresh out "rebuild/a")
  assertBool "expected b fresh" (fresh out "rebuild/b")
  assertBool "expected c fresh" (fresh out "rebuild/c")
  assertBool "did not expect a to type check" (not (typechecked out "rebuild/a"))
  assertBool "did not expect b to type check" (not (typechecked out "rebuild/b"))
  assertBool "did not expect c to type check" (not (typechecked out "rebuild/c"))

p04_touch_no_rebuild :: TestTree
p04_touch_no_rebuild = testCase "04-touch-no-rebuild" $ do
  -- Touch a.act: mtime changes but contents are identical, so source hashing
  -- must recognise it as unchanged and keep every module fresh.
  touch (srcDir </> "a.act")
  out <- buildOut
  assertBool "expected a fresh after touch" (fresh out "rebuild/a")
  assertBool "expected b fresh after touch" (fresh out "rebuild/b")
  assertBool "expected c fresh after touch" (fresh out "rebuild/c")
  assertBool "did not expect a to type check" (not (typechecked out "rebuild/a"))

p05_run_123 :: TestTree
p05_run_123 = testCase "05-run 123" $ do
  out <- runBinary "c"
  out @?= "123\n"

p06_change_a_impl :: TestTree
p06_change_a_impl = testCase "06-change-a-impl" $ do
  writeFileUtf8 (srcDir </> "a.act") "aaa = 124\n"
  out <- buildOut
  -- Expect only a.act to type check; b/c should re-run codegen only.
  assertBool "expected a.act to compile" (typechecked out "rebuild/a")
  assertBool "did not expect b.act to compile" (not (typechecked out "rebuild/b"))
  assertBool "did not expect c.act to compile" (not (typechecked out "rebuild/c"))
  assertBool "expected b.act to compile codegen" (compiled out "rebuild/b")
  assertBool "expected c.act to compile codegen" (compiled out "rebuild/c")

p06_impl_change_fresh :: TestTree
p06_impl_change_fresh = testCase "06-impl-change-up-to-date" $ do
  out <- buildOut
  assertBool "did not expect a.act to compile" (not (typechecked out "rebuild/a"))
  assertBool "did not expect b.act to compile" (not (typechecked out "rebuild/b"))
  assertBool "did not expect c.act to compile" (not (typechecked out "rebuild/c"))
  assertBool "did not expect b.act to compile codegen" (not (compiled out "rebuild/b"))
  assertBool "did not expect c.act to compile codegen" (not (compiled out "rebuild/c"))

p07_run_124 :: TestTree
p07_run_124 = testCase "07-run 124" $ do
  out <- runBinary "c"
  out @?= "124\n"

p08_change_b_impl :: TestTree
p08_change_b_impl = testCase "08-change-b-impl" $ do
  writeFileUtf8 (srcDir </> "b.act") $ T.unlines
    [ "import a"
    , "def baa():"
    , "    tmp = a.aaa"
    , "    return tmp"
    , ""
    , "class DocInfo:"
    , "    def get(self) -> int:"
    , "        \"get value\""
    , "        return 1"
    ]
  out <- buildOut
  -- Impl-only change to b: b re-type-checks and recompiles; c re-runs codegen
  -- (its backend uses b.baa via main) without re-type-checking; a stays fresh.
  assertBool "expected a.act to stay fresh" (fresh out "rebuild/a")
  assertBool "expected b.act to type check" (typechecked out "rebuild/b")
  assertBool "expected b.act to compile" (compiled out "rebuild/b")
  assertBool "did not expect c.act to type check" (not (typechecked out "rebuild/c"))
  assertBool "expected c.act to re-run codegen" (compiled out "rebuild/c")

p09_run_124 :: TestTree
p09_run_124 = testCase "09-run 124" $ do
  out <- runBinary "c"
  out @?= "124\n"

-- Public-hash behavior tests -----------------------------------------------

-- Changing public interface of an import should rebuild dependents that use it
p10_change_a_iface :: TestTree
p10_change_a_iface = testCase "10-change-a-iface" $ do
    -- Change the type of a.aaa (public signature change).
    writeFileUtf8 (srcDir </> "a.act") "aaa = \"125\"\n"
    out <- buildOut
    -- Should rebuild a.act and b.act; with import-augmented public hashing, b's
    -- public hash changes when a's interface changes
    assertBool "expected a.act to compile" (typechecked out "rebuild/a")
    assertBool "expected b.act to compile" (typechecked out "rebuild/b")
    -- c should rebuild too, since it imports b which has now changed since its import a changed..
    assertBool "expected c.act to compile" (typechecked out "rebuild/c")
    -- Propagation is via PUBLIC interface hashing, not impl hashing: b goes stale
    -- because a's public signature changed, and c because b's then changed.
    assertBool "expected pub-change propagation a->b" (T.isInfixOf "pub changes in rebuild.a.aaa" out)
    assertBool "expected pub-change propagation b->c" (T.isInfixOf "pub changes in rebuild.b.baa" out)

-- Docstring-only change in an imported module should not rebuild dependents
p11_change_b_doc :: TestTree
p11_change_b_doc = testCase "11-change-b-doc" $ do
    -- Change only the docstring of a method in b.act; this should recompile b
    -- (source changed) but not its dependent c (public hash is doc-free).
    writeFileUtf8 (srcDir </> "b.act") $ T.unlines
      [ "import a"
      , "def baa():"
      , "    tmp = a.aaa"
      , "    return tmp"
      , ""
      , "class DocInfo:"
      , "    def get(self) -> int:"
      , "        \"GET VALUE v2\""
      , "        return 1"
      ]
    out <- buildOut
    -- Doc-only change to b recompiles b (source changed) but its public hash is
    -- doc-free, so c stays fresh -- the change does not propagate. a is untouched.
    assertBool "expected a to stay fresh" (fresh out "rebuild/a")
    assertBool "expected b.act to type check" (typechecked out "rebuild/b")
    assertBool "expected b.act to compile" (compiled out "rebuild/b")
    assertBool "expected c to stay fresh (doc change does not propagate)" (fresh out "rebuild/c")

p12_codegen_stale :: TestTree
p12_codegen_stale = testCase "12-codegen-stale" $ do
    let bBase = projDir </> "out" </> "types" </> "rebuild" </> "b"
    removeIfExists (bBase ++ ".c")
    removeIfExists (bBase ++ ".h")
    out <- buildOut
    assertBool "expected b.act to re-run codegen" (compiled out "rebuild/b")
    assertBool "did not expect b.act to type check" (not (typechecked out "rebuild/b"))
    assertBool "expected a.act to stay fresh" (fresh out "rebuild/a")
    assertBool "expected c.act to stay fresh" (fresh out "rebuild/c")

f01_init :: TestTree
f01_init = testCase "01-init" $ do
  ensureClean
  writeFileUtf8 (srcDir </> "a.act") "aaa = 123\n"
  writeFileUtf8 (srcDir </> "b.act") $ T.unlines
    [ "import a"
    , "def baa():"
    , "    return a.aaa"
    ]
  writeFileUtf8 (srcDir </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(b.baa())"
    , "        env.exit(0)"
    ]

f02_initial_build :: TestTree
f02_initial_build = testCase "02-initial-build" $ do
  out <- buildOutFile
  -- Initial single-file build pulls in deps: a, b, c are all stale and get
  -- type-checked and compiled.
  assertBool "expected a to be stale" (stale out "rebuild/a")
  assertBool "expected b to be stale" (stale out "rebuild/b")
  assertBool "expected c to be stale" (stale out "rebuild/c")
  assertBool "expected a to type check" (typechecked out "rebuild/a")
  assertBool "expected b to type check" (typechecked out "rebuild/b")
  assertBool "expected c to type check" (typechecked out "rebuild/c")
  assertBool "expected a to compile" (compiled out "rebuild/a")
  assertBool "expected b to compile" (compiled out "rebuild/b")
  assertBool "expected c to compile" (compiled out "rebuild/c")

f03_up_to_date :: TestTree
f03_up_to_date = testCase "03-up-to-date" $ do
  out <- buildOutFile
  -- No changes: every module is fresh (cache hit); nothing re-type-checks.
  assertBool "expected a fresh" (fresh out "rebuild/a")
  assertBool "expected b fresh" (fresh out "rebuild/b")
  assertBool "expected c fresh" (fresh out "rebuild/c")
  assertBool "did not expect a to type check" (not (typechecked out "rebuild/a"))
  assertBool "did not expect b to type check" (not (typechecked out "rebuild/b"))
  assertBool "did not expect c to type check" (not (typechecked out "rebuild/c"))

f04_touch_no_rebuild :: TestTree
f04_touch_no_rebuild = testCase "04-touch-no-rebuild" $ do
  -- Touch a.act: contents identical, so hashing keeps every module fresh.
  touch (srcDir </> "a.act")
  out <- buildOutFile
  assertBool "expected a fresh after touch" (fresh out "rebuild/a")
  assertBool "expected b fresh after touch" (fresh out "rebuild/b")
  assertBool "expected c fresh after touch" (fresh out "rebuild/c")
  assertBool "did not expect a to type check" (not (typechecked out "rebuild/a"))

f05_run_123 :: TestTree
f05_run_123 = testCase "05-run 123" $ do
  out <- runBinary "c"
  out @?= "123\n"

f06_change_a_impl :: TestTree
f06_change_a_impl = testCase "06-change-a-impl" $ do
  writeFileUtf8 (srcDir </> "a.act") "aaa = 124\n"
  out <- buildOutFile
  -- Expect only a.act to compile in single-file build
  assertBool "expected a.act to compile" (typechecked out "rebuild/a")
  assertBool "did not expect b.act to compile" (not (typechecked out "rebuild/b"))
  assertBool "did not expect c.act to compile" (not (typechecked out "rebuild/c"))

f07_run_124 :: TestTree
f07_run_124 = testCase "07-run 124" $ do
  out <- runBinary "c"
  out @?= "124\n"

f08_change_b_impl :: TestTree
f08_change_b_impl = testCase "08-change-b-impl" $ do
  writeFileUtf8 (srcDir </> "b.act") $ T.unlines
    [ "import a"
    , "def baa():"
    , "    tmp = a.aaa"
    , "    return tmp"
    , ""
    , "class DocInfo:"
    , "    def get(self) -> int:"
    , "        \"get value\""
    , "        return 1"
    ]
  out <- buildOutFile
  -- Impl-only change to b: b re-type-checks and recompiles; c re-runs codegen
  -- without re-type-checking; a stays fresh.
  assertBool "expected a.act to stay fresh" (fresh out "rebuild/a")
  assertBool "expected b.act to type check" (typechecked out "rebuild/b")
  assertBool "expected b.act to compile" (compiled out "rebuild/b")
  assertBool "did not expect c.act to type check" (not (typechecked out "rebuild/c"))
  assertBool "expected c.act to re-run codegen" (compiled out "rebuild/c")

f09_run_124 :: TestTree
f09_run_124 = testCase "09-run 124" $ do
  out <- runBinary "c"
  out @?= "124\n"

-- Alt-output behavior --------------------------------------------------------

-- When requesting alternative output (e.g., --types), ensure the compiler runs
-- the relevant passes and prints the output even if the file is otherwise
-- up-to-date.
f10_alt_output :: TestTree
f10_alt_output = testCase "10-alt output" $ do
  -- Run build an extra time to make sure we are up to date
  _ <- buildOutFile

  -- Now request alternative output on the same file without modifying sources
  let cmd = actonCmd "src/c.act --color never --types"
  (_ec,out) <- runIn projDir cmd
  -- Expect a types dump header for module c
  assertBool "expected types dump for module c" (T.isInfixOf "== types: rebuild.c" out)

-- Project case tests --------------------------------------------------------

p14_partial_rebuild :: TestTree
p14_partial_rebuild = testCase "14-partial rebuild" $ do
  ensureCasesProject
  writeFileUtf8 (casesSrcDir </> "rebuild.act") $ T.unlines
    [ "actor main(env: Env):"
    , "    action def __startup__():"
    , "        env.exit(0)"
    ]
  res1 <- runActonIn casesProjDir ["build", "--color", "never"]
  assertExitSuccess "initial build" res1
  touch (casesSrcDir </> "rebuild.act")
  res2 <- runActonIn casesProjDir ["build", "--color", "never"]
  assertExitSuccess "rebuild after touch" res2

p15_rebuild_import :: TestTree
p15_rebuild_import = testCase "15-rebuild with stdlib import" $ do
  ensureCasesProject
  writeFileUtf8 (casesSrcDir </> "rebuild.act") $ T.unlines
    [ "import std.json"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        env.exit(0)"
    ]
  res1 <- runActonIn casesProjDir ["build", "--color", "never"]
  assertExitSuccess "initial build" res1
  res2 <- runActonIn casesProjDir ["build", "--color", "never"]
  assertExitSuccess "second build" res2

p15b_transitive_stdlib_import :: TestTree
p15b_transitive_stdlib_import = testCase "15b-transitive stdlib import via cached module" $ do
  let proj = casesProjDir
      src = casesSrcDir
      mainSrc = T.unlines
        [ "import b"
        , ""
        , "class Consumer(b.Box):"
        , "    pass"
        , ""
        , "actor main(env):"
        , "    action def __startup__():"
        , "        env.exit(0)"
        ]
  ensureCasesProject
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import logging"
    , ""
    , "class Box(logging.Logger):"
    , "    pass"
    ]
  writeFileUtf8 (src </> "main.act") mainSrc
  res1 <- runActonIn proj ["build", "--color", "never"]
  assertExitSuccess "initial build" res1
  writeFileUtf8 (src </> "main.act") (mainSrc <> "# edited\n")
  res2@(_, out2) <- runActonIn proj ["build", "--color", "never", "--verbose"]
  assertExitSuccess "build with b from its cached .tydb" res2
  assertBool ("expected b to stay fresh\n" ++ T.unpack out2)
    (T.isInfixOf "Fresh b: using cached .tydb" out2)
  assertBool ("expected main to type check\n" ++ T.unpack out2)
    (typechecked out2 (modLabel proj "main"))

p15c_transitive_extension_import :: TestTree
p15c_transitive_extension_import = testCase "15c-transitive extension via cached module" $ do
  let proj = casesProjDir
      src = casesSrcDir
      writeMain imports = writeFileUtf8 (src </> "main.act") $ T.unlines $ imports ++
        [ ""
        , "actor main(env):"
        , "    action def __startup__():"
        , "        for e in b.make():"
        , "            print(e)"
        , "        env.exit(0)"
        ]
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "class Thing:"
    , "    def __init__(self, elements: list[str]):"
    , "        self.elements = elements"
    , ""
    , "extension Thing (Iterable[str]):"
    , "    def __iter__(self) -> Iterator[str]:"
    , "        return self.elements.__iter__()"
    ]
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def make():"
    , "    return a.Thing([\"foo\", \"bar\"])"
    ]
  writeMain ["import a", "import b"]
  res1 <- runActonIn proj ["build", "--color", "never"]
  assertExitSuccess "build importing a" res1
  writeMain ["import b"]
  res2@(_, out2) <- runActonIn proj ["build", "--color", "never", "--verbose"]
  assertExitSuccess "build reaching a through cached b" res2
  assertBool ("expected a and b to stay fresh\n" ++ T.unpack out2)
    (T.isInfixOf "Fresh a: using cached .tydb" out2 && T.isInfixOf "Fresh b: using cached .tydb" out2)
  assertBool ("expected main to type check\n" ++ T.unpack out2)
    (typechecked out2 (modLabel proj "main"))

p16_dep_api_change :: TestTree
p16_dep_api_change = testCase "16-dependency API change triggers rebuild" $ do
  let originalContent = T.unlines
        [ "# Initial version"
        , "def calculate(x: int) -> int:"
        , "    return x * 2"
        ]
      modifiedContent = T.unlines
        [ "# Modified version"
        , "def calculate(x: int, y: int) -> int:"
        , "    return x * y"
        ]
  ensureCasesProjectWithDeps [("libfoo", "deps/libfoo")]
  depDir <- ensureDepProject casesProjDir "libfoo"
  let depSrc = depDir </> "src" </> "lib.act"
  writeFileUtf8 depSrc originalContent
  writeFileUtf8 (casesSrcDir </> "main.act") $ T.unlines
    [ "import libfoo.lib"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        result = libfoo.lib.calculate(21)"
    , "        print(\"Result: %d\" % result)"
    , "        env.exit(0)"
    ]
  res1 <- runActonIn casesProjDir ["build", "--color", "never"]
  assertExitSuccess "initial build" res1
  writeFileUtf8 depSrc modifiedContent
  res2 <- runActonIn casesProjDir ["build", "--color", "never"]
  assertExitFailure "rebuild after API change" 1 res2

p17_dep_impl_change :: TestTree
p17_dep_impl_change = testCase "17-dependency impl change triggers back job" $ do
  let originalContent = T.unlines
        [ "# Initial version"
        , "def calculate(x: int) -> int:"
        , "    return x * 2"
        ]
      modifiedContent = T.unlines
        [ "# Modified version"
        , "def calculate(x: int) -> int:"
        , "    return x * 3"
        ]
      modMain = modLabel casesProjDir "main"
  ensureCasesProjectWithDeps [("libfoo", "deps/libfoo")]
  depDir <- ensureDepProject casesProjDir "libfoo"
  let depSrc = depDir </> "src" </> "lib.act"
  writeFileUtf8 depSrc originalContent
  writeFileUtf8 (casesSrcDir </> "main.act") $ T.unlines
    [ "import libfoo.lib"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        result = libfoo.lib.calculate(21)"
    , "        print(\"Result: %d\" % result)"
    , "        env.exit(0)"
    ]
  res1 <- runActonIn casesProjDir ["build", "--color", "never"]
  assertExitSuccess "initial build" res1
  writeFileUtf8 depSrc modifiedContent
  res2@(ec2, out2) <- runActonIn casesProjDir ["build", "--color", "never", "--verbose"]
  assertExitSuccess "rebuild after impl change" res2
  assertBool "expected impl change log" (T.isInfixOf "impl changes in libfoo.lib.calculate" out2)
  assertBool "did not expect main to type check" (not (typechecked out2 modMain))
  assertBool "expected main to compile codegen" (compiled out2 modMain)

p17b_dep_escape_change :: TestTree
p17b_dep_escape_change = testCase "17b-dependency escape change rechecks Hashable.hash" $ do
  let keepContent = T.unlines
        [ "def keep(x: hasher) -> None:"
        , "    pass"
        ]
      leakContent = T.unlines
        [ "def keep(x: hasher) -> None:"
        , "    f = lambda: x"
        ]
  ensureCasesProjectWithDeps [("libfoo", "deps/libfoo")]
  depDir <- ensureDepProject casesProjDir "libfoo"
  let depSrc = depDir </> "src" </> "lib.act"
  writeFileUtf8 depSrc keepContent
  writeFileUtf8 (casesSrcDir </> "main.act") $ T.unlines
    [ "import libfoo.lib"
    , ""
    , "class Point(object):"
    , "    x: int"
    , ""
    , "    def __init__(self, x: int):"
    , "        self.x = x"
    , ""
    , "extension Point(Eq):"
    , "    def __eq__(p1, p2):"
    , "        return p1.x == p2.x"
    , ""
    , "extension Point(Hashable):"
    , "    def hash(self, h):"
    , "        libfoo.lib.keep(h)"
    , "        self.x.hash(h)"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(hash(Point(3)))"
    , "        env.exit(0)"
    ]
  res1 <- runActonIn casesProjDir ["build", "--color", "never"]
  assertExitSuccess "initial build" res1
  -- Only the body changes, so the signature and the type-level public hash
  -- stay the same, but keep's parameter now escapes.
  writeFileUtf8 depSrc leakContent
  (ec2, out2) <- runActonIn casesProjDir ["build", "--color", "never", "--verbose"]
  assertBool "expected the rebuild to fail" (ec2 /= ExitSuccess)
  assertBool "expected the Hashable.hash contract error"
    (T.isInfixOf "may let its hasher parameter 'h' escape" out2)
  writeFileUtf8 depSrc keepContent
  res3 <- runActonIn casesProjDir ["build", "--color", "never"]
  assertExitSuccess "rebuild after restoring keep" res3

p17c_refresh_keeps_escape :: TestTree
p17c_refresh_keeps_escape = testCase "17c-impl refresh keeps escape summaries" $ do
  let mainContent = T.unlines
        [ "import u"
        , ""
        , "class Point(object):"
        , "    x: int"
        , ""
        , "    def __init__(self, x: int):"
        , "        self.x = x"
        , ""
        , "extension Point(Eq):"
        , "    def __eq__(p1, p2):"
        , "        return p1.x == p2.x"
        , ""
        , "extension Point(Hashable):"
        , "    def hash(self, h):"
        , "        u.helper(h)"
        , "        self.x.hash(h)"
        , ""
        , "actor main(env: Env):"
        , "    action def __startup__():"
        , "        print(hash(Point(u.g())))"
        , "        env.exit(0)"
        ]
  ensureCasesProjectWithDeps []
  writeFileUtf8 (casesSrcDir </> "v.act") $ T.unlines
    [ "def f() -> int:"
    , "    return 1"
    ]
  writeFileUtf8 (casesSrcDir </> "u.act") $ T.unlines
    [ "import v"
    , ""
    , "def helper(x: hasher) -> None:"
    , "    pass"
    , ""
    , "def g() -> int:"
    , "    return v.f()"
    ]
  writeFileUtf8 (casesSrcDir </> "main.act") mainContent
  res1 <- runActonIn casesProjDir ["build", "--color", "never", "--no-dbp"]
  assertExitSuccess "initial build" res1
  -- An impl-only change in v gives u an eager impl refresh (no deferred back
  -- job with --no-dbp). Editing main makes main run its front pass in the
  -- same build, against the ModuleInfo that the refresh produced for u.
  writeFileUtf8 (casesSrcDir </> "v.act") $ T.unlines
    [ "def f() -> int:"
    , "    return 2"
    ]
  writeFileUtf8 (casesSrcDir </> "main.act") (mainContent <> "# edited\n")
  res2@(_, out2) <- runActonIn casesProjDir ["build", "--color", "never", "--no-dbp", "--verbose"]
  assertExitSuccess "rebuild after the impl change" res2
  assertBool "expected an impl refresh of u" (T.isInfixOf "impl changes in" out2)

-- Incremental/hash case coverage --------------------------------------------

p17d_codegen_refresh_keeps_escape :: TestTree
p17d_codegen_refresh_keeps_escape = testCase "17d-codegen refresh keeps escape summaries" $ do
  let uC = casesProjDir </> "out" </> "types" </> "incremental_cases" </> "u.c"
      mainContent = T.unlines
        [ "import u"
        , ""
        , "class Point(object):"
        , "    x: int"
        , ""
        , "    def __init__(self, x: int):"
        , "        self.x = x"
        , ""
        , "extension Point(Eq):"
        , "    def __eq__(p1, p2):"
        , "        return p1.x == p2.x"
        , ""
        , "extension Point(Hashable):"
        , "    def hash(self, h):"
        , "        u.helper(h)"
        , "        self.x.hash(h)"
        , ""
        , "actor main(env: Env):"
        , "    action def __startup__():"
        , "        print(hash(Point(3)))"
        , "        env.exit(0)"
        ]
  ensureCasesProjectWithDeps []
  writeFileUtf8 (casesSrcDir </> "u.act") $ T.unlines
    [ "def helper(x: hasher) -> None:"
    , "    pass"
    ]
  writeFileUtf8 (casesSrcDir </> "main.act") mainContent
  res1 <- runActonIn casesProjDir ["build", "--color", "never", "--no-dbp"]
  assertExitSuccess "initial build" res1
  -- A stale hash line in u.c gives u an eager codegen refresh (no deferred
  -- back job with --no-dbp). Editing main makes main run its front pass in
  -- the same build, against the ModuleInfo that the refresh produced for u.
  rewriteFirstLine uC "/* Acton impl hash: deadbeef */"
  writeFileUtf8 (casesSrcDir </> "main.act") (mainContent <> "# edited\n")
  res2@(_, out2) <- runActonIn casesProjDir ["build", "--color", "never", "--no-dbp", "--verbose"]
  assertExitSuccess "rebuild after the codegen hash change" res2
  assertBool "expected a codegen refresh of u" (T.isInfixOf "generated code out of date" out2)


p18_type_only_deps :: TestTree
p18_type_only_deps = testCase "18-type-only deps in signatures" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modB = modLabel proj "b"
      modC = modLabel proj "c"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "class Foo:"
    , "    def get(self) -> int:"
    , "        return 1"
    ]
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def takes(x: a.Foo) -> int:"
    , "    return 0"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "actor main(env: Env):"
    , "    action def __startup__():"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "class Foo:"
    , "    def get(self) -> int:"
    , "        return 2"
    ]
  out1 <- buildOutIn proj
  assertBool "did not expect b.act to type check" (not (typechecked out1 modB))
  assertBool "did not expect c.act to type check" (not (typechecked out1 modC))
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "class Foo:"
    , "    def get(self) -> float:"
    , "        return 2.0"
    ]
  out2 <- buildOutIn proj
  assertBool "expected b.act to type check" (typechecked out2 modB)
  assertBool "did not expect c.act to type check" (not (typechecked out2 modC))

p19_unused_import :: TestTree
p19_unused_import = testCase "19-unused import does not propagate" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modB = modLabel proj "b"
      modC = modLabel proj "c"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "def foo() -> int:"
    , "    return 1"
    ]
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def bar() -> int:"
    , "    return a.foo()"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        b.bar()"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , "import testing"
    , ""
    , "def bar() -> int:"
    , "    return a.foo()"
    ]
  out <- buildOutIn proj
  assertBool "expected b.act to type check" (typechecked out modB)
  assertBool "did not expect c.act to type check" (not (typechecked out modC))

p20_add_remove_names :: TestTree
p20_add_remove_names = testCase "20-add/remove top-level names" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modB = modLabel proj "b"
      modC = modLabel proj "c"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") "foo = 1\n"
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def bar() -> int:"
    , "    return a.foo"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        b.bar()"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "foo = 1"
    , "bar = 2"
    ]
  out1 <- buildOutIn proj
  let addDelta = "+bar"
  assertBool "expected +bar hash delta" (addDelta `T.isInfixOf` out1)
  assertBool "did not expect b.act to type check" (not (typechecked out1 modB))
  assertBool "did not expect c.act to type check" (not (typechecked out1 modC))
  writeFileUtf8 (src </> "a.act") "foo = 1\n"
  out2 <- buildOutIn proj
  let removeDelta = "-bar"
  assertBool "expected -bar hash delta" (removeDelta `T.isInfixOf` out2)
  assertBool "did not expect b.act to type check" (not (typechecked out2 modB))
  assertBool "did not expect c.act to type check" (not (typechecked out2 modC))

p21_recursive_group :: TestTree
p21_recursive_group = testCase "21-recursive group impl change propagates" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modB = modLabel proj "b"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "def even(n: int) -> bool:"
    , "    if n == 0:"
    , "        return True"
    , "    else:"
    , "        return odd(n - 1)"
    , ""
    , "def odd(n: int) -> bool:"
    , "    if n == 0:"
    , "        return False"
    , "    else:"
    , "        return even(n - 1)"
    ]
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def use() -> bool:"
    , "    return a.even(2)"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        b.use()"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "def even(n: int) -> bool:"
    , "    if n == 0:"
    , "        return True"
    , "    else:"
    , "        return odd(n - 1)"
    , ""
    , "def odd(n: int) -> bool:"
    , "    if n == 0:"
    , "        return True"
    , "    else:"
    , "        return even(n - 1)"
    ]
  out <- buildOutIn proj
  assertBool "expected even impl delta" (T.isInfixOf "~even{impl" out)
  assertBool "expected odd src delta" (T.isInfixOf "~odd{src" out)
  assertBool "expected b.act to compile codegen" (compiled out modB)
  assertBool "did not expect b.act to type check" (not (typechecked out modB))

p22_multibind :: TestTree
p22_multibind = testCase "22-multi-binding updates per-name hashes" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modB = modLabel proj "b"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") "x, y = 1, 2\n"
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def get() -> int:"
    , "    return a.x"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        b.get()"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  writeFileUtf8 (src </> "a.act") "x, y = 1, 3\n"
  out <- buildOutIn proj
  assertBool "expected x src delta" (T.isInfixOf "~x{src" out)
  assertBool "expected y src delta" (T.isInfixOf "~y{src" out)
  assertBool "expected b.act to compile codegen" (compiled out modB)

p23_codegen_mismatch :: TestTree
p23_codegen_mismatch = testCase "23-codegen hash mismatch triggers rebuild" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modB = modLabel proj "b"
      bC = proj </> "out" </> "types" </> "incremental_cases" </> "b.c"
      bSupport = dropExtension bC ++ ".closures.inc"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "def foo() -> int:"
    , "    return 1"
    ]
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def bar() -> int:"
    , "    return a.foo()"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        b.bar()"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  rewriteFirstLine bC "/* Acton impl hash: deadbeef */"
  out <- buildOutIn proj
  assertBool "expected codegen stale message" (T.isInfixOf "generated code out of date" out)
  assertBool "expected b.act to compile codegen" (compiled out modB)
  assertBool "did not expect b.act to type check" (not (typechecked out modB))
  -- A stale support fragment alone must refresh generated code without
  -- repeating the front passes, just as a stale main C file does.
  rewriteFirstLine bSupport "/* Acton impl hash: deadbeef */"
  supportOut <- buildOutIn proj
  assertBool "expected stale support message" (T.isInfixOf "generated code out of date" supportOut)
  assertBool "expected stale support to compile codegen" (compiled supportOut modB)
  assertBool "did not expect stale support to type check" (not (typechecked supportOut modB))

p24_codegen_equal_hash :: TestTree
p24_codegen_equal_hash = testCase "24-codegen mismatch names each stale file" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modB = modLabel proj "b"
      bC = proj </> "out" </> "types" </> "incremental_cases" </> "b.c"
      bSupport = dropExtension bC ++ ".closures.inc"
      bH = proj </> "out" </> "types" </> "incremental_cases" </> "b.h"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "def foo() -> int:"
    , "    return 1"
    ]
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def bar() -> int:"
    , "    return a.foo()"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        b.bar()"
    , "        env.exit(0)"
    ]
  -- The single-delta message is emitted by the EAGER codegen refresh; under
  -- default-on DBP the module would be deferred, so pin this path explicitly.
  _ <- buildOutInArgs proj ["--no-dbp"]
  -- Only the stale files are named, each with its own delta.
  rewriteFirstLine bC "/* Acton impl hash: deadbeef */"
  out <- buildOutInArgs proj ["--no-dbp"]
  let staleLine text = filter (T.isInfixOf "generated code out of date") (T.lines text)
  assertBool ("expected only the .c to be named\n" ++ T.unpack out)
    (any (\l -> "{codegen c deadbeef ->" `T.isInfixOf` l && not (", h " `T.isInfixOf` l)) (staleLine out))
  assertBool "expected b.act to compile codegen" (compiled out modB)
  assertBool "did not expect b.act to type check" (not (typechecked out modB))
  -- The header carries the hash of its own text, and the .c records the
  -- tag of the header generated with it.
  rewriteFirstLine bH "/* Acton impl hash: deadbeef */"
  out2 <- buildOutInArgs proj ["--no-dbp"]
  assertBool ("expected only the header to be named\n" ++ T.unpack out2)
    (any (\l -> "{codegen h deadbeef ->" `T.isInfixOf` l && not ("c deadbeef" `T.isInfixOf` l) && not ("support" `T.isInfixOf` l)) (staleLine out2))
  assertBool "expected b.act to compile codegen for its header" (compiled out2 modB)
  assertBool "did not expect b.act to type check for its header" (not (typechecked out2 modB))
  header <- T.readFile bH
  assertBool "expected the header to be written again" (not ("deadbeef" `T.isInfixOf` header))
  rewriteFirstLine bC "/* Acton impl hash: deadbeef */"
  rewriteFirstLine bSupport "/* Acton impl hash: deadbeef */"
  out3 <- buildOutInArgs proj ["--no-dbp"]
  assertBool ("expected a delta for each stale file\n" ++ T.unpack out3)
    (any (\l -> all (`T.isInfixOf` l) ["{codegen c deadbeef ->", ", support deadbeef ->"]) (staleLine out3))
  -- The line map has no tag, but a missing one is written again
  let bLines = dropExtension bC ++ ".zig.lines"
  removeFile bLines
  out4 <- buildOutInArgs proj ["--no-dbp"]
  assertBool ("expected only the line map to be named\n" ++ T.unpack out4)
    (any ("{codegen line map missing -> any}" `T.isInfixOf`) (staleLine out4))
  assertArtifactsExist [bLines]

p25_whitespace_change :: TestTree
p25_whitespace_change = testCase "25-whitespace-only change does not propagate" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modB = modLabel proj "b"
      modC = modLabel proj "c"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "def foo() -> int:"
    , "    return 1"
    ]
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def bar() -> int:"
    , "    return a.foo()"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        b.bar()"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "# comment"
    , "def foo() -> int:"
    , "    return 1"
    ]
  out <- buildOutIn proj
  assertBool "did not expect b.act to type check" (not (typechecked out modB))
  assertBool "did not expect c.act to type check" (not (typechecked out modC))

p26_corrupt_ty_header :: TestTree
p26_corrupt_ty_header = testCase "26-corrupt .tydb header forces re-parse" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modA = modLabel proj "a"
      tyA = proj </> "out" </> "types" </> "incremental_cases" </> "a.tydb"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") "aaa = 1\n"
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import a"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(a.aaa)"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  removePathForcibly tyA
  createDirectoryIfMissing True tyA
  writeFileUtf8 (tyA </> "data.mdb") "garbage\n"
  out <- buildOutIn proj
  assertBool "expected a.act to type check after corrupt .tydb" (typechecked out modA)

p26_ty_version_mismatch :: TestTree
p26_ty_version_mismatch = testCase "26b-.tydb version mismatch forces re-parse" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modA = modLabel proj "a"
      tyA = proj </> "out" </> "types" </> "incremental_cases" </> "a.tydb"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") "aaa = 1\n"
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import a"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(a.aaa)"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  rewriteTyVersion tyA (map (+ 1) A.version)
  out <- buildOutIn proj
  assertBool "expected a.act to type check after .tydb version mismatch" (typechecked out modA)
  -- The mismatch is why a.act is checked again, not an error.
  let mentions = filter (".tydb version mismatch" `T.isInfixOf`) (T.lines out)
  assertBool ("expected the version mismatch only as a.act's stale reason\n" ++ T.unpack out) $
    maybe False (".tydb version mismatch" `T.isInfixOf`) (staleReasonFor out "a")
      && all (("Stale " `T.isPrefixOf`) . T.stripStart) mentions

-- | LMDB maps a data.mdb up to the last page that its meta page names, so a
-- build that read a data.mdb cut short below that page (an interrupted copy)
-- died with SIGBUS, every time, until the .tydb was deleted by hand.
p26_cut_short_ty_data :: TestTree
p26_cut_short_ty_data = testCase "26c-.tydb data file cut short forces re-parse" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modA = modLabel proj "a"
      tyA = proj </> "out" </> "types" </> "incremental_cases" </> "a.tydb"
      dataA = tyA </> "data.mdb"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") $ T.unlines $ concat
    [ [ T.pack ("def f" ++ show i ++ "(x: int, s: str) -> list[str]:")
      , T.pack ("    return [s] * (x + " ++ show i ++ ")")
      , ""
      ]
    | i <- [1 .. 600 :: Int] ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import a"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(a.f1(1, \"a\"))"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  size <- getFileSize dataA
  -- Half of the file still holds both meta pages at any page size up to
  -- 64 KiB, so the open reads them and the cut is past them.
  assertBool ("expected a.tydb to span many pages, data.mdb is " ++ show size ++ " bytes")
    (size >= 256 * 1024)
  withFile dataA ReadWriteMode (\h -> hSetFileSize h (size `div` 2))
  out <- buildOutIn proj
  assertBool "expected a.act to type check after its .tydb was cut short" (typechecked out modA)
  assertBool ("expected a.act's stale reason to say that its .tydb is cut short\n" ++ T.unpack out) $
    maybe False (\r -> ".tydb unreadable: " `T.isPrefixOf` r && "is cut short" `T.isInfixOf` r) (staleReasonFor out "a")
  rewritten <- InterfaceFiles.tryReadHeaderSummary tyA
  assertBool "expected the rewritten a.tydb to be readable" (isJust rewritten)
  out2 <- buildOutIn proj
  assertBool "did not expect a.act to type check with its rewritten .tydb" (not (typechecked out2 modA))

p27_overlay_source_provider :: TestTree
p27_overlay_source_provider = testCase "27-overlay snapshots drive readModuleTask" $ do
  let proj = casesProjDir
      src = casesSrcDir
      actA = src </> "a.act"
  ensureCasesProject
  writeFileUtf8 actA "aaa = 1\n"
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import a"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(a.aaa)"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  actAAbs <- canonicalizePath actA
  bytes <- B.readFile actAAbs
  let text = T.unpack (TE.decodeUtf8 bytes)
      snapSame = Source.SourceSnapshot
        { Source.ssText = text
        , Source.ssBytes = bytes
        }
      disk = Source.diskSourceProvider
      spSame = disk { Source.spReadOverlay = \path -> return (if path == actAAbs then Just snapSame else Nothing) }
      -- The acton binary wrote the .tydb, a build of the compiler other
      -- than this test program, which reads it.
      readOpts = C.defaultCompileOptions { C.ignore_compiler_version = True }
  (paths, moduleA) <- Project.findPaths actAAbs C.defaultCompileOptions
  facts <- Compile.newFileFacts
  taskSame <- Compile.readModuleTask spSame quietGlobalOptions readOpts facts paths moduleA actAAbs
  case taskSame of
    Compile.TyTask _ -> pure ()
    _ -> assertFailure "expected TyTask when overlay matches header"
  let textDiff = "\"\"\"Overlay doc\"\"\"\naaa = 2\n"
      bytesDiff = TE.encodeUtf8 (T.pack textDiff)
      snapDiff = Source.SourceSnapshot
        { Source.ssText = textDiff
        , Source.ssBytes = bytesDiff
        }
      spDiff = disk { Source.spReadOverlay = \path -> return (if path == actAAbs then Just snapDiff else Nothing) }
  taskDiff <- Compile.readModuleTask spDiff quietGlobalOptions readOpts facts paths moduleA actAAbs
  case taskDiff of
    Compile.ParseTask miss source _ doc -> do
      miss @?= Compile.SourceChanged
      Compile.sourceText source @?= textDiff
      Compile.sourceBytes source @?= bytesDiff
      doc @?= Just "Overlay doc"
    _ -> assertFailure "expected ParseTask when overlay differs from header"
  case Compile.docIndexEntry C.defaultCompileOptions paths moduleA taskDiff of
    Just (mn, Just doc, _) -> do
      mn @?= A.modName ["incremental_cases", "a"]
      doc @?= "Overlay doc"
    _ -> assertFailure "expected module doc from overlay header"

p28_protocol_extension_deps :: TestTree
p28_protocol_extension_deps = testCase "28-protocol/extension deps are recorded by name" $ do
  let proj = casesProjDir
      src = casesSrcDir
      tyA = proj </> "out" </> "types" </> "incremental_cases" </> "a.tydb"
      tyB = proj </> "out" </> "types" </> "incremental_cases" </> "b.tydb"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "protocol FooProto:"
    , "    foo : () -> int"
    , ""
    , "protocol BazProto:"
    , "    baz : () -> int"
    , ""
    , "protocol BarProto (FooProto, BazProto):"
    , "    bar : () -> int"
    , ""
    , "class Widget:"
    , "    def __init__(self):"
    , "        pass"
    , ""
    , "extension Widget(BarProto):"
    , "    def foo(self) -> int:"
    , "        return 0"
    , "    def baz(self) -> int:"
    , "        return 2"
    , "    def bar(self) -> int:"
    , "        return 1"
    , ""
    , "def uses_proto(x: BarProto) -> int:"
    , "    return 0"
    , ""
    , "def uses_class(x: Widget) -> int:"
    , "    return 0"
    ]
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def runner(x: a.BarProto) -> int:"
    , "    return a.uses_class(a.Widget())"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import a"
    , "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        b.runner(a.Widget())"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  nameHashesA <- readTyNameHashes tyA
  let namesA = sort (map (prstr . InterfaceFiles.nhName) nameHashesA)
  assertBool "expected generated protocol sibling name" ("BazProtoD_BarProto" `elem` namesA)
  assertBool "expected generated extension name" ("BarProtoD_Widget" `elem` namesA)
  let idxName n = A.name n
  extensionsForWidget <- InterfaceFiles.readExtensionsByClass tyA (idxName "Widget")
  extensionsForBarProto <- InterfaceFiles.readExtensionsByProtocol tyA (idxName "BarProto")
  extensionsForFooProto <- InterfaceFiles.readExtensionsByProtocol tyA (idxName "FooProto")
  assertEqual "exact extensions by class" ["BarProtoD_Widget"] (sort (map prstr extensionsForWidget))
  assertEqual "exact extensions by protocol" ["BarProtoD_Widget"] (sort (map prstr extensionsForBarProto))
  assertEqual "exact extensions by inherited protocol" ["BarProtoD_Widget"] (sort (map prstr extensionsForFooProto))
  stored <- InterfaceFiles.readFile tyA
  let I.NModule _ iface _ = InterfaceFiles.storedInterface stored
      extMatch (n, _) = prstr n == "BarProtoD_Widget"
  case find extMatch iface of
    Just (_, I.NExt _ _ ps _ _ _) -> do
      let protoNames = sort [ prstr (A.tcname p) | (_, p) <- ps ]
      assertEqual "extension protocol mro" (sort ["incremental_cases.a.BarProto", "incremental_cases.a.BazProto", "incremental_cases.a.FooProto"]) protoNames
    _ -> assertFailure "missing extension NameInfo for BarProtoD_Widget"
  (pubDeps, implDeps) <- readTyDeps tyB "runner"
  let expectedPub = sort ["__builtin__.int", "incremental_cases.a.BarProto", "incremental_cases.a.Widget", "incremental_cases.a.uses_class"]
      expectedImpl = sort ["incremental_cases.a.BarProto", "incremental_cases.a.Widget", "incremental_cases.a.uses_class"]
  assertEqual "runner pub deps" expectedPub pubDeps
  assertEqual "runner impl deps" expectedImpl implDeps

p29_protocol_impl_rebuild :: TestTree
p29_protocol_impl_rebuild = testCase "29-protocol impl change triggers back jobs and new binary" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modA = modLabel proj "a"
      modB = modLabel proj "b"
      modC = modLabel proj "c"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "protocol FooProto:"
    , "    foo : () -> int"
    , ""
    , "protocol BazProto:"
    , "    baz : () -> int"
    , ""
    , "protocol BarProto (FooProto, BazProto):"
    , "    bar : () -> int"
    , ""
    , "class Widget:"
    , "    def __init__(self):"
    , "        pass"
    , ""
    , "extension Widget(BarProto):"
    , "    def foo(self) -> int:"
    , "        return 1"
    , "    def baz(self) -> int:"
    , "        return 2"
    , "    def bar(self) -> int:"
    , "        return 3"
    , ""
    , "def value() -> int:"
    , "    return Widget().bar()"
    ]
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def calc() -> int:"
    , "    return a.value()"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(b.calc())"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  out1 <- runBinaryIn proj "c"
  out1 @?= "3\n"
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "protocol FooProto:"
    , "    foo : () -> int"
    , ""
    , "protocol BazProto:"
    , "    baz : () -> int"
    , ""
    , "protocol BarProto (FooProto, BazProto):"
    , "    bar : () -> int"
    , ""
    , "class Widget:"
    , "    def __init__(self):"
    , "        pass"
    , ""
    , "extension Widget(BarProto):"
    , "    def foo(self) -> int:"
    , "        return 1"
    , "    def baz(self) -> int:"
    , "        return 5"
    , "    def bar(self) -> int:"
    , "        return 6"
    , ""
    , "def value() -> int:"
    , "    return Widget().bar()"
    ]
  out2 <- buildOutIn proj
  assertBool "expected a.act to type check" (typechecked out2 modA)
  assertBool "did not expect b.act to type check" (not (typechecked out2 modB))
  assertBool "did not expect c.act to type check" (not (typechecked out2 modC))
  assertBool "expected b.act to compile codegen" (compiled out2 modB)
  assertBool "expected c.act to compile codegen" (compiled out2 modC)
  out2Run <- runBinaryIn proj "c"
  out2Run @?= "6\n"

p30_only_build :: TestTree
p30_only_build = testCase "30-only-build skips front passes" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modA = modLabel proj "a"
      modB = modLabel proj "b"
      modC = modLabel proj "c"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") "aaa = 1\n"
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def bar() -> int:"
    , "    return a.aaa"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        b.bar()"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  writeFileUtf8 (src </> "a.act") "aaa = 2\n"
  res2@(ec2, out2) <- runActonIn proj ["build", "--color", "never", "--verbose", "--only-build"]
  assertExitSuccess "only-build" res2
  assertBool "did not expect a.act to type check" (not (typechecked out2 modA))
  assertBool "did not expect b.act to type check" (not (typechecked out2 modB))
  assertBool "did not expect c.act to type check" (not (typechecked out2 modC))
  assertBool "did not expect b.act to compile codegen" (not (compiled out2 modB))
  assertBool "did not expect c.act to compile codegen" (not (compiled out2 modC))

  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def bar() -> int:"
    , "    return a.aaa"
    , ")"
    ]
  res3@(ec3, out3) <- runActonIn proj ["build", "--color", "never", "--verbose", "--only-build"]
  assertExitSuccess "only-build with invalid body" res3
  assertBool "did not expect invalid b.act to type check in only-build" (not (typechecked out3 modB))
  assertBool "did not expect c.act to type check after invalid b.act in only-build" (not (typechecked out3 modC))
  assertBool "did not expect parse diagnostics in only-build" (not ("Syntax error" `T.isInfixOf` out3))

p31_missing_interfaces :: TestTree
p31_missing_interfaces = testCase "31-missing interfaces rebuild front passes" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modA = modLabel proj "a"
      modB = modLabel proj "b"
      modC = modLabel proj "c"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") "aaa = 1\n"
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def bar() -> int:"
    , "    return a.aaa"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        b.bar()"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  interfaces <- InterfaceFiles.listInterfaceDirsRecursive (proj </> "out/types")
  mapM_ removePathForcibly interfaces
  out <- buildOutIn proj
  assertBool "expected a.act to type check" (typechecked out modA)
  assertBool "expected b.act to type check" (typechecked out modB)
  assertBool "expected c.act to type check" (typechecked out modC)

p32_project_alt_output :: TestTree
p32_project_alt_output = testCase "32-project --types emits output" $ do
  let proj = casesProjDir
      src = casesSrcDir
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") "aaa = 1\n"
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import a"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(a.aaa)"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  res@(ec, out) <- runActonIn proj ["build", "--color", "never", "--types"]
  assertExitSuccess "project types" res
  assertBool "expected types dump" (T.isInfixOf "== types:" out)

p33_comprehensive_hashes :: TestTree
p33_comprehensive_hashes = testCase "33-comprehensive hash propagation" $ do
  let proj = casesProjDir
      src = casesSrcDir
      modA = modLabel proj "a"
      modB = modLabel proj "b"
      modC = modLabel proj "c"
      tyA = proj </> "out" </> "types" </> "incremental_cases" </> "a.tydb"
      tyB = proj </> "out" </> "types" </> "incremental_cases" </> "b.tydb"
  ensureCasesProjectWithDeps [("libfoo", "deps/libfoo")]
  depDir <- ensureDepProject proj "libfoo"
  let depSrc = depDir </> "src" </> "lib.act"
      libfooSource depConst addBonus =
        let bonusLines =
              if addBonus
                then [ "    bonus : () -> int"
                     , "    def bonus(self) -> int:"
                     , "        return self.mega() + 1"
                     ]
                else []
        in T.unlines $ concat
            [ [ "protocol BaseProto:"
              , "    base : () -> int"
              , "    def base(self) -> int:"
              , "        return 1"
              , ""
              , "protocol ExtraProto:"
              , "    extra : () -> int"
              , "    def extra(self) -> int:"
              , "        return 2"
              , ""
              , "protocol MegaProto (BaseProto, ExtraProto):"
              , "    mega : () -> int"
              , "    def mega(self) -> int:"
              , "        return self.base() + self.extra()"
              ]
            , bonusLines
            , [ ""
              , "class DepClass:"
              , "    def __init__(self, v: int):"
              , "        self.v = v"
              , "    def base(self) -> int:"
              , "        return self.v"
              , "    def extra(self) -> int:"
              , "        return self.v + 1"
              , ""
              , "extension DepClass(MegaProto):"
              , "    def mega(self) -> int:"
              , "        return self.base() + self.extra()"
              , ""
              , "dep_const = " <> T.pack (show depConst)
              , ""
              , "def dep_value() -> int:"
              , "    return DepClass(dep_const).mega()"
              ]
            ]
  writeFileUtf8 depSrc (libfooSource 5 False)
  writeFileUtf8 (src </> "a.act") $ T.unlines
    [ "import libfoo.lib"
    , ""
    , "const = 7"
    , "x, y = 1, 2"
    , ""
    , "def add(n: int) -> int:"
    , "    return n + const"
    , ""
    , "class Local:"
    , "    def __init__(self, v: int):"
    , "        self.v = v"
    , "    def get(self) -> int:"
    , "        return self.v"
    , ""
    , "actor Worker(v: int):"
    , "    pass"
    , ""
    , "def dep_call() -> int:"
    , "    return libfoo.lib.dep_value()"
    ]
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , "import libfoo.lib"
    , ""
    , "def use_types(x: a.Local, w: a.Worker) -> int:"
    , "    return a.add(x.get())"
    , ""
    , "def use_values() -> int:"
    , "    return a.add(libfoo.lib.dep_const) + a.dep_call()"
    , ""
    , "def use_method(x: a.Local) -> int:"
    , "    return x.get()"
    , ""
    , "def use_actor(w: a.Worker) -> int:"
    , "    return 0"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import a"
    , "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        l = a.Local(3)"
    , "        print(b.use_values() + b.use_method(l))"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  let tyDep = depDir </> "out" </> "types" </> "libfoo" </> "lib.tydb"
  depNameHashes <- readTyNameHashes tyDep
  let depNames = sort (map (prstr . InterfaceFiles.nhName) depNameHashes)
  assertBool "expected derived proto name" ("ExtraProtoD_MegaProto" `elem` depNames)
  assertBool "expected extension name" ("MegaProtoD_DepClass" `elem` depNames)
  case find (\nh -> prstr (InterfaceFiles.nhName nh) == "ExtraProtoD_MegaProto") depNameHashes of
    Nothing -> assertFailure "missing ExtraProtoD_MegaProto in libfoo"
    Just nh ->
      assertBool "expected empty pub hash for derived proto" (B.null (InterfaceFiles.nhPubHash nh))
  (pubTypes, implTypes) <- readTyDeps tyB "use_types"
  assertDepsContain "use_types pub deps" ["incremental_cases.a.Local", "incremental_cases.a.Worker", "incremental_cases.a.add"] pubTypes
  assertDepsContain "use_types impl deps" ["incremental_cases.a.add"] implTypes
  (pubVals, implVals) <- readTyDeps tyB "use_values"
  assertDepsContain "use_values pub deps" ["incremental_cases.a.add", "incremental_cases.a.dep_call", "libfoo.lib.dep_const"] pubVals
  assertDepsContain "use_values impl deps" ["incremental_cases.a.add", "incremental_cases.a.dep_call", "libfoo.lib.dep_const"] implVals
  (pubActor, _) <- readTyDeps tyB "use_actor"
  assertDepsContain "use_actor pub deps" ["incremental_cases.a.Worker"] pubActor
  (_, implDepCall) <- readTyDeps tyA "dep_call"
  assertDepsContain "dep_call impl deps" ["libfoo.lib.dep_value"] implDepCall
  out1 <- runBinaryIn proj "c"
  out1 @?= "26\n"
  writeFileUtf8 depSrc (libfooSource 5 True)
  out2 <- buildOutIn proj
  assertBool "did not expect a.act to type check" (not (typechecked out2 modA))
  assertBool "did not expect b.act to type check" (not (typechecked out2 modB))
  assertBool "did not expect c.act to type check" (not (typechecked out2 modC))
  out2Run <- runBinaryIn proj "c"
  out2Run @?= "26\n"
  writeFileUtf8 depSrc (libfooSource 8 True)
  out3 <- buildOutIn proj
  assertBool "did not expect a.act to type check" (not (typechecked out3 modA))
  assertBool "did not expect b.act to type check" (not (typechecked out3 modB))
  assertBool "did not expect c.act to type check" (not (typechecked out3 modC))
  assertBool "expected a.act to compile codegen" (compiled out3 modA)
  assertBool "expected b.act to compile codegen" (compiled out3 modB)
  assertBool "expected c.act to compile codegen" (compiled out3 modC)
  out3Run <- runBinaryIn proj "c"
  out3Run @?= "35\n"

p34_removed_import_module :: TestTree
p34_removed_import_module = testCase "34-removed imported module fails before Zig" $ do
  let proj = casesProjDir
      src = casesSrcDir
      outA = proj </> "out" </> "types" </> "incremental_cases" </> "a"
  ensureCasesProject
  writeFileUtf8 (src </> "a.act") "aaa = 1\n"
  writeFileUtf8 (src </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def bar() -> int:"
    , "    return a.aaa"
    ]
  writeFileUtf8 (src </> "c.act") $ T.unlines
    [ "import b"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(b.bar())"
    , "        env.exit(0)"
    ]
  _ <- buildOutIn proj
  supportExists <- artifactExists (outA ++ ".closures.inc")
  assertBool "expected closure support for a before deleting it" supportExists
  removeFile (src </> "a.act")
  res@(ec, out) <- runActonIn proj ["build", "--color", "never", "--verbose"]
  assertExitFailure "build after deleting imported module" 1 res
  mapM_ (\ext -> do
    exists <- artifactExists (outA ++ ext)
    assertBool ("did not expect stale generated " ++ outA ++ ext) (not exists))
    [".tydb", ".c", ".h", ".closures.inc"]
  assertBool "expected missing import diagnostic"
    (T.isInfixOf "Type interface file not found for a" out)
  assertBool "expected the diagnostic at the import" (T.isInfixOf "import a" out)
  assertBool "did not expect Zig build to run" (not (T.isInfixOf "zigCmd:" out))

p35_changed_path_keeps_unaffected_provider :: TestTree
p35_changed_path_keeps_unaffected_provider =
  testCase "35-changed-path incremental keeps unchanged providers" $ do
    let proj = casesProjDir
        src = casesSrcDir
        actA = src </> "a.act"
        actB = src </> "b.act"
        actC = src </> "c.act"
        actMain = src </> "main.act"
        opts = C.defaultCompileOptions { C.only_build = True }
    ensureCasesProject
    writeFileUtf8 actA "aaa = 1\n"
    writeFileUtf8 actC "ccc = 10\n"
    writeFileUtf8 actB $ T.unlines
      [ "import a"
      , "import c"
      , ""
      , "def bar() -> int:"
      , "    return a.aaa + c.ccc"
      ]
    writeFileUtf8 actMain $ T.unlines
      [ "import b"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(b.bar())"
      , "        env.exit(0)"
      ]
    _ <- buildOutIn proj
    writeFileUtf8 actA "aaa = 2\n"
    actAAbs <- canonicalizePath actA
    actMainAbs <- canonicalizePath actMain
    sched <- Compile.newCompileScheduler quietGlobalOptions
    plan <- planBuild Source.diskSourceProvider quietGlobalOptions sched opts (Compile.PlanRequest [actMainAbs] Compile.SelectedFiles (Just [actAAbs]))
    bTask <- case find (\t -> Compile.tkMod (Compile.gtKey t) == A.modName ["incremental_cases","b"]) (Compile.cpNeededTasks plan) of
      Just t -> pure t
      Nothing -> assertFailure "expected b in changed-path compile plan" >> fail "missing b task"
    let bProviders = Compile.gtImportProviders bTask
    assertBool "expected provider for changed import a" (M.member (A.modName ["a"]) bProviders)
    assertBool "expected provider for unchanged import c" (M.member (A.modName ["c"]) bProviders)

p35_dbp_changed_path_includes_provider :: TestTree
p35_dbp_changed_path_includes_provider =
  testCase "35-dbp changed-path incremental includes dbp consumers" $ do
    let proj = casesProjDir
        src = casesSrcDir
        actProvider = src </> "provider.act"
        actA = src </> "a.act"
        actB = src </> "b.act"
        actMain = src </> "main.act"
        opts = C.defaultCompileOptions
          { C.skip_build = True
          }
    ensureCasesProject
    writeFileUtf8 actProvider $ T.unlines
      [ "def used() -> int:"
      , "    return 1"
      , ""
      , "def other() -> int:"
      , "    return 2"
      ]
    writeFileUtf8 actA $ T.unlines
      [ "import provider"
      , ""
      , "def fa() -> int:"
      , "    return provider.used()"
      ]
    writeFileUtf8 actB $ T.unlines
      [ "import provider"
      , ""
      , "def fb() -> int:"
      , "    return provider.used()"
      ]
    writeFileUtf8 actMain $ T.unlines
      [ "import a"
      , "import b"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(a.fa() + b.fb())"
      , "        env.exit(0)"
      ]
    _ <- buildOutInArgs proj ["--skip-build"]
    writeFileUtf8 actA $ T.unlines
      [ "import provider"
      , ""
      , "def fa() -> int:"
      , "    return provider.other()"
      ]
    actAAbs <- canonicalizePath actA
    actMainAbs <- canonicalizePath actMain
    sched <- Compile.newCompileScheduler quietGlobalOptions
    plan <- planBuild Source.diskSourceProvider quietGlobalOptions sched opts (Compile.PlanRequest [actMainAbs] Compile.SelectedFiles (Just [actAAbs]))
    let selectedMods = [ Compile.tkMod (Compile.gtKey t) | t <- Compile.cpNeededTasks plan ]
    assertBool "expected changed-path plan to include DBP provider"
      (A.modName ["incremental_cases","provider"] `elem` selectedMods)
    assertBool "expected unchanged sibling consumer to register DBP interest"
      (A.modName ["incremental_cases","b"] `elem` selectedMods)

p36_removed_dep_name_triggers_front_refresh :: TestTree
p36_removed_dep_name_triggers_front_refresh =
  testCase "36-removed dep name forces front refresh" $ do
    let proj = casesProjDir
        src = casesSrcDir
    ensureCasesProjectWithDeps [("libfoo", "deps/libfoo")]
    depDir <- ensureDepProject proj "libfoo"
    let depSrc = depDir </> "src" </> "lib.act"
    writeFileUtf8 depSrc $ T.unlines
      [ "def foo() -> int:"
      , "    return 1"
      ]
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "import libfoo.lib"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(libfoo.lib.foo())"
      , "        env.exit(0)"
      ]
    res1 <- runActonIn proj ["build", "--color", "never", "--skip-build"]
    assertExitSuccess "initial build" res1
    writeFileUtf8 depSrc $ T.unlines
      [ "def bar() -> int:"
      , "    return 2"
      ]
    res2@(_ec2, out2) <- runActonIn proj ["build", "--color", "never", "--verbose", "--skip-build"]
    assertExitFailure "rebuild after removing imported dep name" 1 res2
    assertBool "expected stale-cache log for missing dep hash"
      (T.isInfixOf "missing dep hashes in" out2 && T.isInfixOf "libfoo.lib.foo" out2)
    assertBool "did not expect internal hash-missing diagnostic"
      (not (T.isInfixOf "Hash info missing for libfoo.lib.foo" out2))

-- | Module a with one public name, the function x, and module b that calls
-- it. x is a function because a module-level variable also gives its
-- module a public name of its own (W_x_3 for x = 1), so a would not end up
-- without public names.
writeOnePublicNameFixture :: IO ()
writeOnePublicNameFixture = do
  ensureCasesProject
  writeFileUtf8 (casesSrcDir </> "a.act") $ T.unlines
    [ "def x() -> int:"
    , "    return 1"
    ]
  writeFileUtf8 (casesSrcDir </> "b.act") $ T.unlines
    [ "import a"
    , ""
    , "def fb() -> int:"
    , "    return a.x()"
    ]

-- | Rename a's only public name to a private one, which leaves a without
-- public names and b with a use of a name a no longer exports.
makeOnlyPublicNamePrivate :: IO ()
makeOnlyPublicNamePrivate =
  writeFileUtf8 (casesSrcDir </> "a.act") $ T.unlines
    [ "def _x() -> int:"
    , "    return 1"
    ]

p36b_private_name_rechecks_dependent :: TestTree
p36b_private_name_rechecks_dependent =
  testCase "36b-name made private rechecks its dependent" $ do
    let modB = modLabel casesProjDir "b"
    writeOnePublicNameFixture
    res1 <- runActonIn casesProjDir ["build", "--color", "never", "--skip-build"]
    assertExitSuccess "initial build" res1
    makeOnlyPublicNamePrivate
    -- --verbose reads a's name map from its old .tydb before a is checked
    -- again, to report a's hash deltas.
    res2@(_ec2, out2) <- runActonIn casesProjDir ["build", "--color", "never", "--verbose", "--skip-build"]
    assertExitFailure "rebuild after making a.x private" 1 res2
    assertBool ("expected b to find a.x missing\n" ++ T.unpack out2)
      (T.isInfixOf "missing dep hashes in pub incremental_cases.a.x" out2)
    assertBool ("did not expect b to reuse its .tydb\n" ++ T.unpack out2)
      (not (fresh out2 modB))
    assertBool ("expected b's type error\n" ++ T.unpack out2)
      (T.isInfixOf "Module a does not export x" out2)

p36c_private_name_rechecks_dependent_on_one_scheduler :: TestTree
p36c_private_name_rechecks_dependent_on_one_scheduler =
  testCase "36c-name made private rechecks its dependent on one scheduler" $ do
    writeOnePublicNameFixture
    proj <- canonicalizePath casesProjDir
    opts <- inProcessCompileOptions
    -- The diagnostics b reports, rendered. A build that ends ok reports
    -- none, so after the second build these are that build's.
    reportedByB <- newIORef []
    let onEvent (Compile.Diagnostics t diags)
          | Compile.tkMod (Compile.gtKey t) == A.modName ["incremental_cases", "b"] =
              mapM_ (logLine reportedByB . renderDiagnostic) diags
        onEvent _ = return ()
        renderDiagnostic d = show (unAnnotate (prettyDiagnostic WithoutUnicode (TabSize 4) d))
    -- Both builds run on one scheduler, as the generations of a watch do.
    sched <- Compile.newCompileScheduler quietGlobalOptions
    let build = buildOnScheduler Source.diskSourceProvider quietGlobalOptions onEvent sched proj opts
    first <- build
    assertEqual "first build" "result ok" first
    makeOnlyPublicNamePrivate
    second <- build
    diagnostics <- takeLines reportedByB
    assertEqual ("second build\n" ++ unlines diagnostics) "result errors" second
    assertBool ("expected b's type error\n" ++ unlines diagnostics)
      (any ("Module a does not export x" `isInfixOf`) diagnostics)

p37_impl_refresh_missing_dep_hashes_reruns_front :: TestTree
p37_impl_refresh_missing_dep_hashes_reruns_front =
  testCase "37-missing dep rows rerun front passes" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modMain = modLabel proj "main"
    ensureCasesProjectWithDeps [("libfoo", "deps/libfoo")]
    depDir <- ensureDepProject proj "libfoo"
    let depSrc = depDir </> "src" </> "lib.act"
        tyMain = proj </> "out" </> "types" </> "incremental_cases" </> "main.tydb"
    let mainV1 = T.unlines
          [ "import libfoo.lib"
          , ""
          , "def value() -> int:"
          , "    return libfoo.lib.foo() + libfoo.lib.bar()"
          , ""
          , "actor main(env: Env):"
          , "    action def __startup__():"
          , "        print(value())"
          , "        env.exit(0)"
          ]
    writeFileUtf8 depSrc $ T.unlines
      [ "def foo() -> int:"
      , "    return 1"
      , ""
      , "def bar() -> int:"
      , "    return 2"
      ]
    writeFileUtf8 (src </> "main.act") mainV1
    res1 <- runActonIn proj ["build", "--color", "never", "--skip-build"]
    assertExitSuccess "initial build" res1
    -- Drop ALL of main's per-name dep rows for libfoo.lib while keeping main's
    -- source (and stored source hash) unchanged. When the dep's impl then
    -- changes, the staleness scan finds the module-level hash drifted but no
    -- per-name rows to break the change down by -- exactly the missing-dep-row
    -- condition that must fall back to rerunning the front passes. (The old
    -- scenario dropped a single, no-longer-used name's row and only passed
    -- because the source-meta refresh rewrote -- and thereby emptied -- ALL the
    -- dep rows; the refresh no longer touches them.)
    rewriteTySrcHashAndNameHashes tyMain (SHA256.hash (TE.encodeUtf8 mainV1))
      (dropTyDepByLabel "libfoo.lib.foo" . dropTyDepByLabel "libfoo.lib.bar")
    writeFileUtf8 depSrc $ T.unlines
      [ "def foo() -> int:"
      , "    return 10"
      , ""
      , "def bar() -> int:"
      , "    return 2"
      ]
    res2@(_ec2, out2) <- runActonIn proj ["build", "--color", "never", "--verbose", "--skip-build"]
    assertExitSuccess "rebuild after impl refresh dep hash miss" res2
    assertBool ("expected missing dep-row fallback log\n" ++ T.unpack out2)
      (T.isInfixOf "missing dep hashes in rows libfoo" out2)
    assertBool ("did not expect internal hash-missing diagnostic\n" ++ T.unpack out2)
      (not (T.isInfixOf "Hash info missing for libfoo.lib.bar" out2))
    assertBool ("did not expect internal NoItem failure\n" ++ T.unpack out2)
      (not (T.isInfixOf "NoItem" out2))
    assertBool ("expected main.act to type check after fallback\n" ++ T.unpack out2) (typechecked out2 modMain)

p38_project_lock_blocks_build :: TestTree
p38_project_lock_blocks_build =
  testCase "38-project lock blocks concurrent build" $ do
    let proj = casesProjDir
        src = casesSrcDir
    ensureCasesProject
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "actor main(env: Env):"
      , "    action def __startup__():"
      , "        env.exit(0)"
      ]
    actonExe <- actonPath
    res <- Project.withProjectLock proj $ do
      (_, mOut, mErr, ph) <- createProcess
        (proc actonExe ["build", "--color", "never", "--jobs", "1"])
          { cwd = Just proj
          , std_out = CreatePipe
          , std_err = CreatePipe
          }
      let outH = requirePipe "stdout" mOut
          errH = requirePipe "stderr" mErr
      (do
          waited <- timeout 10000000 (waitForLockNotice outH)
          case waited of
            Nothing -> assertFailure "build did not wait for .acton.lock"
            Just () -> pure ()
          pure (ph, outH, errH))
        `E.onException` do
          terminateProcess ph
          _ <- waitForProcess ph
          pure ()
    let (ph, outH, errH) = res
    ec <- waitForProcess ph
    out <- T.hGetContents outH
    err <- T.hGetContents errH
    assertEqual ("build should succeed after lock is released\n" ++ T.unpack (out <> err))
      ExitSuccess ec
  where
    waitForLockNotice :: Handle -> IO ()
    waitForLockNotice h = do
      line <- T.hGetLine h
      unless (T.isInfixOf "Waiting for compiler lock in" line) $
        waitForLockNotice h

    requirePipe :: String -> Maybe Handle -> Handle
    requirePipe label =
      maybe (error ("missing " ++ label ++ " pipe for lock wait test")) id

p39_background_lock_does_not_block_build :: TestTree
p39_background_lock_does_not_block_build =
  testCase "39-background compiler lock does not block build" $ do
    let proj = casesProjDir
        src = casesSrcDir
    ensureCasesProject
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "actor main(env: Env):"
      , "    action def __startup__():"
      , "        env.exit(0)"
      ]
    withBackgroundCompilerLockHeld proj $ do
      res@(_ec, out) <- runActonIn proj ["build", "--color", "never", "--verbose"]
      assertExitSuccess "build should run under .acton.compile.lock" res
      assertBool ("expected build to rerun front passes while background lock is held\n" ++ T.unpack out)
        (typechecked out "incremental_cases.main")

p40_background_lock_blocks_watch :: TestTree
p40_background_lock_blocks_watch =
  testCase "40-background compiler lock blocks watch" $ do
    let proj = casesProjDir
        src = casesSrcDir
    ensureCasesProject
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "actor main(env: Env):"
      , "    action def __startup__():"
      , "        env.exit(0)"
      ]
    withBackgroundCompilerLockHeld proj $ do
      actonExe <- actonPath
      (_, _, _, ph) <- createProcess (proc actonExe ["build", "--watch", "--color", "never", "--jobs", "1"]) { cwd = Just proj }
      (do
          mExit <- timeout 5000000 (waitForProcess ph)
          case mExit of
            Nothing -> do
              terminateProcess ph
              _ <- waitForProcess ph
              assertFailure "watch should fail within 5s when .acton.compile.lock is already held"
            Just ExitSuccess ->
              assertFailure "watch should not succeed when .acton.compile.lock is already held"
            Just (ExitFailure _) ->
              pure ())
        `E.onException` do
          terminateProcess ph
          _ <- waitForProcess ph
          pure ()

p41_stale_header_missing_import_reparses_source :: TestTree
p41_stale_header_missing_import_reparses_source =
  testCase "41-stale header missing import reparses source" $ do
    let proj = casesProjDir
        src = casesSrcDir
        actA = src </> "a.act"
        actB = src </> "b.act"
        tyB = proj </> "out" </> "types" </> "incremental_cases" </> "b.tydb"
        outA = proj </> "out" </> "types" </> "incremental_cases" </> "a"
        modB = modLabel proj "b"
    ensureCasesProject
    writeFileUtf8 actA "aaa = 1\n"
    writeFileUtf8 actB $ T.unlines
      [ "import a"
      , ""
      , "def bar() -> int:"
      , "    return a.aaa"
      ]
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "import b"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(b.bar())"
      , "        env.exit(0)"
      ]
    _ <- buildOutIn proj
    writeFileUtf8 actB $ T.unlines
      [ "def bar() -> int:"
      , "    return 7"
      ]
    tyTime <- InterfaceFiles.interfaceModifiedTime tyB
    setModificationTime actB (addUTCTime (-10) tyTime)
    removeFile actA
    res@(_ec, out) <- runActonIn proj ["build", "--color", "never", "--verbose"]
    assertExitSuccess "build after stale header import removal" res
    mapM_ (\ext -> do
      exists <- artifactExists (outA ++ ext)
      assertBool ("did not expect stale generated " ++ outA ++ ext) (not exists))
      [".tydb", ".c", ".h", ".closures.inc"]
    assertBool "expected b.act to type check after stale header reparse"
      (typechecked out modB)
    assertBool ("did not expect stale import diagnostic\n" ++ T.unpack out)
      (not (T.isInfixOf "Type interface file not found or unreadable for a" out))

p42_metadata_drift_refreshes_header :: TestTree
p42_metadata_drift_refreshes_header =
  testCase "42-metadata drift refreshes header" $ do
    let proj = casesProjDir
        src = casesSrcDir
        actA = src </> "a.act"
        tyA = proj </> "out" </> "types" </> "incremental_cases" </> "a.tydb"
        modA = modLabel proj "a"
    ensureCasesProject
    writeFileUtf8 actA "aaa = 1\n"
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "import a"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(a.aaa)"
      , "        env.exit(0)"
      ]
    _ <- buildOutIn proj
    metaBefore <- readTySourceMeta tyA
    threadDelay 1000000
    touch actA
    out <- buildOutIn proj
    metaAfter <- readTySourceMeta tyA
    currentMeta <- sourceFileMetaForPath actA
    assertBool "did not expect a.act to type check after metadata-only drift"
      (not (typechecked out modA))
    assertBool "expected .tydb header to carry source metadata"
      (isJust metaAfter)
    assertBool "expected metadata drift to update cached source metadata"
      (metaBefore /= metaAfter)
    metaAfter @?= Just currentMeta

p43_equal_act_ty_mtime_hashes_source :: TestTree
p43_equal_act_ty_mtime_hashes_source =
  testCase "43-equal act/ty mtimes still hash source" $ do
    let proj = casesProjDir
        src = casesSrcDir
        actA = src </> "a.act"
        actB = src </> "b.act"
        tyB = proj </> "out" </> "types" </> "incremental_cases" </> "b.tydb"
        tyBData = tyB </> "data.mdb"
        outA = proj </> "out" </> "types" </> "incremental_cases" </> "a"
        modB = modLabel proj "b"
    ensureCasesProject
    writeFileUtf8 actA "aaa = 1\n"
    writeFileUtf8 actB $ T.unlines
      [ "import a"
      , ""
      , "def bar() -> int:"
      , "    return a.aaa"
      ]
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "import b"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(b.bar())"
      , "        env.exit(0)"
      ]
    _ <- buildOutIn proj
    writeFileUtf8 actB $ T.unlines
      [ "def bar() -> int:"
      , "    return 7"
      ]
    rewriteTySourceMeta tyB Nothing
    tyStatus <- getFileStatus tyBData
    let tyMTimeNs = InterfaceFiles.posixNanoseconds (modificationTimeHiRes tyStatus)
    setFileMTimeNs actB tyMTimeNs
    currentMeta <- sourceFileMetaForPath actB
    rewriteTySourceMeta tyB (Just currentMeta)
    setFileMTimeNs tyBData tyMTimeNs
    metaAfter <- readTySourceMeta tyB
    metaAfter @?= Just currentMeta
    removeFile actA
    res@(_ec, out) <- runActonIn proj ["build", "--color", "never", "--verbose"]
    assertExitSuccess "build after equal act/ty mtime stale header" res
    mapM_ (\ext -> do
      exists <- artifactExists (outA ++ ext)
      assertBool ("did not expect stale generated " ++ outA ++ ext) (not exists))
      [".tydb", ".c", ".h", ".closures.inc"]
    assertBool "expected b.act to type check after equal-mtime hash check"
      (typechecked out modB)
    assertBool ("did not expect stale import diagnostic\n" ++ T.unpack out)
      (not (T.isInfixOf "Type interface file not found or unreadable for a" out))

p44_provider_import_rename_reruns_dependent_front :: TestTree
p44_provider_import_rename_reruns_dependent_front =
  testCase "44-provider import rename reruns dependent front passes" $ do
    let proj = casesProjDir
        src = casesSrcDir
        actMain = src </> "main.act"
        actBase = src </> "base.act"
        oldPkgDir = src </> "oldpkg"
        newPkgDir = src </> "newpkg"
        modMain = modLabel proj "main"
        modBase = modLabel proj "base"
    ensureCasesProject
    createDirectoryIfMissing True oldPkgDir
    writeFileUtf8 actMain $ T.unlines
      [ "import base"
      , ""
      , "class Derived(base.Base):"
      , "    pass"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        env.exit(0)"
      ]
    writeFileUtf8 actBase $ T.unlines
      [ "import oldpkg.ttt as ttt"
      , ""
      , "class Base(ttt.TransformFunction):"
      , "    pass"
      ]
    writeFileUtf8 (src </> "oldpkg.act") ""
    writeFileUtf8 (oldPkgDir </> "ttt.act") $ T.unlines
      [ "class TransformFunction(object):"
      , "    pass"
      ]
    res1 <- runActonIn proj ["build", "--color", "never", "--skip-build"]
    assertExitSuccess "initial build before provider import rename" res1
    createDirectoryIfMissing True newPkgDir
    writeFileUtf8 actBase $ T.unlines
      [ "import newpkg.ttt as ttt"
      , ""
      , "class Base(ttt.TransformFunction):"
      , "    pass"
      ]
    writeFileUtf8 (src </> "newpkg.act") ""
    writeFileUtf8 (newPkgDir </> "ttt.act") $ T.unlines
      [ "class TransformFunction(object):"
      , "    pass"
      ]
    removeFile (src </> "oldpkg.act")
    removeFile (oldPkgDir </> "ttt.act")
    removeDirIfExists oldPkgDir
    res2@(_ec2, out2) <- runActonIn proj ["build", "--color", "never", "--verbose", "--skip-build"]
    assertExitSuccess "rebuild after provider import rename" res2
    assertBool ("expected base.act to type check after provider import rename\n" ++ T.unpack out2)
      (typechecked out2 modBase)
    assertBool ("expected main.act to type check after provider import rename\n" ++ T.unpack out2)
      (typechecked out2 modMain)
    assertBool ("did not expect stale transitive import diagnostic\n" ++ T.unpack out2)
      (not (T.isInfixOf "Type interface file not found or unreadable for oldpkg.ttt" out2))
    assertBool ("expected stale-cache log for missing transitive dep hash\n" ++ T.unpack out2)
      (T.isInfixOf "missing dep hashes in" out2 && T.isInfixOf "oldpkg.ttt.TransformFunction" out2)

p45_tydb_records_local_name_dependencies :: TestTree
p45_tydb_records_local_name_dependencies =
  testCase "45-tydb records local name dependencies" $ do
    let proj = casesProjDir
        src = casesSrcDir
        tyA = proj </> "out" </> "types" </> "incremental_cases" </> "a.tydb"
    ensureCasesProject
    writeFileUtf8 (src </> "a.act") $ T.unlines
      [ "def base() -> int:"
      , "    return 1"
      , ""
      , "def mid() -> int:"
      , "    return base()"
      , ""
      , "def top() -> int:"
      , "    return mid()"
      , ""
      , "class Box:"
      , "    def __init__(self, v: int):"
      , "        self.v = v"
      , "    def get(self) -> int:"
      , "        return self.v"
      , ""
      , "def make_box() -> Box:"
      , "    return Box(top())"
      , ""
      , "class Container:"
      , "    def __init__(self):"
      , "        pass"
      , ""
      , "def local_container_name(x: object) -> bool:"
      , "    return isinstance(x, Container)"
      ]
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "import a"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(a.make_box().get())"
      , "        env.exit(0)"
      ]
    _ <- buildOutIn proj
    (topPub, topImpl) <- readTyLocalDeps tyA "top"
    assertDepsContain "top pub local deps" ["mid"] topPub
    assertDepsContain "top impl local deps" ["mid"] topImpl
    (midPub, midImpl) <- readTyLocalDeps tyA "mid"
    assertDepsContain "mid pub local deps" ["base"] midPub
    assertDepsContain "mid impl local deps" ["base"] midImpl
    (boxPub, boxImpl) <- readTyLocalDeps tyA "make_box"
    assertDepsContain "make_box pub local deps" ["Box", "top"] boxPub
    assertDepsContain "make_box impl local deps" ["Box", "top"] boxImpl
    (containerPub, containerImpl) <- readTyLocalDeps tyA "local_container_name"
    assertDepsContain "local_container_name pub local deps" ["Container"] containerPub
    assertDepsContain "local_container_name impl local deps" ["Container"] containerImpl

p46_huge_module_skips_doc_output :: TestTree
p46_huge_module_skips_doc_output =
  testCase "46-huge module skips doc output" $ do
    let opts = C.defaultCompileOptions
    assertBool "doc output should run at the threshold"
      (Compile.shouldGenerateDocOutput opts False Compile.docNameCountThreshold)
    assertBool "doc output should skip above the threshold"
      (not (Compile.shouldGenerateDocOutput opts False (Compile.docNameCountThreshold + 1)))
    assertBool "skip-build should skip doc output"
      (not (Compile.shouldGenerateDocOutput opts{ C.skip_build = True } False 1))
    assertBool "temporary builds should skip doc output"
      (not (Compile.shouldGenerateDocOutput opts True 1))
    withSystemTempDirectory "doc-index" $ \docDir -> do
      DocP.generateDocIndex docDir [(A.modName ["huge"], Just "Huge module", False)]
      index <- T.readFile (docDir </> "index.html")
      assertBool "skipped module should remain visible"
        ("huge" `T.isInfixOf` index)
      assertBool "skipped module should not link to missing page"
        (not ("href=\"huge.html\"" `T.isInfixOf` index))

p47_unchanged_dep_reads_module_hashes_only :: TestTree
p47_unchanged_dep_reads_module_hashes_only =
  testCase "47-unchanged dependency reads module hashes only" $ do
    let proj = casesProjDir
        modSmall = modLabel proj "small"
    depDir <- ensureHashTraceProjects
    writeHashTraceBig depDir "1" 30
    writeHashTraceSmall
    writeHashTraceMain
    buildHashTraceDep depDir
    buildHashTraceRoot
    out <- buildTraceOutInArgs proj hashTraceBuildArgs
    let bigTrace = traceLinesForTydb "big_dep/big" out
    assertTraceHas "big_dep.big should be checked by module hash" "module-hashes" bigTrace
    assertTraceLacks "big_dep.big should not scan all name hashes" "name-hash-all" bigTrace
    assertTraceLacks "big_dep.big should not read a selected name hash" "name-hash" bigTrace
    assertTraceLacks "big_dep.big should not read a full interface" "all" bigTrace
    assertBool ("did not expect small to type check when dependency hashes are unchanged\n" ++ T.unpack out)
      (not (typechecked out modSmall))

p48_unrelated_dep_addition_reads_used_name_only :: TestTree
p48_unrelated_dep_addition_reads_used_name_only =
  testCase "48-unrelated dependency addition reads used name only" $ do
    let proj = casesProjDir
        modSmall = modLabel proj "small"
    depDir <- ensureHashTraceProjects
    writeHashTraceBig depDir "1" 30
    writeHashTraceSmall
    writeHashTraceMain
    buildHashTraceDep depDir
    buildHashTraceRoot
    writeHashTraceBig depDir "1" 31
    buildHashTraceDep depDir
    out <- buildTraceOutInArgs proj hashTraceBuildArgs
    let bigTrace = traceLinesForTydb "big_dep/big" out
        smallTrace = traceLinesForTydb "incremental_cases/small" out
    assertTraceHas "small should read dependency-name rows" "dep-names" smallTrace
    assertTraceLacks "small should not read dependency users for unchanged used names" "dep-users" smallTrace
    assertTraceHas "big_dep.big should read the used name hash" "name-hash" bigTrace
    assertTraceLacks "big_dep.big should not scan all name hashes" "name-hash-all" bigTrace
    assertTraceLacks "big_dep.big should not read a full interface" "all" bigTrace
    assertBool ("did not expect small to type check when only an unused dependency name was added\n" ++ T.unpack out)
      (not (typechecked out modSmall))

p49_changed_dep_name_reads_users :: TestTree
p49_changed_dep_name_reads_users =
  testCase "49-changed dependency name reads users" $ do
    let proj = casesProjDir
        modSmall = modLabel proj "small"
    depDir <- ensureHashTraceProjects
    writeHashTraceBig depDir "1" 30
    writeHashTraceSmall
    writeHashTraceMain
    buildHashTraceDep depDir
    buildHashTraceRoot
    writeHashTraceBig depDir "\"changed\"" 30
    buildHashTraceDep depDir
    out <- buildTraceOutInArgs proj hashTraceBuildArgs
    let bigTrace = traceLinesForTydb "big_dep/big" out
        smallTrace = traceLinesForTydb "incremental_cases/small" out
    assertTraceHas "small should read dependency users for the changed name" "dep-users" smallTrace
    assertTraceHas "big_dep.big should read the changed name hash" "name-hash" bigTrace
    assertBool ("expected small to type check when the used dependency name changes\n" ++ T.unpack out)
      (typechecked out modSmall)

ensureHashTraceProjects :: IO FilePath
ensureHashTraceProjects = do
  ensureCasesProject
  let depDir = casesProjDir </> "deps" </> "big"
  createDirectoryIfMissing True (depDir </> "src")
  writeBuildAct depDir "big_dep" []
  pure depDir

writeHashTraceBig :: FilePath -> T.Text -> Int -> IO ()
writeHashTraceBig depDir usedResult unusedCount =
  writeFileUtf8 (depDir </> "src" </> "big.act") $
    T.unlines $
      [ "def used():"
      , "    return " <> usedResult
      , ""
      ]
      ++ concatMap unusedDef [1 .. unusedCount]
  where
    unusedDef i =
      [ T.pack ("def unused" ++ show i ++ "() -> int:")
      , T.pack ("    return " ++ show i)
      , ""
      ]

writeHashTraceSmall :: IO ()
writeHashTraceSmall =
  writeFileUtf8 (casesSrcDir </> "small.act") $ T.unlines
    [ "import big_dep.big"
    , ""
    , "def value():"
    , "    return big_dep.big.used()"
    ]

writeHashTraceMain :: IO ()
writeHashTraceMain =
  writeFileUtf8 (casesSrcDir </> "main.act") $ T.unlines
    [ "import small"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(small.value())"
    , "        env.exit(0)"
    ]

buildHashTraceRoot :: IO ()
buildHashTraceRoot = do
  res <- runActonIn casesProjDir (["build", "--color", "never"] ++ hashTraceBuildArgs)
  assertExitSuccess "build hash trace root" res

buildHashTraceDep :: FilePath -> IO ()
buildHashTraceDep depDir = do
  res <- runActonIn depDir ["build", "--color", "never", "--skip-build"]
  assertExitSuccess "build dependency big_dep" res

hashTraceBuildArgs :: [String]
hashTraceBuildArgs = ["--skip-build", "--searchpath", "deps/big/out/types"]

-- Broad .tydb reads decode whole sections (every name, every constructor);
-- these tests pin down that dependent-module compiles stay on keyed reads.
broadReadMarkers :: [T.Text]
broadReadMarkers =
  [ "tydb-read all"
  , "tydb-read public-names"
  , "tydb-read constructors"
  , "tydb-read name-hash-all"
  ]

-- | Create and build a heavy-class dependency project "big_dep" under deps/big
-- with `trees` classes. Importers find it via "--searchpath deps/big/out/types"
-- (hashTraceBuildArgs / buildHashTraceRoot) and import it as "big_dep.big",
-- matching the project-prefixed layout out/types/big_dep/big.tydb.
ensureHeavyDep :: Int -> IO FilePath
ensureHeavyDep trees = do
  ensureCasesProject
  let depDir = casesProjDir </> "deps" </> "big"
  createDirectoryIfMissing True (depDir </> "src")
  writeBuildAct depDir "big_dep" []
  writeHeavyClassModule (depDir </> "src" </> "big.act") trees
  buildHashTraceDep depDir
  pure depDir

p50_big_dep_added_name_keeps_small_fresh :: TestTree
p50_big_dep_added_name_keeps_small_fresh =
  testCase "50-added name in big dependency keeps small fresh" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modSmall = modLabel proj "small"
        tySmall = proj </> "out" </> "types" </> casesProjName </> "small.tydb"
    depDir <- ensureHeavyDep 20
    let bigSrc = depDir </> "src" </> "big.act"
    writeFileUtf8 (src </> "small.act") $ T.unlines
      [ "import big_dep.big"
      , ""
      , "def use_one() -> int:"
      , "    return big_dep.big.Node000A(1).score_node000a(2)"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(use_one())"
      , "        env.exit(0)"
      ]
    buildHashTraceRoot
    (pubDeps, implDeps) <- readTyDeps tySmall "use_one"
    let bigPubDeps = sort [ dep | dep <- pubDeps, "big_dep.big." `isPrefixOf` dep ]
        bigImplDeps = sort [ dep | dep <- implDeps, "big_dep.big." `isPrefixOf` dep ]
    assertEqual "small pub deps into big" ["big_dep.big.Node000A"] bigPubDeps
    assertEqual "small impl deps into big" ["big_dep.big.Node000A"] bigImplDeps
    bigV1 <- T.readFile bigSrc
    writeFileUtf8 bigSrc $ bigV1 <> T.unlines
      [ ""
      , "def unrelated_added_name() -> int:"
      , "    return 123"
      ]
    buildHashTraceDep depDir
    res@(_ec, out) <- runActonInEnv [("ACTON_TYDB_TRACE_READS", "1")] proj (["build", "--color", "never", "--verbose"] ++ hashTraceBuildArgs)
    assertExitSuccess "selective unchanged dependency build" res
    -- big itself recompiles here, and the verbose delta report reads big's
    -- own previous hashes; only reads serving small's freshness are pinned.
    let traceLines = tydbTraceLines out
        bigLines = traceLinesForTydb "big_dep/big" out
        bigForbiddenLines = filter (\line -> any (`T.isInfixOf` line) (filter (/= "tydb-read name-hash-all") broadReadMarkers)) bigLines
    assertBool ("expected small.act to stay fresh\n" ++ T.unpack out)
      (T.isInfixOf (T.pack "Fresh small: using cached .tydb") out)
    assertBool "did not expect small.act to type check" (not (typechecked out modSmall))
    assertEqual ("did not expect broad big_dep.big.tydb reads\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      [] bigForbiddenLines

p51_imported_lookup_stays_selective :: TestTree
p51_imported_lookup_stays_selective =
  testCase "51-imported .tydb lookup stays selective" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modSmall = modLabel proj "small"
        writeSmall offset = writeFileUtf8 (src </> "small.act") $ T.unlines
          [ "import big_dep.big"
          , ""
          , "def use_one() -> int:"
          , T.pack ("    return big_dep.big.used_value() + " ++ show (offset :: Int))
          , ""
          , "actor main(env: Env):"
          , "    action def __startup__():"
          , "        print(use_one())"
          , "        env.exit(0)"
          ]
    depDir <- ensureHeavyDep 20
    let bigSrc = depDir </> "src" </> "big.act"
    bigV1 <- T.readFile bigSrc
    writeFileUtf8 bigSrc $ bigV1 <> T.unlines
      [ ""
      , "def used_value() -> int:"
      , "    return Node000A(1).score_node000a(2)"
      ]
    buildHashTraceDep depDir
    writeSmall 1
    buildHashTraceRoot
    writeSmall 2
    res@(_ec, out) <- runActonInEnv [("ACTON_TYDB_TRACE_READS", "1")] proj (["build", "--color", "never", "--verbose"] ++ hashTraceBuildArgs)
    assertExitSuccess "selective .tydb trace build" res
    let traceLines = tydbTraceLines out
        bigLines = traceLinesForTydb "big_dep/big" out
        bigForbiddenLines = filter (\line -> any (`T.isInfixOf` line) broadReadMarkers) bigLines
        bigUsedValueLines = filter (\line -> T.isInfixOf "name-hit" line && T.isInfixOf "used_value" line) bigLines
    assertBool ("expected small.act to type check\n" ++ T.unpack out) (typechecked out modSmall)
    assertBool ("expected exact used_value lookup in big_dep.big.tydb\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      (not (null bigUsedValueLines))
    assertEqual ("did not expect broad big_dep.big.tydb reads\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      [] bigForbiddenLines

p52_imported_witness_lookup_stays_selective :: TestTree
p52_imported_witness_lookup_stays_selective =
  testCase "52-imported .tydb witness lookup stays selective" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modSmall = modLabel proj "small"
        writeSmall offset = writeFileUtf8 (src </> "small.act") $ T.unlines
          [ "import big_dep.big"
          , ""
          , "actor main(env: Env):"
          , "    action def __startup__():"
          , "        box = big_dep.big.Box(1)"
          , "        other = big_dep.big.Box(1)"
          , "        ordered = big_dep.big.OrderedBox(1)"
          , T.pack ("        ordered2 = big_dep.big.OrderedBox(" ++ show (offset :: Int) ++ ")")
          , "        worker = big_dep.big.Worker()"
          , "        direct = big_dep.big.Box(1).value"
          , "        if box == other and ordered == ordered and ordered < ordered2 and direct == 1:"
          , "            env.exit(0)"
          , "        else:"
          , "            env.exit(1)"
          ]
    depDir <- ensureHeavyDep 20
    let bigSrc = depDir </> "src" </> "big.act"
    bigV1 <- T.readFile bigSrc
    writeFileUtf8 bigSrc $ bigV1 <> T.unlines
      [ ""
      , "class Box:"
      , "    value: int"
      , "    __init__ : (int) -> None"
      , ""
      , "    def __init__(self, value):"
      , "        self.value = value"
      , ""
      , "extension Box (Eq):"
      , "    def __eq__(x, y):"
      , "        return x.value == y.value"
      , ""
      , "class OrderedBox:"
      , "    value: int"
      , "    __init__ : (int) -> None"
      , ""
      , "    def __init__(self, value):"
      , "        self.value = value"
      , ""
      , "extension OrderedBox (Ord):"
      , "    def __eq__(x, y):"
      , "        return x.value == y.value"
      , ""
      , "    def __lt__(x, y):"
      , "        return x.value < y.value"
      , ""
      , "actor Worker():"
      , "    def ping():"
      , "        return 1"
      ]
    buildHashTraceDep depDir
    writeSmall 2
    buildHashTraceRoot
    writeSmall 3
    res@(_ec, out) <- runActonInEnv [("ACTON_TYDB_TRACE_READS", "1")] proj (["build", "--color", "never", "--verbose"] ++ hashTraceBuildArgs)
    assertExitSuccess "selective .tydb witness trace build" res
    let traceLines = tydbTraceLines out
        bigLines = traceLinesForTydb "big_dep/big" out
        bigForbiddenLines = filter (\line -> any (`T.isInfixOf` line) broadReadMarkers) bigLines
        bigBoxLines = filter (\line -> T.isInfixOf "name-hit" line && T.isInfixOf "Box" line) bigLines
        bigWorkerLines = filter (\line -> T.isInfixOf "name-hit" line && T.isInfixOf "Worker" line) bigLines
        bigWitnessLines = filter (\line -> T.isInfixOf "ext-" line) bigLines
    assertBool ("expected small.act to type check\n" ++ T.unpack out) (typechecked out modSmall)
    assertBool ("expected exact Box lookup in big_dep.big.tydb\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      (not (null bigBoxLines))
    assertBool ("expected exact Worker lookup in big_dep.big.tydb\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      (not (null bigWorkerLines))
    assertBool ("expected keyed extension index lookups in big_dep.big.tydb\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      (not (null bigWitnessLines))
    assertEqual ("did not expect broad big_dep.big.tydb reads\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      [] bigForbiddenLines

p53_imported_attr_inference_stays_selective :: TestTree
p53_imported_attr_inference_stays_selective =
  testCase "53-imported .tydb attr inference stays selective" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modSmall = modLabel proj "small"
        writeSmall offset = writeFileUtf8 (src </> "small.act") $ T.unlines
          [ "import big_dep.big"
          , ""
          , "def read_flag(args):"
          , "    return args.get_bool(\"flag\")"
          , ""
          , "actor main(env: Env):"
          , "    action def __startup__():"
          , T.pack ("        if read_flag(big_dep.big.Args()) and " ++ show (offset :: Int) ++ " > 0:")
          , "            env.exit(0)"
          , "        else:"
          , "            env.exit(1)"
          ]
    depDir <- ensureHeavyDep 20
    let bigSrc = depDir </> "src" </> "big.act"
    bigV1 <- T.readFile bigSrc
    writeFileUtf8 bigSrc $ bigV1 <> T.unlines
      [ ""
      , "class Args:"
      , "    def __init__(self):"
      , "        pass"
      , ""
      , "    def get_bool(self, name: str) -> bool:"
      , "        return True"
      ]
    buildHashTraceDep depDir
    writeSmall 1
    buildHashTraceRoot
    writeSmall 2
    res@(_ec, out) <- runActonInEnv [("ACTON_TYDB_TRACE_READS", "1")] proj (["build", "--color", "never", "--verbose"] ++ hashTraceBuildArgs)
    assertExitSuccess "selective .tydb attr inference trace build" res
    let traceLines = tydbTraceLines out
        bigLines = traceLinesForTydb "big_dep/big" out
        bigForbiddenLines = filter (\line -> any (`T.isInfixOf` line) broadReadMarkers) bigLines
        bigArgsLines = filter (\line -> T.isInfixOf "name-hit" line && T.isInfixOf "Args" line) bigLines
        bigAttrLines = filter (\line -> T.isInfixOf "con-attr" line && T.isInfixOf "get_bool" line) bigLines
    assertBool ("expected small.act to type check\n" ++ T.unpack out) (typechecked out modSmall)
    assertBool ("expected attr-index get_bool lookup in big_dep.big.tydb\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      (not (null bigAttrLines))
    assertBool ("expected exact Args lookup in big_dep.big.tydb\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      (not (null bigArgsLines))
    assertEqual ("did not expect broad big_dep.big.tydb reads\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      [] bigForbiddenLines

p55_dbp_reads_selected_statements :: TestTree
p55_dbp_reads_selected_statements =
  testCase "55-cached DBP reads selected .tydb statements" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modSmall = modLabel proj "small"
    ensureCasesProject
    let bigSrc = src </> "big.act"
    writeHeavyClassModule bigSrc 40
    bigRes <- runActonIn proj ["build", "--color", "never", "--skip-build", "src/big.act"]
    assertExitSuccess "build cached big module" bigRes
    writeFileUtf8 (src </> "small.act") $ T.unlines
      [ "import big"
      , ""
      , "def use_one() -> int:"
      , "    return big.Node000A(1).score_node000a(2)"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(use_one())"
      , "        env.exit(0)"
      ]
    res@(_ec, out) <- runActonInEnv [("ACTON_TYDB_TRACE_READS", "1")] proj ["build", "--color", "never", "--verbose", "--skip-build"]
    assertExitSuccess "selective DBP .tydb trace build" res
    let traceLines = tydbTraceLines out
        bigLines = traceLinesForTydb "incremental_cases/big" out
        bigForbiddenLines = filter (\line -> any (`T.isInfixOf` line) broadReadMarkers) bigLines
        bigNodeLines = filter (\line -> T.isInfixOf "name-hash" line && T.isInfixOf "Node000A" line) bigLines
        bigStmtLines = filter (T.isInfixOf "tydb-read stmts") bigLines
    assertBool ("expected small.act to type check\n" ++ T.unpack out) (typechecked out modSmall)
    assertBool ("expected exact Node000A hash lookup in incremental_cases/big.tydb\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      (not (null bigNodeLines))
    assertBool ("expected selected statement read in incremental_cases/big.tydb\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      (not (null bigStmtLines))
    assertEqual ("did not expect broad incremental_cases/big.tydb reads\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      [] bigForbiddenLines

p54_unused_import_reads_no_names :: TestTree
p54_unused_import_reads_no_names =
  testCase "54-unused import full build reads no .tydb names" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modSmall = modLabel proj "small"
    ensureCasesProject
    let bigSrc = src </> "big.act"
    writeHeavyClassModule bigSrc 10
    bigRes <- runActonIn proj ["build", "--color", "never", "--skip-build", "src/big.act"]
    assertExitSuccess "build cached big dependency" bigRes
    writeFileUtf8 (src </> "small.act") $ T.unlines
      [ "import big"
      , ""
      , "def use_none() -> int:"
      , "    return 42"
      ]
    res@(_ec, out) <- runActonInEnv [("ACTON_TYDB_TRACE_READS", "1")] proj ["build", "--color", "never", "--verbose", "--skip-build", "src/small.act"]
    assertExitSuccess "unused import .tydb trace build" res
    let traceLines = tydbTraceLines out
        bigLines = traceLinesForTydb "incremental_cases/big" out
        -- Solver witness queries may still probe each import's keyed
        -- extension indexes; those reads are per-module, not per-size.
        bigForbiddenLines = filter (\line -> any (`T.isInfixOf` line)
                                     (broadReadMarkers ++
                                      [ "tydb-read name-hit"
                                      , "tydb-read name-miss"
                                      , "tydb-read name-hash"
                                      ])) bigLines
    assertBool ("expected small.act to type check\n" ++ T.unpack out) (typechecked out modSmall)
    assertEqual ("did not expect any broad or name reads from unused incremental_cases/big.tydb\ntrace:\n" ++ T.unpack (T.unlines traceLines))
      [] bigForbiddenLines

p56_changed_path_prunes_removed_module :: TestTree
p56_changed_path_prunes_removed_module =
  testCase "56-changed-path plan prunes outputs of a deleted module" $ do
    let proj = casesProjDir
        src = casesSrcDir
        actA = src </> "a.act"
        actMain = src </> "main.act"
        typesDir = proj </> "out" </> "types"
        -- Root stubs sit at the module path without the project prefix.
        outsA = [ typesDir </> casesProjName </> ("a" ++ ext) | ext <- [".tydb", ".c", ".h"] ] ++
                [ typesDir </> "a.root.c", typesDir </> casesProjName </> "a.closures.inc" ]
        rootMain = typesDir </> "main.root.c"
        supportMain = typesDir </> casesProjName </> "main.closures.inc"
        rootActor = T.unlines
          [ "actor main(env: Env):"
          , "    action def __startup__():"
          , "        env.exit(0)"
          ]
        opts = C.defaultCompileOptions
    ensureCasesProject
    writeFileUtf8 actA rootActor
    writeFileUtf8 actMain rootActor
    _ <- buildOutIn proj
    assertArtifactsExist (rootMain : supportMain : outsA)
    actAAbs <- canonicalizePath actA
    actMainAbs <- canonicalizePath actMain
    sched <- Compile.newCompileScheduler quietGlobalOptions
    -- The first plan records the build spec, so the next plan follows the
    -- changed paths, as in watch mode and the LSP server.
    _ <- planBuild Source.diskSourceProvider quietGlobalOptions sched opts (Compile.PlanRequest [actMainAbs] Compile.SelectedFiles (Just []))
    removeFile actA
    plan <- planBuild Source.diskSourceProvider quietGlobalOptions sched opts (Compile.PlanRequest [actMainAbs] Compile.SelectedFiles (Just [actAAbs]))
    assertBool "expected a changed-path plan" (isJust (Compile.requestChanged (Compile.cpRequest plan)))
    assertArtifactsGone outsA
    assertArtifactsExist [rootMain, supportMain]

p57_dotted_module_name_keeps_outputs :: TestTree
p57_dotted_module_name_keeps_outputs =
  testCase "57-modules with a dot in the file name keep outputs until deleted" $ do
    let proj = casesProjDir
        src = casesSrcDir
        -- y.root.c also looks like the root stub of a module y.
        dotted = ["z.dot", "y.root"]
        outs m = [ proj </> "out" </> "types" </> casesProjName </> (m ++ ext) | ext <- [".tydb", ".c", ".h"] ] ++
                 [ proj </> "out" </> "types" </> casesProjName </> (m ++ ".closures.inc") ]
        cFiles = filter ((/= ".tydb") . takeExtension) (concatMap outs dotted)
        stamp p = (\st -> (fileID st, modificationTimeHiRes st)) <$> getFileStatus p
    ensureCasesProject
    writeFileUtf8 (src </> "a.act") "aaa = 1\n"
    forM_ dotted $ \m -> writeFileUtf8 (src </> m <.> "act") "x = 1\n"
    _ <- buildOutInArgs proj ["--skip-build"]
    assertArtifactsExist (concatMap outs dotted)
    stamps <- mapM stamp cFiles
    out <- buildOutInArgs proj ["--skip-build"]
    forM_ dotted $ \m ->
      assertBool ("expected " ++ m ++ " fresh\n" ++ T.unpack out) (fresh out (modLabel proj m))
    stamps' <- mapM stamp cFiles
    assertEqual "expected the second build to keep the generated .c, .h and support files" stamps stamps'
    forM_ dotted $ \m -> removeFile (src </> m <.> "act")
    _ <- buildOutInArgs proj ["--skip-build"]
    assertArtifactsGone (concatMap outs dotted)

p58_full_build_drops_undeclared_root_stub :: TestTree
p58_full_build_drops_undeclared_root_stub =
  testCase "58-full build drops the root stub of a module that loses its root actor" $ do
    let proj = casesProjDir
        src = casesSrcDir
        typesDir = proj </> "out" </> "types"
        outsA = [ typesDir </> casesProjName </> ("a" ++ ext) | ext <- [".tydb", ".c", ".h"] ]
        rootA = typesDir </> "a.root.c"
        rootMain = typesDir </> "main.root.c"
        rootActor = T.unlines
          [ "actor main(env: Env):"
          , "    action def __startup__():"
          , "        env.exit(0)"
          ]
    ensureCasesProject
    writeFileUtf8 (src </> "a.act") rootActor
    writeFileUtf8 (src </> "main.act") rootActor
    _ <- buildOutIn proj
    assertArtifactsExist (rootA : rootMain : outsA)
    writeFileUtf8 (src </> "a.act") "x = 1\n"
    _ <- buildOutIn proj
    assertArtifactsGone [rootA]
    assertArtifactsExist (rootMain : outsA)

p59_full_build_keeps_nested_module_binary :: TestTree
p59_full_build_keeps_nested_module_binary =
  testCase "59-full build keeps the binary of a root actor in a nested module" $ do
    let proj = casesProjDir
        src = casesSrcDir
        binMain = proj </> "out" </> "bin" </> "main"
        binSub = proj </> "out" </> "bin" </> "sub.x"
        stamp p = (\st -> (fileID st, modificationTimeHiRes st)) <$> getFileStatus p
        rootActor = T.unlines
          [ "actor main(env: Env):"
          , "    action def __startup__():"
          , "        env.exit(0)"
          ]
    ensureCasesProject
    createDirectoryIfMissing True (src </> "sub")
    writeFileUtf8 (src </> "main.act") rootActor
    writeFileUtf8 (src </> "sub" </> "x.act") rootActor
    _ <- buildOutIn proj
    assertArtifactsExist [binMain, binSub]
    stamps <- mapM stamp [binMain, binSub]
    _ <- buildOutIn proj
    stamps' <- mapM stamp [binMain, binSub]
    assertEqual "expected the second build to keep out/bin/main and out/bin/sub.x" stamps stamps'
    writeFileUtf8 (src </> "sub" </> "x.act") "x = 1\n"
    _ <- buildOutIn proj
    assertArtifactsGone [binSub]
    assertArtifactsExist [binMain]

p60_plan_after_failed_fetch_fetches_again :: TestTree
p60_plan_after_failed_fetch_fetches_again =
  testCase "60-plan after a failed fetch fetches again" $ withSystemTempDirectory "failed-fetch" $ \tmp -> do
    proj <- canonicalizePath tmp
    let actMain = proj </> "src" </> "main.act"
        fetchError = "Zig dependency remote is missing hash" :: String
        -- The fetch of a zig dependency without a hash fails before it
        -- reaches the network, and planning reads no zig dependency, so
        -- only the fetch can fail a plan.
        buildAct = T.unlines $ buildActHeader "failed_fetch" ++
          [ ""
          , "zig_dependencies = {"
          , "  \"remote\": (url=\"https://example.invalid/remote.tar.gz\")"
          , "}"
          ]
    createDirectoryIfMissing True (proj </> "src")
    writeFileUtf8 (proj </> "Build.act") buildAct
    writeFileUtf8 actMain "x = 1\n"
    sched <- Compile.newCompileScheduler quietGlobalOptions
    -- Build.act is the same for both plans, so the second plan fetches
    -- only because the first fetch did not complete.
    forM_ ["first", "second" :: String] $ \which -> do
      res <- E.try (planBuild Source.diskSourceProvider quietGlobalOptions sched C.defaultCompileOptions
                      (Compile.PlanRequest [actMain] Compile.SelectedFiles (Just [actMain])))
      case res of
        Left (Project.ProjectError msg) ->
          assertBool ("expected the " ++ which ++ " plan to fail in the fetch, got: " ++ msg)
            (fetchError `isInfixOf` msg)
        Right _ -> assertFailure ("expected the " ++ which ++ " plan to fetch and fail")

p96_doc_unfetched_dependency :: TestTree
p96_doc_unfetched_dependency =
  testCase "96-acton doc fetches a dependency when the module imports it" $
    withSystemTempDirectory "doc-fetch" $ \tmp -> do
      home <- canonicalizePath tmp
      let proj = home </> "app"
          src = proj </> "src" </> "example.act"
          doc = runActonInEnv [("HOME", home)] proj ["doc", "--html", "src/example.act"]
          package = Project.zigGlobalCacheDir home </> "p" </> "abcd"
      createDirectoryIfMissing True (proj </> "src")
      writeFileUtf8 (proj </> "Build.act") $ T.unlines $ buildActHeader "app" ++
        [ "dependencies = {\"shapes\": (hash=\"abcd\")}" ]
      -- No package in either cache. A system import still works.
      writeFileUtf8 src "import net\n\ndef keep(c: net.TCPConnection):\n    return c\n"
      system <- doc
      assertExitSuccess "acton doc with an unused, unfetched dependency" system
      assertBool "expected the system type" ("net.TCPConnection" `T.isInfixOf` snd system)
      writeFileUtf8 src "import shapes\n\ndef origin():\n    return shapes.Point()\n"
      missing <- doc
      assertExitFailure "acton doc with an unavailable import" 1 missing
      assertBool ("expected the missing dependency and a build hint\n" ++ T.unpack (snd missing)) $
        all (`T.isInfixOf` snd missing) ["shapes", "acton build"] && not ("Missing Build.act" `T.isInfixOf` snd missing)
      -- Acton can now fetch the package from Zig's cache without network access.
      createDirectoryIfMissing True (package </> "src")
      writeBuildAct package "shapes" []
      writeFileUtf8 (package </> "src" </> "lib.act") "class Point:\n    def __init__(self):\n        pass\n"
      fetched <- doc
      assertExitSuccess "acton doc with a dependency in the Zig cache" fetched
      assertBool "expected HTML with the inferred return type and no fetch output" $
        "<!DOCTYPE html>" `T.isPrefixOf` snd fetched && "Point" `T.isInfixOf` snd fetched

p64_ext_c_edit_rebuilds_module :: TestTree
p64_ext_c_edit_rebuilds_module =
  testCase "64-edit of only an .ext.c rebuilds its module and the binary" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modNative = modLabel proj "native"
        modMain = modLabel proj "main"
        prefix = T.pack casesProjName <> "Q_nativeQ_"
        extC :: Int -> T.Text
        extC n = T.unlines
          [ "void " <> prefix <> "__ext_init__() {"
          , "}"
          , ""
          , "int64_t " <> prefix <> "answer() {"
          , "    return " <> T.pack (show n) <> ";"
          , "}"
          ]
        mainAct :: T.Text -> T.Text
        mainAct label = T.unlines
          [ "import native"
          , ""
          , "actor main(env: Env):"
          , "    action def __startup__():"
          , "        print(\"" <> label <> "\", native.answer())"
          , "        env.exit(0)"
          ]
    ensureCasesProject
    writeFileUtf8 (src </> "native.act") $ T.unlines
      [ "def answer() -> int:"
      , "    NotImplemented"
      ]
    writeFileUtf8 (src </> "native.ext.c") (extC 1)
    writeFileUtf8 (src </> "main.act") (mainAct "a")
    _ <- buildOutIn proj
    out1 <- runBinaryIn proj "main"
    out1 @?= "a 1\n"
    -- Zig's cache of the whole library learns the files a C file includes
    -- only when it compiles that file. This build compiles only main's C and
    -- reuses native's object, so afterwards the library's cache no longer
    -- knows native.ext.c.
    writeFileUtf8 (src </> "main.act") (mainAct "b")
    _ <- buildOutIn proj
    out2 <- runBinaryIn proj "main"
    out2 @?= "b 1\n"
    writeFileUtf8 (src </> "native.ext.c") (extC 2)
    out3 <- buildOutIn proj
    assertBool "expected native.act to type check after an edit of its .ext.c" (typechecked out3 modNative)
    assertBool "did not expect main.act to type check after an edit of native.ext.c" (not (typechecked out3 modMain))
    out3run <- runBinaryIn proj "main"
    out3run @?= "b 2\n"
    out4 <- buildOutIn proj
    assertBool "did not expect native.act to type check again" (not (typechecked out4 modNative))
    assertBool "did not expect native.act to compile again" (not (compiled out4 modNative))

p65_ext_c_deletion_rereads_module :: TestTree
p65_ext_c_deletion_rereads_module =
  testCase "65-deleting an .ext.c checks its module again" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modNative = modLabel proj "native"
        actNative = src </> "native.act"
        tyNative = proj </> "out" </> "types" </> "incremental_cases" </> "native.tydb"
        prefix = T.pack casesProjName <> "Q_nativeQ_"
        mainAct :: T.Text -> T.Text
        mainAct label = T.unlines
          [ "import native"
          , ""
          , "actor main(env: Env):"
          , "    action def __startup__():"
          , "        print(\"" <> label <> "\", native.answer())"
          , "        env.exit(0)"
          ]
    ensureCasesProject
    writeFileUtf8 actNative $ T.unlines
      [ "def answer() -> int:"
      , "    NotImplemented"
      ]
    -- Older than any .tydb, so that a recorded stat of native.act would be
    -- trusted however coarse the file system's timestamps are.
    now <- getCurrentTime
    setModificationTime actNative (addUTCTime (-10) now)
    writeFileUtf8 (src </> "native.ext.c") $ T.unlines
      [ "void " <> prefix <> "__ext_init__() {"
      , "}"
      , ""
      , "int64_t " <> prefix <> "answer() {"
      , "    return 1;"
      , "}"
      ]
    writeFileUtf8 (src </> "main.act") (mainAct "a")
    _ <- buildOutIn proj
    stored1 <- readTySourceMeta tyNative
    stored1 @?= Nothing
    -- A .tydb that an earlier compiler wrote holds the stat. A build that
    -- checks the module by content hash must drop it.
    meta <- sourceFileMetaForPath actNative
    InterfaceFiles.updateSourceMeta tyNative (Just meta)
    -- As in case 64, this build reuses native's object, so afterwards the
    -- library's cache no longer knows native.ext.c.
    writeFileUtf8 (src </> "main.act") (mainAct "b")
    _ <- buildOutIn proj
    stored2 <- readTySourceMeta tyNative
    stored2 @?= Nothing
    out2 <- runBinaryIn proj "main"
    out2 @?= "b 1\n"
    -- native.act is left alone and keeps its NotImplemented body, whose C
    -- the deleted file held, so the build must check native again and fail.
    removeIfExists (src </> "native.ext.c")
    (ec, out3) <- runActonIn proj ["build", "--color", "never", "--verbose"]
    assertBool ("expected native.act to type check after its .ext.c was deleted\n" ++ T.unpack out3) (typechecked out3 modNative)
    assertBool ("expected the build to fail without native.ext.c\n" ++ T.unpack out3) (ec /= ExitSuccess)
    assertBool ("expected the failure to name native.ext.c\n" ++ T.unpack out3) ("native.ext.c" `T.isInfixOf` out3)

-- | The verbose line of a deferred module's back job.
dbpLineFor :: T.Text -> T.Text -> Maybe T.Text
dbpLineFor out name = find (T.isInfixOf ("DBP " <> name <> ":")) (T.lines out)

-- | The reason on the verbose line that reports a module stale.
staleReasonFor :: T.Text -> T.Text -> Maybe T.Text
staleReasonFor out name = T.drop (T.length marker) . snd . T.breakOn marker <$> find (T.isInfixOf marker) (T.lines out)
  where marker = "Stale " <> name <> ": "

-- | A project with a deferred module util and an eager module native, whose
-- NotImplemented answer an .ext.c provides, both used by main.
writeUtilNativeProject :: [T.Text] -> Int -> IO ()
writeUtilNativeProject nativeImports utilComments = do
  let src = casesSrcDir
      prefix = T.pack casesProjName <> "Q_nativeQ_"
  writeFileUtf8 (src </> "util.act") $ T.unlines $ replicate utilComments "# comment" ++
    [ "def greet() -> str:"
    , "    return \"hi\""
    ]
  writeFileUtf8 (src </> "native.act") $ T.unlines $ nativeImports ++
    [ ""
    , "def answer() -> int:"
    , "    NotImplemented"
    ]
  writeFileUtf8 (src </> "native.ext.c") $ T.unlines
    [ "void " <> prefix <> "__ext_init__() {"
    , "}"
    , ""
    , "int64_t " <> prefix <> "answer() {"
    , "    return 1;"
    , "}"
    ]
  writeFileUtf8 (src </> "main.act") $ T.unlines
    [ "import native"
    , "import util"
    , ""
    , "actor main(env: Env):"
    , "    action def __startup__():"
    , "        print(util.greet(), native.answer())"
    , "        env.exit(0)"
    ]

-- | The generated .c, .h, closure support file and Zig header of a cases
-- module.
generatedFilesOf :: String -> [FilePath]
generatedFilesOf name =
  [ casesProjDir </> "out" </> "types" </> casesProjName </> name <.> ext | ext <- ["c", "h", "closures.inc", "h.zig"] ]

p66_eager_import_edit_regenerates_code :: TestTree
p66_eager_import_edit_regenerates_code =
  testCase "66-an import dropped by a build that wrote only the .tydb regenerates eager code" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modNative = modLabel proj "native"
        [nativeC, nativeH, _, _] = generatedFilesOf "native"
        helperInit = T.pack casesProjName <> "Q_helperQ___init__"
    ensureCasesProject
    writeFileUtf8 (src </> "helper.act") $ T.unlines
      [ "def seven() -> int:"
      , "    return 7"
      ]
    -- native has an .ext.c, so its code is generated whole (eagerly).
    writeUtilNativeProject ["import helper"] 0
    _ <- buildOutIn proj
    c1 <- T.readFile nativeC
    assertBool "expected native's C to initialize helper" (helperInit `T.isInfixOf` c1)
    -- --sigs runs native's front passes, which write its .tydb, and renders
    -- its code without writing it.  The impl hash ignores imports, so only a
    -- tag that covers them shows that the code is out of date.
    writeUtilNativeProject [] 0
    _ <- buildOutInArgs proj ["--sigs"]
    removeIfExists (src </> "helper.act")
    out <- buildOutIn proj
    assertBool ("expected native's generated code to be out of date\n" ++ T.unpack out)
      (stale out modNative && "generated code out of date" `T.isInfixOf` out)
    c2 <- T.readFile nativeC
    h2 <- T.readFile nativeH
    assertBool "did not expect native's C to initialize helper" (not (helperInit `T.isInfixOf` c2))
    assertBool "did not expect native's header to include helper's" (not ("helper.h" `T.isInfixOf` h2))
    run <- runBinaryIn proj "main"
    run @?= "hi 1\n"
    -- The front passes and a later plan compute the same tag.
    out2 <- buildOutIn proj
    assertBool ("expected native to be fresh\n" ++ T.unpack out2) (fresh out2 modNative)

p67_dbp_line_edit_moves_line_directives :: TestTree
p67_dbp_line_edit_moves_line_directives =
  testCase "67-a line-only edit of a deferred module moves its #line directives" $ do
    let proj = casesProjDir
        [utilC, utilH, _, _] = generatedFilesOf "util"
        greetAt :: Int -> T.Text
        greetAt n = "#line " <> T.pack (show n) <> " \"src/util.act\""
    ensureCasesProject
    writeUtilNativeProject [] 0
    out1 <- buildOutIn proj
    assertBool ("expected util to be a deferred module\n" ++ T.unpack out1) (isJust (dbpLineFor out1 "util"))
    c1 <- T.readFile utilC
    h1 <- T.readFile utilH
    assertBool ("expected greet on line 1\n" ++ T.unpack c1) (greetAt 1 `T.isInfixOf` c1)
    -- Comments above greet change neither its statements nor the impl hash.
    writeUtilNativeProject [] 3
    out2 <- buildOutIn proj
    assertBool ("expected util's generated code to be out of date\n" ++ T.unpack out2)
      (maybe False ("generated code out of date" `T.isInfixOf`) (dbpLineFor out2 "util"))
    c2 <- T.readFile utilC
    assertBool ("expected greet on line 4\n" ++ T.unpack c2) (greetAt 4 `T.isInfixOf` c2)
    assertBool ("did not expect greet on line 1\n" ++ T.unpack c2) (not (greetAt 1 `T.isInfixOf` c2))
    -- The header holds no #line directive, and every module that includes
    -- it would compile again if its tag changed.
    h2 <- T.readFile utilH
    h2 @?= h1

p68_dbg_no_lines_regenerates_code :: TestTree
p68_dbg_no_lines_regenerates_code =
  testCase "68-toggling --dbg-no-lines generates cached code again" $ do
    let proj = casesProjDir
        [utilC, _, _, _] = generatedFilesOf "util"
        [nativeC, _, _, _] = generatedFilesOf "native"
        hasLines file = T.isInfixOf "#line " <$> T.readFile file
    ensureCasesProject
    writeUtilNativeProject [] 0
    _ <- buildOutIn proj
    withLines <- mapM hasLines [utilC, nativeC]
    withLines @?= [True, True]
    _ <- buildOutInArgs proj ["--dbg-no-lines"]
    withoutLines <- mapM hasLines [utilC, nativeC]
    withoutLines @?= [False, False]
    _ <- buildOutIn proj
    again <- mapM hasLines [utilC, nativeC]
    again @?= [True, True]

p69_code_older_than_compiler_regenerates :: TestTree
p69_code_older_than_compiler_regenerates =
  testCase "69-generated code older than the compiler is generated again" $ do
    let proj = casesProjDir
        modNative = modLabel proj "native"
    ensureCasesProject
    writeUtilNativeProject [] 0
    _ <- buildOutIn proj
    -- Older than the compiler binary, as code that an earlier compiler
    -- generated is.  Its tags still match.
    forM_ (generatedFilesOf "util" ++ generatedFilesOf "native") $ \file ->
      setModificationTime file (posixSecondsToUTCTime 946684800)
    out <- buildOutIn proj
    assertBool ("expected native's generated code to be out of date\n" ++ T.unpack out)
      (stale out modNative && "generated code out of date {compiler newer than generated code}" `T.isInfixOf` out)
    assertBool ("expected util's generated code to be out of date\n" ++ T.unpack out)
      (maybe False ("generated code out of date" `T.isInfixOf`) (dbpLineFor out "util"))
    out2 <- buildOutIn proj
    assertBool ("expected native to be fresh\n" ++ T.unpack out2) (fresh out2 modNative)
    assertBool ("expected util's generated code to be up to date\n" ++ T.unpack out2)
      (maybe False ("generated code up to date" `T.isInfixOf`) (dbpLineFor out2 "util"))

-- | An .ext.c for native whose answer is NATIVE_VALUE, from the files it
-- includes.
writeIncludingExtC :: [T.Text] -> IO ()
writeIncludingExtC includes = do
  let prefix = T.pack casesProjName <> "Q_nativeQ_"
  writeFileUtf8 (casesSrcDir </> "native.ext.c") $ T.unlines $
    [ "#include \"" <> file <> "\"" | file <- includes ] ++
    [ ""
    , "void " <> prefix <> "__ext_init__() {"
    , "}"
    , ""
    , "int64_t " <> prefix <> "answer() {"
    , "    return NATIVE_VALUE;"
    , "}"
    ]

p70_ext_c_include_edit_rebuilds_module :: TestTree
p70_ext_c_include_edit_rebuilds_module =
  testCase "70-edit of only a file that an .ext.c includes rebuilds its module" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modNative = modLabel proj "native"
        modMain = modLabel proj "main"
        valueH :: Int -> T.Text
        valueH n = "#define NATIVE_VALUE " <> T.pack (show n) <> "\n"
        mainAct :: T.Text -> T.Text
        mainAct label = T.unlines
          [ "import native"
          , ""
          , "actor main(env: Env):"
          , "    action def __startup__():"
          , "        print(\"" <> label <> "\", native.answer())"
          , "        env.exit(0)"
          ]
    ensureCasesProject
    writeFileUtf8 (src </> "native.act") $ T.unlines
      [ "def answer() -> int:"
      , "    NotImplemented"
      ]
    -- native.ext.c includes native_impl.h next to it, which includes
    -- values/answer.h next to itself.
    writeIncludingExtC ["native_impl.h"]
    createDirectoryIfMissing True (src </> "values")
    writeFileUtf8 (src </> "native_impl.h") "#include \"values/answer.h\"\n"
    writeFileUtf8 (src </> "values" </> "answer.h") (valueH 1)
    writeFileUtf8 (src </> "main.act") (mainAct "a")
    _ <- buildOutIn proj
    out1 <- runBinaryIn proj "main"
    out1 @?= "a 1\n"
    -- As in case 64, this build reuses native's object, so afterwards the
    -- library's cache no longer knows the files native.ext.c includes.
    writeFileUtf8 (src </> "main.act") (mainAct "b")
    _ <- buildOutIn proj
    out2 <- runBinaryIn proj "main"
    out2 @?= "b 1\n"
    writeFileUtf8 (src </> "values" </> "answer.h") (valueH 2)
    out3 <- buildOutIn proj
    assertBool ("expected native.act to type check after an edit of a file its .ext.c includes\n" ++ T.unpack out3)
      (typechecked out3 modNative)
    assertBool "did not expect main.act to type check" (not (typechecked out3 modMain))
    out3run <- runBinaryIn proj "main"
    out3run @?= "b 2\n"
    out4 <- buildOutIn proj
    assertBool ("did not expect native.act to compile again\n" ++ T.unpack out4) (not (compiled out4 modNative))
    -- A deleted included file is a change too: the build checks native
    -- again and fails in the C compiler.
    removeIfExists (src </> "values" </> "answer.h")
    (ec, out5) <- runActonIn proj ["build", "--color", "never", "--verbose"]
    assertBool ("expected native.act to type check after values/answer.h was deleted\n" ++ T.unpack out5) (typechecked out5 modNative)
    assertBool ("expected the build to fail without values/answer.h\n" ++ T.unpack out5) (ec /= ExitSuccess)

p71_ext_c_including_own_header_settles :: TestTree
p71_ext_c_including_own_header_settles =
  testCase "71-an .ext.c that includes its own generated header settles" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modNative = modLabel proj "native"
    ensureCasesProject
    writeFileUtf8 (src </> "native.act") $ T.unlines
      [ "def answer() -> int:"
      , "    NotImplemented"
      ]
    -- The header carries the tag that the module's hash decides, so it must
    -- not count as an included file.
    writeIncludingExtC ["../out/types/" <> T.pack casesProjName <> "/native.h", "native_value.h"]
    writeFileUtf8 (src </> "native_value.h") "#define NATIVE_VALUE 3\n"
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "import native"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(native.answer())"
      , "        env.exit(0)"
      ]
    _ <- buildOutIn proj
    run <- runBinaryIn proj "main"
    run @?= "3\n"
    out2 <- buildOutIn proj
    assertBool ("expected native to be fresh\n" ++ T.unpack out2) (fresh out2 modNative)
    assertBool ("did not expect native.act to compile again\n" ++ T.unpack out2) (not (compiled out2 modNative))

p72_ext_c_include_through_linked_directory :: TestTree
p72_ext_c_include_through_linked_directory =
  testCase "72-a file that an .ext.c includes through a linked directory counts" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modNative = modLabel proj "native"
        vendor = "test" </> "incremental_vendor"
        valueH :: Int -> T.Text
        valueH n = "#define NATIVE_VALUE " <> T.pack (show n) <> "\n"
        mainAct :: T.Text -> T.Text
        mainAct label = T.unlines
          [ "import native"
          , ""
          , "actor main(env: Env):"
          , "    action def __startup__():"
          , "        print(\"" <> label <> "\", native.answer())"
          , "        env.exit(0)"
          ]
    ensureCasesProject
    -- src/vendor links to a directory outside the project, as a vendored
    -- library often does.  Clang reads the header through the link.
    removePathForcibly vendor
    createDirectoryIfMissing True vendor
    vendorAbs <- canonicalizePath vendor
    writeFileUtf8 (vendor </> "value.h") (valueH 1)
    createDirectoryLink vendorAbs (src </> "vendor")
    writeFileUtf8 (src </> "native.act") $ T.unlines
      [ "def answer() -> int:"
      , "    NotImplemented"
      ]
    writeIncludingExtC ["vendor/value.h"]
    writeFileUtf8 (src </> "main.act") (mainAct "a")
    _ <- buildOutIn proj
    out1 <- runBinaryIn proj "main"
    out1 @?= "a 1\n"
    writeFileUtf8 (src </> "main.act") (mainAct "b")
    _ <- buildOutIn proj
    writeFileUtf8 (vendor </> "value.h") (valueH 2)
    out3 <- buildOutIn proj
    assertBool ("expected native.act to type check after an edit of a header in a linked directory\n" ++ T.unpack out3)
      (typechecked out3 modNative)
    out3run <- runBinaryIn proj "main"
    out3run @?= "b 2\n"
    removeDirectoryLink (src </> "vendor")
    removePathForcibly vendor

-- | The documentation page of a cases module.
docPageOf :: String -> FilePath
docPageOf name = casesProjDir </> "out" </> "doc" </> casesProjName </> name <.> "html"

-- | The verbose line of a cached module whose documentation page is written
-- again.
docLineFor :: T.Text -> T.Text -> Maybe T.Text
docLineFor out name = find (T.isInfixOf ("Doc " <> name <> ":")) (T.lines out)

-- | A module boxes with the given module docstring title, whose page shows
-- what the doc printer renders: a generic class with docstrings, a
-- protocol, and functions whose signatures use a class of the module
-- shapes, which boxes imports.
writeBoxesModule :: T.Text -> IO ()
writeBoxesModule title = do
  writeFileUtf8 (casesSrcDir </> "shapes.act") $ T.unlines
    [ "class Point:"
    , "    x: int"
    , ""
    , "    def __init__(self, x: int):"
    , "        self.x = x"
    ]
  writeFileUtf8 (casesSrcDir </> "boxes.act") $ T.unlines
    [ "\"\"\"" <> title
    , ""
    , "The module of the doc page tests."
    , "\"\"\""
    , "import shapes"
    , "import net"
    , ""
    , "class Box[T]:"
    , "    \"\"\"A box around one value.\"\"\""
    , "    value: T"
    , ""
    , "    def __init__(self, value: T):"
    , "        self.value = value"
    , ""
    , "    def get(self) -> T:"
    , "        \"\"\"The value in the box.\"\"\""
    , "        return self.value"
    , ""
    , "protocol Named:"
    , "    name : () -> str"
    , ""
    , "def identity(x):"
    , "    return x"
    , ""
    , "def keep(c: net.TCPConnection) -> net.TCPConnection:"
    , "    return c"
    , ""
    , "def origin() -> shapes.Point:"
    , "    \"\"\"The point at zero.\"\"\""
    , "    return shapes.Point(0)"
    , ""
    , "def boxed(p: shapes.Point) -> Box[shapes.Point]:"
    , "    return Box(p)"
    ]

p73_doc_page_written_after_builds_without_docs :: TestTree
p73_doc_page_written_after_builds_without_docs =
  testCase "73-a doc page that is missing or that a build without doc output left out of date is written" $ do
    let proj = casesProjDir
        page = docPageOf "boxes"
        index = proj </> "out" </> "doc" </> "index.html"
    ensureCasesProject
    writeBoxesModule "First title"
    missing <- runActonIn casesSrcDir ["doc", "--html", "boxes.act"]
    assertExitFailure "acton doc before building shapes" 1 missing
    assertBool "expected a hint to build the missing interface" $
      all (`T.isInfixOf` snd missing) ["incremental_cases.shapes", "acton build"]
    _ <- buildOutIn proj
    written <- T.readFile page
    assertBool "expected the page to show the first title" ("First title" `T.isInfixOf` written)
    -- identity[A](x: A) -> A lists the inferred generic and links both uses to it.
    T.count "data-generic=\"A\" data-scope=\"def-identity\"" written @?= 3
    assertBool "expected a link to the project page for shapes.Point" $
      "href=\"../incremental_cases/shapes.html#class-Point\"" `T.isInfixOf` written
    assertBool "expected a type name without a link to a missing net page" $
      "net.TCPConnection" `T.isInfixOf` written && not ("net.html#" `T.isInfixOf` written)
    -- From inside src/ we should get the same page, apart from the build's hash.
    direct <- runActonIn casesSrcDir ["doc", "--html", "boxes.act"]
    assertExitSuccess "acton doc from src" direct
    assertBool "expected acton doc and the build to render the same page" $
      T.lines (snd direct) == drop 1 (T.lines written)
    -- A deleted page is written again, as the front passes wrote it, while
    -- the index still links to it.
    removeFile page
    out1 <- buildOutIn proj
    exists <- doesFileExist page
    assertBool ("expected the deleted page to be written again\n" ++ T.unpack out1) exists
    rewritten <- T.readFile page
    assertBool "expected the page that the front passes wrote" (rewritten == written)
    assertBool ("expected the page to be reported out of date\n" ++ T.unpack out1) (isJust (docLineFor out1 "boxes"))
    linked <- T.readFile index
    assertBool "expected the index to link the page" ("href=\"incremental_cases/boxes.html\"" `T.isInfixOf` linked)
    -- --skip-build checks the edited module and writes its .tydb but no doc
    -- page, so the next build finds the module fresh and its page out of
    -- date.
    writeBoxesModule "Second title"
    _ <- buildOutInArgs proj ["--skip-build"]
    out2 <- buildOutIn proj
    updated <- T.readFile page
    assertBool ("expected the page to show the second title\n" ++ T.unpack out2) ("Second title" `T.isInfixOf` updated)
    assertBool ("expected boxes to be fresh\n" ++ T.unpack out2) (fresh out2 (modLabel proj "boxes"))
    -- The page is up to date now.
    out3 <- buildOutIn proj
    assertBool ("did not expect the page to be written again\n" ++ T.unpack out3) (isNothing (docLineFor out3 "boxes"))

p74_outputs_of_another_compiler_build_are_redone :: TestTree
p74_outputs_of_another_compiler_build_are_redone =
  testCase "74-the .tydb files and code that another build of the compiler wrote are redone" $ do
    let proj = casesProjDir
        modUtil = modLabel proj "util"
        modNative = modLabel proj "native"
        modMain = modLabel proj "main"
    ensureCasesProject
    writeUtilNativeProject [] 0
    -- This test program is another build of the compiler than the acton
    -- binary, and it writes its outputs after that binary was built, as a
    -- newer build does that the user then switches away from.
    projAbs <- canonicalizePath proj
    opts <- inProcessCompileOptions
    sched <- Compile.newCompileScheduler quietGlobalOptions
    result <- buildOnScheduler Source.diskSourceProvider quietGlobalOptions (\_ -> return ()) sched projAbs opts
    result @?= "result ok"
    out <- buildOutIn proj
    forM_ [modUtil, modNative, modMain] $ \m ->
      assertBool ("did not expect " ++ T.unpack m ++ " to trust the .tydb of another compiler\n" ++ T.unpack out)
        (typechecked out m)
    -- util's back passes are deferred, and its code is tagged with the same
    -- hashes: only the compiler that generated it differs.
    assertBool ("expected util's generated code to be out of date\n" ++ T.unpack out)
      (maybe False ("generated code out of date" `T.isInfixOf`) (dbpLineFor out "util"))
    run <- runBinaryIn proj "main"
    run @?= "hi 1\n"
    out2 <- buildOutIn proj
    forM_ [modUtil, modNative, modMain] $ \m ->
      assertBool ("expected " ++ T.unpack m ++ " to be fresh\n" ++ T.unpack out2) (fresh out2 m)
    assertBool ("expected util's generated code to be up to date\n" ++ T.unpack out2)
      (maybe False ("generated code up to date" `T.isInfixOf`) (dbpLineFor out2 "util"))

-- | A copy of the base library of the dist tree in a new directory under
-- 'tmp', laid out as in the dist tree, so that its dependencies are found
-- at the same relative paths.  Returns the copy's project directory.
copyDistBase :: FilePath -> IO FilePath
copyDistBase tmp = do
  dist <- distPath
  let proj = tmp </> "base"
  createDirectoryIfMissing True proj
  forM_ ["Build.act", "build.zig", "build.zig.zon", "__root.zig", "tests.zig", "builtin", "rts", "src"] $ \entry ->
    callProcess "cp" ["-R", dist </> "base" </> entry, proj </> entry]
  createDirectoryLink (dist </> "backend") (tmp </> "backend")
  createDirectoryLink (dist </> "deps") (tmp </> "deps")
  return proj

-- | A verbose build of a copy of the base library, as make builds the base
-- library of the dist tree.
buildBaseCopy :: FilePath -> IO T.Text
buildBaseCopy proj = do
  res <- runActonIn proj ["build", "--skip-build", "--no-dbp", "--color", "never", "--verbose"]
  assertExitSuccess ("build in " ++ proj) res
  return (snd res)

p75_cached_builtin_regenerates_stale_code :: TestTree
p75_cached_builtin_regenerates_stale_code =
  testCase "75-a cached __builtin__ generates its out of date code again" $
    withSystemTempDirectory "builtin-codegen" $ \tmp -> do
      proj <- copyDistBase tmp
      let builtinC = proj </> "out" </> "types" </> "__builtin__.c"
          staleTag = "/* Acton impl hash: deadbeef */"
          firstLine file = T.takeWhile (/= '\n') <$> T.readFile file
      _ <- buildBaseCopy proj
      generated <- firstLine builtinC
      -- What an interrupted build leaves behind: the .tydb of the current
      -- source next to code that an earlier build generated.
      rewriteFirstLine builtinC staleTag
      out <- buildBaseCopy proj
      regenerated <- firstLine builtinC
      assertBool ("expected __builtin__'s code to be generated again\n" ++ T.unpack out)
        (regenerated /= T.pack staleTag)
      regenerated @?= generated
      out2 <- buildBaseCopy proj
      assertBool ("did not expect __builtin__ to be checked again\n" ++ T.unpack out2)
        (not (typechecked out2 "__builtin__"))

p76_unchanged_base_build_checks_nothing :: TestTree
p76_unchanged_base_build_checks_nothing =
  testCase "76-an unchanged build of the base library checks no module again" $
    withSystemTempDirectory "base-rebuild" $ \tmp -> do
      proj <- copyDistBase tmp
      _ <- buildBaseCopy proj
      out <- buildBaseCopy proj
      -- Every module of base imports __builtin__, and some import each
      -- other.  The module names of base have no project prefix, so such an
      -- import names the module of base itself.
      modules <- filter (/= "__builtin__") . map dropExtension . filter Project.isActFile <$> listDirectory (proj </> "src")
      forM_ modules $ \m ->
        assertBool ("expected " ++ m ++ " to be fresh\n" ++ T.unpack out) (fresh out (T.pack m))
      assertBool ("did not expect a module to be checked again\n" ++ T.unpack out)
        (not (any ("Type check done" `T.isInfixOf`) (T.lines out)))

-- | The directories of Zig's local cache, which the Zig builds of every
-- project share, that hold an object compiled from a C file with the given
-- base name.  A compilation of other contents makes a directory of its own,
-- named by the hash of its inputs, headers included.
zigObjectDirsOf :: String -> IO [FilePath]
zigObjectDirsOf base = do
  home <- getHomeDirectory
  let objects = Project.zigLocalCacheDir home </> "o"
  exists <- doesDirectoryExist objects
  if not exists
    then return []
    else do
      dirs <- listDirectory objects
      sort <$> filterM (\dir -> doesFileExist (objects </> dir </> base <.> "o")) dirs

p77_body_and_ext_c_edits_keep_header :: TestTree
p77_body_and_ext_c_edits_keep_header =
  testCase "77-an edit of a body or an .ext.c keeps the header and the objects that include it" $ do
    let proj = casesProjDir
        src = casesSrcDir
        modShapes = modLabel proj "shapes"
        modNative = modLabel proj "native"
        modUser = modLabel proj "header_user"
        [shapesC, shapesH, _, _] = generatedFilesOf "shapes"
        [_, nativeH, _, _] = generatedFilesOf "native"
        lifted = T.pack casesProjName <> "Q_shapesQ_L_"
        prefix = T.pack casesProjName <> "Q_nativeQ_"
        shapesAct :: [T.Text] -> T.Text
        shapesAct body = T.unlines $
          [ "class Point:"
          , "    x: int"
          , ""
          , "    def __init__(self, x: int):"
          , "        self.x = x"
          , ""
          , "def scaled(x: int) -> int:"
          ] ++ body
        nativeAct :: [T.Text] -> T.Text
        nativeAct extra = T.unlines $
          [ "class Box:"
          , "    v: int"
          , ""
          , "    def __init__(self, v: int):"
          , "        self.v = v"
          , ""
          , "def answer() -> int:"
          , "    NotImplemented"
          ] ++ extra
        extC :: Int -> T.Text
        extC n = T.unlines
          [ "void " <> prefix <> "__ext_init__() {"
          , "}"
          , ""
          , "int64_t " <> prefix <> "answer() {"
          , "    return " <> T.pack (show n) <> ";"
          , "}"
          ]
        userObjects = zigObjectDirsOf (casesProjName ++ ".header_user")
    -- The Zig of header_user differs in every run of this test, so that Zig
    -- compiles it into a directory of its cache that no earlier run made.
    nonce <- T.pack . show <$> getCurrentTime
    ensureCasesProject
    -- shapes is a deferred module, native an eager one, and header_user
    -- uses only their classes, whose code the edits below leave alone.
    writeFileUtf8 (src </> "shapes.act") (shapesAct ["    return x * 2"])
    writeFileUtf8 (src </> "native.act") (nativeAct [])
    writeFileUtf8 (src </> "native.ext.c") (extC 1)
    writeFileUtf8 (src </> "header_user.act") $ T.unlines
      [ "import native"
      , "import shapes"
      , ""
      , "def total() -> int:"
      , "    run = \"" <> nonce <> "\""
      , "    return shapes.Point(2).x + native.Box(3).v + len(run) * 0"
      ]
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "import header_user"
      , "import native"
      , "import shapes"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(shapes.scaled(5), native.answer(), header_user.total())"
      , "        env.exit(0)"
      ]
    _ <- buildOutIn proj
    run1 <- runBinaryIn proj "main"
    run1 @?= "10 1 5\n"
    shapesH1 <- T.readFile shapesH
    nativeH1 <- T.readFile nativeH
    objects1 <- userObjects
    assertBool "expected an object of header_user in Zig's cache" (not (null objects1))
    -- The lambda becomes a closure at the top level of shapes, which only
    -- shapes' own C declares.
    writeFileUtf8 (src </> "shapes.act") (shapesAct ["    f = lambda y: y * 3", "    return f(x)"])
    out2 <- buildOutIn proj
    assertBool ("expected shapes to be checked again\n" ++ T.unpack out2) (typechecked out2 modShapes)
    assertBool ("expected header_user to be fresh\n" ++ T.unpack out2) (fresh out2 modUser)
    shapesC2 <- T.readFile shapesC
    assertBool ("expected shapes' C to declare the lifted closure\n" ++ T.unpack shapesC2) (lifted `T.isInfixOf` shapesC2)
    shapesH2 <- T.readFile shapesH
    shapesH2 @?= shapesH1
    run2 <- runBinaryIn proj "main"
    run2 @?= "15 1 5\n"
    objects2 <- userObjects
    assertEqual "expected Zig to reuse the object of header_user after an edit of a body of shapes" objects1 objects2
    -- An edit of only native.ext.c changes native's impl hash and its C,
    -- which includes the .ext.c, but not its header.
    writeFileUtf8 (src </> "native.ext.c") (extC 2)
    out3 <- buildOutIn proj
    assertBool ("expected native to be checked again\n" ++ T.unpack out3) (typechecked out3 modNative)
    assertBool ("expected header_user to be fresh\n" ++ T.unpack out3) (fresh out3 modUser)
    nativeH3 <- T.readFile nativeH
    nativeH3 @?= nativeH1
    run3 <- runBinaryIn proj "main"
    run3 @?= "15 2 5\n"
    objects3 <- userObjects
    assertEqual "expected Zig to reuse the object of header_user after an edit of native.ext.c" objects1 objects3
    -- A new name changes native's header, and Zig compiles header_user
    -- again, which includes it.
    writeFileUtf8 (src </> "native.act") (nativeAct ["", "def extra() -> int:", "    return 7"])
    out4 <- buildOutIn proj
    assertBool ("expected header_user to be fresh\n" ++ T.unpack out4) (fresh out4 modUser)
    nativeH4 <- T.readFile nativeH
    assertBool "expected native's header to declare extra" (nativeH4 /= nativeH1)
    objects4 <- userObjects
    assertBool ("expected Zig to compile header_user again after a change of native's header\n" ++ show objects4)
      (any (`notElem` objects1) objects4)

-- | Only the extension header changes. The importing module keeps its
-- Acton interface but must compile against the new inline definition.
p95_ext_header_updates_caller :: TestTree
p95_ext_header_updates_caller =
  testCase "95-adding, editing and removing an .ext.h updates a compiled caller" $ do
    let proj = casesProjDir
        src = casesSrcDir
        prefix = T.pack casesProjName <> "Q_nativeQ_"
        extH = src </> "native.ext.h"
        [_, generatedH, _, _] = generatedFilesOf "native"
        header n = T.unlines
          [ "#define HAS_INLINE_ANSWER"
          , "static inline int64_t " <> prefix <> "answer(void) { return " <> n <> "; }"
          ]
        check expected = do
          out <- buildOutIn proj
          assertBool "the caller's Acton code should stay type checked"
            (not (typechecked out (modLabel proj "main")))
          result <- runBinaryIn proj "main"
          result @?= expected
    ensureCasesProject
    writeFileUtf8 (src </> "native.act") "def answer() -> int:\n    NotImplemented\n"
    writeFileUtf8 (src </> "native.ext.c") $ T.unlines
      [ "void " <> prefix <> "__ext_init__() {}"
      , "#ifndef HAS_INLINE_ANSWER"
      , "int64_t " <> prefix <> "answer(void) { return 1; }"
      , "#endif"
      ]
    writeFileUtf8 (src </> "main.act") $ T.unlines
      [ "from native import answer as value"
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(value())"
      , "        env.exit(0)"
      ]
    _ <- buildOutIn proj
    initial <- runBinaryIn proj "main"
    initial @?= "1\n"
    writeFileUtf8 extH (header "2")
    check "2\n"
    writeFileUtf8 extH (header "3")
    check "3\n"
    -- Regenerate a missing header from the cached typed module.
    removeIfExists generatedH
    check "3\n"
    removeIfExists extH
    check "1\n"

-- | A module read from its source says on its --verbose line why its .tydb
-- was not used: there is none, another build of the compiler wrote it, the
-- compiler binary is newer than it, or the source changed.  Cases 26b and
-- 26c cover an unusable .tydb.
p94_stale_reason_says_why :: TestTree
p94_stale_reason_says_why =
  testCase "94-a stale module says why its .tydb was not used" $ do
    let proj = casesProjDir
        src = casesSrcDir
        tyA = proj </> "out" </> "types" </> "incremental_cases" </> "a.tydb"
        expectReason label expected out =
          assertEqual (label ++ "\n" ++ T.unpack out) (Just expected) (staleReasonFor out "a")
    ensureCasesProject
    writeFileUtf8 (src </> "a.act") "aaa = 1\n"
    writeFileUtf8 (src </> "c.act") $ T.unlines
      [ "import a"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(a.aaa)"
      , "        env.exit(0)"
      ]
    removePathForcibly tyA
    expectReason "a module without a .tydb" "no .tydb" =<< buildOutIn proj
    rewriteTy A.version tyA (\stored -> stored { InterfaceFiles.storedCompiler = "another-build" })
    out <- buildOutIn proj
    assertBool ("expected a.act's stale reason to name the build that wrote its .tydb\n" ++ T.unpack out) $
      maybe False (".tydb written by compiler another-build, this is " `T.isPrefixOf`) (staleReasonFor out "a")
    -- 2001-09-09, older than any compiler binary.
    setFileMTimeNs (tyA </> "data.mdb") 1000000000000000000
    expectReason "a .tydb older than the compiler" "compiler binary newer than its .tydb" =<< buildOutIn proj
    writeFileUtf8 (src </> "a.act") "aaa = 2\n"
    expectReason "an edited source" "source changed" =<< buildOutIn proj

-- | A build of a project that uses a dependency waits for the lock of the
-- dependency's project, as another build of it, or of another project
-- that uses it, holds it, before it reads or writes any of its outputs.
p78_build_waits_for_dependency_lock :: TestTree
p78_build_waits_for_dependency_lock =
  testCase "78-a build waits for the lock of a dependency project" $ do
    ensureCasesProjectWithDeps [("libfoo", "deps/libfoo")]
    depDir <- ensureDepProject casesProjDir "libfoo"
    writeFileUtf8 (depDir </> "src" </> "lib.act") $ T.unlines
      [ "def calculate(x: int) -> int:"
      , "    return x * 2"
      ]
    writeFileUtf8 (casesSrcDir </> "main.act") $ T.unlines
      [ "import libfoo.lib"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(libfoo.lib.calculate(21))"
      , "        env.exit(0)"
      ]
    actonExe <- actonPath
    depAbs <- canonicalizePath depDir
    let depTydb = depDir </> "out" </> "types" </> "libfoo" </> "lib.tydb"
    res <- Project.withProjectLock depDir $ do
      (_, mOut, mErr, ph) <- createProcess
        (proc actonExe ["build", "--color", "never", "--jobs", "1"])
          { cwd = Just casesProjDir
          , std_out = CreatePipe
          , std_err = CreatePipe
          }
      let outH = requirePipe "stdout" mOut
          errH = requirePipe "stderr" mErr
      (do
          waited <- timeout 10000000 (waitForLockNotice outH)
          case waited of
            Nothing -> assertFailure "build did not wait for the lock of its dependency"
            Just line -> assertBool ("expected the notice to name the dependency\n" ++ T.unpack line)
                           (T.pack depAbs `T.isInfixOf` line)
          written <- doesDirectoryExist depTydb
          assertBool "did not expect the build to write the dependency's .tydb while its lock is held" (not written)
          pure (ph, outH, errH))
        `E.onException` do
          terminateProcess ph
          _ <- waitForProcess ph
          pure ()
    let (ph, outH, errH) = res
    ec <- waitForProcess ph
    out <- T.hGetContents outH
    err <- T.hGetContents errH
    assertEqual ("build should succeed after the dependency's lock is released\n" ++ T.unpack (out <> err))
      ExitSuccess ec
    run <- runBinaryIn casesProjDir "main"
    run @?= "42\n"
  where
    waitForLockNotice :: Handle -> IO T.Text
    waitForLockNotice h = do
      line <- T.hGetLine h
      if T.isInfixOf "Waiting for compiler lock in" line
        then pure line
        else waitForLockNotice h

    requirePipe :: String -> Maybe Handle -> Handle
    requirePipe label =
      maybe (error ("missing " ++ label ++ " pipe for dependency lock test")) id

-- | A module that embeds two files of its project, one of them twice. Its
-- .tydb records each file once, sorted by path, with its size, its SHA-256
-- and its stat.
-- The same content written again leaves the module as it is, new content
-- checks the module again and changes the impl hash of the names that hold
-- the file, and a file that is gone fails the build at the expression. A
-- path has a space, the characters */ and, where file names are UTF-8, a
-- letter outside ASCII.
p79_embedded_file_checks_module_again :: TestTree
p79_embedded_file_checks_module_again =
  testCase "79-new content of an embedded file checks its module again" $ withSystemTempDirectory "embedded-file" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    utf8 <- (== "UTF-8") . show <$> getFileSystemEncoding
    let actPage  = proj </> "src" </> "page.act"
        tyPage   = proj </> "out" </> "types" </> "shop" </> "page.tydb"
        modPage  = modLabel proj "page"
        pathPage = "web/a b/" ++ (if utf8 then "\252" else "u") ++ "*/index.html"
        filePage = proj </> pathPage
        fileData = proj </> "data.bin"
        implHashes = do
          names <- InterfaceFiles.readNameHashes tyPage
          return (M.fromList [ (A.nstr (InterfaceFiles.nhName nh), InterfaceFiles.nhImplHash nh) | nh <- names ])
        build = buildOutInArgs proj ["--skip-build"]
    createDirectoryIfMissing True (proj </> "src")
    createDirectoryIfMissing True (takeDirectory filePage)
    writeBuildAct proj "shop" []
    writeFileUtf8 actPage $ T.unlines
      [ "page: bytes = embed(\"" <> T.pack pathPage <> "\")"
      , "data = embed(\"data.bin\")"
      , "again = embed(\"data.bin\")"
      , "size = 3"
      ]
    B.writeFile filePage "<html></html>\n"
    B.writeFile fileData (B.pack [0 .. 255])
    out1 <- build
    assertBool "expected page.act to type check in the first build" (typechecked out1 modPage)
    row1 <- mapM (embeddedNow proj) ["data.bin", pathPage]
    InterfaceFiles.embeddedSize (head row1) @?= 256
    readTyEmbeds tyPage >>= (@?= row1)
    hashes1 <- implHashes
    (paths, mn) <- Project.findPaths actPage C.defaultCompileOptions
    -- The acton binary wrote the .tydb, a build of the compiler other than
    -- this test program, which reads it. Each discovery is a plan of its own.
    let readOpts = C.defaultCompileOptions { C.ignore_compiler_version = True }
        discovered = do
          facts <- Compile.newFileFacts
          Compile.readModuleTask Source.diskSourceProvider quietGlobalOptions readOpts facts paths mn actPage
        isTyTask task = case task of { Compile.TyTask _ -> True; _ -> False }
        missOf task = case task of { Compile.ParseTask miss _ _ _ -> Just miss; _ -> Nothing }
    discovered >>= assertBool "expected the .tydb header while no embedded file changed" . isTyTask
    B.writeFile fileData (B.pack [0 .. 255])
    discovered >>= assertBool "expected the .tydb header after the same content was written again" . isTyTask
    out2 <- build
    assertBool "did not expect page.act to type check after the same content was written again" (not (typechecked out2 modPage))
    B.writeFile fileData "new content\n"
    missAfterEdit <- missOf <$> discovered
    assertEqual "expected the source of page.act, as changed, after new content of data.bin" (Just Compile.SourceChanged) missAfterEdit
    out3 <- build
    assertBool "expected page.act to type check after new content of data.bin" (typechecked out3 modPage)
    row3 <- mapM (embeddedNow proj) ["data.bin", pathPage]
    assertBool "expected another SHA-256 for the new content" (map InterfaceFiles.embeddedSha256 row3 /= map InterfaceFiles.embeddedSha256 row1)
    readTyEmbeds tyPage >>= (@?= row3)
    hashes3 <- implHashes
    forM_ ["data", "again"] $ \n ->
      assertBool ("expected another impl hash for " ++ n) (hashes3 M.! n /= hashes1 M.! n)
    forM_ ["page", "size"] $ \n ->
      assertBool ("expected the same impl hash for " ++ n) (hashes3 M.! n == hashes1 M.! n)
    out4 <- build
    assertBool "did not expect page.act to type check again" (not (typechecked out4 modPage))
    removeFile filePage
    missAfterRemoval <- missOf <$> discovered
    assertBool ("expected the source of page.act, for its embedded file, after the file was removed: " ++ show missAfterRemoval) $
      case missAfterRemoval of { Just (Compile.EmbedUnusable _) -> True; _ -> False }
    res@(_, out5) <- runActonIn proj ["build", "--color", "never", "--skip-build"]
    assertExitFailure "build without an embedded file" 1 res
    assertBool ("expected the message for the missing file:\n" ++ T.unpack out5)
      (T.pack ("no file " ++ pathPage ++ " in " ++ proj) `T.isInfixOf` out5)

-- | The path of an embed expression counts from the root of the project of
-- its module. A module of a dependency and a module of the project that
-- depends on it embed the same path, and each gets the file of its own
-- project. A file that is compiled without a project counts from its own
-- directory, whatever the working directory is, and each expression whose
-- path names no file gets a message. The absolute path of that directory is
-- written into the #embed lines, so embed is refused in a directory whose
-- name has a double quote.
p80_embed_path_counts_from_project :: TestTree
p80_embed_path_counts_from_project =
  testCase "80-the path of embed counts from the project of its module" $ withSystemTempDirectory "embed-root" $ \tmp -> do
    root <- canonicalizePath tmp
    let app   = root </> "app"
        lib   = root </> "lib"
        loose = root </> "loose"
        recorded proj name = do
          row <- readTyEmbeds (proj </> "out" </> "types" </> takeFileName proj </> name <.> "tydb")
          file <- embeddedNow proj "data/a.txt"
          row @?= [file]
          return (InterfaceFiles.embeddedSha256 file)
    forM_ [app </> "src", app </> "data", lib </> "src", lib </> "data", loose] (createDirectoryIfMissing True)
    writeBuildAct lib "lib" []
    writeBuildAct app "app" [("lib", "../lib")]
    writeFileUtf8 (lib </> "src" </> "text.act") $ T.unlines
      [ "data = embed(\"data/a.txt\")"
      , "size = 3"
      ]
    writeFileUtf8 (app </> "src" </> "main.act") $ T.unlines
      [ "import lib.text"
      , ""
      , "data = embed(\"data/a.txt\")"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(lib.text.size)"
      , "        env.exit(0)"
      ]
    B.writeFile (lib </> "data" </> "a.txt") "from the library\n"
    B.writeFile (app </> "data" </> "a.txt") "from the application\n"
    _ <- buildOutInArgs app ["--skip-build"]
    libSha <- recorded lib "text"
    appSha <- recorded app "main"
    assertBool "expected the two projects to embed files with different content" (libSha /= appSha)
    removeFile (lib </> "data" </> "a.txt")
    res@(_, out) <- runActonIn app ["build", "--color", "never", "--skip-build"]
    assertExitFailure "build without the file of the dependency" 1 res
    assertBool ("expected the message for the file of the dependency:\n" ++ T.unpack out)
      (T.pack ("no file data/a.txt in " ++ lib) `T.isInfixOf` out)
    writeFileUtf8 (loose </> "page.act") $ T.unlines
      [ "page = embed(\"page.txt\")"
      , "none = embed(\"none.txt\")"
      , "gone = embed(\"gone.txt\")"
      ]
    B.writeFile (loose </> "page.txt") "beside the source file\n"
    res'@(_, out') <- runActonIn root ["loose/page.act", "--color", "never", "--skip-build"]
    assertExitFailure "build of a file without a project" 1 res'
    forM_ ["none.txt", "gone.txt"] $ \name ->
      assertBool ("expected the message for the missing file " ++ name ++ " beside the source file:\n" ++ T.unpack out')
        (T.pack ("no file " ++ name ++ " in " ++ loose) `T.isInfixOf` out')
    assertBool ("did not expect a message for the file beside the source file:\n" ++ T.unpack out')
      (not ("page.txt" `T.isInfixOf` out'))
    let quoted = root </> "a\"dir"
    createDirectory quoted
    writeFileUtf8 (quoted </> "page.act") "page = embed(\"page.txt\")\n"
    B.writeFile (quoted </> "page.txt") "beside the source file\n"
    res''@(_, out'') <- runActonIn root ["a\"dir/page.act", "--color", "never", "--skip-build"]
    assertExitFailure "build of a file in a directory with a double quote in its name" 1 res''
    assertBool ("expected the message for the directory with a double quote in its name:\n" ++ T.unpack out'')
      (T.pack (quoted ++ " has a double quote or a control character, and embed cannot name a file below it") `T.isInfixOf` out'')

-- | Case 70 for an embedded file: the program of a project whose module
-- asset81 embeds a file, which main prints. New content of the file checks
-- asset81 again, refreshes the impl hashes of main without a type check,
-- reaches the executable and leaves the header of asset81 as it is. The same
-- content written again compiles nothing. A data C file that another build
-- of the compiler wrote, that is gone or that is older than the compiler
-- binary is written again. A module whose code is generated whole checks its
-- data C file too. An edit of other code of asset81 leaves its data C file
-- as it is. A module that embeds no file any more has no data C file.
p81_embedded_file_reaches_executable :: TestTree
p81_embedded_file_reaches_executable =
  testCase "81-new content of an embedded file reaches the executable" $ withSystemTempDirectory "embedded-program" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    let src = proj </> "src"
        modAsset = modLabel proj "asset81"
        modMain = modLabel proj "main"
        fileValue = proj </> "data" </> "value.txt"
        generated ext = proj </> "out" </> "types" </> "shop" </> "asset81" <.> ext
        stamp p = (\st -> (fileID st, modificationTimeHiRes st)) <$> getFileStatus p
        assetAct :: T.Text -> T.Text -> T.Text
        assetAct content other = T.unlines
          [ "content = " <> content
          , ""
          , "def other() -> int:"
          , "    return " <> other
          ]
        mainAct :: T.Text -> T.Text
        mainAct label = T.unlines
          [ "import asset81"
          , ""
          , "actor main(env: Env):"
          , "    action def __startup__():"
          , "        print(\"" <> label <> "\", asset81.content.decode().strip(), asset81.other())"
          , "        env.exit(0)"
          ]
    createDirectoryIfMissing True src
    createDirectoryIfMissing True (takeDirectory fileValue)
    writeBuildAct proj "shop" []
    writeFileUtf8 (src </> "asset81.act") (assetAct "embed(\"data/value.txt\")" "1")
    writeFileUtf8 (src </> "main.act") (mainAct "a")
    B.writeFile fileValue "1\n"
    _ <- buildOutIn proj
    out1 <- runBinaryIn proj "main"
    out1 @?= "a 1 1\n"
    -- As in case 64, this build compiles only the C of main and reuses the
    -- objects of asset81.
    writeFileUtf8 (src </> "main.act") (mainAct "b")
    _ <- buildOutIn proj
    out2 <- runBinaryIn proj "main"
    out2 @?= "b 1 1\n"
    header2 <- T.readFile (generated "h")
    headerStamp2 <- stamp (generated "h")
    B.writeFile fileValue "2\n"
    out3 <- buildOutIn proj
    assertBool ("expected asset81 to type check after new content of the embedded file\n" ++ T.unpack out3) (typechecked out3 modAsset)
    assertBool ("did not expect main to type check\n" ++ T.unpack out3) (not (typechecked out3 modMain))
    assertBool ("expected an impl refresh of main\n" ++ T.unpack out3)
      ("Stale main: impl changes in shop.asset81.content" `T.isInfixOf` out3 && compiled out3 modMain)
    out3run <- runBinaryIn proj "main"
    out3run @?= "b 2 1\n"
    -- The header of asset81 holds nothing of the content of the file.
    header3 <- T.readFile (generated "h")
    header3 @?= header2
    headerStamp3 <- stamp (generated "h")
    assertEqual "expected the header of asset81 to stay as it was after new content of the embedded file" headerStamp2 headerStamp3
    B.writeFile fileValue "2\n"
    out4 <- buildOutIn proj
    forM_ [modAsset, modMain] $ \m -> do
      assertBool ("expected " ++ T.unpack m ++ " fresh after the same content was written again\n" ++ T.unpack out4) (fresh out4 m)
      assertBool ("did not expect " ++ T.unpack m ++ " to compile again\n" ++ T.unpack out4) (not (compiled out4 m))
    -- The stamp of another build of the compiler on the data C file.
    tagLine <- T.takeWhile (/= '\n') <$> T.readFile (generated "embed.c")
    rewriteFirstLine (generated "embed.c") (T.unpack (T.unwords (take 5 (T.words tagLine))) ++ " 0123456789abcdef */")
    _ <- buildOutIn proj
    stamped <- T.takeWhile (/= '\n') <$> T.readFile (generated "embed.c")
    assertEqual "expected the data C file to be written again by this build of the compiler" tagLine stamped
    -- A data C file that is gone, and one that is older than the compiler
    -- binary.
    removeFile (generated "embed.c")
    _ <- buildOutInArgs proj ["--skip-build"]
    restored <- T.takeWhile (/= '\n') <$> T.readFile (generated "embed.c")
    assertEqual "expected a data C file that is gone to be written again" tagLine restored
    setModificationTime (generated "embed.c") (posixSecondsToUTCTime 946684800)
    agedStamp <- stamp (generated "embed.c")
    _ <- buildOutInArgs proj ["--skip-build"]
    agedStamp' <- stamp (generated "embed.c")
    assertBool "expected a data C file older than the compiler binary to be written again" (agedStamp' /= agedStamp)
    -- A cached module whose code is generated whole checks its data C file
    -- too, and the verbose line names only that file.
    _ <- buildOutInArgs proj ["--no-dbp", "--skip-build"]
    rewriteFirstLine (generated "embed.c") "/* Acton impl hash: deadbeef */"
    outWhole <- buildOutInArgs proj ["--no-dbp", "--skip-build"]
    assertBool ("expected only the data C file to be named\n" ++ T.unpack outWhole)
      (any ("{codegen data deadbeef ->" `T.isInfixOf`) (filter (T.isInfixOf "generated code out of date") (T.lines outWhole)))
    assertBool ("expected asset81 to compile for its data C file\n" ++ T.unpack outWhole) (compiled outWhole modAsset)
    assertBool ("did not expect asset81 to type check for its data C file\n" ++ T.unpack outWhole) (not (typechecked outWhole modAsset))
    whole <- T.takeWhile (/= '\n') <$> T.readFile (generated "embed.c")
    assertEqual "expected the data C file of a module whose code is generated whole to be written again" tagLine whole
    dataStamp <- stamp (generated "embed.c")
    codeStamp <- stamp (generated "c")
    writeFileUtf8 (src </> "asset81.act") (assetAct "embed(\"data/value.txt\")" "3")
    out5 <- buildOutIn proj
    assertBool ("expected asset81 to compile after an edit of other code\n" ++ T.unpack out5) (compiled out5 modAsset)
    out5run <- runBinaryIn proj "main"
    out5run @?= "b 2 3\n"
    codeStamp' <- stamp (generated "c")
    assertBool "expected the C file of asset81 to be written again" (codeStamp' /= codeStamp)
    dataStamp' <- stamp (generated "embed.c")
    assertEqual "expected the data C file of asset81 to stay as it was" dataStamp dataStamp'
    -- A file that is gone is a change too: the build checks asset81 again
    -- and fails at the expression.
    removeFile fileValue
    res@(_, out6) <- runActonIn proj ["build", "--color", "never", "--verbose"]
    assertExitFailure "build without the embedded file" 1 res
    assertBool ("expected the message for the missing file:\n" ++ T.unpack out6)
      (T.pack ("no file data/value.txt in " ++ proj) `T.isInfixOf` out6)
    writeFileUtf8 (src </> "asset81.act") (assetAct "b\"4\\n\"" "3")
    _ <- buildOutIn proj
    out7run <- runBinaryIn proj "main"
    out7run @?= "b 4 3\n"
    assertArtifactsGone [generated "embed.c"]

-- | acton test keeps the result of a test with the impl hash of the test's
-- name. A test that uses a name whose value is the content of an embedded
-- file runs again after the content changed.
p82_embedded_file_runs_cached_test_again :: TestTree
p82_embedded_file_runs_cached_test_again =
  testCase "82-new content of an embedded file runs a cached test again" $ withSystemTempDirectory "embedded-test" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    let src = proj </> "src"
        fileValue = proj </> "data" </> "value.txt"
        cachedResult = "Using cached results for 1 tests"
        test = runActonIn proj ["test", "--iter", "1", "--show-cached"]
    createDirectoryIfMissing True src
    createDirectoryIfMissing True (takeDirectory fileValue)
    writeBuildAct proj "shop" []
    writeFileUtf8 (src </> "asset.act") "content = embed(\"data/value.txt\")\n"
    -- The test reaches the embedded file only through a name of another module.
    writeFileUtf8 (src </> "test_asset.act") $ T.unlines
      [ "import testing"
      , "import asset"
      , ""
      , "def _test_content():"
      , "    testing.assertEqual(asset.content, b\"1\\n\")"
      ]
    B.writeFile fileValue "1\n"
    res1 <- test
    assertExitSuccess "first acton test" res1
    res2@(_, out2) <- test
    assertExitSuccess "acton test with a cached result" res2
    assertBool ("expected the second run to use the cached result\n" ++ T.unpack out2) (cachedResult `T.isInfixOf` out2)
    B.writeFile fileValue "2\n"
    res3@(_, out3) <- test
    assertExitFailure "acton test after new content of the embedded file" 1 res3
    assertBool ("did not expect the cached result after new content of the embedded file\n" ++ T.unpack out3)
      (not (cachedResult `T.isInfixOf` out3))

-- | The data C file of the module of src/tool.act has the path of the
-- generated .c of the module of src/tool.embed.act. A project with both
-- source files does not build, whether or not a module embeds a file. Each
-- of the two files alone builds.
p83_source_files_share_generated_file :: TestTree
p83_source_files_share_generated_file =
  testCase "83-two source files whose modules share a generated file are refused" $ withSystemTempDirectory "embed-pair" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    let src = proj </> "src"
    createDirectoryIfMissing True src
    writeBuildAct proj "shop" []
    writeFileUtf8 (src </> "tool.act") "a = 1\n"
    _ <- buildOutInArgs proj ["--skip-build"]
    writeFileUtf8 (src </> "tool.embed.act") "b = 2\n"
    res@(_, out) <- runActonIn proj ["build", "--color", "never", "--skip-build"]
    assertExitFailure "build of a project with tool.act and tool.embed.act" 1 res
    assertBool ("expected the message for the two source files:\n" ++ T.unpack out)
      (T.pack ("Source files in project " ++ proj ++ " whose modules have a generated file in common:\n"
               ++ "    src/tool.act and src/tool.embed.act: shop/tool.embed.c\n") `T.isInfixOf` out)
    removeFile (src </> "tool.act")
    _ <- buildOutInArgs proj ["--skip-build"]
    return ()

-- | A project "shop" whose module page embeds data/value.txt.
writeEmbedProject :: FilePath -> B.ByteString -> IO ()
writeEmbedProject proj content = do
  createDirectoryIfMissing True (proj </> "src")
  createDirectoryIfMissing True (proj </> "data")
  writeBuildAct proj "shop" []
  writeFileUtf8 (proj </> "src" </> "page.act") "value = embed(\"data/value.txt\")\n"
  B.writeFile (proj </> "data" </> "value.txt") content

-- | The stat rule for an embedded file. The .tydb records the stat of the
-- file beside its SHA-256, and a build takes the recorded SHA-256 for a file
-- whose stat is the recorded one: content that is replaced while the recorded
-- stat is kept goes unseen, so the file is not read. A build with no change
-- writes nothing to the .tydb. An edit of other code of the module checks
-- the module again and does not read the file. A file whose stat differs is
-- hashed: the same content written again records the new stat and checks
-- nothing, and new content checks the module again. A file with its recorded
-- stat that is not older than the .tydb is hashed too.
p84_embedded_file_trusted_by_stat :: TestTree
p84_embedded_file_trusted_by_stat =
  testCase "84-an embedded file with its recorded stat is not read" $ withSystemTempDirectory "embedded-stat" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    let tyPage   = proj </> "out" </> "types" </> "shop" </> "page.tydb"
        modPage  = modLabel proj "page"
        fileData = proj </> "data" </> "value.txt"
        written  = InterfaceFiles.interfaceModifiedTimeNs tyPage
        build    = buildOutInArgs proj ["--skip-build"]
        -- Write the file with a modification time that many seconds ago, so
        -- that each version has a stat of its own and is older than the .tydb.
        writeAged seconds content = do
          B.writeFile fileData content
          now <- getCurrentTime
          setModificationTime fileData (addUTCTime (negate seconds) now)
    writeEmbedProject proj "one\n"
    out1 <- build
    assertBool "expected page.act to type check in the first build" (typechecked out1 modPage)
    file1 <- embeddedNow proj "data/value.txt"
    readTyEmbeds tyPage >>= (@?= [file1])
    written1 <- written
    out2 <- build
    assertBool "did not expect page.act to type check in a build with no change" (not (typechecked out2 modPage))
    written >>= assertEqual "expected a build with no change to write nothing to the .tydb" written1
    -- Other content of the same size, and the stat of the file as the
    -- recorded one: a build that read the file would find another SHA-256
    -- and check the module again.
    writeAged 30 "two\n"
    stat2 <- sourceFileMetaForPath fileData
    let kept = [file1 { InterfaceFiles.embeddedStat = stat2 }]
    InterfaceFiles.updateEmbeds tyPage kept
    out3 <- build
    assertBool "did not expect page.act to type check for a file with its recorded stat" (not (typechecked out3 modPage))
    readTyEmbeds tyPage >>= (@?= kept)
    -- An edit of other code of the module: its front passes run and take the
    -- recorded SHA-256, so the file is not read.
    writeFileUtf8 (proj </> "src" </> "page.act") "value = embed(\"data/value.txt\")\nother = 3\n"
    outEdit <- build
    assertBool "expected page.act to type check after an edit of other code" (typechecked outEdit modPage)
    readTyEmbeds tyPage >>= (@?= kept)
    -- Another stat: the file is hashed, and its content is not the recorded one.
    writeAged 20 "two\n"
    out4 <- build
    assertBool "expected page.act to type check after the file got another stat" (typechecked out4 modPage)
    file4 <- embeddedNow proj "data/value.txt"
    assertBool "expected another SHA-256 for the replaced content" (InterfaceFiles.embeddedSha256 file4 /= InterfaceFiles.embeddedSha256 file1)
    readTyEmbeds tyPage >>= (@?= [file4])
    -- The same content written again: the new stat is recorded, and nothing is checked.
    writeAged 10 "two\n"
    file5 <- embeddedNow proj "data/value.txt"
    assertBool "expected another stat after the file was written again" (file5 /= file4)
    out5 <- build
    assertBool "did not expect page.act to type check after the same content was written again" (not (typechecked out5 modPage))
    readTyEmbeds tyPage >>= (@?= [file5])
    written5 <- written
    out6 <- build
    assertBool "did not expect page.act to type check after its recorded stat was refreshed" (not (typechecked out6 modPage))
    written >>= assertEqual "expected the build after the refresh to write nothing to the .tydb" written5
    B.writeFile fileData "three\n"
    out7 <- build
    assertBool "expected page.act to type check after new content" (typechecked out7 modPage)
    file7 <- embeddedNow proj "data/value.txt"
    InterfaceFiles.embeddedSize file7 @?= 6
    readTyEmbeds tyPage >>= (@?= [file7])
    -- Other content with the recorded stat and the modification time of the
    -- .tydb: the file is not older than the .tydb, so it is hashed.
    B.writeFile fileData "four!\n"
    tyTime <- written
    setFileMTimeNs fileData tyTime
    stat8 <- sourceFileMetaForPath fileData
    InterfaceFiles.updateEmbeds tyPage [file7 { InterfaceFiles.embeddedStat = stat8 }]
    setFileMTimeNs (tyPage </> "data.mdb") tyTime
    out8 <- build
    assertBool "expected page.act to type check for a file that is not older than the .tydb" (typechecked out8 modPage)

-- | A recorded embedded file that embed cannot take is found at
-- discovery, without a change of the module's source, and its module is
-- checked again, so that the build reports the file at its expression: a
-- file that is renamed by case only, where the file system takes one
-- spelling for another, a directory of the path that is renamed by case
-- only, which leaves the file with its recorded stat, and a file that is
-- replaced by a directory.
p85_recorded_file_no_longer_taken :: TestTree
p85_recorded_file_no_longer_taken =
  testCase "85-a recorded embedded file that embed cannot take is reported at the expression" $ withSystemTempDirectory "embedded-gone" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    let tyPage    = proj </> "out" </> "types" </> "shop" </> "page.tydb"
        fileData  = proj </> "data" </> "value.txt"
        fileUpper = proj </> "data" </> "Value.txt"
        failing label = do
          res@(_, out) <- runActonIn proj ["build", "--color", "never", "--skip-build"]
          assertExitFailure label 1 res
          return out
        reported out message =
          assertBool ("expected the message at the expression: " ++ message ++ "\n" ++ T.unpack out)
            (T.pack message `T.isInfixOf` out && "page.act@1:9-" `T.isInfixOf` out)
    writeEmbedProject proj "one\n"
    _ <- buildOutInArgs proj ["--skip-build"]
    renameFile fileData fileUpper
    folds <- doesFileExist fileData
    out1 <- failing "build after the file was renamed by case only"
    reported out1 $ if folds
      then "the file is named data/Value.txt, and the path is written data/value.txt"
      else "no file data/value.txt in " ++ proj
    renameFile fileUpper fileData
    _ <- buildOutInArgs proj ["--skip-build"]
    -- A directory of the path renamed by case only. The file keeps its
    -- recorded stat, so only the listing of the directories shows it.
    recorded <- map InterfaceFiles.embeddedStat <$> readTyEmbeds tyPage
    renameDirectory (proj </> "data") (proj </> "Data")
    renamed <- sourceFileMetaForPath (proj </> "Data" </> "value.txt")
    assertEqual "expected the file to keep its recorded stat when its directory is renamed" recorded [renamed]
    out2 <- failing "build after a directory of the path was renamed by case only"
    reported out2 $ if folds
      then "the file is named Data/value.txt, and the path is written data/value.txt"
      else "no file data/value.txt in " ++ proj
    renameDirectory (proj </> "Data") (proj </> "data")
    removeFile fileData
    createDirectory fileData
    out3 <- failing "build after the file was replaced by a directory"
    reported out3 "data/value.txt is a directory, and embed takes one file. For the files of a directory use a derived module"

-- | A plan looks at an embedded file when it discovers the module and again
-- when it checks the module. A file that is written between the two looks
-- has another stat at the second one, and the module fails with a message
-- at the expression. Here the file is written while discovery reads the
-- edited source of the module, after it looked at the file.
p86_embedded_file_changes_during_plan :: TestTree
p86_embedded_file_changes_during_plan =
  testCase "86-an embedded file that changes between two looks of a plan stops the build" $ withSystemTempDirectory "embedded-changed" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    opts <- inProcessCompileOptions
    let actPage  = proj </> "src" </> "page.act"
        fileData = proj </> "data" </> "value.txt"
        renderDiagnostic d = show (unAnnotate (prettyDiagnostic WithoutUnicode (TabSize 4) d))
    writeEmbedProject proj "one\n"
    reported <- newIORef []
    wrote <- newIORef False
    let onEvent (Compile.Diagnostics _ diags) = mapM_ (logLine reported . renderDiagnostic) diags
        onEvent _ = return ()
        disk = Source.diskSourceProvider
        writing = disk { Source.spReadFile = \path -> do
                           snap <- Source.spReadFile disk path
                           pathAbs <- canonicalizePath path
                           first <- atomicModifyIORef' wrote (\done -> (done || pathAbs == actPage, not done && pathAbs == actPage))
                           when first (B.writeFile fileData "another version\n")
                           return snap }
    sched <- Compile.newCompileScheduler quietGlobalOptions
    first <- buildOnScheduler disk quietGlobalOptions onEvent sched proj opts
    assertEqual "first build" "result ok" first
    writeFileUtf8 actPage "value = embed(\"data/value.txt\")\nsize = 3\n"
    second <- buildOnScheduler writing quietGlobalOptions onEvent sched proj opts
    readIORef wrote >>= assertBool "expected the build to read page.act"
    diagnostics <- takeLines reported
    assertEqual ("second build\n" ++ unlines diagnostics) "result errors" second
    assertBool ("expected the message for the changed file at the expression\n" ++ unlines diagnostics)
      (any (\d -> "]: data/value.txt changed while the build ran. Run the build again\n" `isInfixOf` d
                  && "page.act@1:9-1:32\n" `isInfixOf` d) diagnostics)
    third <- buildOnScheduler disk quietGlobalOptions onEvent sched proj opts
    assertEqual "third build" "result ok" third
    file <- embeddedNow proj "data/value.txt"
    readTyEmbeds (proj </> "out" </> "types" </> "shop" </> "page.tydb") >>= (@?= [file])

-- | The language server keeps the modules of a plan and, for an edit, reads
-- only the edited module again. A kept module whose front passes run for a
-- changed dependency was not looked at by the discovery of the new plan, and
-- takes each embedded file by the stat that its .tydb records. Here the
-- content of the file is replaced while its recorded stat is kept, so a read
-- of the file would record another SHA-256. The plan takes page by the stat
-- of its source and does not read it.
p87_kept_module_takes_embedded_file_by_stat :: TestTree
p87_kept_module_takes_embedded_file_by_stat =
  testCase "87-a kept module takes an embedded file by its recorded stat" $ withSystemTempDirectory "embedded-kept" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    opts <- inProcessCompileOptions
    let actBase  = proj </> "src" </> "base.act"
        actPage  = proj </> "src" </> "page.act"
        tyPage   = proj </> "out" </> "types" </> "shop" </> "page.tydb"
        fileData = proj </> "data" </> "value.txt"
        disk     = Source.diskSourceProvider
        gopts    = quietGlobalOptions
        named n t = Compile.tkMod (Compile.gtKey t) == A.modName ["shop", n]
        pubHash  = InterfaceFiles.summaryPubHash <$> InterfaceFiles.readHeaderSummary tyPage
    writeEmbedProject proj "one\n"
    writeFileUtf8 actBase "def size():\n    return 3\n"
    writeFileUtf8 actPage "import base\n\nvalue = embed(\"data/value.txt\")\nsize = base.size()\n"
    -- Older than any .tydb, so that the recorded stat of page.act is trusted
    -- however coarse the file system's timestamps are.
    now <- getCurrentTime
    setModificationTime actPage (addUTCTime (-30) now)
    sched <- Compile.newCompileScheduler gopts
    first <- buildOnScheduler disk gopts (\_ -> return ()) sched proj opts
    assertEqual "first build" "result ok" first
    file1 <- embeddedNow proj "data/value.txt"
    B.writeFile fileData "two\n"
    setModificationTime fileData (addUTCTime (-30) now)
    stat2 <- sourceFileMetaForPath fileData
    let kept = [file1 { InterfaceFiles.embeddedStat = stat2 }]
    InterfaceFiles.updateEmbeds tyPage kept
    pub1 <- pubHash
    readPaths <- newIORef []
    let noting = disk { Source.spReadFile = \path -> do
                          canonicalizePath path >>= logLine readPaths
                          Source.spReadFile disk path }
    plan1 <- planBuild noting gopts sched opts (Compile.PlanRequest [actBase, actPage] Compile.WholeProject Nothing)
    case [ Compile.gtTask t | t <- Compile.cpGlobalTasks plan1, named "page" t ] of
      [Compile.TyTask _] -> return ()
      _                  -> assertFailure "expected the kept plan to hold page as its .tydb header"
    takeLines readPaths >>= \paths ->
      assertBool ("did not expect the plan to read page.act: " ++ show paths) (actPage `notElem` paths)
    -- An edit of base changes the type of a name that page uses.
    writeFileUtf8 actBase "def size():\n    return \"3\"\n"
    ctx <- Compile.prepareCompileContext opts [actBase]
    tasks <- forM (Compile.cpGlobalTasks plan1) $ \t ->
      if not (named "base" t) then return t else do
        task <- Compile.readModuleTask disk gopts (Compile.ccOpts ctx) (Compile.ccFiles ctx) (Compile.gtPaths t) (Compile.tkMod (Compile.gtKey t)) actBase
        return t { Compile.gtTask = task }
    plan2 <- Compile.selectPlan ctx (Compile.cpProjMap plan1) tasks (Compile.PlanRequest [actBase] Compile.SelectedFiles (Just [actBase]))
    gen <- Compile.currentGeneration sched
    res <- Compile.runCompilePlan disk gopts sched gen plan2 (\_ -> return ())
    backFailure <- Compile.waitBackJobs sched gen
    assertEqual "build of the kept plan" "result ok" (buildResult res backFailure)
    pubHash >>= assertBool "expected the front passes of page to run after the edit of base" . (/= pub1)
    readTyEmbeds tyPage >>= (@?= kept)

-- | The language server plans an edit from the modules that it kept, and
-- reads only the edited module again. A kept module can be older than the
-- row of its .tydb: it was read from its source before the .tydb was
-- written, or its header was read before a front pass wrote the row again.
-- The front passes of a kept module take each embedded file by the stat that
-- the row holds when they run. Here the content of the file is replaced and
-- the row is given the stat that the file has then, with the SHA-256 that it
-- had, so a read of the file would record another SHA-256.
p88_kept_module_takes_embedded_file_by_row :: TestTree
p88_kept_module_takes_embedded_file_by_row =
  testCase "88-a kept module takes an embedded file by the stat of its row" $ withSystemTempDirectory "embedded-kept-row" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    opts <- inProcessCompileOptions
    sched <- Compile.newCompileScheduler quietGlobalOptions
    now <- getCurrentTime
    let actBase  = proj </> "src" </> "base.act"
        actPage  = proj </> "src" </> "page.act"
        tyPage   = proj </> "out" </> "types" </> "shop" </> "page.tydb"
        fileData = proj </> "data" </> "value.txt"
        disk     = Source.diskSourceProvider
        gopts    = quietGlobalOptions
        named n t = Compile.tkMod (Compile.gtKey t) == A.modName ["shop", n]
        pageOf plan = [ Compile.gtTask t | t <- Compile.cpGlobalTasks plan, named "page" t ]
        pubHash  = InterfaceFiles.summaryPubHash <$> InterfaceFiles.readHeaderSummary tyPage
        run plan = do
          gen <- Compile.currentGeneration sched
          res <- Compile.runCompilePlan disk gopts sched gen plan (\_ -> return ())
          backFailure <- Compile.waitBackJobs sched gen
          return (buildResult res backFailure)
        -- New text of base, and the build of a plan from the modules of the
        -- given plan with only base read again. The new text changes the
        -- type of a name that page uses, so the front passes of page run.
        editBase label plan text = do
          pub <- pubHash
          writeFileUtf8 actBase text
          ctx <- Compile.prepareCompileContext opts [actBase]
          tasks <- forM (Compile.cpGlobalTasks plan) $ \t ->
            if not (named "base" t) then return t else do
              task <- Compile.readModuleTask disk gopts (Compile.ccOpts ctx) (Compile.ccFiles ctx) (Compile.gtPaths t) (Compile.tkMod (Compile.gtKey t)) actBase
              return t { Compile.gtTask = task }
          result <- Compile.selectPlan ctx (Compile.cpProjMap plan) tasks (Compile.PlanRequest [actBase] Compile.SelectedFiles (Just [actBase])) >>= run
          assertEqual label "result ok" result
          pubHash >>= assertBool "expected the front passes of page to run after the edit of base" . (/= pub)
        -- New content in the file, with a modification time older than any
        -- .tydb.
        replace content = do
          B.writeFile fileData content
          setModificationTime fileData (addUTCTime (-30) now)
        -- New content in the file, and the row with the stat that the file
        -- has then and the SHA-256 that the row had.
        replaceKeepingRow content = do
          replace content
          stat <- sourceFileMetaForPath fileData
          kept <- map (\f -> f { InterfaceFiles.embeddedStat = stat }) <$> readTyEmbeds tyPage
          InterfaceFiles.updateEmbeds tyPage kept
          return kept
    writeEmbedProject proj "one\n"
    writeFileUtf8 actBase "def size():\n    return 3\n"
    writeFileUtf8 actPage "import base\n\nvalue = embed(\"data/value.txt\")\nsize = base.size()\n"
    setModificationTime actPage (addUTCTime (-30) now)
    -- The project has no out/, so the plan holds page as its source, read
    -- before its .tydb was written.
    plan1 <- planBuild disk gopts sched opts (Compile.PlanRequest [actBase, actPage] Compile.WholeProject Nothing)
    case pageOf plan1 of
      [Compile.ParseTask{}] -> return ()
      _                     -> assertFailure "expected the first plan to hold page as its source"
    run plan1 >>= assertEqual "first build" "result ok"
    kept1 <- replaceKeepingRow "two\n"
    editBase "build of the plan that holds page as its source" plan1 "def size():\n    return \"3\"\n"
    readTyEmbeds tyPage >>= (@?= kept1)
    -- A plan that holds page as its header. The file then gets another stat,
    -- and the first build from the kept modules reads it and writes the row.
    plan2 <- planBuild disk gopts sched opts (Compile.PlanRequest [actBase, actPage] Compile.WholeProject Nothing)
    case pageOf plan2 of
      [Compile.TyTask _] -> return ()
      _                  -> assertFailure "expected the second plan to hold page as its .tydb header"
    replace "thr\n"
    editBase "build after the file got another stat" plan2 "def size():\n    return True\n"
    file3 <- embeddedNow proj "data/value.txt"
    readTyEmbeds tyPage >>= (@?= [file3])
    -- The kept header is older than the row.
    kept3 <- replaceKeepingRow "fou\n"
    editBase "build of the plan that holds page as an older header" plan2 "def size():\n    return 3\n"
    readTyEmbeds tyPage >>= (@?= kept3)

-- | Plan a build of the given source files of a project on a scheduler and
-- run it in process, with the given compile options, then wait for its back
-- jobs. Returns the plan and the result line.
runPlanOf :: Compile.CompileScheduler -> C.CompileOptions -> [FilePath] -> IO (Compile.CompilePlan, String)
runPlanOf sched opts srcFiles = do
  let disk = Source.diskSourceProvider
  plan <- planBuild disk quietGlobalOptions sched opts (Compile.PlanRequest srcFiles Compile.WholeProject Nothing)
  gen <- Compile.currentGeneration sched
  res <- Compile.runCompilePlan disk quietGlobalOptions sched gen plan (\_ -> return ())
  backFailure <- Compile.waitBackJobs sched gen
  return (plan, buildResult res backFailure)

-- | The look at the embedded files after zig (Compile.changedEmbeds), on the
-- plan of a build that ran in process. A file that the plan looked at is
-- taken by its stat and not read. Here the content of the file is replaced
-- and the row is given the stat that the file has then, with the SHA-256
-- that it had, which the plan takes by the stat rule: a look that read the
-- file would find another SHA-256 than the row holds. A file that is
-- written or removed after the plan looked at it changed while the build
-- ran. A row whose stat is not the stat of the file is no error, since the
-- look compares with the stat that the plan saw. A build with --only-build
-- runs no front pass, so the row keeps the SHA-256 of the content that the
-- module was compiled with, and a file with other content, or no file,
-- changed since then. Such a build by a compiler binary that is newer than
-- the .tydb does not look at the file before zig, so the look after zig is
-- the first look of its plan at the file, and takes the file by the stat
-- rule.
p89_look_after_zig :: TestTree
p89_look_after_zig =
  testCase "89-the look after zig takes an embedded file by its stat" $ withSystemTempDirectory "embedded-after-zig" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    opts <- inProcessCompileOptions
    sched <- Compile.newCompileScheduler quietGlobalOptions
    now <- getCurrentTime
    let actPage  = proj </> "src" </> "page.act"
        tyPage   = proj </> "out" </> "types" </> "shop" </> "page.tydb"
        fileData = proj </> "data" </> "value.txt"
        whileBuilding = ["data/value.txt changed while the build ran. Run the build again"]
        sinceCompiled = ["data/value.txt changed since its module was compiled. Run the build without --only-build"]
        built label options = do
          (plan, result) <- runPlanOf sched options [actPage]
          assertEqual label "result ok" result
          return plan
    writeEmbedProject proj "one\n"
    plan1 <- built "first build" opts
    Compile.changedEmbeds plan1 >>= assertEqual "the look after the first build" []
    B.writeFile fileData "two\n"
    setModificationTime fileData (addUTCTime (-30) now)
    stat2 <- sourceFileMetaForPath fileData
    kept <- map (\f -> f { InterfaceFiles.embeddedStat = stat2 }) <$> readTyEmbeds tyPage
    InterfaceFiles.updateEmbeds tyPage kept
    plan2 <- built "build with the recorded stat" opts
    -- The .tydb gets a modification time before that of the file, so the
    -- stat rule does not hold at the look either.
    setModificationTime (tyPage </> "data.mdb") (addUTCTime (-60) now)
    Compile.changedEmbeds plan2 >>= assertEqual "the look at a file with the stat that the plan saw" []
    -- A row whose stat could not be refreshed holds another stat than the
    -- file has. The look takes the stat that the plan saw, so it is no error.
    InterfaceFiles.updateEmbeds tyPage (map (\f -> f { InterfaceFiles.embeddedStat = stat2 { InterfaceFiles.sfmMTimeNs = InterfaceFiles.sfmMTimeNs stat2 + 1 } }) kept)
    Compile.changedEmbeds plan2 >>= assertEqual "the look at a file whose recorded stat is not the stat of the file" []
    InterfaceFiles.updateEmbeds tyPage kept
    readTyEmbeds tyPage >>= (@?= kept)
    B.writeFile fileData "thr\n"
    Compile.changedEmbeds plan2 >>= assertEqual "the look at a file that was written after the plan looked at it" whileBuilding
    removeFile fileData
    Compile.changedEmbeds plan2 >>= assertEqual "the look at a file that was removed after the plan looked at it" whileBuilding
    B.writeFile fileData "fou\n"
    plan3 <- built "build with --only-build after new content" opts { C.only_build = True }
    Compile.changedEmbeds plan3 >>= assertEqual "the look of a build with --only-build after new content" sinceCompiled
    removeFile fileData
    plan4 <- built "build with --only-build without the file" opts { C.only_build = True }
    Compile.changedEmbeds plan4 >>= assertEqual "the look of a build with --only-build without the file" sinceCompiled
    B.writeFile fileData "fiv\n"
    plan5 <- built "build after the builds with --only-build" opts
    Compile.changedEmbeds plan5 >>= assertEqual "the look after the front passes ran" []
    file5 <- embeddedNow proj "data/value.txt"
    readTyEmbeds tyPage >>= (@?= [file5])
    -- A compiler binary that is newer than the .tydb does not use the header
    -- at discovery, and a build with --only-build runs no front pass, so the
    -- look is the first look of the plan at the file. The content of the
    -- file is replaced and the row is given the stat that the file has then:
    -- the look takes the file by the stat rule and does not read it.
    let old = posixSecondsToUTCTime 946684800
        byNewerCompiler = opts { C.only_build = True, C.ignore_compiler_version = False }
        heldAsSource plan = case map Compile.gtTask (Compile.cpGlobalTasks plan) of
          [Compile.ParseTask{}] -> return ()
          _                     -> assertFailure "expected the plan to hold page as its source"
    B.writeFile fileData "six\n"
    setModificationTime fileData (addUTCTime (-60) old)
    stat6 <- sourceFileMetaForPath fileData
    kept6 <- map (\f -> f { InterfaceFiles.embeddedStat = stat6 }) <$> readTyEmbeds tyPage
    InterfaceFiles.updateEmbeds tyPage kept6
    setModificationTime (tyPage </> "data.mdb") old
    plan6 <- built "build with --only-build by a compiler that is newer than the .tydb" byNewerCompiler
    heldAsSource plan6
    Compile.changedEmbeds plan6 >>= assertEqual "the first look of a plan at a file with its recorded stat" []
    readTyEmbeds tyPage >>= (@?= kept6)
    B.writeFile fileData "sev\n"
    plan7 <- built "build with --only-build by a newer compiler after new content" byNewerCompiler
    heldAsSource plan7
    Compile.changedEmbeds plan7 >>= assertEqual "the first look of a plan at a file with other content" sinceCompiled

-- | The look after zig takes the embedded files of every module of the
-- plan, each below the root of the project of its module. A module of a
-- dependency and a module of the project that depends on it embed the same
-- path. A change of the file of either project is reported, and a change of
-- both is reported once, since the message names the path as it is written.
-- Two changed files of one module are both reported, in the order of their
-- paths.
p90_look_after_zig_in_each_project :: TestTree
p90_look_after_zig_in_each_project =
  testCase "90-the look after zig takes the files of each project" $ withSystemTempDirectory "embedded-after-zig-projects" $ \tmp -> do
    root <- canonicalizePath tmp
    opts <- inProcessCompileOptions
    sched <- Compile.newCompileScheduler quietGlobalOptions
    let app = root </> "app"
        lib = root </> "lib"
        whileBuilding = ["data/a.txt changed while the build ran. Run the build again"]
        built = do
          (plan, result) <- runPlanOf sched opts [app </> "src" </> "main.act"]
          assertEqual "build of the application" "result ok" result
          return plan
    forM_ [app </> "src", app </> "data", lib </> "src", lib </> "data"] (createDirectoryIfMissing True)
    writeBuildAct lib "lib" []
    writeBuildAct app "app" [("lib", "../lib")]
    writeFileUtf8 (lib </> "src" </> "text.act") "data = embed(\"data/a.txt\")\n"
    writeFileUtf8 (app </> "src" </> "main.act") "import lib.text\n\ndata = embed(\"data/a.txt\")\nmore = embed(\"data/b.txt\")\ntexts = [data, more, lib.text.data]\n"
    B.writeFile (lib </> "data" </> "a.txt") "from the library\n"
    B.writeFile (app </> "data" </> "a.txt") "from the application\n"
    B.writeFile (app </> "data" </> "b.txt") "more from the application\n"
    plan1 <- built
    Compile.changedEmbeds plan1 >>= assertEqual "the look after the first build" []
    B.writeFile (lib </> "data" </> "a.txt") "from the library, again\n"
    Compile.changedEmbeds plan1 >>= assertEqual "the look after the file of the dependency was written" whileBuilding
    plan2 <- built
    Compile.changedEmbeds plan2 >>= assertEqual "the look after the second build" []
    B.writeFile (app </> "data" </> "a.txt") "from the application, again\n"
    Compile.changedEmbeds plan2 >>= assertEqual "the look after the file of the application was written" whileBuilding
    B.writeFile (lib </> "data" </> "a.txt") "from the library, once more\n"
    Compile.changedEmbeds plan2 >>= assertEqual "the look after the files of both projects were written" whileBuilding
    B.writeFile (app </> "data" </> "b.txt") "more from the application, again\n"
    Compile.changedEmbeds plan2 >>= assertEqual "the look after two files of the application were written" (whileBuilding ++ ["data/b.txt changed while the build ran. Run the build again"])

-- | An embedded file that starts with a byte order mark which the C compiler
-- refuses in a file it loads has its bytes in the data C file, and any other
-- file has an #embed line there. Content with a mark, then without one and
-- then with one again gives the data C file the other form in each build,
-- and the program the bytes of the file.
p91_embedded_file_with_byte_order_mark :: TestTree
p91_embedded_file_with_byte_order_mark =
  testCase "91-an embedded file gets and loses a byte order mark" $ withSystemTempDirectory "embedded-mark" $ \tmp -> do
    proj <- (</> "shop") <$> canonicalizePath tmp
    let builds content hex loaded = do
          B.writeFile (proj </> "data" </> "value.txt") (B.pack content)
          _ <- buildOutIn proj
          text <- T.readFile (proj </> "out" </> "types" </> "shop" </> "main.embed.c")
          assertEqual ("an #embed line in the data C file for the content " ++ hex) loaded ("#embed" `T.isInfixOf` text)
          out <- runBinaryIn proj "main"
          out @?= T.pack hex <> "\n"
    createDirectoryIfMissing True (proj </> "src")
    createDirectoryIfMissing True (proj </> "data")
    writeBuildAct proj "shop" []
    writeFileUtf8 (proj </> "src" </> "main.act") $ T.unlines
      [ "content = embed(\"data/value.txt\")"
      , ""
      , "actor main(env: Env):"
      , "    action def __startup__():"
      , "        print(content.hex())"
      , "        env.exit(0)"
      ]
    builds [0xff, 0xfe, 0x68, 0x00] "fffe6800" False
    builds [0x68, 0xff, 0xfe, 0x00] "68fffe00" True
    builds [0xfe, 0xff, 0x00, 0x68] "feff0068" False

-- Source written during a read ------------------------------------------------

-- | A disk source provider that writes new text to a source file right after
-- its first read of that file has completed, as an editor that saves the
-- file while a build reads it. The new version gets an mtime in the past, so
-- it is older than any .tydb the build writes. The returned reference tells
-- whether the write happened.
writeAfterFirstRead :: FilePath -> T.Text -> IO (Source.SourceProvider, IORef Bool)
writeAfterFirstRead act text = do
  actAbs <- canonicalizePath act
  written <- newIORef False
  let disk = Source.diskSourceProvider
      readFile' path = do
        snap <- Source.spReadFile disk path
        _ <- E.evaluate (length (Source.ssText snap))
        pathAbs <- canonicalizePath path
        first <- atomicModifyIORef' written (\done -> (done || pathAbs == actAbs, not done && pathAbs == actAbs))
        when first $ do
          writeFileUtf8 act text
          now <- getCurrentTime
          setModificationTime act (addUTCTime (-10) now)
        return snap
  return (disk { Source.spReadFile = readFile' }, written)

-- | Build every module of the cases project in process, reading sources
-- through the given provider, and assert that the build ends ok.
buildCasesWith :: Source.SourceProvider -> C.CompileOptions -> IO ()
buildCasesWith sp opts = do
  proj <- canonicalizePath casesProjDir
  sched <- Compile.newCompileScheduler quietGlobalOptions
  result <- buildOnScheduler sp quietGlobalOptions (\_ -> return ()) sched proj opts
  assertEqual "build" "result ok" result

-- | Assert that the provider wrote its new version during the build, and
-- that the next plan reads that version from the source: the .tydb that the
-- build wrote from the version it read must not be trusted.
assertNextPlanReadsWrittenSource :: C.CompileOptions -> FilePath -> T.Text -> IORef Bool -> IO ()
assertNextPlanReadsWrittenSource opts act text written = do
  wrote <- readIORef written
  assertBool ("expected the build to read " ++ act) wrote
  actAbs <- canonicalizePath act
  (paths, mn) <- Project.findPaths actAbs opts
  facts <- Compile.newFileFacts
  task <- Compile.readModuleTask Source.diskSourceProvider quietGlobalOptions opts facts paths mn actAbs
  case task of
    Compile.ParseTask _ source _ _ -> Compile.sourceText source @?= T.unpack text
    Compile.TyTask _ -> assertFailure ("the next plan trusts the .tydb of " ++ act ++ " although the file was written after the build read it")
    _ -> assertFailure ("expected the next plan to read " ++ act ++ " from its source")

p61_source_written_during_first_read :: TestTree
p61_source_written_during_first_read =
  testCase "61-source written during its first read is compiled next" $ do
    let actA = casesSrcDir </> "a.act"
    ensureCasesProject
    writeFileUtf8 actA "aaa = 1\n"
    opts <- inProcessCompileOptions
    (sp, written) <- writeAfterFirstRead actA "aaa = 22\n"
    buildCasesWith sp opts
    assertNextPlanReadsWrittenSource opts actA "aaa = 22\n" written

p62_source_written_during_changed_read :: TestTree
p62_source_written_during_changed_read =
  testCase "62-source written during the read of its change is compiled next" $ do
    let actA = casesSrcDir </> "a.act"
    ensureCasesProject
    writeFileUtf8 actA "aaa = 1\n"
    opts <- inProcessCompileOptions
    buildCasesWith Source.diskSourceProvider opts
    writeFileUtf8 actA "aaa = 2\n"
    (sp, written) <- writeAfterFirstRead actA "aaa = 33\n"
    buildCasesWith sp opts
    assertNextPlanReadsWrittenSource opts actA "aaa = 33\n" written

p63_source_written_during_front_reread :: TestTree
p63_source_written_during_front_reread =
  testCase "63-source written during the reread for its front passes is compiled next" $ do
    let actA = casesSrcDir </> "a.act"
        actB = casesSrcDir </> "b.act"
        newB = T.unlines
          [ "import a"
          , ""
          , "def g() -> int:"
          , "    return a.f(1, 2)"
          ]
    ensureCasesProject
    writeFileUtf8 actA $ T.unlines
      [ "def f(x: int) -> int:"
      , "    return x"
      ]
    writeFileUtf8 actB $ T.unlines
      [ "import a"
      , ""
      , "def g() -> int:"
      , "    return a.f(1)"
      ]
    opts <- inProcessCompileOptions
    buildCasesWith Source.diskSourceProvider opts
    -- A changed signature of a.f reruns the front passes of b, whose source
    -- and .tydb are unchanged, so b's source is read again only for them.
    writeFileUtf8 actA $ T.unlines
      [ "def f(x: int, y: int = 0) -> int:"
      , "    return x + y"
      ]
    (sp, written) <- writeAfterFirstRead actB newB
    buildCasesWith sp opts
    assertNextPlanReadsWrittenSource opts actB newB written

-- | A newer generation stops a running type check instead of waiting for
-- it. The handler holds the first build's type check at its first progress
-- event, in a loop that never blocks, as a long check does, until the
-- check is cancelled or ten seconds have passed. yield is not an
-- interruptible point, so startCompile returns before the hold ends only
-- when its cancel interrupts the check.
p92_new_generation_stops_type_check :: TestTree
p92_new_generation_stops_type_check =
  testCase "92-new generation stops a running type check" $ withSystemTempDirectory "stop-check" $ \tmp -> do
    proj <- canonicalizePath tmp
    let actA = proj </> "src" </> "a.act"
    createDirectoryIfMissing True (proj </> "src")
    writeBuildAct proj "stop_check" []
    writeFileUtf8 actA "def f() -> int:\n    return 1\n"
    opts <- inProcessCompileOptions
    sched <- Compile.newCompileScheduler quietGlobalOptions
    plan <- planBuild Source.diskSourceProvider quietGlobalOptions sched opts (Compile.PlanRequest [actA] Compile.WholeProject Nothing)
    holding <- newEmptyMVar
    heldOut <- newIORef False
    let onEvent (Compile.FrontProgressed _ p)
          | Compile.fppPass p == Compile.FrontPassTypes = do
              first <- tryPutMVar holding ()
              when first (addUTCTime 10 <$> getCurrentTime >>= hold)
        onEvent _ = return ()
        hold deadline = do
          now <- getCurrentTime
          if now < deadline then yield >> hold deadline else writeIORef heldOut True
        build gen = void (Compile.runCompilePlan Source.diskSourceProvider quietGlobalOptions sched gen plan onEvent)
    _ <- Compile.startCompile sched 0 (\_ -> return ()) build
    checking <- timeout (60 * 1000000) (readMVar holding)
    assertBool "expected the first build to report type check progress" (isJust checking)
    _ <- Compile.startCompile sched 0 (\_ -> return ()) (\_ -> return ())
    held <- readIORef heldOut
    Compile.stopCompile sched
    assertBool "startCompile waited for the held type check to end" (not held)

-- Nothing waits for a run, so the exception that ends it goes to the
-- failure handler.  So does an asynchronous exception that is not a
-- cancel, such as the stack overflow of a stage thread, which waitAny
-- throws again in the run.  A run that a newer generation cancels reports
-- nothing, and neither does a run that stopCompile cancels while its
-- generation is still current.
p93_run_exception_reaches_failure_handler :: TestTree
p93_run_exception_reaches_failure_handler =
  testCase "93-an exception that ends a run reaches the failure handler" $ do
    sched <- Compile.newCompileScheduler quietGlobalOptions
    failures <- newIORef []
    reported <- newEmptyMVar
    let onFailure e = do
          atomicModifyIORef' failures (\fs -> (fs ++ [E.displayException e], ()))
          void (tryPutMVar reported ())
        ended how run = do
          _ <- Compile.startCompile sched 0 onFailure run
          reached <- timeout (10 * 1000000) (takeMVar reported)
          assertBool ("expected the run that " ++ how ++ " to reach the failure handler") (isJust reached)
        running = do
          started <- newEmptyMVar
          _ <- Compile.startCompile sched 0 onFailure (\_ -> putMVar started () >> threadDelay maxBound)
          readMVar started
    ended "failed" (\_ -> E.throwIO (userError "run failed"))
    ended "overflowed its stack" (\_ -> E.throwIO E.StackOverflow)
    running
    running
    Compile.stopCompile sched
    assertEqual "only the runs that ended reach the failure handler" ["user error (run failed)", "stack overflow"] =<< readIORef failures

-- Compile events -------------------------------------------------------------

-- | The events the compiler library reports while it rebuilds a small module
-- graph through a series of edits, one line per event. Each build runs in
-- process with one job. A scenario lists the events of its build in three
-- parts, each in a deterministic order:
--
-- * The events of the stage coordinator and of the stage it runs, in
--   reporting order. The coordinator starts one stage and waits for it, so
--   the two take turns. A stage commits the .tydb of its module before it
--   reports its front done, so the completion of that commit is part of
--   this order.
-- * The completions of the doc and .tydb copy outputs, sorted. These outputs
--   run on threads of their own, alongside the stages, and every one of them
--   has finished when the build returns.
-- * The events of the back jobs, in reporting order. The back queue has one
--   worker, which runs its jobs one at a time in queue order, and each build
--   waits for all of its jobs.
--
-- Parse, front and output progress events depend on timing and on thread
-- scheduling, so the recorder leaves them out. It records no times either.
compileEventsGolden :: TestTree
compileEventsGolden =
  goldenVsString "compile events across rebuilds" "test/compile_events.golden" $
    BL.fromStrict . TE.encodeUtf8 . T.pack . unlines <$> recordCompileEvents

-- | The name of the project the scenarios build.
eventsProjName :: String
eventsProjName = "events"

-- | Run every scenario in order on a fresh project in a new temporary
-- directory, with one scheduler for the whole series.
recordCompileEvents :: IO [String]
recordCompileEvents = do
  options <- inProcessCompileOptions
  withSystemTempDirectory "compile-events" $ \tmp -> do
    proj <- canonicalizePath tmp
    createDirectoryIfMissing True (proj </> "src")
    writeBuildAct proj eventsProjName []
    sched <- Compile.newCompileScheduler eventsGlobalOptions
    eventLog <- EventLog <$> newIORef [] <*> newIORef [] <*> newIORef []
    let runScenario (title, edit, adjust) = do
          edit proj
          result <- buildOnScheduler Source.diskSourceProvider eventsGlobalOptions (recordEvent eventLog) sched proj (adjust options)
          stage <- takeLines (stageLines eventLog)
          outputs <- takeLines (outputLines eventLog)
          back <- takeLines (backLines eventLog)
          return $ concat
            [ ["== " ++ title]
            , stage
            , part "background outputs, sorted" (sort outputs)
            , part "back jobs" back
            , [result]
            ]
        part _ []           = []
        part header entries = ("-- " ++ header) : entries
    scenarios <- mapM runScenario eventScenarios
    return (map (maskHashes . maskPath proj) (intercalate [""] scenarios))

-- | The lines a build records, one list for each part of a scenario, newest
-- first.
data EventLog = EventLog
  { stageLines  :: IORef [String]
  , outputLines :: IORef [String]
  , backLines   :: IORef [String]
  }

-- | Add a line to one part of the log.
logLine :: IORef [String] -> String -> IO ()
logLine part line = atomicModifyIORef' part (\entries -> (line : entries, ()))

-- | Take the lines of one part of the log, oldest first, and empty it.
takeLines :: IORef [String] -> IO [String]
takeLines part = atomicModifyIORef' part (\entries -> ([], reverse entries))

-- | The library reports info lines only in verbose mode.
eventsGlobalOptions :: C.GlobalOptions
eventsGlobalOptions =
  C.defaultGlobalOptions
    { C.color = C.Never
    , C.quiet = True
    , C.noProgress = True
    , C.verbose = True
    , C.jobs = 1
    }

-- | Record one line per event that compileEventsGolden pins, in the part of
-- the log the event belongs to. A finished front stage records its done
-- line, then its result line when it succeeded.
recordEvent :: EventLog -> Compile.BuildEvent -> IO ()
recordEvent eventLog event =
  case event of
    Compile.ParseStarted t               -> stage ("parse-start " ++ taskName t)
    Compile.ParseFinished t _            -> stage ("parse-done " ++ taskName t)
    Compile.FrontStarted t               -> stage ("front-start " ++ taskName t)
    Compile.FrontFinished t result       -> do stage ("front-done " ++ taskName t)
                                               forM_ result $ \fr -> stage ("front-result " ++ taskName t ++ " " ++ backPlanKind (Compile.frBack fr))
    Compile.Diagnostics t diags          -> stage ("diagnostics " ++ taskName t ++ " " ++ show (length diags))
    Compile.BackReady job                -> stage ("back-queued " ++ jobName job)
    Compile.BackSkipped key              -> stage ("back-skipped " ++ keyName key)
    Compile.OutputStarted key kind       -> stage (outputLine "output-start" key kind)
    Compile.OutputFinished key kind time -> outputDone kind (outputLine "output-done" key kind ++ " " ++ maybe "failed" (const "ok") time)
    Compile.BackStarted job              -> back ("back-start " ++ jobName job)
    Compile.BackProgressed job progress  -> back ("back-pass " ++ jobName job ++ " " ++ backPassLine progress)
    Compile.BackFinished job result      -> back ("back-done " ++ jobName job ++ " " ++ backJobOutcome result)
    Compile.Info msg                     -> stage ("info " ++ msg)
    Compile.ParseProgressed _ _          -> return ()
    Compile.FrontProgressed _ _          -> return ()
    Compile.OutputProgressed _ _ _       -> return ()
  where
    stage      = logLine (stageLines eventLog)
    background = logLine (outputLines eventLog)
    back       = logLine (backLines eventLog)

    -- The .tydb commit finishes on the stage thread, the other outputs on
    -- threads of their own.
    outputDone Compile.FrontOutputTydb     = stage
    outputDone Compile.FrontOutputTydbCopy = background
    outputDone Compile.FrontOutputDoc      = background

    outputLine event key kind = unwords [event, keyName key, outputKindName kind]
    taskName = keyName . Compile.gtKey
    keyName  = prstr . Compile.tkMod
    jobName  = keyName . Compile.bjKey

backPlanKind :: Compile.BackPlan -> String
backPlanKind Compile.NoBack           = "none"
backPlanKind (Compile.EagerBack _)    = "eager"
backPlanKind (Compile.DeferredBack _) = "deferred"

outputKindName :: Compile.FrontOutputKind -> String
outputKindName Compile.FrontOutputTydb     = "tydb"
outputKindName Compile.FrontOutputTydbCopy = "tydb-copy"
outputKindName Compile.FrontOutputDoc      = "doc"

-- | A back pass event: the pass, what happened to it, and the number of
-- passes of the job completed out of its total.
backPassLine :: Compile.BackPassProgress -> String
backPassLine progress =
  unwords [ Compile.backPassName (Compile.bppPass progress)
          , eventName (Compile.bppEvent progress)
          , show (Compile.bppCompleted progress) ++ "/" ++ show (Compile.bppTotal progress)
          ]
  where
    eventName Compile.BackPassStarted      = "started"
    eventName (Compile.BackPassFinished _) = "finished"
    eventName Compile.BackPassSkipped      = "skipped"

backJobOutcome :: Compile.BackJobResult -> String
backJobOutcome Compile.BackJobOk{}     = "ok"
backJobOutcome Compile.BackJobFailed{} = "failed"

-- | Replace the project directory with <proj>.
maskPath :: FilePath -> String -> String
maskPath proj = T.unpack . T.replace (T.pack proj) "<proj>" . T.pack

-- | Replace every hash, a word of exactly eight hexadecimal digits, with
-- <hash>.
maskHashes :: String -> String
maskHashes = concatMap mask . groupBy ((==) `on` isAlphaNum)
  where
    mask word
      | length word == 8 && all isHexDigit word = "<hash>"
      | otherwise                               = word

-- | The scenarios in build order. Each edits the project and then builds it
-- with its options. A module stays broken until a later scenario restores it.
eventScenarios :: [(String, FilePath -> IO (), C.CompileOptions -> C.CompileOptions)]
eventScenarios =
  [ ("clean build",                               writeSources [("a", aFirst), ("b", bUsesFoo), ("c", cUsesB)], id)
  , ("no change",                                 noEdit,                                           id)
  , ("touched source reuses its interface",       touchSource "a",                                  id)
  , ("comment-only source change",                writeSources [("a", aCommented)],                 id)
  , ("pub change",                                writeSources [("a", aPubChanged)],                id)
  , ("impl-only change",                          writeSources [("a", aImplChanged)],               id)
  , ("new interest prepares DBP of a provider",   writeSources [("c", cUsesBar)],                   id)
  , ("parse error",                               writeSources [("c", cParseError)],                id)
  , ("restored source reuses its interface",      writeSources [("c", cUsesBar)],                   id)
  , ("type error with a blocked dependent",       writeSources [("b", bTypeError)],                 id)
  , ("import cycle",                              writeSources [("b", bUsesFoo), ("a", aImportsC)], id)
  , ("interfaces removed",                        clearInterfaces,                                 id)
  , ("only build",                                noEdit,                                           onlyBuild)
  , ("tydb copies",                               noEdit,                                           tydbCopies)
  , ("no DBP refreshes generated code",           noEdit,                                           noDbp)
  , ("codegen tag tampered",                      tamperCodegenTag "a",                             noDbp)
  , ("impl-only change with tydb copies",         writeSources [("a", aImplChangedAgain)],          tydbCopies)
  , ("impl-only change with tydb copies, no DBP", writeSources [("a", aImplChanged)],               tydbCopies . noDbp)
  ]
  where
    noEdit _      = return ()
    clearInterfaces proj = do
      writeSources [("a", aImplChanged)] proj
      interfaces <- InterfaceFiles.listInterfaceDirsRecursive (proj </> "out/types")
      mapM_ removePathForcibly interfaces
    onlyBuild o   = o { C.only_build = True }
    tydbCopies o  = o { C.tydb = True }
    noDbp o       = o { C.no_dbp = True }

    aFirst            = unlines ["def foo() -> int:", "    return 1", "", "def bar() -> int:", "    return 2"]
    aCommented        = aFirst ++ "\n# a comment\n"
    aPubChanged       = unlines ["def foo(x: int = 0) -> int:", "    return 1", "", "def bar() -> int:", "    return 2"]
    aImplChanged      = unlines ["def foo(x: int = 0) -> int:", "    return 3", "", "def bar() -> int:", "    return 2"]
    aImplChangedAgain = unlines ["def foo(x: int = 0) -> int:", "    return 4", "", "def bar() -> int:", "    return 2"]
    aImportsC         = "import c\n\n" ++ aImplChanged
    bUsesFoo          = unlines ["import a", "", "def fb() -> int:", "    return a.foo()"]
    bTypeError        = unlines ["import a", "", "def fb() -> int:", "    return a.foo() + \"x\""]
    cUsesB            = unlines ["import b", "", "def fc() -> int:", "    return b.fb()"]
    cUsesBar          = unlines ["import a", "import b", "", "def fc() -> int:", "    return b.fb() + a.bar()"]
    cParseError       = unlines ["import a", "import b", "", "def fc( -> int:", "    return b.fb() + a.bar()"]

-- | Write the given text to the source file of each named module.
writeSources :: [(String, String)] -> FilePath -> IO ()
writeSources modules proj =
  forM_ modules $ \(name, text) -> writeFileUtf8 (sourcePath proj name) (T.pack text)

touchSource :: String -> FilePath -> IO ()
touchSource name proj = touch (sourcePath proj name)

sourcePath :: FilePath -> String -> FilePath
sourcePath proj name = proj </> "src" </> name <.> "act"

-- | Overwrite the impl hash tag of a module's generated .c file.
tamperCodegenTag :: String -> FilePath -> IO ()
tamperCodegenTag name proj =
  rewriteFirstLine (proj </> "out" </> "types" </> eventsProjName </> name <.> "c") "/* Acton impl hash: decade */"

-- Main -----------------------------------------------------------------------

-- | Tasty entry point for incremental tests.
main :: IO ()
main = defaultMain $ localOption (NumThreads 1) $ testGroup "incremental"
  [ testGroup "compile-events" [ compileEventsGolden ]
  , sequentialTestGroup "incremental-project" AllSucceed
      [ p01_init
      , p02_initial_build
      , p03_up_to_date
      , p04_touch_no_rebuild
      , p05_run_123
      , p06_change_a_impl
      , p06_impl_change_fresh
      , p07_run_124
      , p08_change_b_impl
      , p09_run_124
      , p10_change_a_iface
      , p11_change_b_doc
      , p12_codegen_stale
      ]
  , sequentialTestGroup "incremental-file" AllSucceed
      [ f01_init
      , f02_initial_build
      , f03_up_to_date
      , f04_touch_no_rebuild
      , f05_run_123
      , f06_change_a_impl
      , f07_run_124
      , f08_change_b_impl
      , f09_run_124
      , f10_alt_output
      ]
  , -- Every test of this group writes a fresh fixture project first, so a
    -- failing test does not keep the tests after it from running.
    sequentialTestGroup "incremental-project-cases" AllFinish
      [ p14_partial_rebuild
      , p15_rebuild_import
      , p15b_transitive_stdlib_import
      , p15c_transitive_extension_import
      , p16_dep_api_change
      , p17_dep_impl_change
      , p17b_dep_escape_change
      , p17c_refresh_keeps_escape
      , p17d_codegen_refresh_keeps_escape
      , p18_type_only_deps
      , p19_unused_import
      , p20_add_remove_names
      , p21_recursive_group
      , p22_multibind
      , p23_codegen_mismatch
      , p24_codegen_equal_hash
      , p25_whitespace_change
      , p26_corrupt_ty_header
      , p26_ty_version_mismatch
      , p26_cut_short_ty_data
      , p27_overlay_source_provider
      , p28_protocol_extension_deps
      , p29_protocol_impl_rebuild
      , p30_only_build
      , p31_missing_interfaces
      , p32_project_alt_output
      , p33_comprehensive_hashes
      , p34_removed_import_module
      , p35_changed_path_keeps_unaffected_provider
      , p35_dbp_changed_path_includes_provider
      , p36_removed_dep_name_triggers_front_refresh
      , p36b_private_name_rechecks_dependent
      , p36c_private_name_rechecks_dependent_on_one_scheduler
      , p37_impl_refresh_missing_dep_hashes_reruns_front
      , p38_project_lock_blocks_build
      , p39_background_lock_does_not_block_build
      , p40_background_lock_blocks_watch
      , p64_ext_c_edit_rebuilds_module
      , p65_ext_c_deletion_rereads_module
      , p66_eager_import_edit_regenerates_code
      , p67_dbp_line_edit_moves_line_directives
      , p68_dbg_no_lines_regenerates_code
      , p69_code_older_than_compiler_regenerates
      , p70_ext_c_include_edit_rebuilds_module
      , p71_ext_c_including_own_header_settles
      , p72_ext_c_include_through_linked_directory
      , p73_doc_page_written_after_builds_without_docs
      , p74_outputs_of_another_compiler_build_are_redone
      , p75_cached_builtin_regenerates_stale_code
      , p76_unchanged_base_build_checks_nothing
      , p77_body_and_ext_c_edits_keep_header
      , p78_build_waits_for_dependency_lock
      , p79_embedded_file_checks_module_again
      , p80_embed_path_counts_from_project
      , p81_embedded_file_reaches_executable
      , p82_embedded_file_runs_cached_test_again
      , p83_source_files_share_generated_file
      , p84_embedded_file_trusted_by_stat
      , p85_recorded_file_no_longer_taken
      , p86_embedded_file_changes_during_plan
      , p87_kept_module_takes_embedded_file_by_stat
      , p88_kept_module_takes_embedded_file_by_row
      , p89_look_after_zig
      , p90_look_after_zig_in_each_project
      , p91_embedded_file_with_byte_order_mark
      , p94_stale_reason_says_why
      , p95_ext_header_updates_caller
      ]
  , sequentialTestGroup "incremental-cache-cases" AllSucceed
      [ p41_stale_header_missing_import_reparses_source
      , p42_metadata_drift_refreshes_header
      , p43_equal_act_ty_mtime_hashes_source
      , p44_provider_import_rename_reruns_dependent_front
      , p45_tydb_records_local_name_dependencies
      , p46_huge_module_skips_doc_output
      , p47_unchanged_dep_reads_module_hashes_only
      , p48_unrelated_dep_addition_reads_used_name_only
      , p49_changed_dep_name_reads_users
      , p50_big_dep_added_name_keeps_small_fresh
      , p51_imported_lookup_stays_selective
      , p52_imported_witness_lookup_stays_selective
      , p53_imported_attr_inference_stays_selective
      , p54_unused_import_reads_no_names
      , p55_dbp_reads_selected_statements
      ]
  , -- Every test of this group writes a fresh fixture project first.
    sequentialTestGroup "incremental-source-read-cases" AllFinish
      [ p61_source_written_during_first_read
      , p62_source_written_during_changed_read
      , p63_source_written_during_front_reread
      ]
  , sequentialTestGroup "incremental-prune-cases" AllSucceed
      [ p56_changed_path_prunes_removed_module
      , p57_dotted_module_name_keeps_outputs
      , p58_full_build_drops_undeclared_root_stub
      , p59_full_build_keeps_nested_module_binary
      ]
  , testGroup "incremental-fetch-cases" [ p60_plan_after_failed_fetch_fetches_again, p96_doc_unfetched_dependency ]
  , testGroup "incremental-generation-cases" [ p92_new_generation_stops_type_check, p93_run_exception_reaches_failure_handler ]
  ]
