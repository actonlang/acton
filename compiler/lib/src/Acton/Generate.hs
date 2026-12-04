{-|
Generators.  A generator is an entry of the generators table of Build.act
(BuildSpec.Generator): an actor that writes files which the project commits,
such as the build output of a web UI.  The actor gets Env, so it can start
programs and use the network, which a build cannot rely on.  So no build of
the project starts it.  A generator is a step of Build.act: acton build
NAME starts its actor, for the project in the current directory, and makes
no build of the project.

selectGenerators gives the generators that a command line asks for, in the
order in which they run.  For each of them the command

  1. brings up to date the derived modules that the module of the actor
     needs, and builds the program that starts the actor
     (generatorProgram),
  2. runs that program in the project root, with the standard input, output
     and error of acton (runGenerator),
  3. checks that each output path names a file, or a directory with at
     least one file that the path stands for.

The program of an actor is the executable of a root module in the runner
project of the generators of a project, as the runner of a derived module is
one in the runner project of Acton.Derive.  For the actor tools.webui of the
project at ROOT:

  ROOT/out/generate/runner/Build.act                    the runner project, which depends on the project and on what it reaches
  ROOT/out/generate/runner/src/runner/tools/webui.act   the root module, whose root actor starts the actor
  ROOT/out/generate/runner/out/bin/runner.tools.webui   the program

A generator that fails stops the run with a ProjectError: the generators
after it are not run.  acton removes, moves and restores no file of the
project, so what the actor wrote or removed before a failure stays as it
left it.
-}
module Acton.Generate
  ( selectGenerators
  , generatorProgram
  , runGenerator
  ) where

import qualified Acton.BuildSpec as BuildSpec
import qualified Acton.CommandLineParser as C
import Acton.Compile
import Acton.Derive (Driver(..), Function(..), Named(..), deriveNamed, filesBelow, reachableProjects, runnerPackage, unusedName, writeChanged)
import qualified Acton.Env
import qualified Acton.Fingerprint as Fingerprint
import qualified Acton.NameInfo as I
import Acton.Project
import qualified Acton.SourceProvider as Source
import qualified Acton.Syntax as A
import qualified InterfaceFiles

import Control.Exception (AsyncException(UserInterrupt), IOException, catch, throwIO, try)
import Control.Monad
import Data.List (intercalate)
import qualified Data.Map as M
import qualified Data.Set as Set
import System.Directory
import System.Directory.Recursive (getFilesRecursive)
import System.Environment (getEnvironment, getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath.Posix
import System.IO (hFlush, stdout)
import System.IO.Error (ioeGetErrorString)
import System.Process (CreateProcess(cwd, env), createProcess, proc, waitForProcess)


-- | The generators that the names of a command line ask for, each once, in
-- the order in which they run (BuildSpec.generatorOrder).  A generator that
-- a named one reads from is not added.  The result is a message when a name
-- is not the name of a generator.  'buildAct' is the Build.act of the
-- project, which a message names.
selectGenerators :: FilePath -> BuildSpec.BuildSpec -> [String] -> Either String [(String, BuildSpec.Generator)]
selectGenerators buildAct spec names
  | name : _ <- filter (`M.notMember` generators) names = Left (notGenerator name)
  | otherwise                                           = do
      order <- BuildSpec.generatorOrder selected
      Right [ (name, generator) | name <- order, Just generator <- [M.lookup name selected] ]
  where
    generators = BuildSpec.generators spec
    selected   = M.restrictKeys generators (Set.fromList names)
    notGenerator name
      | any (`BuildSpec.derivedCovers` name) (BuildSpec.derived_modules spec) =
          name ++ " is a derived module in " ++ buildAct ++ ", not a step.\n"
          ++ "acton build without a name brings a derived module up to date when the build needs it."
      | M.null generators = buildAct ++ " has no step " ++ name ++ ". It has no generators."
      | otherwise         = buildAct ++ " has no step " ++ name ++ ". Its generators are: " ++ intercalate ", " (M.keys generators) ++ "."

-- | A generator as a message names it: its name and where its entry is.
generatorText :: FilePath -> String -> String
generatorText root name = name ++ " in " ++ projectBuildAct root

-- | Build the program that starts the actor of the generator 'name' of the
-- root project of 'cctx', and return its executable.  The caller holds the
-- lock of the root project.  The locks of the projects that it depends on
-- are taken through the context (ccLockDependencies), as a build takes
-- them.  The derived modules that the module of the actor needs are
-- brought up to date first (deriveNamed), and the program is built with
-- 'driverBuild' of the driver, with the derived modules as they are.  A
-- derived module that the actor does not need is left alone, also one whose
-- input files the generator has still to write.  Throws a ProjectError when
-- the program is not built, and when what the entry names is not an actor:
-- a function that takes env is called as an actor is started, so the
-- program of one would be built.
generatorProgram :: C.GlobalOptions -> CompileContext -> Driver -> String -> BuildSpec.Generator -> IO FilePath
generatorProgram gopts cctx driver name generator = do
    actor    <- deriveNamed Source.diskSourceProvider gopts cctx driver
                  (Named "actor" written ("The actor " ++ written ++ " of the generator " ++ generatorText root name))
    projects <- discoverProjects gopts { C.quiet = True } (ccSysAbs cctx) root (C.dep_overrides (ccOpts cctx))
    ctx      <- maybe (throwProjectError ("The project " ++ root ++ " is not among the projects of its own build.")) return (M.lookup root projects)
    let paths     = projectPaths (ccOpts cctx) projects ctx
        reachable = reachableProjects projects ctx
        package   = runnerPackage projects ctx
        project   = unusedName (M.keys reachable) "acton_generate"
        source    = joinPath (dir : "src" : package : A.dottedNames written) <.> "act"
        spec      = (scratchBuildSpec root)
          { BuildSpec.specName     = project
          , BuildSpec.fingerprint  = Fingerprint.formatFingerprint (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName project)
                                                                     (fromIntegral (Fingerprint.fingerprintPrefixForName root)))
          , BuildSpec.dependencies = M.map (\p -> BuildSpec.PkgDep Nothing Nothing (Just p) Nothing Nothing Nothing Nothing) reachable
          }
    -- The runner project has the one root module of this actor.  A source
    -- that an earlier run left can be under a directory that has the name
    -- of a project that the runner project depends on by now, and a build
    -- refuses such a source.
    others <- filter (/= source) <$> sourcesBelow (dir </> "src")
    mapM_ removeFile others
    createDirectoryIfMissing True (takeDirectory source)
    writeChanged (dir </> "Build.act") (BuildSpec.renderBuildAct spec)
    writeChanged source (runnerSource actor)
    ok <- driverBuild driver source
    unless ok $
      throwProjectError (intercalate "\n"
        [ "The generator " ++ generatorText root name ++ " is not run: the program that starts its actor was not built."
        , "It starts the actor with"
        , "  " ++ written ++ "(env)"
        , "The actor of a generator takes env: Env and nothing more."
        ])
    found <- isActor (ccOpts cctx) paths actor
    unless found $
      throwProjectError ("The generator " ++ generatorText root name ++ " is not run: " ++ written ++ " is not an actor.")
    return (projectBinDir dir </> (package ++ "." ++ written))
  where
    root    = ccRootProj cctx
    written = BuildSpec.generatorActor generator
    dir     = projectGenerateDir root </> "runner"
    sourcesBelow src = do
      exists <- doesDirectoryExist src
      if exists then getFilesRecursive src else return []

-- | Whether what a generator names is an actor, by the interface file of
-- its module, which the build of the program wrote or found.  The
-- interface file of a module that no project of the build has is looked for
-- in the --searchpath directories and in the Acton distribution only.
isActor :: C.CompileOptions -> Paths -> Function -> IO Bool
isActor opts paths actor = do
    found <- Acton.Env.findTyFile dirs (fnModule actor)
    case found of
      Nothing   -> return False
      Just tydb -> do
        db   <- InterfaceFiles.openInterfaceDB tydb
        info <- InterfaceFiles.readInterfaceDBNameInfoMaybe db (fnName actor)
        return (case info of
                  Just (_, I.NAct{}) -> True
                  _                  -> False)
  where
    dirs = case fnSource actor of
             Just _  -> searchPath paths
             Nothing -> C.searchpath opts ++ systemTypePaths (sysPath paths)

-- | The source of the root module of the runner of an actor: its root actor
-- starts the actor with env and keeps it.  The runner imports the module of
-- the actor under a name of its own, so that no module name of a project is
-- the name of something else in the runner.
runnerSource :: Function -> String
runnerSource actor = unlines
    [ "# Written by acton build.  Starts the actor " ++ A.nstr (fnName actor) ++ " of the module " ++ fnImport actor ++ "."
    , "import " ++ fnImport actor ++ " as generator"
    , ""
    , "actor main(env: Env):"
    , "    started = generator." ++ A.nstr (fnName actor) ++ "(env)"
    ]

-- | Run the program of the generator 'name' of the project at 'root' and
-- wait for it, then look at the output paths of the generator.  The
-- program runs in the project root, with the standard input, output and
-- error of acton and with the environment of acton, in which the variable
-- ACTON is set to the path of acton.  'say' prints a line of acton.  Throws
-- a ProjectError when the program cannot be started, exits with another
-- status than 0 or is ended by a signal, and when an output path names no
-- file after it.
--
-- An interrupt at the terminal goes to acton and to the program.  acton
-- then waits for the program to end and ends as an interrupted program
-- does, whatever the exit status of the program is: an Acton program that
-- is interrupted shuts down and exits with status 0.
runGenerator :: (String -> IO ()) -> FilePath -> String -> BuildSpec.Generator -> FilePath -> IO ()
runGenerator say root name generator program = do
    acton       <- getExecutablePath
    environment <- getEnvironment
    say ("Generator " ++ name ++ ": running in " ++ root)
    -- The lines that acton printed come before what the actor prints.
    hFlush stdout
    started     <- try (createProcess (proc program [])
                          { cwd = Just root
                          , env = Just (("ACTON", acton) : filter ((/= "ACTON") . fst) environment) })
    case started of
      Left err                -> failed ("cannot be started: " ++ ioeGetErrorString (err :: IOException))
      Right (_, _, _, handle) -> do
        code <- waitForProcess handle `catch` \interrupt -> case interrupt of
                  UserInterrupt -> waitForProcess handle >> throwIO interrupt
                  _             -> throwIO interrupt
        case code of
          ExitSuccess   -> return ()
          -- The exit code of a program that a signal ended is the number
          -- of the signal, negated.
          ExitFailure n -> failed (if n < 0 then "was ended by signal " ++ show (negate n) else "ended with exit status " ++ show n)
    forM_ (BuildSpec.generatorOutputs generator) $ \output -> do
      named <- namesFile root output
      unless named $
        throwProjectError ("The actor of the generator " ++ generatorText root name ++ " ran, and its output path "
                           ++ BuildSpec.buildOptionString output ++ " names no file.")
  where
    failed how = throwProjectError ("The actor " ++ BuildSpec.generatorActor generator ++ " of the generator " ++ generatorText root name ++ " " ++ how ++ ".\n"
                                    ++ "No later generator was run. What the actor wrote or removed is as it left it.")

-- | Whether a path of the project at 'root' names a file, or a directory
-- with at least one file that the path stands for (Derive.filesBelow).
namesFile :: FilePath -> FilePath -> IO Bool
namesFile root written = do
    isFile <- doesFileExist (root </> path)
    isDir  <- doesDirectoryExist (root </> path)
    if isFile then return True
      else if isDir then not . null <$> filesBelow root path
      else return False
  where path = normalise (dropTrailingPathSeparator written)
