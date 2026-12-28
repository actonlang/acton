{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Acton.CommandLineParser where

import Options.Applicative
import Acton.LoopOpt (LoopBackend(..))
import Options.Applicative.Help.Pretty (Doc, pretty, vsep)
import Utils (trySync)
import Data.Char (toLower)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Map as M
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import qualified Acton.BuildSpec as BuildSpec

#if defined(darwin_HOST_OS) && defined(aarch64_HOST_ARCH)
defTarget = "aarch64-macos-none"
#elif defined(darwin_HOST_OS) && defined(x86_64_HOST_ARCH)
defTarget = "x86_64-macos-none"
#elif defined(linux_HOST_OS) && defined(aarch64_HOST_ARCH)
defTarget = "aarch64-linux-gnu.2.27"
#elif defined(linux_HOST_OS) && defined(x86_64_HOST_ARCH)
defTarget = "x86_64-linux-gnu.2.27"
#else
#error "Unsupported platform"
#endif

parseCmdLine        :: IO CmdLineOptions
parseCmdLine        = do
    -- The help of acton build lists the steps of the Build.act in the
    -- current directory, which is read only when help is asked for.
    args  <- getArgs
    steps <- case args of
      "build":_ | any (`elem` ["-h", "--help"]) args -> buildActSteps
      _ -> return []
    customExecParser (cmdLinePrefs args) (info (cmdLineParserWith steps <**> helper) descr)

-- | The steps of the Build.act in the current directory, each with its
-- description: the generators.  None when there is no Build.act or it does
-- not parse: help and completion then show none, and a command that reads
-- Build.act reports the error.
buildActSteps :: IO [(String, Maybe String)]
buildActSteps = do
    exists <- doesFileExist "Build.act"
    content <- if exists then trySync (readFile "Build.act" >>= \text -> length text `seq` return text) else return (Right "")
    return $ case content of
      Right text | exists, Right (spec, _, _) <- BuildSpec.parseBuildAct text
        -> [ (name, BuildSpec.generatorDescription g) | (name, g) <- M.toList (BuildSpec.generators spec) ]
      _ -> []

-- Inline subparsers keep global options available inside nested commands, but
-- ignore noIntersperse. Run must stop parsing options at the source file name.
cmdLinePrefs :: [String] -> ParserPrefs
cmdLinePrefs ("run":_) = prefs noBacktrack
cmdLinePrefs _         = prefs subparserInline

data CmdLineOptions = CompileOpt [String] GlobalOptions CompileOptions
                    | CmdOpt GlobalOptions Command
                    deriving Show

data ColorWhen = Auto | Always | Never deriving (Show, Eq)

-- | The optimization mode of a build.  DebugAll is Debug with base and the
-- C libraries in Debug mode too, which a Debug build compiles with
-- ReleaseSafe.
data OptimizeMode = Debug | DebugAll | ReleaseSafe | ReleaseSmall | ReleaseFast deriving (Show, Eq)

-- | compilerIdentity names the build of the compiler that runs.  The .tydb
-- files, generated code and documentation pages that it writes record it,
-- and a build trusts only those of its own build (Acton.Compile).  No flag
-- sets it: acton and lsp-server-acton set it to their version, which make
-- stamps with the build time of a development build, so the two programs
-- of one build share it, and with it the out/ directory of a project.  It
-- is empty for programs that use the library directly, such as tests.
data GlobalOptions = GlobalOptions {
                        color        :: ColorWhen,
                        quiet        :: Bool,
                        noProgress   :: Bool,
                        timing       :: Bool,
                        tty          :: Bool,
                        verbose      :: Bool,
                        verboseZig   :: Bool,
                        jobs         :: Int,
                        compilerIdentity :: String
                     } deriving Show

-- | The global options of a command line without flags.
defaultGlobalOptions :: GlobalOptions
defaultGlobalOptions = GlobalOptions
    { color      = Auto
    , quiet      = False
    , noProgress = False
    , timing     = False
    , tty        = False
    , verbose    = False
    , verboseZig = False
    , jobs       = 0
    , compilerIdentity = ""
    }

data Command        = New NewOptions
                    | Build BuildOptions
                    | Run RunOptions
                    | Install InstallOptions
                    | Uninstall UninstallOptions
                    | Sig SigOptions
                    | Test TestCommand
                    | Repl CompileOptions
                    | Fetch
                    | PkgShow
                    | PkgAdd PkgAddOptions
                    | PkgRemove PkgRemoveOptions
                    | PkgUpgrade PkgUpgradeOptions
                    | PkgUpdate
                    | PkgSearch PkgSearchOptions
                    | BuildSpecCmd BuildSpecCommand
                    | Cloud CloudOptions
                    | Doc DocOptions
                    | ZigPkgAdd ZigPkgAddOptions
                    | ZigPkgRemove ZigPkgRemoveOptions
                    | Version
                    deriving Show


data NewOptions     = NewOptions {
                         file      :: String
                    }  deriving Show

data CompileOptions   = CompileOptions {
                         ignore_compiler_version :: Bool,
                         db          :: Bool,
                         static      :: Bool,
                         parse       :: Bool,
                         parse_ast   :: Bool,
                         kinds       :: Bool,
                         types       :: Bool,
                         escape_analysis :: Bool,
                         initialization_analysis :: Bool,
                         witness_stats :: Bool,
                         sigs        :: Bool,
                         norm        :: Bool,
                         deact       :: Bool,
                         cps         :: Bool,
                         llift       :: Bool,
                         box         :: Bool,
                         hgen        :: Bool,
                         cgen        :: Bool,
                         zigCodegen  :: Bool,
                         ccmd        :: Bool,
                         tydb        :: Bool,
                         dbg_no_lines:: Bool,
                         loopBackend :: LoopBackend,
                         no_dbp      :: Bool,
                         optimize    :: OptimizeMode,
                         only_build  :: Bool,
                         skip_build  :: Bool,
                         watch       :: Bool,
                         no_threads  :: Bool,
                         parse_serial :: Bool,
                         root        :: String,
                         tempdir     :: String,
                         syspath     :: String,
                         target      :: String,
                         cpu         :: String,
                         test        :: Bool,
                         searchpath  :: [String],
                         dep_overrides :: [(String,String)],
                         standalone  :: Bool -- internal: run a program independently of any project
                     } deriving Show

-- | The compile options of a command line without flags.  Internal helpers
-- and tests start from it.
defaultCompileOptions :: CompileOptions
defaultCompileOptions = CompileOptions
    { ignore_compiler_version = False
    , db                      = False
    , static                  = False
    , parse                   = False
    , parse_ast               = False
    , kinds                   = False
    , types                   = False
    , escape_analysis         = False
    , initialization_analysis = False
    , witness_stats           = False
    , sigs                    = False
    , norm                    = False
    , deact                   = False
    , cps                     = False
    , llift                   = False
    , box                     = False
    , hgen                    = False
    , cgen                    = False
    , zigCodegen              = False
    , ccmd                    = False
    , tydb                    = False
    , dbg_no_lines            = False
    , loopBackend             = CLoops
    , no_dbp                  = False
    , optimize                = Debug
    , only_build              = False
    , skip_build              = False
    , watch                   = False
    , no_threads              = False
    , parse_serial            = False
    , root                    = ""
    , tempdir                 = ""
    , syspath                 = ""
    , target                  = defTarget
    , cpu                     = ""
    , test                    = False
    , searchpath              = []
    , dep_overrides           = []
    , standalone              = False
    }

-- | Whether a dump flag is set, from --parse through --cgen.  A dump takes
-- the place of the normal build output.  --ccmd and --tydb are not dumps.
altOutput :: CompileOptions -> Bool
altOutput opts = any ($ opts) [parse, parse_ast, kinds, types, escape_analysis, initialization_analysis, sigs, norm, deact, cps, llift, box, hgen, cgen]

data BuildOptions = BuildOptions
    { buildCompile :: CompileOptions
    , buildFiles   :: [String]
    } deriving Show

data RunOptions = RunOptions
    { runCompile :: CompileOptions
    , runFile    :: FilePath
    , runArgs    :: [String]
    } deriving Show

data InstallOptions = InstallOptions
    { installName        :: String
    , installRepoUrl     :: String
    , installRepoRef     :: String
    , installPkgName     :: String
    , installGithubToken :: String
    } deriving Show

data UninstallOptions = UninstallOptions
    { uninstallName :: String
    } deriving Show

data SigOptions = SigOptions
    { sigCompile :: CompileOptions
    , sigTarget  :: String
    } deriving Show



data CloudOptions   = CloudOptions {
                         run  :: Bool,
                         list :: Bool,
                         show :: Bool,
                         stop :: Bool
                    }  deriving Show


data DocOptions     = DocOptions {
                         inputFile :: String,
                         outputFormat :: Maybe DocFormat,
                         outputFile :: Maybe String
                    }  deriving Show

data DocFormat = AsciiFormat | MarkdownFormat | HtmlFormat deriving (Show, Eq)

data TestCommand
    = TestRun TestOptions
    | TestList TestOptions
    | TestPerf TestOptions
    | TestScale TestOptions
    | TestScaleReport ScaleAxes FilePath (Maybe FilePath)
    | TestStress TestOptions
    deriving Show

data MemoryLimit = MemoryPercent Double | MemoryBytes Integer deriving (Show, Eq)
data ScaleAxes = LinearAxes | LogAxes deriving (Show, Eq)

data TestOptions = TestOptions
    { testCompile      :: CompileOptions
    , testShowLog      :: Bool
    , testShowCached   :: Bool
    , testNoCache      :: Bool
    , testJson         :: Bool
    , testRecord       :: Bool
    , testSnapshotUpdate :: Bool
    , testIter         :: Int
    , testMaxIter      :: Int
    , testMinIter      :: Int
    , testMaxTime      :: Int
    , testMinTime      :: Int
    , testTime         :: Int
    , testScale        :: Maybe Int
    , testStartScale   :: Maybe Int
    , testEndScale     :: Maybe Int
    , testMaxMemory    :: Maybe MemoryLimit
    , testCompare      :: Maybe String
    , testScaleAxes    :: ScaleAxes
    , testStressWorkers :: Int
    , testRtsWthreads  :: Maybe Int
    , testGcCheck      :: Bool
    , testTags         :: [String]
    , testSeed         :: Maybe Integer
    , testMaxIterSet   :: Bool
    , testMaxTimeSet   :: Bool
    , testMinTimeSet   :: Bool
    , testModules      :: [String]
    , testNames        :: [String]
    } deriving Show

data PkgAddOptions = PkgAddOptions
    { pkgAddName     :: String
    , pkgAddUrl      :: String
    , pkgAddRepoUrl  :: String
    , pkgAddRepoRef  :: String
    , pkgAddPkgName  :: String
    , pkgAddHash     :: String
    , pkgAddSubdir   :: Maybe String
    , pkgAddGithubToken :: String
    } deriving Show

data PkgRemoveOptions = PkgRemoveOptions
    { pkgRemoveName :: String
    } deriving Show

data PkgUpgradeOptions = PkgUpgradeOptions
    { pkgUpgradeGithubToken :: String
    } deriving Show

data PkgSearchOptions = PkgSearchOptions
    { pkgSearchTerms :: [String]
    } deriving Show

data ZigPkgAddOptions = ZigPkgAddOptions
    { zigPkgAddUrl       :: String
    , zigPkgAddName      :: String
    , zigPkgAddArtifacts :: [String]
    } deriving Show

data ZigPkgRemoveOptions = ZigPkgRemoveOptions
    { zigPkgRemoveName :: String
    } deriving Show

--------------------------------------------------------------------
-- Internal stuff

cmdLineParser       :: Parser CmdLineOptions
cmdLineParser       = cmdLineParserWith []

-- | The command line, with the steps of Build.act, each with its
-- description, for the help of acton build.
cmdLineParserWith   :: [(String, Maybe String)] -> Parser CmdLineOptions
cmdLineParserWith steps = hsubparser
                        (  command "new"     (info (CmdOpt <$> globalOptions <*> (New <$> newOptions)) (progDesc "Create a new Acton project"))
                        <> command "build"   (info (CmdOpt <$> globalOptions <*> (Build <$> buildOptions))
                                                   (progDesc "Build an Acton project, or run the named steps of its Build.act" <> footerDoc (stepsHelp steps)))
                        <> command "run"     (info (CmdOpt <$> globalOptions <*> (Run <$> runOptions))
                             (progDesc "Compile and run a standalone program in a private temporary directory" <> noIntersperse))
                        <> command "install" (info (CmdOpt <$> globalOptions <*> (Install <$> installOptions)) (progDesc "Install an Acton application package"))
                        <> command "uninstall" (info (CmdOpt <$> globalOptions <*> (Uninstall <$> uninstallOptions)) (progDesc "Uninstall an Acton application package"))
                        <> command "sig"     (info (CmdOpt <$> globalOptions <*> (Sig <$> sigOptions)) (progDesc "Show inferred type signatures"))
                        <> command "test"    (info (CmdOpt <$> globalOptions <*> (Test <$> testCommand)) (progDesc "Build and run project tests"))
                        <> command "repl"    (info (CmdOpt <$> globalOptions <*> (Repl <$> compileOptions)) (progDesc "Run an interactive Acton shell"))
                        <> command "fetch"   (info (CmdOpt <$> globalOptions <*> pure Fetch) (progDesc "Fetch project dependencies (offline prep)"))
                        <> command "pkg"     (info (CmdOpt <$> globalOptions <*> pkgSubcommands) (progDesc "Library package/dependency commands"))
                        <> command "zig-pkg" (info (CmdOpt <$> globalOptions <*> zigPkgSubcommands) (progDesc "Zig package dependency commands"))
                        <> command "spec"    (info (CmdOpt <$> globalOptions <*> (BuildSpecCmd <$> buildSpecCommand)) (progDesc "Inspect or update build specification"))
                        <> command "cloud"   (info (CmdOpt <$> globalOptions <*> (Cloud <$> cloudOptions)) (progDesc "Run an Acton project in the cloud"))
                        <> command "doc"     (info (CmdOpt <$> globalOptions <*> (Doc <$> docOptions)) (progDesc "Show type and docstring info"))
                        <> command "version" (info (CmdOpt <$> globalOptions <*> pure Version) (progDesc "Show version"))
                      )
                     <|> (CompileOpt <$> (fmap (:[]) $ argument str (metavar "ACTONFILE" <> help "Compile Acton file" <> completer (bashCompleter "file -X '!*.act' -o plusdirs"))) <*> globalOptions <*> compileOptions)

globalOptions :: Parser GlobalOptions
globalOptions = GlobalOptions
    <$> option colorReader
        (long "color"
         <> metavar "WHEN"
         <> value Auto
         <> help "Use colored output (WHEN: auto, always, never)"
        )
    <*> switch (long "quiet"       <> help "Don't print stuff")
    <*> switch (long "no-progress" <> help "Disable live progress UI")
    <*> switch (long "timing"      <> help "Print timing information")
    <*> switch (long "tty"         <> help "Act as if run from interactive TTY")
    <*> switch (long "verbose"     <> help "Verbose output")
    <*> switch (long "verbose-zig" <> help "Verbose Zig output")
    <*> option auto (long "jobs"   <> metavar "N" <> value 0 <> help "Max parallel compiler jobs (0 = auto)")
    <*> pure (compilerIdentity defaultGlobalOptions)
  where
    colorReader :: ReadM ColorWhen
    colorReader = eitherReader $ \s ->
        case s of
            "auto"   -> Right Auto
            "always" -> Right Always
            "never"  -> Right Never
            _        -> Left $ "Invalid color option: " ++ s ++ " (expected: auto, always, never)"

optimizeReader :: ReadM OptimizeMode
optimizeReader = eitherReader $ \s ->
    case map toLower s of
        "debug"        -> Right Debug
        "debug-all"    -> Right DebugAll
        "safe"         -> Right ReleaseSafe
        "small"        -> Right ReleaseSmall
        "fast"         -> Right ReleaseFast
        "release"      -> Right ReleaseFast
        "releasesafe"  -> Right ReleaseSafe
        "releasesmall" -> Right ReleaseSmall
        "releasefast"  -> Right ReleaseFast
        _              -> Left $ "Invalid optimize option: " ++ s ++ " (expected: debug, debug-all, safe, fast, small)"

releaseModeReader :: ReadM OptimizeMode
releaseModeReader = eitherReader $ \s ->
    case map toLower s of
        "safe"  -> Right ReleaseSafe
        "small" -> Right ReleaseSmall
        "fast"  -> Right ReleaseFast
        _       -> Left $ "Invalid release option: " ++ s ++ " (expected: safe, small, fast)"


{-
generalOptions         = GeneralOptions <$>
                             strOption (long "tempdir" <> metavar "TEMPDIR" <> value "" <> help "Set temporary directory for build files")
                         <*> strOption (long "syspath" <> metavar "TARGETDIR" <>  value "" <> help "Set syspath")
                         <*> switch (long "dev"        <> help "Development mode; include debug symbols etc")
 -}

newOptions = NewOptions <$> argument (str :: ReadM String) (metavar "PROJECTDIR")

buildOptions :: Parser BuildOptions
buildOptions = BuildOptions
        <$> compileOptions
        <*> many (argument str (metavar "ACTONFILE|STEP"
                                <> help "Specific .act file(s) to build, or steps of Build.act to run"
                                <> completer (bashCompleter "file -X '!*.act' -o plusdirs")
                                <> completer (listIOCompleter (map fst <$> buildActSteps))))

-- | The lines that the help of acton build has about the steps of
-- Build.act, Nothing when there are none.
stepsHelp :: [(String, Maybe String)] -> Maybe Doc
stepsHelp []    = Nothing
stepsHelp steps = Just (vsep (map pretty ("Steps in Build.act:" : [ "  " ++ pad name ++ maybe "" ("  " ++) description | (name, description) <- steps ])))
  where pad name = name ++ replicate (maximum (map (length . fst) steps) - length name) ' '

runOptions :: Parser RunOptions
runOptions = RunOptions
        <$> (mkOptions <$> optimizeOption
                       <*> loopBackendOption
                       <*> strOption (long "root" <> metavar "ACTOR" <> value "main" <> help "Root actor (default: main)")
                       <*> strOption (long "syspath" <> metavar "TARGETDIR" <> value "" <> help "Set syspath")
                       <*> many (strOption (long "searchpath" <> metavar "DIR" <> help "Add search path")))
        <*> argument str (metavar "FILE" <> help "Acton source file, with or without .act; following arguments go to the program")
        <*> many (argument str (metavar "ARG..."))
  where
    mkOptions optimization backend root' sys search = defaultCompileOptions
        { optimize = optimization, loopBackend = backend, root = root', syspath = sys, searchpath = search, standalone = True }

installOptions :: Parser InstallOptions
installOptions = InstallOptions
    <$> argument str (metavar "NAME" <> help "Name of application package")
    <*> strOption (long "repo-url" <> metavar "URL" <> value "" <> help "Git repository URL of application package")
    <*> strOption (long "repo-ref" <> metavar "REF" <> value "" <> help "Git ref (branch, tag or SHA) to use")
    <*> strOption (long "pkg-name" <> metavar "NAME" <> value "" <> help "Package name in index (defaults to NAME)")
    <*> githubTokenOption

uninstallOptions :: Parser UninstallOptions
uninstallOptions =
    UninstallOptions <$> argument str (metavar "NAME" <> help "Name of application package")

sigOptions :: Parser SigOptions
sigOptions = SigOptions
        <$> sigCompileOptions
        <*> argument str (metavar "TARGET" <> help "Module or module.name to show, e.g. foo.bar")

sigCompileOptions :: Parser CompileOptions
sigCompileOptions = mkSigCompileOptions
        <$> switch (long "ignore-compiler-version" <> help "Trust .tydb files, generated code and doc pages that another build of the compiler wrote or that are older than the compiler binary")
        <*> strOption (long "syspath"   <> metavar "TARGETDIR" <> value "" <> help "Set syspath")
        <*> many (strOption (long "searchpath" <> metavar "DIR" <> help "Add search path"))
        <*> many (option depOverrideReader
               (long "dep"
                <> metavar "NAME=PATH"
                <> help "Override dependency NAME with local PATH"))
  where
    mkSigCompileOptions ignore syspath' search depOverrides =
      defaultCompileOptions
        { ignore_compiler_version = ignore
        , skip_build = True
        , syspath = syspath'
        , searchpath = search
        , dep_overrides = depOverrides
        }

compileOptions = compileOptionsWith optimizeOption

compileOptionsWith :: Parser OptimizeMode -> Parser CompileOptions
compileOptionsWith optimization = CompileOptions
        <$> switch (long "ignore-compiler-version" <> help "Trust .tydb files, generated code and doc pages that another build of the compiler wrote or that are older than the compiler binary")
        <*> switch (long "db"           <> help "Enable DB backend")
        <*> switch (long "static"       <> help "Put base into a debug program, so that the program can be copied on its own")
        <*> switch (long "parse"        <> help "Show the result of parsing")
        <*> switch (long "parse-ast"    <> help "Show the raw AST (Haskell Show)")
        <*> switch (long "kinds"        <> help "Show all the result after kind-checking")
        <*> switch (long "types"        <> help "Show all inferred expression types")
        <*> switch (long "escape-analysis" <> help "Show experimental parameter escape analysis")
        <*> switch (long "initialization-analysis" <> help "Show advisory constructor cycle-safety analysis")
        <*> switch (long "witness-stats" <> help "Print per-module witness constructions after sharing as JSON lines")
        <*> switch (long "sigs"         <> help "Show the inferred type signatures")
        <*> switch (long "norm"         <> help "Show the result after syntactic normalization")
        <*> switch (long "deact"        <> help "Show the result after deactorization")
        <*> switch (long "cps"          <> help "Show the result after CPS conversion")
        <*> switch (long "llift"        <> help "Show the result of lambda-lifting")
        <*> switch (long "box"          <> help "Show the result of (un)boxing")
        <*> switch (long "hgen"         <> help "Show the generated .h header")
        <*> switch (long "cgen"         <> help "Show the generated .c code")
        <*> switch (long "zig-codegen"  <> help "Generate and compile Zig instead of C (experimental)")
        <*> switch (long "ccmd"         <> help "Show CC / LD commands")
        <*> switch (long "tydb"         <> help "Write .tydb directory to src file directory")
        <*> switch (long "dbg-no-lines" <> help "Disable emission of C #line directives (for debugging codegen)")
        <*> loopBackendOption
        <*> switch (long "no-dbp"      <> help "Disable deferred back passes")
        <*> optimization
        <*> switch (long "only-build"   <> help "Only perform final build of .c files, do not compile .act files")
        <*> switch (long "skip-build"   <> help "Skip final build of .c files and run no function of a derived module")
        <*> switch (long "watch"        <> help "Rebuild on file changes")
        <*> switch (long "no-threads"   <> help "Don't use threads")
        <*> switch (long "parse-serial" <> help "Use the serial whole-file parser")
        <*> strOption (long "root"      <> metavar "ROOTACTOR" <> value "" <> help "Set root actor")
        <*> strOption (long "tempdir"   <> metavar "TEMPDIR" <> value "" <> help "Set directory for build files")
        <*> strOption (long "syspath"   <> metavar "TARGETDIR" <> value "" <> help "Set syspath")
        <*> strOption (long "target"    <> metavar "TARGET" <> value defTarget <> help "Target, e.g. x86_64-linux-gnu.2.28")
        <*> strOption (long "cpu"       <> metavar "CPU" <> value "" <> help "CPU, e.g. skylake")
        <*> switch (long "test"         <> help "Build tests")
        <*> many (strOption (long "searchpath" <> metavar "DIR" <> help "Add search path"))
        <*> many (option depOverrideReader
               (long "dep"
                <> metavar "NAME=PATH"
                <> help "Override dependency NAME with local PATH"))
        <*> pure False

pkgSubcommands :: Parser Command
pkgSubcommands = hsubparser
  (  command "show"    (info (pure PkgShow) (progDesc "Show dependency tree with overrides"))
  <> command "add"     (info (PkgAdd <$> pkgAddOptions) (progDesc "Add library package dependency"))
  <> command "remove"  (info (PkgRemove <$> pkgRemoveOptions) (progDesc "Remove library package dependency"))
  <> command "upgrade" (info (PkgUpgrade <$> pkgUpgradeOptions) (progDesc "Upgrade (or downgrade) library package dependency"))
  <> command "update"  (info (pure PkgUpdate) (progDesc "Update package index"))
  <> command "search"  (info (PkgSearch <$> pkgSearchOptions) (progDesc "Search library package index"))
  )

githubTokenOption :: Parser String
githubTokenOption =
    strOption
      (  long "github-token"
      <> metavar "TOKEN"
      <> value ""
      <> help "GitHub token for API requests (env: GITHUB_TOKEN)"
      )

pkgAddOptions :: Parser PkgAddOptions
pkgAddOptions = PkgAddOptions
    <$> argument str (metavar "NAME" <> help "Name of dependency")
    <*> strOption (long "url" <> metavar "URL" <> value "" <> help "URL of dependency")
    <*> strOption (long "repo-url" <> metavar "URL" <> value "" <> help "Git repository URL of dependency")
    <*> strOption (long "repo-ref" <> metavar "REF" <> value "" <> help "Git ref (branch, tag or SHA) to use")
    <*> strOption (long "pkg-name" <> metavar "NAME" <> value "" <> help "Package name in index (defaults to NAME)")
    <*> strOption (long "hash" <> metavar "HASH" <> value "" <> help "Hash of dependency")
    <*> optional (strOption (long "subdir" <> metavar "PATH" <> help "Project directory inside the dependency archive"))
    <*> githubTokenOption

pkgRemoveOptions :: Parser PkgRemoveOptions
pkgRemoveOptions =
    PkgRemoveOptions <$> argument str (metavar "NAME" <> help "Name of dependency")

pkgUpgradeOptions :: Parser PkgUpgradeOptions
pkgUpgradeOptions =
    PkgUpgradeOptions <$> githubTokenOption

pkgSearchOptions :: Parser PkgSearchOptions
pkgSearchOptions =
    PkgSearchOptions <$> many (argument str (metavar "TERM" <> help "Search term (regex, ANDed)"))

zigPkgSubcommands :: Parser Command
zigPkgSubcommands = hsubparser
  (  command "add"    (info (ZigPkgAdd <$> zigPkgAddOptions) (progDesc "Add Zig package dependency"))
  <> command "remove" (info (ZigPkgRemove <$> zigPkgRemoveOptions) (progDesc "Remove Zig package dependency"))
  )

zigPkgAddOptions :: Parser ZigPkgAddOptions
zigPkgAddOptions = ZigPkgAddOptions
    <$> argument str (metavar "URL" <> help "URL of dependency")
    <*> argument str (metavar "NAME" <> help "Name of dependency")
    <*> many (strOption (long "artifact" <> metavar "NAME" <> help "Library artifact to link with"))

zigPkgRemoveOptions :: Parser ZigPkgRemoveOptions
zigPkgRemoveOptions =
    ZigPkgRemoveOptions <$> argument str (metavar "NAME" <> help "Name of dependency")

cloudOptions = CloudOptions
        <$> switch (long "run"          <> help "Help run!")
        <*> switch (long "list"         <> help "Help list!")
        <*> switch (long "show"         <> help "Help show!")
        <*> switch (long "stop"         <> help "Help stop!")

docOptions = DocOptions
    <$> (argument str (metavar "FILE" <> help "Input file (.act or .tydb) - optional in projects" <> completer (bashCompleter "file -X '!*.act' -X '!*.tydb' -o plusdirs")) <|> pure "")
    <*> formatFlags
    <*> optional (strOption (long "output" <> short 'o' <> metavar "FILE" <> help "Output file (default: stdout)"))
  where
    -- Parse format flags - simple and explicit
    formatFlags = optional (
              flag' AsciiFormat (long "terminal" <> short 't' <> help "Terminal output (ASCII format)")
          <|> flag' MarkdownFormat (long "md" <> long "markdown" <> help "Output in Markdown format")
          <|> flag' HtmlFormat (long "html" <> help "Output in HTML format")
        )

loopBackendOption :: Parser LoopBackend
loopBackendOption = option (eitherReader parseBackend)
    (long "loop-backend" <> metavar "c|zig" <> value CLoops <>
     help "Backend for supported numerical loops (default: c, zig is experimental)")
  where
    parseBackend "c"   = Right CLoops
    parseBackend "zig" = Right ZigLoops
    parseBackend _     = Left "Expected c or zig"

optimizeOption :: Parser OptimizeMode
optimizeOption = fromMaybe Debug <$> requestedOptimizeOption

requestedOptimizeOption :: Parser (Maybe OptimizeMode)
requestedOptimizeOption = resolveOptimizeOption
    <$> optional modeOption
    <*> optional
        (option optimizeReader
            (long "optimize"
             <> metavar "MODE"
             <> help "Optimization mode (case-insensitive: debug, debug-all, safe, fast, small)"
            ))
  where
    modeOption =
        flag' Debug (long "debug" <> help "Development build with debug information and RTS diagnostics")
        <|> flag' DebugAll (long "debug-all" <> help "Like --debug, with base and the C libraries unoptimized too, for a debugger")
        <|> flag' ReleaseSafe (long "safe" <> help "Optimized build with backend safety checks")
        <|> flag' ReleaseFast (long "fast" <> help "Optimize for execution speed")
        <|> flag' ReleaseSmall (long "small" <> help "Optimize for binary size")
        <|> flag' ReleaseFast (long "release" <> internal)
        <|> option releaseModeReader
            (long "release"
             <> internal
            )

    resolveOptimizeOption _ (Just mode) = Just mode
    resolveOptimizeOption mode Nothing = mode

testCommand :: Parser TestCommand
testCommand =
    hsubparser
      (  command "list" (info (TestList <$> testOptions OrdinaryOptions) (progDesc "List project tests"))
      <> command "perf" (info perfCommand (progDesc "Measure test performance"))
      <> command "scale" (info scaleCommand (progDesc "Measure how performance changes with workload scale"))
      <> command "stress" (info (TestStress <$> testOptions OrdinaryOptions) (progDesc "Run stress tests"))
      )
    <|> (TestRun <$> testOptions OrdinaryOptions)
  where
    perfCommand = (\baseline opts -> TestPerf opts { testCompare = baseline })
      <$> optional (strOption (long "compare" <> metavar "FILE|git:REF" <> help "Compare against a saved perf_data baseline or interleaved runs of a Git revision"))
      <*> testOptions PerfOptions
    scaleCommand = scaling
      <$> flag LinearAxes LogAxes (long "log" <> help "Use logarithmic chart axes (default: linear)")
      <*> optional (strOption (long "compare" <> metavar "FILE|git:REF" <> help "Compare against a saved scaling journal or Git revision; live runs remeasure baseline sizes"))
      <*> (Left <$> strOption (long "report" <> metavar "FILE" <> help "Render charts from a saved scaling journal without running tests")
           <|> Right <$> testOptions ScaleOptions)
    scaling axes baseline (Left path) = TestScaleReport axes path baseline
    scaling axes baseline (Right opts) = TestScale opts { testCompare = baseline, testScaleAxes = axes }

data TestOptionsMode = OrdinaryOptions | PerfOptions | ScaleOptions deriving Eq

testOptions :: TestOptionsMode -> Parser TestOptions
testOptions mode = mkTestOptions
    <$> compileOptionsWith (fromMaybe defaultOptimize <$> requestedOptimizeOption)
    <*> switch (long "show-log"      <> help "Show test log output")
    <*> switch (long "show-cached"   <> help "Show cached test results")
    <*> switch (long "no-cache"      <> help "Always run tests instead of reusing cached results")
    <*> switch (long "json"          <> help "Output final test results as JSON")
    <*> switch (long "record"        <> help "Update the performance baseline in perf_data (perf mode)")
    <*> switch (long "snapshot-update" <> long "golden-update" <> long "accept" <> help "Accept current test output as expected snapshot values")
    <*> ordinary (-1) (option auto (long "iter" <> metavar "N" <> value (-1) <> help "Number of iterations to run a test"))
    <*> ordinary Nothing (optional (option auto (long "max-iter" <> metavar "N" <> help "Maximum number of iterations to run a test (mode defaults when omitted)")))
    <*> ordinary 3 (option auto (long "min-iter" <> metavar "N" <> value 3 <> help "Minimum number of iterations to run a test"))
    <*> (case mode of
           ScaleOptions -> optional (option durationReader (long "max-time" <> metavar "DURATION" <> help "Maximum scaling study duration (e.g. 2h; default: 1h)"))
           PerfOptions -> pure Nothing
           OrdinaryOptions -> optional (option auto (long "max-time" <> metavar "MS" <> help "Maximum time to run a test in milliseconds (0 = no time limit, mode defaults when omitted)")))
    <*> ordinary Nothing (optional (option auto (long "min-time" <> metavar "MS" <> help "Minimum time to run a test in milliseconds")))
    <*> (if mode == PerfOptions then option durationReader (long "time" <> metavar "DURATION" <> value 5000 <> help "Total budget per benchmark and version, including calibration (e.g. 5s or 250ms; default: 5s)") else pure 5000)
    <*> (if mode == PerfOptions then optional (option scaleReader (long "scale" <> metavar "N" <> help "Use this positive workload scale for t.loop(), skipping calibration")) else pure Nothing)
    <*> (if mode == ScaleOptions then optional (option scaleReader (long "start-scale" <> metavar "N" <> help "First positive workload scale in a scaling study (default: 1)")) else pure Nothing)
    <*> (if mode == ScaleOptions then optional (option scaleReader (long "end-scale" <> metavar "N" <> help "Measure through this workload scale and finish, subject to resource limits")) else pure Nothing)
    <*> (if mode == ScaleOptions then optional (option memoryLimitReader (long "max-memory" <> metavar "LIMIT" <> help "Scaling study memory limit, as bytes or a percentage (e.g. 2GiB or 50%; default: 50%)")) else pure Nothing)
    <*> ordinary 0 (option auto (long "stress-workers" <> metavar "N" <> value 0 <> help "Concurrent stress workers to run in stress mode (0 = auto)"))
    <*> optional (option wthreadsReader (long "rts-wthreads" <> metavar "N" <> help "Run each test process with N runtime worker threads (default: one per CPU core, at least 4)"))
    <*> switch (long "gc-check" <> help "Run each test process in generational GC mode with the write-barrier checker (ACTON_GC_CHECK=1)")
    <*> many (strOption (long "tag" <> metavar "TAG" <> help "Enable test capability TAG for testing.require()"))
    <*> ordinary Nothing (optional (option seedReader (long "seed" <> metavar "SEED" <> help "Seed t.random with SEED in every run, to repeat a failed run")))
    <*> many (strOption (long "module" <> metavar "MODULE" <> help "Filter on test module name"))
    <*> many (strOption (long "name" <> metavar "NAME" <> help "Filter on test name (regex, anchored; use .* for substrings)"))
  where
    defaultOptimize = if mode == OrdinaryOptions then Debug else ReleaseFast
    ordinary fallback parser = if mode == OrdinaryOptions then parser else pure fallback
    mkTestOptions testCompile testShowLog testShowCached testNoCache testJson testRecord testSnapshotUpdate testIter testMaxIterOpt testMinIter testMaxTimeOpt testMinTimeOpt testTime testScale testStartScale testEndScale testMaxMemory testStressWorkers testRtsWthreads testGcCheck testTags testSeed testModules testNames =
      TestOptions
        { testCompile = testCompile
        , testShowLog = testShowLog
        , testShowCached = testShowCached
        , testNoCache = testNoCache
        , testJson = testJson
        , testRecord = testRecord
        , testSnapshotUpdate = testSnapshotUpdate
        , testIter = testIter
        , testMaxIter = fromMaybe (10^6) testMaxIterOpt
        , testMinIter = testMinIter
        , testMaxTime = fromMaybe 1000 testMaxTimeOpt
        , testMinTime = fromMaybe 50 testMinTimeOpt
        , testTime = testTime
        , testScale = testScale
        , testStartScale = testStartScale
        , testEndScale = testEndScale
        , testMaxMemory = testMaxMemory
        , testCompare = Nothing
        , testScaleAxes = LinearAxes
        , testStressWorkers = testStressWorkers
        , testRtsWthreads = testRtsWthreads
        , testGcCheck = testGcCheck
        , testTags = testTags
        , testSeed = testSeed
        , testMaxIterSet = isJust testMaxIterOpt
        , testMaxTimeSet = isJust testMaxTimeOpt
        , testMinTimeSet = isJust testMinTimeOpt
        , testModules = testModules
        , testNames = testNames
        }

seedReader :: ReadM Integer
seedReader = eitherReader $ \s -> case reads s :: [(Integer, String)] of
    [(n, "")] | n >= 0 && n < 2^(63 :: Int) -> Right n
    _ -> Left "Expected a seed in the range 0 to 2^63 - 1"

scaleReader :: ReadM Int
scaleReader = eitherReader $ \s -> case reads s :: [(Integer, String)] of
    [(n, "")] | n > 0 && n <= toInteger (maxBound :: Int) -> Right (fromInteger n)
    _ -> Left "Expected a positive workload scale that fits in an integer"

wthreadsReader :: ReadM Int
wthreadsReader = eitherReader $ \s -> case reads s :: [(Integer, String)] of
    [(n, "")] | n > 0 && n <= toInteger (maxBound :: Int) -> Right (fromInteger n)
    _ -> Left "Expected a positive number of worker threads"

memoryLimitReader :: ReadM MemoryLimit
memoryLimitReader = eitherReader $ \s -> case reads s :: [(Double, String)] of
    [(p, "%")] | not (isNaN p || isInfinite p) && p > 0 && p <= 100 -> Right (MemoryPercent p)
    _ -> case reads s :: [(Integer, String)] of
      [(n, unit)] | n > 0, Just factor <- lookup (map toLower unit) units -> Right (MemoryBytes (n * factor))
      _ -> Left "Expected positive integer bytes (e.g. 2GiB) or a percentage greater than 0 and at most 100%"
  where
    units = [("", 1), ("b", 1), ("kb", 1000), ("mb", 1000^2), ("gb", 1000^3), ("tb", 1000^4),
             ("kib", 1024), ("mib", 1024^2), ("gib", 1024^3), ("tib", 1024^4)]

durationReader :: ReadM Int
durationReader = eitherReader $ \s -> case reads s :: [(Double, String)] of
    [(number, unit)] ->
      let milliseconds = case map toLower unit of
            "ms" -> number
            "s" -> number * 1000
            "m" -> number * 60000
            "h" -> number * 3600000
            _ -> 0
      in if isNaN milliseconds || isInfinite milliseconds || milliseconds < 1
           then Left expected
           else let rounded = round milliseconds :: Integer
                in if rounded > toInteger (maxBound :: Int)
                     then Left "Duration is too large"
                     else Right (fromInteger rounded)
    _ -> Left expected
  where
    expected = "Expected a positive duration such as 250ms, 5s, 2m or 1h (minimum 1ms)"

depOverrideReader :: ReadM (String,String)
depOverrideReader = eitherReader $ \s ->
  case break (== '=') s of
    (name, '=':path) | not (null name) && not (null path) -> Right (name, path)
    _ -> Left "Expected NAME=PATH"

descr               = fullDesc <> progDesc "Compilation and management of Acton source code and projects"
                      <> header "acton - the Acton compiler"

-- main = do
--     f <- parseCmdLine
--     print(f)
data BuildSpecCommand = BuildSpecDump
                      | BuildSpecUpdate FilePath
                      deriving Show

buildSpecCommand :: Parser BuildSpecCommand
buildSpecCommand = hsubparser
    (  command "dump"
          (info (pure BuildSpecDump)
                (progDesc "Dump build spec as JSON to stdout (from Build.act)"))
    <> command "update"
          (info (BuildSpecUpdate <$> argument str (metavar "FILE"))
                (progDesc "Update Build.act using JSON file; override entries present in JSON only"))
    )
