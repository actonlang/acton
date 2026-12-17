-- | Generators: the entries of the generators table of Build.act, whose
-- actors acton build NAME starts.  The actors of these tests write files of
-- the project with the module file and start no program.
module GenerateTests (generatorTests) where

import Control.Monad
import Data.List (isInfixOf, isPrefixOf)
import System.Directory
import System.Exit
import System.FilePath
import System.Process
import qualified System.Timeout as Timeout

import EmbedTests (opened, withServer)
import Test.Tasty
import Test.Tasty.HUnit
import TestProjects
import WatchTests (ActonRun(..), awaitWithin, withActon)

generatorTests :: TestTree
generatorTests = testGroup "generators"
  [ testCase "the actor of a generator runs in the project root" $
      withProject "gen"
          [ ("Build.act", generatorsAct ["\"pages\": (actor=tools.pages, inputs=[\"site/list.txt\"], outputs=[\"pages.txt\", \"acton.txt\"])"])
          , ("src/tools.act", toolsAct [("pages", appends "pages.txt" "made\n" ++ writesActon ++ ["print(\"made pages\")", "env.exit(0)"])])
          ] $ \acton proj -> do
        root <- canonicalizePath proj
        out <- succeeds "a step" acton proj ["build", "pages"]
        assertEqual "the lines of acton build" (lines (unlines
          [ "Generator pages: building the actor tools.pages"
          , "Generator pages: running in " ++ root
          , "made pages"
          ])) (ownLines out)
        assertEqual "what the actor wrote" "made\n" =<< readFile (proj </> "pages.txt")
        -- The variable ACTON holds the acton that runs the generator.
        assertEqual "the value of ACTON in the actor" acton =<< readFile (proj </> "acton.txt")
        -- Every run starts the actor, whether or not anything changed.
        _ <- succeeds "the step again" acton proj ["build", "pages"]
        assertEqual "what the actor wrote in two runs" "made\nmade\n" =<< readFileStrict (proj </> "pages.txt")
        -- --quiet prints none of the lines of acton.
        quiet <- succeeds "a step with --quiet" acton proj ["build", "--quiet", "pages"]
        assertEqual "the output of acton build --quiet pages" "made pages\n" quiet

  , testCase "an actor that ends with another status than 0 stops the run" $
      withProject "gen"
          [ ("Build.act", generatorsAct
              [ "\"a-first\": (actor=tools.first, outputs=[\"made.txt\"]),"
              , "\"b-second\": (actor=tools.second, outputs=[\"second.txt\"])"
              ])
          , ("src/tools.act", toolsAct
              [ ("first", writes "made.txt" "one\n" ++ ["env.exit(3)"])
              , ("second", writes "second.txt" "two\n" ++ ["env.exit(0)"])
              ])
          ] $ \acton proj -> do
        root <- canonicalizePath proj
        (code, out) <- runActon acton proj ["build", "b-second", "a-first"]
        assertEqual out (ExitFailure 1) code
        assertBool out (unlines
          [ "The actor tools.first of the generator a-first in " ++ root </> "Build.act" ++ " ended with exit status 3."
          , "No later generator was run. What the actor wrote or removed is as it left it."
          ] `isInfixOf` out)
        assertEqual "the file that the actor wrote before it ended" "one\n" =<< readFile (proj </> "made.txt")
        assertBool "the generator after the failed one did not run" . not =<< doesFileExist (proj </> "second.txt")

  , testCase "an interrupt stops the run" $
      withProject "gen"
          [ ("Build.act", generatorsAct
              [ "\"a-waits\": (actor=tools.waits, outputs=[\"started.txt\"]),"
              , "\"b-later\": (actor=tools.later, outputs=[\"later.txt\"])"
              ])
            -- The actor waits never ends by itself.
          , ("src/tools.act", toolsAct
              [ ("waits", writes "started.txt" "x\n")
              , ("later", writes "later.txt" "x\n" ++ ["env.exit(0)"])
              ])
          ] $ \acton proj -> do
        -- An interrupt reaches acton and the program of the actor while the
        -- actor runs, as Ctrl-C at a terminal does.  An Acton program that
        -- is interrupted shuts down and exits with status 0, and acton
        -- still ends as a program does that an interrupt ended.
        ended <- withActon acton proj ["build", "a-waits", "b-later"] $ \run -> do
          awaitWithin 600 run "the actor of the first generator" $ do
            exists <- doesFileExist (proj </> "started.txt")
            return (if exists then Just () else Nothing)
          interruptProcessGroupOf (runHandle run)
          result <- Timeout.timeout (60 * 1000000) (waitForProcess (runHandle run))
          case result of
            Just code -> return code
            Nothing   -> do
              output <- runOutput run
              assertFailure ("acton build did not end after an interrupt\n" ++ output)
        assertEqual "the exit code after an interrupt" (ExitFailure (-2)) ended
        assertBool "the generator after the interrupted one did not run" . not =<< doesFileExist (proj </> "later.txt")

  , testCase "an actor whose program cannot be built" $
      withProject "gen"
          [ ("Build.act", generatorsAct
              [ "\"a-missing\": (actor=tools.missing, outputs=[\"a.txt\"]),"
              , "\"b-argument\": (actor=tools.argument, outputs=[\"b.txt\"]),"
              , "\"c-function\": (actor=tools.function, outputs=[\"c.txt\"]),"
              , "\"d-module\": (actor=nomodule.make, outputs=[\"d.txt\"]),"
              , "\"e-own\": (actor=gen.tools.argument, outputs=[\"e.txt\"])"
              ])
          , ("src/tools.act", unlines
              [ "actor argument(env: Env, count: int):"
              , "    action def __startup__():"
              , "        env.exit(0)"
              , ""
              , "def function(env: Env) -> int:"
              , "    return 1"
              ])
          ] $ \acton proj -> do
        root <- canonicalizePath proj
        forM_ [("a-missing", "tools.missing"), ("b-argument", "tools.argument"), ("d-module", "nomodule.make")] $ \(name, actor) -> do
          (code, out) <- runActon acton proj ["build", name]
          assertEqual out (ExitFailure 1) code
          assertBool out (unlines
            [ "The generator " ++ name ++ " in " ++ root </> "Build.act" ++ " is not run: the program that starts its actor was not built."
            , "It starts the actor with"
            , "  " ++ actor ++ "(env)"
            , "The actor of a generator takes env: Env and nothing more."
            ] `isInfixOf` out)
          assertBool ("no actor ran\n" ++ out) (not ("running in" `isInfixOf` out))
        -- A function that takes env can be called as an actor is started.
        function <- fails "a function" acton proj ["build", "c-function"]
        assertBool function (("The generator c-function in " ++ root </> "Build.act" ++ " is not run: tools.function is not an actor.") `isInfixOf` function)
        assertBool ("no actor ran\n" ++ function) (not ("running in" `isInfixOf` function))
        -- A module of the project is written without the name of the
        -- project, as in an entry of derived_modules.
        own <- fails "the name of the project in front" acton proj ["build", "e-own"]
        assertBool own (("The actor gen.tools.argument of the generator e-own in " ++ root </> "Build.act"
                         ++ " names the module gen.tools with the name of its own project in front.\nWrite actor=tools.argument.") `isInfixOf` own)

  , testCase "an output path that names no file after the actor ran" $
      withProject "gen"
          [ ("Build.act", generatorsAct
              [ "\"a-nothing\": (actor=tools.nothing, outputs=[\"made/\"]),"
              , "\"b-dot\": (actor=tools.dot, outputs=[\"dot/\"]),"
              , "\"c-brace\": (actor=tools.nothing, outputs=[\"a{{b}}/\"]),"
              , "\"d-files\": (actor=tools.files, outputs=[\"deep/\", \"deep/below/file.txt\"])"
              ])
          , ("src/tools.act", toolsAct
              [ ("nothing", ["env.exit(0)"])
              , ("dot", writes "dot/.hidden" "x\n" ++ ["env.exit(0)"])
              , ("files", writes "deep/below/file.txt" "x\n" ++ ["env.exit(0)"])
              ])
            -- The directories are there before the actors run.  An output
            -- path that names a directory stands for no file whose name
            -- starts with a dot.
          , ("dot/.keep", "x\n")
          , ("deep/below/.keep", "x\n")
          ] $ \acton proj -> do
        root <- canonicalizePath proj
        -- The message shows an output path as Build.act has it.
        forM_ [("a-nothing", "\"made/\""), ("b-dot", "\"dot/\""), ("c-brace", "\"a{{b}}/\"")] $ \(name, output) -> do
          (code, out) <- runActon acton proj ["build", name]
          assertEqual out (ExitFailure 1) code
          assertBool out (("The actor of the generator " ++ name ++ " in " ++ root </> "Build.act" ++ " ran, and its output path "
                           ++ output ++ " names no file.") `isInfixOf` out)
        void (succeeds "a file below a directory, and a file" acton proj ["build", "d-files"])

  , testCase "the named generators run, a reader after its writer" $
      withProject "gen"
          [ ("Build.act", generatorsAct
              [ "\"a-pages\": (actor=tools.pages, inputs=[\"data/\"], outputs=[\"pages.txt\"]),"
              , "\"b-data\": (actor=tools.listing, outputs=[\"data/\"])"
              ])
          , ("src/tools.act", toolsAct
              [ ("pages", writes "pages.txt" "x\n" ++ appends "order.txt" "a-pages\n" ++ ["env.exit(0)"])
              , ("listing", writes "data/list.txt" "x\n" ++ appends "order.txt" "b-data\n" ++ ["env.exit(0)"])
              ])
          , ("data/.keep", "x\n")
          ] $ \acton proj -> do
        let runs label names expected = do
              removePathForcibly (proj </> "order.txt")
              _ <- succeeds label acton proj ("build" : names)
              assertEqual (label ++ ": the generators that ran, in order") expected . lines =<< readFileStrict (proj </> "order.txt")
        -- a-pages reads data/, which b-data writes, so it runs after
        -- b-data although its name sorts first.
        runs "both" ["a-pages", "b-data"] ["b-data", "a-pages"]
        -- A generator that a named one reads from is not run with it.
        runs "one name" ["a-pages"] ["a-pages"]
        runs "a name twice" ["a-pages", "b-data", "a-pages"] ["b-data", "a-pages"]

  , testCase "the actor of a generator can be in a module of a dependency" $
      withProject "gen"
          [ ("Build.act", buildAct "gen"
              [ "dependencies = {\"lib\": (path=\"lib\")}"
              , "generators = {\"shared\": (actor=lib.make.files, outputs=[\"shared.txt\"])}"
              ])
          , ("lib/Build.act", buildAct "lib" [])
          , ("lib/src/make.act", toolsAct [("files", writes "shared.txt" "from lib\n" ++ ["env.exit(0)"])])
          ] $ \acton proj -> do
        _ <- succeeds "a step" acton proj ["build", "shared"]
        -- The actor runs in the root of the project that has the generator.
        assertEqual "what the actor of the dependency wrote" "from lib\n" =<< readFile (proj </> "shared.txt")

  , testCase "a generator writes the files that a derived module embeds" $
      withProject "gen"
          [ ("Build.act", buildAct "gen"
              [ "derived_modules = {assets: (function=std.build.derive.embed_files, inputs=[\"web/\"], args=(strip=\"web\"))}"
              , "generators = {\"site\": (actor=tools.site, outputs=[\"web/\"])}"
              ])
          , ("src/gen.act", unlines
              [ "import assets"
              , ""
              , "actor main(env):"
              , "    action def __startup__():"
              , "        print(assets.files[\"/index.html\"].decode())"
              , "        env.exit(0)"
              ])
          , ("src/tools.act", toolsAct
              [ ("site", ["fs = file.FS(file.FileCap(env.cap))", "await async fs.mkdir(\"web\")"] ++ writes "web/index.html" "a page" ++ ["env.exit(0)"]) ])
          ] $ \acton proj -> do
        -- Before the generator ran, the derived module has no input files
        -- and the project does not build.  The program of the actor is
        -- built all the same: its module imports no derived module.
        before <- fails "a build before the generator ran" acton proj ["build"]
        assertBool before ("The input path \"web/\" of the entry assets of derived_modules in " `isInfixOf` before)
        _ <- succeeds "the step" acton proj ["build", "site"]
        _ <- succeeds "a build after the generator ran" acton proj ["build"]
        assertEqual "what the program prints" "a page\n" =<< runBinary (proj </> "out/bin/gen")

  , testCase "the actor of a generator uses the derived modules that its module imports" $
      withProject "gen"
          [ ("Build.act", buildAct "gen"
              [ "derived_modules = {"
              , "    greeting: (function=derive.greeting, inputs=[\"data/greeting.txt\"]),"
              , "    unused: (function=derive.greeting, inputs=[\"missing/\"])"
              , "}"
              , "generators = {\"hello\": (actor=tools.hello, outputs=[\"hello.txt\"])}"
              ])
          , ("src/derive.act", unlines
              [ "import std.build.derive as derive"
              , ""
              , "def greeting(inputs: dict[str, derive.InputFile]) -> str:"
              , "    return 'text = \"' + list(inputs.values())[0].read().decode().strip() + '\"\\n'"
              ])
            -- The actor writes the text of the derived module greeting.
          , ("src/tools.act", unlines
              [ "import file"
              , "import greeting"
              , ""
              , "actor hello(env: Env):"
              , "    action def __startup__():"
              , "        f = file.WriteFile(file.WriteFileCap(file.FileCap(env.cap)), \"hello.txt\")"
              , "        await async f.write(greeting.text.encode())"
              , "        await async f.close()"
              , "        env.exit(0)"
              ])
          , ("data/greeting.txt", "hello\n")
          ] $ \acton proj -> do
        first <- succeeds "the step" acton proj ["build", "hello"]
        assertBool ("the function of greeting runs\n" ++ first) ("greeting  Derived by derive.greeting" `isInfixOf` first)
        assertEqual "what the actor wrote" "hello" =<< readFileStrict (proj </> "hello.txt")
        -- An entry that the actor does not need is left alone: the input
        -- path of unused names nothing.
        assertBool "unused is not written" . not =<< doesFileExist (proj </> "out/derived/src/unused.act")
        writeFile (proj </> "data/greeting.txt") "hi\n"
        _ <- succeeds "the step after an input file changed" acton proj ["build", "hello"]
        assertEqual "what the actor wrote after the input file changed" "hi" =<< readFileStrict (proj </> "hello.txt")

  , testCase "a name that is not the name of a generator" $
      withProject "gen"
          [ ("Build.act", buildAct "gen"
              [ "derived_modules = {assets: (function=gen.assets, inputs=[\"web/\"]), layers.*: (function=gen.layers)}"
              , "generators = {"
              , "    \"webui\": (actor=tools.webui, outputs=[\"made.txt\"]),"
              , "    \"docs\": (actor=tools.docs, outputs=[\"docs.txt\"])"
              , "}"
              ])
          ] $ \acton proj -> do
        root <- canonicalizePath proj
        (code, out) <- runActon acton proj ["build", "webui", "web"]
        assertEqual out (ExitFailure 1) code
        assertBool out ((root </> "Build.act" ++ " has no step web. Its generators are: docs, webui.") `isInfixOf` out)
        assertBool ("no program was built\n" ++ out) (not ("building the actor" `isInfixOf` out))
        derived <- fails "the name of a derived module" acton proj ["build", "assets"]
        assertBool derived (("assets is a derived module in " ++ root </> "Build.act" ++ ", not a step.\n"
                             ++ "acton build without a name brings a derived module up to date when the build needs it.") `isInfixOf` derived)
        -- A name with a dot is a file.
        dotted <- fails "a name with a dot" acton proj ["build", "layers.base"]
        assertBool dotted ("Unknown filetype: layers.base" `isInfixOf` dotted)
        -- Steps and files are not mixed.
        mixed <- fails "a step and a file" acton proj ["build", "webui", "src/gen.act"]
        assertBool mixed (("acton build takes the names of steps of Build.act or source files, not both: "
                           ++ "webui is the name of a step and src/gen.act is a file.") `isInfixOf` mixed)
        -- The options that shape a build of the project are refused.
        forM_ [ (["--target", "x86_64-linux-gnu.2.28"], "--target"), (["--watch"], "--watch"), (["--root", "gen.main"], "--root")
              , (["--test", "--db"], "--test, --db"), (["--cgen"], "a flag that shows a pass, --parse to --cgen") ] $ \(args, named) -> do
          refused <- fails "an option that shapes the build of the project" acton proj (["build", "webui"] ++ args)
          assertBool refused (("acton build webui runs steps of Build.act and builds no project, so it takes no " ++ named ++ ".") `isInfixOf` refused)

  , testCase "the help of acton build lists the steps of Build.act" $
      withProject "gen"
          [ ("Build.act", generatorsAct
              [ "\"webui\": (actor=tools.webui, description=\"Build the web UI with npm\", outputs=[\"web/\"]),"
              , "\"db_messages\": (actor=tools.db, outputs=[\"db/\"])"
              ])
          ] $ \acton proj -> do
        (_, out) <- runActon acton proj ["build", "--help"]
        assertBool out (unlines ["Steps in Build.act:", "  db_messages", "  webui        Build the web UI with npm"] `isInfixOf` out)
        -- Completion offers the names of the steps.
        (_, completed, _) <- readCreateProcessWithExitCode (proc acton
                               ["--bash-completion-index", "2", "--bash-completion-word", "acton", "--bash-completion-word", "build", "--bash-completion-word", "we"])
                               { cwd = Just proj } ""
        assertBool completed ("webui" `elem` lines completed)
        -- Without a Build.act the help has no steps.
        (_, elsewhere) <- runActon acton (takeDirectory proj) ["build", "--help"]
        assertBool elsewhere (not ("Steps in Build.act" `isInfixOf` elsewhere))

  , testCase "a project without generators, and a directory without Build.act" $
      withProject "gen" [("Build.act", buildAct "gen" []), ("site/page.txt", "a page\n")] $ \acton proj -> do
        root <- canonicalizePath proj
        (code, out) <- runActon acton proj ["build", "webui"]
        assertEqual out (ExitFailure 1) code
        assertBool out ((root </> "Build.act" ++ " has no step webui. It has no generators.") `isInfixOf` out)
        below <- fails "a directory below the project" acton (proj </> "site") ["build", "webui"]
        assertBool below (("There is no Build.act in " ++ root </> "site" ++ ". " ++ root ++ " has one: run acton build webui there.") `isInfixOf` below)
        outside <- fails "a directory outside any project" acton (takeDirectory proj) ["build", "webui"]
        assertBool outside ("Project config not found in current directory (expected Build.act)" `isInfixOf` outside)

  , testCase "a build runs no generator and checks the table" $
      withProject "gen"
          [ ("Build.act", buildAct "gen"
              [ "dependencies = {\"lib\": (path=\"lib\")}"
              , "generators = {\"made\": (actor=tools.made, outputs=[\"made.txt\"])}"
              ])
          , ("src/gen.act", "actor main(env):\n    action def __startup__():\n        env.exit(0)\n")
          , ("src/tools.act", toolsAct [("made", writes "made.txt" "x\n" ++ ["env.exit(0)"])])
          , ("lib/Build.act", buildAct "lib" ["generators = {\"made\": (actor=tools.made, outputs=[\"made.txt\"])}"])
          , ("lib/src/lib.act", "size = 1\n")
          , ("lib/src/tools.act", toolsAct [("made", writes "made.txt" "x\n" ++ ["env.exit(0)"])])
          ] $ \acton proj -> do
        _ <- succeeds "build" acton proj ["build", "--skip-build"]
        forM_ ["made.txt", "lib/made.txt"] $ \file ->
          assertBool (file ++ " is not written by a build") . not =<< doesFileExist (proj </> file)
        assertBool "a build makes no program of a generator" . not =<< doesPathExist (proj </> "out/generate")
        -- The table of a dependency is checked when a build reads the
        -- Build.act of the dependency.
        writeFiles proj [("lib/Build.act", buildAct "lib" ["generators = {\"made\": (actor=tools.made)}"])]
        dependency <- fails "a generator without outputs in a dependency" acton proj ["build", "--skip-build"]
        assertBool dependency ("Invalid generators at line 3: the generator made has no outputs" `isInfixOf` dependency)
        writeFiles proj [("Build.act", buildAct "gen" ["generators = {\"made\": (actor=tools.made, outputs=[\"out/made.txt\"])}"])]
        forM_ [["build", "--skip-build"], ["build", "made"]] $ \args -> do
          out <- fails "a path in out" acton proj args
          assertBool out (("Failed to parse Build.act in " `isInfixOf` out)
                          && "Invalid generators at line 3: the path \"out/made.txt\" of the generator made is in out" `isInfixOf` out)

  , testCase "the language server runs no generator" $
      withProject "gen"
          [ ("Build.act", generatorsAct ["\"made\": (actor=tools.made, outputs=[\"made.txt\"])"])
          , ("src/gen.act", "size = 1\n")
          , ("src/tools.act", toolsAct [("made", writes "made.txt" "x\n" ++ ["env.exit(0)"])])
          ] $ \_ tmp -> do
        proj <- canonicalizePath tmp
        withServer proj $ \notify published -> do
          opened notify proj ("src" </> "gen.act") "size = 1\n"
          published ("src" </> "gen.act") >>= (@?= [])
        assertBool "the generator did not run" . not =<< doesFileExist (proj </> "made.txt")
        assertBool "the language server makes no program of a generator" . not =<< doesPathExist (proj </> "out/generate")
  ]


-- Projects -----------------------------------------------------------------------------------------

-- | The Build.act of the project gen with a generators table that has the
-- given lines between its braces.
generatorsAct :: [String] -> String
generatorsAct entries = buildAct "gen" (["generators = {"] ++ map ("    " ++) entries ++ ["}"])

-- | The source of a module with one actor for each name, which takes env
-- and has the given lines in its __startup__ method.
toolsAct :: [(String, [String])] -> String
toolsAct actors = unlines (["import file", ""] ++ concat
    [ ["actor " ++ name ++ "(env: Env):", "    action def __startup__():"] ++ map ("        " ++) body ++ [""] | (name, body) <- actors ])

-- | The lines of an actor that write a file with the given content, and
-- wait until it is written.  The path is relative to the directory in which
-- the actor runs.
writes :: FilePath -> String -> [String]
writes = writeLines ""

-- | The lines of an actor that add the given content at the end of a file.
appends :: FilePath -> String -> [String]
appends = writeLines ", append=True"

writeLines :: String -> FilePath -> String -> [String]
writeLines mode path content =
    [ "f = file.WriteFile(file.WriteFileCap(file.FileCap(env.cap)), " ++ show path ++ mode ++ ")"
    , "await async f.write(" ++ show content ++ ".encode())"
    , "await async f.close()"
    ]

-- | The lines of an actor that write the value of the variable ACTON to the
-- file acton.txt.
writesActon :: [String]
writesActon =
    [ "acton = env.vars.getenv(\"ACTON\")"
    , "g = file.WriteFile(file.WriteFileCap(file.FileCap(env.cap)), \"acton.txt\")"
    , "await async g.write((acton if acton is not None else \"\").encode())"
    , "await async g.close()"
    ]

-- | The lines that acton build and the actors wrote, without the line
-- of the fetch of the dependencies, which a build prints too.
ownLines :: String -> [String]
ownLines = filter (not . ("Resolving dependencies" `isPrefixOf`)) . lines
