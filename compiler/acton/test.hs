{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
import Control.Monad
import Data.Bits ((.&.))
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.List
import Data.List.Split
import Data.Maybe (catMaybes, listToMaybe, maybeToList)
import Data.IORef (modifyIORef, newIORef, readIORef)
import Data.Ord
import Data.Time.Clock.POSIX
import qualified Data.Aeson as Ae
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy.Char8 as LBS

import Control.Exception (bracket, catch, finally, onException, IOException)
import System.Directory
import System.Directory.Recursive
import System.Environment (getEnvironment, lookupEnv)
import System.Exit
import System.FilePath
import System.FilePath.Posix
import System.IO (IOMode(..), withBinaryFile)
import System.Process
import System.TimeIt
import Control.Concurrent (threadDelay)
import qualified System.IO as IO
import qualified System.Posix.Files as PF
import qualified System.Posix.IO as PIO
import qualified System.Posix.IO.ByteString as PIOB
import qualified System.Posix.Signals as PS
import qualified System.Posix.Terminal as PT
import System.IO.Temp (withSystemTempDirectory)
import qualified System.Info
import qualified System.Timeout

import Test.Tasty
import Test.Tasty.ExpectedFailure
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit

import qualified PkgCommands
import qualified Acton.BuildSpec as BuildSpec
import qualified Data.Map as M
import qualified Acton.CommandLineParser as C
import qualified Acton.Fingerprint as Fingerprint
import qualified Options.Applicative as OA
import qualified Paths_acton
import qualified Repl
import qualified WatchTests
import qualified EmbedTests
import qualified DerivedTests
import qualified GenerateTests
import qualified ServerTests
import qualified PerfTests
import qualified TestOutputTests
import qualified TestRetry
import qualified ZigProgressTests
import qualified PerfScalingTests
import qualified TestGolden
import TestProjects (ownHome)
import qualified TestProjects as Projects

-- The default is to build and run each test program with the expectation that
-- both compilation and running the program is successful as determined by exit
-- status of 0. If a test is expected to fail compilation, it should be named
-- __bf.act (for Build Failure). If a test is expected to fail at run time, name
-- the file with __rf.act (for Run Failure).

main = do
#if defined(darwin_HOST_OS)
    let segfault_exitcode = (ExitFailure (-11))
#else
    let segfault_exitcode = (ExitFailure 139)
#endif
    builtinsAutoTests <- createAutoTests "Builtins auto" "../../test/builtins_auto"
    coreLangAutoTests <- createAutoTests "Core language auto" "../../test/core_lang_auto"
    dbAutoTests <- createAutoTests "DB auto" "../../test/db_auto"
    exampleTests <- createTests "Examples" "../../examples" False [] (testBuild "" ExitSuccess)
    regressionTests <- createAutoTests "Regression auto" "../../test/regression_auto"
    regressionSegfaultTests <- createTests "Regression segfaults" "../../test/regression_segfault" False [] (testBuild "" ExitSuccess)
    rtsAutoTests <- createAutoTests "RTS auto" "../../test/rts_auto"
    stdlibAutoTests <- createAutoTests "stdlib auto" "../../test/stdlib_auto"
    syntaxErrorAutoTests <- createGoldenErrorAutoTests "syntax errors" "test/syntaxerrors" ""
    typeErrorAutoTests <- createGoldenErrorAutoTests "type errors" "test/typeerrors" ""
    -- Root actor errors come after type checking, so --quiet keeps the
    -- progress lines of the passes that ran out of the golden output.
    rootErrorAutoTests <- createGoldenErrorAutoTests "root actor errors" "test/rooterrors" "--quiet"
    embedErrorTests <- EmbedTests.embedErrorTests
    actions <- lookupEnv "GITHUB_ACTIONS"
    check <- checkerMode
    -- A write-barrier report must fail CI even if it is intermittent.
    let runTests = if actions == Just "true" && not check then TestRetry.defaultMainWithRetry else defaultMain
    runTests $ localOption timeout $ testGroup "Tests" $
      [ builtinsAutoTests
      , coreLangAutoTests
      , coreLangTests
      , dbAutoTests
      , compilerTests
      , actonProjTests
      , actonRootArgTests
      , actonRunTests
      , exampleTests
      , benchgameTests
      , regressionTests
      , regressionSegfaultTests
      , rtsAutoTests
      , rtsTests
      , stdlibTests
      , stdlibAutoTests
      , syntaxErrorAutoTests
      , typeErrorAutoTests
      , rootErrorAutoTests
      , embedErrorTests
      , EmbedTests.embedServerTests
      , EmbedTests.embedProgramTests
      , EmbedTests.embedChangedTests
      , parseFlagTests
      , WatchTests.watchTriggerTests
      , WatchTests.watchProcessTests
      , DerivedTests.derivedModuleTests
      , GenerateTests.generatorTests
      , ServerTests.serverTests
      , PerfTests.perfTests
      , TestOutputTests.testOutputTests
      , ZigProgressTests.zigProgressTests
      , PerfScalingTests.scaleOptionTests
      , PerfScalingTests.scaleTests
      , PerfScalingTests.perfMemoryTests
      , crossCompileTests
      , pkgCliTests
      , archiveDependencyTests
      , testGroup "live performance" [PerfTests.perfIntegrationTests, PerfScalingTests.scaleIntegrationTests]
      ]
  where timeout :: Timeout
        timeout = mkTimeout (30*60*1000000)
        -- this normally doesn't take long on a local machine but in GitHub
        -- Actions CI, in particular the MacOS workers can be really slow so it
        -- has taken longer than 3 minutes, thus the rather lengthy timeout

coreLangTests =
  testGroup "Core language"
  [
    testCase "async context" $ do
        (returnCode, cmdOut, cmdErr) <- buildAndRun "" "" "../../test/core_lang/async-context.act"
        assertEqual "should compile" ExitSuccess returnCode
        assertEqual "should see 2 pongs" "pong\npong\n" cmdOut
  ]

-- Run every .act file in each benchmark directory against each listed case.
-- The cases come from actonlang/Programming-Language-Benchmarks (bench/bench.yaml)
-- except for matrixmult, which comes from attractivechaos/plb2.
-- As in PLB, the output matches when it equals the expected output apart
-- from trailing whitespace. The input of knucleotide and regex-redux is the
-- output of fasta, as in that repository's in.zip.
benchgameTests =
  testGroup "Benchmark programs"
  [ benchgame "binarytrees"      noInput [("6", "6_out"), ("10", "10_out")]
  , benchgame "coro-prime-sieve" noInput [("100", "100_out"), ("200", "200_out")]
  , benchgame "edigits"          noInput [("227", "227_out"), ("1000", "1000_out")]
  , benchgame "fannkuch-redux"   noInput [("7", "7_out"), ("10", "10_out")]
  , benchgame "helloworld"       noInput [("T_T", "T_T_out"), ("QwQ", "QwQ_out")]
  , benchgame "http-server"      noInput [("10", "10_out"), ("50", "50_out")]
  , benchgame "json-serde"       (copyInput "json-serde" "sample.json")
                                 [("sample 10", "sample_10_out")]
  , benchgame "lru"              noInput [("10 1000", "10_1000_out"), ("77 7777", "77_7777_out"),
                                          ("100 10000", "100_10000_out")]
  , benchgame "mandelbrot"       noInput [("1", "1_out"), ("200", "200_out"), ("500", "500_out")]
  , benchgame "matrixmult"       noInput [("1500", "1500_out")]
  , benchgame "merkletrees"      noInput [("9", "9_out"), ("10", "10_out")]
  , benchgame "nbody"            noInput [("1000", "1000_out"), ("10000", "10000_out")]
  , benchgame "nsieve"           noInput [("4", "4_out"), ("5", "5_out")]
  , benchgame "pidigits"         noInput [("27", "27_out"), ("30", "30_out")]
  , benchgame "secp256k1"        noInput [("1", "1_out"), ("10", "10_out")]
  , benchgame "spectral-norm"    noInput [("100", "100_out")]
  , sequentialTestGroup "fasta and its readers" AllSucceed
    [ benchgame "fasta"          noInput [("1000", "1000_out")]
    , benchgame "knucleotide"    (fastaInput "25000") [("25000_in", "25000_out")]
    , benchgame "regex-redux"    (fastaInput "25000") [("25000_in", "25000_out")]
    ]
  ]
  where
    dir name = "../../test/perf-benchgames" </> name

    programs name = sort . filter ((== ".act") . takeExtension) <$> listDirectory (dir name)

    -- Build each program once, then run each case in a fresh directory that
    -- holds only the input files the program reads.
    benchgame name prepare cases =
      testCase name $ do
        srcs <- programs name
        assertBool (dir name ++ " should hold at least one .act program") (not (null srcs))
        forM_ srcs $ \src -> do
          testBuildThing "" ExitSuccess False (dir name </> src)
          exe <- canonicalizePath (dir name </> dropExtension src)
          forM_ cases $ \(args, outFile) -> do
            expected <- readFile (dir name </> outFile)
            withSystemTempDirectory ("benchgame-" ++ name) $ \wd -> do
              prepare wd
              (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc exe (words args)){ cwd = Just wd } ""
              let run = name </> src ++ " " ++ args
              assertEqual (run ++ " should exit with 0, stderr:\n" ++ cmdErr) ExitSuccess returnCode
              assertEqual (run ++ " output should match " ++ outFile) (trimEnd expected) (trimEnd cmdOut)

    trimEnd = dropWhileEnd isSpace

    noInput _ = return ()

    copyInput name file wd = copyFile (dir name </> file) (wd </> file)

    -- The input comes from the first fasta program. The fasta case checks
    -- every fasta program against the expected output.
    fastaInput n wd = do
      src : _ <- programs "fasta"
      fasta <- canonicalizePath (dir "fasta" </> dropExtension src)
      (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc fasta [n]) ""
      assertEqual ("fasta " ++ n ++ " should exit with 0, stderr:\n" ++ cmdErr) ExitSuccess returnCode
      writeFile (wd </> (n ++ "_in")) cmdOut

fixedArrayWitnessTests :: TestTree
fixedArrayWitnessTests = testGroup "fixedarray extension matching"
  [ reject "keeps a quantified length abstract" missing $
      eight ++ ["def tag[N](x: FixedArray[N, float]) -> int:", "    return x.mark()"]
  , reject "does not infer an unknown length from one extension" missing $
      eight ++ ["def zeros[N]() -> FixedArray[N, float]:", "    return FixedArray()"
               , "def tag() -> int:", "    return zeros().mark()"]
  , reject "duplicate" overlap (eight ++ eight)
  , reject "generic before concrete" overlap (floats ++ eight)
  , reject "concrete before generic" overlap (eight ++ floats)
  -- Neither pattern contains the other. Both apply at [4, float].
  , reject "intersecting patterns" overlap (four ++ floats)
  , reject "intersecting patterns reversed" overlap (floats ++ four)
  ]
  where
    missing = "Attribute not found mark"
    overlap = "Extension already exists"
    eight = extension "FixedArray[8, float]"
    floats = extension "FixedArray[N, float]"
    four = extension "[A(ArrayElement)] => FixedArray[4, A]"
    extension receiver = ["extension " ++ receiver ++ "(Marker):"
                         , "    def mark(self) -> int:", "        return 1"]
    reject label diagnostic decls = testCase label $
      withSystemTempDirectory "acton-witness" $ \tmp -> do
        let src = tmp </> "witness.act"
        writeFile src $ unlines $
          ["from std.fixedarray import FixedArray", "protocol Marker:", "    mark: () -> int"] ++ decls
        (code, out, err) <- buildThing "--skip-build --color never" src
        assertEqual (out ++ err) (ExitFailure 1) code
        assertBool (out ++ err) (diagnostic `isInfixOf` (out ++ err))

compilerTests =
  testGroup "compiler tests"
  [
    testCase "target native" $ do
        testBuild "--target native" ExitSuccess False "test/project/simple"
  , testCase "actor attributes retain declaration order" $
      forM_ [("deferred", ""), ("eager", "--no-dbp")] $ \(mode, flags) ->
        withSystemTempDirectory ("acton-attribute-order-" ++ mode) $ \tmp -> do
          let fixture = "../../test/regression_auto/actor_parameter_members"
              check header actor expected = do
                text <- readFile (tmp </> "out/types/proj" </> header)
                let start = "struct projQ_" ++ actor ++ " {"
                    body = takeWhile (/= "};") $ drop 1 $ dropWhile (/= start) $ lines text
                    fields = map (dropWhile (== ' ')) body
                assertBool ("missing " ++ start) (not $ null body)
                assertBool (mode ++ " " ++ actor ++ " keeps normalization temporaries local")
                  (not $ any (" N_" `isInfixOf`) fields)
                assertEqual (mode ++ " " ++ actor ++ " field order")
                  expected (filter (`elem` expected) fields)
              parentFields = map (\n -> "B_str " ++ n ++ ";") ["first", "middle", "later", "last"]
          createDirectoryIfMissing True (tmp </> "src")
          forM_ ["Build.act", "src/provider.act", "src/actor_parameter_members.act",
                 "src/native_provider.act", "src/native_provider.ext.c"] $ \file ->
            copyFile (fixture </> file) (tmp </> file)
          testBuild ("--skip-build " ++ flags) ExitSuccess False tmp
          check "provider.h" "providerQ_Ordered" parentFields
          check "provider.h" "providerQ_LocalOrdered" (parentFields ++ ["B_str own;"])
          check "actor_parameter_members.h" "actor_parameter_membersQ_ImportedOrdered"
            (parentFields ++ ["B_str own;"])
          let nativeFields = map (\n -> "B_str " ++ n ++ ";") ["a", "b", "_unread", "c"]
          check "native_provider.h" "native_providerQ_Native" nativeFields
          check "native_provider.h" "native_providerQ_LocalNative" (nativeFields ++ ["B_str own;"])
          check "actor_parameter_members.h" "actor_parameter_membersQ_ImportedNative"
            (nativeFields ++ ["B_str own;"])
          -- Rebuild only the importer against the cached provider interface.
          appendFile (tmp </> "src/actor_parameter_members.act") "\n_cache_probe = 1\n"
          testBuild ("--skip-build " ++ flags) ExitSuccess False tmp
          check "actor_parameter_members.h" "actor_parameter_membersQ_ImportedOrdered"
            (parentFields ++ ["B_str own;"])
          check "actor_parameter_members.h" "actor_parameter_membersQ_ImportedNative"
            (nativeFields ++ ["B_str own;"])
  , testCase "actor witness storage follows solved usage" $
      forM_ [("deferred", ""), ("eager", "--no-dbp")] $ \(mode, flags) ->
        withSystemTempDirectory ("acton-witness-placement-" ++ mode) $ \tmp -> do
          let fixture = "../../test/regression_auto/actor_witness_placement"
              check header actor stored captured = do
                text <- readFile (tmp </> "out/types/actor_witness_placement" </> header)
                let start = "struct actor_witness_placementQ_" ++ actor ++ " {"
                    body = takeWhile (/= "};") $ drop 1 $ dropWhile (/= start) $ lines text
                assertBool ("missing " ++ start) (not $ null body)
                assertEqual (mode ++ " " ++ actor ++ " stored witnesses") stored
                  (length $ filter ("G_witness_field;" `isInfixOf`) body)
                assertEqual (mode ++ " " ++ actor ++ " captured parameters") captured
                  (length $ filter ("G_capture;" `isInfixOf`) body)
          createDirectoryIfMissing True (tmp </> "src")
          forM_ ["Build.act", "src/provider.act", "src/actor_witness_placement.act"] $ \file ->
            copyFile (fixture </> file) (tmp </> file)
          testBuild ("--skip-build " ++ flags) ExitSuccess False tmp
          forM_ [("Keyed",1,0), ("Checker",1,0), ("InitialOnly",0,0),
                 ("InitialKey",0,0), ("Direct",0,1), ("KeyedSuper",2,0), ("InitialSuper",0,0)] $ \(actor,stored,captured) ->
            check "provider.h" ("providerQ_" ++ actor) stored captured
          check "actor_witness_placement.h" "actor_witness_placementQ_CheckerChild" 1 0
          check "actor_witness_placement.h" "actor_witness_placementQ_DirectChild" 0 1
          appendFile (tmp </> "src/actor_witness_placement.act") "\n_cache_probe = 1\n"
          testBuild ("--skip-build " ++ flags) ExitSuccess False tmp
          check "actor_witness_placement.h" "actor_witness_placementQ_CheckerChild" 1 0
          check "actor_witness_placement.h" "actor_witness_placementQ_DirectChild" 0 1
  , testCase "mixed dots in qualified name" $ do
        (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (shell $ "rm -rf ../../test/compiler/mixed-dots/out") ""
        testBuild "" ExitSuccess False "../../test/compiler/mixed-dots/"
        testBuild "" ExitSuccess False "../../test/compiler/mixed-dots/"
  , testCase "sub-modules and dashes" $ do
        (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (shell $ "rm -rf ../../test/compiler/subdash/out") ""
        testBuild "" ExitSuccess False "../../test/compiler/subdash/"
        testBuild "" ExitSuccess False "../../test/compiler/subdash/"
  , testCase "module lookup exact imports" $ do
        (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (shell $ "rm -rf ../../test/compiler/module_lookup/out") ""
        testBuild "--skip-build" ExitSuccess False "../../test/compiler/module_lookup/"
  , testCase "unboxed bool inherited method slot" $ do
        let proj = "../../test/compiler/unbox_bool_method_slot"
        cleanOut proj
        testBuild "" ExitSuccess False proj
        (returnCode, _cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc "./out/bin/main" []){ cwd = Just proj } ""
        assertEqual ("unboxed bool method slot binary should run: " ++ cmdErr) ExitSuccess returnCode
  , testCase "protocol generic receiver uses most specific extension" $ do
        withSystemTempDirectory "acton-protocol-specificity" $ \tmp -> do
          let src = tmp </> "protocol_generic_specificity.act"
          copyFile "../../test/regression_auto/protocol_generic_specificity.act" src
          copyFile "../../test/regression_auto/protocol_generic_specificity.ext.c"
            (tmp </> "protocol_generic_specificity.ext.c")
          testBuild "--jobs 2" ExitSuccess False src
          (code, out, err) <- runThing "" src
          assertEqual ("protocol receiver test should run: " ++ err) ExitSuccess code
          assertEqual "point3 should use its own extension" "(4,7)\n(5,6,7)\n" out
  , testCase "variadic print uses Show evidence and preserves output" $ do
        withSystemTempDirectory "acton-show-bool-print" $ \tmp -> do
          let src = tmp </> "show_bool_print.act"
          copyFile "../../test/regression_auto/show_bool_print.act" src
          copyFile "../../test/regression_auto/show_bool_print.ext.c" (tmp </> "show_bool_print.ext.c")
          testBuild "--jobs 2" ExitSuccess False src
          (code, out, err) <- runThing "" src
          assertEqual "printing should succeed" ExitSuccess code
          assertEqual "stdout uses each argument's Show policy" (concat
            [ "\n", "7 hello None True 2.5\n"
            , "item 3 [Item(4)] (Item(5), 6)\n"
            , "item 7|tail!\n", "item 8 [Item(8)] (Item(8), None)\n"
            , "star item 9\n", "one\0two\n", "True|True|True\n", "item 12\n"
            , "tick1|tick2\n", "item 1 item 2\n" ]) out
          assertEqual "stderr uses the same Show policies" "error item 10\n" err
  , testCase "Show and Bool slots exist only in protocol tables" $ do
        withSystemTempDirectory "acton-show-bool-slots" $ \tmp -> do
          let src = tmp </> "show_bool_slots.act"
          copyFile "../../test/regression_auto/show_bool_slots.act" src
          copyFile "../../test/regression_auto/show_bool_slots.ext.c" (tmp </> "show_bool_slots.ext.c")
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf "show_bool_slotsQ_conditional_raise (") (lines generated)
              beforeFailure = takeWhile (not . isInfixOf "if (") (lines body)
          assertBool "a failed check retains the concrete Show implementation"
            ("ShowD_DetailG_new" `isInfixOf` body && "$exceptionShow(" `isInfixOf` body)
          assertBool "successful checks do not construct diagnostic evidence"
            (not $ any (isInfixOf "G_new(") beforeFailure)
          testBuild "--jobs 2" ExitSuccess False src
          (runCode, out, runErr) <- runThing "" src
          assertEqual ("protocol layout/evidence tests should succeed: " ++ out ++ runErr) ExitSuccess runCode
  , testCase "KeyError retains key Show evidence through native lookup and serialization" $ do
        withSystemTempDirectory "acton-keyerror-show" $ \tmp -> do
          let src = tmp </> "keyerror_show.act"
          copyFile "../../test/regression_auto/keyerror_show.act" src
          copyFile "../../test/regression_auto/keyerror_show.ext.c" (tmp </> "keyerror_show.ext.c")
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("keyerror_showQ_" ++ name ++ " (")) (lines generated)
          forM_ [("direct_lookup", "B_dict_base_getitem("), ("frozen_lookup", "B_idict_getitem(")] $ \(name, native) -> do
            let c = body name
            assertBool (name ++ " passes key Show to the native lookup")
              (native `isInfixOf` c && "W_ShowD_K" `isInfixOf` c)
            assertBool (name ++ " avoids allocating or dispatching on Mapping")
              (not $ any (`isInfixOf` c) ["G_new", "$class->", "B_Mapping", "B_IMapping"])
          assertBool "generic indexing keeps protocol dispatch"
            ("$class->__getitem__" `isInfixOf` body "generic_lookup")
          testBuild "--jobs 2" ExitSuccess False src
          (runCode, out, runErr) <- runThing "" src
          assertEqual ("KeyError tests should succeed: " ++ out ++ runErr) ExitSuccess runCode
  , testCase "typed Show/Bool conversions preserve native and generic paths" $ do
        withSystemTempDirectory "acton-show-bool-conversions" $ \tmp -> do
          let src = tmp </> "show_bool_conversions.act"
          copyFile "../../test/regression_auto/show_bool_conversions.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("show_bool_conversionsQ_" ++ name ++ " (")) (lines generated)
          forM_ ["raw_int", "raw_float", "raw_str", "raw_tuple", "raw_dict"] $ \name -> do
            let c = body name
            assertBool (name ++ " should have a generated body") (not $ null c)
            assertBool (name ++ " must not box its truth result or dispatch on a witness")
              (not $ any (`isInfixOf` c) ["toB_int(", "toB_float(", "toB_bool(", "$class->", "G_new("])
          assertBool "tuple truth uses the native size test" ("B_tuple_bool(" `isInfixOf` body "raw_tuple")
          assertBool "dict truth uses its native worker" ("B_dict_bool(" `isInfixOf` body "raw_dict")
          assertBool "inherited default rendering calls the shared native default"
            ("B_valueD___str__(" `isInfixOf` body "inherited_display")
          assertBool "generic truth retains the supplied Bool witness"
            ("$class->__bool__" `isInfixOf` body "truth")
          assertBool "source logical operators no longer use the legacy class-slot macros"
            (not $ any (`isInfixOf` generated) ["$AND(", "$OR(", "$NOT("])
  , testCase "builtin Show/Bool scalar witnesses remain static" $ do
        withSystemTempDirectory "acton-show-bool-builtins" $ \tmp -> do
          let src = tmp </> "show_bool_builtins.act"
          copyFile "../../test/regression_auto/show_bool_builtins.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          forM_ ["int", "i32", "i16", "i8", "u64", "u32", "u16", "u8", "u1"
                ,"bigint", "float", "bool", "complex", "str", "bytes", "bytearray"
                ,"slice", "range", "hasher", "bitarray", "bitset"] $ \typ ->
            forM_ ["Show", "Bool"] $ \protocol -> do
              let name = "B_" ++ protocol ++ "D_" ++ typ
              assertBool (name ++ " should use its static witness")
                ((name ++ "G_witness") `isInfixOf` generated)
              assertBool (name ++ " should not allocate a scalar witness")
                (not ((name ++ "G_new(") `isInfixOf` generated))
  , testCase "inherited Show/Bool defaults use static root witnesses" $ do
        withSystemTempDirectory "acton-show-bool-inherited" $ \tmp -> do
          let src = tmp </> "show_bool_inherited_defaults.act"
          copyFile "../../test/regression_auto/show_bool_inherited_defaults.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          forM_ ["ShowD_value", "BoolD_value", "ShowD_object", "BoolD_object"] $ \name -> do
            assertBool (name ++ " should use the static witness")
              (("B_" ++ name ++ "G_witness") `isInfixOf` generated)
            assertBool (name ++ " should not allocate a root witness")
              (not (("B_" ++ name ++ "G_new(") `isInfixOf` generated))
  , testCase "inherited Show/Bool overrides load from cached interfaces" $ do
        withSystemTempDirectory "acton-show-bool-interfaces" $ \tmp -> do
          let project = "show_bool_interfaces"
              fp = Fingerprint.formatFingerprint $ Fingerprint.updateFingerprintPrefix
                     (Fingerprint.fingerprintPrefixForName project) 1
              provider = tmp </> "src/provider.act"
              plain = unlines ["class Example:", "    def __init__(self):", "        pass"]
              custom = plain ++ unlines
                [ "extension Example(Show):"
                , "    def __str__(self) -> str:", "        return \"custom\""
                , "    def __repr__(self) -> str:", "        return \"Example()\""
                , "extension Example(Bool):"
                , "    def __bool__(self) -> bool:", "        return False" ]
              build label = do
                (code,out,err) <- buildThing "--skip-build --jobs 2 --verbose" tmp
                assertEqual (label ++ ":\n" ++ out ++ err) ExitSuccess code
                pure out
              consumerCode = do
                c <- BC.unpack <$> BS.readFile (tmp </> "out/types" </> project </> "consumer.c")
                let inc = tmp </> "out/types" </> project </> "consumer.closures.inc"
                exists <- doesFileExist inc
                support <- if exists then BC.unpack <$> BS.readFile inc else pure ""
                pure (c ++ support)
          createDirectoryIfMissing True (tmp </> "src")
          writeFile (tmp </> "Build.act") $ unlines
            [ "name = \"" ++ project ++ "\"", "fingerprint = " ++ fp ]
          writeFile provider plain
          writeFile (tmp </> "src/consumer.act") $ unlines
            [ "import provider"
            , "def keep[A(Show, Bool)](x: A) -> A:", "    return x"
            , "def retain(x: provider.Example) -> provider.Example:", "    return keep(x)"
            , "def display(x: provider.Example) -> str:", "    return Show.__str__(x)"
            , "def truth(x: provider.Example) -> bool:", "    return Bool.__bool__(x)" ]
          writeFile (tmp </> "src/main.act") $ unlines
            [ "import consumer", "import provider", "actor main(env):"
            , "    action def __startup__():"
            , "        item = provider.Example()", "        consumer.retain(item)"
            , "        print(consumer.display(item))", "        print(consumer.truth(item))"
            , "        env.exit(0)" ]
          _ <- build "inherited defaults"
          cached <- build "cached interfaces"
          assertBool "the consumer should reuse its cached interface"
            ("Fresh consumer: using cached .tydb" `isInfixOf` cached)
          defaults <- consumerCode
          assertBool "initially the consumer uses the value default"
            ("B_ShowD_valueG_witness" `isInfixOf` defaults)
          writeFile provider custom
          -- Instance-set invalidation is a separate incremental-build issue.
          -- Recheck this consumer explicitly; the test here verifies lookup
          -- from a provider whose changed interface has already been cached.
          _ <- build "export explicit overrides"
          appendFile (tmp </> "src/consumer.act") "\n# Recheck cached explicit overrides.\n"
          changed <- build "import cached explicit overrides"
          assertBool "the explicit implementations should come from a cached provider"
            ("Fresh provider: using cached .tydb" `isInfixOf` changed)
          overrides <- consumerCode
          assertBool "the consumer should use the explicit implementation"
            ("providerQ_ShowD_ExampleG_new" `isInfixOf` overrides)
          writeFile provider plain
          _ <- build "export restored inherited defaults"
          appendFile (tmp </> "src/consumer.act") "\n# Recheck cached inherited defaults.\n"
          restored <- build "import cached inherited defaults"
          assertBool "the restored defaults should come from a cached provider"
            ("Fresh provider: using cached .tydb" `isInfixOf` restored)
          final <- consumerCode
          assertBool "removing overrides should restore the inherited implementation"
            ("B_ShowD_valueG_witness" `isInfixOf` final &&
             not ("providerQ_ShowD_ExampleG_new" `isInfixOf` final))
  , testCase "isinstance on scalars without a class walk" $ do
        withSystemTempDirectory "acton-scalar-isinstance" $ \tmp -> do
          let src = tmp </> "scalar_isinstance.act"
          copyFile "../../test/regression_auto/scalar_isinstance.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ err) ExitSuccess code
          let walks = filter ("$ISINSTANCE" `isInfixOf`) (lines generated)
          assertEqual "class walks in the generated C" [] walks
  , testCase "builtin len and append eliminate concrete witness arguments" $ do
        withSystemTempDirectory "acton-builtin-len-append" $ \tmp -> do
          let src = tmp </> "builtin_len_append.act"
          copyFile "../../test/regression_auto/builtin_len_append.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("builtin_len_appendQ_" ++ name ++ " (")) (lines generated)
              workers = [ ("list_length", "B_list_base_len"), ("ilist_length", "B_ilist_len")
                        , ("dict_length", "$dictD_U__len"), ("idict_length", "$idictD_U__len")
                        , ("set_length", "$setD_U__len"), ("iset_length", "$isetD_U__len")
                        , ("str_length", "B_str_len"), ("bytes_length", "B_bytes_len")
                        , ("bytearray_length", "B_bytearray_len"), ("bitset_length", "$bitsetD_U__len")
                        , ("array_length", "$arrayD_U__len"), ("bitarray_length", "$bitarrayD_U__len")
                        , ("append_value", "B_list_base_append") ]
          forM_ workers $ \(name, worker) -> do
            let c = body name
            assertBool (name ++ " should call its witness-free worker") (worker `isInfixOf` c)
            assertBool (name ++ " should not call generic len or append")
              (not ("B_len" `isInfixOf` c || "$class->append" `isInfixOf` c))
          assertBool "generic Collection should retain len dispatch" ("B_len" `isInfixOf` body "generic_length")
          assertBool "generic Sequence should retain append dispatch" ("$class->append" `isInfixOf` body "generic_append")
  , fixedArrayWitnessTests
  , testCase "numeric specialisation preserves the generic entry and checked loops" $ do
        withSystemTempDirectory "acton-specialise" $ \tmp -> do
          let src = tmp </> "src"
              types = tmp </> "out/types/numeric"
              readOutput file = BC.unpack <$> BS.readFile (types </> file)
              fp = Fingerprint.formatFingerprint $ Fingerprint.updateFingerprintPrefix
                     (Fingerprint.fingerprintPrefixForName "numeric") 1
          createDirectory src
          writeFile (tmp </> "Build.act") $ unlines ["name = \"numeric\"", "fingerprint = " ++ fp]
          forM_ ["main.act", "kernels.act", "kernels.ext.c", "selection.act", "selection.ext.c",
                 "division.act", "division.ext.c", "steps.act", "steps.ext.c"] $ \file ->
            copyFile ("test/project/specialisation/src" </> file) (src </> file)
          forM_ ["c","zig"] $ \backend -> do
            testBuildThing ("--fast --loop-backend=" ++ backend) ExitSuccess False tmp
            header <- readOutput "kernels.h"
            c <- readOutput "kernels.c"
            caller <- readOutput "main.c"
            selected <- readOutput "selection.c"
            division <- readOutput "division.c"
            steps <- readOutput "steps.c"
            let both = ["int","float"]
                checkSelection modName source (name,expected) = do
                  let prefix = "numericQ_" ++ modName ++ "Q_"
                      entry = unlines $ takeWhile (/= "}") $ dropWhile
                        (not . isInfixOf (prefix ++ name ++ " (")) (lines source)
                  assertBool (name ++ " must be present") (not (null entry))
                  forM_ both $ \ty -> do
                    let worker = prefix ++ "U_" ++ ty ++ "_worker_" ++ name
                        wanted = ty `elem` expected
                    assertEqual (worker ++ " declaration") wanted ((worker ++ " (") `isInfixOf` source)
                    assertEqual (worker ++ " dispatch") wanted ((worker ++ "(") `isInfixOf` entry)
            mapM_ (checkSelection "selection" selected)
              [ ("power",both), ("different",both), ("overwrite",both), ("column",both)
              , ("nested_arg",both), ("pick",["float"])
              , ("unrelated",[]), ("forwarding",[]), ("after_loop",[])
              , ("indirect",[]), ("twice",[]), ("ratio",both), ("no_element",[])
              , ("plain",both), ("copy_n",both), ("contains",both), ("count_below",both)
              , ("subtract",both), ("ordered",both), ("decrement",both) ]
            mapM_ (checkSelection "steps" steps)
              [ ("fold",both), ("accumulate",both), ("forwarded",[]), ("squared",[]) ]
            mapM_ (checkSelection "division" division)
              [ ("sum_ratios",both), ("divide_into",both), ("above",both)
              , ("normalise",["float"]), ("repeated",["float"]), ("other_result",[]) ]
            forM_ both $ \ty ->
              assertBool ("guard uses the " ++ ty ++ " division witness")
                (("W_DivD_A == (void *)B_DivD_" ++ ty ++ "G_witness") `isInfixOf` division)
            assertBool "integer true division uses the checked float-returning helper"
              ("int_DIV(" `isInfixOf` division)
            forM_ ["B_IntegralD_int", "B_RealFloatD_float"] $ \root ->
              assertBool ("guard uses the inherited Minus witness for " ++ root)
                (("W_MinusD_A == (void *)" ++ root ++ "G_witness->W_Minus") `isInfixOf` selected)
            assertBool "workers are private" (not ("_worker_" `isInfixOf` header))
            assertBool "constrained fallback only" (not ("_worker_general" `isInfixOf` c))
            assertBool "no clones in forwarding module" (not ("_worker_forward" `isInfixOf` caller))
            forM_ ["total","dot","scale","rows"] $ \name -> do
              let entry = unlines $ takeWhile (/= "}") $ dropWhile
                    (not . isInfixOf ("numericQ_kernelsQ_" ++ name ++ " (")) (lines c)
              assertBool (name ++ " keeps its generic loop") ("$class->__getitem__" `isInfixOf` entry)
              forM_ ["int","float"] $ \ty -> do
                let worker = "U_" ++ ty ++ "_worker_" ++ name
                assertBool (name ++ " calls " ++ worker) (worker `isInfixOf` entry)
                assertBool (name ++ " guards " ++ ty) (("B_ArrayElementD_" ++ ty ++ "G_witness") `isInfixOf` entry)
            forM_ ["int","float"] $ \ty ->
              assertBool ("unboxed indexing for " ++ ty) (("getitem_" ++ ty ++ "(") `isInfixOf` c)
            when (backend == "zig") $ do
              z <- readOutput "kernels.loops.zig"
              assertBool "specialised dot has its own reduction plan" (".orderedDot(false," `isInfixOf` z)
              assertBool "specialised scale has its own pointwise plan" ("export fn acton_pw_" `isInfixOf` z)
            (status,out,err) <- readProcessWithExitCode (tmp </> "out/bin/main") ["--rts-wthreads","1"] ""
            assertEqual (backend ++ "\n" ++ out ++ err) ExitSuccess status
  , testCase "loop backend selects kernels and invalidates their module outputs" $ do
        withSystemTempDirectory "acton-loop-backend" $ \tmp -> do
          let project = "loop_backend"
              fp = Fingerprint.formatFingerprint $ Fingerprint.updateFingerprintPrefix
                     (Fingerprint.fingerprintPrefixForName project) 1
              types = tmp </> "out/types" </> project
              zig = types </> "main.loops.zig"
              build flags = do
                (code,out,err) <- buildThing ("--skip-build " ++ flags) tmp
                assertEqual (flags ++ "\n" ++ out ++ err) ExitSuccess code
                BC.unpack <$> BS.readFile (types </> "main.c")
              checkC flags = do
                c <- build flags
                assertBool "C needs no kernel declarations" (not ("extern void acton_pw_" `isInfixOf` c))
                assertEqual "no companion file" False =<< doesFileExist zig
                pure c
              names prefix = sort . map (takeWhile (/= '(') . drop (length prefix)) .
                             filter (isPrefixOf prefix) . map (dropWhile isSpace) . lines
          createDirectory (tmp </> "src")
          writeFile (tmp </> "Build.act") $ unlines
            [ "name = \"" ++ project ++ "\"", "fingerprint = " ++ fp ]
          copyFile "../../test/core_lang_auto/pointwise.act" (tmp </> "src/main.act")
          original <- checkC ""
          c <- build "--loop-backend=zig"
          z <- BC.unpack <$> BS.readFile zig
          let exports = names "export fn " z
              scalarCounts = [ length (splitOn ": f64" line) - 1
                             | line <- lines z, "export fn acton_pw_" `isPrefixOf` line ]
          assertEqual "four distinct pointwise kernels" 4 (length (nub exports))
          assertEqual "one scalar argument per distinct coefficient" [0,0,1,2] (sort scalarCounts)
          assertEqual "one definition per selected call" (names "extern void " c) exports
          assertBool "retain the checked fallback" ("$arrayD_U__getitem_float(" `isInfixOf` c)
          removeFile zig
          _ <- build "--loop-backend zig"
          assertEqual "restore missing companion" z . BC.unpack =<< BS.readFile zig
          assertEqual "explicit C matches the default" original =<< checkC "--loop-backend=c"
          _ <- build "--loop-backend=zig"
          copyFile "../../test/core_lang_auto/counted_range.act" (tmp </> "src/main.act")
          _ <- build "--loop-backend=zig"
          assertEqual "last eligible loop removed" False =<< doesFileExist zig
          copyFile "../../test/core_lang_auto/vector_reductions.act" (tmp </> "src/main.act")
          _ <- checkC ""
          pure ()
  , testCase "loop backend ships the std.linalg reduction with the distribution" $ do
        let types = "../../dist/std/out/types/std"
        c <- Projects.readFileStrict (types </> "linalg.c")
        zig <- Projects.readFileStrict (types </> "linalg.loops.zig")
        forM_ ["float", "int"] $ \ty -> do
          forM_ ["product", "dot_view"] $ \name ->
            assertBool ("specialised " ++ ty ++ " " ++ name)
              (("U_" ++ ty ++ "_worker_" ++ name ++ " (") `isInfixOf` c)
          assertBool ("guard checks the " ++ ty ++ " extension class")
            (("->$class == (void *)&stdQ_linalgQ_MulAddD_" ++ ty ++ "G_methods") `isInfixOf` c)
        assertBool "generic loop calls the supplied witness" ("$class->mul_add" `isInfixOf` c)
        assertBool "checked matrix reads feed the fused step" ("stdQ_mathQ_fma(matrixQ_get_float(" `isInfixOf` c)
        assertBool "the portable kernel fuses each step" ("@mulAdd(f64," `isInfixOf` zig)
        assertBool "the kernel tries the SME product" (".tryProduct(" `isInfixOf` zig)
        assertBool "the library product calls a generated kernel" ("extern void acton_loop_" `isInfixOf` c)
        assertBool "the kernel uses the shared reduction" ("@import(\"acton_reduce\").reduceRows(" `isInfixOf` zig)
  , testCase "loop backend links nested standard library kernels with a default C client" $ do
        -- Exercise the installed builder without changing dist or depending on
        -- how many modules in the real standard library have eligible loops.
        let scale = unlines
              [ "mut def scale(a: float, x: array[float], y: array[float]):"
              , "    for i in range(len(y)):"
              , "        y[i] = a * x[i]" ]
            client = unlines
              [ "from std.scale import scale"
              , "from std.nested.ops import combine"
              , "import local_scale"
              , "actor main(env):"
              , "    action def __startup__():"
              , "        x = array(65, 2.0)"
              , "        y = array(65, 0.0)"
              , "        scale(3.0, x, y)"
              , "        combine(y, x)"
              , "        local_scale.scale(2.0, x, y)"
              , "        print(int(y[64]))"
              , "        env.exit(0)" ]
        Projects.withProject "loop_client"
          [ ("Build.act", Projects.buildAct "loop_client" [])
          , ("src/local_scale.act", scale), ("src/main.act", client) ] $ \acton proj -> do
          let dist = takeDirectory (takeDirectory acton)
              system = takeDirectory proj </> "system"
              lib = system </> "std"
              writeOp op = writeFile (lib </> "src/nested/ops.act") $ unlines
                [ "mut def combine(x: array[float], y: array[float]):"
                , "    for i in range(len(y)):"
                , "        y[i] = x[i] " ++ op ++ " x[i]" ]
              build dir opts = void $ Projects.succeeds "build" acton dir (["build", "--syspath", system] ++ opts)
              check backend expected = do
                build lib ["--skip-build", "--no-dbp", "--loop-backend=" ++ backend]
                forM_ ["scale", "nested/ops"] $ \name ->
                  assertEqual (backend ++ " library kernel " ++ name) (backend == "zig") =<<
                    doesFileExist (lib </> "out/types/std" </> name <.> "loops.zig")
                build proj ["--fast"]
                assertEqual "the same loop in the client defaults to C" False =<<
                  doesFileExist (proj </> "out/types/loop_client/local_scale.loops.zig")
                assertEqual "client result" expected =<< Projects.runBinary (proj </> "out/bin/main")
          createDirectoryIfMissing True (lib </> "src/nested")
          forM_ ["base", "backend", "builder", "deps", "zig"] $ \entry ->
            createDirectoryLink (dist </> entry) (system </> entry)
          forM_ ["Build.act", "build.zig", "build.zig.zon"] $ \file ->
            copyFile (dist </> "std" </> file) (lib </> file)
          writeFile (lib </> "src/scale.act") scale
          writeOp "*"
          check "zig" "72\n"
          writeOp "+"
          check "zig" "24\n"
          check "c" "24\n"
  , testCase "loop backend links guarded pointwise and nested kernels across libraries" $ do
        withSystemTempDirectory "acton-loop-link" $ \tmp -> do
          let project = "loop_link"
              fp = Fingerprint.formatFingerprint $ Fingerprint.updateFingerprintPrefix
                     (Fingerprint.fingerprintPrefixForName project) 1
              src = tmp </> "src"
              types = tmp </> "out/types" </> project
              kernels name = types </> name <.> "loops.zig"
          createDirectory src
          writeFile (tmp </> "Build.act") $ unlines
            [ "name = \"" ++ project ++ "\"", "fingerprint = " ++ fp
            , "libraries = {\"vectors\": (modules=[\"vectors\", \"matrices\"], linkage=\"static\")}" ]
          -- Reuse the numerical regressions, including short buffers, output
          -- aliasing, empty dimensions, odd tails and rounding-sensitive sums.
          copyFile "../../test/core_lang_auto/pointwise.act" (src </> "vectors.act")
          copyFile "../../test/core_lang_auto/nested_arrays.act" (src </> "nested.act")
          copyFile "../../test/core_lang_auto/fused_reductions.act" (src </> "reductions.act")
          copyFile "../../test/core_lang_auto/dense_matrix.act" (src </> "dense.act")
          copyFile "../../test/core_lang_auto/vector_reductions.act" (src </> "dotprod.act")
          -- Put one eligible product on each side of the static library
          -- boundary. Both objects must be able to include the SME helper.
          copyFile "../../test/core_lang_auto/matrix_product.act" (src </> "matrices.act")
          writeFile (src </> "main.act") $ unlines
            [ "import vectors", "import nested", "import reductions", "import matrices", "import dense", "import dotprod", ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        for n in [0, 1, 8, 9, 33]:"
            , "            vectors.check(n)"
            , "        nested.check_interchange()"
            , "        nested.check_transpose()"
            , "        nested.check_reductions()"
            , "        nested.check_convolution()"
            , "        nested.check_rounding(65)"
            , "        reductions.check()"
            , "        dense.check()"
            , "        dotprod.check()"
            , "        matrices.check()"
            , "        env.exit(0)" ]
          testBuildThing "--fast --loop-backend=zig" ExitSuccess False tmp
          assertEqual "caller needs no companion" False =<< doesFileExist (kernels "main")
          forM_ [("vectors","acton_pw_"), ("nested","acton_loop_")] $ \(name,prefix) -> do
            zig <- BC.unpack <$> BS.readFile (kernels name)
            assertBool (name ++ " exports a numerical kernel") (("export fn " ++ prefix) `isInfixOf` zig)
            assertBool (name ++ " uses strict floating point") ("@setFloatMode(.strict)" `isInfixOf` zig)
          -- Follow the C declaration to its Zig export without depending
          -- on the numbering of kernels in the module.
          c <- BC.unpack <$> BS.readFile (types </> "nested.c")
          z <- BC.unpack <$> BS.readFile (kernels "nested")
          let body marker = takeWhile (/= "}") . dropWhile (not . isInfixOf marker) . lines
              symbols label source =
                [takeWhile (/= '(') sym | line <- body (label ++ " (") source,
                 "extern":_:sym:_ <- [words line],
                 any (`isPrefixOf` sym) ["acton_loop_", "acton_dot_"]]
              checkKernel name expected = do
                case symbols ("nestedQ_" ++ name) c of
                  [sym] -> assertBool (name ++ " expected " ++ expected)
                             (any (isInfixOf expected) (body ("export fn " ++ sym ++ "(") z))
                  decls -> assertFailure (name ++ " expected one Zig kernel, found " ++ show decls)
          forM_ ["product","distances_t"] $ \name ->
            checkKernel name ".reduceRows(f64, 0.0,"
          forM_ ["distances","row_dots","row_sums","weighted_distances"] $ \name -> do
            let seed = if name == "weighted_distances" then "3.25" else "0.0"
                region = body ("nestedQ_" ++ name ++ " (") c
                count token = length (filter (isInfixOf token) region)
            checkKernel name (".reducePanels(f64, " ++ seed ++ ",")
            assertEqual (name ++ " allocates just one panel") 1 (count "acton_malloc_atomic(")
            assertEqual (name ++ " no full transpose") 0 (count "G_transpose[k * nc + j]")
            forM_ ["nk <= 1048576 / 64 &&", "acton_malloc_atomic(64 * nk * sizeof(double))) != NULL",
                   "getitem_float(", "setitem_float("] $ \token ->
              assertBool (name ++ " missing " ++ token) (count token > 0)
          forM_ ["product","distances_t","mixed_reads"] $ \name ->
            assertBool (name ++ " needs no transpose") $
              not (any (isInfixOf "acton_malloc_atomic(") (body ("nestedQ_" ++ name ++ " (") c))
          checkKernel "seeded_sum" ".reduceRows(f64, 3.25,"
          forM_ ["padded_product","convolution"] $ \name ->
            checkKernel name "while ("
          rc <- BC.unpack <$> BS.readFile (types </> "reductions.c")
          rz <- BC.unpack <$> BS.readFile (kernels "reductions")
          forM_ ["product","ordinary","row_dots","convolution"] $ \name -> do
            let label = "reductionsQ_" ++ name
                caller = body (label ++ " (") rc
            case symbols label rc of
              [sym] -> do
                let kernel = body ("export fn " ++ sym ++ "(") rz
                    update = body ("fn " ++ sym ++ "_update(") rz
                    expected = case name of
                      "row_dots" -> ".reducePanels("
                      "convolution" -> "while ("
                      _ -> ".reduceRows("
                    hasFma = any (isInfixOf "@mulAdd(f64,") (kernel ++ update)
                assertBool (name ++ " expected " ++ expected) (any (isInfixOf expected) kernel)
                assertEqual (name ++ " emits FMA only when requested") (name /= "ordinary") hasFma
                assertEqual (name ++ " offers dense matrix dispatch") (name == "product")
                  (any (isInfixOf ".tryProduct(") kernel)
                forM_ ["getitem_float(", "setitem_float("] $ \token ->
                  assertBool (name ++ " retains checked fallback") (any (isInfixOf token) caller)
              decls -> assertFailure (name ++ " expected one reduction, found " ++ show decls)
          forM_ ["unrelated","recurrence"] $ \name ->
            assertEqual (name ++ " must not interchange") [] (symbols ("reductionsQ_" ++ name) rc)
          mc <- BC.unpack <$> BS.readFile (types </> "matrices.c")
          mz <- BC.unpack <$> BS.readFile (kernels "matrices")
          forM_ ["strided","seeded","shifted"] $ \name ->
            case symbols ("matricesQ_" ++ name) mc of
              [sym] -> do
                let kernel = body ("export fn " ++ sym ++ "(") mz
                assertBool (name ++ " keeps portable FMA") (any (isInfixOf ".reduceRows(") kernel)
                assertEqual (name ++ " only dispatches with a zero seed and no offset")
                  (name == "strided") (any (isInfixOf ".tryProduct(") kernel)
              decls -> assertFailure (name ++ " expected one reduction, found " ++ show decls)
          denseC <- BC.unpack <$> BS.readFile (types </> "dense.c")
          denseZ <- BC.unpack <$> BS.readFile (kernels "dense")
          forM_ ["product","ordinary"] $ \name -> do
            let label = "denseQ_" ++ name
                caller = body (label ++ " (") denseC
            case symbols label denseC of
              [sym] -> do
                let kernel = body ("export fn " ++ sym ++ "(") denseZ
                    update = body ("fn " ++ sym ++ "_update(") denseZ
                assertBool (name ++ " portable matrix kernel") (any (isInfixOf ".reduceRows(") kernel)
                assertEqual (name ++ " explicit FMA") (name == "product") (any (isInfixOf "@mulAdd(") update)
                assertEqual (name ++ " SME dispatch") (name == "product") (any (isInfixOf ".tryProduct(") kernel)
              decls -> assertFailure (name ++ " expected one matrix kernel, found " ++ show decls)
            forM_ ["->data !=", "matrixQ_get_float(", "matrixQ_set_float("] $ \token ->
              assertBool (name ++ " missing " ++ token) (any (isInfixOf token) caller)
          dc <- BC.unpack <$> BS.readFile (types </> "dotprod.c")
          dz <- BC.unpack <$> BS.readFile (kernels "dotprod")
          forM_ [("dot", ".orderedDot(false,"), ("fused_dot", ".orderedDot(true,"),
                 ("matvec", ".orderedRows(false,"), ("fused_matvec", ".orderedRows(true,")] $ \(name,expected) -> do
            let label = "dotprodQ_" ++ name
                caller = body (label ++ " (") dc
                guards = if "matvec" `isInfixOf` name
                         then ["m >= 8 && n >= 2", "G_storage !=", "setitem_float("]
                         else ["a->length >= 8", "x->length >= a->length"]
            case symbols label dc of
              [sym] -> assertBool (name ++ " expected " ++ expected)
                         (any (isInfixOf expected) (body ("export fn " ++ sym ++ "(") dz))
              decls -> assertFailure (name ++ " expected one reduction, found " ++ show decls)
            forM_ ("getitem_float(" : guards) $ \token ->
              assertBool (name ++ " missing " ++ token) (any (isInfixOf token) caller)
          forM_ ["shifted","recurrence","padded"] $ \name ->
            assertEqual (name ++ " must stay in C") [] (symbols ("dotprodQ_" ++ name) dc)
          environment <- filter ((/= "ACTON_SME") . fst) <$> getEnvironment
          forM_ [environment, ("ACTON_SME","off") : environment] $ \vars -> do
            (status,out,err) <- readCreateProcessWithExitCode
              (proc (tmp </> "out/bin/main") ["--rts-wthreads","1"]) {env = Just vars} ""
            assertEqual (out ++ err) (ExitSuccess,"","") (status,out,err)
  , testCase "loop backend rejects unknown names" $ do
        (code,_,err) <- buildThing "--loop-backend=unknown --cgen" "../../test/core_lang_auto/pointwise.act"
        assertBool "unknown backend" (code /= ExitSuccess && "Expected c or zig" `isInfixOf` err)
  , testCase "pointwise float loops hoist guards and storage but retain checked accesses" $ do
        withSystemTempDirectory "acton-pointwise" $ \tmp -> do
          let src = tmp </> "pointwise.act"
          copyFile "../../test/core_lang_auto/pointwise.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("pointwiseQ_" ++ name ++ " (")) (lines generated)
              count token s = length (splitOn token s) - 1
              check name inputs reads = do
                let (prefix, loops) = break (isInfixOf "for (") (lines (body name))
                    (fast, slow) = break (isInfixOf "} else {") loops
                assertEqual (name ++ " length guards") inputs (count "->length >=" (unlines prefix))
                assertEqual (name ++ " storage pointers") (inputs + 1) (count "->data" (unlines prefix))
                assertBool (name ++ " must allow aliases") (not ("restrict" `isInfixOf` body name))
                assertBool (name ++ " direct loop") (not (null fast) &&
                    all (\s -> not (s `isInfixOf` unlines fast)) ["->data", "->length", "$arrayD_U__"])
                assertEqual (name ++ " fallback reads") reads (count "$arrayD_U__getitem_float(" (unlines slow))
                assertEqual (name ++ " fallback store") 1 (count "$arrayD_U__setitem_float(" (unlines slow))
          check "combine" 3 3
          check "repeated" 2 3
          check "axpy" 1 2
          check "weighted" 1 3
          forM_ ["shifted", "other_bound", "strided", "changing"] $ \name -> do
            let c = body name
            assertBool (name ++ " stays checked") ("$arrayD_U__getitem_float(" `isInfixOf` c &&
                "$arrayD_U__setitem_float(" `isInfixOf` c && not ("->data" `isInfixOf` c))
  , testCase "float array row loops hoist bounds checks only for aligned rows" $ do
        withSystemTempDirectory "acton-array-rows" $ \tmp -> do
          let src = tmp </> "rows.act"
          copyFile "../../test/builtins_auto/array.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual (generated ++ err) ExitSuccess code
          let body name = takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("rowsQ_" ++ name ++ " (")) (lines generated)
              count token = length . filter (isInfixOf token)
          forM_ [("update_float_rows",1), ("update_counted_rows",2)] $ \(name,stores) -> do
            let (fast,slow) = break (isInfixOf "} else {") (body name)
                (guards,loops) = break (isInfixOf "for (") fast
            forM_ ["size % 2 == 0", "INT64_MAX - 4", "->data"] $ \token ->
              assertEqual (name ++ " hoists " ++ token) 1 (count token guards)
            assertBool (name ++ " uses direct indexing") (any (isInfixOf "$verified_row_data[") loops)
            forM_ ["$arrayD_U__", "->data"] $ \token ->
              assertEqual (name ++ " fast loop avoids " ++ token) 0 (count token loops)
            assertEqual (name ++ " checked stores") stores (count "$arrayD_U__setitem_float(" slow)
            assertBool (name ++ " checked reads") (any (isInfixOf "$arrayD_U__getitem_float(") slow)
          forM_ ["shifted_rows", "mixed_strides"] $ \name -> do
            assertEqual (name ++ " stays checked") 1 (count "$arrayD_U__getitem_float(" (body name))
            assertEqual (name ++ " no direct storage") 0 (count "->data" (body name))
  , testCase "counted ranges resolve optional stops before entering the loop" $ do
        withSystemTempDirectory "acton-counted-range" $ \tmp -> do
          let src = tmp </> "counted_range.act"
          copyFile "../../test/core_lang_auto/counted_range.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("counted_rangeQ_" ++ name ++ " (")) (lines generated)
          forM_ ["optional_bounds", "optional_stride", "varying_stop"] $ \name -> do
              let c = body name
              assertBool (name ++ " counts integer iterations") ("for (uint64_t " `isInfixOf` c)
              forM_ ["B_rangeG_new", "$rangeD_U_init", "$rangeD_U__next_i64"] $ \token ->
                  assertBool (name ++ " avoids " ++ token) (not (token `isInfixOf` c))
          assertBool "dynamic steps retain the runtime iterator"
              ("$rangeD_U__next_i64" `isInfixOf` body "dynamic_step")
  , testCase "loop backend preserves explicit FMA in C schedules and checked fallbacks" $ do
        withSystemTempDirectory "acton-fused" $ \tmp -> do
          let src = tmp </> "fused_reductions.act"
          copyFile "../../test/core_lang_auto/fused_reductions.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual (generated ++ err) ExitSuccess code
          let body name = takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("fused_reductionsQ_" ++ name ++ " (")) (lines generated)
              count name = length (filter (isInfixOf "stdQ_mathQ_fma(") (body name))
          forM_ ["product","row_dots","convolution"] $ \name ->
            assertEqual (name ++ " fused in reordered, original and checked loops") 3 (count name)
          assertEqual "dependent update keeps original order" 2 (count "recurrence")
          forM_ ["ordinary","unrelated"] $ \name ->
            assertEqual (name ++ " has no implicit FMA") 0 (count name)
  , testCase "loop backend guards dense matrix fills, products and row updates in C" $ do
        withSystemTempDirectory "acton-dense-matrix" $ \tmp -> do
          let src = tmp </> "dense_matrix.act"
          copyFile "../../test/core_lang_auto/dense_matrix.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual (generated ++ err) ExitSuccess code
          let body name = takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("dense_matrixQ_" ++ name ++ " (")) (lines generated)
              count token = length . filter (isInfixOf token)
          forM_ [("fill",1),("product",3),("ordinary",3)] $ \(name,matrices) -> do
            let (fast,slow) = break (isInfixOf "} else {") (body name)
                (guards,loops) = break (isInfixOf "for (") fast
            forM_ ["== &matrixQ_matrixG_methods", "->_offset == 0", "->_rows ==",
                   "->_columns ==", "->_row_stride ==", "->_column_stride == 1",
                   "__builtin_mul_overflow(", "__builtin_add_overflow(", "->length"] $ \token ->
              assertEqual (name ++ " guards " ++ token) matrices (count token guards)
            assertEqual (name ++ " checks output separation") (matrices - 1) (count "->data !=" guards)
            assertBool (name ++ " directly indexes storage") (any (isInfixOf "G_storage[") loops)
            forM_ ["matrixQ_set_float(", "matrixQ_get_float(", "->data", "->length"] $ \token ->
              assertEqual (name ++ " fast loop avoids " ++ token) 0 (count token loops)
            assertEqual (name ++ " checked store") 1 (count "matrixQ_set_float(" slow)
            when (name /= "fill") $ do
              assertBool (name ++ " checked reads") (any (isInfixOf "matrixQ_get_float(") slow)
              assertEqual (name ++ " FMA only if explicit") (name == "product")
                (any (isInfixOf "stdQ_mathQ_fma(") loops)
          forM_ ["shifted","changing"] $ \name -> do
            assertEqual (name ++ " stays checked") 1 (count "matrixQ_set_float(" (body name))
            assertEqual (name ++ " no dense shortcut") 0 (count "G_storage[" (body name))
          let (fastRows, checkedRows) = break (isInfixOf "} else {") (body "update_rows")
              (rowGuards, rowLoops) = break (isInfixOf "for (") fastRows
          forM_ ["== &matrixQ_matrixG_methods", "->_offset == 0", "->_rows >=",
                 "->_columns >= 3", "->_row_stride ==", "->_column_stride == 1",
                 "__builtin_mul_overflow(", "->length", "->data"] $ \token ->
            assertEqual ("matrix rows hoist " ++ token) 1 (count token rowGuards)
          assertBool "row addressing uses the actual width"
            (any (isInfixOf "* $row_width") rowLoops)
          forM_ ["matrixQ_set_float(", "matrixQ_get_float(", "->data", "->length"] $ \token ->
            assertEqual ("row loops avoid " ++ token) 0 (count token rowLoops)
          assertEqual "both passes keep checked stores" 2 (count "matrixQ_set_float(" checkedRows)
          assertBool "fallback keeps checked reads" (any (isInfixOf "matrixQ_get_float(") checkedRows)
          assertEqual "dynamic row bound also hoists storage" 1
            (count "->data" (body "dynamic_rows"))
          let optionalGuards = takeWhile (not . isInfixOf "for (") (body "optional_rows")
          forM_ [".present", "$verified_row_data"] $ \token ->
            assertBool ("optional row bound checks " ++ token) (any (isInfixOf token) optionalGuards)
          forM_ ["shifted_rows","variable_column"] $ \name -> do
            assertEqual (name ++ " stays checked") 1 (count "matrixQ_set_float(" (body name))
            assertEqual (name ++ " no row shortcut") 0 (count "$verified_row_data" (body name))
  , testCase "nested float loops guard interchange and transposition and retain both original-order paths" $ do
        withSystemTempDirectory "acton-nested" $ \tmp -> do
          let src = tmp </> "nested_arrays.act"
          copyFile "../../test/core_lang_auto/nested_arrays.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("nested_arraysQ_" ++ name ++ " (")) (lines generated)
              count token ls = length (filter (isInfixOf token) ls)
              check name limits (arrays, accesses) (moved, copied) = do
                let (prefix, loops) = break (isInfixOf "for (") (body name)
                    indices = map (last . words) . filter (isInfixOf "G_limit = ")
                    paths = map lines $ splitOn "} else {" (unlines loops)
                assertEqual (name ++ " allocates at most one transpose")
                    (if copied then 1 else 0) (count "acton_malloc_atomic(" (body name))
                assertEqual (name ++ " length guards") accesses (count "->length" prefix)
                assertEqual (name ++ " storage pointers") arrays (count "->data" prefix)
                forM_ ["__builtin_mul_overflow", "__builtin_add_overflow"] $ \op ->
                    assertBool (name ++ " verifies bounds without overflow") (count op prefix > 0)
                assertEqual (name ++ " paths") (if moved then 3 else 2) (length paths)
                let slow = last paths
                    fast = last (init paths)
                assertEqual (name ++ " depth") (length limits) (count "for (" fast)
                assertEqual (name ++ " original order") limits (indices (prefix ++ fast))
                assertEqual (name ++ " fallback order") limits (indices slow)
                forM_ ["->data", "->length", "$arrayD_U__"] $ \token ->
                    assertEqual (name ++ " hoisted " ++ token) 0 (count token (concat (init paths)))
                forM_ ["getitem_float(", "setitem_float("] $ \token ->
                    assertBool (name ++ " checked fallback") (count token slow > 0)
                when moved $ do
                    let reordered = head paths
                        bounds = [lim | line <- reordered, "for (" `isInfixOf` line,
                                    "<" : lim : _ <- [dropWhile (/= "<") (words line)]]
                        copyBounds = if copied then ["nk;", "nc;"] else []
                        guards = if copied then ["nr >= 16", "nc >= 64", "nk >= 64",
                                                 "nc <= 1048576 / nk", "!= NULL"]
                                           else ["nc >= 16", "nk >= 2"]
                    assertEqual (name ++ " copy before initialising j and reducing in k,j order")
                        (copyBounds ++ ["nr;", "nc;", "nk;", "nc;"]) bounds
                    when copied $ do
                        assertEqual (name ++ " allocation before any loop") 1 (count "acton_malloc_atomic(" prefix)
                        assertEqual (name ++ " copy from dense storage") 1 (count "G_storage[j * nk + k]" reordered)
                        assertEqual (name ++ " write and read transposed slot") 2 (count "G_transpose[k * nc + j]" reordered)
                        assertEqual (name ++ " original paths ignore transpose") 0 (count "G_transpose" (fast ++ slow))
                    forM_ guards $ \token ->
                        assertBool (name ++ " guards " ++ token) (count token prefix > 0)
                    assertEqual (name ++ " test both input buffers")
                        2 (length (splitOn "G_storage !=" (unlines prefix)) - 1)
          let reduced = ["nr;", "nc;", "nk;"]
              direct = (False, False)
              interchange = (True, False)
              transpose = (True, True)
          check "product" reduced (3, 3) interchange
          check "seeded_sum" reduced (3, 5) interchange
          check "padded_product" reduced (3, 3) interchange
          check "distances_t" reduced (3, 3) interchange
          check "distances" reduced (3, 3) transpose
          check "row_dots" reduced (3, 3) transpose
          check "mixed_reads" reduced (2, 3) direct
          check "offset_read" reduced (2, 2) direct
          check "two_inputs" reduced (3, 3) direct
          check "copy_rows" ["rows;", "cols;"] (2, 2) direct
          assertEqual "only unit column stride" 1 (count "rcs == 1" (body "product"))
          assertBool "check the one-past induction update" $
              count "__builtin_mul_overflow(nk, ls," (body "product") == 1
          forM_ ["repeated_slot", "read_output", "recurrence"] $ \name -> do
              assertBool (name ++ " still hoists storage") (count "->data" (body name) > 0)
              assertEqual (name ++ " must not interchange") 1 (count "} else {" (body name))
          forM_ ["nonlinear", "early_step", "reversed_difference", "bad_window", "missing_stop"] $ \name -> do
              assertEqual (name ++ " stays checked") 0 (count "->data" (body name))
              assertBool (name ++ " retains reads") (count "getitem_float(" (body name) > 0)
          let varying name arrays guards (outerLimit, innerLimit) transformed = do
                let paths = map lines $ splitOn "} else {" (unlines (body name))
                assertEqual (name ++ " paths") (maybe 2 (const 3) transformed) (length paths)
                let (prefix, firstLoop) = break (isInfixOf "for (") (head paths)
                    original = last (init paths)
                    fast = dropWhile (not . isInfixOf "for (") original
                    slow = last paths
                forM_ transformed $ \(dest, index) -> do
                    let bounds = [lim | line <- firstLoop, "for (" `isInfixOf` line,
                                  "<" : lim : _ <- [dropWhile (/= "<") (words line)]]
                    assertEqual (name ++ " initialise once then accumulate across the filter")
                        [dest ++ "->length;", "m;", "n;"] bounds
                    forM_ ["n >= 64", "->length - m == n - 1"] $ \token ->
                        assertEqual (name ++ " guards " ++ token) 1 (count token prefix)
                    assertEqual (name ++ " disjoint from both inputs")
                        2 (length (splitOn "G_storage !=" (unlines prefix)) - 1)
                    assertEqual (name ++ " updates the sum index") 1 (count index firstLoop)
                    forM_ ["$arrayD_U__", "acton_malloc", "G_transpose", "G_trips"] $ \token ->
                        assertEqual (name ++ " direct accumulation avoids " ++ token) 0 (count token firstLoop)
                assertEqual (name ++ " pointers before first loop") arrays (count "->data" prefix)
                forM_ guards $ \token ->
                    assertBool (name ++ " checks " ++ token) (count token prefix > 0)
                forM_ ["->data", "->length", "$arrayD_U__getitem_float(", "$arrayD_U__setitem_float("] $ \token ->
                    assertEqual (name ++ " hoists " ++ token) 0 (count token fast)
                forM_ ["getitem_float(", "setitem_float("] $ \token ->
                    assertBool (name ++ " checked fallback") (count token slow > 0)
                forM_ [original, slow] $ \path -> do
                    assertEqual (name ++ " two counted loops") 2 (count "for (" path)
                    forM_ ["toB_int(", "B_rangeG_new", "$rangeD_U__next_i64"] $ \token ->
                        assertEqual (name ++ " avoids " ++ token) 0 (count token path)
                    let (outer, inner) = break (isInfixOf "for (") path
                    assertBool (name ++ " original outer limit") (count outerLimit outer == 1)
                    assertBool (name ++ " row-dependent inner limit") (count innerLimit inner > 0)
          let clips = ["out->length > 0", "m > 0", "n > 0", "(m - 1) < a->length", "(n - 1) < b->length"]
          assertEqual "only the two alternative headers call len(out)"
              2 (count "$arrayD_U__len(out)" (body "convolution"))
          -- The inferred ?int stop is always present. An annotated int works too.
          varying "convolution" 3 clips ("G_limit = $arrayD_U__len(out)", "G_stop = hi;")
              (Just ("out", "k + iD_kG_offset"))
          varying "seeded" 3 ["(m - 1) < x->length", "(n - 1) < y->length"]
              ("G_limit = $arrayD_U__len(dst)", "G_limit = last;") (Just ("dst", "p + tD_pG_offset"))
          varying "single_slot" 3 clips ("G_limit = $arrayD_U__len(out)", "G_stop = hi;") Nothing
          varying "window_sum" 3 clips ("G_limit = $arrayD_U__len(out)", "G_limit = hi;") Nothing
          varying "triangular" 2 ["n > 1", "((n - 1) - 1) < a->length", "(n - 1) < dst->length"]
              ("G_limit = n;", "G_limit = i;") Nothing
          varying "inclusive" 2 ["n > 0", "(n - 1) < a->length"] ("G_limit = n;", "i + 1LL") Nothing
  , testCase "fixedarray combines consecutive float loads and stores" $ do
        withSystemTempDirectory "acton-fixedarray-access" $ \tmp -> do
          let src = tmp </> "concrete_vectors.act"
          copyFile "../../test/core_lang_auto/fixedarray_lengths/src/concrete_vectors.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("concrete_vectorsQ_" ++ name ++ " (")) (lines generated)
              calls name worker = length (splitOn (worker ++ "(") (body name)) - 1
              checkLoads name vectors scalars = do
                assertEqual (name ++ " vector loads") vectors (calls name "$arrayD_U_load8_float")
                assertEqual (name ++ " scalar reads") scalars (calls name "$arrayD_U__getitem_float")
              checkStores name vectors scalars = do
                assertEqual (name ++ " vector stores") vectors (calls name "$arrayD_U_store8_float")
                assertEqual (name ++ " scalar writes") scalars (calls name "$arrayD_U__setitem_float")
          checkLoads "load_eight" 1 0
          checkLoads "load_permuted" 0 8
          checkLoads "load_mixed" 0 8
          checkStores "store_eight" 1 0
          checkStores "store_reversed" 0 1
          checkStores "store_seven" 0 1
          checkStores "store_strided" 0 1
  , testCase "builtin string operators eliminate concrete witness arguments" $ do
        withSystemTempDirectory "acton-builtin-str-ops" $ \tmp -> do
          let src = tmp </> "builtin_str_ops.act"
          copyFile "../../test/regression_auto/builtin_str_ops.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("builtin_str_opsQ_" ++ name ++ " (")) (lines generated)
              workers = [ ("string_equal", "B_str_eq"), ("string_not_equal", "B_str_eq")
                        , ("string_concat", "B_str_add"), ("string_iadd", "B_str_add") ]
          forM_ workers $ \(name, worker) -> do
            let c = body name
            assertBool (name ++ " should call its witness-free worker") (worker `isInfixOf` c)
            assertBool (name ++ " should not retain string witnesses")
              (not ("G_witness" `isInfixOf` c || "$class->" `isInfixOf` c))
          forM_ [("generic_equal", "__eq__"), ("generic_not_equal", "__ne__"),
                 ("generic_concat", "__add__"), ("generic_iadd", "__iadd__")] $ \(name, method) ->
            assertBool (name ++ " should retain protocol dispatch") (("$class->" ++ method) `isInfixOf` body name)
  , testCase "builtin Sequence calls use shared native implementations" $ do
        withSystemTempDirectory "acton-builtin-sequence-ops" $ \tmp -> do
          let src = tmp </> "builtin_sequence_ops.act"
          copyFile "../../test/regression_auto/builtin_sequence_ops.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("builtin_sequence_opsQ_" ++ name ++ " (")) (lines generated)
              workers = [ ("list_read", "B_list_base_getitem"), ("ilist_read", "B_ilist_getitem")
                        , ("list_write", "B_list_base_setitem"), ("list_delete", "B_list_base_delitem")
                        , ("list_insert", "B_list_base_insert"), ("list_reverse", "B_list_base_reverse")
                        , ("list_slice", "B_list_base_getslice"), ("list_del_slice", "B_list_base_delslice")
                        , ("list_iterator", "B_list_base_iter"), ("list_reversed", "B_list_base_reversed")
                        , ("list_add", "B_list_base_add"), ("list_repeat", "B_list_base_mul")
                        , ("list_iadd", "B_list_base_iadd"), ("list_irepeat", "B_list_base_irepeat")
                        , ("list_zero", "B_list_base_new")
                        , ("ilist_slice", "B_ilist_getslice"), ("ilist_iterator", "B_ilist_iter")
                        , ("ilist_reversed", "B_ilist_reversed"), ("ilist_add", "B_ilist_add")
                        , ("ilist_repeat", "B_ilist_mul"), ("ilist_zero", "B_ilist_zero") ]
          forM_ workers $ \(name, worker) -> do
            let c = body name
            assertBool (name ++ " should call its witness-free worker") (worker `isInfixOf` c)
            assertBool (name ++ " should have no dead receiver witness binding")
              (not (" W_" `isInfixOf` c || "G_witness" `isInfixOf` c || "$class->" `isInfixOf` c || "B_Sequence" `isInfixOf` c || "B_ISequence" `isInfixOf` c))
          assertBool "list workers should not emit the old forwarding symbols"
            (not ("$listD_U" `isInfixOf` generated || "$ilistD_U" `isInfixOf` generated))
          forM_ [("list_slice", "B_list"), ("list_add", "B_list"),
                 ("list_repeat", "B_list"), ("list_zero", "B_list"), ("list_reversed", "B_list")] $ \(name,cls) ->
            assertBool (name ++ " should select its concrete result class")
              (("&" ++ cls ++ "G_methods") `isInfixOf` body name)
          forM_ [("list_set_slice", "B_list_base_setslice"),
                 ("list_from_iter", "B_listG_new"), ("ilist_from_iter", "B_ilistG_new")] $ \(name, worker) -> do
            let c = body name
            assertBool (name ++ " should call its worker with the input witness")
              (worker `isInfixOf` c && "B_Iterable" `isInfixOf` c)
            assertBool (name ++ " should drop the receiver witness")
              (not ("G_witness" `isInfixOf` c || "B_Sequence" `isInfixOf` c || "B_Collection" `isInfixOf` c))
          forM_ [("list_total", "B_IteratorD_list", "B_list_base_iter"),
                 ("ilist_total", "B_IteratorD_ilist", "B_ilist_iter")] $ \(name, iterator, worker) -> do
            let c = body name
            assertBool (name ++ " should retain stack iterator storage")
              (("struct " ++ iterator ++ " ") `isInfixOf` c && (worker ++ "_init(") `isInfixOf` c)
            assertBool (name ++ " should not allocate its loop iterator")
              (not ((worker ++ "(") `isInfixOf` c))
          assertBool "generic reverse should retain dispatch" ("$class->reverse" `isInfixOf` body "generic_reverse")
          assertBool "generic slicing should retain dispatch" ("$class->__getslice__" `isInfixOf` body "generic_slice")
  , testCase "builtin slice temporaries stay within their native consumer" $ do
        withSystemTempDirectory "acton-builtin-slice-temporaries" $ \tmp -> do
          let src = tmp </> "builtin_slice_temporaries.act"
          copyFile "../../test/regression_auto/builtin_slice_temporaries.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("builtin_slice_temporariesQ_" ++ name ++ " (")) (lines generated)
          forM_ ["list_slice", "ilist_slice", "str_slice", "bytes_slice", "bytearray_slice",
                 "optional_slice", "nested_slices", "list_set_slice", "list_del_slice",
                 "bytearray_set_slice", "bytearray_del_slice"] $ \name -> do
            let c = body name
            assertBool (name ++ " should use an automatic descriptor")
              ("&(struct B_slice)" `isInfixOf` c)
            assertBool (name ++ " should not allocate its descriptor or bound boxes")
              (not ("B_sliceG_new(" `isInfixOf` c || "toB_int(" `isInfixOf` c))
          assertBool "optional bounds should be evaluated into locals"
            ("B_int $slice_start = a;" `isInfixOf` body "optional_slice")
          forM_ ["make_slice", "generic_slice", "custom_slice"] $ \name -> do
            assertBool (name ++ " must keep its heap descriptor")
              ("B_sliceG_new(" `isInfixOf` body name)
            assertBool (name ++ " must not use automatic descriptor storage")
              (not ("&(struct B_slice)" `isInfixOf` body name))
          assertBool "an existing descriptor should pass through unchanged"
            ("span" `isInfixOf` body "stored_slice" &&
             not ("&(struct B_slice)" `isInfixOf` body "stored_slice"))
  , testCase "builtin dict and set operations call shared native implementations" $ do
        withSystemTempDirectory "acton-builtin-hash-containers" $ \tmp -> do
          let src = tmp </> "builtin_hash_container_ops.act"
          copyFile "../../test/regression_auto/builtin_hash_container_ops.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("builtin_hash_container_opsQ_" ++ name ++ " (")) (lines generated)
              direct = [("dict_lookup", "B_dict_base_getitem"), ("idict_lookup", "B_idict_getitem"),
                        ("dict_contains", "B_dict_base_contains"), ("idict_missing", "B_idict_contains"),
                        ("dict_get", "B_dict_base_get"), ("idict_get_default", "B_idict_get"),
                        ("dict_store", "B_dict_base_setitem"), ("dict_delete", "B_dict_base_delitem"),
                        ("dict_pop", "B_dict_base_pop"), ("dict_pop_default", "B_dict_base_pop"),
                        ("dict_default", "B_dict_base_setdefault"), ("dict_popitem", "B_dict_base_popitem"),
                        ("dict_keys", "B_dict_base_key_iterator"), ("dict_values", "B_dict_base_values_iterator"),
                        ("dict_items", "B_dict_base_items_iterator"), ("idict_items", "B_idict_items"),
                        ("idict_union", "B_idict_or"), ("idict_ior", "B_idict_or"),
                        ("idict_intersection", "B_idict_and"), ("idict_iand", "B_idict_and"),
                        ("idict_difference", "B_idict_sub"), ("idict_isub", "B_idict_sub"),
                        ("idict_xor", "B_idict_xor"), ("idict_ixor", "B_idict_xor"),
                        ("set_contains", "B_set_contains"), ("set_missing", "B_set_contains"),
                        ("iset_contains", "B_iset_contains"), ("set_add", "B_set_add"),
                        ("set_discard", "B_set_discard"), ("set_pop", "B_set_pop"),
                        ("set_iterator", "B_set_iter"), ("iset_iterator", "B_iset_iter"),
                        ("set_equal", "B_set_eq"), ("set_not_equal", "B_set_eq"),
                        ("set_lt", "B_set_gt"), ("set_le", "B_set_ge"),
                        ("set_gt", "B_set_gt"), ("set_ge", "B_set_ge"),
                        ("set_disjoint", "B_set_isdisjoint"), ("set_union", "B_set_or"),
                        ("set_intersection", "B_set_and"), ("set_difference", "B_set_sub"),
                        ("set_xor", "B_set_xor"), ("iset_union", "B_iset_or"),
                        ("iset_difference", "B_iset_sub"), ("iset_equal", "B_iset_eq"),
                        ("named_union", "B_set_or"), ("set_ior", "B_set_ior"),
                        ("set_iand", "B_set_iand"), ("set_isub", "B_set_isub"),
                        ("set_ixor", "B_set_ixor"), ("iset_hash", "B_iset_hash")]
          forM_ direct $ \(name, native) -> do
            let c = body name
            assertBool (name ++ " should call the shared native implementation") (native `isInfixOf` c)
            let unused = ["G_new", "$class->", "B_Mapping", "B_IMapping", "B_LogicalD", "B_MinusD", "B_SetD", "B_ISetD"] ++
                  ["G_witness" | name `notElem` ["dict_lookup", "idict_lookup"]]
            assertBool (name ++ " should discard its receiver witness")
              (not (any (`isInfixOf` c) unused))
          forM_ [("dict_update", "B_dict_base_update"), ("set_update", "B_set_update")] $ \(name,native) -> do
            let c = body name
            assertBool (name ++ " keeps its source Iterable witness")
              (native `isInfixOf` c && "B_Iterable" `isInfixOf` c)
            assertBool (name ++ " discards its destination witness")
              (not (any (`isInfixOf` c) ["B_Mapping", "B_SetD", "G_new", "$class->"]))
          forM_ [("dict_total", "B_IteratorD_dict_items", "$dictD_U_items_init"),
                 ("idict_total", "B_IteratorD_idict", "B_idict_keys_init"),
                 ("set_total", "B_IteratorD_set", "B_set_iter_init"),
                 ("iset_total", "B_IteratorD_iset", "B_iset_iter_init")] $ \(name,storage,init) -> do
            let c = body name
            assertBool (name ++ " keeps its stack iterator")
              (("struct " ++ storage) `isInfixOf` c && init `isInfixOf` c)
          assertBool "generic membership retains dispatch" ("$class->__contains__" `isInfixOf` body "generic_contains")
          assertBool "generic mutation retains dispatch" ("$class->add" `isInfixOf` body "generic_add")
          assertBool "factory retains the witness supplying Hashable" ("$class->__fromiter__" `isInfixOf` body "factory")
          assertBool "dict comparison retains value Eq" ("W_EqD_B" `isInfixOf` body "dict_compare" && "$class->__eq__" `isInfixOf` body "dict_compare")
          let customSrc = tmp </> "builtin_hash_container_override.act"
          copyFile "../../test/regression_auto/builtin_hash_container_override.act" customSrc
          (customCode, customC, customErr) <- buildThing "--quiet --dbg-no-lines --cgen" customSrc
          assertEqual ("custom protocol should compile:\n" ++ customC ++ customErr) ExitSuccess customCode
          let customBody = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf "builtin_hash_container_overrideQ_custom_get (") (lines customC)
          assertBool "an unrelated user protocol keeps its implementation"
            ("$class->get" `isInfixOf` customBody && not ("B_dict_base_get" `isInfixOf` customBody))
  , testCase "builtin text protocol workers discard dead receiver witnesses" $ do
        withSystemTempDirectory "acton-builtin-text-ops" $ \tmp -> do
          let src = tmp </> "builtin_text_ops.act"
          copyFile "../../test/regression_auto/builtin_text_ops.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("builtin_text_opsQ_" ++ name ++ " (")) (lines generated)
              workers = [ ("str_lt", "B_str_compare", False)
                        , ("str_le", "B_str_compare", False)
                        , ("str_gt", "B_str_compare", False)
                        , ("str_ge", "B_str_compare", False)
                        , ("str_hash", "B_str_hash", False)
                        , ("str_zero", "B_str_zero", False)
                        , ("str_mul", "B_str_mul", False)
                        , ("str_fromiter", "B_str_fromiter", True)
                        , ("str_contains", "B_str_contains", False)
                        , ("str_containsnot", "B_str_contains", False)
                        , ("str_iter", "B_str_iter", False)
                        , ("str_getslice", "B_str_getslice", False)
                        , ("bytes_eq", "B_bytes_eq", False)
                        , ("bytes_ne", "B_bytes_eq", False)
                        , ("bytes_lt", "B_bytes_lt", False)
                        , ("bytes_le", "B_bytes_lt", False)
                        , ("bytes_gt", "B_bytes_lt", False)
                        , ("bytes_ge", "B_bytes_lt", False)
                        , ("bytes_contains", "B_bytes_contains", False)
                        , ("bytes_containsnot", "B_bytes_contains", False)
                        , ("bytearray_eq", "B_bytearray_eq", False)
                        , ("bytearray_ne", "B_bytearray_eq", False)
                        , ("bytearray_lt", "B_bytearray_lt", False)
                        , ("bytearray_le", "B_bytearray_lt", False)
                        , ("bytearray_gt", "B_bytearray_lt", False)
                        , ("bytearray_ge", "B_bytearray_lt", False)
                        , ("bytearray_contains", "B_bytearray_contains", False)
                        , ("bytearray_containsnot", "B_bytearray_contains", False)
                        , ("bytes_hash", "B_bytes_hash", False)
                        , ("bytes_fromiter", "B_bytesG_new", True)
                        , ("bytes_iter", "B_bytes_iter", False)
                        , ("bytes_getslice", "B_bytes_getslice", False)
                        , ("bytes_add", "B_bytes_add", False)
                        , ("bytes_zero", "B_bytes_zero", False)
                        , ("bytes_mul", "B_bytes_mul", False)
                        , ("bytearray_insert", "B_bytearray_insert", False)
                        , ("bytearray_append", "B_bytearray_append", False)
                        , ("bytearray_reverse", "B_bytearray_reverse", False)
                        , ("bytearray_reversed", "B_bytearray_reversed", False)
                        , ("bytearray_getslice", "B_bytearray_getslice", False)
                        , ("bytearray_setslice", "B_bytearray_setslice", True)
                        , ("bytearray_delslice", "B_bytearray_delslice", False)
                        , ("bytearray_fromiter", "B_bytearray_fromiter", True)
                        , ("bytearray_iter", "B_bytearray_iter", False)
                        , ("bytearray_add", "B_bytearray_add", False)
                        , ("bytearray_zero", "B_bytearray_zero", False)
                        , ("bytearray_mul", "B_bytearray_mul", False)
                        , ("bytearray_iadd", "B_bytearray_iadd", False)
                        , ("bytearray_imul", "B_bytearray_imul", False) ]
          forM_ workers $ \(name, worker, inputWitness) -> do
            let c = body name
            assertBool (name ++ " should call its worker") (worker `isInfixOf` c)
            assertBool (name ++ " should drop the receiver witness")
              (not ("G_witness" `isInfixOf` c || "$class->" `isInfixOf` c))
            if inputWitness
              then assertBool (name ++ " must keep the input Iterable witness") ("B_Iterable" `isInfixOf` c)
              else assertBool (name ++ " must have no dead witness binding") (not (" W_" `isInfixOf` c))
          forM_ [("str", "str"), ("bytes", "bytes"), ("bytearray", "bytearray")] $ \(name, ctype) -> do
            let c = body (name ++ "_loop")
            assertBool (name ++ " iteration should stay on the stack")
              (("struct B_IteratorD_" ++ ctype) `isInfixOf` c && ("B_" ++ ctype ++ "_iter_init") `isInfixOf` c)
          assertBool "generic Ord retains dispatch" ("$class->__le__" `isInfixOf` body "generic_le")
          assertBool "generic Container retains dispatch" ("$class->__contains__" `isInfixOf` body "generic_contains")
  , testCase "builtin numeric workers retain result conversion witnesses" $ do
        withSystemTempDirectory "acton-builtin-number-ops" $ \tmp -> do
          let src = tmp </> "builtin_number_ops.act"
          copyFile "../../test/regression_auto/builtin_number_ops.act" src
          (code, generated, err) <- buildThing "--quiet --dbg-no-lines --cgen" src
          assertEqual ("C generation should succeed:\n" ++ generated ++ err) ExitSuccess code
          let body name = unlines $ takeWhile (/= "}") $ dropWhile
                (not . isInfixOf ("builtin_number_opsQ_" ++ name ++ " (")) (lines generated)
              workers = [ ("bigint_add", "B_bigint_add", False)
                        , ("bigint_zero", "B_bigint_zero", False)
                        , ("bigint_complex", "B_bigint_complex", False)
                        , ("bigint_fromatom", "B_bigint_fromatom", False)
                        , ("bigint_mul", "B_bigint_mul", False)
                        , ("bigint_pow", "B_bigint_pow", False)
                        , ("bigint_neg", "B_bigint_neg", False)
                        , ("bigint_pos", "B_bigint_pos", False)
                        , ("bigint_real", "B_bigint_real", True)
                        , ("bigint_imag", "B_bigint_imag", True)
                        , ("bigint_abs", "B_bigint_abs", True)
                        , ("bigint_conjugate", "B_bigint_conjugate", False)
                        , ("bigint_float", "B_bigint_float", False)
                        , ("bigint_trunc", "B_bigint_trunc", True)
                        , ("bigint_floor", "B_bigint_floor", True)
                        , ("bigint_ceil", "B_bigint_ceil", True)
                        , ("bigint_round", "B_bigint_round", False)
                        , ("bigint_numerator", "B_bigint_numerator", True)
                        , ("bigint_denominator", "B_bigint_denominator", True)
                        , ("bigint_int", "B_bigint_int", False)
                        , ("bigint_index", "B_bigint_index", False)
                        , ("bigint_divmod", "B_bigint_divmod", False)
                        , ("bigint_floordiv", "B_bigint_floordiv", False)
                        , ("bigint_mod", "B_bigint_mod", False)
                        , ("bigint_lshift", "B_bigint_lshift", False)
                        , ("bigint_rshift", "B_bigint_rshift", False)
                        , ("bigint_invert", "B_bigint_invert", False)
                        , ("bigint_and", "B_bigint_and", False)
                        , ("bigint_or", "B_bigint_or", False)
                        , ("bigint_xor", "B_bigint_xor", False)
                        , ("bigint_sub", "B_bigint_sub", False)
                        , ("bigint_truediv", "B_bigint_truediv", False)
                        , ("bigint_eq", "B_bigint_eq", False)
                        , ("bigint_ne", "B_bigint_ne", False)
                        , ("bigint_lt", "B_bigint_lt", False)
                        , ("bigint_le", "B_bigint_le", False)
                        , ("bigint_gt", "B_bigint_gt", False)
                        , ("bigint_ge", "B_bigint_ge", False)
                        , ("bigint_hash", "B_bigint_hash", False)
                        , ("complex_add", "B_complex_add", False)
                        , ("complex_zero", "B_complex_zero", False)
                        , ("complex_complex", "B_complex_complex", False)
                        , ("complex_mul", "B_complex_mul", False)
                        , ("complex_fromatom", "B_complex_fromatom", False)
                        , ("complex_pow", "B_complex_pow", False)
                        , ("complex_neg", "B_complex_neg", False)
                        , ("complex_pos", "B_complex_pos", False)
                        , ("complex_real", "B_complex_real", True)
                        , ("complex_imag", "B_complex_imag", True)
                        , ("complex_abs", "B_complex_abs", True)
                        , ("complex_conjugate", "B_complex_conjugate", False)
                        , ("complex_truediv", "B_complex_truediv", False)
                        , ("complex_sub", "B_complex_sub", False)
                        , ("complex_eq", "B_complex_eq", False)
                        , ("complex_ne", "B_complex_ne", False)
                        , ("complex_hash", "B_complex_hash", False) ]
          forM_ workers $ \(name, worker, resultWitness) -> do
            let c = body name
            assertBool (name ++ " should call its worker") (worker `isInfixOf` c)
            assertBool (name ++ " should drop its receiver witness")
              (not ("B_Ord " `isInfixOf` c || "B_Number " `isInfixOf` c || "B_Hashable " `isInfixOf` c || "B_Div " `isInfixOf` c))
            if resultWitness
              then assertBool (name ++ " must retain the result conversion witness") (" W_" `isInfixOf` c)
              else assertBool (name ++ " must discard its dead witness bindings")
                     (not (" W_" `isInfixOf` c || "G_witness" `isInfixOf` c || "$class->" `isInfixOf` c))
          assertBool "generic addition retains dispatch" ("$class->__add__" `isInfixOf` body "generic_add")
          assertBool "generic ordering retains dispatch" ("$class->__le__" `isInfixOf` body "generic_le")
          assertBool "generic Real result is retained" ("B_complex_real" `isInfixOf` body "generic_real" && "B_Real" `isInfixOf` body "generic_real")
          assertBool "generic Integral result is retained" ("B_bigint_trunc" `isInfixOf` body "generic_trunc" && "B_Integral" `isInfixOf` body "generic_trunc")
  , testCase "release-mode loop-carried local survives setjmp" $ do
        -- A local assigned inside a for-loop and read afterwards must be emitted
        -- as C volatile so it survives the loop's StopIteration setjmp/longjmp.
        -- An optimized (--release=fast) build used to roll it back to its
        -- pre-loop value, which dropped explicitly-provided argparse options.
        testBuildAndRun "--fast" "" ExitSuccess False "../../test/compiler/release_loop_volatile.act"
  , testCase "CPS forwarding in release mode" $ do
        -- Use a separate copy so the automatic debug test can run concurrently.
        withSystemTempDirectory "acton-cps-forwarding" $ \tmp -> do
          let src = tmp </> "cps_forwarding.act"
          copyFile "../../test/regression_auto/cps_forwarding.act" src
          testBuildAndRun "--fast" "" ExitSuccess False src
  , testCase "release build disables strict aliasing" $ do
        -- The class test in its .ext.c fails at -O3 with strict aliasing, and
        -- the automatic debug test cannot see the flag.
        withSystemTempDirectory "acton-type-test-aliasing" $ \tmp -> do
          let src = tmp </> "type_test_aliasing.act"
          copyFile "../../test/regression_auto/type_test_aliasing.act" src
          copyFile "../../test/regression_auto/type_test_aliasing.ext.c"
            (tmp </> "type_test_aliasing.ext.c")
          testBuildAndRun "--fast" "" ExitSuccess False src
  , testCase "release stack iterator lifetimes" $ do
        -- Keep the source and executable separate from the auto test, which
        -- can build and run the same regression concurrently in debug mode.
        withSystemTempDirectory "acton-stack-iterators" $ \tmp -> do
          let source = tmp </> "stack_iterators.act"
          copyFile "../../test/regression_auto/stack_iterators.act" source
          testBuildAndRun "--fast" "" ExitSuccess False source
  , testCase "missing source file" $ do
        -- The check runs before a scratch directory or the project lock is
        -- taken, so nothing is printed on stdout and nothing is built.
        withSystemTempDirectory "acton-missing-file" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let proj = tmp </> "proj"
              missing = tmp </> "does_not_exist.act"
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
              assertMissing label wd args file = do
                (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe args){ cwd = Just wd } ""
                let ctx = label ++ "\nstdout:\n" ++ cmdOut ++ "\nstderr:\n" ++ cmdErr
                assertEqual ctx (ExitFailure 1) returnCode
                assertEqual ctx ("acton: File does not exist: " ++ file ++ "\n") cmdErr
                assertEqual ctx "" cmdOut
          createDirectoryIfMissing True (proj </> "src")
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"missing_file\""
            , "fingerprint = " ++ mkFp "missing_file"
            ]
          writeFile (proj </> "src" </> "main.act") $ unlines
            [ "actor main(env):"
            , "    action def __startup__():"
            , "        env.exit(0)"
            ]
          assertMissing "acton FILE outside a project" tmp [missing] missing
          assertMissing "acton build FILE outside a project" tmp ["build", missing] missing
          assertMissing "acton FILE in a project" proj ["src/missing.act"] "src/missing.act"
          assertMissing "acton build FILE in a project" proj ["build", "src/missing.act"] "src/missing.act"
          assertMissing "acton build FILE FILE in a project" proj ["build", "src/main.act", "src/missing.act"] "src/missing.act"
          outExists <- doesDirectoryExist (proj </> "out")
          assertBool "a missing file should not build the project" (not outExists)
  , testCase "a member left out of a field list stops the build" $ do
        -- The .c of a module checks the field list of each instance struct
        -- that the module declares against the struct, in chunks of 64 words
        -- (ACTON_GC_CHECK_FIELDS and ACTON_GC_CHECK_WORDS in
        -- base/rts/common.h). The generated header without the str member of
        -- Holder's list, at word 1, must not compile, and neither must the
        -- header without the member f62 of Wide's list, at word 64, which
        -- only the check of chunk 1 covers, nor the header without the
        -- member z of Vectored's list, at word 67, after the vector of eight
        -- floats of its FixedArray[8, float] at words 59 to 66: the check of
        -- chunk 1 exists only if the vector counts as eight words.
        -- --only-build compiles the C that is in out/types as it is.
        withFieldListProject $ \header build -> do
          (code, out, err) <- build ["build"]
          assertEqual ("the project builds:\n" ++ out ++ err) ExitSuccess code
          h <- readFile header
          let leftOut struct name check = do
                let member = "$F(struct " ++ struct ++ ", " ++ name ++ ", $X)"
                    hasMember = isInfixOf member
                    -- The line of the member becomes empty, or a bare line
                    -- continuation if it ends in one, so that the macro of
                    -- the list keeps its other members and does not run
                    -- into the line after it
                    blank l = if "\\" `isSuffixOf` l then "    \\" else ""
                    kept = map (\l -> if hasMember l then blank l else l) (lines h)
                assertEqual ("the header has one line " ++ member) 1 (length (filter hasMember (lines h)))
                writeFile header (unlines kept)
                (code', out', err') <- build ["build", "--only-build"]
                let ctx = "stdout:\n" ++ out' ++ "\nstderr:\n" ++ err'
                assertBool ("the build without the member fails\n" ++ ctx) (code' /= ExitSuccess)
                assertBool ("the check names the struct and the missing member\n" ++ ctx)
                  ((struct ++ ": a member is missing from the field list") `isInfixOf` (out' ++ err'))
                assertBool ("the check that fails is " ++ check ++ "\n" ++ ctx) (check `isInfixOf` (out' ++ err'))
                assertEqual ("the check is the only error of the C compiler\n" ++ ctx) 1 (length (cErrorLines (out' ++ err')))
          leftOut "gc_field_listQ_fieldsQ_Holder" "s"
            "ACTON_GC_CHECK_FIELDS(struct gc_field_listQ_fieldsQ_Holder, gc_field_listQ_fieldsQ_HolderG_GCFIELDS, 1)"
          leftOut "gc_field_listQ_fieldsQ_Wide" "f62"
            "ACTON_GC_CHECK_WORDS(struct gc_field_listQ_fieldsQ_Wide, gc_field_listQ_fieldsQ_WideG_GCFIELDS, 1)"
          leftOut "gc_field_listQ_fieldsQ_Vectored" "z"
            "ACTON_GC_CHECK_WORDS(struct gc_field_listQ_fieldsQ_Vectored, gc_field_listQ_fieldsQ_VectoredG_GCFIELDS, 1)"
  , testCase "a subclass struct that lacks a member of its parent stops the build" $ do
        -- The list of Child starts with the list of Parent, whose entries name
        -- struct Parent, and goes on with s and n, which Child declares
        -- itself. Struct Child holds the optional int o of Parent in the line
        -- of the layout macro of o, and the code reads and writes o through
        -- the macros of Parent. The generated header without that line in
        -- struct Child compiles, and the entries of Parent and of Child still
        -- cover every word of Child, so the check of the words passes. Only the
        -- check of the list of the parent (ACTON_GC_CHECK_PARENT in
        -- base/rts/common.h) stops the build: o of Parent ends after the start
        -- of s.
        withFieldListProject $ \header build -> do
          (code, out, err) <- build ["build"]
          assertEqual ("the project builds:\n" ++ out ++ err) ExitSuccess code
          h <- readFile header
          let struct = "struct gc_field_listQ_fieldsQ_Child"
              layout = "    gc_field_listQ_fieldsQ_ChildG_optional_layout_o"
              kept = filter (/= layout) (lines h)
          assertEqual ("the header has one line " ++ layout) (length (lines h) - 1) (length kept)
          writeFile header (unlines kept)
          (code', out', err') <- build ["build", "--only-build"]
          let ctx = "stdout:\n" ++ out' ++ "\nstderr:\n" ++ err'
          assertBool ("the build without the member fails\n" ++ ctx) (code' /= ExitSuccess)
          assertBool ("the check names the struct and its first own member\n" ++ ctx)
            ((struct ++ ": a member of the parent's field list ends after the start of s, the first member that "
              ++ struct ++ " declares itself") `isInfixOf` (out' ++ err'))
          assertEqual ("the check is the only error of the C compiler\n" ++ ctx) 1 (length (cErrorLines (out' ++ err')))
  , testCase "an instance struct written in C has its field list checked" $ do
        -- A class whose __init__ is NotImplemented has its instance struct
        -- written in C. test/project/c_struct/src/main.ext.c writes those of
        -- Handle and Counted with their field lists, from which the module
        -- initialization makes the descriptors in their class structs, and
        -- the .c of the module checks the lists after the C extension.
        -- Counted subclasses Countable, whose objects hold no attributes, and
        -- the program calls the method that Counted inherits from it. It
        -- prints the words that the descriptors name: word 2 of Handle, its
        -- str member, and none of Counted. Without the line of the str member
        -- in the list of Handle, the build stops.
        withCStructProject $ \proj ext build -> do
          (code, out, err) <- build
          assertEqual ("the project builds:\n" ++ out ++ err) ExitSuccess code
          (runCode, runOut, runErr) <- readCreateProcessWithExitCode
            (proc (proj </> "out" </> "bin" </> "main") []){ cwd = Just proj } ""
          assertEqual ("the program runs:\n" ++ runOut ++ runErr) ExitSuccess runCode
          assertEqual "the attributes and the words that the descriptors name"
            "c_struct 5 five 2 countable [2] []\n" runOut
          c <- readFile ext
          let member = "F(struct c_structQ_mainQ_Handle, name, X)"
              kept = filter (not . isInfixOf member) (lines c)
          assertEqual ("main.ext.c has one line " ++ member) (length (lines c) - 1) (length kept)
          writeFile ext (unlines kept)
          (code', out', err') <- build
          let ctx = "stdout:\n" ++ out' ++ "\nstderr:\n" ++ err'
          assertBool ("the build without the member fails\n" ++ ctx) (code' /= ExitSuccess)
          assertBool ("the check names the struct\n" ++ ctx)
            ("struct c_structQ_mainQ_Handle: a member is missing from the field list" `isInfixOf` (out' ++ err'))
  , testCase "an instance struct written in C without a field list stops the build" $ do
        -- Without the field list of Handle in main.ext.c, the .c of the
        -- module stops the build with a message that names the list and the
        -- section of the guide on classes written in C, and so it does
        -- without the list of Counted. The .c defines a missing list as empty
        -- only after all its checks, so that the module initialization, which
        -- makes the descriptor from the list, adds no error.
        forM_ [("Handle", 3), ("Counted", 2)] $ \(cls, listed) -> withCStructProject $ \_ ext build -> do
          c <- IO.readFile' ext
          let struct = "c_structQ_mainQ_" ++ cls
              inList l = (struct ++ "G_GCFIELDS") `isInfixOf` l || ("F(struct " ++ struct ++ ",") `isInfixOf` l
              kept = filter (not . inList) (lines c)
          assertEqual ("main.ext.c has " ++ show listed ++ " lines of the list of " ++ cls) (length (lines c) - listed) (length kept)
          writeFile ext (unlines kept)
          (code, out, err) <- build
          let ctx = "stdout:\n" ++ out ++ "\nstderr:\n" ++ err
          assertBool ("the build without the list of " ++ cls ++ " fails\n" ++ ctx) (code /= ExitSuccess)
          assertBool ("the message names the list and the guide\n" ++ ctx)
            (("class " ++ cls ++ " has its instance struct written in C: define its field list "
              ++ struct ++ "G_GCFIELDS next to struct " ++ struct ++ " "
              ++ "(https://acton.guide/ext/integrating_c_library.html#classes-written-in-c)") `isInfixOf` (out ++ err))
          assertEqual ("the message is the only error of the C compiler\n" ++ ctx) 1 (length (cErrorLines (out ++ err)))
  , testCase "NotImplemented bodies written in Zig" $ do
        -- In test/project/zig_ext, main.ext.zig writes twice of main.act in
        -- Zig and imports helper.zig, which holds the number that twice adds.
        -- The program prints twice(20). After an edit of helper.zig, which
        -- neither main.act nor main.ext.zig sees, the next build compiles
        -- the Zig again and the program prints the new sum. With a
        -- main.ext.c next to the .ext.zig, the build stops with a message
        -- that names both.
        withCProject "zig_ext" $ \proj build -> do
          let buildAndRun label = do
                (code, out, err) <- build
                assertEqual (label ++ ": the project builds\n" ++ out ++ err) ExitSuccess code
                (runCode, runOut, runErr) <- readCreateProcessWithExitCode
                  (proc (proj </> "out" </> "bin" </> "main") []){ cwd = Just proj } ""
                assertEqual (label ++ ": the program runs\n" ++ runOut ++ runErr) ExitSuccess runCode
                return runOut
          buildAndRun "the first build" >>= assertEqual "twice(20) with 2 added" "42\n"
          writeFile (proj </> "src" </> "helper.zig") "pub const extra = 3;\n"
          buildAndRun "the build after an edit of helper.zig" >>= assertEqual "twice(20) with 3 added" "43\n"
          writeFile (proj </> "src" </> "main.ext.c") ""
          (code, out, err) <- build
          assertBool ("the build of a module with both fails\n" ++ out ++ err) (code /= ExitSuccess)
          assertBool ("the message names both files\n" ++ out ++ err)
            ("has both main.ext.c and main.ext.zig" `isInfixOf` (out ++ err))
  , testCase "a class written in C cannot be subclassed" $ do
        -- In test/project/c_subclass, the C extension of module base writes
        -- the instance structs of Base and Plain, Base with two attributes
        -- that it declares in Acton, x and the optional o, and Plain without,
        -- and only there are their structs and field lists complete. In base,
        -- Sub subclasses Base, SubSub subclasses Sub, Twin, written in C as
        -- well, subclasses Plain and Thick, written in C as well, subclasses
        -- Base. In main, Other subclasses Base, OtherPlain subclasses Plain,
        -- Grand subclasses Sub, GreatGrand subclasses Grand and Wide, written
        -- in C as well, subclasses Base, and the .c of main finds that Base
        -- and Plain are written in C because base.h defines no list for them.
        -- The structs of Thick and Wide hold only the attribute that each
        -- declares itself, not x and o, and the program reads o of Grand and
        -- of a Sub of base. Each of the nine classes stops the build with one
        -- #error that names the class written in C that it descends from and
        -- states the rule, and there is no other error.
        withCProject "c_subclass" $ \_ build -> do
          (code, out, err) <- build
          let ctx = "stdout:\n" ++ out ++ "\nstderr:\n" ++ err
              other = " of module c_subclass.base"
          assertBool ("the build fails\n" ++ ctx) (code /= ExitSuccess)
          forM_ [ ("Sub", "Base", ""), ("SubSub", "Base", ""), ("Twin", "Plain", ""), ("Thick", "Base", "")
                , ("Other", "Base", other), ("OtherPlain", "Plain", other)
                , ("Grand", "Base", other), ("GreatGrand", "Base", other), ("Wide", "Base", other) ] $ \(c, p, m) ->
            assertBool ("the message for " ++ c ++ " states the rule\n" ++ ctx)
              (("class " ++ c ++ " subclasses " ++ p ++ m ++ ", whose instance struct is written in C: "
                ++ "a class written in C cannot be subclassed "
                ++ "(https://acton.guide/ext/integrating_c_library.html#classes-written-in-c)") `isInfixOf` (out ++ err))
          assertEqual ("the nine messages are the only errors of the C compiler\n" ++ ctx) 9 (length (cErrorLines (out ++ err)))
  , testCase "a class written in C can only subclass classes whose objects hold no attributes" $ do
        -- The struct of a class written in C never follows the layout of the
        -- struct of another class: the struct of each of its ancestors but
        -- object and value is as large as the struct of object. In
        -- test/project/c_parent, Labeled is written in C and subclasses
        -- Local, which declares an attribute, Remote subclasses Named of
        -- module base, which declares one, and Failure subclasses
        -- Exception. Each of them stops the build at a static assertion that
        -- names the class, its parent and the rule, where the C compiler
        -- names the struct that is larger, and there is no other error. The
        -- structs of Labeled, Remote and Failure hold no member for n, name
        -- and error_message, which they inherit and the program reads, nor
        -- for _exception_show of Failure. Plain, written in C, subclasses
        -- Empty, which declares no attribute, and gives no error.
        withCProject "c_parent" $ \_ build -> do
          (code, out, err) <- build
          let ctx = "stdout:\n" ++ out ++ "\nstderr:\n" ++ err
              failed = filter ("static assertion failed" `isInfixOf`) (cErrorLines (out ++ err))
          assertBool ("the build fails\n" ++ ctx) (code /= ExitSuccess)
          forM_ [ ("Labeled", "Local", "c_parentQ_mainQ_Local"), ("Remote", "Named", "c_parentQ_baseQ_Named")
                , ("Failure", "Exception", "B_Exception") ] $ \(c, p, s) ->
            assertBool ("the static assertion of " ++ c ++ " names struct " ++ s ++ " and states the rule\n" ++ ctx)
              (any (\l -> ("'sizeof(struct " ++ s ++ ") == sizeof(struct B_object)'") `isInfixOf` l
                          && ("class " ++ c ++ " has its instance struct written in C and subclasses " ++ p ++ ": "
                              ++ "a class written in C can only subclass classes whose objects hold no attributes "
                              ++ "(https://acton.guide/ext/integrating_c_library.html#classes-written-in-c)") `isInfixOf` l)
                   failed)
          assertEqual ("the three static assertions are the only errors of the C compiler\n" ++ ctx)
            (3, 3) (length failed, length (cErrorLines (out ++ err)))
  , testCase "a module that uses subclasses of classes written in C gets no error" $ do
        -- In test/project/c_third, the C extension of module base writes the
        -- instance structs of Base, with an int, an optional int and a str,
        -- and of Cell[T], with a T and an optional T, and only there are they
        -- complete. Sub subclasses Base and IntCell subclasses Cell[int] in
        -- base, and in mid Other subclasses Base and Near, written in C,
        -- subclasses Sub. Module main declares no class and reads and writes
        -- the attributes that Sub, IntCell and Other inherit, through the
        -- headers of base and mid, and mid reads and writes those that Near
        -- inherits from Base, in the struct of Sub, which is complete there.
        -- Each of the four stops the build with the #error of the rule in its
        -- module, and there is no other error.
        withCProject "c_third" $ \_ build -> do
          (code, out, err) <- build
          let ctx = "stdout:\n" ++ out ++ "\nstderr:\n" ++ err
              other = " of module c_third.base"
          assertBool ("the build fails\n" ++ ctx) (code /= ExitSuccess)
          forM_ [ ("Sub", "Base", ""), ("IntCell", "Cell", ""), ("Other", "Base", other), ("Near", "Base", other) ] $ \(c, p, m) ->
            assertBool ("the message for " ++ c ++ " states the rule\n" ++ ctx)
              (("class " ++ c ++ " subclasses " ++ p ++ m ++ ", whose instance struct is written in C: "
                ++ "a class written in C cannot be subclassed "
                ++ "(https://acton.guide/ext/integrating_c_library.html#classes-written-in-c)") `isInfixOf` (out ++ err))
          assertEqual ("the four messages are the only errors of the C compiler\n" ++ ctx) 4 (length (cErrorLines (out ++ err)))
  , testCase "dynamic module library build" $ do
        withSystemTempDirectory "acton-dynamic-module-build" $ \proj -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let srcDir = proj </> "src"
              binPath = proj </> "out" </> "bin" </> "b"
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
          createDirectoryIfMissing True srcDir
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"dynamic_module_build\""
            , "fingerprint = " ++ mkFp "dynamic_module_build"
            , "libraries = {"
            , "    \"a\": (modules=[\"a\", \"c\"], linkage=\"dynamic\")"
            , "}"
            ]
          writeFile (srcDir </> "a.act") $ unlines
            [ "def foo() -> str:"
            , "    return \"hello\""
            ]
          -- A string of one character is an element of a table in base, so liba
          -- has pointers to two elements of one table.
          writeFile (srcDir </> "c.act") $ unlines
            [ "def bar() -> str:"
            , "    return \"k\" + \"e\" + \"pt\""
            ]
          writeFile (srcDir </> "b.act") $ unlines
            [ "import a"
            , "import c"
            , ""
            , "actor main(env: Env):"
            , "    action def __startup__():"
            , "        print(a.foo())"
            , "        print(c.bar())"
            , "        env.exit(0)"
            ]
          (returnCode, _cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe ["build", "--color", "never", "src/b.act"]){ cwd = Just proj } ""
          assertEqual ("acton should build executable with dynamic module library: " ++ cmdErr) ExitSuccess returnCode
          libs <- listDirectory (proj </> "out" </> "lib")
          assertBool "expected generated dynamic liba library"
            (any (\f -> "liba." `isPrefixOf` f && takeExtension f /= ".a") libs)
          (runCode, runOut, runErr) <- readCreateProcessWithExitCode (proc binPath []) ""
          assertEqual ("dynamic executable should run: " ++ runErr) ExitSuccess runCode
          assertEqual "dynamic executable output" "hello\nkept\n" runOut
          writeFile (srcDir </> "a.act") $ unlines
            [ "def foo() -> str:"
            , "    return \"updated\""
            ]
          (rebuildCode, _rebuildOut, rebuildErr) <- readCreateProcessWithExitCode (proc actonExe ["build", "--color", "never", "src/a.act"]){ cwd = Just proj } ""
          assertEqual ("acton should rebuild the full dynamic library after one module changes: " ++ rebuildErr) ExitSuccess rebuildCode
          (rerunCode, rerunOut, rerunErr) <- readCreateProcessWithExitCode (proc binPath []) ""
          assertEqual ("dynamic executable should run after dynamic library rebuild: " ++ rerunErr) ExitSuccess rerunCode
          assertEqual "dynamic executable output after dynamic library rebuild" "updated\nkept\n" rerunOut
#if defined(darwin_HOST_OS)
          (rpathCode, rpathOut, rpathErr) <- readCreateProcessWithExitCode (proc "otool" ["-l", binPath]) ""
          assertEqual ("otool should inspect dynamic executable: " ++ rpathErr) ExitSuccess rpathCode
          assertBool "dynamic executable should search output lib directory"
            ("@executable_path/../lib" `isInfixOf` rpathOut)
          assertBool "dynamic executable should search executable-local lib directory"
            ("@executable_path/lib" `isInfixOf` rpathOut)
          assertBool "dynamic executable should search executable directory"
            ("path @executable_path (offset" `isInfixOf` rpathOut)
#endif
  , testCase "release dynamic module library build" $ do
        -- liba resolves the symbols of base it uses against the executable
        -- when the executable loads it. Class Foo, the list and the range loop
        -- in module a use symbols that module b does not use, for example
        -- B_OrdD_strG_witness, B_mk_list and $rangeD_U_init. A release build
        -- links the executable with dead stripping, which must keep them.
        withSystemTempDirectory "acton-release-dynamic-module-build" $ \proj -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let srcDir = proj </> "src"
              binPath = proj </> "out" </> "bin" </> "b"
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
          createDirectoryIfMissing True srcDir
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"release_dynamic_module_build\""
            , "fingerprint = " ++ mkFp "release_dynamic_module_build"
            , "libraries = {"
            , "    \"a\": (modules=[\"a\"], linkage=\"dynamic\")"
            , "}"
            ]
          writeFile (srcDir </> "a.act") $ unlines
            [ "class Foo(object):"
            , "    v: int"
            , "    def __init__(self, v: int):"
            , "        self.v = v"
            , ""
            , "def total(n: int) -> int:"
            , "    foos = []"
            , "    for i in range(n):"
            , "        foos.append(Foo(i))"
            , "    s = 0"
            , "    for f in foos:"
            , "        s += f.v"
            , "    return s"
            ]
          writeFile (srcDir </> "b.act") $ unlines
            [ "import a"
            , ""
            , "actor main(env: Env):"
            , "    action def __startup__():"
            , "        print(a.total(100))"
            , "        env.exit(0)"
            ]
          (returnCode, _cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe ["build", "--release", "--color", "never"]){ cwd = Just proj } ""
          assertEqual ("acton should build release executable with dynamic module library: " ++ cmdErr) ExitSuccess returnCode
          (runCode, runOut, runErr) <- readCreateProcessWithExitCode (proc binPath []) ""
          assertEqual ("release dynamic executable should load liba and run: " ++ runErr) ExitSuccess runCode
          assertEqual "release dynamic executable output" "4950\n" runOut
  , testCase "dynamic module library imports" $ do
        -- Module a in liba imports the std modules std.base64 and std.math and
        -- the project module c, and module b imports none of them. liba
        -- resolves their symbols against the executable when the executable
        -- loads it, so the executable must contain all three modules. The
        -- second build reads a and c from their cached interfaces.
        withSystemTempDirectory "acton-dynamic-module-imports" $ \proj -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let srcDir = proj </> "src"
              binPath = proj </> "out" </> "bin" </> "b"
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
          createDirectoryIfMissing True srcDir
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"dynamic_module_imports\""
            , "fingerprint = " ++ mkFp "dynamic_module_imports"
            , "libraries = {"
            , "    \"a\": (modules=[\"a\"], linkage=\"dynamic\")"
            , "}"
            ]
          writeFile (srcDir </> "a.act") $ unlines
            [ "import std.base64"
            , "import std.math"
            , "import c"
            , ""
            , "def greeting() -> str:"
            , "    return std.base64.encode(c.name().encode()).decode() + \" \" + str(int(std.math.sqrt(16.0)))"
            ]
          writeFile (srcDir </> "c.act") $ unlines
            [ "def name() -> str:"
            , "    return \"hello\""
            ]
          writeFile (srcDir </> "b.act") $ unlines
            [ "import a"
            , ""
            , "actor main(env: Env):"
            , "    action def __startup__():"
            , "        print(a.greeting())"
            , "        env.exit(0)"
            ]
          (returnCode, _cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe ["build", "--color", "never"]){ cwd = Just proj } ""
          assertEqual ("acton should build executable with dynamic module library: " ++ cmdErr) ExitSuccess returnCode
          (runCode, runOut, runErr) <- readCreateProcessWithExitCode (proc binPath []) ""
          assertEqual ("dynamic executable should load liba and run: " ++ runErr) ExitSuccess runCode
          assertEqual "dynamic executable output" "aGVsbG8= 4\n" runOut
          writeFile (srcDir </> "b.act") $ unlines
            [ "import a"
            , ""
            , "actor main(env: Env):"
            , "    action def __startup__():"
            , "        print(a.greeting())"
            , "        print(a.greeting())"
            , "        env.exit(0)"
            ]
          (rebuildCode, _rebuildOut, rebuildErr) <- readCreateProcessWithExitCode (proc actonExe ["build", "--color", "never"]){ cwd = Just proj } ""
          assertEqual ("acton should rebuild executable with dynamic module library: " ++ rebuildErr) ExitSuccess rebuildCode
          (rerunCode, rerunOut, rerunErr) <- readCreateProcessWithExitCode (proc binPath []) ""
          assertEqual ("rebuilt dynamic executable should load liba and run: " ++ rerunErr) ExitSuccess rerunCode
          assertEqual "rebuilt dynamic executable output" "aGVsbG8= 4\naGVsbG8= 4\n" rerunOut
  , sequentialTestGroup "repl" AllSucceed
    [ testCase "renders retained session and eval source" $ do
        let inputs =
              [ "def label() -> str:\n    return \"old function\""
              , "def label() -> str:\n    return \"new function\""
              , "answer = 42"
              , "import std.math"
              , "class Box(object):\n    def __init__(self, name: str):\n        self.name = name\n    def describe(self) -> str:\n        return \"class \" + self.name"
              , "actor Foo():\n    action def __startup__():\n        print(\"old Foo\")"
              , "actor Foo():\n    action def __startup__():\n        print(\"hello from Foo\")"
              ]
        st <- foldM Repl.addReplInput Repl.emptyReplState inputs
        let sessionSrc = Repl.renderReplSessionSource st
            evalSrc = Repl.renderReplEvalSource st (Repl.ReplExpr "std.math.sqrt(9.0)")
        assertBool "repl should retain declarations in session module"
          ("actor Foo():" `isInfixOf` sessionSrc)
        assertBool "repl should retain classes in session module"
          ("class Box(object):" `isInfixOf` sessionSrc)
        assertBool "repl should retain latest function definition in session module"
          ("return \"new function\"" `isInfixOf` sessionSrc)
        assertBool "repl should drop replaced function definitions"
          (not ("return \"old function\"" `isInfixOf` sessionSrc))
        assertBool "repl eval should import session module"
          ("from repl_session import *" `isInfixOf` evalSrc)
        assertBool "repl eval should retain imports used by expressions"
          ("import std.math" `isInfixOf` evalSrc)
        assertBool "repl eval should replay retained setup"
          ("answer = 42" `isInfixOf` evalSrc)
        assertBool "repl eval should not duplicate retained declarations"
          (not ("actor Foo():" `isInfixOf` evalSrc))
        assertBool "repl eval should not duplicate retained classes"
          (not ("class Box(object):" `isInfixOf` evalSrc))

    , testCase "renders empty session after reset" $ do
        st <- Repl.addReplInput Repl.emptyReplState "def gone() -> str:\n    return \"leak\""
        assertBool "repl should render retained definitions before reset"
          ("def gone()" `isInfixOf` Repl.renderReplSessionSource st)
        assertEqual "repl reset should render empty session"
          "<empty>\n" (Repl.renderReplState Repl.emptyReplState)
        assertBool "repl reset should rewrite session source"
          (not ("def gone()" `isInfixOf` Repl.renderReplSessionSource Repl.emptyReplState))

    , testCase "finds an embed expression in an input of every kind" $ do
        forM_ [ "embed(\"web/a.txt\")"
              , "len(embed(\"web/a.txt\"))"
              , "page = embed(\"web/a.txt\")"
              , "def page() -> bytes:\n    return embed(\"web/a.txt\")"
              , "class Page(object):\n    def body(self) -> bytes:\n        return embed(\"web/a.txt\")"
              , "for part in [embed(\"web/a.txt\")]:\n    print(part)"
              ] $ \input -> do
          found <- Repl.replHasEmbed input
          assertBool ("repl should find the embed expression in: " ++ input) found
        forM_ [ "\"embed(web/a.txt)\"", "embedded = 3", "2 + 2", "import std.math", "print(\"embed\")", "x = (" ] $ \input -> do
          found <- Repl.replHasEmbed input
          assertBool ("repl should find no embed expression in: " ++ input) (not found)

    , testCase "refuses embed at the prompt" $ do
        withSystemTempDirectory "acton-repl-embed" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          writeFile (tmp </> "a.txt") "abc"
          let input = unlines
                [ "embed(\"a.txt\")"
                , "page = embed(\"a.txt\")"
                , "def page() -> bytes:"
                , "    return embed(\"a.txt\")"
                , ""
                , "2 + 2"
                , ":show"
                , ":q"
                ]
              refusal = "embed is not available at the prompt. Write it in a module\n"
          (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode
            (proc actonExe ["repl", "--color", "never", "--tempdir", tmp]) { cwd = Just tmp } input
          assertEqual ("acton repl should exit successfully: " ++ cmdErr) ExitSuccess returnCode
          assertEqual ("repl should refuse each input that holds embed: " ++ cmdErr)
            3 (length (splitOn refusal cmdErr) - 1)
          assertBool ("repl should evaluate the input after a refusal: " ++ cmdOut)
            ("4\n" `isInfixOf` cmdOut)
          assertBool ("repl should keep no refused input: " ++ cmdOut)
            ("<empty>\n" `isInfixOf` cmdOut)

    , testCase "retains definitions, resets, and rejects failed setup" $ do
        actonExe <- canonicalizePath "../../dist/bin/acton"
        let input = unlines
              [ "def label() -> str:"
              , "    return \"old function\""
              , ""
              , "def label() -> str:"
              , "    return \"new function\""
              , ""
              , "label()"
              , "answer = 42"
              , "answer"
              , "import std.math"
              , "std.math.sqrt(9.0)"
              , "print(\"direct print\")"
              , "proc def log():"
              , "    print(\"proc call\")"
              , ""
              , "log()"
              , "class Box(object):"
              , "    def __init__(self, name: str):"
              , "        self.name = name"
              , "    def describe(self) -> str:"
              , "        return \"class \" + self.name"
              , ""
              , "Box(\"method\").describe()"
              , "class Speaker(object):"
              , "    def __init__(self):"
              , "        pass"
              , "    proc def say(self):"
              , "        print(\"method proc\")"
              , ""
              , "Speaker().say()"
              , "class Other(object):"
              , "    def __init__(self):"
              , "        pass"
              , "    def say(self) -> str:"
              , "        return \"pure method\""
              , ""
              , "Other().say()"
              , "actor Foo():"
              , "    action def __startup__():"
              , "        print(\"old Foo\")"
              , "    action def ready():"
              , "        pass"
              , ""
              , "actor Foo():"
              , "    action def __startup__():"
              , "        print(\"hello from Foo\")"
              , "    action def ready():"
              , "        pass"
              , ""
              , "f = Foo()"
              -- Construction does not wait for startup; a subsequent message does.
              , "f.ready()"
              , "def gone() -> str:"
              , "    return \"reset leak\""
              , ""
              , "gone()"
              , ":reset"
              , ":show"
              , "gone()"
              , "x = 1 / 0"
              , "2 + 2"
              , ":show"
              , ":q"
              ]
        (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode
          (proc actonExe ["repl", "--color", "never"]) input
        assertEqual ("acton repl should exit successfully: " ++ cmdErr) ExitSuccess returnCode
        assertBool "repl should evaluate retained functions"
          ("new function\n" `isInfixOf` cmdOut)
        assertBool "repl should replace redefined functions"
          (not ("old function\n" `isInfixOf` cmdOut))
        assertBool "repl should evaluate retained local names"
          ("42\n" `isInfixOf` cmdOut)
        assertBool "repl should make retained imports visible to eval"
          ("acton> 3\n" `isInfixOf` cmdOut)
        assertBool "repl should run direct print calls without printing None"
          ("direct print\n" `isInfixOf` cmdOut)
        assertBool "repl should run retained proc calls without printing None"
          ("proc call\n" `isInfixOf` cmdOut)
        assertBool "repl should evaluate retained class methods"
          ("class method\n" `isInfixOf` cmdOut)
        assertBool "repl should run effectful retained methods without printing None"
          ("method proc\n" `isInfixOf` cmdOut)
        assertBool "repl should still print unrelated pure methods with the same name"
          ("pure method\n" `isInfixOf` cmdOut)
        assertBool "repl should not print None for None-valued expressions"
          (not ("None\n" `isInfixOf` cmdOut))
        assertBool "repl should run effectful retained assignments"
          ("hello from Foo\n" `isInfixOf` cmdOut)
        assertBool "repl should replace redefined declarations"
          (not ("old Foo\n" `isInfixOf` cmdOut))
        assertBool "repl should not retain effectful assignments at module top level"
          (not ("Constraint violation" `isInfixOf` cmdErr))
        assertEqual "repl should only see pre-reset definitions before reset"
          1 (length (splitOn "reset leak\n" cmdOut) - 1)
        assertBool "repl should report empty session after reset"
          ("<empty>\n" `isInfixOf` cmdOut)
        assertBool "repl should report runtime assignment failure"
          ("Process exited with status 1\n" `isInfixOf` cmdErr)
        assertBool "repl should reject failing setup line"
          ("Input was not added to the session.\n" `isInfixOf` cmdErr)
        assertBool "repl should continue evaluating after reset"
          ("4\n" `isInfixOf` cmdOut)
        assertBool "repl should not retain failing setup line"
          (length (splitOn "<empty>\n" cmdOut) - 1 >= 2)

    , testCase "reused scratch starts with empty session" $ do
        actonExe <- canonicalizePath "../../dist/bin/acton"
        let firstInput = unlines
              [ "def gone() -> str:"
              , "    return \"leak\""
              , ""
              , "gone()"
              , ":q"
              ]
            secondInput = unlines
              [ ":show"
              , "gone()"
              , "2 + 2"
              , ":q"
              ]
        (firstCode, firstOut, firstErr) <- readCreateProcessWithExitCode
          (proc actonExe ["repl", "--color", "never"]) firstInput
        assertEqual ("first acton repl should exit successfully: " ++ firstErr) ExitSuccess firstCode
        assertEqual "first repl should see retained definition"
          1 (length (splitOn "leak\n" firstOut) - 1)
        (secondCode, secondOut, secondErr) <- readCreateProcessWithExitCode
          (proc actonExe ["repl", "--color", "never"]) secondInput
        assertEqual ("second acton repl should exit successfully: " ++ secondErr) ExitSuccess secondCode
        assertBool "reused repl should show empty in-memory session"
          ("<empty>\n" `isInfixOf` secondOut)
        assertEqual "reused repl should not call stale session definition"
          0 (length (splitOn "leak\n" secondOut) - 1)
        assertBool "reused repl should continue after stale name rejection"
          ("4\n" `isInfixOf` secondOut)

    , testCase "tempdir does not clobber parent project" $ do
        withSystemTempDirectory "acton-repl-tempdir-parent" $ \proj -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let input = unlines
                [ "2 + 2"
                , ":q"
                ]
              buildAct = proj </> "Build.act"
          writeFile buildAct "name = \"real_project\"\n"
          (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode
            (proc actonExe ["repl", "--color", "never", "--tempdir", proj]) input
          assertEqual ("acton repl should exit successfully: " ++ cmdErr) ExitSuccess returnCode
          assertBool "repl should evaluate in owned tempdir"
            ("4\n" `isInfixOf` cmdOut)
          parentBuildAct <- readFile buildAct
          assertEqual "repl should not overwrite parent Build.act"
            "name = \"real_project\"\n" parentBuildAct
          replBuildActExists <- doesFileExist (proj </> ".acton-repl" </> "Build.act")
          assertBool "repl should write Build.act in owned subdir" replBuildActExists

    , testCase "imports a std module as the first input" $ do
        -- The second input calls std.math from librepl_eval, which resolves
        -- the call against the executable, so the executable must contain
        -- std.math although the session has nothing else that uses it.
        withSystemTempDirectory "acton-repl-first-import" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let input = unlines
                [ "import std.math"
                , "std.math.sqrt(9.0)"
                , ":q"
                ]
          (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode
            (proc actonExe ["repl", "--color", "never", "--tempdir", tmp]) input
          assertEqual ("acton repl should exit successfully: " ++ cmdErr) ExitSuccess returnCode
          assertBool ("repl should evaluate a call of a std module imported first: " ++ cmdOut ++ cmdErr)
            ("acton> 3\n" `isInfixOf` cmdOut)

    , testCase "Ctrl-C stops the build of an input and keeps the session" $
        -- With stdin on a terminal the REPL reads with haskeline, which turns
        -- SIGINT into an Interrupt for the REPL thread. The REPL runs in a
        -- session of its own, so the terminal is not its controlling
        -- terminal and the test sends SIGINT itself. Zig is a script that
        -- exits at once for the warm-up and the first input and then sleeps,
        -- so each later input is still building when SIGINT comes. After the
        -- first Ctrl-C the REPL goes on in the handler of it, and the second
        -- Ctrl-C shows that one still reaches the REPL there.
        withSystemTempDirectory "acton-repl-interrupt" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let dist = takeDirectory (takeDirectory actonExe)
              system = tmp </> "system"
              calls = tmp </> "zig.calls"
              pidFile = tmp </> "zig.pid"
              quote path = "'" ++ path ++ "'"
          mapM_ createDirectory [system, tmp </> "home"]
          entries <- listDirectory dist
          forM_ (filter (/= "zig") entries) $ \entry ->
            PF.createSymbolicLink (dist </> entry) (system </> entry)
          WatchTests.writeExecutable (system </> "zig/zig")
            [ "echo call >> " ++ quote calls
            , "if [ $(wc -l < " ++ quote calls ++ ") -gt 2 ]; then"
            , "  echo $$ > " ++ quote (pidFile ++ ".new") ++ " && mv " ++ quote (pidFile ++ ".new") ++ " " ++ quote pidFile
            , "  exec sleep 600"
            , "fi"
            ]
          env0 <- getEnvironment
          zigs <- newIORef []
          let env = ("HOME", tmp </> "home") : filter ((/= "HOME") . fst) env0
              within what check = do
                let poll = check >>= maybe (threadDelay 50000 >> poll) return
                r <- System.Timeout.timeout (120*1000000) poll
                maybe (assertFailure ("timed out waiting for " ++ what)) return r
              zigPid = do
                there <- doesFileExist pidFile
                if not there then return Nothing else do
                  text <- BC.unpack <$> BS.readFile pidFile
                  return (listToMaybe [ fromIntegral (n :: Int) | (n, _) <- reads text ])
              gone pid = (PS.signalProcess PS.nullSignal pid >> return Nothing)
                           `catch` \(_ :: IOException) -> return (Just ())
              -- zig leads a process group of its own
              killZigs = readIORef zigs >>= mapM_ (\pid ->
                PS.signalProcessGroup PS.sigKILL pid `catch` \(_ :: IOException) -> return ())
          (master, slave) <- PT.openPseudoTerminal
          hIn <- PIO.dup slave >>= PIO.fdToHandle
          (_, Just hOut, Just hErr, ph) <- createProcess
            (proc actonExe ["repl", "--color", "never", "--syspath", system, "--tempdir", tmp </> "repl"])
              { cwd = Just tmp, env = Just env, new_session = True
              , std_in = UseHandle hIn, std_out = CreatePipe, std_err = CreatePipe }
          let typeLine line = void (PIOB.fdWrite master (BC.pack (line ++ "\n")))
              interrupt input = do
                typeLine input
                zig <- within ("the build of " ++ input) zigPid
                modifyIORef zigs (zig :)
                removeFile pidFile
                Just pid <- getPid ph
                PS.signalProcess PS.sigINT pid
                within ("the end of the build of " ++ input) (gone zig)
          (do mapM_ typeLine ["def answer() -> int:", "    return 42", ""]
              interrupt "lost = 1"
              interrupt "1 + 1"
              typeLine ":show"
              typeLine ":quit"
              code <- waitWithin ph
              out <- IO.hGetContents hOut
              err <- IO.hGetContents hErr
              assertEqual ("acton repl should exit successfully: " ++ err) ExitSuccess code
              assertEqual "repl should print nothing on stderr for Ctrl-C" "" err
              assertBool ("repl should keep the session: " ++ out) ("return 42" `isInfixOf` out)
              assertBool ("repl should keep no interrupted input: " ++ out) (not ("lost" `isInfixOf` out)))
            `onException` (terminateProcess ph >> waitForProcess ph)
            `finally` (killZigs >> mapM_ PIO.closeFd [master, slave])
    ]

  , testCase "deps" $ do
        (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (shell $ "rm -rf ../../test/compiler/test_deps/out") ""
        (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (shell $ "rm -rf ../../test/compiler/test_deps/deps/a/out") ""
        runActon "build" ExitSuccess False "../../test/compiler/test_deps/"

  , testCase "dbp selects provider subset and cached header interest" $ do
        withSystemTempDirectory "acton-dbp" $ \proj -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let name = "dbp_fixture"
              fp = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
              srcDir = proj </> "src"
              typesDir = proj </> "out" </> "types" </> "dbp_fixture"
              runBuild args = readCreateProcessWithExitCode (proc actonExe args){ cwd = Just proj } ""
              assertOk label (code, out, err) = do
                when (code /= ExitSuccess) $
                  putStrLn ("\nERROR: " ++ label ++ "\nSTDOUT:\n" ++ out ++ "STDERR:\n" ++ err)
                assertEqual label ExitSuccess code
                return (out ++ err)
              assertFails label (code, out, err) = do
                when (code == ExitSuccess) $
                  putStrLn ("\nERROR: " ++ label ++ " unexpectedly succeeded\nSTDOUT:\n" ++ out ++ "STDERR:\n" ++ err)
                assertBool label (code /= ExitSuccess)
                return (out ++ err)
              removeIfExists path = removeFile path `catch` \(_ :: IOException) -> return ()
          createDirectoryIfMissing True srcDir
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"" ++ name ++ "\""
            , "fingerprint = " ++ fp
            , ""
            ]
          writeFile (srcDir </> "provider.act") $ unlines
            [ "protocol Renderable:"
            , "    val : () -> int"
            , ""
            , "class Box(value):"
            , "    def __init__(self, x: int):"
            , "        self.x = x"
            , ""
            , "    def get(self) -> int:"
            , "        return self.x"
            , ""
            , "extension Box(Renderable):"
            , "    def val(self) -> int:"
            , "        return self.get()"
            , ""
            , "def make_box() -> Box:"
            , "    return Box(42)"
            , ""
            , "def render_box() -> int:"
            , "    return Box(7).val()"
            , ""
            , "def unused_0() -> int:"
            , "    return 0"
            , ""
            , "def unused_1() -> int:"
            , "    return 1"
            , ""
            , "class Container:"
            , "    def __init__(self):"
            , "        pass"
            , ""
            , "def local_container_name(x: object) -> bool:"
            , "    return isinstance(x, Container)"
            ]
          writeFile (srcDir </> "main.act") $ unlines
            [ "import provider"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        print(provider.make_box().get())"
            , "        env.exit(0)"
            ]
          firstLog <- assertOk "initial dbp build" =<<
            runBuild ["build", "--skip-build", "--verbose", "--color", "never"]
          assertBool "initial build should report DBP selection" ("DBP provider: total names" `isInfixOf` firstLog)
          assertBool "initial build should select a subset" ("selected closure" `isInfixOf` firstLog)
          providerC <- readFile (typesDir </> "provider.c")
          assertBool "selected provider C should include selected root" ("make_box" `isInfixOf` providerC)
          assertBool "selected provider C should omit unused definitions" (not ("unused_1" `isInfixOf` providerC))
          writeFile (srcDir </> "main.act") $ unlines
            [ "import provider"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        print(provider.unused_0())"
            , "        env.exit(0)"
            ]
          changedConsumerLog <- assertOk "changed consumer updates dbp selection" =<<
            runBuild ["build", "--skip-build", "--verbose", "--color", "never"]
          assertBool "changed consumer should rerun provider DBP" ("DBP provider: total names" `isInfixOf` changedConsumerLog)
          assertBool "changed consumer should make DBP codegen stale" ("generated code out of date" `isInfixOf` changedConsumerLog)
          providerC1b <- readFile (typesDir </> "provider.c")
          assertBool "changed consumer C should include newly interested root" ("unused_0" `isInfixOf` providerC1b)
          assertBool "changed consumer C should omit previously selected root" (not ("make_box" `isInfixOf` providerC1b))
          sameSelectionLog <- assertOk "cached dbp selection is up to date" =<<
            runBuild ["build", "--skip-build", "--verbose", "--color", "never"]
          assertBool "same selection should reuse cached consumer" ("Fresh main: using cached .tydb" `isInfixOf` sameSelectionLog)
          assertBool "same selection should skip provider back passes" ("generated code up to date" `isInfixOf` sameSelectionLog)
          let providerSupport = typesDir </> "provider.closures.inc"
          supportBefore <- readFile providerSupport
          removeFile providerSupport
          _ <- assertOk "missing support fragment is regenerated" =<<
            runBuild ["build", "--skip-build", "--verbose", "--color", "never"]
          supportAfter <- readFile providerSupport
          assertEqual "regenerated support must preserve the selected provider" supportBefore supportAfter
          removeFile (typesDir </> "provider.c")
          removeFile (typesDir </> "provider.h")
          secondLog <- assertOk "cached dbp build" =<<
            runBuild ["build", "--skip-build", "--verbose", "--color", "never"]
          assertBool "cached consumer should be reused" ("Fresh main: using cached .tydb" `isInfixOf` secondLog)
          assertBool "cached build should collect provider interest from headers" ("interested names 1" `isInfixOf` secondLog)
          assertBool "cached build should still select the dependency closure" ("selected closure" `isInfixOf` secondLog)
          writeFile (srcDir </> "main.act") $ unlines
            [ "import provider"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        f = provider.local_container_name"
            , "        print(\"ok\")"
            , "        env.exit(0)"
            ]
          _thirdLog <- assertOk "dbp local name shadows builtin" =<<
            runBuild ["build", "--skip-build", "--verbose", "--color", "never"]
          providerC2 <- readFile (typesDir </> "provider.c")
          assertBool "selected provider C should keep local Container dependency" ("providerQ_Container" `isInfixOf` providerC2)
          writeFile (srcDir </> "main.act") $ unlines
            [ "import provider"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        print(provider.render_box())"
            , "        env.exit(0)"
            ]
          fourthLog <- assertOk "dbp keeps extension" =<<
            runBuild ["build", "--skip-build", "--verbose", "--color", "never"]
          assertBool "extension selection should not fall back" (not ("fallback:" `isInfixOf` fourthLog))
          providerC3 <- readFile (typesDir </> "provider.c")
          assertBool "selected provider C should keep extension" ("providerQ_RenderableD_Box" `isInfixOf` providerC3)
          writeFile (srcDir </> "main.act") $ unlines
            [ "import provider"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        env.exit(0)"
            ]
          fifthLog <- assertOk "dbp empty interest" =<<
            runBuild ["build", "--skip-build", "--verbose", "--color", "never"]
          assertBool "empty interest should not fall back" (not ("fallback:" `isInfixOf` fifthLog))
          assertBool "empty interest should be reported" ("interested names 0" `isInfixOf` fifthLog)
          assertBool "empty interest should select empty closure" ("selected closure 0" `isInfixOf` fifthLog)
          providerC4 <- readFile (typesDir </> "provider.c")
          assertBool "empty provider C should omit provider definitions" (not ("make_box" `isInfixOf` providerC4))
          removeIfExists (typesDir </> "main.c")
          removeIfExists (typesDir </> "main.h")
          removeIfExists (typesDir </> "main.root.c")
          sixthLog <- assertOk "dbp keeps executable root actor" =<<
            runBuild ["build", "--verbose", "--color", "never"]
          assertBool "root module should report root seed" ("DBP main: total names" `isInfixOf` sixthLog)
          assertBool "root module should count root name" ("root names 1" `isInfixOf` sixthLog)
          mainC <- readFile (typesDir </> "main.c")
          assertBool "selected main C should keep root actor" ("mainQ_main" `isInfixOf` mainC)
          seventhLog <- assertOk "no-dbp disables dbp" =<<
            runBuild ["build", "--skip-build", "--verbose", "--no-dbp", "--color", "never"]
          assertBool "no-dbp should suppress provider DBP" (not ("DBP provider:" `isInfixOf` seventhLog))
          providerC5 <- readFile (typesDir </> "provider.c")
          assertBool "no-dbp provider C should include full module definitions" ("unused_1" `isInfixOf` providerC5)

  , testCase "dbp excludes explicit library boundary modules" $ do
        withSystemTempDirectory "acton-dbp-library-boundary" $ \proj -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let name = "dbp_library_boundary"
              fp = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
              srcDir = proj </> "src"
              typesDir = proj </> "out" </> "types" </> "dbp_library_boundary"
              runBuild args = readCreateProcessWithExitCode (proc actonExe args){ cwd = Just proj } ""
              assertOk label (code, out, err) = do
                when (code /= ExitSuccess) $
                  putStrLn ("\nERROR: " ++ label ++ "\nSTDOUT:\n" ++ out ++ "STDERR:\n" ++ err)
                assertEqual label ExitSuccess code
                return (out ++ err)
          createDirectoryIfMissing True srcDir
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"" ++ name ++ "\""
            , "fingerprint = " ++ fp
            , "libraries = {"
            , "    \"foo\": (modules=[\"a\", \"b\"], linkage=\"static\")"
            , "}"
            ]
          writeFile (srcDir </> "a.act") $ unlines
            [ "def used() -> int:"
            , "    return 1"
            , ""
            , "def unused_a() -> int:"
            , "    return 11"
            ]
          writeFile (srcDir </> "b.act") $ unlines
            [ "import a"
            , ""
            , "def exposed() -> int:"
            , "    return a.used()"
            , ""
            , "def unused_b() -> int:"
            , "    return 22"
            ]
          writeFile (srcDir </> "c.act") $ unlines
            [ "import b"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        print(b.exposed())"
            , "        env.exit(0)"
            ]
          logTxt <- assertOk "dbp skips library boundary" =<<
            runBuild ["build", "--skip-build", "--verbose", "--color", "never", "src/c.act"]
          writeFile (proj </> "log.txt") logTxt
          assertBool "internal library module should still run DBP"
            ("DBP a: total names" `isInfixOf` logTxt)
          assertBool "boundary library module should not run DBP"
            (not ("DBP b:" `isInfixOf` logTxt))
          aC <- readFile (typesDir </> "a.c")
          bC <- readFile (typesDir </> "b.c")
          assertBool "internal DBP module should keep used name" ("used" `isInfixOf` aC)
          assertBool "internal DBP module should omit unused name" (not ("unused_a" `isInfixOf` aC))
          assertBool "boundary module should be compiled whole" ("unused_b" `isInfixOf` bC)

  , testCase "dbp regenerates code after an import-only edit" $ do
        withSystemTempDirectory "acton-dbp-import-edit" $ \proj -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let name = "dbp_import_edit"
              fp = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
              srcDir = proj </> "src"
              typesDir = proj </> "out" </> "types" </> name
              build label = do
                (code, out, err) <- readCreateProcessWithExitCode
                  (proc actonExe ["build", "--skip-build", "--verbose", "--color", "never"]){ cwd = Just proj } ""
                when (code /= ExitSuccess) $
                  putStrLn ("\nERROR: " ++ label ++ "\nSTDOUT:\n" ++ out ++ "STDERR:\n" ++ err)
                assertEqual label ExitSuccess code
                return (out ++ err)
              writeProvider imports = writeFile (srcDir </> "provider.act") $ unlines $ imports ++
                [ ""
                , "def greeting() -> str:"
                , "    return \"hello\""
                ]
          createDirectoryIfMissing True srcDir
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"" ++ name ++ "\""
            , "fingerprint = " ++ fp
            ]
          writeFile (srcDir </> "main.act") $ unlines
            [ "import provider"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        print(provider.greeting())"
            , "        env.exit(0)"
            ]
          writeProvider ["import std.json"]
          firstLog <- build "initial build"
          assertBool "provider should be a deferred module" ("DBP provider: total names" `isInfixOf` firstLog)
          providerC <- readFile (typesDir </> "provider.c")
          assertBool "provider C should initialize std.json" ("stdQ_jsonQ___init__" `isInfixOf` providerC)
          writeProvider []
          _ <- build "build after removing the import"
          providerC2 <- readFile (typesDir </> "provider.c")
          providerH2 <- readFile (typesDir </> "provider.h")
          assertBool "provider C should no longer initialize std.json" (not ("stdQ_jsonQ___init__" `isInfixOf` providerC2))
          assertBool "provider header should no longer include std.json" (not ("std/json.h" `isInfixOf` providerH2))
          writeProvider ["import std.math"]
          _ <- build "build after adding an import"
          providerC3 <- readFile (typesDir </> "provider.c")
          assertBool "provider C should initialize std.math" ("stdQ_mathQ___init__" `isInfixOf` providerC3)

  , testCase "path dependency fetches transitive cached deps before discovery" $ do
        withSystemTempDirectory "acton-transitive-path-fetch" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          env0 <- getEnvironment
          let homeDir = tmp </> "home"
              rootProj = tmp </> "root"
              specProj = rootProj </> "spec"
              fakeHash = "transitive-hash-does-not-exist"
              envWithHome = ("HOME", homeDir) : filter ((/= "HOME") . fst) env0
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True (rootProj </> "src")
          createDirectoryIfMissing True (specProj </> "src")
          writeFile (rootProj </> "Build.act") $ unlines
            [ "name = \"root_proj\""
            , "fingerprint = " ++ mkFp "root_proj"
            , "dependencies = {"
            , "    \"spec\": (path=\"spec\")"
            , "}"
            , "zig_dependencies = {}"
            ]
          writeFile (rootProj </> "src" </> "main.act") $ unlines
            [ "actor main(env):"
            , "    action def __startup__():"
            , "        env.exit(0)"
            ]
          writeFile (specProj </> "Build.act") $ unlines
            [ "name = \"spec_proj\""
            , "fingerprint = " ++ mkFp "spec_proj"
            , "dependencies = {"
            , "    \"ghost\": (hash=\"" ++ fakeHash ++ "\")"
            , "}"
            , "zig_dependencies = {}"
            ]
          writeFile (specProj </> "src" </> "specproj.act") "def marker() -> int:\n    return 1\n"
          (returnCode, _cmdOut, cmdErr) <- readCreateProcessWithExitCode
            (proc actonExe ["build"]) { cwd = Just rootProj, env = Just envWithHome } ""
          assertEqual "acton should fail for unfetchable transitive dependency" (ExitFailure 1) returnCode
          assertBool "should fail during dependency fetch/copy, not later Build.act load"
            ("not present in Zig cache after fetch" `isInfixOf` cmdErr)
          assertBool "should not fail with missing Build.act in unresolved deps cache path"
            (not ("Missing Build.act in " `isInfixOf` cmdErr))

  , testCase "url dependency archive fetches without project build.zig" $ do
        withSystemTempDirectory "acton-url-dep-fetch" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          zigExe <- canonicalizePath "../../dist/zig/zig"
          env0 <- getEnvironment
          let homeDir = tmp </> "home"
              rootProj = tmp </> "root"
              depProj = tmp </> "dep"
              depArchive = tmp </> "dep.tar.gz"
              hashCwd = tmp </> "hash-cwd"
              zigCache = homeDir </> ".cache/acton/zig-global-cache"
              packageCache = zigCache </> "p"
              envWithHome = ("HOME", homeDir) : filter ((/= "HOME") . fst) env0
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
          createDirectoryIfMissing True homeDir
          createDirectoryIfMissing True (rootProj </> "src")
          createDirectoryIfMissing True (depProj </> "src")
          createDirectoryIfMissing True hashCwd
          createDirectoryIfMissing True zigCache
          writeFile (depProj </> "Build.act") $ unlines
            [ "name = \"dep\""
            , "fingerprint = " ++ mkFp "dep"
            , "dependencies = {}"
            , "zig_dependencies = {}"
            ]
          writeFile (depProj </> "src" </> "dep.act") "def marker() -> int:\n    return 1\n"
          (tarCode, tarOut, tarErr) <- readCreateProcessWithExitCode
            (proc "tar" ["-C", depProj, "-czf", depArchive, "."])
              { env = Just (("COPYFILE_DISABLE", "1") : filter ((/= "COPYFILE_DISABLE") . fst) env0) } ""
          assertEqual ("tar should create dependency archive\nstdout:\n" ++ tarOut ++ "\nstderr:\n" ++ tarErr)
            ExitSuccess tarCode
          writeFile (hashCwd </> "build.zig") $ unlines
            [ "const std = @import(\"std\");"
            , "pub fn build(b: *std.Build) void { _ = b; }"
            ]
          (hashCode, hashOut, hashErr) <- readCreateProcessWithExitCode
            (proc zigExe ["fetch", depArchive])
              { cwd = Just hashCwd
              , env = Just (("ZIG_GLOBAL_CACHE_DIR", zigCache) : filter ((/= "ZIG_GLOBAL_CACHE_DIR") . fst) env0)
              } ""
          assertEqual ("zig fetch should calculate dependency hash\nstdout:\n" ++ hashOut ++ "\nstderr:\n" ++ hashErr)
            ExitSuccess hashCode
          let depHash = dropWhileEnd isSpace (dropWhile isSpace hashOut)
          -- acton fetch has to fetch the archive itself.
          removePathForcibly packageCache
          writeFile (rootProj </> "Build.act") $ unlines
            [ "name = \"root\""
            , "fingerprint = " ++ mkFp "root"
            , "dependencies = {"
            , "    \"dep\": (url=\"" ++ depArchive ++ "\", hash=\"" ++ depHash ++ "\")"
            , "}"
            , "zig_dependencies = {}"
            ]
          writeFile (rootProj </> "src" </> "main.act") $ unlines
            [ "actor main(env):"
            , "    action def __startup__():"
            , "        env.exit(0)"
            ]
          (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode
            (proc actonExe ["fetch"]) { cwd = Just rootProj, env = Just envWithHome } ""
          assertEqual ("acton fetch should succeed\nstdout:\n" ++ cmdOut ++ "\nstderr:\n" ++ cmdErr)
            ExitSuccess returnCode
          depBuild <- doesFileExist (homeDir </> ".cache" </> "acton" </> "deps" </> ("dep-" ++ depHash) </> "Build.act")
          assertBool "fetched dependency should be extracted into Acton deps cache" depBuild

          -- Zig 0.16 could leave only an extracted global package directory.
          -- Zig 0.17 consumes the recompressed archive, including for packages
          -- reached through a local Zig dependency's manifest.
          let legacyCache = packageCache </> depHash
              cachedArchive = legacyCache ++ ".tar.gz"
              wrapper = tmp </> "wrapper"
              fetchZigDeps label zigDeps = do
                writeFile (rootProj </> "Build.act") $ unlines
                  [ "name = \"root\""
                  , "fingerprint = " ++ mkFp "root"
                  , "dependencies = {}"
                  , "zig_dependencies = " ++ zigDeps
                  ]
                (code, out, err) <- readCreateProcessWithExitCode
                  (proc actonExe ["fetch"]) { cwd = Just rootProj, env = Just envWithHome } ""
                assertEqual (label ++ "\n" ++ out ++ err) ExitSuccess code
                assertBool (label ++ " should materialize Zig's cached archive") =<< doesFileExist cachedArchive
          createDirectoryIfMissing True (legacyCache </> "src")
          copyFile (depProj </> "Build.act") (legacyCache </> "Build.act")
          copyFile (depProj </> "src/dep.act") (legacyCache </> "src/dep.act")
          removeFile cachedArchive
          removeFile depArchive
          fetchZigDeps "direct Zig dependency from a legacy cache"
            ("{\"dep\": (url=" ++ show depArchive ++ ", hash=" ++ show depHash ++ ")}")
          removeFile cachedArchive
          createDirectoryIfMissing True wrapper
          writeFile (wrapper </> "build.zig.zon") $ unlines
            [ ".{"
            , "    .dependencies = .{"
            , "        .dep = .{ .url = " ++ show depArchive ++ ", .hash = " ++ show depHash ++ " },"
            , "    },"
            , "}"
            ]
          fetchZigDeps "transitive Zig dependency from a legacy cache"
            ("{\"wrapper\": (path=" ++ show wrapper ++ ")}")

  , testCase "build.zig.zon uses canonical dep roots" $ do
        withSystemTempDirectory "acton-buildzig-zon-dedup" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          envWithHome <- ownHome tmp
          let rootProj = tmp </> "root"
              depKeep = rootProj </> "dep_keep"
              midProj = rootProj </> "mid"
              depDrop = tmp </> "dep_drop"
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
              writeBuildActAt :: FilePath -> String -> [(String, FilePath)] -> IO ()
              writeBuildActAt dir name deps = do
                createDirectoryIfMissing True (dir </> "src")
                let depsBody = intercalate ",\n"
                      [ "    \"" ++ depName ++ "\": (\n"
                        ++ "        path=" ++ show depPath ++ "\n"
                        ++ "    )"
                      | (depName, depPath) <- deps
                      ]
                    depsSection =
                      if null deps
                        then "dependencies = {}"
                        else "dependencies = {\n" ++ depsBody ++ "\n}"
                writeFile (dir </> "Build.act") $ unlines
                  [ "name = " ++ show name
                  , "fingerprint = " ++ mkFp name
                  , ""
                  , depsSection
                  , ""
                  , "zig_dependencies = {}"
                  ]
              runBuild dir = readCreateProcessWithExitCode
                (proc actonExe ["build"]) { cwd = Just dir, env = Just envWithHome } ""

          writeBuildActAt depKeep "dep" []
          writeFile (depKeep </> "src" </> "lib.act") $ unlines
            [ "def keep() -> int:"
            , "    return 1"
            ]

          writeBuildActAt depDrop "dep" []
          writeFile (depDrop </> "src" </> "lib.act") $ unlines
            [ "def drop() -> int:"
            , "    return 2"
            ]

          writeBuildActAt midProj "mid" [("dep", depDrop)]
          writeFile (midProj </> "src" </> "lib.act") $ unlines
            [ "def marker() -> int:"
            , "    return 41"
            ]

          writeBuildActAt rootProj "root_proj" [("dep", depKeep), ("mid", midProj)]
          writeFile (rootProj </> "src" </> "lib.act") $ unlines
            [ "import mid"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        env.exit(mid.marker())"
            ]

          (returnCode, cmdOut, cmdErr) <- runBuild rootProj
          when (returnCode /= ExitSuccess) $
            assertFailure ("root build failed:\nstdout:\n" ++ cmdOut ++ "\nstderr:\n" ++ cmdErr)

          midBuildZon <- readFile (midProj </> "out/zig/build.zig.zon")
          assertBool "mid build.zig.zon should point at the canonical dep root"
            ("dep_keep" `isInfixOf` midBuildZon)
          assertBool "mid build.zig.zon should not keep the overridden raw dep path"
            (not ("dep_drop" `isInfixOf` midBuildZon))

  , testCase "path dep build ignores stale dep out/types modules" $ do
        withSystemTempDirectory "acton-stale-path-dep" $ \tmp ->
          do
            actonExe <- canonicalizePath "../../dist/bin/acton"
            envWithHome <- ownHome tmp
            let depV1 = tmp </> "dep_v1"
                depV2 = tmp </> "dep_v2"
                midProj = tmp </> "mid"
                appProj = tmp </> "app"
                mkFp name = Fingerprint.formatFingerprint
                  (Fingerprint.updateFingerprintPrefix
                    (Fingerprint.fingerprintPrefixForName name) 1)
                writeBuildActAt dir name deps = do
                  createDirectoryIfMissing True (dir </> "src")
                  let depsBody = intercalate ",\n"
                        [ "    \"" ++ depName ++ "\": (\n"
                          ++ "        path=\"" ++ depPath ++ "\"\n"
                          ++ "    )"
                        | (depName, depPath) <- deps
                        ]
                      depsSection =
                        if null deps
                          then "dependencies = {}"
                          else "dependencies = {\n" ++ depsBody ++ "\n}"
                  writeFile (dir </> "Build.act") $ unlines
                    [ "name = \"" ++ name ++ "\""
                    , "fingerprint = " ++ mkFp name
                    , ""
                    , depsSection
                    , ""
                    , "zig_dependencies = {}"
                    , ""
                    ]
                runBuild dir = readCreateProcessWithExitCode
                  (proc actonExe ["build"]) { cwd = Just dir, env = Just envWithHome } ""
                assertBuildOk label (code, out, err) =
                  when (code /= ExitSuccess) $
                    assertFailure (label ++ " failed:\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err)

            writeBuildActAt depV1 "dep" []
            createDirectoryIfMissing True (depV1 </> "src" </> "dep")
            writeFile (depV1 </> "src" </> "lib.act") $ unlines
              [ "def base() -> int:"
              , "    return 1"
              ]
            writeFile (depV1 </> "src" </> "legacy.act") $ unlines
              [ "def legacy() -> int:"
              , "    return 7"
              ]

            writeBuildActAt depV2 "dep" []
            writeFile (depV2 </> "src" </> "lib.act") $ unlines
              [ "def base() -> int:"
              , "    return 1"
              ]

            writeBuildActAt midProj "mid" [("dep", depV1)]
            createDirectoryIfMissing True (midProj </> "src" </> "mid")
            writeFile (midProj </> "src" </> "used.act") $ unlines
              [ "import dep"
              , ""
              , "def value() -> int:"
              , "    return dep.base()"
              ]
            writeFile (midProj </> "src" </> "stale.act") $ unlines
              [ "import dep.legacy"
              , ""
              , "def stale() -> int:"
              , "    return dep.legacy.legacy()"
              ]

            writeBuildActAt appProj "app" [("mid", midProj), ("dep", depV2)]
            writeFile (appProj </> "src" </> "main.act") $ unlines
              [ "import mid.used"
              , ""
              , "actor main(env: Env):"
              , "    action def __startup__():"
              , "        print(mid.used.value())"
              , "        env.exit(0)"
              ]

            assertBuildOk "initial build of mid dependency" =<< runBuild midProj
            staleCExists <- doesFileExist (midProj </> "out" </> "types" </> "mid" </> "stale.c")
            assertBool "expected stale dependency C output to exist" staleCExists
            assertBuildOk "build of app with transitive dep override" =<< runBuild appProj

  , testCase "Zig sorts 24 StaticStringMap keys that come longest first" $ do
        -- zig build keeps the packages of a build in a StaticStringMap that it
        -- makes at comptime. It sorts up to 24 keys with an insertion sort,
        -- which has to swap every pair of keys in this order.
        withSystemTempDirectory "acton-zig-keys" $ \tmp -> do
            zigExe <- canonicalizePath "../../dist/zig/zig"
            env0 <- getEnvironment
            let src = tmp </> "keys.zig"
                zigEnv = ("ZIG_GLOBAL_CACHE_DIR", tmp </> "zig-global-cache")
                         : filter ((/= "ZIG_GLOBAL_CACHE_DIR") . fst) env0
            writeFile src $ unlines $
              [ "const std = @import(\"std\");"
              , "const map = std.StaticStringMap(void).initComptime(.{"
              ] ++
              [ "    .{\"" ++ replicate n 'x' ++ "\"}," | n <- [24, 23 .. 1 :: Int] ] ++
              [ "});"
              , "comptime {"
              , "    _ = map;"
              , "}"
              ]
            (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode
              (proc zigExe ["build-obj", "-fno-emit-bin", src]) { cwd = Just tmp, env = Just zigEnv } ""
            assertEqual ("zig should make the map:\n" ++ cmdOut ++ cmdErr) ExitSuccess returnCode
{-
  , testCase "build.zig.zon name matches Build.act" $ do
        let prefix = "acton-long-project-name-12345678901234567890-"
        withSystemTempDirectory prefix $ \proj -> do
            let name = "long_project_name_1234567890"
                fp = Fingerprint.formatFingerprint
                       (Fingerprint.updateFingerprintPrefix
                         (Fingerprint.fingerprintPrefixForName name) 1)
                srcDir = proj </> "src"
                actFile = srcDir </> "main.act"
            createDirectoryIfMissing True srcDir
            writeFile (proj </> "Build.act") $ unlines
              [ "name = \"" ++ name ++ "\""
              , "fingerprint = " ++ fp
              , ""
              ]
            writeFile actFile $ unlines
              [ "actor main(env):"
              , "    action def __startup__():"
              , "        print(\"Hello, world\")"
              , "        env.exit(0)"
              ]
            runActon "build" ExitSuccess False proj
            zon <- readFile (proj </> "out/zig/build.zig.zon")
            let nameVal =
                  let isNameLine l = ".name = ." `isPrefixOf` dropWhile isSpace l
                  in case find isNameLine (lines zon) of
                       Just line ->
                         case stripPrefix ".name = ." (dropWhile isSpace line) of
                           Just rest -> takeWhile (\c -> isAlphaNum c || c == '_') rest
                           Nothing -> ""
                       Nothing -> ""
            assertEqual "build.zig.zon name should match Build.act" name nameVal
            assertBool "build.zig.zon name should be <= 32 chars" (length nameVal <= 32)

  , testCase "build without Build.act" $ do
        withSystemTempDirectory "acton-build" $ \proj -> do
            let actFile = proj </> "acton-test.act"
            writeFile actFile $ unlines
              [ "#!/usr/bin/env runacton"
              , "actor main(env):"
              , "    action def __startup__():"
              , "        print(\"Hello, world\")"
              , "        env.exit(0)"
              ]
            perms <- getPermissions actFile
            setPermissions actFile perms{ executable = True }
            actonExe <- canonicalizePath "../../dist/bin/acton"
            (returnCode, _cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe ["build"]) { cwd = Just proj } ""
            assertEqual "acton should fail without Build.act" (ExitFailure 1) returnCode
            assertBool "error should mention Build.act" ("Build.act" `isInfixOf` cmdErr)

-}
  ]

actonRunTests = testGroup "acton run" $
  [ testCase (mode ++ " " ++ name) $ withFixture $ \proj tmp acton environment -> do
      let sourceFile = proj </> "source files with spaces" </> name
          source = unlines
            [ "#!/usr/bin/env runacton"
            , "import helper"
            , "import file"
            , "actor main(env: Env):"
            , "    action def __startup__():"
            , "        fs = file.FS(file.FileCap(env.cap))"
            , "        print(env.argv[0])"
            , "        print(fs.cwd())"
            , "        print(helper.message())"
            , "        for arg in env.argv[1:]:"
            , "            print(\"arg:\" + arg)"
            , "        env.stdio.err(\"program stderr\\n\")"
            , "        env.exit(23)"
            ]
          args = ["space arg", "--quiet", "--help", "--", "", "a'b"]
      createDirectory (takeDirectory sourceFile)
      writeFile sourceFile source
      writeFile (takeDirectory sourceFile </> "helper.act") "def message() -> str:\n    return \"local import\"\n"
      -- A same-named .act must not shadow an extensionless source file.
      when (null (takeExtension name)) $
        writeFile (sourceFile <.> "act") "this is not the source file\n"
      permissions <- getPermissions sourceFile
      setPermissions sourceFile permissions { executable = True }
      before <- sort <$> listDirectory (takeDirectory sourceFile)
      let command = if mode == "shebang" then proc sourceFile args else proc acton ("run" : sourceFile : args)
      (code, out, err) <- readCreateProcessWithExitCode command { cwd = Just proj, env = Just environment } ""
      assertEqual (out ++ err) (ExitFailure 23) code
      case lines out of
        binary : rest -> do
          assertBool "binary should be inside the private temporary tree" (addTrailingPathSeparator tmp `isPrefixOf` binary)
          assertEqual "cwd, imports and arguments" (proj : "local import" : map ("arg:" ++) args) rest
          assertBool "binary should be removed" . not =<< doesFileExist binary
        _ -> assertFailure ("missing program output: " ++ out)
      assertEqual "program stderr" "program stderr\n" err
      assertEqual "source must survive" source =<< readFile sourceFile
      assertEqual "no neighboring build products" before . sort =<< listDirectory (takeDirectory sourceFile)
      assertEqual "temporary build tree should be removed" [] =<< listDirectory tmp
      assertEqual "surrounding project must survive" "invalid Build.act, ignored by acton run\n" =<< readFile (proj </> "Build.act")
    | mode <- ["direct", "shebang"], name <- ["hello.act", "hello"]
  ] ++
  [ testCase "private directory lives until child exits and is cleaned on SIGTERM" $ forM_ [False, True] $ \busy ->
      withFixture $ \proj tmp acton environment -> do
        let sourceFile = proj </> "wait.act"
        writeFile sourceFile $ unlines $
          [ "actor main(env: Env):"
          , "    action def __startup__():"
          , "        print(env.argv[0])"
          ] ++ if busy then ["        while True:", "            pass"] else ["        after 60: env.exit(1)"]
        withCreateProcess (proc acton ["run", sourceFile])
          { cwd = Just proj, env = Just environment, std_out = CreatePipe } $ \_ (Just output) _ process -> do
            binaryLine <- System.Timeout.timeout 120000000 (IO.hGetLine output)
            binary <- maybe (assertFailure "program did not start") return binaryLine
            assertBool "private binary should exist while running" =<< doesFileExist binary
            let privateDir = takeDirectory (takeDirectory (takeDirectory binary))
            assertEqual "build directory parent" tmp (takeDirectory privateDir)
            status <- PF.getFileStatus privateDir
            assertEqual "private directory permissions" 0o700 (PF.fileMode status .&. 0o777)
            Just pid <- getPid process
            processes <- lines <$> readProcess "ps" ["-axo", "pid=,ppid="] ""
            let children = [child | line <- processes, [child, parent] <- [words line], parent == show pid]
            assertEqual "one running child" 1 (length children)
            PS.signalProcess PS.sigTERM pid
            stopped <- System.Timeout.timeout 10000000 (waitForProcess process)
            assertEqual "SIGTERM status" (Just (ExitFailure 143)) stopped
            forM_ children $ \child -> do
              (code, _, _) <- readProcessWithExitCode "ps" ["-o", "pid=", "-p", child] ""
              assertBool "child should be reaped before directory removal" (code /= ExitSuccess)
            assertEqual "temporary tree removed after child stops" [] =<< listDirectory tmp
  , testCase "failed compilation cleans up and preserves source" $
      withFixture $ \proj tmp acton environment -> do
        let sourceFile = proj </> "broken"
            source = "this is not an Acton program\n"
        writeFile sourceFile source
        (code, _, _) <- readCreateProcessWithExitCode
          (proc acton ["run", sourceFile]) { cwd = Just proj, env = Just environment } ""
        assertBool "compilation should fail" (code /= ExitSuccess)
        assertEqual "source must survive" source =<< readFile sourceFile
        assertEqual "failed build should be removed" [] =<< listDirectory tmp
  , testCase "qualified root receives stdin" $
      withFixture $ \proj tmp acton environment -> do
        let sourceFile = proj </> "program.act"
        writeFile sourceFile "import helper\n"
        writeFile (proj </> "helper.act") $ unlines
          [ "actor start(env: Env):"
          , "    def interact(input: ?str):"
          , "        if input is not None:"
          , "            print(\"stdin:\" + input)"
          , "            env.exit(0)"
          , "    action def __startup__():"
          , "        env.stdio.stdin_install(interact)"
          ]
        (code, out, err) <- readCreateProcessWithExitCode
          (proc acton ["run", "--root", "helper.start", sourceFile])
          { cwd = Just proj, env = Just environment } "from stdin"
        assertEqual (out ++ err) ExitSuccess code
        assertEqual "stdin should reach the program" "stdin:from stdin\n" out
        assertEqual "stderr" "" err
        assertEqual "temporary build tree should be removed" [] =<< listDirectory tmp
  , testCase "missing main reports root error" $
      withFixture $ \proj tmp acton environment -> do
        let sourceFile = proj </> "library.act"
        writeFile sourceFile "def value() -> int:\n    return 1\n"
        (code, out, err) <- readCreateProcessWithExitCode
          (proc acton ["run", sourceFile]) { cwd = Just proj, env = Just environment } ""
        assertEqual "run needs a root actor" (ExitFailure 1) code
        assertBool "missing root diagnostic" ("does not define main" `isInfixOf` (out ++ err))
        assertEqual "temporary build tree should be removed" [] =<< listDirectory tmp
  , testCase "run help ignores surrounding Build.act" $
      withFixture $ \proj _ acton environment -> do
        removeFile (proj </> "Build.act")
        -- Reading this file would block before the command could parse its arguments.
        PF.createNamedPipe (proj </> "Build.act") 0o600
        forM_ [(["run", "--help"], ExitSuccess),
               (["run", "missing.act", "--help"], ExitFailure 1)] $ \(args, expected) -> do
          result <- System.Timeout.timeout 5000000 $
            readCreateProcessWithExitCode (proc acton args) { cwd = Just proj, env = Just environment } ""
          (code, out, err) <- maybe (assertFailure "acton run read Build.act") return result
          assertEqual (out ++ err) expected code
          if expected == ExitSuccess
            then assertBool "run help should describe FILE" ("FILE" `isInfixOf` out)
            else assertBool "--help after the file belongs to the program"
                   ("Source file does not exist: missing.act" `isInfixOf` err)
  , testCase "parser keeps program options after file" $ do
      let parser = OA.info (C.cmdLineParser OA.<**> OA.helper) C.descr
      forM_ [["run", "--fast", "hello", "--help", "--quiet", "--", ""],
             ["run", "--fast", "--", "hello", "--help", "--quiet", "--", ""]] $ \args ->
        case OA.execParserPure (C.cmdLinePrefs args) parser args of
          OA.Success (C.CmdOpt _ (C.Run opts)) -> do
            assertEqual "source file" "hello" (C.runFile opts)
            assertEqual "program arguments" ["--help", "--quiet", "--", ""] (C.runArgs opts)
            assertEqual "optimization before file" C.ReleaseFast (C.optimize (C.runCompile opts))
          result -> assertFailure (show result)
  ]
  where
    withFixture action = withSystemTempDirectory "acton-run-test" $ \root -> do
      proj <- canonicalizePath root
      let tmp = proj </> "temporary builds"
      createDirectory tmp
      -- Both the caller and source sit under an intentionally invalid project.
      createDirectory (proj </> "src")
      writeFile (proj </> "Build.act") "invalid Build.act, ignored by acton run\n"
      acton <- canonicalizePath "../../dist/bin/acton"
      environment <- getEnvironment
      let path = takeDirectory acton ++ ":" ++ maybe "" id (lookup "PATH" environment)
          environment' = [("PATH", path), ("TMPDIR", tmp)] ++ filter ((`notElem` ["PATH", "TMPDIR"]) . fst) environment
      action proj tmp acton environment'

parseFlagTests =
  testGroup "acton compiler flags"
  [
    flagGolden "parse flag prints AST" "test/parse/simple.golden" ["--quiet", "--parse"]
  , flagGolden "kinds flag prints kinds" "test/parse/simple.kinds.golden" ["--quiet", "--kinds"]
  , flagGolden "types flag prints types" "test/parse/simple.types.golden" ["--quiet", "--types"]
  , flagGolden "sigs flag prints signatures" "test/parse/simple.sigs.golden" ["--quiet", "--sigs"]
  , flagGolden "norm flag prints normalized" "test/parse/simple.norm.golden" ["--quiet", "--norm"]
  , flagGolden "deact flag prints deactorized" "test/parse/simple.deact.golden" ["--quiet", "--deact"]
  , flagGolden "cps flag prints CPS" "test/parse/simple.cps.golden" ["--quiet", "--cps"]
  , flagGolden "llift flag prints lifted" "test/parse/simple.llift.golden" ["--quiet", "--llift"]
  , flagGolden "box flag prints boxing" "test/parse/simple.box.golden" ["--quiet", "--box"]
  -- Avoid #line directives (absolute paths) so hgen/cgen goldens stay stable across machines
  , flagGolden "hgen flag prints header" "test/parse/simple.hgen.golden" ["--quiet", "--dbg-no-lines", "--hgen"]
  , flagGolden "cgen flag prints c" "test/parse/simple.cgen.golden" ["--quiet", "--dbg-no-lines", "--cgen"]
  , flagGolden "all flags combined" "test/parse/simple.all.golden"
        ["--quiet", "--parse", "--kinds", "--types", "--sigs", "--norm", "--deact", "--cps", "--llift", "--box", "--dbg-no-lines", "--hgen"]
  -- "e = a == b" must parse as one assignment of a comparison (not "e = a = () = b"),
  -- so the assigned name gets type bool for int as well as bytes operands
  , sampleGolden "test/parse/compare_assign.act" "parse flag prints comparison assignment" "test/parse/compare_assign.golden" ["--quiet", "--parse"]
  , sampleGolden "test/parse/compare_assign.act" "sigs flag infers bool for comparison assignment" "test/parse/compare_assign.sigs.golden" ["--quiet", "--sigs"]
  , testCase "optimize parser accepts native modes" $ do
      assertParsedBuildOptimize ["build"] C.Debug
      forM_ [("debug", C.Debug), ("debug-all", C.DebugAll), ("safe", C.ReleaseSafe),
             ("fast", C.ReleaseFast), ("small", C.ReleaseSmall)] $ \(mode, expected) -> do
        assertParsedBuildOptimize ["build", "--" ++ mode] expected
        assertParsedBuildOptimize ["build", "--optimize=" ++ mode] expected
        parsed <- parseArgs ["--" ++ mode, "sample.act"]
        case parsed of
          C.CompileOpt _ _ opts -> assertEqual "standalone optimization mode" expected (C.optimize opts)
          _ -> assertFailure "expected standalone compilation"
      assertParsedBuildOptimize ["build", "--optimize=SaFe"] C.ReleaseSafe
      assertParsedBuildOptimize ["build", "--optimize=FaSt"] C.ReleaseFast
      assertParsedBuildOptimize ["build", "--optimize=SmAlL"] C.ReleaseSmall
      assertParsedBuildOptimize ["build", "--optimize=DeBuG-aLl"] C.DebugAll
  , testCase "optimize parser accepts release compatibility aliases" $ do
      assertParsedBuildOptimize ["build", "--release"] C.ReleaseFast
      assertParsedBuildOptimize ["build", "--release=safe"] C.ReleaseSafe
      assertParsedBuildOptimize ["build", "--release=SmAlL"] C.ReleaseSmall
      assertParsedBuildOptimize ["build", "--release=FAST"] C.ReleaseFast
      assertParsedBuildOptimize ["build", "--optimize=release"] C.ReleaseFast
      assertParsedBuildOptimize ["build", "--optimize=ReLeAsE"] C.ReleaseFast
      assertParsedBuildOptimize ["build", "--optimize=dEbUg"] C.Debug
      assertParsedBuildOptimize ["build", "--optimize=reLeAsEsMaLl"] C.ReleaseSmall
      assertParsedBuildOptimize ["build", "--optimize=RELEASEFAST"] C.ReleaseFast
  , testCase "explicit --optimize overrides --release alias" $ do
      assertParsedBuildOptimize ["build", "--release", "--optimize=releasesmall"] C.ReleaseSmall
      assertParsedBuildOptimize ["build", "--release=fast", "--optimize=debug"] C.Debug
      assertParsedBuildOptimize ["build", "--optimize=debug", "--release"] C.Debug
  , testCase "explicit --optimize overrides native mode flags" $ do
      forM_ ["--debug-all", "--safe", "--fast", "--small"] $ \mode -> do
        assertParsedBuildOptimize ["build", mode, "--optimize=debug"] C.Debug
        assertParsedBuildOptimize ["build", "--optimize=debug", mode] C.Debug
      assertParsedBuildOptimize ["build", "--debug", "--optimize=safe"] C.ReleaseSafe
      assertParsedBuildOptimize ["build", "--optimize=safe", "--debug"] C.ReleaseSafe
  , testCase "native mode flags are mutually exclusive" $
      forM_ [[first, second] | first <- ["--debug", "--debug-all", "--safe", "--fast", "--small"],
                              second <- ["--debug", "--debug-all", "--safe", "--fast", "--small"], first /= second] $ \modes ->
        case OA.execParserPure (C.cmdLinePrefs ("build" : modes)) parserInfo ("build" : modes) of
          OA.Failure _ -> return ()
          _ -> assertFailure ("parser should reject conflicting modes: " ++ unwords modes)
  , testCase "build parser accepts --parse-serial" $ do
      parsed <- parseArgs ["build", "--parse-serial"]
      case parsed of
        C.CmdOpt _ (C.Build buildOpts) ->
          assertBool "serial parser flag should be set" (C.parse_serial (C.buildCompile buildOpts))
        _ ->
          assertFailure "expected build command"
  , testCase "build parser accepts --no-dbp" $ do
      parsed <- parseArgs ["build", "--no-dbp"]
      case parsed of
        C.CmdOpt _ (C.Build buildOpts) ->
          assertBool "no-dbp option should be set" (C.no_dbp (C.buildCompile buildOpts))
        _ ->
          assertFailure "expected build command"
  , testCase "build parser accepts --escape-analysis" $ do
      parsed <- parseArgs ["build", "--escape-analysis"]
      case parsed of
        C.CmdOpt _ (C.Build buildOpts) ->
          assertBool "escape-analysis option should be set" (C.escape_analysis (C.buildCompile buildOpts))
        _ ->
          assertFailure "expected build command"
  , testCase "build parser help advertises native modes" $ do
      helpText <- renderParserHelp ["build", "--help"]
      forM_ ["--debug", "--debug-all", "--safe", "--fast", "--small"] $ \mode ->
        assertBool ("help text should include " ++ mode) (mode `elem` words helpText)
      assertBool "compatibility alias should stay out of help" (not ("--release" `isInfixOf` helpText))
      assertBool "generic optimization option uses native names"
        ("debug, debug-all, safe, fast, small" `isInfixOf` unwords (words helpText))
  , testCase "build and sig reject --always-build" $ do
      assertParseFails ["build", "--always-build"]
      assertParseFails ["sig", "--always-build", "foo"]
  , testCase "sig parser accepts target and project options" $ do
      parsed <- parseArgs ["sig", "--dep", "dep=../dep", "--searchpath", "out/types", "foo.bar"]
      case parsed of
        C.CmdOpt _ (C.Sig sigOpts) -> do
          let opts = C.sigCompile sigOpts
          assertEqual "sig target" "foo.bar" (C.sigTarget sigOpts)
          assertEqual "sig searchpath" ["out/types"] (C.searchpath opts)
          assertEqual "sig dep overrides" [("dep", "../dep")] (C.dep_overrides opts)
          assertBool "sig should skip final build" (C.skip_build opts)
        _ ->
          assertFailure "expected sig command"
  , testCase "install parser accepts package options" $ do
      parsed <- parseArgs ["install", "ncurl", "--repo-url", "https://github.com/stratoweave/ncurl", "--repo-ref", "main", "--pkg-name", "ncurl-index", "--github-token", "tok"]
      case parsed of
        C.CmdOpt _ (C.Install installOpts) -> do
          assertEqual "install name" "ncurl" (C.installName installOpts)
          assertEqual "repo url" "https://github.com/stratoweave/ncurl" (C.installRepoUrl installOpts)
          assertEqual "repo ref" "main" (C.installRepoRef installOpts)
          assertEqual "pkg name" "ncurl-index" (C.installPkgName installOpts)
          assertEqual "github token" "tok" (C.installGithubToken installOpts)
        _ ->
          assertFailure "expected install command"
  , testCase "uninstall parser accepts app name" $ do
      parsed <- parseArgs ["uninstall", "ncurl"]
      case parsed of
        C.CmdOpt _ (C.Uninstall uninstallOpts) ->
          assertEqual "uninstall name" "ncurl" (C.uninstallName uninstallOpts)
        _ ->
          assertFailure "expected uninstall command"
  , testCase "build parser accepts step names and global options" $ do
      forM_ [(["webui"], ["webui"]), (["webui", "--quiet", "db_messages", "--release"], ["webui", "db_messages"])] $ \(args, expected) -> do
        parsed <- parseArgs ("build" : args)
        case parsed of
          C.CmdOpt gopts (C.Build buildOpts) -> do
            assertEqual "step names" expected (C.buildFiles buildOpts)
            assertEqual "quiet" ("--quiet" `elem` args) (C.quiet gopts)
          _ ->
            assertFailure "expected build command"
      assertParseFails ["generate", "webui"]
  , testCase "sig finds prebuilt dependency interfaces" $ do
      withSystemTempDirectory "acton-sig-prebuilt-dep" $ \tmp -> do
        actonBinDir <- Paths_acton.getBinDir
        let actonCandidate = actonBinDir </> "acton"
            distActon = "../../dist/bin/acton"
        hasActonCandidate <- doesFileExist actonCandidate
        actonExe <- canonicalizePath $
          if hasActonCandidate then actonCandidate else distActon
        sysPath <- canonicalizePath "../../dist"
        env0 <- getEnvironment
        let homeDir = tmp </> "home"
            rootProj = tmp </> "root"
            depProj = tmp </> "dep"
            envWithHome = ("HOME", homeDir) : filter ((/= "HOME") . fst) env0
            mkFp name = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            writeBuildActAt :: FilePath -> String -> [(String, FilePath)] -> IO ()
            writeBuildActAt dir name deps = do
              createDirectoryIfMissing True (dir </> "src")
              let depsBody = intercalate ",\n"
                    [ "    \"" ++ depName ++ "\": (\n"
                      ++ "        path=" ++ show depPath ++ "\n"
                      ++ "    )"
                    | (depName, depPath) <- deps
                    ]
                  depsSection =
                    if null deps
                      then "dependencies = {}"
                      else "dependencies = {\n" ++ depsBody ++ "\n}"
              writeFile (dir </> "Build.act") $ unlines
                [ "name = " ++ show name
                , "fingerprint = " ++ mkFp name
                , ""
                , depsSection
                , ""
                , "zig_dependencies = {}"
                ]
        createDirectoryIfMissing True homeDir

        writeBuildActAt depProj "sig_dep" []
        writeFile (depProj </> "src" </> "prebuilt.act") $ unlines
          [ "def count() -> int:"
          , "    return 1"
          ]
        (buildCode, buildOut, buildErr) <- readCreateProcessWithExitCode
          (proc actonExe ["build", "--syspath", sysPath, "--skip-build", "src/prebuilt.act"])
            { cwd = Just depProj, env = Just envWithHome } ""
        when (buildCode /= ExitSuccess) $
          assertFailure ("dependency build failed:\nstdout:\n" ++ buildOut ++ "\nstderr:\n" ++ buildErr)

        removeFile (depProj </> "src" </> "prebuilt.act")
        writeBuildActAt rootProj "sig_root" [("sig_dep", depProj)]
        writeFile (rootProj </> "src" </> "main.act") $ unlines
          [ "actor main(env):"
          , "    action def __startup__():"
          , "        env.exit(0)"
          ]

        (sigCode, sigOut, sigErr) <- readCreateProcessWithExitCode
          (proc actonExe ["sig", "--syspath", sysPath, "sig_dep.prebuilt"])
            { cwd = Just rootProj, env = Just envWithHome } ""
        when (sigCode /= ExitSuccess) $
          assertFailure ("acton sig failed:\nstdout:\n" ++ sigOut ++ "\nstderr:\n" ++ sigErr)
        assertBool "sig output should include the dependency function"
          ("count : () -> int" `isInfixOf` sigOut)
  , testCase "sig prints private names without importing them" $ do
      withSystemTempDirectory "acton-sig-private-names" $ \tmp -> do
        actonExe <- canonicalizePath "../../dist/bin/acton"
        sysPath <- canonicalizePath "../../dist"
        env0 <- getEnvironment
        let homeDir = tmp </> "home"
            proj = tmp </> "proj"
            srcDir = proj </> "src"
            rootProj = tmp </> "root"
            rootSrcDir = rootProj </> "src"
            envWithHome = ("HOME", homeDir) : filter ((/= "HOME") . fst) env0
            mkFp name = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            writeBuildActAt :: FilePath -> String -> [(String, FilePath)] -> IO ()
            writeBuildActAt dir pkgName deps = do
              createDirectoryIfMissing True (dir </> "src")
              let depsBody = intercalate ",\n"
                    [ "    \"" ++ depName ++ "\": (\n"
                      ++ "        path=" ++ show depPath ++ "\n"
                      ++ "    )"
                    | (depName, depPath) <- deps
                    ]
                  depsSection =
                    if null deps
                      then "dependencies = {}"
                      else "dependencies = {\n" ++ depsBody ++ "\n}"
              writeFile (dir </> "Build.act") $ unlines
                [ "name = " ++ show pkgName
                , "fingerprint = " ++ mkFp pkgName
                , depsSection
                , "zig_dependencies = {}"
                ]
        createDirectoryIfMissing True homeDir
        writeBuildActAt proj "sig_private" []
        writeFile (srcDir </> "lib.act") $ unlines
          [ "def _private() -> int:"
          , "    return 1"
          , ""
          , "def public() -> int:"
          , "    return _private()"
          ]
        (buildCode, buildOut, buildErr) <- readCreateProcessWithExitCode
          (proc actonExe ["build", "--syspath", sysPath, "--skip-build", "src/lib.act"])
            { cwd = Just proj, env = Just envWithHome } ""
        when (buildCode /= ExitSuccess) $
          assertFailure ("library build failed:\nstdout:\n" ++ buildOut ++ "\nstderr:\n" ++ buildErr)

        (sigCode, sigOut, sigErr) <- readCreateProcessWithExitCode
          (proc actonExe ["sig", "--syspath", sysPath, "lib"])
            { cwd = Just proj, env = Just envWithHome } ""
        when (sigCode /= ExitSuccess) $
          assertFailure ("acton sig failed:\nstdout:\n" ++ sigOut ++ "\nstderr:\n" ++ sigErr)
        assertBool "sig output should include private function"
          ("_private : () -> int" `isInfixOf` sigOut)
        assertBool "sig output should include public function"
          ("public : () -> int" `isInfixOf` sigOut)

        writeFile (srcDir </> "main.act") $ unlines
          [ "from lib import _private"
          , ""
          , "actor main(env):"
          , "    action def __startup__():"
          , "        env.exit(0)"
          ]
        (importCode, _importOut, importErr) <- readCreateProcessWithExitCode
          (proc actonExe ["build", "--syspath", sysPath, "--skip-build", "src/main.act"])
            { cwd = Just proj, env = Just envWithHome } ""
        assertBool ("private import should fail, stderr:\n" ++ importErr)
          (importCode /= ExitSuccess)

        removeFile (srcDir </> "lib.act")
        (cachedSigCode, cachedSigOut, cachedSigErr) <- readCreateProcessWithExitCode
          (proc actonExe ["sig", "--syspath", sysPath, "lib._private"])
            { cwd = Just proj, env = Just envWithHome } ""
        when (cachedSigCode /= ExitSuccess) $
          assertFailure ("cached acton sig failed:\nstdout:\n" ++ cachedSigOut ++ "\nstderr:\n" ++ cachedSigErr)
        assertBool "cached sig output should include private function"
          ("_private : () -> int" `isInfixOf` cachedSigOut)

        writeBuildActAt rootProj "sig_private_root" [("sig_private", proj)]
        writeFile (rootSrcDir </> "main.act") $ unlines
          [ "from lib import _private"
          , ""
          , "actor main(env):"
          , "    action def __startup__():"
          , "        env.exit(0)"
          ]
        (cachedImportCode, _cachedImportOut, cachedImportErr) <- readCreateProcessWithExitCode
          (proc actonExe ["build", "--syspath", sysPath, "--skip-build", "src/main.act"])
            { cwd = Just rootProj, env = Just envWithHome } ""
        assertBool ("cached private import should fail, stderr:\n" ++ cachedImportErr)
          (cachedImportCode /= ExitSuccess)
  , testCase "sig prepares no back job" $ do
      withSystemTempDirectory "acton-sig-no-back-job" $ \tmp -> do
        actonExe <- canonicalizePath "../../dist/bin/acton"
        sysPath <- canonicalizePath "../../dist"
        env0 <- getEnvironment
        let proj = tmp </> "proj"
            envWithHome = ("HOME", tmp </> "home") : filter ((/= "HOME") . fst) env0
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName "sig_back") 1)
        createDirectoryIfMissing True (tmp </> "home")
        createDirectoryIfMissing True (proj </> "src")
        writeFile (proj </> "Build.act") $ unlines
          [ "name = \"sig_back\""
          , "fingerprint = " ++ fp
          ]
        writeFile (proj </> "src" </> "provider.act") "def one() -> int:\n    return 1\n"
        writeFile (proj </> "src" </> "user.act") "import provider\n\ndef two() -> int:\n    return provider.one() + 1\n"
        -- The first run checks both modules and the second finds them
        -- cached.  Under --verbose a module that is checked prints a Stale
        -- line and a cached module a Fresh line.  A DBP line reports a back
        -- job that was prepared.
        forM_ [("first", "  Stale user: "), ("second", "  Fresh user: ")] $ \(run, line) -> do
          (code, out, err) <- readCreateProcessWithExitCode
            (proc actonExe ["sig", "--syspath", sysPath, "--verbose", "user"])
              { cwd = Just proj, env = Just envWithHome } ""
          assertEqual (run ++ " acton sig failed:\n" ++ out ++ err) ExitSuccess code
          assertBool (run ++ " acton sig prints the signature:\n" ++ out) ("two : () -> int" `isInfixOf` out)
          assertBool (run ++ " acton sig prints the --verbose line of the module:\n" ++ out) (line `isInfixOf` out)
          assertBool (run ++ " acton sig prepares no back job:\n" ++ out) (not ("  DBP " `isInfixOf` out))
  , testCase "acton test --help includes --no-cache and --tag" $ do
      acton <- canonicalizePath "../../dist/bin/acton"
      (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc acton ["test", "--help"]) ""
      assertEqual "acton test --help should succeed" ExitSuccess returnCode
      assertEqual "acton test --help stderr" "" cmdErr
      assertBool "acton test --help should include --no-cache" ("--no-cache" `isInfixOf` cmdOut)
      assertBool "acton test --help should include --tag" ("--tag" `isInfixOf` cmdOut)
  , testCase "test contexts extend the watchdog without resetting its deadline" $ do
      withSystemTempDirectory "acton-test-timeout" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "test_timeout"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
            run args expected = do
              (code, out, err) <- readCreateProcessWithExitCode
                (proc acton (["test"] ++ args ++ ["--json", "--no-cache", "--rts-wthreads", "2", "--min-iter", "1", "--min-time", "1"]))
                  { cwd = Just proj } ""
              assertEqual ("acton test " ++ unwords args ++ " failed:\n" ++ out ++ err) expected code
              return out
            oneTest test maxTime expected = run
              ["--name", test, "--max-time", maxTime, "--max-iter", "1"] expected
        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = " ++ show name
          , "fingerprint = " ++ fp
          ]
        copyFile "test/project/test_timeout/src/test_timeout.act" (srcDir </> "test_timeout.act")
        -- --iter would install a much longer watchdog and hide this regression.
        extended <- run ["--name", "(sync|async|env)", "--max-time", "1", "--max-iter", "1"] ExitSuccess
        assertBool "all three contexts can outlive the original three-second timer"
          ("\"total\":3" `isInfixOf` extended)
        ordinary <- oneTest "default" "1" (ExitFailure 2)
        assertBool "unextended tests retain the default deadline"
          ("\"duration_ms\":3000" `isInfixOf` ordinary && "Test timeout" `isInfixOf` ordinary)
        deadline <- oneTest "deadline" "1" (ExitFailure 2)
        assertBool "smaller and repeated requests preserve the original extended deadline"
          ("\"duration_ms\":4000" `isInfixOf` deadline && "Test timeout" `isInfixOf` deadline)
        _ <- oneTest "short_request" "6000" ExitSuccess
        _ <- oneTest "short_request" "0" ExitSuccess
        stress <- run ["stress", "--name", "budget", "--max-time", "20", "--max-iter", "2", "--stress-workers", "1"] ExitSuccess
        assertBool "the stress repetition budget is independent of the watchdog"
          ("\"iterations\":1" `isInfixOf` stress)
  , testCase "stress workers report progress to the test runner" $ do
      withSystemTempDirectory "acton-test-stress-progress" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "test_stress_progress"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = " ++ show name
          , "fingerprint = " ++ fp
          ]
        copyFile "test/project/test_stress_progress/src/test_stress_progress.act"
          (srcDir </> "test_stress_progress.act")
        -- Sixteen workers with short iterations report progress to the
        -- runner thousands of times, often at the same moment, and every
        -- report updates the runner's phase coverage.
        forM_ [1 .. 3 :: Int] $ \n -> do
          (code, out, err) <- readCreateProcessWithExitCode
            (proc acton ["test", "stress", "--name", "sleep", "--json", "--no-cache",
                         "--stress-workers", "16", "--min-iter", "2000", "--max-iter", "2000",
                         "--max-time", "0"])
              { cwd = Just proj } ""
          assertEqual ("stress run " ++ show n ++ " failed:\n" ++ out ++ err) ExitSuccess code
          assertBool ("stress run " ++ show n ++ " runs every iteration:\n" ++ out)
            ("\"iterations\":32000" `isInfixOf` out)
  , testCase "stress waits for the run still going when the time budget ends" $ do
      withSystemTempDirectory "acton-test-stress-drain" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "test_stress_drain"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = " ++ show name
          , "fingerprint = " ++ fp
          ]
        copyFile "test/project/test_stress_drain/src/test_stress_drain.act"
          (srcDir </> "test_stress_drain.act")
        -- Each run takes 8 seconds. The first ends within the 10 second
        -- budget, so the second is still going when the budget ends. It
        -- ends 6 seconds later, after the 5 seconds the runner allows when
        -- it does not know how long a run takes.
        (code, out, err) <- readCreateProcessWithExitCode
          (proc acton ["test", "stress", "--name", "slow_run", "--json", "--no-cache",
                       "--stress-workers", "1", "--max-time", "10000"])
            { cwd = Just proj } ""
        assertEqual ("stress run failed:\n" ++ out ++ err) ExitSuccess code
        assertBool ("stress run reports both runs:\n" ++ out)
          ("\"iterations\":2" `isInfixOf` out)
  , testCase "acton test shows and replays the seed of a failed run" $ do
      withSystemTempDirectory "acton-test-seed" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "test_seed"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
            run args expected = do
              (code, out, err) <- readCreateProcessWithExitCode
                (proc acton (["test"] ++ args ++ ["--rts-wthreads", "2"]))
                  { cwd = Just proj } ""
              assertEqual ("acton test " ++ unwords args ++ " exit code:\n" ++ out ++ err) expected code
              return out
        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = " ++ show name
          , "fingerprint = " ++ fp
          ]
        copyFile "test/project/test_seed/src/test_seed.act" (srcDir </> "test_seed.act")
        fixed <- run ["--seed", "42"] (ExitFailure 1)
        assertBool ("every run with a failing seed fails:\n" ++ fixed)
          ("FAIL" `isInfixOf` fixed && not ("FLAKY" `isInfixOf` fixed))
        assertBool ("the seed and the command to rerun it are shown:\n" ++ fixed)
          ("    seed: 42\n" `isInfixOf` fixed
           && "rerun: acton test --module test_seed --name even --seed 42" `isInfixOf` fixed)
        _ <- run ["--seed", "2"] ExitSuccess
        fresh <- run [] (ExitFailure 1)
        assertBool ("new seeds find the failure, which its seed replays:\n" ++ fresh)
          ("(failed the same way in 3 of 3 replays)" `isInfixOf` fresh)
        report <- run ["--seed", "42", "--json"] (ExitFailure 1)
        assertBool ("the JSON report has the seed:\n" ++ report)
          ("\"seed\":42" `isInfixOf` report)
  , testCase "acton test compiles selected modules and their imports" $ do
      withSystemTempDirectory "acton-test-selection" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "test_selection"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
            cFile m = proj </> "out" </> "types" </> name </> m <.> "c"
            testBin m = proj </> "out" </> "bin" </> (".test_" ++ m)
            appBin = proj </> "out" </> "bin" </> "app"
            runTest args = readCreateProcessWithExitCode
              (proc acton (["test", "--json", "--no-cache", "--iter", "1"] ++ args)) { cwd = Just proj } ""
            checkTests args expected = do
              (code, out, err) <- runTest args
              assertEqual ("acton test " ++ unwords args ++ " failed:\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err)
                ExitSuccess code
              assertBool ("unexpected test count for acton test " ++ unwords args ++ ":\n" ++ out)
                (("\"total\":" ++ show (length expected)) `isInfixOf` out)
              forM_ expected $ \raw ->
                assertBool ("missing test " ++ raw ++ ":\n" ++ out)
                  (("\"raw_name\":\"" ++ raw ++ "\"") `isInfixOf` out)
            assertFile label expected file = do
              exists <- doesFileExist file
              assertEqual label expected exists
            checkApp = do
              (code, out, err) <- readCreateProcessWithExitCode (proc appBin []) ""
              assertEqual ("standalone application should run: " ++ err) ExitSuccess code
              assertEqual "standalone application output" "standalone app\n" out
        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = " ++ show name
          , "fingerprint = " ++ fp
          , "libraries = {"
          , "    \"production\": (modules=[\"chosen\", \"broken\"], linkage=\"static\")"
          , "}"
          ]
        writeFile (srcDir </> "chosen.act") $ unlines
          [ "import std.math"
          , "import testing"
          , "import provider"
          , ""
          , "actor _test_foo(t: testing.EnvT):"
          , "    action def __startup__():"
          , "        assert provider.ready()"
          , "        t.success()"
          , ""
          , "def _test_foobar() -> None:"
          , "    assert std.math.sqrt(9.0) == 3.0"
          ]
        writeFile (srcDir </> "provider.act") $ unlines
          [ "import testing"
          , ""
          , "def ready() -> bool:"
          , "    return True"
          , ""
          , "def _test_provider() -> None:"
          , "    pass"
          ]
        writeFile (srcDir </> "actors.act") $ unlines
          [ "import testing"
          , ""
          , "actor _test_bar():"
          , "    pass"
          ]
        writeFile (srcDir </> "named.act") $ unlines
          [ "import testing"
          , ""
          , "actor Foo(t: testing.EnvT):"
          , "    action def __startup__():"
          , "        t.success()"
          ]
        writeFile (srcDir </> "broken.act") $ unlines
          [ "import testing"
          , ""
          , "def _test_broken() -> str:"
          , "    return 42"
          ]
        writeFile (srcDir </> "app.act") $ unlines
          [ "actor main(env):"
          , "    action def __startup__():"
          , "        print(\"standalone app\")"
          , "        env.exit(0)"
          ]

        checkTests ["--name", "oo"] []
        (invalidCode, invalidOut, invalidErr) <- runTest ["--name", "["]
        assertBool "invalid regex should fail" (invalidCode /= ExitSuccess)
        assertBool "invalid regex should report the pattern error"
          ("Invalid regex" `isInfixOf` (invalidOut ++ invalidErr))
        forM_ ["chosen", "provider", "actors", "named", "broken", "app"] $ \m -> do
          assertFile "no match or invalid regex should not compile modules" False (cFile m)
          assertFile "no match or invalid regex should not build executables" False (testBin m)

        forM_ ["Foo", "_test_Foo"] $ \pattern -> do
          checkTests ["--name", pattern] ["_test_Foo"]
          assertFile "actor without a test prefix should be selected from source" True (cFile "named")
          -- Exercise both names without a cached discovered-test list.
          cleanOut proj

        (appCode, appOut, appErr) <- readCreateProcessWithExitCode
          (proc acton ["build", "src/app.act"]) { cwd = Just proj } ""
        assertEqual ("application build failed:\nstdout:\n" ++ appOut ++ "\nstderr:\n" ++ appErr)
          ExitSuccess appCode
        checkApp
        appTime <- getModificationTime appBin

        checkTests ["--name", "foo"] ["_test_foo_wrapper"]
        assertFile "selected module should compile" True (cFile "chosen")
        assertFile "selected module's import should compile" True (cFile "provider")
        assertFile "selected test executable should exist" True (testBin "chosen")
        assertFile "imported test module should not get an executable" False (testBin "provider")
        assertFile "unselected actor module should not compile" False (cFile "actors")
        assertFile "unselected module's type error should not be compiled" False (cFile "broken")
        chosenTime <- getModificationTime (cFile "chosen")
        forM_ [([], True), (["--quiet"], False), (["--json"], False), (["--types"], False)] $ \(outputFlags, visible) -> do
          (timingCode, timingOut, timingErr) <- readCreateProcessWithExitCode
            (proc acton (["test", "--name", "foo", "--timing", "--iter", "1"] ++ outputFlags)) { cwd = Just proj } ""
          assertEqual ("timed selection failed:\n" ++ timingOut ++ timingErr) ExitSuccess timingCode
          assertEqual "selection timing respects output mode" visible
            ("Timing: test source selection " `isInfixOf` (timingOut ++ timingErr))
        (listCode, listOut, listErr) <- readCreateProcessWithExitCode
          (proc acton ["test", "list", "--module", "chosen", "--name", "foo"]) { cwd = Just proj } ""
        assertEqual ("listing selected tests failed:\n" ++ listOut ++ listErr) ExitSuccess listCode
        assertBool "listing should include the selected test" ("foo" `isInfixOf` listOut)
        assertBool "listing should omit other tests in the module" (not ("foobar" `isInfixOf` listOut))
        checkTests ["--module", "actors", "--name", "foo"] []
        assertFile "disjoint module/name selection should not compile the module" False (cFile "actors")
        checkTests ["--name", "_test_foobar", "--name", "_test_bar_wrapper"]
          ["_test_foobar", "_test_bar_wrapper"]
        assertFile "selected actor executable should exist" True (testBin "actors")
        checkTests ["--module", "actors", "--name", "bar"] ["_test_bar_wrapper"]
        checkTests ["--module", "actors"] ["_test_bar_wrapper"]
        checkTests ["--name", "foo.*"] ["_test_foo_wrapper", "_test_foobar"]
        assertFile "switching selection should preserve other generated modules" True (cFile "actors")
        assertFile "switching selection should preserve other test executables" True (testBin "actors")
        assertFile "imported test module should still have no executable" False (testBin "provider")
        assertEqual "unchanged selected source should reuse its generated C"
          chosenTime =<< getModificationTime (cFile "chosen")

        writeFile (srcDir </> "broken.act") $ unlines
          [ "def ready() -> bool:"
          , "    return True"
          ]
        checkTests [] ["_test_foo_wrapper", "_test_foobar", "_test_provider", "_test_bar_wrapper", "_test_Foo"]
        assertFile "full selection should build the provider test executable" True (testBin "provider")
        checkApp
        assertEqual "test builds should preserve the standalone application"
          appTime =<< getModificationTime appBin
        let productionLib = proj </> "out" </> "lib" </> "libproduction.a"
        assertFile "test builds should not produce declared production libraries" False productionLib
        (productionCode, productionOut, productionErr) <- readCreateProcessWithExitCode
          (proc acton ["build"]) { cwd = Just proj } ""
        assertEqual ("production rebuild failed:\n" ++ productionOut ++ productionErr) ExitSuccess productionCode
        assertFile "production builds should restore declared library grouping" True productionLib
        checkApp
  , testCase "acton test refreshes unselected dependency build inputs" $ do
      withSystemTempDirectory "acton-test-dependency-inputs" $ \tmp -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let app = tmp </> "app"
            dep = tmp </> "dep"
            helper = tmp </> "helper"
            writeProject :: FilePath -> String -> [(String, FilePath)] -> IO ()
            writeProject dir name deps = do
              createDirectoryIfMissing True (dir </> "src")
              let fp = Fingerprint.formatFingerprint
                    (Fingerprint.updateFingerprintPrefix
                      (Fingerprint.fingerprintPrefixForName name) 1)
              writeFile (dir </> "Build.act") $ unlines
                [ "name = " ++ show name
                , "fingerprint = " ++ fp
                , "dependencies = {" ++ intercalate ", "
                    [show n ++ ": (path=" ++ show p ++ ")" | (n, p) <- deps] ++ "}"
                ]
            writeSource dir name = writeFile (dir </> "src" </> name <.> "act") . unlines
            run args = do
              (code, out, err) <- readCreateProcessWithExitCode
                (proc acton args) { cwd = Just app } ""
              assertEqual ("acton " ++ unwords args ++ " failed:\n" ++ out ++ err) ExitSuccess code
              return out
            checkTest m raw = do
              out <- run ["test", "--json", "--no-cache", "--iter", "1", "--module", m]
              assertBool ("expected one selected test:\n" ++ out) ("\"total\":1" `isInfixOf` out)
              assertBool ("missing selected test " ++ raw ++ ":\n" ++ out)
                (("\"raw_name\":\"" ++ raw ++ "\"") `isInfixOf` out)
        writeProject dep "header_dep" []
        writeProject helper "header_helper" [("header_dep", "../dep")]
        writeProject app "header_app" [("header_dep", "../dep"), ("header_helper", "../helper")]
        writeSource dep "provider"
          [ "class Box(value):"
          , "    def __init__(self, x: int):"
          , "        self.x = x"
          , "    def get(self) -> int:"
          , "        return self.x"
          , ""
          , "def make_box() -> Box:"
          , "    return Box(42)"
          , ""
          , "def ready() -> int:"
          , "    return 1"
          ]
        writeSource dep "consumer"
          [ "import provider"
          , ""
          , "def box() -> provider.Box:"
          , "    return provider.make_box()"
          ]
        writeSource dep "bridge"
          [ "import provider"
          , ""
          , "def ready() -> int:"
          , "    return provider.ready()"
          ]
        writeSource helper "api"
          [ "import header_dep.consumer"
          , ""
          , "def value() -> int:"
          , "    return header_dep.consumer.box().get()"
          ]
        writeSource app "main"
          [ "import header_helper.api"
          , ""
          , "actor main(env):"
          , "    action def __startup__():"
          , "        assert header_helper.api.value() == 42"
          , "        env.exit(0)"
          ]
        writeSource app "chosen"
          [ "import testing"
          , "import header_dep.bridge"
          , ""
          , "def _test_indirect() -> None:"
          , "    assert header_dep.bridge.ready() == 1"
          ]
        writeSource app "other"
          [ "import testing"
          , "import header_helper.api"
          , ""
          , "def _test_box() -> None:"
          , "    assert header_helper.api.value() == 42"
          ]

        -- The full build caches helper's dependency on consumer and its Box API.
        -- Selecting chosen narrows provider while leaving helper unselected.
        void $ run ["build"]
        checkTest "chosen" "_test_indirect"
        checkTest "chosen" "_test_indirect"
        checkTest "other" "_test_box"
        void $ run ["build"]
        (appCode, appOut, appErr) <- readCreateProcessWithExitCode
          (proc (app </> "out" </> "bin" </> "main") []) ""
        assertEqual ("rebuilt application failed:\n" ++ appOut ++ appErr) ExitSuccess appCode
  , testCase "acton test discovers selected tests after an imported type changes" $ do
      withSystemTempDirectory "acton-test-selection-cache" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "test_selection_cache"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
            provider = srcDir </> "provider.act"
            runTest = readCreateProcessWithExitCode
              (proc acton ["test", "--json", "--no-cache", "--iter", "1", "--name", "discovered"]) { cwd = Just proj } ""
            checkCount expected = do
              (code, out, err) <- runTest
              assertEqual ("selected test failed:\n" ++ out ++ err) ExitSuccess code
              assertBool ("unexpected selected test count:\n" ++ out)
                (("\"total\":" ++ show expected) `isInfixOf` out)
        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = " ++ show name
          , "fingerprint = " ++ fp
          ]
        writeFile (srcDir </> "chosen.act") $ unlines
          [ "import testing"
          , "import provider"
          , "def _test_discovered():"
          , "    return provider.value()"
          ]
        writeFile provider "def value():\n    return 42\n"
        checkCount (0 :: Int)
        -- The unchanged selected source has a cached interface with no tests.
        -- Its inferred return type becomes eligible when the import changes.
        writeFile provider "def value():\n    return None\n"
        checkCount (1 :: Int)
  , testCase "build preserves unchanged root and Zig files" $ do
      withSystemTempDirectory "acton-build-file-reuse" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "build_file_reuse"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            rootFile = proj </> "out/types/main.root.c"
            files = [rootFile, proj </> "out/zig/build.zig", proj </> "out/zig/build.zig.zon"]
            oldTime = posixSecondsToUTCTime 1
            build root = do
              (code, out, err) <- readCreateProcessWithExitCode
                (proc acton ["build", "--root", "main." ++ root]) { cwd = Just proj } ""
              assertEqual ("build failed:\n" ++ out ++ err) ExitSuccess code
        createDirectory (proj </> "src")
        writeFile (proj </> "Build.act") ("name = " ++ show name ++ "\nfingerprint = " ++ fp ++ "\n")
        writeFile (proj </> "src/main.act") $ unlines
          [ "actor first(env: Env):"
          , "    action def __startup__():"
          , "        env.exit(11)"
          , ""
          , "actor second(env: Env):"
          , "    action def __startup__():"
          , "        env.exit(12)"
          ]
        build "first"
        forM_ ["build.zig", "build.zig.zon"] $ \file ->
          assertBool (file ++ " should not be generated in the project root") . not
            =<< doesFileExist (proj </> file)
        -- Use a known timestamp so this also detects rewrites on coarse filesystems.
        forM_ files $ \file -> setModificationTime file oldTime
        build "first"
        forM_ files $ \file ->
          assertEqual (file ++ " should retain its timestamp") oldTime =<< getModificationTime file
        build "second"
        assertBool "changing the root should update its stub" . (/= oldTime) =<< getModificationTime rootFile
        (code, out, err) <- readCreateProcessWithExitCode
          (proc (proj </> "out/bin/main") []) ""
        assertEqual ("rebuilt executable should use the new root:\n" ++ out ++ err) (ExitFailure 12) code
  , testCase "build and test timings respect output modes" $ do
      withSystemTempDirectory "acton-build-timing" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "build_timing"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            run args = do
              (code, out, err) <- readCreateProcessWithExitCode (proc acton args) { cwd = Just proj } ""
              assertEqual ("acton " ++ unwords args ++ " failed:\n" ++ out ++ err) ExitSuccess code
              return out
            checkNoTiming out = do
              assertBool "timing details should be omitted" (not ("Timing:" `isInfixOf` out))
              assertBool "Zig summary should be omitted" (not ("Build Summary:" `isInfixOf` out))
            checkSummary out = do
              let summaries = filter ("Build Summary:" `isPrefixOf`) (lines out)
              assertEqual "Zig summary should be printed once" 1 (length summaries)
              assertBool "Zig summary should not contain terminal escapes"
                (all (notElem '\ESC') summaries)
        createDirectoryIfMissing True (proj </> "src")
        writeFile (proj </> "Build.act") $ unlines
          [ "name = " ++ show name
          , "fingerprint = " ++ fp
          ]
        writeFile (proj </> "src" </> "main.act") $ unlines
          [ "import testing"
          , ""
          , "def _test_ready():"
          , "    testing.assertEqual(1, 1)"
          , ""
          , "actor main(env):"
          , "    action def __startup__():"
          , "        env.exit(0)"
          ]
        buildOut <- run ["build", "--timing", "--color", "always"]
        forM_ [ "compile planning", "Acton compilation", "dependency build preparation"
              , "root and build file preparation", "Zig build" ] $ \phase ->
          assertBool ("missing timing phase: " ++ phase)
            (("Timing: " ++ phase) `isInfixOf` buildOut)
        checkSummary buildOut
        testOut <- run ["test", "--timing", "--no-cache", "--iter", "1"]
        assertBool "test execution should be timed" ("Timing: test execution and cache" `isInfixOf` testOut)
        checkSummary testOut
        checkNoTiming =<< run ["build", "--timing", "--quiet"]
        jsonOut <- run ["test", "--timing", "--json", "--no-cache", "--iter", "1"]
        checkNoTiming jsonOut
        assertBool "JSON output should remain valid"
          (case Ae.eitherDecode (LBS.pack jsonOut) :: Either String Ae.Value of
             Right _ -> True
             Left _ -> False)
        checkNoTiming =<< run ["build", "--timing", "--types", "src/main.act"]
        checkSummary =<< run ["build", "--timing", "--verbose-zig"]
        -- Cyclic imports fail runCompilePlan itself, before normal type-error handling.
        writeFile (proj </> "src" </> "cycle_a.act") "import cycle_b\n"
        writeFile (proj </> "src" </> "cycle_b.act") "import cycle_a\n"
        forM_ [([], True), (["--quiet"], False)] $ \(flags, visible) -> do
          (code, out, err) <- readCreateProcessWithExitCode
            (proc acton (["build", "--timing"] ++ flags)) { cwd = Just proj } ""
          assertEqual ("cyclic imports should fail:\n" ++ out ++ err) (ExitFailure 1) code
          assertBool ("failure should come from cyclic imports:\n" ++ out ++ err)
            ("Cyclic imports:" `isInfixOf` (out ++ err))
          assertEqual "failed compilation timing respects output mode" (if visible then 1 else 0)
            (length (filter ("Timing: Acton compilation " `isPrefixOf`) (lines out)))
          assertBool "failed Acton compilation should not run Zig" (not ("Timing: Zig build " `isInfixOf` out))
  , testCase "acton test reruns cached snapshot when expected file changes" $ do
      withSystemTempDirectory "acton-test-snapshot-cache" $ \proj -> do
        actonBinDir <- Paths_acton.getBinDir
        let distActon = "../../dist/bin/acton"
            actonCandidate = actonBinDir </> "acton"
        hasDistActon <- doesFileExist distActon
        acton <- canonicalizePath $
          if hasDistActon
            then distActon
            else actonCandidate
        let name = "snapshot_cache"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
            modName = "snap"
            srcFile = srcDir </> modName <.> "act"
            expectedDir = proj </> "snapshots" </> "expected" </> modName
            expectedFile = expectedDir </> "stable"
            runTest args = readCreateProcessWithExitCode (proc acton ("test" : args)) { cwd = Just proj } ""

        createDirectoryIfMissing True srcDir
        createDirectoryIfMissing True expectedDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = \"" ++ name ++ "\""
          , "fingerprint = " ++ fp
          , ""
          ]
        writeFile srcFile $ unlines
          [ "import testing"
          , ""
          , "def _test_stable() -> str:"
          , "    return \"snapshot v1\""
          ]
        writeFile expectedFile "snapshot v1"

        (code1, out1, err1) <- runTest ["--iter", "1"]
        when (code1 /= ExitSuccess) $
          assertFailure ("initial acton test failed:\nstdout:\n" ++ out1 ++ "\nstderr:\n" ++ err1)

        (code2, out2, err2) <- runTest ["--iter", "1", "--show-cached"]
        when (code2 /= ExitSuccess) $
          assertFailure ("cached acton test failed:\nstdout:\n" ++ out2 ++ "\nstderr:\n" ++ err2)
        assertBool "second run should reuse cached snapshot result"
          ("Using cached results for 1 tests" `isInfixOf` out2)
        assertBool "cached run should mark the result as cached"
          ("* = cached test result" `isInfixOf` out2)

        writeFile expectedFile "snapshot v2"

        (code3, out3, err3) <- runTest ["--iter", "1", "--show-cached"]
        assertEqual "changed expected snapshot should invalidate cached success" (ExitFailure 1) code3
        assertBool "rerun should report snapshot mismatch"
          ("Test output does not match expected snapshot value" `isInfixOf` out3
            || "Test output does not match expected snapshot value" `isInfixOf` err3)
        assertBool "stale cached snapshot result should not be reused after expected change"
          (not ("Using cached results for 1 tests" `isInfixOf` out3))
  , testCase "acton test reruns a cached test when an .ext.c it uses changes" $ do
      withSystemTempDirectory "acton-test-ext-c-cache" $ \proj -> do
        actonBinDir <- Paths_acton.getBinDir
        let distActon = "../../dist/bin/acton"
            actonCandidate = actonBinDir </> "acton"
        hasDistActon <- doesFileExist distActon
        acton <- canonicalizePath $
          if hasDistActon
            then distActon
            else actonCandidate
        let name = "ext_c_cache"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
            prefix = name ++ "Q_nativeQ_"
            writeExtC :: Int -> IO ()
            writeExtC n = writeFile (srcDir </> "native.ext.c") $ unlines
              [ "void " ++ prefix ++ "__ext_init__() {"
              , "}"
              , ""
              , "int64_t " ++ prefix ++ "answer() {"
              , "    return " ++ show n ++ ";"
              , "}"
              ]
            runTest args = readCreateProcessWithExitCode (proc acton ("test" : args)) { cwd = Just proj } ""

        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = \"" ++ name ++ "\""
          , "fingerprint = " ++ fp
          , ""
          ]
        writeFile (srcDir </> "native.act") $ unlines
          [ "def answer() -> int:"
          , "    NotImplemented"
          ]
        writeExtC 42
        -- The test reaches the C code only through an Acton function.
        writeFile (srcDir </> "test_native.act") $ unlines
          [ "import testing"
          , "import native"
          , ""
          , "def doubled() -> int:"
          , "    return 2 * native.answer()"
          , ""
          , "def _test_answer():"
          , "    testing.assertEqual(doubled(), 84)"
          ]

        (code1, out1, err1) <- runTest ["--iter", "1"]
        when (code1 /= ExitSuccess) $
          assertFailure ("initial acton test failed:\nstdout:\n" ++ out1 ++ "\nstderr:\n" ++ err1)

        (code2, out2, err2) <- runTest ["--iter", "1", "--show-cached"]
        when (code2 /= ExitSuccess) $
          assertFailure ("cached acton test failed:\nstdout:\n" ++ out2 ++ "\nstderr:\n" ++ err2)
        assertBool "second run should reuse the cached result"
          ("Using cached results for 1 tests" `isInfixOf` out2)

        writeExtC 41

        (code3, out3, err3) <- runTest ["--iter", "1", "--show-cached"]
        assertEqual ("an edit of native.ext.c should invalidate the cached success:\nstdout:\n" ++ out3 ++ "\nstderr:\n" ++ err3)
          (ExitFailure 1) code3
        assertBool "the cached result should not be reused after an edit of native.ext.c"
          (not ("Using cached results for 1 tests" `isInfixOf` out3))
  , testCase "acton test reruns a cached test when a file its .ext.c includes changes" $ do
      withSystemTempDirectory "acton-test-ext-c-include-cache" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "ext_c_include_cache"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
            prefix = name ++ "Q_nativeQ_"
            writeValue :: Int -> IO ()
            writeValue n = writeFile (srcDir </> "native_value.h") ("#define NATIVE_VALUE " ++ show n ++ "\n")
            runTest args = readCreateProcessWithExitCode (proc acton ("test" : args)) { cwd = Just proj } ""

        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = \"" ++ name ++ "\""
          , "fingerprint = " ++ fp
          , ""
          ]
        writeFile (srcDir </> "native.act") $ unlines
          [ "def answer() -> int:"
          , "    NotImplemented"
          ]
        writeFile (srcDir </> "native.ext.c") $ unlines
          [ "#include \"native_value.h\""
          , ""
          , "void " ++ prefix ++ "__ext_init__() {"
          , "}"
          , ""
          , "int64_t " ++ prefix ++ "answer() {"
          , "    return NATIVE_VALUE;"
          , "}"
          ]
        writeValue 42
        writeFile (srcDir </> "test_native.act") $ unlines
          [ "import testing"
          , "import native"
          , ""
          , "def _test_answer():"
          , "    testing.assertEqual(native.answer(), 42)"
          ]

        (code1, out1, err1) <- runTest ["--iter", "1"]
        when (code1 /= ExitSuccess) $
          assertFailure ("initial acton test failed:\nstdout:\n" ++ out1 ++ "\nstderr:\n" ++ err1)

        (code2, out2, err2) <- runTest ["--iter", "1", "--show-cached"]
        when (code2 /= ExitSuccess) $
          assertFailure ("cached acton test failed:\nstdout:\n" ++ out2 ++ "\nstderr:\n" ++ err2)
        assertBool "second run should reuse the cached result"
          ("Using cached results for 1 tests" `isInfixOf` out2)

        -- Only the header changes, neither native.act nor native.ext.c.
        writeValue 41

        (code3, out3, err3) <- runTest ["--iter", "1", "--show-cached"]
        assertEqual ("an edit of native_value.h should invalidate the cached success:\nstdout:\n" ++ out3 ++ "\nstderr:\n" ++ err3)
          (ExitFailure 1) code3
        assertBool "the cached result should not be reused after an edit of native_value.h"
          (not ("Using cached results for 1 tests" `isInfixOf` out3))
  , testCase "acton test keys cached results on the RTS environment" $ do
      withSystemTempDirectory "acton-test-env-cache" $ \proj -> do
        actonBinDir <- Paths_acton.getBinDir
        let distActon = "../../dist/bin/acton"
            actonCandidate = actonBinDir </> "acton"
        hasDistActon <- doesFileExist distActon
        acton <- canonicalizePath $
          if hasDistActon
            then distActon
            else actonCandidate
        env0 <- withoutGcVariables <$> getEnvironment
        let name = "env_cache"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
            runTest extraEnv args = readCreateProcessWithExitCode
              (proc acton ("test" : args)) { cwd = Just proj, env = Just (extraEnv ++ env0) } ""
            cached out = "Using cached results for 1 tests" `isInfixOf` out

        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = \"" ++ name ++ "\""
          , "fingerprint = " ++ fp
          , ""
          ]
        writeFile (srcDir </> "test_plain.act") $ unlines
          [ "import testing"
          , ""
          , "def _test_plain():"
          , "    testing.assertEqual(1 + 1, 2)"
          ]

        (code1, out1, err1) <- runTest [] ["--iter", "1"]
        when (code1 /= ExitSuccess) $
          assertFailure ("initial acton test failed:\nstdout:\n" ++ out1 ++ "\nstderr:\n" ++ err1)
        (code2, out2, err2) <- runTest [] ["--iter", "1", "--show-cached"]
        when (code2 /= ExitSuccess) $
          assertFailure ("cached acton test failed:\nstdout:\n" ++ out2 ++ "\nstderr:\n" ++ err2)
        assertBool "second run should reuse the cached result" (cached out2)

        -- A generational run must run the test, not report the ordinary result.
        (code3, out3, err3) <- runTest [("ACTON_GC_MODE", "generational")] ["--iter", "1", "--show-cached"]
        when (code3 /= ExitSuccess) $
          assertFailure ("generational acton test failed:\nstdout:\n" ++ out3 ++ "\nstderr:\n" ++ err3)
        assertBool "ACTON_GC_MODE=generational should not reuse the ordinary result" (not (cached out3))

        -- The RTS rejects this value, so only a run of the test can report it.
        (code4, out4, err4) <- runTest [("ACTON_GC_MODE", "bogus")] ["--iter", "1", "--show-cached"]
        assertBool ("ACTON_GC_MODE=bogus should fail the test run:\nstdout:\n" ++ out4 ++ "\nstderr:\n" ++ err4)
          (code4 /= ExitSuccess)
        assertBool "ACTON_GC_MODE=bogus should not reuse a cached result" (not (cached out4))
  , testCase "acton test keys cached results on the flags that change a test binary" $ do
      withSystemTempDirectory "acton-test-flags-cache" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "flags_cache"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
            runTest args = readCreateProcessWithExitCode (proc acton ("test" : args)) { cwd = Just proj } ""
            cached out = "Using cached results for 1 tests" `isInfixOf` out
            succeed label (code, out, err) =
              when (code /= ExitSuccess) $
                assertFailure (label ++ " failed:\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err)

        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = \"" ++ name ++ "\""
          , "fingerprint = " ++ fp
          , ""
          ]
        writeFile (srcDir </> "test_plain.act") $ unlines
          [ "import testing"
          , ""
          , "def _test_plain():"
          , "    testing.assertEqual(1 + 1, 2)"
          ]

        succeed "initial acton test" =<< runTest ["--iter", "1"]
        r2@(_, out2, _) <- runTest ["--iter", "1", "--show-cached"]
        succeed "cached acton test" r2
        assertBool "second run should reuse the cached result" (cached out2)
        -- --no-threads builds another test binary, which must run.
        r3@(_, out3, _) <- runTest ["--iter", "1", "--show-cached", "--no-threads"]
        succeed "acton test --no-threads" r3
        assertBool "--no-threads should not reuse the result of a threaded run" (not (cached out3))
  , testCase "acton test --no-cache stores the results it runs" $ do
      withSystemTempDirectory "acton-test-no-cache-store" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        let name = "no_cache_store"
            fp = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix
                (Fingerprint.fingerprintPrefixForName name) 1)
            srcDir = proj </> "src"
            runTest args = readCreateProcessWithExitCode (proc acton ("test" : args)) { cwd = Just proj } ""

        createDirectoryIfMissing True srcDir
        writeFile (proj </> "Build.act") $ unlines
          [ "name = \"" ++ name ++ "\""
          , "fingerprint = " ++ fp
          , ""
          ]
        writeFile (srcDir </> "test_plain.act") $ unlines
          [ "import testing"
          , ""
          , "def _test_plain():"
          , "    testing.assertEqual(1 + 1, 2)"
          ]

        (code1, out1, err1) <- runTest ["--iter", "1", "--no-cache"]
        when (code1 /= ExitSuccess) $
          assertFailure ("acton test --no-cache failed:\nstdout:\n" ++ out1 ++ "\nstderr:\n" ++ err1)
        -- The result of the --no-cache run is the one a later run reuses.
        (code2, out2, err2) <- runTest ["--iter", "1", "--show-cached"]
        when (code2 /= ExitSuccess) $
          assertFailure ("cached acton test failed:\nstdout:\n" ++ out2 ++ "\nstderr:\n" ++ err2)
        assertBool ("a run after --no-cache should reuse its result:\n" ++ out2)
          ("Using cached results for 1 tests" `isInfixOf` out2)
  ]
  where
    parserInfo = OA.info (C.cmdLineParser OA.<**> OA.helper) C.descr

    parseArgs args =
      case OA.execParserPure (C.cmdLinePrefs args) parserInfo args of
        OA.Success result -> return result
        OA.Failure failure -> do
          let (msg, _) = OA.renderFailure failure "acton"
          assertFailure ("parser failed for " ++ unwords args ++ ":\n" ++ msg)
        OA.CompletionInvoked _ ->
          assertFailure ("parser requested shell completion for " ++ unwords args)

    assertParseFails args =
      case OA.execParserPure OA.defaultPrefs parserInfo args of
        OA.Failure _ -> return ()
        OA.Success _ -> assertFailure ("parser unexpectedly accepted " ++ unwords args)
        OA.CompletionInvoked _ ->
          assertFailure ("parser requested shell completion for " ++ unwords args)

    assertParsedBuildOptimize args expected = do
      parsed <- parseArgs args
      case parsed of
        C.CmdOpt _ (C.Build buildOpts) ->
          assertEqual ("unexpected optimize mode for " ++ unwords args)
            expected
            (C.optimize (C.buildCompile buildOpts))
        _ ->
          assertFailure ("expected build command for " ++ unwords args)

    renderParserHelp args =
      case OA.execParserPure (C.cmdLinePrefs args) parserInfo args of
        OA.Failure failure -> pure (fst (OA.renderFailure failure "acton"))
        OA.Success _ -> assertFailure ("expected parser help for " ++ unwords args)
        OA.CompletionInvoked _ ->
          assertFailure ("parser requested shell completion for " ++ unwords args)

    flagGolden = sampleGolden "test/parse/simple.act"

    sampleGolden sampleFile label golden flags =
      goldenVsString label golden $ do
        acton <- canonicalizePath "../../dist/bin/acton"
        sample <- canonicalizePath sampleFile
        (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc acton (flags ++ [sample])) ""
        assertEqual ("acton " ++ unwords flags ++ " should succeed") ExitSuccess returnCode
        assertEqual ("acton " ++ unwords flags ++ " stderr") "" cmdErr
        return (LBS.pack (maskCodegenTag cmdOut))

    -- The tag of generated code changes with every input of the back
    -- passes, the C code of the runtime and the builtins included, so the
    -- goldens keep the tag's line but not its hash.
    maskCodegenTag = intercalate "\n" . map maskLine . splitOn "\n"
    maskLine line
      | tag `isPrefixOf` line = tag ++ " <hash> */"
      | otherwise             = line
      where tag = "/* Acton impl hash:"

actonProjTests =
  testGroup "compiler project tests"
  [ dependencyDeclarationTests
  , mallocBuildOptionTests
  , gcBuildOptionTests
  , gcThpBuildOptionTests
  , gcTuningBuildOptionTests
  , gcHeapGrowthBuildOptionTests
  , gcCollectorOptionTests
  , maxWthreadsBuildOptionTests
  , zigBuildFailureTests

  , testCase "simple project" $ do
        testBuild "" ExitSuccess False "test/project/simple"
        testBuild "" ExitSuccess False "test/project/simple"

  , testCase "a diagnostic is written in one piece while other modules are compiled" $ do
        withSystemTempDirectory "acton-diagnostic-one-piece" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let proj = tmp </> "pieces"
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
              -- The diagnostic of the one module with a type error, as the
              -- compiler writes it when no other thread writes.
              diagnostic = unlines
                [ "[error]: Constraint violation"
                , "     +--> bad.act@1:17-1:20"
                , "     |"
                , "   1 | greeting: int = 'x'"
                , "     :                 ^--"
                , "     :                 `- The type of the indicated expression (inferred to be __builtin__.str) must be a subclass of __builtin__.int"
                , "-----+"
                ]
          createDirectoryIfMissing True (proj </> "src")
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"pieces\""
            , "fingerprint = " ++ mkFp "pieces"
            ]
          writeFile (proj </> "src" </> "pieces.act") $ unlines
            [ "actor main(env: Env):"
            , "    action def __startup__():"
            , "        env.exit(0)"
            ]
          writeFile (proj </> "src" </> "bad.act") "greeting: int = 'x'\n"
          forM_ [1 .. 40 :: Int] $ \n ->
            writeFile (proj </> "src" </> ("m" ++ show n ++ ".act")) $ unlines
              [ "def f(x: int) -> int:"
              , "    return x + " ++ show n
              , ""
              , "def g(xs: list[int]) -> int:"
              , "    total = 0"
              , "    for x in xs:"
              , "        total += f(x)"
              , "    return total"
              ]
          -- Stdout is a pipe here, so no progress is rendered.  The forty
          -- modules log their lines while the diagnostic is written.  A
          -- build that lets two threads write at the same time mixes them
          -- in most runs, so five builds show it.
          forM_ [1 .. 5 :: Int] $ \_ -> do
            removePathForcibly (proj </> "out")
            (code, out, err) <- readCreateProcessWithExitCode (proc actonExe ["build", "--color", "never"]) { cwd = Just proj } ""
            assertBool ("the build should fail\n" ++ out ++ err) (code /= ExitSuccess)
            assertBool ("expected the diagnostic in one piece in\n" ++ out ++ err) (diagnostic `isInfixOf` out)

  , testCase "project imports std.json" $ do
        withSystemTempDirectory "acton-std-json-import" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let proj = tmp </> "std_json_import"
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
          createDirectoryIfMissing True (proj </> "src")
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"std_json_import\""
            , "fingerprint = " ++ mkFp "std_json_import"
            ]
          writeFile (proj </> "src" </> "main.act") $ unlines
            [ "import std.json"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        print(std.json.encode({\"answer\": 42}))"
            , "        env.exit(0)"
            ]
          (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode
            (proc actonExe ["build", "--color", "never"]) { cwd = Just proj } ""
          assertEqual ("project importing std.json should build\nstdout:\n" ++ cmdOut ++ "\nstderr:\n" ++ cmdErr)
            ExitSuccess returnCode
          zon <- readFile (proj </> "out/zig/build.zig.zon")
          buildZig <- readFile (proj </> "out/zig/build.zig")
          assertBool "std should use an Acton package key"
            (".acton_pkg_std = .{" `isInfixOf` zon)
          assertBool "std should not shadow Zig's builtin module"
            (not ("        .std = .{" `isInfixOf` zon))
          assertBool "std lookup should match its package key"
            ("b.dependency(\"acton_pkg_std\"" `isInfixOf` buildZig)
          (runCode, runOut, runErr) <- readCreateProcessWithExitCode
            (proc (proj </> "out/bin/main") []) ""
          assertEqual ("project importing std.json should run\nstdout:\n" ++ runOut ++ "\nstderr:\n" ++ runErr)
            ExitSuccess runCode
          assertEqual "std.json output" "{\"answer\":42}\n" runOut

  , testCase "Hashable.hash may not retain its hasher" $ do
        withSystemTempDirectory "acton-hashable-hasher-escape" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let proj = tmp </> "hashable_hasher_escape"
              projectName = "hashable_hasher_escape"
              fingerprint = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName projectName) 1)
          createDirectoryIfMissing True (proj </> "src")
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"" ++ projectName ++ "\""
            , "fingerprint = " ++ fingerprint
            ]
          writeFile (proj </> "src" </> "main.act") $ unlines
            [ "class Bad(object):"
            , "    value: int"
            , "    def __init__(self, value: int):"
            , "        self.value = value"
            , "extension Bad(Hashable):"
            , "    def __eq__(self, other):"
            , "        return self.value == other.value"
            , "    def hash(self, h):"
            , "        retained = lambda: h"
            , "actor main(env):"
            , "    action def __startup__():"
            , "        print(hash(Bad(1)))"
            , "        env.exit(0)"
            ]
          (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode
            (proc actonExe ["build", "--skip-build", "--color", "never"])
              { cwd = Just proj } ""
          assertEqual ("escaping hasher should fail\nstdout:\n" ++ cmdOut ++ "\nstderr:\n" ++ cmdErr)
            (ExitFailure 1) returnCode
          assertBool ("failure should explain the Hashable.hash contract\n" ++ cmdOut ++ cmdErr)
            ("Hashable.hash must consume the hasher only during the call" `isInfixOf` (cmdOut ++ cmdErr))

  , testCase "with missing src/ dir" $ do
        testBuild "" (ExitFailure 1) False "test/project/missing_src"

  , testCase "qualified --root test.main" $ do
        testBuild "--root test.main" ExitSuccess False "test/project/qualified_root"

  -- after used to avoid races on files in same project dir as above test
  , after AllFinish "qualified_root" $
    testCase "unqualified --root main" $ do
        (returnCode, cmdOut, cmdErr) <- buildThing "--root main" "test/project/qualified_root"
        assertEqual "acton should error out" (ExitFailure 1) returnCode
        assertEqual "acton should report error" "acton: Project build requires a qualified root actor name, like foo.main\n" cmdErr

  , testCase "project with nested path deps" $ do
        let proj = "../../test/compiler/acton_proj_deps"
            depA = proj </> "deps/dep_a"
            depB = proj </> "deps/dep_b"
            wipe p = void $ readCreateProcessWithExitCode (shell $ "rm -rf " ++ p ++ "/out") ""
        mapM_ wipe [proj, depA, depB]
        actonExe <- canonicalizePath "../../dist/bin/acton"
        -- Build main project via acton; dependencies should be built automatically
        testBuild "" ExitSuccess False proj
        -- Run produced binary
        (cRun, _outRun, _errRun) <- readCreateProcessWithExitCode (shell "./out/bin/main"){ cwd = Just proj } ""
        assertEqual "project binary should run" ExitSuccess cRun
        zon <- readFile (proj </> "out/zig/build.zig.zon")
        assertBool "build.zig.zon should declare dep_a" (".acton_pkg_dep_a" `isInfixOf` zon)
        assertBool "build.zig.zon should declare dep_b" (".acton_pkg_dep_b" `isInfixOf` zon)
        (cSig, outSig, _errSig) <- readCreateProcessWithExitCode (proc actonExe ["sig", "dep_a"]){ cwd = Just proj } ""
        assertEqual "acton sig dep_a should work" ExitSuccess cSig
        assertBool "acton sig dep_a should list answer_a" ("answer_a" `isInfixOf` outSig)
        (cFail, _outFail, err) <- readCreateProcessWithExitCode (proc actonExe ["sig", "dep_b"]){ cwd = Just proj } ""
        assertEqual "acton sig dep_b should fail" (ExitFailure 1) cFail
        assertBool "acton sig dep_b should state the error" ("Module not found" `isInfixOf` err)
  , testCase "builds dependencies even if unused in imports" $ do
        let proj = "../../test/compiler/unused_dep"
            depU = proj </> "deps/dep_unused"
            wipe p = void $ readCreateProcessWithExitCode (shell $ "rm -rf " ++ p ++ "/out") ""
        mapM_ wipe [proj, depU]
        testBuild "" ExitSuccess False proj
        let depObj = depU </> "out/types/acton_empty.c"
        exists <- doesFileExist depObj
        assertBool "dependency output should be generated even if unused (dummy allowed)" exists
  , testCase "dep overrides propagate to build.zig.zon" $ do
        let proj = "../../test/compiler/dep_override"
            depA = proj </> "deps/dep_a"
            depB = proj </> "deps/dep_b"
            depC = proj </> "deps/dep_c"
            wipe p = void $ readCreateProcessWithExitCode (shell $ "rm -rf " ++ p ++ "/out") ""
            expect needle hay msg = assertBool msg (needle `isInfixOf` hay)
            expectAny needles hay msg = assertBool msg (any (`isInfixOf` hay) needles)
        mapM_ wipe [proj, depA, depB, depC]
        runActon "build --dep dep_a=deps/dep_a --dep dep_b=deps/dep_b --dep ghost=deps/ghost" ExitSuccess False proj
        rootZon <- readFile (proj </> "out/zig/build.zig.zon")
        depAZon <- readFile (depA </> "out/zig/build.zig.zon")
        expect ".acton_pkg_dep_a = .{" rootZon "root build.zig.zon should declare dep_a"
        expectAny ["dep_override/deps/dep_a", "dep_override\\deps\\dep_a"] rootZon "root build.zig.zon should use dep_a override path"
        expect ".acton_pkg_dep_b = .{" rootZon "root build.zig.zon should declare dep_b"
        expectAny ["dep_override/deps/dep_b", "dep_override\\deps\\dep_b"] rootZon "root build.zig.zon should use dep_b override path transitively"
        assertBool "root build.zig.zon should not use cached dep_b hash path" (not ("dep_b-" `isInfixOf` rootZon))
        expect ".acton_pkg_dep_c = .{" rootZon "root build.zig.zon should declare dep_c (non-overridden) transitively"
        expectAny ["dep_override/deps/dep_c", "dep_override\\deps\\dep_c"] rootZon "root build.zig.zon should keep dep_c path"
        assertBool "root build.zig.zon should not include undeclared ghost override" (not ("ghost" `isInfixOf` rootZon))
        expect ".acton_pkg_dep_b = .{" depAZon "dep_a build.zig.zon should declare dep_b"
        expectAny ["dep_override/deps/dep_b", "dep_override\\deps\\dep_b", "../dep_b", "..\\dep_b"] depAZon "dep_a build.zig.zon should use dep_b override path"
        assertBool "dep_a build.zig.zon should not use cached dep_b hash path" (not ("dep_b-" `isInfixOf` depAZon))
        expect ".acton_pkg_dep_c = .{" depAZon "dep_a build.zig.zon should declare dep_c"
        expectAny ["dep_override/deps/dep_c", "dep_override\\deps\\dep_c", "../dep_c", "..\\dep_c"] depAZon "dep_a build.zig.zon should keep dep_c path"
        assertBool "dep_a build.zig.zon should not include undeclared ghost override" (not ("ghost" `isInfixOf` depAZon))
  , testCase "zig deps do not collide with package deps in build.zig.zon" $ do
        withSystemTempDirectory "acton-zig-dep-name-collision" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let rootProj = tmp </> "root"
              wrapperProj = rootProj </> "deps" </> "acton_lmdb"
              zigProj = rootProj </> "deps" </> "lmdb_zig"
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
          createDirectoryIfMissing True (rootProj </> "src")
          createDirectoryIfMissing True (wrapperProj </> "src")
          createDirectoryIfMissing True (zigProj </> "src")
          writeFile (rootProj </> "Build.act") $ unlines
            [ "name = \"root_proj\""
            , "fingerprint = " ++ mkFp "root_proj"
            , "dependencies = {"
            , "    \"lmdb\": (path=\"deps/acton_lmdb\")"
            , "}"
            , "zig_dependencies = {}"
            ]
          writeFile (rootProj </> "src" </> "main.act") $ unlines
            [ "from acton_lmdb.lmdb import ready"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        if ready():"
            , "            env.exit(0)"
            , "        else:"
            , "            env.exit(1)"
            ]
          writeFile (wrapperProj </> "Build.act") $ unlines
            [ "name = \"acton_lmdb\""
            , "fingerprint = " ++ mkFp "acton_lmdb"
            , "dependencies = {}"
            , "zig_dependencies = {"
            , "    \"lmdb\": (path=\"../lmdb_zig\", artifacts=[\"lmdb\"])"
            , "}"
            ]
          writeFile (wrapperProj </> "src" </> "lmdb.act") $ unlines
            [ "def ready() -> bool:"
            , "    return True"
            ]
          writeFile (zigProj </> "build.zig") $ unlines
            [ "const std = @import(\"std\");"
            , ""
            , "pub fn build(b: *std.Build) void {"
            , "    const target = b.standardTargetOptions(.{});"
            , "    const optimize = b.standardOptimizeOption(.{});"
            , "    const lib = b.addLibrary(.{"
            , "        .name = \"lmdb\","
            , "        .linkage = .static,"
            , "        .root_module = b.createModule(.{"
            , "            .root_source_file = b.path(\"src/root.zig\"),"
            , "            .target = target,"
            , "            .optimize = optimize,"
            , "        }),"
            , "    });"
            , "    b.installArtifact(lib);"
            , "}"
            ]
          writeFile (zigProj </> "build.zig.zon") $ unlines
            [ ".{"
            , "    .name = .lmdb_zig,"
            , "    .version = \"0.0.0\","
            , "    .fingerprint = 0xd571f8beb86c413e,"
            , "    .minimum_zig_version = \"0.17.0\","
            , "    .dependencies = .{},"
            , "    .paths = .{\"\"},"
            , "}"
            ]
          writeFile (zigProj </> "src" </> "root.zig") $ unlines
            [ "pub export fn lmdb_test() void {}"
            ]
          (returnCode, _cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe ["build"]){ cwd = Just rootProj } ""
          assertEqual "acton should build when package and zig deps share a name" ExitSuccess returnCode
          assertBool "acton should not report the old dependency option collision" (not ("invalid option: -Dacton_modules" `isInfixOf` cmdErr))
          rootZon <- readFile (rootProj </> "out/zig/build.zig.zon")
          rootBuildZig <- readFile (rootProj </> "out/zig/build.zig")
          assertBool "root build.zig.zon should namespace the package dep key" ("        .acton_pkg_lmdb = .{" `isInfixOf` rootZon)
          assertBool "root build.zig.zon should namespace the zig dep key" ("        .acton_zig_lmdb = .{" `isInfixOf` rootZon)
          assertEqual "root build.zig.zon should emit the package dep key only once"
            1
            (length (filter (== "        .acton_pkg_lmdb = .{") (lines rootZon)))
          assertBool "root build.zig should keep the package dep lookup"
            ("const actdep_lmdb = b.dependency(\"acton_pkg_lmdb\"" `isInfixOf` rootBuildZig)
          assertBool "root build.zig should namespace the zig dep lookup"
            ("const dep_lmdb = b.dependency(\"acton_zig_lmdb\"" `isInfixOf` rootBuildZig)
          assertBool "root build.zig should skip LTO for macOS targets"
            ("const enable_lto = optimize != .debug and target.result.os.tag != .macos;" `isInfixOf` rootBuildZig)
          assertBool "root build.zig should enable LTO for the project library"
            ("if (enable_lto) libActonProject.lto = .thin;" `isInfixOf` rootBuildZig)
          assertBool "root build.zig should enable LTO for executables"
            ("if (enable_lto) executable.lto = .thin;" `isInfixOf` rootBuildZig)
  , testCase "package deps only get build options they declare" $ do
        withSystemTempDirectory "acton-dep-build-options" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let app = tmp </> "app"
              lib = tmp </> "lib1"
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
          createDirectoryIfMissing True (app </> "src")
          createDirectoryIfMissing True (lib </> "src")
          writeFile (app </> "Build.act") $ unlines
            [ "name = \"app\""
            , "fingerprint = " ++ mkFp "app"
            , "dependencies = {"
            , "    \"lib1\": (path=\"../lib1\")"
            , "}"
            ]
          writeFile (app </> "src" </> "app.act") $ unlines
            [ "import lib1.greet"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        print(lib1.greet.hello())"
            , "        env.exit(0)"
            ]
          writeFile (lib </> "Build.act") $ unlines
            [ "name = \"lib1\""
            , "fingerprint = " ++ mkFp "lib1"
            ]
          writeFile (lib </> "src" </> "greet.act") $ unlines
            [ "def hello() -> str:"
            , "    return \"x\""
            ]
          -- Zig only warns about options a dependency does not declare, and
          -- acton hides zig's stderr on success unless --verbose-zig is given.
          -- --debug-all, --static and --db pass options on to base, std and
          -- backend.
          forM_ [["build", "--verbose-zig"], ["build", "--debug-all", "--static", "--db", "--verbose-zig"]] $ \args -> do
            (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe args){ cwd = Just app } ""
            let output = cmdOut ++ cmdErr
            assertEqual (unwords ("acton" : args) ++ " should succeed\n" ++ output) ExitSuccess returnCode
            assertBool ("zig stderr should be shown\n" ++ output)
              ("info(verbose): " `isInfixOf` output)
            assertBool ("zig should not reject options passed to package deps\n" ++ output)
              (not ("invalid option" `isInfixOf` output))
  , testCase "Debug builds compile each library once, optimized unless --debug-all, and nothing with LTO" $ do
        withSystemTempDirectory "acton-debug-all" $ \proj -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          createDirectoryIfMissing True (proj </> "src")
          writeFile (proj </> "Build.act") $ unlines
            [ "name = \"app\""
            , "fingerprint = " ++ Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName "app") 1)
            ]
          writeFile (proj </> "src" </> "app.act") $ unlines
            [ "actor main(env):"
            , "    action def __startup__():"
            , "        env.exit(0)"
            ]
          -- With --db, base, backend and std request some of the same
          -- libraries, such as the collector. Unless they use the same options
          -- and mode, zig builds a library twice.
          forM_ [(["--debug"], "-Osafe"), (["--debug-all", "--static"], "-Odebug")] $ \(flags, mode) -> do
            let args = ["build"] ++ flags ++ ["--db", "--verbose-zig"]
                cmd = unwords ("acton" : args)
            (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe args){ cwd = Just proj } ""
            let output = cmdOut ++ cmdErr
                -- Zig passes the arguments of a long command in a file.
                arguments ('@':file) | "/args/" `isInfixOf` file = map (filter (/= '"')) . words <$> readFile file
                arguments word                                   = return [word]
            commands <- mapM (fmap concat . mapM arguments . words) (lines output)
            let -- base and the C libraries. The code of the program, of std's
                -- modules and of the DB client is always in the program's mode.
                libs = [ (name, ws) | ws <- commands, "build-lib" `elem` ws, "--name" : name : _ <- tails ws
                                    , name `notElem` ["ActonProject", "ActonDB"] ]
                twice = [ name | name : _ : _ <- group (sort (map fst libs)) ]
                otherMode = [ name | (name, ws) <- libs, mode `notElem` ws ]
                ltoCommands = filter (any ("-flto" `isPrefixOf`)) commands
            assertEqual (cmd ++ " should succeed\n" ++ output) ExitSuccess returnCode
            assertBool (cmd ++ " should build base\n" ++ output) ("Acton" `elem` map fst libs)
            assertEqual (cmd ++ " should build each library once") [] twice
            assertEqual (cmd ++ " should build base and the C libraries with " ++ mode) [] otherMode
            -- Outside macOS each link would compile a library's LTO bitcode again.
            assertBool (cmd ++ " should compile nothing with LTO\n" ++ unlines (map unwords ltoCommands))
              (null ltoCommands)
            program <- BS.readFile (proj </> "out" </> "bin" </> "app")
            assertEqual (cmd ++ " program loads base from a shared library") ("--static" `notElem` flags) (loadsSharedBase program)
            (runCode, runOut, runErr) <- readCreateProcessWithExitCode (proc (proj </> "out" </> "bin" </> "app") []) ""
            assertEqual (cmd ++ " program should run\n" ++ runOut ++ runErr) ExitSuccess runCode
  , testCase "Debug programs load base from a shared library, release programs contain it" $ do
        withSystemTempDirectory "acton-shared-library" $ \proj -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          writeFile (proj </> "app.act") $ unlines
            [ "actor main(env):"
            , "    action def __startup__():"
            , "        print(\"started\")"
            , "        env.exit(0)"
            ]
          forM_ [("--debug", True), ("--release", False)] $ \(flag, shared) -> do
            let cmd = unwords ["acton", flag]
            (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe [flag, "app.act"]){ cwd = Just proj } ""
            assertEqual (cmd ++ " should succeed\n" ++ cmdOut ++ cmdErr) ExitSuccess returnCode
            (_, runOut, _) <- readCreateProcessWithExitCode (proc (proj </> "app") []) ""
            assertEqual (cmd ++ " program output") "started\n" runOut
            program <- BS.readFile (proj </> "app")
            assertEqual (cmd ++ " program loads base from a shared library") shared (loadsSharedBase program)
            -- Part of a message of the handlers of undefined behaviour in C code
            let hasHandlers = BC.pack "out of bounds for type" `BS.isInfixOf` program
            when shared $ assertBool (cmd ++ " program should use the handlers of the shared library") (not hasHandlers)
  , testCase "projects in different directories share compiled libraries" $ do
        withSystemTempDirectory "acton-shared-libraries" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let build name = do
                let proj = tmp </> name
                createDirectoryIfMissing True (proj </> "src")
                writeFile (proj </> "Build.act") $ unlines
                  [ "name = \"app\""
                  , "fingerprint = " ++ Fingerprint.formatFingerprint
                      (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName "app") 1)
                  ]
                writeFile (proj </> "src" </> "app.act") $ unlines
                  [ "actor main(env):"
                  , "    action def __startup__():"
                  , "        env.exit(0)"
                  ]
                (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe ["build", "--timing"]){ cwd = Just proj } ""
                assertEqual ("acton build should succeed\n" ++ cmdOut ++ cmdErr) ExitSuccess returnCode
                return cmdOut
          _ <- build "one"
          summary <- build "two"
          -- The first line of a library has the result, later ones only refer
          -- to it. The code of a project is always in its own library.
          let libs = nubBy (\a b -> fst a == fst b)
                [ (name, line) | line <- lines summary, "compile" : kind : name : _ <- tails (words line)
                               , kind `elem` ["lib", "obj"], name /= "ActonProject" ]
          assertBool ("zig's summary should name base\n" ++ summary) ("Acton" `elem` map fst libs)
          assertEqual ("the second project should build no library again\n" ++ summary) []
            [ name | (name, line) <- libs, not (" cached " `isInfixOf` line) ]
  , testCase "transitive zig deps deduplicate by identity and split on collision" $ do
        withSystemTempDirectory "acton-zig-transitive-dedup" $ \tmp -> do
          actonExe <- canonicalizePath "../../dist/bin/acton"
          let rootProj = tmp </> "root"
              depAProj = rootProj </> "deps" </> "dep_a"
              depBProj = rootProj </> "deps" </> "dep_b"
              depCProj = rootProj </> "deps" </> "dep_c"
              zigCommonProj = rootProj </> "deps" </> "zig_common"
              zigOtherProj = rootProj </> "deps" </> "zig_other"
              mkFp name = Fingerprint.formatFingerprint
                (Fingerprint.updateFingerprintPrefix
                  (Fingerprint.fingerprintPrefixForName name) 1)
              writeWrapper proj name zigPath moduleName = do
                createDirectoryIfMissing True (proj </> "src")
                writeFile (proj </> "Build.act") $ unlines
                  [ "name = " ++ show name
                  , "fingerprint = " ++ mkFp name
                  , "dependencies = {}"
                  , "zig_dependencies = {"
                  , "    \"shared\": (path=" ++ show zigPath ++ ", artifacts=[\"shared\"])"
                  , "}"
                  ]
                writeFile (proj </> "src" </> (moduleName ++ ".act")) $ unlines
                  [ "def ready() -> bool:"
                  , "    return True"
                  ]
              writeZigPkg proj name = do
                createDirectoryIfMissing True (proj </> "src")
                writeFile (proj </> "build.zig") $ unlines
                  [ "const std = @import(\"std\");"
                  , ""
                  , "pub fn build(b: *std.Build) void {"
                  , "    const target = b.standardTargetOptions(.{});"
                  , "    const optimize = b.standardOptimizeOption(.{});"
                  , "    const lib = b.addLibrary(.{"
                  , "        .name = \"shared\","
                  , "        .linkage = .static,"
                  , "        .root_module = b.createModule(.{"
                  , "            .root_source_file = b.path(\"src/root.zig\"),"
                  , "            .target = target,"
                  , "            .optimize = optimize,"
                  , "        }),"
                  , "    });"
                  , "    b.installArtifact(lib);"
                  , "}"
                  ]
                writeFile (proj </> "build.zig.zon") $ unlines
                  [ ".{"
                  , "    .name = ." ++ name ++ ","
                  , "    .version = \"0.0.0\","
                  , "    .fingerprint = " ++ mkFp name ++ ","
                  , "    .minimum_zig_version = \"0.17.0\","
                  , "    .dependencies = .{},"
                  , "    .paths = .{\"\"},"
                  , "}"
                  ]
                writeFile (proj </> "src" </> "root.zig") $ unlines
                  [ "pub export fn shared_test() void {}"
                  ]
          createDirectoryIfMissing True (rootProj </> "src")
          writeFile (rootProj </> "Build.act") $ unlines
            [ "name = \"root_proj\""
            , "fingerprint = " ++ mkFp "root_proj"
            , "dependencies = {"
            , "    \"dep_a\": (path=\"deps/dep_a\"),"
            , "    \"dep_b\": (path=\"deps/dep_b\"),"
            , "    \"dep_c\": (path=\"deps/dep_c\")"
            , "}"
            , "zig_dependencies = {}"
            ]
          writeFile (rootProj </> "src" </> "main.act") $ unlines
            [ "import dep_a"
            , "import dep_b"
            , "import dep_c"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        if dep_a.ready() and dep_b.ready() and dep_c.ready():"
            , "            env.exit(0)"
            , "        else:"
            , "            env.exit(1)"
            ]
          writeWrapper depAProj "dep_a" "../zig_common" "lib"
          writeWrapper depBProj "dep_b" "../zig_common" "lib"
          writeWrapper depCProj "dep_c" "../zig_other" "lib"
          writeZigPkg zigCommonProj "zig_common"
          writeZigPkg zigOtherProj "zig_other"
          (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe ["build"]){ cwd = Just rootProj } ""
          let output = cmdOut ++ cmdErr
          assertEqual ("acton should build with colliding transitive zig dep names\n" ++ output) ExitSuccess returnCode
          assertBool ("acton should not report the old dependency option collision\n" ++ output)
            (not ("invalid option: -Dacton_modules" `isInfixOf` output))
          rootZon <- readFile (rootProj </> "out/zig/build.zig.zon")
          rootBuildZig <- readFile (rootProj </> "out/zig/build.zig")
          assertBool "root build.zig.zon should include the first local zig dep name"
            ("        .acton_zig_shared = .{" `isInfixOf` rootZon)
          assertBool "root build.zig.zon should include the second colliding zig dep name"
            ("        .acton_zig_shared_2 = .{" `isInfixOf` rootZon)
          assertBool "root build.zig.zon should not emit a third deduped copy"
            (not ("        .acton_zig_shared_3 = .{" `isInfixOf` rootZon))
          assertBool "root build.zig should bind the deduped zig dep once"
            ("const dep_shared = b.dependency(\"acton_zig_shared\"" `isInfixOf` rootBuildZig)
          assertBool "root build.zig should bind the colliding zig dep separately"
            ("const dep_shared_2 = b.dependency(\"acton_zig_shared_2\"" `isInfixOf` rootBuildZig)
  , testCase "dep override path must be an Acton project root" $ do
        withSystemTempDirectory "acton-invalid-dep-override" $ \proj -> do
          let srcDir = proj </> "src"
              buildAct = proj </> "Build.act"
              mainAct = srcDir </> "main.act"
          createDirectoryIfMissing True srcDir
          createDirectoryIfMissing True (proj </> "deps")
          writeFile buildAct $ unlines
            [ "name = \"invalid_dep_override\""
            , "fingerprint = 0xb33bef4512345678"
            , ""
            , "dependencies = {"
            , "  \"dep_a\": (path=\"deps/dep_a_missing\")"
            , "}"
            ]
          writeFile mainAct $ unlines
            [ "actor main(env):"
            , "    action def __startup__():"
            , "        print(\"hello\")"
            , "        env.exit(0)"
            ]
          actonExe <- canonicalizePath "../../dist/bin/acton"
          (returnCode, _cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe ["build", "--dep", "dep_a=deps"]){ cwd = Just proj } ""
          assertEqual "acton should fail for invalid --dep path" (ExitFailure 1) returnCode
          assertBool "error should mention bad dependency path" ("Dependency dep_a path is not an Acton project root" `isInfixOf` cmdErr)
          assertBool "error should mention required project files" ("Build.act" `isInfixOf` cmdErr)
          assertBool "error should mention src requirement" ("src/" `isInfixOf` cmdErr)

  -- Verify pruning keeps binaries for modules that still have roots across build / test runs.
  , testCase "executable pruning" $ do
        let proj = "test/project/prune_executables"
        cleanOut proj
        -- Build once, then run tests: binaries should stay and both build/test
        -- root .c stubs should coexist.
        testBuild "" ExitSuccess False proj
        let binFoo = proj </> "out/bin/foo"
            binBar = proj </> "out/bin/bar"
            testRoot = proj </> "out/types/tests/simple.test_root.c"
            buildRoot = proj </> "out/types/foo.root.c"
        assertBool "foo binary should exist after build" =<< doesFileExist binFoo
        assertBool "bar binary should exist after build" =<< doesFileExist binBar
        runActon "test" ExitSuccess False proj
        assertBool "foo binary should exist after acton test" =<< doesFileExist binFoo
        assertBool "bar binary should exist after acton test" =<< doesFileExist binBar
        assertBool "build root.c should exist after acton test" =<< doesFileExist buildRoot
        assertBool "test_root.c should exist after acton test"  =<< doesFileExist testRoot

  -- Partial single-file rebuild must not prune other modules' outputs.
  , testCase "partial build leaves unrelated outputs" $ do
        let proj = "test/project/prune_partials"
            srcDir = proj </> "src"
            fooAct = srcDir </> "foo.act"
            barAct = srcDir </> "bar.act"
            fooContent = "actor main(env):\n    action def __startup__():\n        print(\"foo\")\n        env.exit(0)\n"
            barContent = "actor main(env):\n    action def __startup__():\n        print(\"bar\")\n        env.exit(0)\n"
            barC    = proj </> "out/types/prune_partials/bar.c"
            barH    = proj </> "out/types/prune_partials/bar.h"
            barTydb = proj </> "out/types/prune_partials/bar.tydb"
        createDirectoryIfMissing True srcDir
        writeFile fooAct fooContent
        writeFile barAct barContent
        cleanOut proj
        -- Full build first to create bar artifacts.
        testBuild "" ExitSuccess False proj
        acton <- canonicalizePath "../../dist/bin/acton"
        -- Single-file build of foo must not prune outputs from other moduels
        -- since we don't have full visibility, so bar should remain
        writeFile fooAct (fooContent ++ "\n# rebuild foo\n")
        (returnCode, _, _) <- readCreateProcessWithExitCode (proc acton ["--skip-build", "src/foo.act"]){ cwd = Just proj } ""
        writeFile fooAct fooContent
        assertEqual "acton single-file build should succeed" ExitSuccess returnCode
        mapM_ (\p -> doesFileExist p >>= assertBool (p ++ " should exist")) [barC, barH]
        doesDirectoryExist barTydb >>= assertBool (barTydb ++ " should exist")

  , testCase "--tydb copies nested module interface next to source" $ do
        withSystemTempDirectory "acton-tydb-nested" $ \proj -> do
          let srcDir = proj </> "src" </> "pkg"
              nestedAct = srcDir </> "nested.act"
              nestedTydb = srcDir </> "nested.tydb"
              flatTydb = proj </> "src" </> "pkg.nested.tydb"
          createDirectoryIfMissing True srcDir
          writeFile (proj </> "Build.act") "name = \"ty_nested\"\nfingerprint = 0x36cff6d86d8575b6\n"
          writeFile nestedAct "actor main(env):\n    action def __startup__():\n        env.exit(0)\n"
          acton <- canonicalizePath "../../dist/bin/acton"
          (returnCode, cmdOut, cmdErr) <-
            readCreateProcessWithExitCode (proc acton ["--skip-build", "--tydb", "src/pkg/nested.act"]){ cwd = Just proj } ""
          assertEqual ("acton --tydb should succeed\nSTDOUT:\n" ++ cmdOut ++ "\nSTDERR:\n" ++ cmdErr) ExitSuccess returnCode
          doesDirectoryExist nestedTydb >>= assertBool (nestedTydb ++ " should exist")
          doesDirectoryExist flatTydb >>= assertBool (flatTydb ++ " should not exist") . not

  -- Full rebuild should prune roots / bins when the source module is removed.
  , testCase "full build prunes stale roots and bins" $ do
        let proj = "test/project/prune_roots"
            barAct = proj </> "src/bar.act"
            barContent = "#\n# removed in test to trigger pruning\n\nactor main(env):\n    action def __startup__():\n        print(\"bar\")\n        env.exit(0)\n"
            barRoot = proj </> "out/types/bar.root.c"
            barBin  = proj </> "out/bin/bar"
        -- Start from a clean slate and write bar.act to ensure it exists
        cleanOut proj
        writeFile barAct barContent
        -- Initial build should emit bar root & bin.
        testBuild "" ExitSuccess False proj
        assertBool "bar root stub should exist after initial build" =<< doesFileExist barRoot
        assertBool "bar binary should exist after initial build" =<< doesFileExist barBin
        -- Delete source; full build should prune root/bin.
        removeFile barAct `catch` (\(_ :: IOException) -> return ())
        testBuild "" ExitSuccess False proj
        assertBool "bar root stub should be removed after source deletion" . not =<< doesFileExist barRoot
        assertBool "bar binary should be removed after source deletion" . not =<< doesFileExist barBin
  ]

mallocBuildOptionTests = testGroup "C allocator build option"
  [ testCase "executables and shared libraries use the selected heap" $
      withSystemTempDirectory "acton-malloc-option" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        environment <- getEnvironment
        createDirectoryIfMissing True (proj </> "src")
        forM_ ["main.act", "main.ext.c", "shared.act", "shared.ext.c"] $ \file ->
          copyFile ("test/project/malloc_option/src" </> file) (proj </> "src" </> file)
        let fingerprint = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName "malloc_option") 1)
            writeOptions option = writeFile (proj </> "Build.act") $ unlines $
              [ "name = \"malloc_option\""
              , "fingerprint = " ++ fingerprint
              , "libraries = {\"shared\": (modules=[\"shared\"], linkage=\"dynamic\")}"
              ] ++ ["build_options = {\"malloc\": " ++ show value ++ "}" | value <- maybeToList option]
            runEnv option = ("ACTON_TEST_MIMALLOC", if option == Just "mimalloc" then "1" else "0")
                          : filter ((/= "ACTON_TEST_MIMALLOC") . fst) environment
            run option exe args = readCreateProcessWithExitCode
              (proc exe args) { cwd = Just proj, env = Just (runEnv option) } ""
            expectSuccess label (code, out, err) =
              assertEqual (label ++ "\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err) ExitSuccess code
        -- Retain all generated outputs while changing allocator and build mode.
        forM_ [(Just "libc", []), (Just "mimalloc", []),
               (Just "mimalloc", ["--fast"]), (Nothing, ["--fast"])] $ \(option, flags) -> do
          writeOptions option
          expectSuccess "build selected allocator" =<< run option acton (["build", "--color", "never"] ++ flags)
          expectSuccess "application allocator ownership" =<< run option (proj </> "out/bin/main") ["--rts-wthreads", "2"]
          expectSuccess "test executable allocator ownership" =<< run option acton (["test", "--no-cache", "--color", "never"] ++ flags)
        writeOptions (Just "unknown")
        (code, out, err) <- run Nothing acton ["build", "--color", "never"]
        assertBool ("invalid allocator should fail\n" ++ out ++ err) (code /= ExitSuccess)
        assertBool ("diagnostic should identify malloc\n" ++ out ++ err) ("malloc" `isInfixOf` (out ++ err))
        writeOptions (Just "mimalloc")
        (targetCode, targetOut, targetErr) <- run Nothing acton
          ["build", "--color", "never", "--target", "x86_64-windows-gnu", "--no-threads"]
        assertBool ("unsupported target should fail\n" ++ targetOut ++ targetErr) (targetCode /= ExitSuccess)
        assertBool ("diagnostic should identify supported targets\n" ++ targetOut ++ targetErr)
          ("malloc=mimalloc requires a Linux or macOS target" `isInfixOf` (targetOut ++ targetErr))
  | System.Info.os `elem` ["linux", "darwin"]
  ]

gcBuildOptionTests = testGroup "GC metadata build options"
  [ testCase "collector variants preserve live graphs and shared projects" $
      withSystemTempDirectory "acton-gc-build-options" $ \tmp -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        environment <- getEnvironment
        let app = tmp </> "app"
            other = tmp </> "other"
            bridge = tmp </> "bridge"
            shared = tmp </> "shared"
            runEnv = ("GC_MARKERS", "2") : filter (not . isPrefixOf "GC_" . fst) environment
            gcOptions bits perObject =
              [("gc_use_mark_bits", if bits then "true" else "false")
              ,("gc_mark_bit_per_object", if perObject then "true" else "false")]
            writeProject :: FilePath -> String -> [(String, FilePath)] -> [(String, String)] -> IO ()
            writeProject dir name deps options = do
              createDirectoryIfMissing True (dir </> "src")
              let fp = Fingerprint.formatFingerprint
                    (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName name) 1)
              writeFile (dir </> "Build.act") $ unlines $
                [ "name = " ++ show name
                , "fingerprint = " ++ fp
                , "dependencies = {" ++ intercalate ", "
                    [show n ++ ": (path=" ++ show p ++ ")" | (n, p) <- deps] ++ "}"
                ] ++ ["build_options = {" ++ intercalate ", "
                       [show k ++ ": " ++ show v | (k, v) <- options] ++ "}" | not (null options)]
            writeApp dir name = writeProject dir name [("bridge", "../bridge")]
            build dir flags = readCreateProcessWithExitCode
              (proc acton (["build", "--color", "never"] ++ flags))
                { cwd = Just dir, env = Just runEnv } ""
            expectSuccess label (code, out, err) =
              assertEqual (label ++ "\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err) ExitSuccess code
            runApp dir = do
              result@(_, out, _) <- readCreateProcessWithExitCode
                (proc (dir </> "out/bin/main") ["--rts-wthreads", "2"])
                  { cwd = Just dir, env = Just runEnv } ""
              expectSuccess "retained graph should survive collection" result
              assertEqual "every retained record should be verified" "{\"count\":1024}\n" out
        -- Every root choice conflicts with at least one dependency's settings.
        writeProject shared "shared" [] (gcOptions True True)
        writeFile (shared </> "src/lib.act") $ unlines
          [ "class Record(object):"
          , "    key: int"
          , "    leaves: list[str]"
          , "    def __init__(self, key: int):"
          , "        self.key = key"
          , "        text = str(key)"
          , "        self.leaves = [\"name-\" + text, \"status-\" + text, \"release-\" + text, \"address-\" + text]"
          , ""
          , "def make(count: int) -> list[Record]:"
          , "    return [Record(i) for i in range(count)]"
          , ""
          , "def churn() -> int:"
          , "    total = 0"
          , "    for _ in range(64):"
          , "        garbage = make(128)"
          , "        total += garbage[-1].key"
          , "    return total"
          , ""
          , "def verify(records: list[Record]) -> int:"
          , "    for key, record in enumerate(records):"
          , "        assert record.key == key"
          , "        text = str(key)"
          , "        assert record.leaves == [\"name-\" + text, \"status-\" + text, \"release-\" + text, \"address-\" + text]"
          , "    return len(records)"
          ]
        writeProject bridge "bridge" [("shared", "../shared")] (gcOptions False False)
        writeFile (bridge </> "src/lib.act") $ unlines
          [ "import shared"
          , ""
          , "def make() -> list[shared.Record]:"
          , "    return shared.make(1024)"
          , ""
          , "def churn() -> int:"
          , "    return shared.churn()"
          , ""
          , "def verify(records: list[shared.Record]) -> int:"
          , "    return shared.verify(records)"
          ]
        forM_ [(app, "gc_app"), (other, "gc_other")] $ \(dir, name) -> do
          writeApp dir name (gcOptions False False)
          writeFile (dir </> "src/main.act") $ unlines
            [ "import bridge"
            , "import std.json"
            , ""
            , "actor main(env):"
            , "    action def __startup__():"
            , "        records = bridge.make()"
            , "        large = \"x\" * 16384"
            , "        env.rts.gc()"
            , "        assert bridge.churn() == 8128"
            , "        env.rts.gc()"
            , "        assert large == \"x\" * 16384"
            , "        print(std.json.encode({\"count\": bridge.verify(records)}))"
            , "        env.exit(0)"
            ]
        let sharedFiles = [dir </> file | dir <- [bridge, shared], file <- ["Build.act", "src/lib.act"]]
        originalShared <- mapM BS.readFile sharedFiles
        let checkShared = mapM BS.readFile sharedFiles >>=
              assertEqual "root options must not rewrite shared dependency sources" originalShared
        -- Deliberately retain all generated outputs between configurations.
        forM_ [(False, False), (True, False), (False, True), (True, True)] $ \(bits, perObject) -> do
          writeApp app "gc_app" (gcOptions bits perObject)
          expectSuccess ("build collector " ++ show (bits, perObject)) =<< build app []
          runApp app
          checkShared
        originalApp <- BS.readFile (app </> "out/bin/main")
        expectSuccess "second app sharing dependencies" =<< build other []
        runApp other
        BS.readFile (app </> "out/bin/main") >>=
          assertEqual "building another root must not replace the first executable" originalApp
        runApp app
        expectSuccess "rebuild the first root after shared dependency reuse" =<< build app []
        runApp app
        writeApp app "gc_app" []
        expectSuccess "omitting options restores the default collector" =<< build app []
        runApp app
        writeApp app "gc_app" (gcOptions True True)
        expectSuccess "database linkage uses the same collector configuration" =<< build app ["--db"]
        -- Database executables require a server; compilation covers their linkage.
        forM_ [("gc_use_mark_bits", "invalid"), ("gc_mark_bit_per_object", "invalid"),
               ("gc_unknown_option", "true")] $ \option@(key, _) -> do
          writeApp app "gc_app" [option]
          (code, out, err) <- build app []
          assertBool ("invalid option should fail: " ++ show option ++ "\n" ++ out ++ err) (code /= ExitSuccess)
          assertBool ("diagnostic should identify " ++ key ++ "\n" ++ out ++ err) (key `isInfixOf` (out ++ err))
        checkShared
  ]

gcThpBuildOptionTests = testGroup "GC transparent huge pages"
  [ testCase "heap growth and page reuse preserve the selected policy" $
      withSystemTempDirectory "acton-gc-thp" $ \proj -> do
        acton <- canonicalizePath "../../dist/bin/acton"
        environment <- getEnvironment
        createDirectoryIfMissing True (proj </> "src")
        forM_ ["main.act", "main.ext.c"] $ \file ->
          copyFile ("test/project/gc_thp/src" </> file) (proj </> "src" </> file)
        let runEnv = [("GC_MARKERS", "2"), ("GC_INITIAL_HEAP_SIZE", "1M")]
                  ++ filter (not . isPrefixOf "GC_" . fst) environment
            fingerprint = Fingerprint.formatFingerprint
              (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName "gc_thp") 1)
            writeOptions enabled = writeFile (proj </> "Build.act") $ unlines
              [ "name = \"gc_thp\""
              , "fingerprint = " ++ fingerprint
              , "build_options = {\"gc_disable_thp\": " ++ show enabled ++ "}"
              ]
            expectSuccess label (code, out, err) =
              assertEqual (label ++ "\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err) ExitSuccess code
        -- Reuse generated outputs to exercise rebuilding between both policies.
        forM_ ["false", "true", "false"] $ \enabled -> do
          writeOptions enabled
          expectSuccess "build selected THP policy" =<< readCreateProcessWithExitCode
            (proc acton ["build", "--color", "never"])
              { cwd = Just proj, env = Just runEnv } ""
          expectSuccess "GC mappings retain their policy" =<< readCreateProcessWithExitCode
            (proc (proj </> "out/bin/main") [enabled, "--rts-wthreads", "2"])
              { cwd = Just proj, env = Just runEnv } ""
  | System.Info.os == "linux"
  ]

gcTuningBuildOptionTests = testGroup "GC page-hash table build option" $
  [ testCase "root settings rebuild the collector and shared dependencies" $
      withFixture $ \acton app shared runEnv writeOptions -> do
        let build flags = readCreateProcessWithExitCode
              (proc acton (["build", "--color", "never"] ++ flags))
                { cwd = Just app, env = Just runEnv } ""
            run log2 generational = readCreateProcessWithExitCode
              (proc (app </> "out/bin/main")
                [show log2, if generational then "true" else "false",
                 "--rts-wthreads", "2"])
                { cwd = Just app,
                  env = Just ([("ACTON_GC_MODE", "generational") | generational] ++ runEnv) } ""
            assertRuns log2 generational = do
              result@(_, out, _) <- run log2 generational
              expectSuccess "GC configuration and retained objects" result
              assertEqual "application completes" "GC tuning OK\n" out
            sourceFiles = [shared </> "Build.act", shared </> "src/lib.act"]
        originalShared <- mapM BS.readFile sourceFiles
        -- Keep all generated output and dependency caches between selections.
        forM_ [([], 0), (options "23", 23)] $ \(selected, log2) -> do
          writeOptions selected
          expectSuccess "build selected collector" =<< build []
          -- Generational mode turns on the collector's manual dirty-bit mode
          forM_ [False, True] $ assertRuns log2
          mapM BS.readFile sourceFiles >>=
            assertEqual "root settings must not rewrite dependency sources" originalShared
        expectSuccess "database dependency uses the selected collector" =<< build ["--db"]
        -- No database server is needed: the DB build checks linkage, then the
        -- ordinary executable checks reuse of output after that build.
        expectSuccess "return to ordinary linkage without cleaning" =<< build []
        assertRuns 23 False
  , testCase "invalid values fail clearly" $
      withFixture $ \acton app _ runEnv writeOptions -> do
        forM_ ["invalid", "-1", "31"] $ \value -> do
          writeOptions (options value)
          (code, out, err) <- readCreateProcessWithExitCode
            (proc acton ["build", "--color", "never"])
              { cwd = Just app, env = Just runEnv } ""
          assertBool ("invalid configuration should fail: " ++ value ++ "\n" ++ out ++ err)
            (code /= ExitSuccess)
          assertBool ("diagnostic should name gc_page_hash_table_log2\n" ++ out ++ err)
            ("gc_page_hash_table_log2" `isInfixOf` (out ++ err))
  ]
  where
    options log2 = [("gc_page_hash_table_log2", log2)]
    expectSuccess label (code, out, err) =
      assertEqual (label ++ "\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err) ExitSuccess code
    withFixture action = withSystemTempDirectory "acton-gc-tuning" $ \tmp -> do
      acton <- canonicalizePath "../../dist/bin/acton"
      environment <- getEnvironment
      let app = tmp </> "app"
          shared = tmp </> "shared"
          runEnv = [("GC_MARKERS", "2"), ("GC_FREE_SPACE_DIVISOR", "5"),
                    ("GC_FULL_FREQUENCY", "7")]
                ++ withoutGcVariables environment
          fingerprint name = Fingerprint.formatFingerprint
            (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName name) 1)
          writeProject dir name deps selected = writeFile (dir </> "Build.act") $ unlines
            [ "name = " ++ show name
            , "fingerprint = " ++ fingerprint name
            , "dependencies = {" ++ deps ++ "}"
            , "build_options = {" ++ intercalate ", "
                [show key ++ ": " ++ show value | (key, value) <- selected] ++ "}"
            ]
          writeOptions = writeProject app "gc_tuning" "\"shared\": (path=\"../shared\")"
      forM_ [app, shared] $ \dir -> createDirectoryIfMissing True (dir </> "src")
      forM_ ["main.act", "main.ext.c"] $ \file ->
        copyFile ("test/project/gc_tuning/src" </> file) (app </> "src" </> file)
      copyFile "test/project/gc_tuning/src/shared.act" (shared </> "src/lib.act")
      -- Dependency declarations deliberately conflict with root defaults.
      writeProject shared "shared" "" (options "22")
      action acton app shared runEnv writeOptions

gcHeapGrowthBuildOptionTests = testGroup "GC heap growth"
  [ testCase "build setting is the default and the environment overrides it" $
      withFixture $ \acton proj runEnv writeOptions -> do
        let build = readCreateProcessWithExitCode
              (proc acton ["build", "--color", "never"])
                { cwd = Just proj, env = Just runEnv } ""
            run expected extraEnv = readCreateProcessWithExitCode
              (proc (proj </> "out/bin/main") [show expected, "--rts-wthreads", "2"])
                { cwd = Just proj, env = Just (extraEnv ++ runEnv) } ""
            assertRuns expected extraEnv = do
              result@(_, out, _) <- run (expected :: Int) extraEnv
              expectSuccess "heap growth divisor and retained objects" result
              assertEqual "application completes" "GC heap growth OK\n" out
        -- Reuse generated outputs to exercise rebuilding between settings.
        forM_ [([], 4), ([("gc_heap_growth_divisor", "16")], 16),
               ([("gc_heap_growth_divisor", "0")], 0)] $ \(selected, expected) -> do
          writeOptions selected
          expectSuccess "build selected heap growth" =<< build
          assertRuns expected []
        writeOptions [("gc_heap_growth_divisor", "16")]
        expectSuccess "build scaled heap growth" =<< build
        assertRuns 4 [("GC_HEAP_GROWTH_DIVISOR", "4")]
        assertRuns 0 [("GC_HEAP_GROWTH_DIVISOR", "0")]
  , testCase "invalid values fail clearly" $
      withFixture $ \acton proj runEnv writeOptions ->
        forM_ ["invalid", "-1", "1.5"] $ \value -> do
          writeOptions [("gc_heap_growth_divisor", value)]
          (code, out, err) <- readCreateProcessWithExitCode
            (proc acton ["build", "--color", "never"])
              { cwd = Just proj, env = Just runEnv } ""
          assertBool ("invalid value should fail: " ++ value ++ "\n" ++ out ++ err)
            (code /= ExitSuccess)
          assertBool ("diagnostic should name gc_heap_growth_divisor\n" ++ out ++ err)
            ("gc_heap_growth_divisor" `isInfixOf` (out ++ err))
  ]
  where
    expectSuccess label (code, out, err) =
      assertEqual (label ++ "\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err) ExitSuccess code
    withFixture action = withSystemTempDirectory "acton-gc-growth" $ \proj -> do
      acton <- canonicalizePath "../../dist/bin/acton"
      environment <- getEnvironment
      createDirectoryIfMissing True (proj </> "src")
      copyFile "test/project/gc_growth/src/main.act" (proj </> "src/main.act")
      let runEnv = [("GC_MARKERS", "2")]
                ++ filter (not . isPrefixOf "GC_" . fst) environment
          fingerprint = Fingerprint.formatFingerprint
            (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName "gc_growth") 1)
          writeOptions selected = writeFile (proj </> "Build.act") $ unlines
            [ "name = \"gc_growth\""
            , "fingerprint = " ++ fingerprint
            , "build_options = {" ++ intercalate ", "
                [show key ++ ": " ++ show value | (key, value) <- selected] ++ "}"
            ]
      action acton proj runEnv writeOptions

-- The GC tests choose the collector variables and the GC mode of each run
withoutGcVariables :: [(String, String)] -> [(String, String)]
withoutGcVariables = filter (\(name, _) -> not ("GC_" `isPrefixOf` name || "ACTON_GC_" `isPrefixOf` name))

gcCollectorOptionTests = testGroup "GC collector options"
  [ testCase "settings reach the collector and allocation still works" $
      withFixture $ \acton proj runEnv writeOptions -> do
        let build flags = readCreateProcessWithExitCode
              (proc acton (["build", "--color", "never"] ++ flags))
                { cwd = Just proj, env = Just runEnv } ""
            assertReports label expected extraEnv = do
              result@(_, out, _) <- readCreateProcessWithExitCode
                (proc (proj </> "out/bin/main") ["--rts-wthreads", "4"])
                  { cwd = Just proj, env = Just (extraEnv ++ runEnv) } ""
              expectSuccess label result
              forM_ expected $ \(key, value) ->
                assertBool (label ++ ": expected " ++ key ++ "=" ++ value
                            ++ " in the output\n" ++ out)
                  ((key ++ "=" ++ value) `elem` lines out)
              assertBool (label ++ ": application completes\n" ++ out)
                ("GC options OK" `elem` lines out)
        -- Reuse generated outputs to exercise rebuilding between settings.
        writeOptions []
        expectSuccess "build default collector" =<< build []
        assertReports "default collector" defaults []
        forM_ modes $ \(label, extraEnv, reports) ->
          assertReports label reports extraEnv
        -- The environment overrides the runtime policy of either build.
        assertReports "environment overrides" overridden overrides
        writeOptions tuned
        expectSuccess "build tuned collector" =<< build []
        assertReports "tuned collector" tunedReports []
        assertReports "environment overrides tuned settings"
          tunedOverridden tunedOverrides
        forM_ others $ \(selected, reports) -> do
          writeOptions selected
          expectSuccess ("build collector with " ++ show selected) =<< build []
          assertReports ("collector with " ++ show selected) reports []
        writeOptions tuned
        -- A database build also builds the collector for the backend, which
        -- must use the same settings.
        expectSuccess "database build of tuned collector" =<< build ["--db"]
        writeOptions []
        expectSuccess "return to the default collector" =<< build []
        assertReports "default collector again" defaults []
  , testCase "invalid values fail clearly" $
      withFixture $ \acton proj runEnv writeOptions ->
        forM_ invalid $ \(selected, flags, key) -> do
          writeOptions selected
          (code, out, err) <- readCreateProcessWithExitCode
            (proc acton (["build", "--color", "never"] ++ flags))
              { cwd = Just proj, env = Just runEnv } ""
          assertBool ("invalid setting should fail: " ++ show selected
                      ++ "\n" ++ out ++ err)
            (code /= ExitSuccess)
          assertBool ("diagnostic should contain " ++ key ++ "\n" ++ out ++ err)
            (key `isInfixOf` (out ++ err))
  ]
  where
    -- Reported gc_info fields for a build without settings.
    defaults = [("mode", "ordinary"), ("backend", "none"),
                ("pause_target_us", "None"),
                ("alloc_budget_percent", "250"), ("block_size", "16384"),
                ("heap_ceiling_percent", "75"), ("memory_limit_known", "True"),
                ("end_padding", "False"), ("small_object_size", "16"),
                ("thread_local_size_limit", "2048"),
                ("no_thread_local_warmup", "True"),
                ("thread_local_refill_blocks", "16"),
                ("realloc_no_free", "True"), ("realloc_frees_moved", "False"),
                ("mark_range_stealing", "True"), ("mark_bits", "True"),
                ("bytes_per_marker", "4194304"),
                ("initial_mark_stack_size",
                 if System.Info.os == "mingw32" then "1048576" else "4194304")]
    -- Build.act settings and the fields they should report.
    tuned = [("gc_alloc_budget_percent", "100"), ("gc_block_size", "4096"),
             ("gc_heap_ceiling_percent", "0"),
             ("gc_memory_limit", "1073741824"),
             ("gc_mark_range_stealing", "false"),
             ("gc_use_mark_bits", "false"),
             ("gc_bytes_per_marker", "0"),
             ("gc_initial_mark_stack_size", "65536"),
             ("gc_no_end_padding", "false"),
             ("gc_thread_local_size_limit", "2048"),
             ("gc_thread_local_refill_blocks", "1"),
             ("gc_realloc_no_free", "false"),
             ("gc_no_thread_local_warmup", "false")]
    tunedReports = [("alloc_budget_percent", "100"), ("block_size", "4096"),
                    ("heap_ceiling_percent", "0"),
                    ("memory_limit", "1073741824"),
                    ("end_padding", "True"), ("small_object_size", "32"),
                    ("thread_local_size_limit", "2048"),
                    ("no_thread_local_warmup", "False"),
                    ("thread_local_refill_blocks", "1"),
                    ("realloc_no_free", "False"),
                    ("realloc_frees_moved", "True"),
                    ("mark_range_stealing", "False"),
                    ("mark_bits", "False"),
                    ("bytes_per_marker", "0"),
                    ("initial_mark_stack_size", "65536")]
    -- The GC mode chosen when starting the program: generational mode marks
    -- in steps of 50 ms, or in one stop per collection; the write-barrier
    -- checker runs in generational mode with steps of 1 ms, and its exit
    -- status fails the run if it finds a store without a barrier.
    modes = [("generational mode", [("ACTON_GC_MODE", "generational")],
              [("mode", "generational"), ("backend", "manual"),
               ("pause_target_us", "50000")]),
             ("generational mode in one stop",
              [("ACTON_GC_MODE", "generational"), ("ACTON_GC_PAUSE_MS", "0")],
              [("mode", "generational"), ("backend", "manual"),
               ("pause_target_us", "None")]),
             ("write-barrier checker", [("ACTON_GC_CHECK", "1")],
              [("mode", "generational"), ("backend", "manual"),
               ("pause_target_us", "1000"), ("alloc_budget_percent", "20")])]
    -- With 0, the initial mark stack has the collector's default size: as
    -- many entries as a block has bytes.
    others = [([("gc_mode", "generational")],
               [("mode", "generational"), ("backend", "manual"),
                ("pause_target_us", "50000")]),
              ([("gc_block_size", "65536"),
                ("gc_initial_mark_stack_size", "0"),
                ("gc_thread_local_size_limit", "32768")],
               [("block_size", "65536"), ("initial_mark_stack_size", "65536"),
                ("thread_local_size_limit", "32768")]),
              -- The smallest limit. Objects of every larger size come from
              -- the global free lists, which the collector sets up on demand.
              -- The largest refill.
              ([("gc_thread_local_size_limit", "16"),
                ("gc_thread_local_refill_blocks", "32")],
               [("thread_local_size_limit", "16"),
                ("thread_local_refill_blocks", "32")]),
              -- With 0, the collector's own block size, and with blocks
              -- smaller than 16 KiB the collector's own limit.
              ([("gc_block_size", "0")],
               [("block_size", "4096"), ("thread_local_size_limit", "384")]),
              ([("gc_thread_local_size_limit", "0")],
               [("block_size", "16384"), ("thread_local_size_limit", "384")])]
    -- The environment turns the modes that are on by default off in the
    -- default build, and on in the tuned build, which turned them off.
    -- GC_MEMORY_LIMIT sets a limit in the default build and replaces the
    -- tuned build's limit. The limits of this test are below the memory of
    -- the machines that run it, so gc_info reports them as set.
    overrides = [("GC_ALLOC_BUDGET_PERCENT", "50"), ("GC_REALLOC_NO_FREE", "0"),
                 ("GC_NO_THREAD_LOCAL_WARMUP", "0"),
                 ("GC_BYTES_PER_MARKER", "0"), ("GC_TL_REFILL_MAX", "4"),
                 ("GC_HEAP_CEILING_PERCENT", "0"), ("GC_MEMORY_LIMIT", "512M")]
    overridden = [("alloc_budget_percent", "50"), ("realloc_no_free", "False"),
                  ("realloc_frees_moved", "True"),
                  ("no_thread_local_warmup", "False"),
                  ("bytes_per_marker", "0"),
                  ("thread_local_refill_blocks", "4"),
                  ("heap_ceiling_percent", "0"), ("memory_limit", "536870912")]
    tunedOverrides = [("GC_ALLOC_BUDGET_PERCENT", "50"),
                      ("GC_REALLOC_NO_FREE", "1"),
                      ("GC_NO_THREAD_LOCAL_WARMUP", "1"),
                      ("GC_BYTES_PER_MARKER", "1M"),
                      ("GC_TL_REFILL_MAX", "8"),
                      ("GC_HEAP_CEILING_PERCENT", "90"),
                      ("GC_MEMORY_LIMIT", "768M")]
    tunedOverridden = [("alloc_budget_percent", "50"),
                       ("realloc_no_free", "True"),
                       ("realloc_frees_moved", "False"),
                       ("no_thread_local_warmup", "True"),
                       ("bytes_per_marker", "1048576"),
                       ("thread_local_refill_blocks", "8"),
                       ("heap_ceiling_percent", "90"),
                       ("memory_limit", "805306368")]
    -- Invalid settings, build flags and the text the diagnostic should
    -- contain.
    invalid =
      [ ([(key, value)], [], key)
      | (key, value) <- [("gc_alloc_budget_percent", "-1"),
                        ("gc_alloc_budget_percent", "invalid"),
                        ("gc_bytes_per_marker", "-1"),
                        ("gc_bytes_per_marker", "invalid"),
                        ("gc_memory_limit", "-1"),
                        ("gc_memory_limit", "1G"),
                        ("gc_heap_ceiling_percent", "-1"),
                        ("gc_heap_ceiling_percent", "invalid"),
                        ("gc_block_size", "2048"),
                        ("gc_block_size", "12288"),
                        ("gc_block_size", "131072"),
                        ("gc_block_size", "invalid"),
                        ("gc_mark_range_stealing", "maybe"),
                        ("gc_mode", "incremental"),
                        ("gc_initial_mark_stack_size", "2048"),
                        ("gc_initial_mark_stack_size", "12288"),
                        ("gc_initial_mark_stack_size", "invalid"),
                        ("gc_no_end_padding", "maybe"),
                        ("gc_thread_local_size_limit", "100"),
                        ("gc_thread_local_size_limit", "16384"),
                        ("gc_thread_local_size_limit", "invalid"),
                        ("gc_thread_local_refill_blocks", "0"),
                        ("gc_thread_local_refill_blocks", "33"),
                        ("gc_thread_local_refill_blocks", "-1"),
                        ("gc_thread_local_refill_blocks", "invalid"),
                        ("gc_realloc_no_free", "maybe"),
                        ("gc_no_thread_local_warmup", "maybe")]
      ] ++
      [ ([("gc_mark_bit_per_object", "true"), ("gc_block_size", "65536")], [],
         "gc_block_size"),
        ([("gc_block_size", "4096"), ("gc_thread_local_size_limit", "4096")], [],
         "gc_thread_local_size_limit"),
        -- The collector keeps these values in size_t, 32 bits on this target.
        ([("gc_bytes_per_marker", "4294967296")],
         ["--target", "x86-linux-musl", "--cpu", "baseline"],
         "Invalid build option \"gc_bytes_per_marker\" in Build.act: must be at most 4294967295"),
        ([("gc_memory_limit", "4294967296")],
         ["--target", "x86-linux-musl", "--cpu", "baseline"],
         "Invalid build option \"gc_memory_limit\" in Build.act: must be at most 4294967295")
      ]
    expectSuccess label (code, out, err) =
      assertEqual (label ++ "\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err) ExitSuccess code
    withFixture action = withSystemTempDirectory "acton-gc-options" $ \proj -> do
      acton <- canonicalizePath "../../dist/bin/acton"
      environment <- getEnvironment
      createDirectoryIfMissing True (proj </> "src")
      forM_ ["main.act", "main.ext.c"] $ \file ->
        copyFile ("test/project/gc_options/src" </> file) (proj </> "src" </> file)
      let runEnv = [("GC_MARKERS", "2")] ++ withoutGcVariables environment
          fingerprint = Fingerprint.formatFingerprint
            (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName "gc_options") 1)
          writeOptions selected = writeFile (proj </> "Build.act") $ unlines
            [ "name = \"gc_options\""
            , "fingerprint = " ++ fingerprint
            , "build_options = {" ++ intercalate ", "
                [show key ++ ": " ++ show value | (key, value) <- selected] ++ "}"
            ]
      action acton proj runEnv writeOptions

maxWthreadsBuildOptionTests = testGroup "max_wthreads"
  [ testCase "the limit caps the worker threads" $
      withFixture $ \build run writeOptions -> do
        writeOptions "4"
        expectSuccess "build with max_wthreads 4" =<< build
        -- The RTS starts at least 4 worker threads, and the limit allows at
        -- most 4, so there are 4 whatever the number of CPUs
        result@(_, out, _) <- run []
        expectSuccess "automatic worker count" result
        assertEqual "worker threads and the sum of the replies" "4 5050\n" out
        expectSuccess "four worker threads" =<< run ["--rts-wthreads", "4"]
        (code, _, err) <- run ["--rts-wthreads", "5"]
        assertEqual ("five worker threads are refused\n" ++ err) (ExitFailure 1) code
        assertBool ("the error names the limit\n" ++ err)
          ("Maximum of 4 worker threads supported" `isInfixOf` err)
  , testCase "invalid values fail clearly" $
      withFixture $ \build _ writeOptions ->
        forM_ ["3", "65536", "invalid"] $ \value -> do
          writeOptions value
          (code, out, err) <- build
          assertBool ("invalid value should fail: " ++ value ++ "\n" ++ out ++ err)
            (code /= ExitSuccess)
          assertBool ("diagnostic should name max_wthreads\n" ++ out ++ err)
            ("max_wthreads" `isInfixOf` (out ++ err))
  ]
  where
    expectSuccess label (code, out, err) =
      assertEqual (label ++ "\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err) ExitSuccess code
    -- The application depends on a package whose code creates an actor, so
    -- the option must reach the dependency too
    withFixture action = withSystemTempDirectory "acton-max-wthreads" $ \tmp -> do
      acton <- canonicalizePath "../../dist/bin/acton"
      let app = tmp </> "app"
          shared = tmp </> "shared"
          fingerprint name = Fingerprint.formatFingerprint
            (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName name) 1)
          writeProject dir name rest = writeFile (dir </> "Build.act") $ unlines $
            [ "name = " ++ show name
            , "fingerprint = " ++ fingerprint name
            ] ++ rest
          writeOptions value = writeProject app "app"
            [ "dependencies = {\"shared\": (path=\"../shared\")}"
            , "build_options = {\"max_wthreads\": " ++ show value ++ "}"
            ]
          build = readCreateProcessWithExitCode
            (proc acton ["build", "--color", "never"]) { cwd = Just app } ""
          run args = readCreateProcessWithExitCode
            (proc (app </> "out/bin/main") args) { cwd = Just app } ""
      forM_ [app, shared] $ \dir -> createDirectoryIfMissing True (dir </> "src")
      copyFile "test/project/max_wthreads/src/main.act" (app </> "src/main.act")
      copyFile "test/project/max_wthreads/src/shared.act" (shared </> "src/lib.act")
      writeProject shared "shared" []
      action build run writeOptions

-- Errors that zig finds in a project: the build fails with zig's errors,
-- which name the cause, and does not report an internal compiler error.
zigBuildFailureTests = testGroup "zig build failures"
  [ testCase "a C error in an .ext.c file" $
      withProject "ext_c_error" $ \proj _ build -> do
        writeFile (proj </> "src/main.act") $ unlines
          [ "def answer() -> int:"
          , "    NotImplemented"
          , ""
          , "actor main(env):"
          , "    action def __startup__():"
          , "        print(answer())"
          , "        env.exit(0)"
          ]
        writeFile (proj </> "src/main.ext.c") $ unlines
          [ "void ext_c_errorQ_mainQ___ext_init__() {}"
          , ""
          , "int64_t ext_c_errorQ_mainQ_answer() {"
          , "    return 42"
          , "}"
          ]
        result@(code, out, err) <- build
        assertEqual (printed result) (ExitFailure 1) code
        assertBool ("expected the C error\n" ++ printed result)
          ("src/main.ext.c:4:14: error: expected ';' after return statement" `isInfixOf` out)
        assertEqual (printed result) "acton: Zig build failed with exit code 1\n" err
        assertNoIce result
  , testCase "build options that the build does not have" $
      withProject "unknown_option" $ \_ writeBuildAct build -> do
        writeBuildAct ["build_options = {\"gc_mod\": \"generational\", \"foo\": \"true\"}"]
        result@(code, out, err) <- build
        assertEqual (printed result) (ExitFailure 1) code
        assertEqual (printed result)
          (unlines [ "acton: Invalid build option \"foo\" in Build.act: there is no such option"
                   , "Invalid build option \"gc_mod\" in Build.act: there is no such option, did you mean \"gc_mode\"?"
                   ])
          err
        assertBool ("zig's list of options should not be shown\n" ++ printed result)
          (not ("available option" `isInfixOf` out))
  , testCase "build option values that the build does not take" $
      withProject "bad_option_values" $ \_ writeBuildAct build ->
        forM_ [ ("gc_use_mark_bits", "maybe", "must be true or false")
              , ("max_wthreads", "abc", "must be an integer from 0 to 65535")
              , ("max_wthreads", "70000", "must be an integer from 0 to 65535")
              , ("max_wthreads", "3", "must be at least 4")
              , ("malloc", "jemalloc", "must be libc or mimalloc")
              ] $ \(name, value, reason) -> do
          writeBuildAct ["build_options = {" ++ show name ++ ": " ++ show value ++ "}"]
          result@(code, _, err) <- build
          assertEqual (printed result) (ExitFailure 1) code
          assertEqual (printed result)
            ("acton: Invalid build option " ++ show name ++ " in Build.act: " ++ reason ++ "\n")
            err
  , testCase "a zig dependency in a directory that does not exist" $
      withProject "missing_zig_dep" $ \_ writeBuildAct build -> do
        writeBuildAct ["zig_dependencies = {\"cfoo\": (path=\"../nowhere\", artifacts=[\"cfoo\"])}"]
        result@(code, out, err) <- build
        assertEqual (printed result) (ExitFailure 1) code
        assertBool ("expected the directory to be named\n" ++ printed result)
          ("nowhere\": FileNotFound" `isInfixOf` out)
        assertEqual (printed result) "acton: Zig build failed with exit code 1\n" err
        assertNoIce result
  ]
  where
    printed (_, out, err) = "stdout:\n" ++ out ++ "\nstderr:\n" ++ err
    assertNoIce result@(_, out, err) =
      assertBool ("did not expect an internal compiler error\n" ++ printed result)
        (not ("internal compiler error" `isInfixOf` (out ++ err)))
    withProject name action = withSystemTempDirectory ("acton-" ++ name) $ \tmp -> do
      acton <- canonicalizePath "../../dist/bin/acton"
      let proj = tmp </> name
          fingerprint = Fingerprint.formatFingerprint
            (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName name) 1)
          writeBuildAct rest = writeFile (proj </> "Build.act") $ unlines $
            [ "name = " ++ show name
            , "fingerprint = " ++ fingerprint
            ] ++ rest
          build = readCreateProcessWithExitCode
            (proc acton ["build", "--color", "never"]) { cwd = Just proj } ""
      createDirectoryIfMissing True (proj </> "src")
      writeBuildAct []
      writeFile (proj </> "src/main.act") $ unlines
        [ "actor main(env):"
        , "    action def __startup__():"
        , "        env.exit(0)"
        ]
      action proj writeBuildAct build

dependencyDeclarationTests =
  testGroup "dependency declarations"
  [ testGroup "imports require direct declarations"
      [ testCase label $ withFixture $ \acton _ app _ _ -> do
          writeModule app "main" source
          expectFailure "undeclared import" "yang" =<< runBuild acton app
          writeProject app "app" [platformDep, ("yang", pathDep "../shared/yang")]
          expectSuccess "direct dependency import" =<< runBuild acton app
          expectSuccess "cached direct dependency import" =<< runBuild acton app
          writeProject app "app" [platformDep]
          expectFailure "cached undeclared import" "yang" =<< runBuild acton app
          writeProject app "app" [platformDep, ("yang", followsDep "platform.yang")]
          expectSuccess "following dependency import" =<< runBuild acton app
      | (label, source) <-
          [ ("bare", "import yang\n\ndef answer() -> int:\n    return yang.answer()\n")
          , ("dotted", "import yang.api\n\ndef answer() -> int:\n    return yang.api.answer()\n")
          , ("explicit lib", "import yang.lib\n\ndef answer() -> int:\n    return yang.lib.answer()\n")
          , ("from bare", "from yang import answer\n\ndef value() -> int:\n    return answer()\n")
          , ("from dotted", "from yang.api import answer\n\ndef value() -> int:\n    return answer()\n")
          , ("from all", "from yang.api import *\n\ndef value() -> int:\n    return answer()\n")
          ]
      ]

  , testGroup "cached dependency imports keep source spelling"
      [ testCase label $ withFixture $ \acton _ app _ _ -> do
          writeProject app "app" [platformDep, ("yang", followsDep "platform.yang")]
          writeModule app "main" "import yang\n\ndef answer() -> int:\n    return yang.answer()\n"
          expectSuccess "initial following dependency import" =<< runBuild acton app
          writeProject app "app" [platformDep]
          createDirectoryIfMissing True (takeDirectory (app </> "src" </> localModule <.> "act"))
          writeModule app localModule answerSource
          forM_ ["cached", "rebuilt"] $ \mode -> do
            when (mode == "rebuilt") $ removePathForcibly (app </> "out/types")
            result@(_, out, _) <- runBuildWith ["--verbose"] acton app
            if localImport
              then do
                expectSuccess (mode ++ " import of the replacement local module") result
                -- main's .tydb records that its import of yang named the
                -- dependency's yang.lib, and the project now has a module
                -- yang of its own.
                when (mode == "cached") $
                  assertBool ("main should say that an import now names another module\n" ++ out)
                    ("Stale main: imports that now name other modules: yang" `isInfixOf` out)
              else expectFailure (mode ++ " undeclared dependency import") "yang" result
      | (label, localModule, localImport) <-
          [ ("nested local lib is not a dependency declaration", "yang/lib", False)
          , ("local module replaces dependency", "yang", True)
          ]
      ]

  -- A project can have a module with the name of a package that it declares
  -- under another key.  Then the import of that package's lib module is
  -- written with its full name, since the bare name is the local module.
  , testGroup "full lib import next to a local module of the package name stays cached"
      [ testCase label $ withFixture $ \acton _ app _ _ -> do
          writeProject app "app" [("acton_yang", pathDep "../shared/yang")]
          forM_ modules (uncurry (writeModule app))
          expectSuccess "initial build" =<< runBuildWith ["--verbose"] acton app
          result@(_, out, err) <- runBuildWith ["--verbose"] acton app
          expectSuccess "build with no change" result
          assertBool ("a build with no change should find no module stale\n" ++ out ++ err)
            (not ("  Stale " `isInfixOf` (out ++ err)))
      | (label, modules) <-
          [ ("in the local module", [("yang", libImport)])
          , ("in another module", [("yang", answerSource), ("main", libImport)])
          ]
      ]

  -- What an import names can change while the source that has it stays the
  -- same.  The answer of the dependency returns int and a local one returns
  -- str, so the type that the importer expects tells which one its import
  -- names.
  , testGroup "an unchanged import follows what it names"
      [ testCase "a local module appears next to a full lib import" $ withFixture $ \acton _ app _ _ -> do
          writeProject app "app" [("acton_yang", pathDep "../shared/yang")]
          writeModule app "main" libImport
          expectSuccess "import of the dependency" =<< runBuild acton app
          writeModule app "yang" localAnswer
          result@(_, out, err) <- runBuildWith ["--verbose"] acton app
          expectSuccess "import of the dependency next to the local module" result
          assertBool ("the importer should stay cached\n" ++ out ++ err) (not ("  Stale main" `isInfixOf` (out ++ err)))

      , testCase "a dependency takes the name of a removed local module" $ withFixture $ \acton _ app _ _ -> do
          writeProject app "app" []
          writeModule app "yang" answerSource
          writeModule app "main" (answerUser "from yang import answer" "int")
          expectSuccess "import of the local module" =<< runBuild acton app
          removePathForcibly (app </> "src" </> "yang.act")
          writeProject app "app" [("yang", pathDep "../shared/yang")]
          expectSuccess "import of the dependency" =<< runBuild acton app

      , testCase "a dependency of another type takes the name of a removed local module" $ withFixture $ \acton _ app _ _ -> do
          writeProject app "app" []
          writeModule app "yang" localAnswer
          writeModule app "main" (answerUser "from yang import answer" "str")
          expectSuccess "import of the local module" =<< runBuild acton app
          removePathForcibly (app </> "src" </> "yang.act")
          writeProject app "app" [("yang", pathDep "../shared/yang")]
          expectFailure "import of the dependency" "return answer()" =<< runBuild acton app

      , testCase "a local module takes the name of a module of a dependency" $ withFixture $ \acton _ app _ _ -> do
          writeProject app "app" [("yang", pathDep "../shared/yang")]
          writeModule app "main" (answerUser "from yang.api import answer" "int")
          expectSuccess "import of the dependency" =<< runBuild acton app
          writeProject app "app" []
          createDirectoryIfMissing True (app </> "src" </> "yang")
          writeModule app "yang/api" localAnswer
          expectFailure "import of the local module" "return answer()" =<< runBuild acton app

      , testCase "a local module takes the name of a base module" $ withFixture $ \acton _ app _ _ -> do
          writeProject app "app" []
          writeModule app "main" (timeUser "int")
          expectSuccess "import of the base module" =<< runBuild acton app
          writeModule app "time" localTime
          expectFailure "import of the local module" "return time.monotonic_ns()" =<< runBuild acton app

      , testCase "a base module is named again when the local module of its name goes" $ withFixture $ \acton _ app _ _ -> do
          writeProject app "app" []
          writeModule app "time" localTime
          writeModule app "main" (timeUser "str")
          expectSuccess "import of the local module" =<< runBuild acton app
          removePathForcibly (app </> "src" </> "time.act")
          expectFailure "import of the base module" "return time.monotonic_ns()" =<< runBuild acton app

      , testCase "an import of a removed local module is reported at the import" $ withFixture $ \acton _ app _ _ -> do
          writeProject app "app" []
          writeModule app "util" answerSource
          writeModule app "main" (answerUser "from util import answer" "int")
          expectSuccess "import of the local module" =<< runBuild acton app
          removePathForcibly (app </> "src" </> "util.act")
          expectFailure "import of a module that is gone" "from util import answer" =<< runBuild acton app
      ]

  , testCase "root declarations do not authorize dependency imports" $ withFixture $ \acton _ app platform _ -> do
      writeProject app "app" [platformDep, ("yang", pathDep "../shared/yang")]
      writeProject platform "platform" []
      writeModule app "main" "import platform\n\ndef answer() -> int:\n    return platform.answer()\n"
      expectFailure "undeclared import in a dependency" "yang" =<< runBuild acton app

  , testCase "dependency APIs retain transitive types" $ withFixture $ \acton _ app platform yang -> do
      writeModule yang "api" $ unlines
        [ "class Box(object):"
        , "    value: int"
        , "    def __init__(self, value: int):"
        , "        self.value = value"
        ]
      writeModule platform "lib" $ unlines
        [ "import yang.api"
        , ""
        , "def create() -> yang.api.Box:"
        , "    return yang.api.Box(42)"
        ]
      writeModule app "main" $ unlines
        [ "import platform"
        , ""
        , "def answer() -> int:"
        , "    return platform.create().value"
        ]
      expectSuccess "transitive type in direct dependency API" =<< runBuild acton app
      expectSuccess "cached transitive type in direct dependency API" =<< runBuild acton app

  , testCase "dependency APIs retain transitive extensions" $ withFixture $ \acton _ app platform yang -> do
      writeModule yang "api" $ unlines
        [ "class Box(object):"
        , "    values: list[int]"
        , "    def __init__(self, values: list[int]):"
        , "        self.values = values"
        , ""
        , "extension Box (Iterable[int]):"
        , "    def __iter__(self) -> Iterator[int]:"
        , "        return self.values.__iter__()"
        ]
      writeModule platform "lib" $ unlines
        [ "import yang.api"
        , ""
        , "def create() -> yang.api.Box:"
        , "    return yang.api.Box([40, 2])"
        ]
      let mainSrc = unlines
            [ "import platform"
            , ""
            , "def answer() -> int:"
            , "    total = 0"
            , "    for v in platform.create():"
            , "        total += v"
            , "    return total"
            ]
      writeModule app "main" mainSrc
      expectSuccess "transitive extension in direct dependency API" =<< runBuild acton app
      writeModule app "main" (mainSrc ++ "# edited\n")
      expectSuccess "cached transitive extension in direct dependency API" =<< runBuild acton app

  , testCase "follows chains preserve dependency path ownership" $ withFixture $ \acton tmp app platform _ -> do
      let adapter = tmp </> "deps" </> "adapter"
      writeProject adapter "adapter" [("yang", pathDep "../../shared/yang")]
      writeModule adapter "lib" answerSource
      writeProject platform "platform"
        [("adapter", pathDep "../adapter"), ("yang", followsDep "adapter.yang")]
      writeModule app "main" "import yang.api\n\ndef answer() -> int:\n    return yang.api.answer()\n"
      forM_ ["platform.yang", "platform.adapter.yang"] $ \ref -> do
        writeProject app "app" [platformDep, ("yang", followsDep ref)]
        expectSuccess ("following " ++ ref) =<< runBuild acton app

  , testCase "follows leaves sibling version selection unchanged" $ withFixture $ \acton tmp app platform yang -> do
      let first = tmp </> "first" </> "yang"
          sibling = tmp </> "a"
          concreteDeps = [("a", pathDep "../a"), platformDep]
      writeProject first "yang" []
      writeModule first "lib" answerSource
      writeModule first "api" (answerSource ++ "\ndef first_only() -> int:\n    return 1\n")
      writeProject sibling "a" [("yang", pathDep "../first/yang")]
      writeModule sibling "lib" "import yang.api\n\ndef answer() -> int:\n    return yang.api.answer()\n"
      writeProject app "app" concreteDeps
      writeModule app "main" "import platform\n\ndef answer() -> int:\n    return platform.answer()\n"
      expectSuccess "concrete graph with conflicting sibling versions" =<< runBuild acton app
      doesDirectoryExist (first </> "out/types/yang/api.tydb")
        >>= assertBool "the first concrete yang version should be selected"
      doesDirectoryExist (yang </> "out/types/yang/api.tydb")
        >>= assertBool "the later concrete yang version should be deduplicated" . not
      writeProject app "app" (concreteDeps ++ [("yang", followsDep "platform.yang")])
      writeModule app "main" "import yang.api\n\ndef answer() -> int:\n    return yang.api.first_only()\n"
      result@(_, out, err) <- runBuild acton app
      expectSuccess "follows binds the already selected sibling version" result
      assertBool "follows should not introduce a root pin"
        (not ("dependency 'yang'" `isInfixOf` (out ++ err)
              && "overridden by root pin" `isInfixOf` (out ++ err)))
      writeModule app "main" $ unlines
        [ "import platform"
        , "import yang.api"
        , ""
        , "actor main(env):"
        , "    action def __startup__():"
        , "        print(platform.answer() + yang.api.first_only())"
        , "        env.exit(0)"
        ]
      expectSuccess "full build with the selected following dependency" =<<
        readCreateProcessWithExitCode (proc acton ["build", "--color", "never"]){ cwd = Just app } ""
      forM_ [app, platform] $ \dir -> do
        zon <- readFile (dir </> "out/zig/build.zig.zon")
        assertBool (dir ++ " should use the selected yang path")
          (any (`isInfixOf` zon) ["first/yang", "first\\\\yang"])
        assertBool (dir ++ " should not use the discarded yang path")
          (not (any (`isInfixOf` zon) ["shared/yang", "shared\\\\yang"]))
      runResult@(_, runOut, _) <- readCreateProcessWithExitCode (proc (app </> "out/bin/main") []) ""
      expectSuccess "following dependency binary" runResult
      assertEqual "both imports should use the selected yang implementation" "43\n" runOut

  , testCase "concrete root pins propagate through follows" $ withFixture $ \acton tmp app _ _ -> do
      let pinned = tmp </> "pinned" </> "yang"
          consumer = tmp </> "consumer"
      writeProject pinned "yang" []
      writeModule pinned "api" (answerSource ++ "\ndef pinned_only() -> int:\n    return 1\n")
      writeProject consumer "consumer" [platformDep, ("yang", followsDep "platform.yang")]
      writeModule consumer "lib" "import yang.api\n\ndef answer() -> int:\n    return yang.api.pinned_only()\n"
      writeProject app "app"
        [("consumer", pathDep "../consumer"), ("yang", pathDep "../pinned/yang")]
      writeModule app "main" "import consumer\n\ndef answer() -> int:\n    return consumer.answer()\n"
      expectSuccess "root pin selected through a downstream follows" =<< runBuild acton app

  , testGroup "invalid follows references"
      [ testCase ref $ withFixture $ \acton _ app _ _ -> do
          writeProject app "app" [platformDep, ("yang", followsDep ref)]
          writeModule app "main" answerSource
          result@(_, out, err) <- runBuild acton app
          expectFailure "missing follows target" ref result
          assertBool "diagnostic should identify follows" ("follows" `isInfixOf` map toLower (out ++ err))
      | ref <- ["missing.yang", "platform.missing", "platform.yang.missing"]
      ]

  , testCase "follows cycles fail with a diagnostic" $ withFixture $ \acton _ app platform _ -> do
      writeProject app "app" [platformDep, ("yang", followsDep "platform.yang")]
      writeProject platform "platform" [("app", pathDep "../../app"), ("yang", followsDep "app.yang")]
      writeModule app "main" answerSource
      result@(_, out, err) <- runBuild acton app
      expectFailure "cyclic follows" "follows" result
      assertBool "diagnostic should identify the cycle"
        (any (`isInfixOf` map toLower (out ++ err)) ["cycle", "cyclic"])

  , testCase "pkg show with a missing local dependency" $ withFixture $ \acton tmp app _ _ -> do
      writeProject app "app" [platformDep, ("widgets", pathDep "../nowhere/widgets")]
      result@(_, out, _) <- readCreateProcessWithExitCode (proc acton ["pkg", "show"]){ cwd = Just app } ""
      root <- canonicalizePath tmp
      expectFailure "pkg show with a missing local dependency"
        ("Dependency widgets path does not exist: " ++ root </> "nowhere" </> "widgets" ++ "\n") result
      assertEqual "pkg show output" (unlines
        [ "Dependency tree (hash overrides shown):"
        , "- platform (path=../deps/platform)"
        , "  - yang (path=../../shared/yang)"
        ]) out
  ]
  where
    platformDep = ("platform", pathDep "../deps/platform")
    pathDep path = "path=" ++ show path
    followsDep ref = "follows=" ++ show ref
    answerSource = "def answer() -> int:\n    return 42\n"
    localAnswer = "def answer() -> str:\n    return \"local\"\n"
    answerUser imp ty = imp ++ "\n\ndef value() -> " ++ ty ++ ":\n    return answer()\n"
    libImport = answerUser "from yang.lib import answer" "int"
    localTime = "def monotonic_ns() -> str:\n    return \"local\"\n"
    timeUser ty = "import time\n\ndef value() -> " ++ ty ++ ":\n    return time.monotonic_ns()\n"

    writeProject :: FilePath -> String -> [(String, String)] -> IO ()
    writeProject dir name deps = do
      createDirectoryIfMissing True (dir </> "src")
      let fp = Fingerprint.formatFingerprint
            (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName name) 1)
      writeFile (dir </> "Build.act") $ unlines
        [ "name = " ++ show name
        , "fingerprint = " ++ fp
        , "dependencies = {"
        , intercalate ",\n" ["    " ++ show dep ++ ": (" ++ fields ++ ")" | (dep, fields) <- deps]
        , "}"
        ]

    writeModule dir name content = writeFile (dir </> "src" </> name <.> "act") content

    withFixture action = withSystemTempDirectory "acton-dependency-declarations" $ \tmp -> do
      acton <- canonicalizePath "../../dist/bin/acton"
      let app = tmp </> "app"
          platform = tmp </> "deps" </> "platform"
          yang = tmp </> "shared" </> "yang"
      writeProject yang "yang" []
      writeModule yang "lib" answerSource
      writeModule yang "api" answerSource
      writeProject platform "platform" [("yang", pathDep "../../shared/yang")]
      writeModule platform "lib" "import yang.api\n\ndef answer() -> int:\n    return yang.api.answer()\n"
      writeProject app "app" [platformDep]
      action acton tmp app platform yang

    runBuild = runBuildWith []

    runBuildWith flags acton dir = readCreateProcessWithExitCode
      (proc acton (["build", "--skip-build", "--color", "never"] ++ flags)){ cwd = Just dir } ""

    expectSuccess label (code, out, err) =
      assertEqual (label ++ "\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err) ExitSuccess code

    expectFailure label detail (code, out, err) = do
      assertEqual (label ++ "\nstdout:\n" ++ out ++ "\nstderr:\n" ++ err) (ExitFailure 1) code
      assertBool (label ++ ": expected diagnostic containing " ++ show detail ++ "\n" ++ out ++ err)
        (detail `isInfixOf` (out ++ err))

actonRootArgTests =
  testGroup "compiler acton --root tests"
  [ testCase "qualified --root test.main" $
        testBuild "--root test.main" ExitSuccess False "test/root/test.act"
  , testCase "unqualified --root main" $
        testBuild "--root main" ExitSuccess False "test/root/test.act"
  , after AllFinish "qualified --root" $
    after AllFinish "unqualified --root" $
    testCase "discover root actor" $
        testBuildAndRun "" "" ExitSuccess False "test/root/test.act"
  , testCase "--root naming an undefined name" $ do
        (returnCode, cmdOut, cmdErr) <- buildThing "--root nosuch" "test/root/not_actor.act"
        assertEqual "acton should error out" (ExitFailure 1) returnCode
        assertEqual "acton should report error" "acton: Cannot use not_actor.nosuch as the root actor: module not_actor does not define nosuch\n" cmdErr
  , goldenVsString "--root naming a function" "test/root/not_actor.golden" $
        getCompileError "--quiet --root helper" "test/root/not_actor.act"
  ]


workerStackTests = testGroup "worker stacks" $
  [ testCase "worker information during startup" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/worker_stack.act"
      result <- System.Timeout.timeout (20*1000000) $
          runThing "--rts-wthreads 2" "../../test/rts/worker_stack.act"
      case result of
        Nothing -> assertFailure "worker stack information timed out"
        Just (code, out, err) ->
          assertEqual ("worker stack information\n" ++ out ++ err) ExitSuccess code
  | System.Info.os `elem` ["darwin", "linux"]
  ] ++
  [ after AllFinish "worker information during startup" $
    testCase "finite and unlimited Linux stack limits" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/worker_stack.act"
      exe <- canonicalizePath "../../test/rts/worker_stack"
      forM_ [("8192", 16777216), ("16384", 16777216),
             ("32768", 33554432), ("65536", 67108864),
             ("2097152", 67108864), ("4294967296", 67108864),
             ("18014398509481982", 67108864), ("unlimited", 16777216)] $ \(limit, expected) ->
        forM_ [1, 2, 8] $ \workers -> do
          result <- System.Timeout.timeout (20*1000000) $ readCreateProcessWithExitCode
            (proc "bash" ["-c", "ulimit -s \"$1\" || exit; shift; exec \"$@\"",
                          "worker-stack", limit, exe, "--rts-wthreads", show workers]) ""
          case result of
            Nothing -> assertFailure ("worker startup timed out with stack limit " ++ limit)
            Just (code, out, err) -> do
              assertEqual ("stack limit " ++ limit ++ "\n" ++ out ++ err) ExitSuccess code
              assertEqual ("worker stacks with limit " ++ limit)
                          (concat (replicate workers (show expected ++ "\n"))) out
  | System.Info.os == "linux"
  ]

-- test/rts/stdio_raw and test/rts/stdio_raw_wait run with stdin on a new
-- pseudo terminal, which these tests set to cooked mode first, and stdout and
-- stderr on pipes. The tests read the settings of the terminal through its
-- slave and type keys into its master. The terminal is not the controlling
-- terminal of the program, so the keys that send signals in cooked mode send
-- none, but the terminal does not pass them on to the program either.
stdioTerminalTests = testGroup "stdio terminal" $
  if System.Info.os `notElem` ["darwin", "linux"] then [] else
  [ testCase "raw mode passes every key on and set_stdin(raw=False) restores the terminal" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/stdio_raw.act"
      env0 <- getEnvironment
      withPtyProgram "stdio_raw" env0 $ \master slave hOut ph -> do
        line <- readLineWithin hOut
        assertEqual "stdin and stdout" "stdin_is_tty True stdout_is_tty False" line
        ttys <- readLineWithin hOut
        assertEqual "stdin readers after two stdin_install" "tty handles 1" ttys
        expectReady hOut
        assertRawMode slave
        -- Ctrl-C, Ctrl-Z, Ctrl-\, Ctrl-S, Ctrl-Q, Ctrl-V, Ctrl-Y, Ctrl-O, Enter
        let keys = [3, 26, 28, 19, 17, 22, 25, 15, 13]
        forM_ keys $ \k -> do
          _ <- PIOB.fdWrite master (BS.singleton k)
          threadDelay 20000
        got <- readLineWithin hOut
        assertEqual "bytes from the stdin handler" ("got [" ++ intercalate ", " (map show keys) ++ "]") got
        cooked <- readLineWithin hOut
        assertEqual "after set_stdin(raw=False)" "cooked" cooked
        assertCookedMode slave
        code <- waitWithin ph
        assertEqual "exit code" ExitSuccess code
        assertCookedMode slave
  , testCase "a handler installed after Ctrl-D reads what is typed after it" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/stdin_tty_end.act"
      env0 <- getEnvironment
      withPtyProgram "stdin_tty_end" env0 $ \master _ hOut ph -> do
        expectReady hOut
        let typeAndRead keys expected = do
              _ <- PIOB.fdWrite master (BS.pack keys)
              line <- readLineWithin hOut
              assertEqual ("after typing " ++ show keys) expected line
        -- Ctrl-D, the byte 4, on an empty line ends the input in cooked mode
        typeAndRead (map (fromIntegral . fromEnum) "abc\n") "got abc"
        typeAndRead [4] "end 1"
        typeAndRead (map (fromIntegral . fromEnum) "def\n") "got def"
        typeAndRead [4] "end 2"
        code <- waitWithin ph
        assertEqual "exit code" ExitSuccess code
  , testCase "the terminal is restored when a signal ends the program" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/stdio_raw_wait.act"
      env0 <- getEnvironment
      -- The crash handler starts lldb or gdb for a backtrace. With PATH on a
      -- directory that does not exist it finds neither and goes on at once.
      let noDebugger = ("PATH", "/nonexistent") : filter ((/= "PATH") . fst) env0
      forM_ [ ("SIGHUP", PS.sigHUP, ExitFailure (-1), env0)
            , ("SIGQUIT", PS.sigQUIT, ExitFailure (-3), env0)
            , ("SIGINT", PS.sigINT, ExitSuccess, env0)
            , ("SIGTERM", PS.sigTERM, ExitSuccess, env0)
            , ("SIGSEGV", PS.sigSEGV, ExitFailure (-11), noDebugger)
            ] $ \(name, sig, expCode, env) ->
        withPtyProgram "stdio_raw_wait" env $ \_ slave hOut ph -> do
          expectReady hOut
          assertRawMode slave
          Just pid <- getPid ph
          PS.signalProcess sig pid
          code <- waitWithin ph
          assertEqual ("exit code after " ++ name) expCode code
          assertCookedModeAfter ("after " ++ name) slave
  , testCase "stdin_is_tty, stdout_is_tty and stderr_is_tty check their own stream" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/stdio_is_tty.act"
      wd <- canonicalizePath "../../test/rts"
      -- One stream on the slave of a new pseudo terminal, the others on pipes
      forM_ [ ("stdin", "stdin True stdout False stderr False")
            , ("stdout", "stdin False stdout True stderr False")
            , ("stderr", "stdin False stdout False stderr True")
            ] $ \(stream, expected) -> do
        (master, slave) <- PT.openPseudoTerminal
        hPty <- PIO.dup slave >>= PIO.fdToHandle
        let on s = if s == stream then UseHandle hPty else CreatePipe
        (mIn, mOut, mErr, ph) <- createProcess (proc "./stdio_is_tty" [])
            { cwd = Just wd, std_in = on "stdin", std_out = on "stdout", std_err = on "stderr" }
        line <- readLineWithin (head (catMaybes [mOut, mErr]))
        assertEqual ("with " ++ stream ++ " on a terminal") expected line
        code <- waitWithin ph
        assertEqual "exit code" ExitSuccess code
        mapM_ IO.hClose (catMaybes [mIn, mOut, mErr])
        mapM_ PIO.closeFd [master, slave]
  , testCase "term_size reads the size of the terminal on stdout" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/stdio_term_size.act"
      wd <- canonicalizePath "../../test/rts"
      -- A new pseudo terminal has no size, 0 columns and 0 rows, until stty
      -- sets one. The size of the terminal on stdin does not count.
      forM_ [ ("stdout on a terminal of 97 by 31", Just (97, 31), "stdout", "columns 97 rows 31")
            , ("stdout on a terminal with no size", Nothing, "stdout", "None")
            , ("stdin on a terminal of 97 by 31 and stdout on a pipe", Just (97, 31), "stdin", "None")
            ] $ \(what, size, stream, expected) -> do
        (master, slave) <- PT.openPseudoTerminal
        forM_ size $ \(columns, rows) -> do
          hStty <- PIO.dup slave >>= PIO.fdToHandle
          (_, _, _, sttyPh) <- createProcess (proc "stty" ["cols", show columns, "rows", show rows])
              { std_in = UseHandle hStty }
          sttyCode <- waitWithin sttyPh
          assertEqual "stty exit code" ExitSuccess sttyCode
        hPty <- PIO.dup slave >>= PIO.fdToHandle
        let on s = if s == stream then UseHandle hPty else CreatePipe
        (mIn, mOut, Just hErr, ph) <- createProcess (proc "./stdio_term_size" [])
            { cwd = Just wd, std_in = on "stdin", std_out = on "stdout", std_err = CreatePipe }
        line <- readLineWithin hErr
        assertEqual ("with " ++ what) expected line
        code <- waitWithin ph
        assertEqual "exit code" ExitSuccess code
        mapM_ IO.hClose (catMaybes [mIn, mOut, Just hErr])
        mapM_ PIO.closeFd [master, slave]
  ]
  where
    withPtyProgram exe env body = do
      (master, slave) <- PT.openPseudoTerminal
      attrs <- PT.getTerminalAttributes slave
      PT.setTerminalAttributes slave (setModes attrs) PT.Immediately
      hIn <- PIO.dup slave >>= PIO.fdToHandle
      wd <- canonicalizePath "../../test/rts"
      -- SIGQUIT and SIGSEGV dump core by default. A core of an Acton
      -- program is several GB and takes longer to write than the test waits
      -- where core dumps are on, as in CI.
      (_, Just hOut, Just hErr, ph) <- createProcess (proc "sh" ["-c", "ulimit -c 0 && exec \"$@\"", "sh", "./" ++ exe])
          { cwd = Just wd, env = Just env, std_in = UseHandle hIn, std_out = CreatePipe, std_err = CreatePipe }
      body master slave hOut ph
        `onException` (terminateProcess ph >> IO.hGetContents hErr >>= IO.hPutStr IO.stderr)
      mapM_ IO.hClose [hOut, hErr]
      mapM_ PIO.closeFd [master, slave]
    expectReady h = do
      line <- readLineWithin h
      assertEqual "program output" "ready" line
    -- The modes that raw mode turns off, and the output modes that it keeps
    cookedModes = [ ("ISIG", PT.KeyboardInterrupts), ("IXON", PT.StartStopOutput)
                  , ("IEXTEN", PT.ExtendedFunctions), ("ICRNL", PT.MapCRtoLF)
                  , ("ICANON", PT.ProcessInput), ("ECHO", PT.EnableEcho) ]
    outputModes = [ ("OPOST", PT.ProcessOutput), ("ONLCR", PT.MapLFtoCRLF) ]
    setModes attrs = foldl PT.withMode attrs (map snd (cookedModes ++ outputModes))
    modesOf slave = do
      attrs <- PT.getTerminalAttributes slave
      return [ (n, PT.terminalMode m attrs) | (n, m) <- cookedModes ++ outputModes ]
    assertRawMode slave = do
      ms <- modesOf slave
      assertEqual "terminal modes in raw mode"
                  ([ (n, False) | (n, _) <- cookedModes ] ++ [ (n, True) | (n, _) <- outputModes ]) ms
    assertCookedModeAfter what slave = do
      ms <- modesOf slave
      assertEqual ("terminal modes " ++ what)
                  [ (n, True) | (n, _) <- cookedModes ++ outputModes ] ms
    assertCookedMode = assertCookedModeAfter "in cooked mode"

readLineWithin :: IO.Handle -> IO String
readLineWithin h = do
  r <- System.Timeout.timeout (30*1000000) (IO.hGetLine h)
  maybe (assertFailure "the program printed no line within 30 s") return r

waitWithin :: ProcessHandle -> IO ExitCode
waitWithin ph = do
  r <- System.Timeout.timeout (30*1000000) (waitForProcess ph)
  maybe (assertFailure "the program did not exit within 30 s") return r

-- test/rts/spawn_exit_terminates_child starts sh, which writes TERM to a FIFO
-- when it gets SIGTERM. The program runs in a new session, so it leads a
-- process group of its own, which sh and its sleep join.
childProcessExitTests = testGroup "child processes at exit" $
  if System.Info.os `notElem` ["darwin", "linux"] then [] else
  [ testCase "terminate_on_exit sends SIGTERM to a child when its program exits" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/spawn_exit_terminates_child.act"
      exe <- canonicalizePath "../../test/rts/spawn_exit_terminates_child"
      -- In mode busy, the first SIGTERM starts a graceful shutdown that never
      -- ends, and the second one ends the program. Without terminate_on_exit,
      -- the test waits 1 s for a TERM that must not come.
      forM_ [ ("env.exit", "exit", "terminate", Just "TERM", 10)
            , ("a second SIGTERM", "busy", "terminate", Just "TERM", 10)
            , ("env.exit without terminate_on_exit", "exit", "keep", Nothing, 1)
            ] $ \(what, mode, flag, expected, secs) ->
        withSystemTempDirectory "spawn-exit" $ \dir -> do
          let fifo = dir </> "fifo"
          PF.createNamedPipe fifo 0o600
          -- Open the read end first, because sh waits for a reader when it
          -- opens the write end
          bracket (PIO.openFd fifo PIO.ReadOnly PIO.defaultFileFlags { PIO.nonBlock = True }
                     >>= PIO.fdToHandle) IO.hClose $ \hFifo ->
            withCreateProcess (proc exe [fifo, mode, flag]) { std_out = CreatePipe, new_session = True }
              $ \_ (Just hOut) _ ph -> do
              Just pid <- getPid ph
              -- Remove the process group also when a check fails
              flip finally (PS.signalProcessGroup PS.sigKILL pid
                              `catch` \(_ :: IOException) -> return ()) $ do
                ready <- readLineWithin hOut
                assertEqual ("program output before " ++ what) "ready" ready
                when (mode == "busy") $
                  replicateM_ 2 (PS.signalProcess PS.sigTERM pid >> threadDelay 200000)
                code <- waitWithin ph
                assertEqual ("exit code after " ++ what) ExitSuccess code
                got <- System.Timeout.timeout (secs*1000000) (IO.hGetLine hFifo)
                assertEqual ("child signal after " ++ what) expected got
  ]

-- test/rts/crash_handler ends in a segmentation fault, in a place that its
-- argument picks. The crash handler starts a helper process, which runs lldb
-- or gdb from PATH to print a backtrace. Here PATH starts with a directory
-- with a fake lldb, which prints its arguments and then exits or hangs, or
-- PATH has neither lldb nor gdb.
crashHandlerTests = testGroup "crash handler" $
  if System.Info.os `notElem` ["darwin", "linux"] then [] else
  [ testCase "a crash prints one report and ends the program" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/crash_handler.act"
      withSystemTempDirectory "crash-handler" $ \dir -> do
        exits <- fakeLldb dir "exits" ""
        hangs <- fakeLldb dir "hangs" "exec sleep 1000\n"
        let lldbArgs pid = "fake lldb -p " ++ show pid ++ " --batch"
        forM_ [ ("in an actor", "actor", exits, 20, \pid -> [lldbArgs pid])
              , ("while other actors allocate", "busy", exits, 20, \pid -> [lldbArgs pid])
              , ("while the allocator lock of the collector is held", "gc-lock", exits, 20, \pid -> [lldbArgs pid])
              , ("in eight actors at once", "many", exits, 20, \pid -> [lldbArgs pid])
              , ("without lldb or gdb", "actor", "/nonexistent", 20,
                 const ["Unable to get detailed backtrace using lldb or gdb"])
              , ("with a debugger that does not finish", "actor", hangs, 60,
                 \pid -> [lldbArgs pid, "Stopped the debugger after 30 seconds"])
              ] $ \(what, mode, path, secs, expected) -> do
          (pid, code, err) <- runCrash dir mode path secs
          let backtrace = takeWhile (not . isPrefixOf "-- 8< --------- END BACKTRACE") $ drop 1 $
                            dropWhile (not . isPrefixOf "-- 8< --------- BACKTRACE") $ lines err
              context = " " ++ what ++ "\nstderr:\n" ++ err
          assertEqual ("exit code" ++ context) (ExitFailure (-11)) code
          assertEqual ("reports" ++ context) 1
            (length (filter (isPrefixOf "ERROR: This is the automatic crash handler for ") (lines err)))
          forM_ (expected pid) $ \line ->
            assertBool ("backtrace" ++ context) (any (isPrefixOf line) backtrace)
          assertBool ("end of the report" ++ context)
            ("NOTE: include the backtrace printed above between -- 8< -- lines\n" `isSuffixOf` err)
  ]
  where
    fakeLldb dir name rest = do
      let binDir = dir </> name
          lldb = binDir </> "lldb"
      createDirectory binDir
      writeFile lldb ("#!/bin/sh\necho \"fake lldb $*\"\n" ++ rest)
      PF.setFileMode lldb 0o755
      return (binDir ++ ":/usr/bin:/bin")
    runCrash dir mode path secs = do
      exe <- canonicalizePath "../../test/rts/crash_handler"
      env0 <- getEnvironment
      let env = ("PATH", path) : filter ((/= "PATH") . fst) env0
          errPath = dir </> "stderr"
      hIn <- IO.openFile "/dev/null" IO.ReadMode
      hOut <- IO.openFile "/dev/null" IO.WriteMode
      hErr <- IO.openFile errPath IO.WriteMode
      -- SIGSEGV dumps core by default, and a core of an Acton program is
      -- several GB. The program leads a process group of its own, which the
      -- helper and the debugger join.
      (_, _, _, ph) <- createProcess (proc "/bin/sh" ["-c", "ulimit -c 0 && exec \"$@\"", "sh", exe, mode])
          { env = Just env, std_in = UseHandle hIn, std_out = UseHandle hOut, std_err = UseHandle hErr
          , new_session = True }
      Just pid <- getPid ph
      -- Remove the process group also when the program does not exit
      code <- flip finally (PS.signalProcessGroup PS.sigKILL pid
                              `catch` \(_ :: IOException) -> return ()) $ do
        r <- System.Timeout.timeout (secs*1000000) (waitForProcess ph)
        maybe (assertFailure ("the program " ++ mode ++ " did not exit within " ++ show secs ++ " s")) return r
      err <- readFile errPath
      length err `seq` return (pid, code, err)

-- test/rts/spawn_inherit starts sh on its own stdin, stdout and stderr
childProcessInheritTests = testGroup "child processes on inherited stdio" $
  if System.Info.os `notElem` ["darwin", "linux"] then [] else
  [ testCase "a child reads and writes the pipes of its program" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/spawn_inherit.act"
      wd <- canonicalizePath "../../test/rts"
      result <- System.Timeout.timeout (30*1000000) $
        readCreateProcessWithExitCode (proc "./spawn_inherit" ["pipes"]){ cwd = Just wd } "hello\n"
      case result of
        Nothing -> assertFailure "spawn_inherit did not exit within 30 s"
        Just (code, out, err) -> do
          assertEqual ("exit code\nstdout:\n" ++ out ++ "stderr:\n" ++ err) ExitSuccess code
          -- "before " has no newline, so it is still in the buffer of stdout
          -- when sh starts, and has to come out before what sh writes
          assertEqual "stdout"
            (unlines [ "before out", "got hello"
                     , "spawn exit 0 stdout callbacks ['None'] stderr callbacks ['None']"
                     , "run-out"
                     , "run exit 0 out b'' err b'run-err\\n'" ]) out
          assertEqual "stderr" "err\n" err
  , testCase "a child sees the terminal of its program" $ do
      testBuildThing "" ExitSuccess False "../../test/rts/spawn_inherit.act"
      wd <- canonicalizePath "../../test/rts"
      (master, slave) <- PT.openPseudoTerminal
      hIn <- PIO.dup slave >>= PIO.fdToHandle
      hOut <- PIO.dup slave >>= PIO.fdToHandle
      (_, _, Just hErr, ph) <- createProcess (proc "./spawn_inherit" ["tty"])
          { cwd = Just wd, std_in = UseHandle hIn, std_out = UseHandle hOut, std_err = CreatePipe }
      line <- readLineWithin hErr
      assertEqual "exit codes of sh, which checks for a terminal" "inherited 0 piped 1" line
      code <- waitWithin ph
      assertEqual "exit code" ExitSuccess code
      IO.hClose hErr
      mapM_ PIO.closeFd [master, slave]
  ]

rtsTests =
  testGroup "RTS"
  [
      testCase "arg parsing: foo --bar --rts-verbose" $ do
          testBuildAndRun "" "foo --bar --rts-verbose" ExitSuccess False "../../test/rts/argv1.act"

  ,   workerStackTests
  ,   stdioTerminalTests
  ,   childProcessExitTests
  ,   childProcessInheritTests
  ,   crashHandlerTests

  -- Messages and construction contexts are objects of the class kind. Each
  -- run chooses its GC mode, so the GC settings of the environment, such as
  -- ACTON_GC_CHECK=1 of make test-gc-check, are left out.
  ,   testCase "messages and constructions across collections in ordinary and generational mode and with the checker" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/class_kind.act"
          exe <- canonicalizePath "../../test/rts/class_kind"
          environment <- getEnvironment
          let runEnv = filter (\(k, _) -> not ("GC_" `isPrefixOf` k || "ACTON_GC_" `isPrefixOf` k)) environment
          forM_ [("ordinary mode", [("ACTON_GC_MODE", "ordinary")]),
                 ("generational mode", [("ACTON_GC_MODE", "generational")]),
                 ("write-barrier checker", [("ACTON_GC_CHECK", "1")])] $ \(mode, gcEnv) -> do
              result <- System.Timeout.timeout (120*1000000) $ readCreateProcessWithExitCode
                  (proc exe ["--rts-wthreads", "4"]) { env = Just (gcEnv ++ runEnv) } ""
              case result of
                  Nothing -> assertFailure (mode ++ ": timed out")
                  Just (code, out, err) -> do
                      assertEqual (mode ++ "\n" ++ out ++ err) ExitSuccess code
                      assertEqual mode "class kind OK\n" out

  -- The objects of generated code are allocated in the kinds of their field
  -- lists, and so are bigints, arrays, bitarrays, bitsets, bytearrays, lists,
  -- flatdicts, the iterators of lists and flatdicts and the objects of the
  -- builtin classes in C that $NEW and $DNEW make. Zig code allocates
  -- bytearrays, and ilists, dicts, idicts, sets, isets and their iterators,
  -- in the kinds of their structs.
  -- Each run chooses its GC mode, as above.
  ,   testCase "objects of every storage combination across collections in ordinary and generational mode and with the checker" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/gc_layout.act"
          exe <- canonicalizePath "../../test/rts/gc_layout"
          environment <- getEnvironment
          let runEnv = filter (\(k, _) -> not ("GC_" `isPrefixOf` k || "ACTON_GC_" `isPrefixOf` k)) environment
          forM_ [("ordinary mode", [("ACTON_GC_MODE", "ordinary")]),
                 ("generational mode", [("ACTON_GC_MODE", "generational")]),
                 ("write-barrier checker", [("ACTON_GC_CHECK", "1")])] $ \(mode, gcEnv) -> do
              result <- System.Timeout.timeout (120*1000000) $ readCreateProcessWithExitCode
                  (proc exe []) { env = Just (gcEnv ++ runEnv) } ""
              case result of
                  Nothing -> assertFailure (mode ++ ": timed out")
                  Just (code, out, err) -> do
                      assertEqual (mode ++ "\n" ++ out ++ err) ExitSuccess code
                      assertEqual mode "layout OK\n" out

  -- The collector scans an object of a count kind by the bitmap descriptor
  -- of the kind, which names words 1 to p. Each run chooses its GC mode, as
  -- above. The generated code of a Debug build allocates a count kind with
  -- the kind as an argument, and that of a release build with the function
  -- of its kind.
  ,   testCase "objects of the count kinds across collections in ordinary and generational mode and with the checker" $ do
          environment <- getEnvironment
          let runEnv = filter (\(k, _) -> not ("GC_" `isPrefixOf` k || "ACTON_GC_" `isPrefixOf` k)) environment
          forM_ [("Debug build", ""), ("release build", "--fast")] $ \(build, opts) -> do
              testBuildThing opts ExitSuccess False "../../test/rts/count_kinds.act"
              exe <- canonicalizePath "../../test/rts/count_kinds"
              forM_ [("ordinary mode", [("ACTON_GC_MODE", "ordinary")]),
                     ("generational mode", [("ACTON_GC_MODE", "generational")]),
                     ("write-barrier checker", [("ACTON_GC_CHECK", "1")])] $ \(mode, gcEnv) -> do
                  result <- System.Timeout.timeout (120*1000000) $ readCreateProcessWithExitCode
                      (proc exe []) { env = Just (gcEnv ++ runEnv) } ""
                  let what = build ++ ", " ++ mode
                  case result of
                      Nothing -> assertFailure (what ++ ": timed out")
                      Just (code, out, err) -> do
                          assertEqual (what ++ "\n" ++ out ++ err) ExitSuccess code
                          assertEqual what "count kinds OK\n" out

  ,   testCase "arg parsing: --rts-verbose --rts-wthreads 7 foo --bar" $ do
          testBuildAndRun "" "--rts-verbose --rts-wthreads 7 foo --bar" ExitSuccess False "../../test/rts/argv2.act"

  ,   testCase "arg parsing: --rts-verbose --rts-wthreads=7 foo --bar" $ do
          testBuildAndRun "" "--rts-verbose --rts-wthreads=7 foo --bar" ExitSuccess False "../../test/rts/argv3.act"

  ,   testCase "arg parsing: --rts-wthreads 7 count" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/argv4.act"
          (returnCode, cmdOut, cmdErr) <- runThing "--rts-verbose --rts-wthreads 7 foo --bar" "../../test/rts/argv4.act"
          assertEqual "RTS wthreads success retCode" ExitSuccess returnCode
          assertEqual "RTS wthreads output" True (isInfixOf "Using 7 worker threads" cmdErr)

  ,   testCase "arg parsing: --rts-wthreads 7 count" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/argv5.act"
          (returnCode, cmdOut, cmdErr) <- runThing "--rts-verbose --rts-wthreads=7 foo --bar" "../../test/rts/argv5.act"
          assertEqual "RTS wthreads success retCode" ExitSuccess returnCode
          assertEqual "RTS wthreads output" True (isInfixOf "Using 7 worker threads" cmdErr)

  ,   testCase "arg parsing: --rts-verbose --rts-wthreads=7 -- foo --bar --rts-verbose" $ do
          testBuildAndRun "" "--rts-verbose --rts-wthreads=7 -- foo --bar --rts-verbose" ExitSuccess False "../../test/rts/argv6.act"

  ,   testCase "arg parsing: --rts-wthreads" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/argv7.act"
          (returnCode, cmdOut, cmdErr) <- runThing "--rts-wthreads" "../../test/rts/argv7.act"
          assertEqual "RTS wthreads error retCode" (ExitFailure 1) returnCode
          assertEqual "RTS wthreads error cmdErr" "ERROR: --rts-wthreads requires an argument.\n" cmdErr

  ,   testCase "arg parsing: --rts-wthreads below 1 or not a number" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/argv8.act"
          forM_ ["0", "-1", "foo", "4x"] $ \n -> do
              (returnCode, cmdOut, cmdErr) <- runThing ("--rts-wthreads " ++ n) "../../test/rts/argv8.act"
              assertEqual ("RTS wthreads " ++ n ++ " error retCode") (ExitFailure 1) returnCode
              assertEqual ("RTS wthreads " ++ n ++ " error cmdErr")
                          ("ERROR: --rts-wthreads requires a whole number of at least 1, got '" ++ n ++ "'.\n") cmdErr

  ,   testCase "unhandled exception in an actor is printed whole" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/unhandled_exception_nul.act"
          (returnCode, _cmdOut, cmdErr) <- runThing "" "../../test/rts/unhandled_exception_nul.act"
          assertEqual ("exit status, stderr:\n" ++ cmdErr) ExitSuccess returnCode
          assertBool ("the exception's str with its NUL, stderr:\n" ++ cmdErr)
                     ("]:\n  ValueError: a\0b\n" `isInfixOf` cmdErr)

  ,   testCase "unhandled exception at startup is printed whole" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/startup_exception_nul.act"
          (returnCode, _cmdOut, cmdErr) <- runThing "" "../../test/rts/startup_exception_nul.act"
          assertEqual ("exit status, stderr:\n" ++ cmdErr) (ExitFailure 1) returnCode
          assertEqual "the exception's str with its NUL"
                      "Unhandled exception during actor construction at startup:\n  ValueError: a\0b\n" cmdErr

  ,   testCase "hardware counters use an RTS option" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/perf.act"
          exe <- canonicalizePath "../../test/rts/perf"
          forM_ [([], False, []),
                 (["--rts-perf"], True, []),
                 (["app", "--rts-perf", "tail"], True, ["app", "tail"]),
                 (["--rts-perf", "--rts-perf"], True, []),
                 (["--", "--rts-perf"], False, ["--", "--rts-perf"]),
                 (["--rts-perf", "--", "--rts-perf"], True, ["--", "--rts-perf"]),
                 (["--rts-performance"], False, ["--rts-performance"]),
                 (["--rts-perf=0"], False, ["--rts-perf=0"]),
                 (["--rts-perf=1"], False, ["--rts-perf=1"]),
                 (["xxrts-perf"], False, ["xxrts-perf"]),
                 (["--rts-host", "--rts-perf"], False, []),
                 (["--rts-host=--rts-perf"], False, [])] $ \(args, enabled, appArgs) -> do
              (code, out, err) <- readCreateProcessWithExitCode (proc exe args) ""
              assertEqual (unwords args ++ "\n" ++ out ++ err) ExitSuccess code
              assertEqual ("application arguments: " ++ unwords args)
                  (unlines ((if enabled then "enabled" else "disabled") : appArgs)) out
          (code, out, err) <- readCreateProcessWithExitCode (proc exe ["--rts-help"]) ""
          assertEqual (out ++ err) ExitSuccess code
          assertBool "RTS help lists --rts-perf" ("--rts-perf " `isInfixOf` out)
          when (System.Info.os `elem` ["darwin", "linux"]) $ do
              (code, out, err) <- readCreateProcessWithExitCode
                  (proc "bash" ["-c", "exec -a --rts-perf \"$1\"", "perf-argv0", exe]) ""
              assertEqual (out ++ err) ExitSuccess code
              assertEqual "argv[0] is not an RTS option" "disabled\n" out

  ,   testCase "raise the open file limit" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/wthreads1.act"
          -- Each worker thread has a libuv loop with file descriptors of its
          -- own, so 255 worker threads need more than a soft limit of 256
          (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode
              (shell "ulimit -S -n 256 && exec ./wthreads1 --rts-wthreads 255")
                  { cwd = Just "../../test/rts" } ""
          assertEqual ("255 worker threads with a soft limit of 256: " ++ cmdOut ++ cmdErr)
                      ExitSuccess returnCode

  ,   testCase "print writes NUL" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/print_nul.act"
          (returnCode, cmdOut, cmdErr) <- runThing "" "../../test/rts/print_nul.act"
          assertEqual "print NUL retCode" ExitSuccess returnCode
          assertEqual "print NUL output" "a\0b\nc\0d\0\0\n" cmdOut
  ,   testCase "stdio out writes NUL" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/stdio_out_nul.act"
          (returnCode, cmdOut, cmdErr) <- runThing "" "../../test/rts/stdio_out_nul.act"
          assertEqual "stdio out NUL retCode" ExitSuccess returnCode
          assertEqual "stdio out NUL output" "a\0b\n" cmdOut
  ,   testCase "stdio outb and errb write bytes unchanged" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/stdio_bytes.act"
          (returnCode, cmdOut, cmdErr) <- runThingBytes "" "../../test/rts/stdio_bytes.act"
          assertEqual "stdio bytes retCode" ExitSuccess returnCode
          assertEqual "stdio bytes stdout" (BC.pack "out 1\na\0b\xff\nout 2\noutb 2\n") cmdOut
          assertEqual "stdio bytes stderr" (BC.pack "c\0d\xfe\nerr 1\n") cmdErr
  ,   testCase "wake workers for timers, calls and bursts" $
          testScheduler "wake_stress" ["1", "2", "8"]
  ,   testCase "take an actor queued behind a long continuation" $
          testScheduler "steal_behind_long_continuation" ["2", "8"]
  ,   testCase "mon output at exit shows how long actors waited" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/mon_on_exit.act"
          (returnCode, cmdOut, cmdErr) <- runThing "--rts-wthreads 2 --rts-mon-on-exit" "../../test/rts/mon_on_exit.act"
          assertEqual ("mon_on_exit: " ++ cmdOut ++ cmdErr) ExitSuccess returnCode
          workers <- either (\e -> assertFailure ("RTS mon output: " ++ e ++ "\n" ++ cmdOut)) return
                            (monWorkers cmdOut)
          forM_ (M.toList workers) $ \(k, w) -> do
              let get f = maybe (assertFailure ("worker " ++ k ++ " shows no " ++ f)) return (M.lookup f w)
              mapM_ get ["wait_sum", "wait_max"]
              count <- get "wait_count"
              buckets <- mapM get ["wait_1us", "wait_10us", "wait_100us", "wait_1ms",
                                   "wait_10ms", "wait_100ms", "wait_1s", "wait_inf"]
              assertEqual ("worker " ++ k ++ ": the wait buckets add up to wait_count") count (sum buckets)
          assertBool "the workers took actors from ready queues"
                     (sum (M.mapMaybe (M.lookup "wait_count") workers) > 0)
  ,   testCase "bootstrap initializes Env and service actors before root startup" $ do
          testBuildAndRun "" "--rts-wthreads=7" ExitSuccess False "../../test/rts/env_init.act"
  ,   testCase "bootstrap construction failure discards all buffered messages" $ do
          let file = "../../test/rts/bootstrap_failure.act"
          testBuildThing "" ExitSuccess False file
          forM_ ["", "caught"] $ \args -> do
              (code, out, err) <- runThing args file
              assertEqual ("bootstrap failure: " ++ out ++ err) (ExitFailure 1) code
              assertEqual "no newborn startup ran" "" out
              assertBool "startup reports the construction exception"
                         ("bootstrap failure" `isInfixOf` err)
  ,   testCase "stdio stdin methods take keyword arguments" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/stdio_stdin_keywords.act"
  ,   testCase "stdin from a pipe, a file and /dev/null" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/stdin_bytes.act"
          runWithStdin "exec ./stdin_bytes 10 --rts-log-stderr" stdinInput
              >>= assertStdinCopied "stdin from a pipe" stdinInput
          withSystemTempDirectory "acton-stdin" $ \tmp -> do
              let inPath = tmp </> "stdin"
              writeFile inPath stdinInput
              runWithStdin ("exec ./stdin_bytes 10 --rts-log-stderr < '" ++ inPath ++ "'") ""
                  >>= assertStdinCopied "stdin from a file" stdinInput
          runWithStdin "exec ./stdin_bytes 10 --rts-log-stderr < /dev/null" ""
              >>= assertStdinCopied "stdin from /dev/null" ""
          runWithStdin "exec ./stdin_bytes 10 again --rts-log-stderr < /dev/null" ""
              >>= assertStdinCopied "installing again after stdin ended" ""
  ,   testCase "stdin text ends after the last string" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/stdin_str.act"
          runWithStdin "exec ./stdin_str 10 --rts-log-stderr" stdinInput
              >>= assertStdinCopied "text from a pipe" stdinInput
          runWithStdin "printf 'abc\\303' | exec ./stdin_str 10 --rts-log-stderr" ""
              >>= assertStdinCopied "text that ends inside a character" "abc[Invalid UTF-8: 1 bytes]"
  ,   testCase "a program started with stdin, stdout or stderr closed gets /dev/null" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/stdio_closed.act"
          runWithStdin "exec ./stdio_closed --rts-log-stderr <&-" ""
              >>= assertStdinCopied "stdin closed" "stdin ended after 0 bytes\n"
          forM_ [ ("stdout and stderr closed", "exec ./stdio_closed >&- 2>&-", "abc")
                , ("stdin, stdout and stderr closed", "exec ./stdio_closed <&- >&- 2>&-", "") ] $
              \(what, cmd, input) -> do
                  (returnCode, _, _) <- runWithStdin cmd input
                  assertEqual what ExitSuccess returnCode

  ,   testCase "a logged message is not a format" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/log_message_percent.act"
          (returnCode, _cmdOut, cmdErr) <- runThing "--rts-log-stderr" "../../test/rts/log_message_percent.act"
          assertEqual ("exit status, stderr:\n" ++ cmdErr) ExitSuccess returnCode
          assertBool ("the address as it is in the log, stderr:\n" ++ cmdErr)
                     ("Failed to send UDP datagram to %s%s%s%s%s%s:9: invalid address" `isInfixOf` cmdErr)

  ,   testCase "a closed handle in GC memory lives until libuv has closed it" $ do
          testBuildThing "" ExitSuccess False "../../test/rts/closing_gc_handle.act"
          -- One worker puts every handle on one loop, and the write barrier's
          -- checker clears the objects that a collection frees
          env0 <- getEnvironment
          let env = ("ACTON_GC_CHECK", "1") : filter ((/= "ACTON_GC_CHECK") . fst) env0
          (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode
              (proc "./closing_gc_handle" ["--rts-wthreads", "1"])
                  { cwd = Just "../../test/rts", env = Just env } ""
          assertEqual ("exit status, output:\n" ++ cmdOut ++ cmdErr) ExitSuccess returnCode
          assertEqual "output" "done\n" cmdOut
  ]
  where
    testScheduler name workers = do
        let file = "../../test/rts" </> name <.> "act"
        testBuildThing "" ExitSuccess False file
        forM_ workers $ \n -> do
            let label = name ++ " with " ++ n ++ " worker threads"
            result <- System.Timeout.timeout (60*1000000) $ runThing ("--rts-wthreads " ++ n) file
            case result of
              Nothing -> assertFailure (label ++ " timed out")
              Just (code, out, err) -> assertEqual (label ++ ": " ++ out ++ err) ExitSuccess code

stdlibTests =
  testGroup "stdlib"
  [
      testCase "time" $ do
          epoch <- getCurrentTime >>= pure . utcTimeToPOSIXSeconds >>= pure . round
          testBuildAndRun "" (show epoch) ExitSuccess False "../../test/stdlib/test_time.act"
  ]

crossCompileTests =
  testGroup "cross-compilation tests" $
  [ testCase ("build helloworld --target " ++ target ++ " " ++ flags) $ do
        runActon ("build --target " ++ target ++ " " ++ flags) ExitSuccess False "../../test/compiler/hello/"
        program <- BS.readFile ("../../test/compiler/hello/out/bin/helloworld" ++ if "windows" `isInfixOf` target then ".exe" else "")
        -- A program for another machine is copied there on its own.
        assertEqual "program loads base from a shared library" (runsHere target) (loadsSharedBase program)
  | (target, flags) <- [ ("aarch64-macos-none", "--db")
                       , ("aarch64-windows-gnu", "--no-threads")
                       , ("x86_64-macos-none", "--db")
                       , ("x86_64-linux-gnu.2.27", "--db")
                       , ("x86_64-linux-musl", "--db")
                       , ("x86_64-windows-gnu", "--no-threads")
                       ]
  ] ++
  [ testCase "build C header names --target x86_64-linux-musl" $ do
        testBuildThing "--target x86_64-linux-musl" ExitSuccess False "../../test/regression_auto/c_header_names.act"
  , testCase "build C header names --target x86_64-windows-gnu --no-threads" $ do
        testBuildThing "--target x86_64-windows-gnu --no-threads" ExitSuccess False "../../test/regression_auto/c_header_names.act"
  ]
  where
    runsHere target = (System.Info.arch ++ "-" ++ hostOs) `isPrefixOf` target && not ("musl" `isSuffixOf` target)
    hostOs = if System.Info.os == "darwin" then "macos" else System.Info.os

archiveDependencyTests =
  testGroup "archive dependencies"
  [ testCase "builds two archive projects and a relative sibling dependency" $
      withFixture $ \tmp app archive run -> do
        add run app archive "widgets" "packages/widgets"
        add run app archive "tools" "packages/tools"
        widgets <- readDep app "widgets"
        tools <- readDep app "tools"
        assertEqual "both projects retain the archive hash" (BuildSpec.hash widgets) (BuildSpec.hash tools)
        expectSuccess "show unfetched archive" =<< run app ["pkg", "show"]
        expectSuccess "build selected projects" =<< run app ["build", "--color", "never"]
        (code, out, err) <- readCreateProcessWithExitCode (proc (app </> "out/bin/main") []) ""
        assertEqual ("run built application: " ++ err) ExitSuccess code
        assertEqual "uses both selected projects and their sibling" "42\n" out
        zon <- readFile (app </> "out/zig/build.zig.zon")
        assertBool "Zig uses the selected widgets directory" ("/packages/widgets/out/zig\"" `isInfixOf` zon)
        assertBool "Zig uses the selected tools directory" ("/packages/tools/out/zig\"" `isInfixOf` zon)
        assertBool "Zig includes the sibling dependency" ("/packages/common/out/zig\"" `isInfixOf` zon)
        removeFile archive
        expectSuccess "reuse fetched archive offline" =<< run app ["build", "--skip-build"]

  , testCase "builds quoted archive subdirectories and local overrides" $
      withFixture $ \tmp app archive run -> do
        add run app archive "widgets" "packages/wid\"gets"
        add run app archive "tools" "packages/tools"
        let local = tmp </> "local-\"tools"
        writeProject local "tools" []
        writeFile (local </> "src/lib.act") "def value() -> int:\n    return 22\n"
        expectSuccess "build quoted dependency paths" =<< run app
          ["build", "--color", "never", "--dep", "tools=" ++ local]
        (code, out, err) <- readCreateProcessWithExitCode (proc (app </> "out/bin/main") []) ""
        assertEqual ("run built application: " ++ err) ExitSuccess code
        assertEqual "uses the selected project and local override" "43\n" out

  , testCase "pkg add preserves or replaces the archive subdirectory" $
      withFixture $ \_ app archive run -> do
        add run app archive "widgets" "packages/widgets"
        expectSuccess "add without replacing subdir" =<< run app ["pkg", "add", "widgets", "--url", archive]
        dep <- readDep app "widgets"
        assertEqual "preserved subdir" (Just "packages/widgets") (BuildSpec.subdir dep)
        add run app archive "widgets" "."
        dep' <- readDep app "widgets"
        assertEqual "explicit root selection" (Just ".") (BuildSpec.subdir dep')

  , testCase "local overrides point directly to the project" $
      withFixture $ \tmp app archive run -> do
        add run app archive "widgets" "packages/missing"
        add run app archive "tools" "packages/tools"
        let local = tmp </> "local-widgets"
        writeProject local "widgets" []
        writeFile (local </> "src/lib.act") "def value() -> int:\n    return 21\n"
        expectSuccess "override archive selection" =<< run app
          ["build", "--skip-build", "--dep", "widgets=" ++ local]
        -- A persistent path override has the same meaning as --dep.
        source <- readFile (app </> "Build.act")
        let patch = Ae.encode (M.singleton "dependencies" (M.singleton "widgets"
              (M.fromList [("path", local), ("subdir", "packages/missing")])))
        case BuildSpec.updateBuildActFromJSON source patch of
          Left err -> assertFailure err
          Right updated -> length updated `seq` writeFile (app </> "Build.act") updated
        writeFile (app </> "src/main.act") "import widgets\n\nactor main(env):\n    action def __startup__():\n        print(widgets.value())\n        env.exit(0)\n"
        expectSuccess "persistent local override" =<< run app ["build", "--skip-build"]

  , testCase "rejects missing and non-project archive subdirectories" $
      withFixture $ \_ app archive run ->
        forM_ ["packages/missing", "packages", "packages/no-src"] $ \dir -> do
          add run app archive "widgets" dir
          expectFailure "invalid project selection" "Expected Build.act and src/" =<< run app ["fetch"]

  , testCase "rejects archive subdirectories that escape through a symlink" $
      withFixture $ \tmp app archive run -> do
        add run app archive "widgets" "packages/widgets"
        expectSuccess "fetch archive" =<< run app ["fetch"]
        dep <- readDep app "widgets"
        let Just hash = BuildSpec.hash dep
            cache = tmp </> "home/.cache/acton/deps" </> ("widgets-" ++ hash)
            outside = tmp </> "outside"
        writeProject outside "widgets" []
        createDirectoryLink outside (cache </> "escape")
        add run app archive "widgets" "escape"
        expectFailure "symlink selection" "escapes the archive" =<< run app ["fetch"]

  , testCase "pkg add rejects invalid subdirectories before fetching" $
      withFixture $ \_ app _ run ->
        forM_ ["", "../outside", "/outside", "C:/outside"] $ \dir ->
          expectFailure "invalid subdir" "subdir must be" =<< run app
            ["pkg", "add", "widgets", "--url", "/missing.tar.gz", "--subdir", dir]
  ]
  where
    writeProject :: FilePath -> String -> [(String, FilePath)] -> IO ()
    writeProject dir name deps = do
      createDirectoryIfMissing True (dir </> "src")
      let fp = Fingerprint.formatFingerprint
            (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName name) 1)
      writeFile (dir </> "Build.act") $ unlines
        [ "name = " ++ show name
        , "fingerprint = " ++ fp
        , "dependencies = {" ++ intercalate ", "
            [show dep ++ ": (path=" ++ show path ++ ")" | (dep, path) <- deps] ++ "}"
        ]

    withFixture action = withSystemTempDirectory "acton-archive-subdir" $ \tmp -> do
      acton <- canonicalizePath "../../dist/bin/acton"
      env0 <- getEnvironment
      ownEnv <- ownHome tmp
      let app = tmp </> "app"
          repo = tmp </> "monorepo-snapshot"
          archive = tmp </> "monorepo.tar.gz"
          homeDir = tmp </> "home"
          run dir args = readCreateProcessWithExitCode (proc acton args){ cwd = Just dir, env = Just ownEnv } ""
          packages = repo </> "packages"
      writeProject (packages </> "common") "common" []
      writeFile (packages </> "common/src/lib.act") "def value() -> int:\n    return 20\n"
      writeProject (packages </> "widgets") "widgets" [("common", "../common")]
      writeFile (packages </> "widgets/src/lib.act") "import common\n\ndef value() -> int:\n    return common.value() + 1\n"
      writeProject (packages </> "wid\"gets") "widgets" [("common", "../common")]
      writeFile (packages </> "wid\"gets/src/lib.act") "import common\n\ndef value() -> int:\n    return common.value() + 1\n"
      writeProject (packages </> "tools") "tools" []
      writeFile (packages </> "tools/src/lib.act") "def value() -> int:\n    return 21\n"
      writeProject (packages </> "no-src") "empty" []
      removeDirectory (packages </> "no-src/src")
      -- Keep macOS metadata entries from adding files beside the archive wrapper.
      expectSuccess "create archive" =<< readCreateProcessWithExitCode
        (proc "tar" ["-C", tmp, "-czf", archive, "monorepo-snapshot"])
          { env = Just (("COPYFILE_DISABLE", "1") : filter ((/= "COPYFILE_DISABLE") . fst) env0) } ""
      writeProject app "app" []
      writeFile (app </> "src/main.act") "import widgets\nimport tools\n\nactor main(env):\n    action def __startup__():\n        print(widgets.value() + tools.value())\n        env.exit(0)\n"
      action tmp app archive run

    add run app archive name dir = expectSuccess "add archive project" =<< run app
      ["pkg", "add", name, "--url", archive, "--subdir", dir]

    readDep app name = do
      source <- readFile (app </> "Build.act")
      case BuildSpec.parseBuildAct source of
        Left err -> assertFailure err >> error "invalid Build.act"
        Right (spec,_,_) -> case M.lookup name (BuildSpec.dependencies spec) of
          Nothing -> assertFailure ("missing dependency " ++ name) >> error "missing dependency"
          Just dep -> return dep

    expectSuccess label (code, out, err) =
      assertEqual (label ++ "\n" ++ out ++ err) ExitSuccess code

    expectFailure label detail (code, out, err) = do
      assertEqual (label ++ "\n" ++ out ++ err) (ExitFailure 1) code
      assertBool (label ++ ": expected " ++ show detail ++ "\n" ++ out ++ err)
        (detail `isInfixOf` (out ++ err))

pkgCliTests =
  testGroup "pkg CLI"
  [ testCase "parse github repo url" $ do
        case PkgCommands.parseGithubRepoUrl "https://github.com/actonlang/foo.git#main" of
          Left err -> assertFailure err
          Right info -> do
            assertEqual "owner" "actonlang" (PkgCommands.repoOwner info)
            assertEqual "repo" "foo" (PkgCommands.repoName info)
            assertEqual "ref" (Just "main") (PkgCommands.repoRef info)
  , testCase "github clone url strips ref fragment" $ do
        assertEqual "clone url"
          "https://github.com/actonlang/foo.git"
          (PkgCommands.githubCloneUrl "https://github.com/actonlang/foo.git#main")
  , testCase "github commit sha recognizer requires full sha" $ do
        assertBool "full sha"
          (PkgCommands.isGithubCommitSha "0123456789abcdef0123456789abcdef01234567")
        assertBool "short sha is resolved through GitHub"
          (not (PkgCommands.isGithubCommitSha "0123456"))
  , testCase "pkg search matches prefix" $ do
        let pkg = PkgCommands.PackageEntry "foo" "desc" "https://github.com/actonlang/foo"
        ok <- PkgCommands.matchesAllTerms ["foo"] pkg
        assertBool "prefix matches" ok
        ok2 <- PkgCommands.matchesAllTerms ["bar"] pkg
        assertBool "non-prefix does not match" (not ok2)
  , testCase "decode package index returns only libraries" $ do
        let body = concat
              [ "{\"packages\":["
              , "{\"name\":\"foo\",\"kinds\":[\"library\",\"app\"],\"description\":\"desc\",\"repo_url\":\"https://github.com/actonlang/foo\"}"
              , ",{\"name\":\"bar\",\"kinds\":[\"app\"],\"description\":\"app\",\"repo_url\":\"https://github.com/actonlang/bar\"}"
              , "]}"
              ]
        case PkgCommands.decodePackageIndex (LBS.pack body) of
          Left err -> assertFailure err
          Right pkgs -> do
            assertEqual "one package" 1 (length pkgs)
            assertEqual "name" "foo" (PkgCommands.pkgName (head pkgs))
  , testCase "decode package index returns apps" $ do
        let body = concat
              [ "{\"packages\":["
              , "{\"name\":\"foo\",\"kinds\":[\"library\",\"app\"],\"description\":\"desc\",\"repo_url\":\"https://github.com/actonlang/foo\"}"
              , ",{\"name\":\"bar\",\"kinds\":[\"app\"],\"description\":\"app\",\"repo_url\":\"https://github.com/actonlang/bar\"}"
              , ",{\"name\":\"baz\",\"kinds\":[\"library\"],\"description\":\"lib\",\"repo_url\":\"https://github.com/actonlang/baz\"}"
              , "]}"
              ]
        case PkgCommands.decodeAppPackageIndex (LBS.pack body) of
          Left err -> assertFailure err
          Right pkgs -> do
            assertEqual "two apps" ["bar", "foo"] (sort (map PkgCommands.pkgName pkgs))
  , testCase "decode package index requires kinds" $ do
        let body = concat
              [ "{\"packages\":["
              , "{\"name\":\"foo\",\"description\":\"desc\",\"repo_url\":\"https://github.com/actonlang/foo\"}"
              , "]}"
              ]
        case PkgCommands.decodePackageIndex (LBS.pack body) of
          Left _ -> return ()
          Right _ -> assertFailure "package index entry without kinds should fail"
  ]

-- Creates testgroup from .act files found in specified directory
--createTests :: String -> String -> List -> TestTree
createTests name dir allExpFail fails testFunc = do
    actFiles <- findThings dir
    return $ testGroup name $ map (createTest allExpFail fails testFunc) actFiles

createTest allExpFail fails testFunc file = do
    let fileExpFail = elem fileBody fails
        expFail = if fileExpFail == True
                    then fileExpFail
                    else allExpFail
    failWrap (testFunc expFail) file expFail
  where (fileBody, fileExt) = splitExtension $ takeFileName file

createAutoTests name dir = do
    actFiles <- findThings dir
    return $ testGroup name $ map createAutoTest actFiles

createAutoTest file = do
    -- guesstimate how to run this test
    -- no suffix = compile and run test program and expect success (exit 0)
    -- __bf = build failure, expect acton to exit 1
    -- __rf = run failure: compile, run and expect exit 1
    let fileParts = splitOn "__" fileBody
        testExp   = if (length fileParts) == 2
                      then last fileParts
                      else ""
        testName  = if testExp == ""
                      then head fileParts
                      else (head fileParts) ++ " (" ++testExp ++ ")"
        testFunc  = case testExp of
                        "bf" -> testBuild ""
                        _    -> testBuildAndRunRepeat "" "" 2
        expRet    = case testExp of
                        "bf" -> (ExitFailure 1)
                        "rf" -> (ExitFailure 1)
                        _    -> ExitSuccess
    testCase testName $ testFunc expRet False file
  where (fileBody, fileExt) = splitExtension $ takeFileName file

createGoldenErrorAutoTests name dir opts = do
    actFiles <- findThings dir
    return $ testGroup name $ map (createGoldenErrorAutoTest dir opts) actFiles

createGoldenErrorAutoTest dir opts file = do
    let testName  = fileBody
        goldenFile = joinPath [dir, fileBody ++ ".golden"]
    goldenVsString testName goldenFile (getCompileError opts file)
  where (fileBody, fileExt) = splitExtension $ takeFileName file

getCompileError opts file = do
    (returnCode, cmdOut, cmdErr) <- buildThing opts file
    assertEqual "compile error retCode" (ExitFailure 1) returnCode
    return (LBS.pack (TestGolden.normalizeProgressTimings cmdOut))

findThings dir = do
    items <- listDirectory dir
    let absItems = map ((dir ++ "/") ++) items
        actFiles = catMaybes $ map filterActFile absItems
    projDirs <- catMaybes <$> mapM isActProj absItems
    return $ actFiles ++ projDirs
  where filterActFile file =
          case fileExt of
              ".act" -> Just file
              _ -> Nothing
          where (fileBody, fileExt) = splitExtension $ takeFileName file

isActProj dir = do
    isDir <- doesDirectoryExist dir
    if isDir
      then do
          let projectFiles = ["Build.act"]
          hasProjectFile <- or <$> mapM (\file -> doesFileExist $ dir ++ "/" ++ file) projectFiles
          hasSrcDir <- doesDirectoryExist $ dir ++ "/src"
          if hasProjectFile && hasSrcDir
            then return $ Just dir
            else return Nothing
      else return Nothing

failWrap testFunc thing True =
    expectFail $ testWrap testFunc thing
failWrap testFunc thing False =
    testWrap testFunc thing

testWrap testFunc thing =
    testCase fileBody $ testFunc thing
  where (fileBody, fileExt) = splitExtension $ takeFileName thing

cleanOut :: FilePath -> IO ()
cleanOut proj = removePathForcibly (proj </> "out") `catch` (\(_ :: IOException) -> return ())

-- The lines of the output of the C compiler that report an error. Zig lists
-- the warnings of a C file that fails to compile as errors too, and the
-- __init__ that the code generator writes for an actor holds a cast of self
-- whose value is unused, which clang warns about. Those lines are left out.
cErrorLines :: String -> [String]
cErrorLines = filter (\l -> ": error: " `isInfixOf` l && not ("expression result unused" `isInfixOf` l)) . lines

-- A project of the sources of test/project/<name> in a temporary directory:
-- passes its directory and an action that builds it
withCProject :: String -> (FilePath -> IO (ExitCode, String, String) -> IO a) -> IO a
withCProject name act = withSystemTempDirectory ("acton-" ++ name) $ \proj -> do
  acton <- canonicalizePath "../../dist/bin/acton"
  let src = "test/project" </> name </> "src"
  createDirectoryIfMissing True (proj </> "src")
  files <- listDirectory src
  forM_ files $ \file -> copyFile (src </> file) (proj </> "src" </> file)
  let fp = Fingerprint.formatFingerprint
             (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName name) 1)
  writeFile (proj </> "Build.act") $ unlines
    [ "name = \"" ++ name ++ "\""
    , "fingerprint = " ++ fp
    ]
  act proj (readCreateProcessWithExitCode (proc acton ["build", "--color", "never"]){ cwd = Just proj } "")

-- The project test/project/c_struct: passes its directory, the path of its C
-- extension and an action that builds it
withCStructProject :: (FilePath -> FilePath -> IO (ExitCode, String, String) -> IO a) -> IO a
withCStructProject act = withCProject "c_struct" $ \proj -> act proj (proj </> "src" </> "main.ext.c")

-- A project of the module fields, whose classes have field lists of one and
-- of two chunks, and of a parent and a subclass, in a temporary directory:
-- passes the path of the generated header of fields and an action that runs
-- acton with the given arguments in the project
withFieldListProject :: (FilePath -> ([String] -> IO (ExitCode, String, String)) -> IO a) -> IO a
withFieldListProject act = withSystemTempDirectory "acton-gc-field-list" $ \proj -> do
  actonExe <- canonicalizePath "../../dist/bin/acton"
  let fp = Fingerprint.formatFingerprint
             (Fingerprint.updateFingerprintPrefix
               (Fingerprint.fingerprintPrefixForName "gc_field_list") 1)
      build args = readCreateProcessWithExitCode (proc actonExe (args ++ ["--color", "never"])){ cwd = Just proj } ""
      ints from to = [ "    f" ++ show i ++ ": int" | i <- [from .. to :: Int] ]
      setInts from to = [ "        self.f" ++ show i ++ " = n" | i <- [from .. to :: Int] ]
  createDirectoryIfMissing True (proj </> "src")
  writeFile (proj </> "Build.act") $ unlines
    [ "name = \"gc_field_list\""
    , "fingerprint = " ++ fp
    ]
  writeFile (proj </> "src" </> "fields.act") $ unlines $
    [ "from std.fixedarray import FixedArray, filled"
    , ""
    , "class Holder:"
    , "    s: str"
    , "    n: int"
    , ""
    , "    def __init__(self, s: str, n: int):"
    , "        self.s = s"
    , "        self.n = n"
    , ""
    , "class Wide:"
    ] ++ ints 0 63 ++ ["    s: str"] ++ ints 64 68 ++
    [ ""
    , "    def __init__(self, s: str, n: int):"
    ] ++ setInts 0 63 ++ ["        self.s = s"] ++ setInts 64 68 ++
    [ ""
    , "class Vectored:"
    ] ++ ints 0 56 ++ ["    v: FixedArray[8, float]", "    z: int", "    s: str"] ++
    [ ""
    , "    def __init__(self, s: str, n: int):"
    ] ++ setInts 0 56 ++ ["        self.v = filled(0.5)", "        self.z = n", "        self.s = s"] ++
    [ ""
    , "class Parent:"
    , "    o: ?int"
    , "    p: str"
    , ""
    , "    def __init__(self, o: ?int, p: str):"
    , "        self.o = o"
    , "        self.p = p"
    , ""
    , "class Child(Parent):"
    , "    s: str"
    , "    n: int"
    , ""
    , "    def __init__(self, o: ?int, p: str):"
    , "        Parent.__init__(self, o, p)"
    , "        self.s = p"
    , "        self.n = 1"
    , ""
    , "actor main(env):"
    , "    action def __startup__():"
    , "        h = Holder(\"h\", 1)"
    , "        w = Wide(\"w\", 2)"
    , "        v = Vectored(\"v\", 3)"
    , "        c = Child(4, \"c\")"
    , "        env.exit(0 if h.n == 1 and w.f68 == 2 and v.f56 == 3 and v.v[7] == 0.5 and v.s == \"v\" and c.o == 4 and c.s == \"c\" else 1)"
    ]
  act (proj </> "out" </> "types" </> "gc_field_list" </> "fields.h") build

-- Actual test functions
-- expRet refers to the return code of acton
testBuild opts expRet expFail thing = do
    testBuildThing opts expRet expFail thing

-- expFail & expRet refers to the acton program, we always assume compilation
-- with acton succeeds

testBuildAndRun buildOpts runOpts expRet expFail thing =
    testBuildAndRunRepeat buildOpts runOpts 1 expRet expFail thing

testBuildAndRunRepeat buildOpts runOpts numRuns expRet expFail thing = do
    testBuildThing buildOpts ExitSuccess False thing
    replicateM_ numRuns $ do
        (returnCode, cmdOut, cmdErr) <- runThing runOpts thing
        when (expFail == False && returnCode /= expRet) $
            putStrLn("\nERROR: when running application " ++ thing ++
                     ", the return code (" ++ show returnCode ++
                     ") not as expected (" ++ show expRet ++
                     ")\nSTDOUT:\n" ++ cmdOut ++ "STDERR:\n" ++ cmdErr)
        assertEqual ("application should return " ++ show expRet) expRet returnCode
--    (returnCode, cmdOut, cmdErr) <- runThing runOpts thing
--    iff (expFail == False && returnCode /= expRet) (
--        putStrLn("\nERROR: when running application " ++ thing ++ ", the return code (" ++ (show returnCode) ++ ") not as expected (" ++ (show expRet) ++ ")\nSTDOUT:\n" ++ cmdOut ++ "STDERR:\n" ++ cmdErr)
--        )
--    assertEqual ("application should return " ++ (show expRet)) expRet returnCode

buildAndRun :: String -> String -> FilePath -> IO (ExitCode, String, String)
buildAndRun buildOpts runOpts thing = do
    buildThing buildOpts thing
    (returnCode, cmdOut, cmdErr) <- runThing runOpts thing
    return (returnCode, cmdOut, cmdErr)

-- The numbers that the RTS mon output shows for each worker, by worker id.
-- A program run with --rts-mon-on-exit prints that output as the last line
-- of its stdout.
monWorkers :: String -> Either String (M.Map String (M.Map String Integer))
monWorkers out = do
    root <- Ae.eitherDecode (LBS.pack (last ("" : lines out)))
    case Ae.fromJSON <$> M.lookup "wt" (root :: M.Map String Ae.Value) of
        Just (Ae.Success workers) -> Right (M.map (M.mapMaybe number) workers)
        _ -> Left "no worker statistics (wt)"
  where
    number v = case Ae.fromJSON v of
        Ae.Success n -> Just n
        Ae.Error _   -> Nothing

-- Lines that take more than one 64 KiB read
stdinInput :: String
stdinInput = concatMap (\i -> "line " ++ show i ++ "\n") [1 .. 20000 :: Int]

-- Run a shell command in test/rts with the given input on its stdin
runWithStdin :: String -> String -> IO (ExitCode, String, String)
runWithStdin cmd input =
    readCreateProcessWithExitCode (shell cmd){ cwd = Just "../../test/rts" } input

-- A run of a stdin test program in test/rts exits 0 when stdin ends, writes
-- exactly the expected output and logs no error. A failure shows
-- the lengths of the expected and the actual output, not the bytes.
assertStdinCopied :: String -> String -> (ExitCode, String, String) -> Assertion
assertStdinCopied what expected (returnCode, cmdOut, cmdErr) = do
    assertEqual (what ++ ": " ++ cmdErr) ExitSuccess returnCode
    assertBool (what ++ ": " ++ show (length expected) ++ " bytes expected, "
                ++ show (length cmdOut) ++ " bytes out")
               (cmdOut == expected)
    assertBool (what ++ ": logged an error:\n" ++ cmdErr)
               (not (" ERROR " `isInfixOf` cmdErr))

-- when in a project, expect the binary to be named the same as the project
-- without our ending, like __bf. For example, if the project is
-- import_actor__bf, then we will run ./import_actor in
-- import_actor__bf/rel/bin
runThing opts thing = do
    twd <- canonicalizePath $ takeDirectory thing
    isProj <- doesDirectoryExist thing
    projBinPath <- canonicalizePath $ thing ++ "/out/bin"
    let wd = if isProj then projBinPath else twd
    let exe = if isProj then binName else fileBody
    (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc ("./" ++ exe) (words opts)){ cwd = Just wd } ""
    cmdErr' <- dropCheckerLines returnCode cmdErr
    return (returnCode, cmdOut, cmdErr')
  where (fileBody, fileExt) = splitExtension $ takeFileName thing
        fileParts = splitOn "__" fileBody
        binName = head fileParts

-- runThing for a single file, with stdout and stderr read as bytes and not
-- decoded, for programs whose output is not valid UTF-8
runThingBytes opts thing = do
    wd <- canonicalizePath $ takeDirectory thing
    withSystemTempDirectory "acton-run" $ \tmp -> do
        let inPath  = tmp </> "stdin"
            outPath = tmp </> "stdout"
            errPath = tmp </> "stderr"
        writeFile inPath ""
        returnCode <- withBinaryFile inPath ReadMode $ \hIn ->
                      withBinaryFile outPath WriteMode $ \hOut ->
                      withBinaryFile errPath WriteMode $ \hErr -> do
                          (_, _, _, ph) <- createProcess (proc ("./" ++ takeBaseName thing) (words opts))
                                               { cwd = Just wd, std_in = UseHandle hIn, std_out = UseHandle hOut, std_err = UseHandle hErr }
                          waitForProcess ph
        cmdOut <- BS.readFile outPath
        cmdErr <- BS.readFile errPath >>= dropCheckerLinesBytes returnCode
        return (returnCode, cmdOut, cmdErr)

-- In the write barrier's checker mode (ACTON_GC_CHECK=1) the collector of a
-- program writes lines of its own to stderr: a line after a collection whose
-- check was incomplete, and its reports before it exits with status 70. A
-- store without its barrier fails a test through that exit status, so the
-- stderr the tests compare is taken without these lines. After exit status 70
-- they stay, so that the output of the failed test shows the report.
checkerLinePrefixes :: [String]
checkerLinePrefixes = ["WBVERIFY ", "GC_WBAR_VERIFY: "]

checkerMode :: IO Bool
checkerMode = do
    v <- lookupEnv "ACTON_GC_CHECK"
    return $ maybe False (\s -> s /= "" && s /= "0") v

dropCheckerLines :: ExitCode -> String -> IO String
dropCheckerLines code err = do
    check <- checkerMode
    let ls = lines err
        isChecker l = any (`isPrefixOf` l) checkerLinePrefixes
    return $ if check && code /= ExitFailure 70 && any isChecker ls
               then unlines (filter (not . isChecker) ls)
               else err

dropCheckerLinesBytes :: ExitCode -> BS.ByteString -> IO BS.ByteString
dropCheckerLinesBytes code err = do
    check <- checkerMode
    let ls = BC.lines err
        isChecker l = any (`BC.isPrefixOf` l) (map BC.pack checkerLinePrefixes)
    return $ if check && code /= ExitFailure 70 && any isChecker ls
               then BC.unlines (filter (not . isChecker) ls)
               else err


testBuildThing opts expRet expFail thing = do
    (returnCode, cmdOut, cmdErr) <- buildThing opts thing
    iff (expFail == False && returnCode /= expRet) (
        putStrLn("\nERROR: when building " ++ thing ++ ", acton returned code (" ++ (show returnCode) ++ ") not as expected (" ++ (show expRet) ++ ")\nSTDOUT:\n" ++ cmdOut ++ "STDERR:\n" ++ cmdErr)
        )
    assertEqual ("acton should return " ++ (show expRet)) expRet returnCode


buildThing opts thing = do
    actonExe <- canonicalizePath "../../dist/bin/acton"
    proj <- doesDirectoryExist thing
    projPath <- canonicalizePath thing
    curDir <- getCurrentDirectory
    let wd = if proj then projPath else curDir
        args0 = if proj then ["build"] else [thing]
        args  = args0 ++ words opts
    (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe args){ cwd = Just wd } ""
    return (returnCode, cmdOut, cmdErr)


-- Whether a program has the name of the shared library of base, which it loads
loadsSharedBase program = any ((`BS.isInfixOf` program) . BC.pack) ["libActon.dylib", "libActon.so"]

runActon opts expRet expFail proj = do
    actonExe <- canonicalizePath "../../dist/bin/acton"
    projPath <- canonicalizePath proj
    (returnCode, cmdOut, cmdErr) <- readCreateProcessWithExitCode (proc actonExe (words opts)){ cwd = Just projPath } ""
    iff (expFail == False && returnCode /= expRet) (
        putStrLn("\nERROR: when running acton " ++ opts ++ ", acton returned code (" ++ (show returnCode) ++ ") not as expected (" ++ (show expRet) ++ ")\nSTDOUT:\n" ++ cmdOut ++ "STDERR:\n" ++ cmdErr)
        )
    assertEqual ("acton should return " ++ (show expRet)) expRet returnCode


iff True m                      = m >> return ()
iff False _                     = return ()
