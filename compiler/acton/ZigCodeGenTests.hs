module ZigCodeGenTests (zigCodeGenTests) where

import Control.Monad (forM_, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum, isDigit)
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import System.Directory
import System.Environment (getEnvironment)
import System.Exit
import System.FilePath
import System.IO.Temp (withSystemTempDirectory)
import System.Process
import Test.Tasty
import Test.Tasty.HUnit

import qualified Acton.Fingerprint as Fingerprint

zigCodeGenTests :: TestTree
zigCodeGenTests = testGroup "Zig code generation"
  [ testCase "backend transitions preserve stable ABI inputs and refresh Zig bodies" $
      withProject $ \acton project -> do
        let output = project </> "out/types/zig_codegen/main"
            source = project </> "src/main.act"
            build args = do
              (code, out, err) <- runBuild acton project args
              assertEqual (out ++ err) ExitSuccess code
            readZig = BS.readFile (output <.> "zig")
            contains text bytes = BC.pack text `BS.isInfixOf` bytes
            stableInputs = [output <.> "h", output <.> "h.zig", output <.> "native.c"]
            hashHeader = take 1 . drop 4 . BC.words . BC.takeWhile (/= '\n')
            snapshot path = (,) <$> BS.readFile path <*> getModificationTime path
        build usingC
        assertBool "C output exists" =<< doesFileExist (output <.> "c")
        forM_ ["zig", "h.zig", "native.c"] $ \ext ->
          assertBool ("C code generation writes no ." ++ ext) . not =<< doesFileExist (output <.> ext)
        build []
        first <- readZig
        assertBool "Zig code generation emits actual Zig definitions" (contains "@export(" first)
        assertBool "the Zig contains the first body" (contains "first-body" first)
        assertEqual "pure Acton has an empty native bridge" BS.empty . BC.drop 1 . BC.dropWhile (/= '\n') =<< BS.readFile (output <.> "native.c")
        -- Give unchanged inputs an unmistakable timestamp, independent of the
        -- filesystem's timestamp resolution or how quickly the builds finish.
        forM_ stableInputs $ \path -> setModificationTime path (posixSecondsToUTCTime 946684800)
        before <- mapM snapshot stableInputs
        writeFile source (program "second-longer-body")
        build []
        second <- readZig
        assertBool "body edit refreshes the Zig implementation" (first /= second && contains "second-longer-body" second)
        after <- mapM snapshot stableInputs
        forM_ (zip3 stableInputs before after) $ \(path, (oldContent, oldTime), (newContent, newTime)) -> do
          assertEqual (takeFileName path ++ " content remains unchanged") oldContent newContent
          assertEqual (takeFileName path ++ " modification time remains unchanged") oldTime newTime
        writeFile source (program "third-body-written-while-using-C")
        build usingC
        assertEqual "C compilation leaves the previous Zig artifact in place" second =<< readZig
        c <- BS.readFile (output <.> "c")
        assertBool "C compilation includes the source edit" (contains "third-body-written-while-using-C" c)
        build []
        third <- readZig
        assertBool "returning to Zig regenerates its stale implementation"
          (second /= third && contains "third-body-written-while-using-C" third)
        assertEqual "both backend artifacts carry the current implementation hash"
          (hashHeader c) (hashHeader third)
  , testCase "the line map has the place in the source of each statement" $
      withProject $ \acton project -> do
        let output = project </> "out/types/zig_codegen/main.zig"
            source = project </> "src/main.act"
            generate args = do
              (code, out, err) <- runBuild acton project args
              assertEqual (out ++ err) ExitSuccess code
            -- The lines of the Zig file that have a number between 1000 and
            -- 1999, which no two lines of the source share, with that number
            -- and the line of the source that the map has for them
            marked = do
              zig <- lines . T.unpack . T.decodeUtf8 <$> BS.readFile output
              path : places <- lines <$> readFile (output ++ ".lines")
              text <- lines . T.unpack . T.decodeUtf8 <$> BS.readFile (takeDirectory output </> path)
              assertEqual "the map has a place for each line" (length zig) (length places)
              return [ (marker, text !! (read (takeWhile (/= ':') place) - 1))
                     | (l, place) <- zip zig places, marker <- markers l ]
            markers l = [ w | w@['1',_,_,_] <- words (map (\c -> if isAlphaNum c || c == '_' then c else ' ') l), all isDigit w ]
            check = do
              found <- marked
              assertEqual "every marker of the source is in the Zig file"
                (map show [1000 .. 1000 + length (nub (map fst found)) - 1]) (sort (nub (map fst found)))
              assertBool "the source has at least twelve markers" (length (nub (map fst found)) >= 12)
              forM_ found $ \(marker, l) ->
                assertBool (marker ++ " comes from: " ++ l) (marker `elem` markers l)
        BS.writeFile source (T.encodeUtf8 (T.pack placesProgram))
        generate []
        check
        -- A comment moves what follows, and nothing else tells
        BS.writeFile source (T.encodeUtf8 (T.pack ("# \229\228\246\n\n" ++ placesProgram)))
        generate []
        check
        generate ["--dbg-no-lines"]
        assertBool "no map without the lines of the source" . not =<< doesFileExist (output ++ ".lines")
        generate []
        check
  , testCase "native bridge inputs stay stable across Acton body edits" $
      withProject $ \acton project -> do
        let output = project </> "out/types/zig_codegen/main"
            source = project </> "src/main.act"
            stableInputs = [output <.> "h", output <.> "h.zig", output <.> "native.c"]
            snapshot path = (,) <$> BS.readFile path <*> getModificationTime path
            build = do
              (code, out, err) <- runBuild acton project []
              assertEqual (out ++ err) ExitSuccess code
        writeFile source (nativeProgram "first-native-body")
        writeFile (project </> "src/main.ext.c") $ unlines
          [ "#include \"out/types/zig_codegen/main.h\""
          , "B_str zig_codegenQ_mainQ_native_value(void) {"
          , "    return actStrFromCString(\"native\");"
          , "}"
          ]
        build
        first <- BS.readFile (output <.> "zig")
        bridge <- BS.readFile (output <.> "native.c")
        assertBool "native bridge includes the module header"
          (BC.pack "out/types/zig_codegen/main.h" `BS.isInfixOf` bridge)
        assertBool "native bridge includes the C implementation"
          (BC.pack "src/main.ext.c" `BS.isInfixOf` bridge)
        forM_ stableInputs $ \path -> setModificationTime path (posixSecondsToUTCTime 946684800)
        before <- mapM snapshot stableInputs
        writeFile source (nativeProgram "second-native-body")
        build
        second <- BS.readFile (output <.> "zig")
        assertBool "Acton implementation changed"
          (first /= second && BC.pack "second-native-body" `BS.isInfixOf` second)
        after <- mapM snapshot stableInputs
        forM_ (zip3 stableInputs before after) $ \(path, old, new) ->
          assertEqual (takeFileName path ++ " bytes and modification time remain unchanged") old new
  , testCase "fixtures produce the same output with Zig as with C" $
      withProject $ \acton project -> do
        fixtures <- canonicalizePath "../../test/zig_codegen/cases"
        let common = ["arithmetic", "bounded_division", "boxed_try", "parity",
                      "optional_fields", "optional_consumer", "field_barriers", "iterators", "own_iterators",
                      "slices", "large_class", "shadowed_names", "vector_field", "member_names", "override_types", "override_consumer"]
            copyCase name = copyFile (fixtures </> name <.> "act") (project </> "src" </> name <.> "act")
            run = runCases acton project fixtures
        removeFile (project </> "src/main.act")
        mapM_ copyCase common
        run "C" usingC common
        -- The layout of a class of native_layout is in its .ext.zig, which
        -- generated C would need in a header as well.
        let layouts = ["native_layout", "native_consumer", "native_fields"]
        mapM_ copyCase layouts
        copyFile (fixtures </> "native_layout.ext.zig") (project </> "src/native_layout.ext.zig")
        run "Zig" [] (layouts ++ common)
  , testCase "a class layout written in C is refused" $
      withProject $ \acton project -> do
        -- The build stops with a message that names the class and says where
        -- its layout belongs.
        writeFile (project </> "src/main.act") $ unlines
          [ "class Native(object):"
          , "    value: int"
          , "    def __init__(self, value: int):"
          , "        NotImplemented"
          , "actor main(env):"
          , "    action def __startup__():"
          , "        print(Native(1).value)"
          , "        env.exit(0)"
          ]
        writeFile (project </> "src/main.ext.c") "void zig_codegenQ_mainQ___ext_init__(void) {}\n"
        (code, out, err) <- readCreateProcessWithExitCode
          (proc acton ["build", "--color", "never"]) { cwd = Just project } ""
        assertBool ("the build fails\n" ++ out ++ err) (code /= ExitSuccess)
        assertBool ("the message names the class and .ext.zig\n" ++ out ++ err)
          ("the layout of class Native is written in C: it belongs in Zig, in the .ext.zig of its module" `isInfixOf` (out ++ err))
  , testCase "a class layout in an .ext.zig starts with the attributes and has no subclasses" $
      withProject $ \acton project -> do
        fixtures <- canonicalizePath "../../test/zig_codegen/cases"
        act <- readFile (fixtures </> "native_layout.act")
        zig <- readFile (fixtures </> "native_layout.ext.zig")
        let source = project </> "src"
            fields = ["    value: i64,", "    private_payload: i64,"]
            swapped = T.replace (T.pack (unlines fields)) (T.pack (unlines (reverse fields))) (T.pack zig)
            classes = unlines (takeWhile (/= "actor main(env):") (lines act))
        assertBool "the fixture has the two fields" (swapped /= T.pack zig)
        writeFile (source </> "native_layout.act") classes
        writeFile (source </> "native_layout.ext.zig") zig
        writeFile (source </> "swapped.act") (classes ++ unlines
          [ "class Near(Native):"
          , "    def twice(self) -> int:"
          , "        return self.value * 2"
          ])
        writeFile (source </> "swapped.ext.zig") (T.unpack (T.replace (T.pack "native_layout") (T.pack "swapped") swapped))
        writeFile (source </> "main.act") $ unlines
          [ "import native_layout"
          , "import swapped"
          , "class Far(native_layout.Native):"
          , "    def twice(self) -> int:"
          , "        return self.value * 2"
          , "actor main(env):"
          , "    action def __startup__():"
          , "        print(Far(1).twice() + swapped.Near(1).twice())"
          , "        env.exit(0)"
          ]
        (code, out, err) <- readCreateProcessWithExitCode
          (proc acton ["build", "--color", "never"]) { cwd = Just project } ""
        assertBool ("the build fails\n" ++ out ++ err) (code /= ExitSuccess)
        forM_ [ "Native does not start with the attributes of its class in Acton"
              , "class Near subclasses zig_codegen.swapped.Native, whose struct is in the .ext.zig of its module: such a class cannot be subclassed"
              , "class Far subclasses zig_codegen.native_layout.Native, whose struct is in the .ext.zig of its module: such a class cannot be subclassed"
              ] $ \message ->
          assertBool ("the build says: " ++ message ++ "\n" ++ out ++ err) (message `isInfixOf` (out ++ err))
  , testCase "isinstance on scalars without a class walk" $ do
      zig <- zigOf "regression_auto" "scalar_isinstance"
      assertEqual "class walks in the generated Zig" [] (filter ("rt.isinstance(" `isInfixOf`) (lines zig))
  , testCase "counted ranges resolve optional stops before entering the loop" $ do
      zig <- zigOf "core_lang_auto" "counted_range"
      let body name = unlines $ takeWhile (/= "}") $ dropWhile (not . isPrefixOf ("fn " ++ name ++ "(")) (lines zig)
          runtimeRange = "_range_storage"
      forM_ ["optional_bounds", "optional_stride", "varying_stop"] $ \name -> do
        assertBool (name ++ " counts integers") (any (`isInfixOf` body name) ["G_counter: u64", "_range = rt.bounds("])
        assertBool (name ++ " has no range object") (not (runtimeRange `isInfixOf` body name))
      assertBool "dynamic steps retain the runtime iterator" (runtimeRange `isInfixOf` body "dynamic_step")
  , testCase "integer dict keys stay raw for known keys and private loops" $ do
      zig <- zigOf "builtins_auto" "dict_int_keys"
      let bodyAt indent name = unlines $ takeWhile (/= indent ++ "}") $
            dropWhile (not . isPrefixOf (indent ++ "fn " ++ name ++ "(")) (lines zig)
          body = bodyAt ""
      forM_ ["get", "getitem", "setitem", "contains", "pop", "setdefault", "delitem"] $ \op ->
        assertBool ("integer key for " ++ op) (("rt.B_dict_i64_" ++ op ++ "(") `isInfixOf` body "exercise")
      assertBool "a polymorphic store retains boxed keys" ("B.dict.setitem(d, k, v)" `isInfixOf` body "store")
      assertBool "the synchronous loop uses automatic storage" ("rt.dictD_U_keys_init(" `isInfixOf` body "keys")
      forM_ ["keys", "exercise"] $ \name ->
        assertBool (name ++ " reads raw integer keys") ("rt.dictIntNext(" `isInfixOf` body name)
      assertBool "the actor loop reads raw integer keys"
        ("rt.dictIntNext(" `isInfixOf` bodyAt "    " "__startup__G_local")
  , testCase "only a loop's own iterator over a list skips dispatch" $ do
      zig <- zigOf "zig_codegen/cases" "iterators"
      let body name = unlines $ takeWhile (/= "}") $ dropWhile (not . isPrefixOf ("fn " ++ name ++ "(")) (lines zig)
          own = "rt.ListIterator = .init("
          dispatch = "rt.next("
      forM_ ["joined", "in_try"] $ \name -> do
        assertBool (name ++ " has an iterator of its own") (own `isInfixOf` body name)
        assertBool (name ++ " needs no dispatch") (not (dispatch `isInfixOf` body name))
      assertBool "list[int] yields a raw integer" (".nextNumber(i64)" `isInfixOf` body "growing")
      assertBool "a numeric append takes a raw integer" ("rt.appendListNumber(i64," `isInfixOf` body "growing")
      assertBool "numeric indexing uses the checked reader" ("rt.readListNumber(i64," `isInfixOf` body "in_try")
      forM_ ["generic", "named"] $ \name -> do
        assertBool (name ++ " has no iterator of its own") (not (own `isInfixOf` body name))
        assertBool (name ++ " dispatches") (any (`isInfixOf` body name) [dispatch, "__next__"])
  , testCase "loops over arrays of floats have a fast version" $ do
      -- What the fast version of each function has. The loop as it is written
      -- comes after it, with a check of every index.
      let checked = "rt.arrayD_U__setitem_float("
          sums = "rt.reduceRows(f64, 0.0,"
          panels = "rt.reducePanels(f64, 0.0,"
          fused = "@mulAdd(f64,"
          matrixUnit = "rt.tryProduct("
          slow = "break :fast;"
      forM_
        [ ("pointwise", checked,
            [ ("combine", [slow, "|*dst_item, a_item, b_item, c_item|"], ["_floats[", "rt.reduce"])
            , ("weighted", [slow, "|*y_item, x_item|"], [])
            , ("shifted", [], [slow])
            , ("changing", [], [slow]) ])
        , ("nested_arrays", checked,
            [ ("product", [slow, sums], [matrixUnit, fused])
            , ("seeded_sum", ["rt.reduceRows(f64, 3.25,"], [matrixUnit])
            , ("distances", [panels], [sums])
            , ("weighted_distances", ["rt.reducePanels(f64, 3.25,"], [sums])
            , ("padded_product", ["_floats["], ["rt.reduce"])
            , ("convolution", ["_floats["], ["rt.reduce"])
            , ("recurrence", [], ["rt.reduce"]) ])
        , ("fused_reductions", checked,
            [ ("product", [sums, matrixUnit, fused], [])
            , ("ordinary", [sums], [matrixUnit, fused])
            , ("row_dots", [panels, fused], [sums])
            , ("unrelated", [], ["rt.reduce"])
            , ("recurrence", [], ["rt.reduce"]) ])
        , ("matrix_product", checked,
            [ ("strided", [sums, matrixUnit], [])
            , ("seeded", ["rt.reduceRows(f64,"], [matrixUnit])
            , ("shifted", [sums], [matrixUnit]) ])
        , ("dense_matrix", "matrix.set_float(",
            [ ("product", ["!rt.isDense(a,", sums, matrixUnit, fused], [])
            , ("ordinary", ["!rt.isDense(a,", sums], [fused]) ])
        , ("vector_reductions", "rt.arrayD_U__getitem_float(",
            [ ("dot", [slow, "rt.orderedDot(false,"], [])
            , ("fused_dot", [slow, "rt.orderedDot(true,"], [])
            , ("matvec", [slow, "rt.orderedRows(false,"], [])
            , ("fused_matvec", [slow, "rt.orderedRows(true,"], [])
            , ("recurrence", [], ["rt.ordered"]) ])
        ] $ \(program', original, functions) -> do
          zig <- zigOf "core_lang_auto" program'
          forM_ functions $ \(name, present, absent) -> do
            let body = unlines $ takeWhile (/= "}") $ dropWhile (not . isPrefixOf ("fn " ++ name ++ "(")) (lines zig)
                has text = text `isInfixOf` body
            forM_ (original : present) $ \text -> assertBool (program' ++ "." ++ name ++ " has " ++ text ++ "\n" ++ body) (has text)
            forM_ absent $ \text -> assertBool (program' ++ "." ++ name ++ " has no " ++ text ++ "\n" ++ body) (not (has text))
  ]

usingC :: [String]
usingC = ["--c-codegen"]

-- | The Zig generated for a program of a directory of test programs.
zigOf :: String -> String -> IO String
zigOf dir name = withSystemTempDirectory "acton-zig-of" $ \tmp -> do
  acton <- canonicalizePath "../../dist/bin/acton"
  let src = tmp </> name <.> "act"
  copyFile ("../../test" </> dir </> name <.> "act") src
  (code, _, err) <- readCreateProcessWithExitCode
    (proc acton [src, "--quiet", "--skip-build", "--no-dbp", "--tempdir", tmp </> "gen"]) ""
  assertEqual ("Zig generation should succeed:\n" ++ err) ExitSuccess code
  zig <- readFile (tmp </> "gen/out/types" </> name <.> "zig")
  length zig `seq` return zig

-- | Build the fixture project with the options 'args', then run the programs
-- 'modules' in the write barrier's checker mode and compare their output with
-- that of their fixture.
runCases :: FilePath -> FilePath -> FilePath -> String -> [String] -> [String] -> IO ()
runCases acton project fixtures label args modules = do
  (code, out, err) <- readCreateProcessWithExitCode
    (proc acton (["build", "--debug", "--jobs", "1", "--color", "never"] ++ args))
      { cwd = Just project } ""
  assertEqual (label ++ " build\n" ++ out ++ err) ExitSuccess code
  forM_ modules $ \name -> do
    when (args /= usingC) $ do
      implementation <- BS.readFile (project </> "out/types/zig_codegen" </> name <.> "zig")
      assertBool (label ++ ": " ++ name ++ " must compile its Zig implementation")
        (BC.pack "@export(" `BS.isInfixOf` implementation)
    expected <- readFile (fixtures </> name <.> "stdout")
    environment <- getEnvironment
    (runCode, actual, runErr) <- readCreateProcessWithExitCode
      (proc (project </> "out/bin" </> name) []) { env = Just (("ACTON_GC_CHECK", "1") : environment) } ""
    assertEqual (label ++ " " ++ name ++ " runtime\n" ++ runErr) ExitSuccess runCode
    assertEqual (label ++ " " ++ name ++ " output") expected actual

runBuild :: FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
runBuild acton project args = readCreateProcessWithExitCode
  (proc acton (["build", "--skip-build", "--jobs", "1", "--color", "never"] ++ args))
    { cwd = Just project } ""

withProject :: (FilePath -> FilePath -> IO ()) -> IO ()
withProject action = withSystemTempDirectory "acton-zig-codegen" $ \project -> do
  acton <- canonicalizePath "../../dist/bin/acton"
  let name = "zig_codegen"
      fingerprint = Fingerprint.formatFingerprint
        (Fingerprint.updateFingerprintPrefix (Fingerprint.fingerprintPrefixForName name) 1)
  createDirectory (project </> "src")
  writeFile (project </> "Build.act") $ unlines
    ["name = " ++ show name, "fingerprint = " ++ fingerprint]
  writeFile (project </> "src/main.act") (program "first-body")
  action acton project

program :: String -> String
program message = unlines
  [ "def answer() -> str:"
  , "    return " ++ show message
  , "actor main(env):"
  , "    action def __startup__():"
  , "        print(answer())"
  , "        env.exit(0)"
  ]

-- | A program with a marker on most of its lines, among them those that the
-- compiler rewrites: changes of an actor's state, awaited calls, loops, tries
-- and results that need a variable.
placesProgram :: String
placesProgram = unlines
  [ "# r\228ksm\246rg\229s"
  , "START = [1000]"
  , "def longer(xs: list[int]) -> int:"
  , "    total = 1001"
  , "    for x in xs + [1002]:"
  , "        if x > 1003:"
  , "            total += 1004"
  , "    try:"
  , "        total //= len(xs) + 1005"
  , "    except ZeroDivisionError:"
  , "        return 1006"
  , "    return total + len([1007])"
  , "actor Counter():"
  , "    var count = 1008"
  , "    def add(n: int) -> int:"
  , "        count += n * 1009"
  , "        return count + 1010"
  , "actor main(env):"
  , "    counter = Counter()"
  , "    action def __startup__():"
  , "        print(longer(START), 1011)"
  , "        got = counter.add(1012)"
  , "        while got > 1013:"
  , "            got = counter.add(got - 1014)"
  , "        after 1015: env.exit(0)"
  ]

nativeProgram :: String -> String
nativeProgram message = unlines
  [ "def native_value() -> str:"
  , "    NotImplemented"
  , "def answer() -> str:"
  , "    return " ++ show message
  , "actor main(env):"
  , "    action def __startup__():"
  , "        print(native_value(), answer())"
  , "        env.exit(0)"
  ]
