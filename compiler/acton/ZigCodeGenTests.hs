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
  [ testCase "an edit of a body changes the Zig and leaves the other files alone" $
      withProject $ \acton project -> do
        let output = project </> "out/types/zig_codegen/main"
            source = project </> "src/main.act"
            build = do
              (code, out, err) <- runBuild acton project []
              assertEqual (out ++ err) ExitSuccess code
            readZig = BS.readFile (output <.> "zig")
            contains text bytes = BC.pack text `BS.isInfixOf` bytes
            others = [output <.> "h", output <.> "h.zig", output <.> "native.c"]
            snapshot path = (,) <$> BS.readFile path <*> getModificationTime path
        build
        first <- readZig
        assertBool "the Zig exports its definitions" (contains "@export(" first)
        assertBool "the Zig contains the first body" (contains "first-body" first)
        assertEqual "pure Acton has an empty native bridge" BS.empty . BC.drop 1 . BC.dropWhile (/= '\n') =<< BS.readFile (output <.> "native.c")
        -- Give unchanged files an unmistakable timestamp, independent of the
        -- filesystem's timestamp resolution or how quickly the builds finish.
        forM_ others $ \path -> setModificationTime path (posixSecondsToUTCTime 946684800)
        before <- mapM snapshot others
        writeFile source (program "second-longer-body")
        build
        second <- readZig
        assertBool "the edit changes the Zig" (first /= second && contains "second-longer-body" second)
        after <- mapM snapshot others
        forM_ (zip3 others before after) $ \(path, (oldContent, oldTime), (newContent, newTime)) -> do
          assertEqual (takeFileName path ++ " content remains unchanged") oldContent newContent
          assertEqual (takeFileName path ++ " modification time remains unchanged") oldTime newTime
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
  , testCase "fixtures produce their expected output" $
      withProject $ \acton project -> do
        fixtures <- canonicalizePath "../../test/zig_codegen/cases"
        let modules = ["arithmetic", "bounded_division", "boxed_try", "parity",
                       "optional_fields", "optional_consumer", "field_barriers", "iterators", "own_iterators",
                       "slices", "large_class", "shadowed_names", "vector_field", "member_names", "override_types", "override_consumer",
                       "native_layout", "native_consumer", "native_fields"]
        removeFile (project </> "src/main.act")
        forM_ ("native_layout.ext.zig" : map (<.> "act") modules) $ \file ->
          copyFile (fixtures </> file) (project </> "src" </> file)
        runCases acton project fixtures modules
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
  , testCase "only a failed check creates what its message needs" $ do
      zig <- zigOf "regression_auto" "show_bool_slots"
      let (passed, failed) = break ("if (" `isInfixOf`) (lines (zigBody zig "conditional_raise"))
      assertBool "the failed check shows its value with the Show of Detail"
        (any (\l -> "rt.exceptionShow(ShowD_Detail.new(" `isInfixOf` l) failed)
      assertEqual "objects created before the check" [] (filter (".new(" `isInfixOf`) passed)
  , testCase "a lookup passes the Show of its keys on to KeyError" $
      checkZig "regression_auto" "keyerror_show"
        [ ("direct_lookup", ["B.dict.getitem(d, key, W_ShowD_K)"], [".new(", dispatch, "B.Mapping"])
        , ("frozen_lookup", ["B.idict.getitem(d, key, W_ShowD_K)"], [".new(", dispatch, "B.IMapping"])
        , ("generic_lookup", [".class.__getitem__.?("], []) ]
  , testCase "Show and Bool of known types box nothing and call no witness" $
      checkZig "regression_auto" "show_bool_conversions" $
        [ (name, [], [".box(", ".new(", dispatch]) | name <- ["raw_int", "raw_float", "raw_str"] ] ++
        [ ("raw_tuple", ["B.tuple_bool("], [".box(", ".new(", dispatch])
        , ("raw_dict", ["B.dict.bool("], [".box(", ".new(", dispatch])
        , ("inherited_display", ["B.valueD___str__("], [])
        , ("truth", [".class.__bool__.?("], []) ]
  , testCase "Show and Bool of scalars are static witnesses" $ do
      let scalars = ["int", "i32", "i16", "i8", "u64", "u32", "u16", "u8", "u1", "bigint", "float", "bool", "complex",
                     "str", "bytes", "bytearray", "slice", "range", "hasher", "bitarray", "bitset"]
      forM_ [("show_bool_builtins", scalars), ("show_bool_inherited_defaults", ["value", "object"])] $ \(program', types) -> do
        zig <- zigOf "regression_auto" program'
        forM_ [ "B." ++ protocol ++ "_" ++ t | protocol <- ["ShowD", "BoolD"], t <- types ] $ \witness -> do
          assertBool (program' ++ " uses the static " ++ witness) ((witness ++ ".witness") `isInfixOf` zig)
          assertBool (program' ++ " creates no " ++ witness) (not ((witness ++ ".new(") `isInfixOf` zig))
  , testCase "len and append call the function of a known type" $
      checkZig "regression_auto" "builtin_len_append" $
        [ (name, [function ++ "("], ["B.len(", dispatch])
        | (name, function) <-
            [ ("list_length", "B.list.len"), ("ilist_length", "B.ilist.len")
            , ("dict_length", "rt.dictD_U__len"), ("idict_length", "rt.idictD_U__len")
            , ("set_length", "rt.setD_U__len"), ("iset_length", "rt.isetD_U__len")
            , ("str_length", "B.str.len"), ("bytes_length", "B.bytes.len")
            , ("bytearray_length", "B.bytearray.len"), ("bitset_length", "rt.bitsetD_U__len")
            , ("array_length", "rt.arrayD_U__len"), ("bitarray_length", "rt.bitarrayD_U__len")
            , ("append_value", "B.list.append") ] ] ++
        [ ("generic_length", ["B.len("], []), ("generic_append", [".class.append.?("], []) ]
  , testCase "operators on str call its functions" $
      checkZig "regression_auto" "builtin_str_ops" $
        [ (name, [function ++ "("], ["witness", dispatch])
        | (name, function) <-
            [ ("string_equal", "B.str.eq"), ("string_not_equal", "!B.str.eq")
            , ("string_concat", "B.str.add"), ("string_iadd", "B.str.add") ] ] ++
        [ (name, [".class." ++ method ++ ".?("], [])
        | (name, method) <- [ ("generic_equal", "__eq__"), ("generic_not_equal", "__ne__")
                            , ("generic_concat", "__add__"), ("generic_iadd", "__iadd__") ] ]
  , testCase "Sequence calls on list and ilist call their functions" $
      checkZig "regression_auto" "builtin_sequence_ops" $
        [ (name, (function ++ "(") : [ "&B.list.methods.class" | name `elem` created ], ["W_", "witness", dispatch, "Sequence"])
        | (name, function) <-
            [ ("list_read", "B.list.getitem"), ("ilist_read", "B.ilist.getitem")
            , ("list_write", "B.list.setitem"), ("list_delete", "B.list.delitem")
            , ("list_insert", "B.list.insert"), ("list_reverse", "B.list.reverse")
            , ("list_slice", "B.list.getslice"), ("list_del_slice", "B.list.delslice")
            , ("list_iterator", "B.list.iter"), ("list_reversed", "B.list.reversed")
            , ("list_add", "B.list.add"), ("list_repeat", "B.list.mul")
            , ("list_iadd", "B.list.iadd"), ("list_irepeat", "B.list.irepeat")
            , ("list_zero", "B.list.base_new")
            , ("ilist_slice", "B.ilist.getslice"), ("ilist_iterator", "B.ilist.iter")
            , ("ilist_reversed", "B.ilist.reversed"), ("ilist_add", "B.ilist.add")
            , ("ilist_repeat", "B.ilist.mul"), ("ilist_zero", "B.ilist.zero") ]
        , let created = ["list_slice", "list_add", "list_repeat", "list_zero", "list_reversed"] ] ++
        [ (name, [function ++ "(", "?*B.Iterable"], ["witness", "Sequence", "Collection"])
        | (name, function) <- [ ("list_set_slice", "B.list.setslice"), ("list_from_iter", "B.list.new")
                              , ("ilist_from_iter", "B.ilist.new") ] ] ++
        [ ("list_total", ["rt.ListIterator = .init("], ["B.list.iter("])
        , ("ilist_total", ["_iterator_storage: rt.IteratorD_ilist", "rt.ilist_iter_init(&"], ["B.ilist.iter("])
        , ("generic_reverse", [".class.reverse.?("], [])
        , ("generic_slice", [".class.__getslice__.?("], []) ]
  , testCase "a slice that only a builtin function reads is a local" $ do
      let onHeap = "B.slice.new("
          local = "rt.Slice{"
      checkZig "regression_auto" "builtin_slice_temporaries" $
        [ (name, [local], [onHeap, ".box("])
        | name <- [ "list_slice", "ilist_slice", "str_slice", "bytes_slice", "bytearray_slice", "optional_slice", "nested_slices"
                  , "list_set_slice", "list_del_slice", "bytearray_set_slice", "bytearray_del_slice" ] ] ++
        [ (name, [onHeap], [local]) | name <- ["make_slice", "generic_slice", "custom_slice"] ] ++
        [ ("stored_slice", ["B.list.getslice(xs, span,"], [local, onHeap]) ]
  , testCase "dict and set operations call the functions of the type" $ do
      let unused = ["Mapping", "Logical", "MinusD", "SetD", ".new(", dispatch]
      checkZig "regression_auto" "builtin_hash_container_ops" $
        [ (name, [function ++ "("], unused ++ [ "witness" | name `notElem` ["dict_lookup", "idict_lookup"] ])
        | (name, function) <-
            [ ("dict_lookup", "B.dict.getitem"), ("idict_lookup", "B.idict.getitem")
            , ("dict_contains", "B.dict.contains"), ("idict_missing", "!B.idict.contains")
            , ("dict_get", "B.dict.get"), ("idict_get_default", "B.idict.get")
            , ("dict_store", "B.dict.setitem"), ("dict_delete", "B.dict.delitem")
            , ("dict_pop", "B.dict.pop"), ("dict_pop_default", "B.dict.pop")
            , ("dict_default", "B.dict.setdefault"), ("dict_popitem", "B.dict.popitem")
            , ("dict_keys", "B.dict.key_iterator"), ("dict_values", "B.dict.values_iterator")
            , ("dict_items", "B.dict.items_iterator"), ("idict_items", "B.idict.items")
            , ("idict_union", "B.idict.@\"or\""), ("idict_ior", "B.idict.@\"or\"")
            , ("idict_intersection", "B.idict.@\"and\""), ("idict_iand", "B.idict.@\"and\"")
            , ("idict_difference", "B.idict.sub"), ("idict_isub", "B.idict.sub")
            , ("idict_xor", "B.idict.xor"), ("idict_ixor", "B.idict.xor")
            , ("set_contains", "B.set.contains"), ("set_missing", "!B.set.contains")
            , ("iset_contains", "B.iset.contains"), ("set_add", "B.set.add")
            , ("set_discard", "B.set.discard"), ("set_pop", "B.set.pop")
            , ("set_iterator", "B.set.iter"), ("iset_iterator", "B.iset.iter")
            , ("set_equal", "B.set.eq"), ("set_not_equal", "!B.set.eq")
            , ("set_lt", "B.set.gt"), ("set_le", "B.set.ge")
            , ("set_gt", "B.set.gt"), ("set_ge", "B.set.ge")
            , ("set_disjoint", "B.set.isdisjoint"), ("set_union", "B.set.@\"or\"")
            , ("set_intersection", "B.set.@\"and\""), ("set_difference", "B.set.sub")
            , ("set_xor", "B.set.xor"), ("iset_union", "B.iset.@\"or\"")
            , ("iset_difference", "B.iset.sub"), ("iset_equal", "B.iset.eq")
            , ("named_union", "B.set.@\"or\""), ("set_ior", "B.set.ior")
            , ("set_iand", "B.set.iand"), ("set_isub", "B.set.isub")
            , ("set_ixor", "B.set.ixor"), ("iset_hash", "B.iset.hash") ] ] ++
        [ (name, [function ++ "(", "?*B.Iterable"], unused)
        | (name, function) <- [("dict_update", "B.dict.update"), ("set_update", "B.set.update")] ] ++
        [ (name, ["_iterator_storage: rt." ++ iterator, "rt." ++ start ++ "(&"], [])
        | (name, iterator, start) <- [ ("dict_total", "IteratorD_dict_items", "dictD_U_items_init")
                                     , ("idict_total", "IteratorD_idict", "idict_keys_init")
                                     , ("set_total", "IteratorD_set", "set_iter_init")
                                     , ("iset_total", "IteratorD_iset", "iset_iter_init") ] ] ++
        [ ("generic_contains", [".class.__contains__.?("], [])
        , ("generic_add", [".class.add.?("], [])
        , ("factory", [".class.__fromiter__.?("], [])
        , ("dict_compare", ["B.OrdD_dict.new(W_HashableD_A, W_EqD_B)", ".class.__eq__.?("], []) ]
      checkZig "regression_auto" "builtin_hash_container_override"
        [ ("custom_get", [".class.get.?("], ["B.dict.get("]) ]
  , testCase "protocol calls on text types call their functions" $
      checkZig "regression_auto" "builtin_text_ops" $
        [ (name, [function ++ "("], ["W_", "witness", dispatch])
        | (t, functions) <-
            [ ("str", [ ("lt", "compare"), ("le", "compare"), ("gt", "compare"), ("ge", "compare"), ("hash", "hash")
                      , ("zero", "zero"), ("mul", "mul"), ("contains", "contains"), ("containsnot", "contains")
                      , ("iter", "iter"), ("getslice", "getslice") ])
            , ("bytes", [ ("eq", "eq"), ("ne", "eq"), ("lt", "lt"), ("le", "lt"), ("gt", "lt"), ("ge", "lt")
                        , ("contains", "contains"), ("containsnot", "contains"), ("hash", "hash"), ("iter", "iter")
                        , ("getslice", "getslice"), ("add", "add"), ("zero", "zero"), ("mul", "mul") ])
            , ("bytearray", [ ("eq", "eq"), ("ne", "eq"), ("lt", "lt"), ("le", "lt"), ("gt", "lt"), ("ge", "lt")
                            , ("contains", "contains"), ("containsnot", "contains"), ("insert", "insert")
                            , ("append", "append"), ("reverse", "reverse"), ("reversed", "reversed")
                            , ("getslice", "getslice"), ("delslice", "delslice"), ("iter", "iter"), ("add", "add")
                            , ("zero", "zero"), ("mul", "mul"), ("iadd", "iadd"), ("imul", "imul") ]) ]
        , (operation, method) <- functions
        , let name = t ++ "_" ++ operation
              function = "B." ++ t ++ "." ++ method ] ++
        [ (name, [function ++ "(", "?*B.Iterable"], ["witness", dispatch])
        | (name, function) <- [ ("str_fromiter", "B.str.fromiter"), ("bytes_fromiter", "B.bytes.new")
                              , ("bytearray_setslice", "B.bytearray.setslice"), ("bytearray_fromiter", "B.bytearray.fromiter") ] ] ++
        [ (t ++ "_loop", ["_iterator_storage: rt.IteratorD_" ++ t, "rt." ++ t ++ "_iter_init(&"], []) | t <- ["str", "bytes", "bytearray"] ] ++
        [ ("generic_le", [".class.__le__.?("], []), ("generic_contains", [".class.__contains__.?("], []) ]
  , testCase "protocol calls on bigint and complex call their functions" $ do
      -- The functions whose result has a type of the caller's choice take its
      -- witness.
      let receivers = ["?*B.Ord", "?*B.Number", "?*B.Hashable", "?*B.Div"]
      checkZig "regression_auto" "builtin_number_ops" $
        [ (t ++ "_" ++ method, ["B." ++ t ++ "." ++ name ++ "("], "W_" : "witness" : dispatch : receivers)
        | (t, methods) <-
            [ ("bigint", ["add", "zero", "complex", "fromatom", "mul", "pow", "neg", "pos", "conjugate", "float", "round", "int", "index"
                         , "divmod", "floordiv", "mod", "lshift", "rshift", "invert", "and", "or", "xor", "sub", "truediv"
                         , "eq", "ne", "lt", "le", "gt", "ge", "hash"])
            , ("complex", ["add", "zero", "complex", "mul", "fromatom", "pow", "neg", "pos", "conjugate", "truediv", "sub"
                          , "eq", "ne", "hash"]) ]
        , method <- methods
        , let name = if method `elem` ["and", "or"] then "@\"" ++ method ++ "\"" else method ] ++
        [ (t ++ "_" ++ method, ["B." ++ t ++ "." ++ method ++ "(", "W_"], receivers)
        | (t, methods) <- [ ("bigint", ["real", "imag", "abs", "trunc", "floor", "ceil", "numerator", "denominator"])
                          , ("complex", ["real", "imag", "abs"]) ]
        , method <- methods ] ++
        [ ("generic_add", [".class.__add__.?("], []), ("generic_le", [".class.__le__.?("], [])
        , ("generic_real", ["B.complex.real(x, W_RealD_R)"], []), ("generic_trunc", ["B.bigint.trunc(x, W_IntegralD_R)"], []) ]
  , testCase "a FixedArray read from or written to consecutive floats moves as a vector" $ do
      let load = "rt.loadFloats("
          store = "rt.storeFloats("
          read' = "rt.arrayD_U__getitem_float("
          write = "rt.arrayD_U__setitem_float("
      checkZig "core_lang_auto/fixedarray_lengths/src" "concrete_vectors" $
        ("load_eight", [load], [read']) : ("store_eight", [store], [write]) :
        [ (name, [read'], [load]) | name <- ["load_permuted", "load_mixed"] ] ++
        [ (name, [write], [store]) | name <- ["store_reversed", "store_seven", "store_strided"] ]
  , testCase "counted ranges resolve optional stops before entering the loop" $ do
      zig <- zigOf "core_lang_auto" "counted_range"
      let body = zigBody zig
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
  , testCase "__next__ returns a value or the end without a maybe object" $ do
      -- pick has a maybe object as its argument and as its result
      zig <- zigOf "zig_codegen/cases" "own_iterators"
      assertEqual "maybe objects made outside calls of pick" [] $
        filter (\l -> any (`isInfixOf` l) ["just.new(", "nothing.new("] && not ("pick(" `isInfixOf` l)) (lines zig)
  , testCase "loops over arrays of floats have a fast version" $ do
      -- What the fast version of each function has. The loop as it is written
      -- comes after it, with a check of every index.
      let checked = "rt.arrayD_U__setitem_float("
          sums = "rt.reduceRows(f64, 0.0,"
          panels = "rt.reducePanels(f64, 0.0,"
          fused = "@mulAdd(f64,"
          matrixUnit = "rt.tryProduct("
          slow = "break :fast;"
          apart = "_floats != "
          overlap = "if (out_floats == a_floats) break :fast;"
          rows = "rt.denseRows(xs,"
          accessors = ["rt.arrayD_U__getitem_float(", checked, "matrix.get_float(", "matrix.set_float("]
          fusedLine line = any (`isInfixOf` line) ["math.fma(", fused, "rt.orderedDot(true,", "rt.orderedRows(true,"]
      forM_
        [ ("pointwise", checked,
            [ ("combine", [slow, "|*dst_item, a_item, b_item, c_item|"], ["_floats[", "rt.reduce"])
            , ("repeated", [slow, "|*dst_item, x_item, y_item|"], ["_floats["])
            , ("axpy", [slow, "|*y_item, x_item|"], ["_floats["])
            , ("weighted", [slow, "|*y_item, x_item|"], [])
            , ("shifted", [], [slow])
            , ("other_bound", [], [slow])
            , ("strided", [], [slow])
            , ("changing", [], [slow]) ])
        , ("nested_arrays", checked,
            [ ("product", [slow, sums, apart], [matrixUnit, fused])
            , ("seeded_sum", ["rt.reduceRows(f64, 3.25,", apart], [matrixUnit])
            , ("distances_t", [sums, apart], [])
            , ("distances", [panels, apart], [sums])
            , ("row_dots", [panels, apart], [sums])
            , ("weighted_distances", ["rt.reducePanels(f64, 3.25,"], [sums])
            , ("padded_product", ["_floats["], ["rt.reduce"])
            , ("mixed_reads", [slow, "_floats["], ["rt.reduce"])
            , ("offset_read", [slow, "_floats["], ["rt.reduce"])
            , ("two_inputs", [slow, "_floats["], ["rt.reduce"])
            , ("copy_rows", [slow, "_floats["], ["rt.reduce"])
            , ("repeated_slot", [slow, "_floats["], ["rt.reduce"])
            , ("read_output", [slow, "_floats["], ["rt.reduce"])
            , ("recurrence", [slow, "_floats["], ["rt.reduce"])
            , ("convolution", [slow, "n >= 64", "- m == n - 1", apart, "k +% iD_kG_offset"], ["rt.reduce"])
            , ("seeded", [slow, apart, "p +% tD_pG_offset"], ["rt.reduce"])
            , ("single_slot", [slow, "_floats["], [apart])
            , ("window_sum", [slow, "_floats["], [apart])
            , ("triangular", [slow, "_floats["], [apart])
            , ("inclusive", [slow, "_floats["], [apart])
            , ("nonlinear", [], [slow])
            , ("early_step", [], [slow])
            , ("reversed_difference", [], [slow])
            , ("bad_window", [], [slow])
            , ("missing_stop", [], [slow]) ])
        , ("fused_reductions", checked,
            [ ("product", [sums, matrixUnit, fused], [])
            , ("ordinary", [sums], [matrixUnit, fused, "math.fma("])
            , ("row_dots", [panels, fused], [sums])
            , ("convolution", [slow, apart, "math.fma("], ["rt.reduce"])
            , ("unrelated", [], ["rt.reduce", "math.fma("])
            , ("recurrence", ["math.fma("], ["rt.reduce"]) ])
        , ("matrix_product", checked,
            [ ("strided", [sums, matrixUnit], [])
            , ("seeded", ["rt.reduceRows(f64,"], [matrixUnit])
            , ("shifted", [sums], [matrixUnit]) ])
        , ("array", checked,
            [ ("update_float_rows", [slow, "@rem(size, 2) != 0", "xs_floats["], [])
            , ("update_counted_rows", [slow, "@rem(size, 2) != 0", "xs_floats["], [])
            , ("shifted_rows", [], [slow])
            , ("mixed_strides", [], [slow]) ])
        , ("dense_matrix", "matrix.set_float(",
            [ ("fill", ["!rt.isDense(out,", "out_floats["], [overlap])
            , ("product", ["!rt.isDense(a,", "!rt.isDense(b,", "!rt.isDense(out,", overlap, sums, matrixUnit, fused], [])
            , ("ordinary", ["!rt.isDense(a,", "!rt.isDense(b,", "!rt.isDense(out,", overlap, sums], [fused])
            , ("shifted", [], [slow])
            , ("changing", [], [slow])
            , ("update_rows", [rows, "* xs_width"], [])
            , ("dynamic_rows", [rows, "* xs_width"], [])
            , ("optional_rows", ["size_value.present == 0", rows, "* xs_width"], [])
            , ("shifted_rows", [], [slow])
            , ("variable_column", [], [slow]) ])
        , ("vector_reductions", "rt.arrayD_U__getitem_float(",
            [ ("dot", [slow, "rt.orderedDot(false,"], [])
            , ("fused_dot", [slow, "rt.orderedDot(true,"], [])
            , ("matvec", [slow, "rt.orderedRows(false,"], [])
            , ("fused_matvec", [slow, "rt.orderedRows(true,"], [])
            , ("recurrence", [], ["rt.ordered"]) ])
        ] $ \(program', original, functions) -> do
          let dir = if program' == "array" then "builtins_auto" else "core_lang_auto"
          zig <- zigOf dir program'
          checkBodies program' zig [ (name, original : present, absent) | (name, present, absent) <- functions ]
          -- The fast version ends at the last break out of both. It checks no
          -- index, and it is fused where the original is and only there.
          forM_ [ (name, reverse fast, reverse end) | (name, _, _) <- functions
                , let (end, fast) = break ("break :loop;" `isInfixOf`) (reverse (lines (zigBody zig name))), not (null fast) ] $ \(name, fast, end) -> do
            forM_ accessors $ \text ->
              assertEqual (program' ++ "." ++ name ++ " has no " ++ text ++ " in its fast version") [] (filter (text `isInfixOf`) fast)
            assertBool (program' ++ "." ++ name ++ " has the original after its fast version") (any (original `isInfixOf`) end)
            assertEqual (program' ++ "." ++ name ++ " is fused in both versions or in none")
              (any fusedLine end) (any fusedLine fast)
  ]

-- | A call of a method through a witness or an object.
dispatch :: String
dispatch = ".class."

-- | The function 'name' of generated Zig.
zigBody :: String -> String -> String
zigBody zig name = unlines $ takeWhile (/= "}") $ dropWhile (not . isPrefixOf ("fn " ++ name ++ "(")) (lines zig)

-- | Check functions of a program of a directory of test programs: of each its
-- name, the texts that its Zig has and those that it does not have.
checkZig :: String -> String -> [(String, [String], [String])] -> Assertion
checkZig dir program' functions = do
  zig <- zigOf dir program'
  checkBodies program' zig functions

checkBodies :: String -> String -> [(String, [String], [String])] -> Assertion
checkBodies program' zig functions =
  forM_ functions $ \(name, present, absent) -> do
    let body = zigBody zig name
        check what expected text =
          assertBool (program' ++ "." ++ name ++ what ++ text ++ "\n" ++ body) ((text `isInfixOf` body) == expected)
    assertBool (program' ++ " has a function " ++ name) (not (null body))
    mapM_ (check " has " True) present
    mapM_ (check " has no " False) absent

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

-- | Build the fixture project, then run the programs 'modules' in the write
-- barrier's checker mode and compare their output with that of their fixture.
runCases :: FilePath -> FilePath -> FilePath -> [String] -> IO ()
runCases acton project fixtures modules = do
  (code, out, err) <- readCreateProcessWithExitCode
    (proc acton ["build", "--debug", "--jobs", "1", "--color", "never"])
      { cwd = Just project } ""
  assertEqual ("build\n" ++ out ++ err) ExitSuccess code
  forM_ modules $ \name -> do
    expected <- readFile (fixtures </> name <.> "stdout")
    environment <- getEnvironment
    (runCode, actual, runErr) <- readCreateProcessWithExitCode
      (proc (project </> "out/bin" </> name) []) { env = Just (("ACTON_GC_CHECK", "1") : environment) } ""
    assertEqual (name ++ " runtime\n" ++ runErr) ExitSuccess runCode
    assertEqual (name ++ " output") expected actual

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
