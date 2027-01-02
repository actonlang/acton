{-# LANGUAGE OverloadedStrings, ScopedTypeVariables #-}

module Main (main) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (AsyncCancelled(..), async, cancel, mapConcurrently_, wait, waitCatch)
import Data.Char (toLower, isAlphaNum)

import qualified Acton.Parser as P
import qualified Acton.Syntax as S
import qualified Acton.Builtin as Builtin
import qualified Acton.NameInfo as I
import qualified Acton.Names as Names
import qualified Acton.Printer as AP
import qualified Acton.DocPrinter as DocP
import qualified Acton.Env
import qualified Acton.Solver as Solver
import qualified Acton.TypeEnv as TypeEnv
import qualified Acton.EscapeAnalysis as Escape
import qualified Acton.InitializationAnalysis as Init
import Acton.Env (CompilationError(..))
import qualified Acton.Kinds
import qualified Acton.Types
import qualified Acton.TypeEnv as TE
import Acton.TypeEnv (TypeError(..),typeReport,initTypeEnv)
import qualified Acton.Normalizer
import qualified Acton.Deactorizer
import qualified Acton.CPS
import qualified Acton.LambdaLifter
import qualified Acton.Boxing
import qualified Acton.QuickType as QuickType
import qualified Acton.CodeGen
import qualified Acton.CodeGenZig
import qualified Acton.Diagnostics as Diag
import qualified Acton.Compile as Compile
import qualified Acton.Derive as Derive
import qualified Acton.ExtSource as ExtSource
import qualified Acton.Embed as Embed
import qualified Acton.Graph as Graph
import qualified Acton.Project as Project
import qualified Acton.Zon as Zon
import qualified Acton.ZigSyntax as Z
import qualified Acton.CommandLineParser as C
import qualified Acton.Fingerprint as Fingerprint
import qualified Acton.Completion as Completion
import qualified Acton.Hashing as Hashing
import qualified Acton.Testing as Testing
import qualified Acton.Transform as Transform
import qualified Acton.WitnessSharing as Witness
import qualified Acton.DeclWitnesses as DeclWitnesses
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified InterfaceFiles
import Pretty (print, prettyText)
import qualified Pretty
import Test.Syd
import Test.Syd.Modify (sequential)
import Test.Syd.Def.Golden (goldenTextFile)
import qualified Control.Monad.Trans.State.Strict as St
import Text.Megaparsec (ParseErrorBundle, ParseError(..), ErrorFancy(..), PosState(..), bundleErrors, bundlePosState, errorOffset, reachOffset, runParser, errorBundlePretty, ShowErrorComponent(..))
import Text.Megaparsec.Pos (sourceLine, unPos)
import qualified Data.Text as T
import qualified Data.Text.Short as TS
import Data.List (foldl', isInfixOf, isPrefixOf, nub, sort, subsequences, permutations, intersect, (\\))
import Data.Maybe (isJust, listToMaybe)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import qualified Data.Set as Set
import Data.IORef
import Data.Bifunctor (bimap)
import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString.Base16 as Base16
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.Binary
import Error.Diagnose (printDiagnostic, prettyDiagnostic, WithUnicode(..), TabSize(..), defaultStyle, addReport, addFile)
import Error.Diagnose.Report (Report(..))
import Prettyprinter (unAnnotate, layoutPretty, defaultLayoutOptions)
import Prettyprinter.Render.Text (renderStrict)
import System.FilePath ((</>), joinPath, takeFileName, takeBaseName, takeDirectory, splitDirectories)
import System.Directory (canonicalizePath, createDirectoryIfMissing, createDirectoryLink, createFileLink, getCurrentDirectory, getFileSize, setCurrentDirectory, listDirectory, doesDirectoryExist, doesFileExist, removeFile)
import System.IO (IOMode(ReadWriteMode), hSetFileSize, withFile)
import System.IO.Temp (withSystemTempDirectory)
import GHC.IO.Encoding (getFileSystemEncoding)
import System.Exit (ExitCode(..))
import System.Posix.Files (createNamedPipe, fileSize, nullFileMode, ownerModes, setFileMode, setFileSize)
import System.Posix.Signals (raiseSignal, sigTERM)
import qualified System.IO.Unsafe
import System.Timeout (timeout)
import Control.Monad (forM_, void, when, foldM, replicateM)
import qualified Control.Exception as E
import Control.DeepSeq (rnf)
import Utils (SrcLoc(..), GeneralError(..), exitOnSigTerm, loc, prstr, trySync)
import qualified Acton.BuildSpec as BuildSpec
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Char8 as B8
import qualified Data.Aeson as Ae
import qualified Data.Aeson.Types as AeTypes
import qualified System.IO.Unsafe


nameHash :: S.Name -> B8.ByteString -> B8.ByteString -> B8.ByteString -> InterfaceFiles.NameHashInfo
nameHash n src pub impl =
  InterfaceFiles.NameHashInfo
    { InterfaceFiles.nhName = n
    , InterfaceFiles.nhSrcHash = src
    , InterfaceFiles.nhPubHash = pub
    , InterfaceFiles.nhImplHash = impl
    , InterfaceFiles.nhOwnImplHash = impl
    , InterfaceFiles.nhPubLocalDeps = []
    , InterfaceFiles.nhImplLocalDeps = []
    , InterfaceFiles.nhPubDeps = []
    , InterfaceFiles.nhImplDeps = []
    , InterfaceFiles.nhStmtIndices = []
    }

-- | A module's source, pub and impl hash from its .tydb header summary.
moduleHashes :: InterfaceFiles.HeaderSummary -> (B8.ByteString, B8.ByteString, B8.ByteString)
moduleHashes h = (InterfaceFiles.summarySourceHash h, InterfaceFiles.summaryPubHash h, InterfaceFiles.summaryImplHash h)

hashTestName :: S.Name
hashTestName = S.name "value"

-- Names whose rendering, hashes and encodings are pinned: two-, three- and
-- four-byte UTF-8, NUL, and Derived and Internal names with a nonzero,
-- negative or empty counter.
pinNames :: [S.Name]
pinNames =
  [ S.name "\228\8364\120120"
  , S.name "x\0y"
  , S.Derived (S.name "a") (S.name "b")
  , S.Derived (S.name "a") (S.Internal S.Witness "w" 3)
  , S.Internal S.Globvar "g" (-7)
  , S.Internal S.Witness "" 0
  , S.Derived (S.Derived (S.name "C") (S.name "\228")) (S.Internal S.Tempvar "t" 12)
  ]

publicHashFor :: I.NameInfo -> B8.ByteString
publicHashFor info =
  case Hashing.buildNameHashes
         (Set.singleton hashTestName)
         M.empty
         M.empty
         (M.singleton hashTestName info)
         M.empty
         M.empty
         M.empty
         M.empty
         M.empty
         M.empty of
    [nh] -> InterfaceFiles.nhPubHash nh
    _    -> error "expected one name hash"

sourceHashFor :: S.Decl -> B8.ByteString
sourceHashFor decl =
  case M.lookup hashTestName (Hashing.nameHashesFromItems [Hashing.TLDecl hashTestName decl]) of
    Just h  -> h
    Nothing -> error "missing source hash"

implSplitDepSetMaps :: Acton.Env.Env0
                    -> S.ModName
                    -> Set.Set S.Name
                    -> [Hashing.TopLevelItem]
                    -> (M.Map S.Name (Set.Set S.Name), M.Map S.Name (Set.Set S.QName))
implSplitDepSetMaps env mn localNames items =
  let (locals, externals) = Hashing.implSplitDepsFromItems mn env localNames items
  in (M.map Set.fromList locals, M.map Set.fromList externals)

implSplitDepSetMapsSlow :: Acton.Env.Env0
                        -> S.ModName
                        -> Set.Set S.Name
                        -> [Hashing.TopLevelItem]
                        -> (M.Map S.Name (Set.Set S.Name), M.Map S.Name (Set.Set S.QName))
implSplitDepSetMapsSlow env mn localNames items =
  let rawDeps = Hashing.implDepsFromItems items
      (locals, externals) = Hashing.splitDeps mn env localNames rawDeps
  in (M.map Set.fromList locals, M.map Set.fromList externals)

locatedType :: SrcLoc -> S.Type
locatedType l = S.TVar l (S.TV S.KType (S.Name l "T"))

-- | Import graphs for the selection test: a chain, diamonds, cycles (one
-- through a diamond, one through stacked diamonds), a module imported from
-- two separate chains, a self-import, and disconnected parts with an import
-- of a module outside the graph.
selectionGraphs :: [[(Int, [Int])]]
selectionGraphs =
  [ [(1, [2]), (2, [3]), (3, [4]), (4, [])]
  , [(1, [2, 3]), (2, [4]), (3, [4]), (4, [])]
  , [(1, [2, 3]), (2, [4]), (3, [4, 5]), (4, [5]), (5, [])]
  , [(1, [2]), (2, [3]), (3, [4]), (4, [2, 5]), (5, [])]
  , [(1, [2, 3]), (2, [4]), (3, [4]), (4, [1, 5]), (5, [])]
  , [(1, [2, 3]), (2, [4]), (3, [4]), (4, [5, 6]), (5, [6]), (6, [3])]
  , [(1, [3]), (2, [3]), (3, [4]), (4, []), (5, [2])]
  , [(1, [1, 2]), (2, [3]), (3, [])]
  , [(1, [2, 9]), (2, []), (3, [4]), (4, [3]), (5, [])]
  ]

-- | The modules an edit selects, found by hand-written searches over a
-- dependency map and a reverse-dependency map: the edited modules and their
-- dependents; the modules reachable from those through at least one import
-- that lead to a DBP provider; and the dependents of the providers among the
-- latter, the providers included.
searchedSelection :: [(Int, [Int])] -> (Int -> Bool) -> [Int] -> Set.Set Int
searchedSelection adjacency isProvider changed = Set.unions [affected, pathKeys, providerDependents]
  where
    known    = Set.fromList (map fst adjacency)
    depMap   = M.fromList [ (k, filter (`Set.member` known) ds) | (k, ds) <- adjacency ]
    revMap   = foldl' (\acc (k, ds) -> foldl' (\m d -> M.insertWith (++) d [k] m) acc ds) M.empty (M.toList depMap)
    affected = go start (Set.toList start)
      where start            = Set.fromList changed
            go seen []       = seen
            go seen (k : ks) = let new = filter (`Set.notMember` seen) (M.findWithDefault [] k revMap)
                               in go (foldl' (flip Set.insert) seen new) (ks ++ new)
    reachesProvider = reaches Set.empty
      where reaches seen k
              | Set.member k seen = False
              | isProvider k      = True
              | otherwise         = any (reaches (Set.insert k seen)) (M.findWithDefault [] k depMap)
    pathKeys = go Set.empty (Set.toList affected)
      where go seen []       = seen
            go seen (k : ks) = let new = filter (`Set.notMember` seen) [ d | d <- M.findWithDefault [] k depMap, reachesProvider d ]
                               in go (foldl' (flip Set.insert) seen new) (ks ++ new)
    providerDependents = go Set.empty (Set.toList (Set.filter isProvider pathKeys))
      where go seen [] = seen
            go seen (k : ks)
              | Set.member k seen = go seen ks
              | otherwise         = go (Set.insert k seen) (ks ++ M.findWithDefault [] k revMap)

hashDecl :: SrcLoc -> Maybe String -> S.Decl
hashDecl l doc =
  S.Def l
    (S.Name l "value")
    []
    S.PosNIL
    S.KwdNIL
    (Just (locatedType l))
    [S.Pass l]
    S.NoDec
    S.fxPure
    doc



-- | The interface directories that tests type check against: std's, then base's.
systemTypes :: [FilePath]
systemTypes = Project.systemTypePaths (".." </> ".." </> "dist")
-- Reference implementations retain the original list traversal so indexing
-- changes must preserve both cycle selection and simplification order.
referenceVarclose xys = clos [] xys
  where clos cl [] = Right cl
        clos cl ((x,y):rest)
          | (x,y) `elem` cl = clos cl rest
          | not (null common) = Left (x,y:common)
          | otherwise = clos ((x,y):cl) ([(w,y) | w <- belowX] ++ [(x,v) | v <- aboveY] ++ rest)
          where belowX = Solver.below x cl
                aboveY = Solver.above y cl
                common = belowX `intersect` aboveY

referenceGsimp vi cl obs [] = []
referenceGsimp vi cl obs ((x,y):rest)
  | not subsumed = referenceGsimp vi cl obs rest
  | x `elem` obs && y `elem` obs = referenceGsimp vi cl obs rest
  | x `elem` obs = (x,y) : referenceGsimp vi cl (y:obs) rest
  | otherwise = (x,y) : referenceGsimp vi cl (x:obs) rest
  where subsumed = (Solver.above x cl \\ [y]) `eq` Solver.above y cl &&
                   (Solver.below y cl \\ [x]) `eq` Solver.below x cl &&
                   Solver.lookup' x (Solver.ubounds vi) `subset` Solver.lookup' y (Solver.ubounds vi) &&
                   Solver.lookup' y (Solver.lbounds vi) `subset` Solver.lookup' x (Solver.lbounds vi) &&
                   map snd (Solver.lookup' x $ Solver.pbounds vi) `eq` map snd (Solver.lookup' y $ Solver.pbounds vi)
        a `eq` b = a `subset` b && b `subset` a
        a `subset` b = all (`elem` b) a

main :: IO ()
main = do
  let sysTypesPath = ".." </> ".." </> "dist" </> "base" </> "out" </> "types"
  env0 <- Acton.Env.initEnv sysTypesPath False

  sydTest $ do
    describe "Actor ancestry" $ do
      let source = "actor Child(initial: int):\n    pass\n"
          checked = do
            parsed <- P.parseModule (S.modName ["actor_ancestry"]) "<actor_ancestry>" source Nothing
            env <- Acton.Env.mkEnv systemTypes env0 parsed
            kinds <- Acton.Kinds.check env parsed
            (I.NModule imports iface doc, typed, typedEnv, _) <- Acton.Types.reconstruct Nothing Nothing env kinds Nothing
            return (typed, Acton.Env.addModuleInfo (S.modname typed)
                      (Acton.Env.mkModuleInfo (S.modname typed) imports iface doc) typedEnv)
      it "exposes Actor as an actor rooted in value with a startup action" $ do
        (_, env) <- checked
        case Acton.Env.findQName Builtin.qnActor env of
          I.NAct [] (S.ActorParams _ p k) as members _ _ -> do
            p `shouldBe` S.posNil
            k `shouldBe` S.kwdNil
            map snd as `shouldBe` [Builtin.cValue]
            map fst (I.notHidden members) `shouldBe` [S.name "__startup__"]
          _ -> expectationFailure "Expected the built-in root actor"
        case Acton.Env.findAttr env Builtin.cActor (S.name "__startup__") of
          Just (_, sc, _) -> S.sctype sc `shouldBe` S.tFun S.fxAction S.posNil S.kwdNil S.tNone
          _ -> expectationFailure "Expected the inherited startup contract"
      it "records the root without changing a concrete actor's constructor rows" $ do
        (typed, env) <- checked
        let child = S.name "Child"
        case Acton.Env.findQName (S.GName (S.modName ["actor_ancestry"]) child) env of
          I.NAct [] (S.ActorParams _ p k) as _ _ _ -> do
            p `shouldBe` S.posNil
            k `shouldBe` S.kwdRow (S.name "initial") Builtin.tInt S.kwdNil
            map snd as `shouldBe` [Builtin.cActor, Builtin.cValue]
          _ -> expectationFailure "Expected a concrete actor"
        [ S.bounds d | S.Decl _ ds <- S.mbody typed, d@S.Actor{} <- ds ]
          `shouldBe` [[Builtin.cActor, Builtin.cValue]]
      it "lowers the public root to the existing runtime actor class" $ do
        (typed, env) <- checked
        (normalized, normEnv) <- Acton.Normalizer.normalize env typed
        (_, deactEnv) <- Acton.Deactorizer.deactorize normEnv normalized
        case Acton.Env.findQName Builtin.qnActor deactEnv of
          I.NClass [] as members _ _ -> do
            map snd as `shouldBe` [Builtin.cValue]
            map fst members `shouldContain` [S.name "$next"]
          _ -> expectationFailure "Expected the runtime representation of Actor"

      it "calls the superclass initializer and schedules startup outside __init__" $ do
        (typed, env) <- checked
        (normalized, normEnv) <- Acton.Normalizer.normalize env typed
        (deacted, _) <- Acton.Deactorizer.deactorize normEnv normalized
        let child = S.name "Child"
            [body] = [S.dbody d | S.Decl _ ds <- S.mbody deacted,
                                 d@S.Class{} <- ds, S.dname d == child]
            [initialize] = [S.dbody d | S.Decl _ ds <- body,
                                       d@S.Def{} <- ds, S.dname d == Builtin.initKW]
            [construct] = [S.dbody d | S.Decl _ ds <- S.mbody deacted,
                                      d@S.Def{} <- ds, S.dname d == Names.newactName child]
            receiver (S.Call _ (S.TApp _ (S.Var _ op) _) (S.PosArg e S.PosNil) S.KwdNil)
              | op == S.GName (S.modName ["$"]) (S.name "CAST") = e
            receiver e = e
        let effects (S.Let _ ss _) = ss
            effects e = [S.sExpr e]
            initializerEffects = concat [effects e | S.Expr _ e <- initialize]
        case initializerEffects of
          S.Expr _ (S.Call _ (S.Dot _ (S.Var _ parent) method)
                             (S.PosArg self S.PosNil) S.KwdNil) : _ -> do
            parent `shouldBe` Builtin.qnActor
            method `shouldBe` Builtin.initKW
            receiver self `shouldBe` S.eVar Builtin.selfKW
          _ -> expectationFailure "Expected an explicit superclass initializer call"
        ("ConstructionStartup" `isInfixOf` show initialize) `shouldBe` False
        ("ConstructionStartup" `isInfixOf` show construct) `shouldBe` True

    describe "Actor ancestry validation" $ do
      let childName = S.name "Child"
          v = S.TV S.KType (S.name "T")
          q = [S.QBind v []]
          con n t = S.TC (S.NoQ (S.name n)) [t]
          parent = con "Parent"
          middle = con "Middle"
          protocol = con "SomeProtocol"
          env = Acton.Env.define
            [ (S.name "Parent", I.NAct q (S.ActorParams S.Concrete S.posNil S.kwdNil) (S.leftpath [Builtin.cActor,Builtin.cValue]) [] S.NoDec Nothing)
            , (S.name "Middle", I.NAct q (S.ActorParams S.Concrete S.posNil S.kwdNil) (S.leftpath [parent (S.tVar v),Builtin.cActor,Builtin.cValue]) [] S.NoDec Nothing)
            , (S.name "SomeProtocol", I.NProto q [] [] Nothing)
            ] env0
          ancestry = Acton.Env.actorAncestry env childName
          types (as,ps) = (map snd as,map snd ps)
      it "supplies Actor when no ancestry is given" $
        types (ancestry []) `shouldBe` ([Builtin.cActor,Builtin.cValue],[])
      it "keeps value as the implicit ancestor of the built-in Actor" $ do
        builtinEnv <- Acton.Env.initEnv sysTypesPath True
        types (Acton.Env.actorAncestry builtinEnv Builtin.nActor []) `shouldBe` ([Builtin.cValue],[])
      it "linearizes a generic actor base with its instantiated ancestors" $
        types (ancestry [middle Builtin.tInt]) `shouldBe`
          ([middle Builtin.tInt,parent Builtin.tInt,Builtin.cActor,Builtin.cValue],[])
      it "splits an actor base from directly inherited protocols" $
        types (ancestry [middle Builtin.tInt,protocol Builtin.tStr]) `shouldBe`
          ([middle Builtin.tInt,parent Builtin.tInt,Builtin.cActor,Builtin.cValue],[protocol Builtin.tStr])
      it "supplies Actor when only protocols are listed" $
        types (ancestry [protocol Builtin.tInt]) `shouldBe`
          ([Builtin.cActor,Builtin.cValue],[protocol Builtin.tInt])
      it "preserves the class and protocol split for classes" $
        types (Acton.Env.classAncestry env childName [Builtin.cObject,protocol Builtin.tInt]) `shouldBe`
          ([Builtin.cObject,Builtin.cValue],[protocol Builtin.tInt])
      it "supplies value when only protocols are listed for a class" $
        types (Acton.Env.classAncestry env childName [protocol Builtin.tInt]) `shouldBe`
          ([Builtin.cValue],[protocol Builtin.tInt])
      it "supplies value when no class ancestry is given" $
        types (Acton.Env.classAncestry env childName []) `shouldBe` ([Builtin.cValue],[])
      it "keeps the built-in value class without ancestors" $ do
        builtinEnv <- Acton.Env.initEnv sysTypesPath True
        types (Acton.Env.classAncestry builtinEnv Builtin.nValue []) `shouldBe` ([],[])
      forM_ [ ("actor inheriting a class",ancestry [Builtin.cObject],"Actors cannot inherit classes")
            , ("class inheriting an actor",Acton.Env.classAncestry env childName [middle Builtin.tInt],"Actor subclassing not allowed")
            ] $ \(label,result,message) -> it ("rejects " ++ label) $
              E.evaluate (rnf result) `shouldThrow` (\e -> case e of
                OtherError _ text -> message `isInfixOf` text
                _ -> False)
      forM_ [ ("actor Child() < SomeProtocol: pass", "Actors with direct extensions")
            , ("class Child(SomeProtocol): pass", "Classes with direct extensions")
            ] $ \(declaration,message) -> it ("defers direct protocol conformance in " ++ declaration) $ do
              parsed <- P.parseModule (S.modName ["direct_protocol"]) "<direct_protocol>"
                ("protocol SomeProtocol: pass\n" ++ declaration ++ "\n") Nothing
              env <- Acton.Env.mkEnv systemTypes env0 parsed
              checked <- Acton.Kinds.check env parsed
              Acton.Types.reconstruct Nothing Nothing env checked Nothing `shouldThrow` (\e -> case e of
                NotYet _ doc -> message `isInfixOf` show doc
                _ -> False)

    describe "Actor type-variable bounds" $ do
      let v = S.TV S.KType (S.name "T")
          p = S.TC (S.NoQ (S.name "P")) []
          q = S.TC (S.NoQ (S.name "Q")) []
          env = TE.initTypeEnv $ Acton.Env.define
            [ (S.name "P", I.NProto [] [] [] Nothing)
            , (S.name "Q", I.NProto [] (S.leftpath [p]) [] Nothing)
            ] env0
      forM_ [ ("actor",[Builtin.cActor,q])
            , ("class",[Builtin.cObject,q])
            , ("protocol only",[q])
            ] $ \(label,bounds) -> do
              it ("accepts consistent " ++ label ++ " bounds") $
                length (TE.runTypeM $ Acton.Types.wf env (S.QBind v bounds)) `shouldBe` 0
              it ("rejects interdependent protocols following " ++ label ++ " bounds") $
                E.evaluate (length (TE.runTypeM $ Acton.Types.wf env (S.QBind v (bounds ++ [p])))) `shouldThrow` (\e -> case e of
                  OtherError _ message -> "Interdependent type variable bounds" `isInfixOf` message
                  _ -> False)
      forM_ ["Actor", "Actor, Eq", "object, Eq", "Eq"] $ \bounds ->
        it ("type-checks a function with the bounds " ++ bounds) $ do
          parsed <- P.parseModule (S.modName ["bounded_identity"]) "<bounded_identity>"
            ("def identity[T(" ++ bounds ++ ")](value: T) -> T: return value\n") Nothing
          env <- Acton.Env.mkEnv systemTypes env0 parsed
          checked <- Acton.Kinds.check env parsed
          (I.NModule _ iface _,_,_,_) <- Acton.Types.reconstruct Nothing Nothing env checked Nothing
          case lookup (S.name "identity") iface of
            Just (I.NDef (S.TSchema _ [S.QBind _ actual] _) _ _) ->
              length actual `shouldBe` (if bounds == "Actor" || bounds == "Eq" then 1 else 2)
            _ -> expectationFailure (show iface)

    describe "Actor state shadowing" $ do
      let checked = typecheckSource env0 "actor_state_shadowing"
          actor body = "actor Counter():\n    var state = 0\n" ++ unlines ["    " ++ line | line <- body]
          shadowError (OtherError _ message) = "Illegal state shadowing:" `isInfixOf` message && "state" `isInfixOf` message
          shadowError _ = False
      forM_ [ ("positional parameter", ["def check(state: int) -> int: return state"])
            , ("keyword parameter", ["def check(*args, state: int) -> int: return state"])
            , ("variadic parameter", ["def check(*state): pass"])
            , ("keyword variadic parameter", ["def check(**state): pass"])
            , ("lambda parameter", ["def check():", "    callback = lambda state: state"])
            , ("list comprehension", ["def check():", "    values = [state for state in [1, 2]]"])
            , ("set comprehension", ["def check():", "    values = {state for state in [1, 2]}"])
            , ("dict comprehension", ["def check():", "    values = {state: state for state in [1, 2]}"])
            , ("generator expression", ["def check():", "    values = (state for state in [1, 2])"])
            , ("exception alias", ["def check():", "    try: pass", "    except Exception as state: pass"])
            , ("nested function", ["def check():", "    def state() -> int: return 1"])
            , ("local signature", ["def check():", "    state: int"])
            ] $ \(label,body) -> it ("rejects a shadowing " ++ label) $
              checked (actor body) `shouldThrow` shadowError
      it "rejects shadowing inherited state" $
        checked (actor [] ++ "actor Child() < Counter():\n    def check(state: int) -> int: return state\n")
          `shouldThrow` shadowError
      it "rejects a constructor parameter shadowing inherited state" $
        checked (actor [] ++ "actor Child(state: int) < Counter(): pass\n")
          `shouldThrow` shadowError
      it "allows assignments to state, including loop targets and nested procedures" $ do
        _ <- checked $ actor
          [ "def check() -> int:"
          , "    state = 1"
          , "    for state in [2, 3]: pass"
          , "    def update(): state = 4"
          , "    update()"
          , "    return state"
          ]
        return ()
      it "allows shadowing constructor parameters and ordinary locals" $ do
        _ <- checked $ unlines
          [ "actor Counter(value: int):"
          , "    value = value"
          , "    def check(value: int) -> int:"
          , "        return (lambda value: value)(value)"
          ]
        return ()

    describe "Actor member inheritance" $ do
      let declarations = unlines
            [ "actor Parent():"
            , "    value = 4"
            , "    var state = 5"
            , "    def _original(x: int) -> int: return state + x"
            , "    def meth(x: int) -> int: return _original(x)"
            , "    def dispatch(x: int) -> int: return meth(x)"
            ]
          checked source = do
            parsed <- P.parseModule (S.modName ["inherited_members"]) "<inherited_members>" source Nothing
            env <- Acton.Env.mkEnv systemTypes env0 parsed
            kinds <- Acton.Kinds.check env parsed
            (I.NModule imports iface doc,typed,typedEnv,_) <- Acton.Types.reconstruct Nothing Nothing env kinds Nothing
            return (typed, Acton.Env.addModuleInfo (S.modname typed)
                (Acton.Env.mkModuleInfo (S.modname typed) imports iface doc) typedEnv)
          child = S.TC (S.GName (S.modName ["inherited_members"]) (S.name "Child")) []
      it "inherits state, constants and private methods into the child scope" $ do
        (_,env) <- checked $ declarations ++ unlines
          [ "actor Child() < Parent():"
          , "    def check() -> int: return value + state + _original(1)"
          ]
        case Acton.Env.findAttr env child (S.name "check") of
          Just (_,sc,_) -> S.effect (S.sctype sc) `shouldBe` S.fxAction
          _ -> expectationFailure "Expected an inherited-state-reading action"
        isJust (Acton.Env.findAttr env child (S.name "_original")) `shouldBe` False
        isJust (Acton.Env.findAttr env child (S.name "state")) `shouldBe` False
      it "checks overrides and binds ancestor qualification to implicit self" $ do
        (typed,env) <- checked $ declarations ++ unlines
          [ "actor Child() < Parent():"
          , "    def meth(x: int) -> int: return Parent.meth(x) + 10"
          , "    def check() -> int: return Parent._original(1) + dispatch(2)"
          ]
        (normalized,normEnv) <- Acton.Normalizer.normalize env typed
        (_,deactEnv) <- Acton.Deactorizer.deactorize normEnv normalized
        case Acton.Env.findAttr deactEnv child (Names.localName (S.name "meth")) of
          Just (_,sc,_) -> S.effect (S.sctype sc) `shouldBe` S.fxProc
          _ -> expectationFailure "Expected an internal proc implementation"
      it "retains an action contract when its override has a pure body" $ do
        (_,env) <- checked $ declarations ++ unlines
          [ "actor Child() < Parent():"
          , "    pure def meth(x: int) -> int: return x"
          ]
        case Acton.Env.findAttr env child (S.name "meth") of
          Just (_,sc,_) -> S.effect (S.sctype sc) `shouldBe` S.fxAction
          _ -> expectationFailure "Expected the inherited action contract"
      forM_ [ ("outside an actor", "def wrong() -> int: return Parent.meth(1)\n")
            , ("in an unrelated actor", "actor Other():\n    def wrong() -> int: return Parent.meth(1)\n")
            ] $ \(label,source) -> it ("rejects actor qualification " ++ label) $
              checked (declarations ++ source) `shouldThrow` (\e -> case e of OtherError{} -> True; _ -> False)
      it "rejects an override that changes member mutability" $
        checked (declarations ++ "actor Child() < Parent():\n    state = 9\n")
          `shouldThrow` (\e -> case e of OtherError{} -> True; _ -> False)
      forM_ [("argument", "def meth(x: str) -> int: return 1"),
             ("result", "def meth(x: int) -> str: return \"wrong\"")] $ \(label,method) ->
        it ("rejects an incompatible overriding " ++ label ++ " type") $
          checked (declarations ++ "actor Child() < Parent():\n    " ++ method ++ "\n")
            `shouldThrow` (\(_ :: TypeError) -> True)
      forM_ ["meth", "value", "Parent.meth"] $ \member ->
        it ("allows safe inherited " ++ member ++ " aliases during declarative initialization") $ do
          (typed,_) <- checked (declarations ++ "actor Child() < Parent():\n    copied = " ++ member ++ "\n")
          M.lookup (S.tcname child) (Init.selfSafety $ Init.analyzeModule typed) `shouldBe` Just True

    describe "Actor constructor inheritance" $ do
      let checked src = typecheckSource env0 "actor_constructor_inheritance" src
          parent = "actor Parent(secret: int):\n    pure def read() -> int: return secret\n"
      it "checks superclass arguments in the child's parameter scope" $ do
        typed <- checked $ parent ++ "actor Child(secret: int) < Parent(secret):\n    pure def own() -> int: return secret\n"
        E.evaluate (rnf typed)
      it "retains the checked parent call separately from the actor body" $ do
        typed <- checked $ parent ++ "actor Child(secret: int) < Parent(secret): pass\n"
        let [child] = [d | S.Decl _ ds <- S.mbody typed, d@S.Actor{} <- ds, S.dname d == S.name "Child"]
        length (S.bounds child) `shouldBe` 3
        isJust (S.actorInit child) `shouldBe` True
        ("__init__" `isInfixOf` show (S.dbody child)) `shouldBe` False
      it "keeps parent parameter names out of the child scope" $
        checked (parent ++ "actor Child() < Parent(1):\n    pure def wrong() -> int: return secret\n")
          `shouldThrow` (\(_ :: CompilationError) -> True)
      forM_ [("wrong type", "actor Child() < Parent(\"wrong\"): pass\n"),
             ("missing argument", "actor Child() < Parent(): pass\n"),
             ("synchronous argument", "proc def obtain() -> int: return 1\nactor Child() < Parent(obtain()): pass\n")]
        $ \(label,source) -> it ("rejects a " ++ label ++ " in the superclass call") $
          checked (parent ++ source) `shouldThrow` (\(_ :: TypeError) -> True)
      forM_ [("Native actor bases with captured parameters", "actor Parent(x: int):\n    def read() -> int: NotImplemented\nactor Child() < Parent(1): pass\n")]
        $ \(label,source) -> it ("defers " ++ label) $
          checked source `shouldThrow` (\e -> case e of NotYet _ doc -> label `isInfixOf` show doc; _ -> False)
      let constrained = "actor Parent[T(Plus)](x: T):\n    pure def twice() -> T: return x + x\n"
      forM_ [("a matching bound", "actor Child[T(Plus)](x: T) < Parent[T](x): pass\n"),
             ("a stronger bound", "actor Child[T(Integral)](x: T) < Parent[T](x): pass\n"),
             ("a concrete instance", "actor Child(x: int) < Parent[int](x): pass\n")]
        $ \(label,source) -> it ("discharges parent constraints using " ++ label) $ do
          typed <- checked (constrained ++ source)
          E.evaluate (rnf typed)
      forM_ [("a missing bound", "actor Child[T](x: T) < Parent[T](x): pass\n"),
             ("an insufficient bound", "actor Child[T(Eq)](x: T) < Parent[T](x): pass\n"),
             ("an absent concrete instance", "actor Child(x: None) < Parent[None](x): pass\n")]
        $ \(label,source) -> it ("rejects parent constraints with " ++ label) $
          checked (constrained ++ source) `shouldThrow` (\(_ :: TypeError) -> True)
      it "preserves cycle-safe forwarding past the parent's protocol witnesses" $ do
        typed <- checked $ unlines
          [ "actor Parent[T(Plus)](x: T, link: Actor):"
          , "    pure def owner() -> Actor: return link"
          , "actor Child[T(Plus)](x: T) < Parent[T](x, self): pass"
          ]
        let child = S.GName (S.modName ["actor_constructor_inheritance"]) (S.name "Child")
        M.lookup child (Init.selfSafety $ Init.analyzeModule typed) `shouldBe` Just True
      forM_ [("stores", "    pure def owner() -> Actor: return link\n", True),
             ("uses", "    text = str(link)\n", False)] $ \(label,body,safe) ->
        it ("propagates superclass parameter safety when the parent " ++ label ++ " its argument") $ do
          typed <- checked $ "actor Parent(link: Actor):\n" ++ body ++ "actor Child() < Parent(self): pass\n"
          let report = Init.analyzeModule typed
              child = S.GName (S.modName ["actor_constructor_inheritance"]) (S.name "Child")
          M.lookup child (Init.selfSafety report) `shouldBe` Just safe

    describe "Abstract actors" $ do
      let checked source = do
            parsed <- P.parseModule (S.modName ["abstract_actors"]) "<abstract_actors>" source Nothing
            env <- Acton.Env.mkEnv systemTypes env0 parsed
            kinds <- Acton.Kinds.check env parsed
            (I.NModule imports iface doc,typed,typedEnv,_) <- Acton.Types.reconstruct Nothing Nothing env kinds Nothing
            return (typed, Acton.Env.addModuleInfo (S.modname typed)
                (Acton.Env.mkModuleInfo (S.modname typed) imports iface doc) typedEnv)
          declarations = unlines
            [ "actor Base:"
            , "    read: () -> int"
            , "    pure def twice() -> int: return read() + read()"
            , "actor Middle < Base: pass"
            , "actor Child() < Middle:"
            , "    pure def read() -> int: return 7"
            ]
      it "preserves abstractness through normalization and generates initializers without constructors" $ do
        (typed,env) <- checked declarations
        (normalized,normEnv) <- Acton.Normalizer.normalize env typed
        [a | S.Decl _ ds <- S.mbody normalized, S.Actor{S.actorParams=S.ActorParams a _ _} <- ds]
          `shouldBe` [S.Abstract,S.Abstract,S.Concrete]
        (deacted,_) <- Acton.Deactorizer.deactorize normEnv normalized
        let names = [S.dname d | S.Decl _ ds <- S.mbody deacted, d <- ds]
        Names.newactName (S.name "Child") `shouldSatisfy` (`elem` names)
        forM_ ["Base","Middle"] $ \n -> Names.newactName (S.name n) `shouldSatisfy` (`notElem` names)
        [S.dname d | S.Decl _ ds <- S.mbody deacted, d@S.Class{} <- ds,
                    S.Decl _ methods <- S.dbody d, S.Def{S.dname=n} <- methods, n == Builtin.initKW]
          `shouldBe` map S.name ["Base","Middle","Child"]
      it "does not generate a constructor for an abstract actor with only default implementations" $ do
        (typed,env) <- checked "actor Base:\n    pure def read() -> int: return 7\n"
        (normalized,normEnv) <- Acton.Normalizer.normalize env typed
        (deacted,_) <- Acton.Deactorizer.deactorize normEnv normalized
        [S.dname d | S.Decl _ ds <- S.mbody deacted, d <- ds]
          `shouldSatisfy` notElem (Names.newactName $ S.name "Base")
      it "infers abstractness without losing initializer parameters or state" $ do
        (typed,env) <- checked $ unlines
          [ "actor Base(seed: int):"
          , "    var value = seed"
          , "    read: action() -> int"
          , "actor Middle(seed: int) < Base(seed + 1): pass"
          , "actor Child(seed: int) < Middle(seed):"
          , "    def read() -> int: return value"
          ]
        forM_ ["Base","Middle"] $ \n -> Acton.Env.abstractActor env (S.GName (S.modname typed) $ S.name n) `shouldBe` True
        Acton.Env.abstractActor env (S.GName (S.modname typed) $ S.name "Child") `shouldBe` False
        (normalized,normEnv) <- Acton.Normalizer.normalize env typed
        (deacted,deactEnv) <- Acton.Deactorizer.deactorize normEnv normalized
        let names = [S.dname d | S.Decl _ ds <- S.mbody deacted, d <- ds]
            Just convertedModule = Acton.Env.lookupModuleInfo (S.modname typed) deactEnv
        forM_ ["Base","Middle"] $ \n -> do
          Names.newactName (S.name n) `shouldSatisfy` (`notElem` names)
          Acton.Env.moduleLookupName convertedModule (Names.newactName $ S.name n) `shouldBe` Nothing
        Names.newactName (S.name "Child") `shouldSatisfy` (`elem` names)
        Acton.Env.moduleLookupName convertedModule (Names.newactName $ S.name "Child") `shouldSatisfy` isJust
      forM_ [ ("state initializers", "actor Base:\n    var value = 7\nactor Child() < Base: pass\n")
            , ("constant initializers", "actor Base:\n    value = 7\nactor Child() < Base: pass\n")
            , ("a parameterized parent", "actor Parent(seed: int):\n    var value = seed\nactor Base < Parent(7): pass\nactor Child() < Base: pass\n")
            , ("unimplemented methods", "actor Base:\n    read: () -> int\nactor Child() < Base: pass\n")
            , ("unimplemented attributes", "actor Base:\n    value: int\nactor Child() < Base: pass\n")
            ] $ \(label,source) -> it ("allows abstract actors with " ++ label) $ do
              (typed,_) <- checked source
              E.evaluate (rnf typed)
      forM_ [ ("a method", "read: () -> int")
            , ("a private method", "_read: () -> int")
            , ("an attribute", "value: int")
            ] $ \(label,member) -> it ("rejects instantiating an actor missing " ++ label) $
              checked ("actor Base(seed: int):\n    " ++ member ++ "\nactor Child() < Base(7): pass\nactor Use():\n    instance = Child()\n")
                `shouldThrow` (\e -> case e of OtherError _ message -> "Abstract attributes prevent instantiation" `isInfixOf` message; _ -> False)
      it "excludes incomplete actors from roots and actor test wrappers" $ do
        (typed,env) <- checked $ unlines
          [ "import testing"
          , "actor Base(seed: int):"
          , "    read: () -> int"
          , "actor Missing(env: Env) < Base(7): pass"
          , "actor Ready(env: Env) < Base(7):"
          , "    pure def read() -> int: return 7"
          , "actor _test_incomplete(t: testing.EnvT):"
          , "    read: () -> int"
          ]
        Compile.rootActorProblem env (S.GName (S.modname typed) $ S.name "Missing") `shouldBe` Just "it is abstract"
        Compile.rootEligible env (S.GName (S.modname typed) $ S.name "Ready") `shouldBe` True
        [S.dname d | S.Decl _ ds <- S.mbody typed, d@S.Def{} <- ds]
          `shouldSatisfy` notElem (S.name "_test_incomplete_wrapper")
      it "preserves cycle-safe forwarding through a parameterized abstract parent" $ do
        (typed,_) <- checked $ unlines
          [ "actor Base(link: Actor):"
          , "    var owner = link"
          , "    read: action() -> Actor"
          , "actor Child() < Base(self):"
          , "    def read() -> Actor: return owner"
          ]
        M.lookup (S.GName (S.modname typed) $ S.name "Child") (Init.selfSafety $ Init.analyzeModule typed)
          `shouldBe` Just True
      it "rejects initializer reads of requirements only initialized by the descendant" $ do
        (typed,_) <- checked $ unlines
          [ "actor Base:"
          , "    required: int"
          , "    copied = required"
          , "actor Child() < Base:"
          , "    required = 7"
          ]
        M.lookup (S.GName (S.modname typed) $ S.name "Child") (Init.selfSafety $ Init.analyzeModule typed)
          `shouldBe` Just False
      forM_ [ ("method", "actor Parent():\n    pure def read(x: int) -> int: return x\nactor Child() < Parent():\n    read: (str) -> int\n")
            , ("attribute", "actor Parent:\n    value: int\nactor Child() < Parent:\n    value: str\n")
            ] $ \(label,source) -> it ("rejects an incompatible inherited " ++ label ++ " requirement") $
              checked source `shouldThrow` (\e -> case e of IllegalSigOverride{} -> True; _ -> False)
      it "keeps the native startup default on the abstract built-in Actor" $ do
        (_,env) <- checked "actor Child(): pass\n"
        case Acton.Env.findQName Builtin.qnActor env of
          I.NAct _ (S.ActorParams S.Abstract _ _) _ members _ _ ->
            lookup (S.name "__startup__") members `shouldSatisfy` (\i -> case i of Just I.NDef{} -> True; _ -> False)
          _ -> expectationFailure "Expected an abstract Actor with a startup implementation"
      forM_ [ ("instantiation", "actor Base: pass\nactor Child():\n    instance = Base()\n")
            , ("arguments to abstract parents", "actor Base: pass\nactor Child() < Base(): pass\n")
            , ("a field replacing an abstract method", "actor Base:\n    read: () -> int\nactor Child() < Base:\n    read = lambda: 7\n")
            , ("mutable implementations of immutable attributes", "actor Base:\n    value: int\nactor Child() < Base:\n    var value = 7\n")
            ] $ \(label,source) -> it ("rejects " ++ label) $
              checked source `shouldThrow` (\e -> case e of OtherError{} -> True; _ -> False)
      it "allows a shared signature to describe a default method and an abstract requirement" $ do
        (typed,_) <- checked "actor Base:\n    first, second: () -> int\n    pure def first() -> int: return second()\nactor Child() < Base:\n    pure def second() -> int: return 7\n"
        E.evaluate (rnf typed)
      it "checks explicit signatures implementing abstract methods" $
        checked "actor Base:\n    read: () -> int\nactor Child() < Base:\n    read: (int) -> int\n    pure def read(x: int) -> int: return x\n"
          `shouldThrow` (\(_ :: TypeError) -> True)
      it "checks the types of attributes implementing abstract requirements" $
        checked "actor Base:\n    value: int\nactor Child() < Base:\n    value = 'wrong'\n"
          `shouldThrow` (\(_ :: TypeError) -> True)

    describe "Actor ancestry kinds" $ do
      let checkedKinds source = do
            parsed <- P.parseModule (S.modName ["actor_ancestry_kinds"]) "<actor_ancestry_kinds>" source Nothing
            env <- Acton.Env.mkEnv systemTypes env0 parsed
            checked <- Acton.Kinds.check env parsed
            return (env,checked)
          child checked = head [d | S.Decl _ ds <- S.mbody checked, d@S.Actor{} <- ds, S.dname d == S.name "Child"]
          kindError KindError{} = True
          kindError _ = False
          unsupported label (NotYet _ doc) = label `isInfixOf` show doc
          unsupported _ _ = False
          lambdaKinds (S.Lambda _ (S.PosPar _ (Just (S.TUni _ arg)) _ S.PosNIL) S.KwdNIL _ (S.TUni _ fx)) = do
            S.uvkind arg `shouldBe` S.KType
            S.uvkind fx `shouldBe` S.KFX
          lambdaKinds e = expectationFailure (show e)
      it "checks generic abstract actors and their actor and protocol bases" $ do
        (_,checked) <- checkedKinds $ unlines
          [ "protocol SomeProtocol[T]: pass"
          , "actor Parent[T]: pass"
          , "actor Child[T] < (Parent[T], SomeProtocol[T]):"
          , "    def identity(value: T) -> T: return value"
          ]
        let d = child checked
        S.actorParams d `shouldBe` S.ActorParams S.Abstract S.PosNIL S.KwdNIL
        case (S.qbinds d,S.bounds d) of
          ([S.QBind v _],[parent,protocol]) -> do
            S.tvkind v `shouldBe` S.KType
            S.tcargs parent `shouldBe` [S.tVar v]
            S.tcargs protocol `shouldBe` [S.tVar v]
          _ -> expectationFailure (show d)
      it "checks positional and keyword base arguments, including lambda kinds" $ do
        (_,checked) <- checkedKinds $ unlines
          [ "actor Parent[T](callback: (T) -> T, adapt: (T) -> T): pass"
          , "actor Child[T](value: T) < Parent[T](lambda item: item, adapt=lambda item: item): pass"
          ]
        case S.actorInit (child checked) of
          Just (S.Call _ _ (S.PosArg positional S.PosNil) (S.KwdArg _ keyword S.KwdNil)) -> do
            lambdaKinds positional
            lambdaKinds keyword
          _ -> expectationFailure (show checked)
      it "preserves a parameterless base constructor invocation" $ do
        (_,checked) <- checkedKinds "actor Parent(): pass\nactor Child() < Parent(): pass\n"
        case S.actorInit (child checked) of
          Just (S.Call _ _ p k) -> (p,k) `shouldBe` (S.PosNil,S.KwdNil)
          _ -> expectationFailure (show checked)
      forM_ [ ("base type arguments", "actor Parent[T]: pass\nactor Child < Parent[int, str]: pass\n")
            , ("abstract actor bodies", "actor Child:\n    method: () -> list[int, str]\n")
            , ("non-protocol trailing bases", "actor Child() < Actor, object: pass\n")
            ] $ \(label,source) -> it ("rejects invalid kinds in " ++ label) $
              checkedKinds source `shouldThrow` kindError

    describe "Function type defaults" $ do
      let parseType source = do
            ast <- liftIO $ P.parseModuleSerial (S.modName ["defaults"]) "defaults.act" ("f: " ++ source ++ "\n") Nothing
            case S.mbody ast of
              [S.Signature _ _ sc _] -> return (S.sctype sc)
              _ -> error (show ast)
      forM_ [ "(int = 1) -> int"
            , "(str, int = 1, bool = True) -> int"
            , "(x: int = 1) -> int"
            , "(int = 1, x: str = \"hello\") -> int"
            , "com(int = make(1, 2), x: int = 3 if ready else 4) -> None"
            , "(int = 1, *A, x: int = 2, **B) -> int"
            , "((int) -> int = lambda x: x) -> int"
            , "((int, str) = (1, \"one\")) -> int"
            ] $ \source -> it ("round-trips " ++ source) $ do
              expectChunkedParseMatchesSerial ("f: " ++ source ++ "\n")
              t <- parseType source
              prettyText t `shouldBe` source
              reparsed <- parseType (prettyText t)
              reparsed `shouldBe` t
      it "keeps positional defaults positional and keyword defaults named" $ do
        t <- parseType "(int = 1, x: int = 2) -> int"
        case t of
          S.TFun _ _ (S.TRow _ S.PRow n _ (Just p) (S.TNil _ S.PRow))
                     (S.TRow _ S.KRow k _ (Just q) (S.TNil _ S.KRow)) _ -> do
            n `shouldBe` S.nWild
            k `shouldBe` S.name "x"
            S.dexpr p `shouldBe` S.eInt 1
            S.dexpr q `shouldBe` S.eInt 2
            S.dsource p `shouldBe` S.dexpr p
          _ -> expectationFailure (show t)
      it "omits declaration parameter names when printing positional defaults" $ do
        let d = S.DfltExpr (S.eInt 1) (S.eInt 1)
            t = S.tFun S.fxPure (S.tDefRow S.PRow (S.name "argument") Builtin.tInt d S.posNil) S.kwdNil Builtin.tInt
        prettyText t `shouldBe` "(__builtin__.int = 1) -> __builtin__.int"
      forM_ [ "(int = 1,)", "(x: int = 1)", "(str, int = 1)" ] $ \source ->
        it ("rejects defaults in tuple type " ++ source) $
          parseModuleTest ("f: " ++ source ++ "\n") `shouldSatisfy` either (const True) (const False)

    describe "Callable type aliases" $ do
      it "uses the expanded alias for the result, effect and argument rows" $ do
        let alias = S.name "Callback"
            callback = S.name "callback"
            enabled = S.name "enabled"
            fun = S.tFun S.fxCom (S.posRow Builtin.tInt S.posNil)
                    (S.kwdRow enabled Builtin.tBool S.kwdNil) Builtin.tInt
            env = Acton.Env.define
              [(alias, I.NType [] fun Nothing), (callback, I.NVar (S.tCon $ S.TC (S.NoQ alias) []))] env0
            call = S.Call NoLoc (S.eVar callback) (S.PosArg (S.eInt 6) S.PosNil)
                     (S.KwdArg enabled (S.Bool NoLoc True) S.KwdNil)
        QuickType.qType env QuickType.accept call `shouldBe` (Builtin.tInt, S.fxCom, call)

    describe "Function type default checking" $ do
      forM_ [ ("a wrong-typed default", "f: (x: int = \"bad\") -> int\npure def f(x: int) -> int: return x\n")
            , ("an unrestricted call", "f: (x: int = len([])) -> int\npure def f(x: int) -> int: return x\n")
            , ("a parameter dependency", "f: (x: int, y: int = x) -> int\npure def f(x: int, y: int) -> int: return y\n")
            , ("an invalid nested default", "pure def f(callback: (int = \"bad\") -> int) -> int: return callback()\n")
            ] $ \(label,source) -> it ("rejects " ++ label) $
              typecheckSource env0 "invalid_type_default" source `shouldThrow` anyException

    describe "Exported default visibility" $ do
      forM_ [ ("a function default", "pure def f(x: int = _secret) -> int: return x")
            , ("a signature default", "f: (x: int = _secret) -> int\npure def f(x: int) -> int: return x")
            , ("a returned function type", "pure def f() -> (int = _secret) -> int: return lambda x: x")
            , ("a type alias", "type Callback = (int = _secret) -> int")
            , ("a private alias in a public signature", "type _Callback = (int = _secret) -> int\npure def f(callback: _Callback) -> int: return callback(1)")
            , ("a container default", "pure def f(x: list[int] = [_secret]) -> list[int]: return x")
            , ("an inherited actor method", "actor _Base():\n    pure def f(x: int = _secret) -> int: return x\nactor Example() < _Base(): pass")
            , ("an actor constructor", "actor Example(x: int = _secret): pass")
            , ("an actor method", "actor Example():\n    pure def f(x: int = _secret) -> int: return x")
            , ("a class constructor", "class Example(object):\n    pure def __init__(self, x: int = _secret): pass")
            ] $ \(label,source) -> it ("rejects a private name in " ++ label) $
              typecheckSource env0 "private_default" ("_secret = 31\n" ++ source ++ "\n") `shouldThrow` (\e -> case e of
                OtherError _ message -> "Default in exported signature refers to private name" `isInfixOf` message
                _ -> False)
      it "allows defaults of private functions and private methods to use private names" $ do
        _ <- typecheckSource env0 "private_default" $ unlines
          [ "_secret = 31"
          , "pure def _f(x: int = _secret) -> int: return x"
          , "actor Example():"
          , "    pure def _f(x: int = _secret) -> int: return x"
          , "pure def f() -> int: return _f()"
          ]
        return () :: IO ()
      it "allows an override to replace an inherited private default" $ do
        _ <- typecheckSource env0 "public_override" $ unlines
          [ "_secret = 31"
          , "actor _Base():"
          , "    pure def f(x: int = _secret) -> int: return x"
          , "actor Example() < _Base():"
          , "    pure def f(x: int = 1) -> int: return x"
          ]
        return () :: IO ()
      it "allows a private import alias referring to a public symbol" $ do
        let origin = S.modName ["defaults_origin"]
            env = Acton.Env.addMod origin [] [(S.name "answer", I.NVar Builtin.tInt)] Nothing env0
        _ <- typecheckSource env "public_default" $ unlines
          [ "import defaults_origin as _origin"
          , "pure def f(x: int = _origin.answer) -> int: return x"
          ]
        return () :: IO ()

    describe "Inherited default expressions" $ do
      forM_ ["class", "actor"] $ \kind -> it ("publishes the overriding " ++ kind ++ " default expression") $ do
        let source = if kind == "class" then unlines
              [ "class Base(object):"
              , "    def __init__(self): pass"
              , "    pure def m(self, x: int = 1) -> int: return x"
              , "class Child(Base):"
              , "    pure def m(self, x: int = 2) -> int: return x"
              ] else unlines
              [ "actor Base():"
              , "    pure def m(x: int = 1) -> int: return x"
              , "actor Child() < Base():"
              , "    pure def m(x: int = 2) -> int: return x"
              ]
            moduleName = S.modName ["override_defaults"]
        parsed <- P.parseModule moduleName "override_defaults.act" source Nothing
        env <- Acton.Env.mkEnv systemTypes env0 parsed
        kinded <- Acton.Kinds.check env parsed
        (I.NModule _ te _, _, _, _) <- Acton.Types.reconstruct Nothing Nothing env kinded Nothing
        let members = case lookup (S.name "Child") te of
              Just (I.NClass _ _ ms _ _) -> ms
              Just (I.NAct _ _ _ ms _ _) -> ms
              _ -> error "missing Child"
            Just (I.NDef sc _ _) = Acton.Env.findAttrInfoIn (S.name "m") members
            defaults (S.TRow _ _ _ _ d r) = maybe [] (:[]) d ++ defaults r
            defaults _ = []
            ds = defaults (S.posrow $ S.sctype sc) ++ defaults (S.kwdrow $ S.sctype sc)
        map S.dexpr ds `shouldBe` [S.eInt 2]

    describe "Communication effects" $ do
      let hierarchy =
            [ (S.FXPure, [S.FXPure,S.FXMut,S.FXCom,S.FXProc,S.FXAction])
            , (S.FXMut, [S.FXMut,S.FXProc])
            , (S.FXProc, [S.FXProc])
            , (S.FXAction, [S.FXAction])
            , (S.FXCom, [S.FXCom,S.FXProc])
            ]
          effects = map fst hierarchy
          included a b = maybe False (elem b) (lookup a hierarchy)
          ordered = sort . map show
      forM_ effects $ \a -> do
        it ("enumerates the bounds of " ++ show a) $ do
          ordered (Solver.allAbove env0 (S.tTFX a)) `shouldBe`
            ordered [S.tTFX b | b <- effects, included a b]
          ordered (Solver.allBelow (initTypeEnv env0) (S.tTFX a)) `shouldBe`
            ordered [S.tTFX b | b <- effects, included b a]
          let infos = TypeEnv.tyinfos0
              matching = [info | info <- IM.elems infos, TypeEnv.tywild info == S.tTFX a]
          length matching `shouldBe` 1
          forM_ matching $ \info -> do
            ordered [TypeEnv.tywild (infos IM.! i) | i <- IS.toList (TypeEnv.tyabove info)] `shouldBe`
              ordered [S.tTFX b | b <- effects, included a b]
            ordered [TypeEnv.tywild (infos IM.! i) | i <- IS.toList (TypeEnv.tybelow info)] `shouldBe`
              ordered [S.tTFX b | b <- effects, included b a]
        forM_ effects $ \b ->
          it ("compares and combines " ++ show a ++ " with " ++ show b) $ do
            Acton.Env.subeffect a b `shouldBe` included a b
            Acton.Env.castable env0 (S.tTFX a) (S.tTFX b) `shouldBe`
              ((included a b && (a,b) /= (S.FXPure,S.FXAction)) || (a == S.FXMut && b == S.FXPure))
            let lower = [c | c <- effects, included c a, included c b]
                upper = [c | c <- effects, included a c, included b c]
                greatest = [c | c <- lower, all (`included` c) lower]
                least = [c | c <- upper, all (included c) upper]
            Acton.Env.glb env0 (S.tTFX a) (S.tTFX b) `shouldBe`
              (S.tTFX <$> listToMaybe greatest)
            Acton.Env.lub env0 (S.tTFX a) (S.tTFX b) `shouldBe`
              (S.tTFX <$> listToMaybe least)
      it "preserves old binary tags and round-trips the new effects" $ do
        forM_ (zip [0..] effects) $ \(tag,fx) -> do
          Data.Binary.encode fx `shouldBe` BL.pack [tag]
          Data.Binary.decode (Data.Binary.encode fx) `shouldBe` fx
      it "distinguishes the public hashes of all five effects" $ do
        let info fx = I.NDef (S.monotype $ S.tFun (S.tTFX fx) S.posNil S.kwdNil S.tNone) S.NoDec Nothing
        length (nub $ map (publicHashFor . info) effects) `shouldBe` length effects
      forM_ effects $ \fx -> do
        let word = prettyText fx
        it ("uses " ++ word ++ " as an annotation and as an ordinary name") $ do
          S.isKeyword word `shouldBe` False
          let src = unlines
                [ word ++ " def annotated() -> int:"
                , "    return 1"
                , "def " ++ word ++ "(" ++ word ++ ": int) -> int:"
                , "    return " ++ word
                , "def closures():"
                , "    f = " ++ word ++ " lambda: 1"
                , "    xs = [x for x in [1] if " ++ word ++ " lambda: True]"
                , "    return (f, xs)"
                ]
          expectChunkedParseMatchesSerial src
          ast <- liftIO $ P.parseModuleSerial (S.modName ["communication"]) "communication.act" src Nothing
          let defs = [d | S.Decl _ ds <- S.mbody ast, d@S.Def{} <- ds]
          map S.dfx (take 1 defs) `shouldBe` [S.tTFX fx]
          reparsed <- liftIO $ P.parseModuleSerial (S.modName ["communication"]) "communication.act" (prettyText ast) Nothing
          prettyText reparsed `shouldBe` prettyText ast
      it "infers com when a function calls both pure and com functions" $ do
        ast <- typecheckSource env0 "communication_join" $ unlines
          [ "def combine(f: pure() -> None, g: com() -> None):"
          , "    f()"
          , "    g()"
          ]
        fmap S.dfx (findTypedDef "combine" ast) `shouldBe` Just S.fxCom
      forM_ [("pure","com"),("mut","com"),("com","mut"),("com","proc")] $ \(bodyFx,callFx) ->
        it ("rejects " ++ callFx ++ " calls in a " ++ bodyFx ++ " body") $ do
          let src = unlines [bodyFx ++ " def invalid(f: " ++ callFx ++ "() -> None):", "    f()"]
          result <- liftIO $ E.try (typecheckSource env0 "communication_invalid" src)
          case result of
            Left (_ :: TypeError) -> pure ()
            Right _ -> expectationFailure "Unexpectedly accepted incompatible effects"
    describe "Constraint variable graph indexes" $ do
      let vs = [S.UV S.KType 0 n | n <- [5,11,29]]
          graphs = [ordered | edges <- subsequences [(x,y) | x <- vs, y <- vs],
                              ordered <- [edges,reverse edges,edges ++ take 1 edges]]
          env = TE.initTypeEnv env0
          info = TE.noinfo 0
      it "preserves closure order and the first reported cycle" $
        forM_ graphs $ \edges ->
          Solver.varclose edges `shouldBe` referenceVarclose edges
      it "preserves simplifications for every observable subset" $
        forM_ graphs $ \edges -> case referenceVarclose edges of
          Left _ -> pure ()
          Right cl -> do
            let Just vi = Solver.varinfo $
                  [TE.Cast info env (S.tUni x) (S.tUni y) | (x,y) <- edges] ++
                  [TE.Cast info env (S.tUni $ head vs) Builtin.tInt,
                   TE.Cast info env Builtin.tInt (S.tUni $ last vs)]
            forM_ (subsequences vs) $ \obs ->
              Solver.gsimp vi cl obs edges `shouldBe` referenceGsimp vi cl obs edges
    describe "Effect inference" $ do
      let env = TE.initTypeEnv env0
          info = TE.noinfo 0
          solve te cs = fst <$> Solver.solve env (const True) te [] cs
      forM_ ["pure", "action", "mut", "proc"] $ \fx ->
        forM_ ["inferred", "defaults", "signature"] $ \form -> do
          let label = fx ++ " (" ++ form ++ ")"
              source method = unlines $ ["actor Worker():"] ++
                ["    " ++ method ++ ": action(" ++ fx ++ "() -> None) -> None" | form == "signature"] ++
                [ "    def " ++ method ++ "(cb" ++
                    (if form == "signature" then "" else ": " ++ fx ++ "() -> None") ++
                    (if form == "defaults" then ", count: int = 1" else "") ++ "):"
                , "        cb()"
                ]
          it ("seals public actor callback effects: " ++ label) $ do
            result <- E.try (do
              typed <- typecheckSource env0 "actor_callback_seal" (source "apply")
              E.evaluate (rnf typed)) :: IO (Either TypeError ())
            case result of
              Right _ | fx `elem` ["pure", "action"] -> pure ()
              Left (TypeError _ message) | fx `elem` ["mut", "proc"] ->
                message `shouldSatisfy` isPrefixOf "Leaking actor seal:"
              Left err -> expectationFailure (show err)
              Right _ -> expectationFailure "Expected the callback effect to leak the actor seal"
          it ("allows private actor callback effects: " ++ label) $ do
            typed <- typecheckSource env0 "private_actor_callback" (source "_apply")
            E.evaluate (rnf typed)
      it "keeps the temporary mut-to-pure cast out of effect bounds" $ do
        Acton.Env.castable env S.fxMut S.fxPure `shouldBe` True
        Solver.allAbove env S.fxMut `shouldSatisfy` notElem S.fxPure
        Solver.allBelow env S.fxPure `shouldSatisfy` notElem S.fxMut
      forM_ [("mut_callback_in_pure", unlines
                [ "pure def apply(cb: mut() -> int) -> int:"
                , "    return cb()" ])
            , ("nested_sum_comprehension",
                "values = [sum([i * i for i in range(k)]) for k in range(1, 4)]\n")
            , ("local_initialization", unlines
                [ "def finish(values: list[int], n: int):"
                , "    values.append(n)"
                , "    if n > 0:"
                , "        parse(n - 1)"
                , "pure def parse(n: int) -> list[int]:"
                , "    values: list[int] = []"
                , "    finish(values, n)"
                , "    return values" ])
            , ("local_initialization_result", unlines
                [ "def finish(values: list[int], n: int) -> int:"
                , "    values.append(n)"
                , "    return parse(n - 1) if n > 0 else len(values)"
                , "pure def parse(n: int) -> int:"
                , "    values: list[int] = []"
                , "    return finish(values, n)" ])] $ \(label,src) ->
        it ("retains temporary mut-to-pure compatibility for " ++ label) $ do
          typed <- typecheckSource env0 label src
          E.evaluate (rnf typed)
          when (label `elem` ["local_initialization", "local_initialization_result"]) $ do
            fmap S.dfx (findTypedDef "finish" typed) `shouldBe` Just S.fxMut
            fmap S.dfx (findTypedDef "parse" typed) `shouldBe` Just S.fxPure
      forM_ [("pure",S.fxPure,S.fxPure), ("mut",S.fxMut,S.fxMut),
             ("proc",S.fxProc,S.fxProc), ("action",S.fxAction,S.fxProc)] $ \(label,source,expected) ->
        it ("resolves the value-unwrapping effect for " ++ label ++ " without contextual bounds") $ do
          let (remaining, inferred) = TE.runTypeM $ do
                fx <- TE.newUnivarOfKind S.KFX env
                w <- TE.newWitness
                let wrapped = S.TC (S.GName (S.modName ["$"]) (S.name "Unwrapped")) [fx]
                _ <- Solver.reduce [] [TE.Proto info env w source wrapped]
                remaining <- TE.collectDeferred
                inferred <- TE.usubst fx
                return (remaining,inferred)
          length remaining `shouldBe` 0
          inferred `shouldBe` expected
      it "infers com for a discarded action call" $ do
        typed <- typecheckSource env0 "discarded_action" $ unlines
          [ "def send(cb: action(int) -> int):", "    cb(1)" ]
        fmap S.dfx (findTypedDef "send" typed) `shouldBe` Just S.fxCom
      forM_ [("value", "    return cb(1)"),
             ("nested", "    sink(cb(1))")] $ \(label,body) ->
        it ("requires proc for an action result in " ++ label ++ " position") $ do
          let src = unlines
                [ "com def invalid(cb: action(int) -> int, sink: action(int) -> None):", body ]
          result <- E.try (typecheckSource env0 "action_result" src >>= E.evaluate . rnf) :: IO (Either TypeError ())
          case result of
            Left _ -> pure ()
            Right _ -> expectationFailure "Expected awaiting an action reply to require proc"
      it "finds wrapped effects using the single shared effect parameter" $ do
        forM_ [(S.fxPure,[S.fxPure]), (S.fxMut,[S.fxMut]),
               (S.fxProc,[S.fxProc,S.fxAction]), (S.fxAction,[])] $ \(fx,expected) -> do
          let wrapped = S.TC (S.GName (S.modName ["$"]) (S.name "Wrapped")) [fx]
              candidates = Solver.allBelowProto env wrapped
          length candidates `shouldBe` length expected
          forM_ expected $ \candidate -> candidates `shouldSatisfy` elem candidate
      it "prefers pure across an Unwrapped bound in every constraint order" $ do
        forM_ (permutations [0,1,2,3]) $ \order -> do
          let (remaining, inferred) = TE.runTypeM $ do
                signature <- TE.newUnivarOfKind S.KFX env
                body <- TE.newUnivarOfKind S.KFX env
                selected <- TE.newUnivarOfKind S.KFX env
                unwrapped <- TE.newUnivarOfKind S.KFX env
                selectW <- TE.newWitness
                unwrapW <- TE.newWitness
                callW <- TE.newWitness
                let wrapped = S.TC (S.GName (S.modName ["$"]) (S.name "Unwrapped")) [unwrapped]
                    cs = [ TE.Sub info env selectW S.fxPure selected
                         , TE.Proto info env unwrapW selected wrapped
                         , TE.Sub info env callW unwrapped body
                         , TE.Cast info env body signature ]
                    te = [(S.name "method", I.NVar (S.tFun signature S.posNil S.kwdNil S.tNone))]
                remaining <- solve te [cs !! i | i <- order]
                inferred <- TE.usubst [signature,body,selected,unwrapped]
                return (remaining,inferred)
          length remaining `shouldBe` 0
          inferred `shouldBe` replicate 4 S.fxPure
      it "infers optional int when None lower bounds meet integer results" $ do
        typed <- typecheckSource env0 "none_lower_bounds" $ unlines
          [ "pure def choose(flag: bool, n: int):"
          , "    return None if flag else n"
          , "def last(items: list[int]):"
          , "    result = None"
          , "    for item in items:"
          , "        result = item"
          , "    return result"
          ]
        forM_ ["choose","last"] $ \function ->
          case lookup (S.name function) (QuickType.envOf $ S.mbody typed) of
            Just (I.NDef sc _ _) -> S.restype (S.sctype sc) `shouldBe` S.tOpt Builtin.tInt
            _ -> expectationFailure ("Expected the inferred signature of " ++ function)
      it "places pure below action while keeping action separate from proc" $ do
        Acton.Env.subeffect S.FXPure S.FXAction `shouldBe` True
        Acton.Env.castable env S.fxPure S.fxAction `shouldBe` False
        Acton.Env.subeffect S.FXAction S.FXProc `shouldBe` False
        Acton.Env.castable env S.fxAction S.fxProc `shouldBe` False
        Acton.Env.castable env S.fxAction S.fxPure `shouldBe` False
        Solver.allAbove env S.fxPure `shouldSatisfy` elem S.fxAction
        Solver.allBelow env S.fxAction `shouldSatisfy` elem S.fxPure
        Solver.allAbove env S.fxAction `shouldBe` [S.fxAction]
        Solver.allBelow env S.fxProc `shouldSatisfy` notElem S.fxAction
        Solver.dnClosed env S.fxAction `shouldBe` False
      it "joins pure with action but has no join of action with mut or proc" $ do
        forM_ [(S.fxPure, Just S.fxAction), (S.fxMut, Nothing), (S.fxProc, Nothing)] $ \(a,expected) -> do
          Acton.Env.lub env a S.fxAction `shouldBe` expected
          Acton.Env.lub env S.fxAction a `shouldBe` expected
          Acton.Env.glb env a S.fxAction `shouldBe` Just S.fxPure
          Acton.Env.glb env S.fxAction a `shouldBe` Just S.fxPure
      it "keeps action calls distinct from explicit sends and awaits" $ do
        let callback = S.name "callback"
            fn = S.tFun S.fxAction S.posNil S.kwdNil Builtin.tInt
            callEnv = Acton.Env.define [(callback,I.NVar fn)] env
        QuickType.typeOf callEnv (S.eCall (S.eVar callback) []) `shouldBe` Builtin.tInt
        QuickType.fxOf callEnv (S.eCall (S.eVar callback) []) `shouldBe` S.fxAction
        let sent = S.eCall (S.eAsync $ S.eVar callback) []
        QuickType.fxOf callEnv sent `shouldBe` S.fxCom
        QuickType.fxOf callEnv (S.eAwait sent) `shouldBe` S.fxProc
      forM_ [("action_as_proc", unlines
                [ "pure def as_proc(a: action() -> int) -> proc() -> int:"
                , "    return a" ])
            , ("action_proc_join", unlines
                [ "pure def choose(flag: bool, a: action() -> int, p: proc() -> int):"
                , "    return a if flag else p" ])] $ \(label,src) ->
        it ("rejects " ++ label ++ " without an explicit adapter") $ do
          result <- E.try (do
            typed <- typecheckSource env0 label src
            E.evaluate (rnf typed)) :: IO (Either TypeError ())
          case result of
            Left _ -> pure ()
            Right _ -> expectationFailure "Expected incompatible action and proc effects"
      it "accepts pure functions and lambdas as action callbacks" $ do
        typed <- typecheckSource env0 "pure_action_callback" $ unlines
          [ "pure def pure_value() -> int:"
          , "    return 1"
          , "pure def accept(cb: action() -> int) -> None:"
          , "    pass"
          , "pure def use() -> None:"
          , "    accept(pure_value)"
          , "    accept(lambda: 1)"
          ]
        typed `shouldSatisfy` const True
      it "exposes a stateful actor method with defaults as an action" $ do
        typed <- typecheckSource env0 "default_actor_effect" $ unlines
          [ "actor Counter():"
          , "    var count = 0"
          , "    def add(n: int = 1) -> int:"
          , "        count += n"
          , "        return count"
          , "pure def callback(counter: Counter):"
          , "    return counter.add"
          ]
        case lookup (S.name "callback") (QuickType.envOf $ S.mbody typed) of
          Just (I.NDef sc _ _) -> S.effect (S.restype $ S.sctype sc) `shouldBe` S.fxAction
          _ -> expectationFailure "Expected the inferred signature of callback"
      it "infers action when a pure argument computation precedes a tail action call" $ do
        typed <- typecheckSource env0 "pure_action_lambda" $ unlines
          [ "pure def combine(p: pure(int) -> int, a: action(int) -> int):"
          , "    return lambda x: a(p(x))"
          ]
        case lookup (S.name "combine") (QuickType.envOf $ S.mbody typed) of
          Just (I.NDef sc _ _) -> S.effect (S.restype $ S.sctype sc) `shouldBe` S.fxAction
          _ -> expectationFailure "Expected the inferred signature of combine"

      it "infers proc for a non-tail action call outside an actor" $ do
        typed <- typecheckSource env0 "non_tail_action_lambda" $ unlines
          [ "pure def combine(p: pure() -> int, a: action() -> bool):"
          , "    return lambda: p() if a() else p()"
          ]
        case lookup (S.name "combine") (QuickType.envOf $ S.mbody typed) of
          Just (I.NDef sc _ _) -> S.effect (S.restype $ S.sctype sc) `shouldBe` S.fxProc
          _ -> expectationFailure "Expected the inferred signature of combine"

      it "keeps str calls pure outside an actor" $ do
        typed <- typecheckSource env0 "pure_string_conversion" $ unlines
          [ "pure def stringify(value: int) -> str:"
          , "    return str(value)"
          ]
        case lookup (S.name "stringify") (QuickType.envOf $ S.mbody typed) of
          Just (I.NDef sc _ _) -> S.effect (S.sctype sc) `shouldBe` S.fxPure
          _ -> expectationFailure "Expected the inferred signature of stringify"

      it "keeps native value formatting pure outside an actor" $ do
        typed <- typecheckSource env0 "pure_value_formatting" $ unlines
          [ "pure def show(item: value) -> str:"
          , "    return item.__str__() + item.__repr__() + repr(item)"
          ]
        case lookup (S.name "show") (QuickType.envOf $ S.mbody typed) of
          Just (I.NDef sc _ _) -> S.effect (S.sctype sc) `shouldBe` S.fxPure
          _ -> expectationFailure "Expected the inferred signature of show"

      it "joins pure and action function values at action" $ do
        typed <- typecheckSource env0 "pure_action_choice" $ unlines
          [ "pure def choose(flag: bool, p: pure(int) -> int, a: action(int) -> int):"
          , "    return p if flag else a"
          ]
        case lookup (S.name "choose") (QuickType.envOf $ S.mbody typed) of
          Just (I.NDef sc _ _) -> S.effect (S.restype $ S.sctype sc) `shouldBe` S.fxAction
          _ -> expectationFailure "Expected the inferred signature of choose"
      it "keeps callback effects general under a proc upper bound" $ do
        let (remaining, inferred) = TE.runTypeM $ do
              fx <- TE.newUnivarOfKind S.KFX env
              let callback = S.tFun fx S.posNil S.kwdNil S.tNone
                  consumer = S.tFun S.fxPure (S.posRow callback S.posNil) S.kwdNil S.tNone
              remaining <- solve [(S.name "consumer", I.NVar consumer)] [TE.Cast info env fx S.fxProc]
              inferred <- TE.usubst fx
              return (remaining, inferred)
        length remaining `shouldBe` 0
        inferred `shouldBe` S.fxProc
      forM_ [ ("prefers pure under a proc upper bound", \fx -> [TE.Cast info env fx S.fxProc], S.fxPure)
            , ("requires action under a Cast action upper bound", \fx -> [TE.Cast info env fx S.fxAction], S.fxAction)
            , ("preserves a mut lower bound", \fx -> [TE.Cast info env S.fxMut fx], S.fxMut)
            , ("preserves an action lower bound", \fx -> [TE.Cast info env S.fxAction fx], S.fxAction)
            ] $ \(name, constraints, expected) -> it name $ do
        let (remaining, inferred) = TE.runTypeM $ do
              fx <- TE.newUnivarOfKind S.KFX env
              remaining <- solve [(S.name "effect", I.NVar fx)] (constraints fx)
              inferred <- TE.usubst fx
              return (remaining, inferred)
        length remaining `shouldBe` 0
        inferred `shouldBe` expected

      it "prefers pure under a witnessed action upper bound" $ do
        let (remaining, inferred) = TE.runTypeM $ do
              fx <- TE.newUnivarOfKind S.KFX env
              w <- TE.newWitness
              remaining <- solve [(S.name "effect", I.NVar fx)] [TE.Sub info env w fx S.fxAction]
              inferred <- TE.usubst fx
              return (remaining,inferred)
        length remaining `shouldBe` 0
        inferred `shouldBe` S.fxPure

    describe "Effect-preserving eta reduction" $ do
      let f = S.eVar (S.name "callee")
          x = S.name "argument"
          forwarded fx = S.Lambda NoLoc (S.pospar [(x,Builtin.tInt)]) S.KwdNIL
                           (S.eCall f [S.eVar x]) fx
      forM_ [("Transform", Transform.eta), ("Normalizer", Acton.Normalizer.eta)] $ \(label, eta) ->
        describe label $ do
          it "reduces a pure forwarding lambda" $
            eta (forwarded S.fxPure) `shouldBe` f
          forM_ [("mut",S.fxMut),("proc",S.fxProc),("action",S.fxAction)] $ \(effect,fx) ->
            it ("preserves the " ++ effect ++ " calling convention") $
              eta (forwarded fx) `shouldBe` forwarded fx

      let captured = S.name "captured"
          producer = S.eCall (S.eVar $ S.name "producer") []
          capturedAdapter sourceFX targetFX =
            S.Let NoLoc [S.sAssign (S.pVar captured $ S.tFun sourceFX
                            (S.posRow Builtin.tInt S.posNil) S.kwdNil Builtin.tInt) producer]
              (S.Lambda NoLoc (S.pospar [(x,Builtin.tInt)]) S.KwdNIL
                (S.eCall (S.eVar captured) [S.eVar x]) targetFX)
      forM_ [("mut",S.fxMut),("proc",S.fxProc),("action",S.fxAction)] $ \(effect,fx) ->
        it ("eliminates an identity " ++ effect ++ " adapter without delaying its producer") $
          Transform.trans Transform.env0 (capturedAdapter fx fx) `shouldBe` producer
      it "keeps an adapter whose effect differs from its captured function" $
        Transform.trans Transform.env0 (capturedAdapter S.fxAction S.fxProc)
          `shouldBe` capturedAdapter S.fxAction S.fxProc

    describe "Tuple field conversions" $ do
      it "converts the selected callback rather than its containing tuple" $ do
        let env = TE.initTypeEnv env0
            info = TE.noinfo 0
            field = S.name "callback"
            callback = S.tFun S.fxProc (S.posRow Builtin.tInt S.posNil) S.kwdNil Builtin.tInt
            tuple = S.tTupleK (S.kwdRow field callback S.kwdNil)
            (w, eqs) = TE.runTypeM $ do
              w <- TE.newWitness
              eqs <- Solver.reduce [] [TE.Sel info env w tuple field callback]
              return (w,eqs)
            value = S.eVar (S.name "callbacks")
            use = S.eCall (S.eVar w) [value]
            reduced = Transform.wtrans Transform.env0 (TE.bindWits eqs ++ [S.sExpr use])
            valueEnv = Acton.Env.define [(S.name "callbacks",I.NVar tuple)] env
        case reduced of
          [S.Expr _ e] -> QuickType.typeOf valueEnv e `shouldBe` callback
          _ -> expectationFailure "Expected a selected callback expression"

    describe "Effect bound aggregation" $ do
      let env = TE.initTypeEnv env0
          info = TE.noinfo 0
          solve constraints = TE.runTypeM $ do
            fx <- TE.newUnivarOfKind S.KFX env
            ws <- replicateM 2 TE.newWitness
            let te = [(S.name "effect", I.NVar fx)]
            (remaining, eqs) <- Solver.oldSimplify env te (constraints fx ws)
            (remaining, eqs) <- Solver.solve env (const True) te eqs remaining
            (,,) <$> TE.usubst fx <*> pure remaining <*> TE.usubst eqs
          semanticUpper fx ws = [TE.Sub info env w fx S.fxAction | w <- ws]
          cases =
            [ ("semantic upper bounds", S.fxPure, \fx ws -> semanticUpper fx ws ++
                [TE.Cast info env S.fxPure fx])
            , ("mixed semantic and cast upper bounds", S.fxPure, \fx ws -> semanticUpper fx ws ++
                [TE.Cast info env S.fxPure fx, TE.Cast info env fx S.fxCom,
                 TE.Cast info env fx S.fxProc])
            , ("semantic lower bounds", S.fxAction, \fx ws ->
                [TE.Sub info env w S.fxPure fx | w <- ws] ++
                [TE.Cast info env S.fxAction fx])
            ]
      forM_ cases $ \(label, expected, constraints) ->
        it ("preserves conversion witnesses with " ++ label) $ do
          let (fx, remaining, eqs) = solve constraints
          fx `shouldBe` expected
          length remaining `shouldBe` 0
          length eqs `shouldBe` 2
          let p = S.posRow Builtin.tInt S.posNil
              source = S.tFun S.fxPure p S.kwdNil Builtin.tInt
              target = S.tFun S.fxAction p S.kwdNil Builtin.tInt
              witnessEnv = Acton.Env.define
                [(w,I.NDef sc S.NoDec Nothing) | TE.Eqn _ w sc _ <- eqs] env
          forM_ eqs $ \(TE.Eqn _ w sc _) -> do
            map S.tvkind (S.qbound $ S.scbind sc) `shouldBe` [S.PRow,S.KRow,S.KType]
            QuickType.typeOf witnessEnv (S.tApp (S.eVar w) [p,S.kwdNil,Builtin.tInt])
              `shouldBe` S.tFun S.fxPure (S.posRow source S.posNil) S.kwdNil target
      it "still rejects incompatible representation-preserving lower bounds" $ do
        let result = solve $ \fx _ ->
              [TE.Cast info env S.fxPure fx, TE.Cast info env S.fxAction fx]
        outcome <- E.try (E.evaluate $ let (fx,_,_) = result in rnf fx) :: IO (Either TypeError ())
        case outcome of
          Left _ -> pure ()
          Right _ -> expectationFailure "Expected incompatible pure and action casts"

    describe "Generic effect witnesses" $ do
      let env = TE.initTypeEnv env0
          info = TE.noinfo 0
          solveEffect from to = TE.runTypeM $ do
            w <- TE.newWitness
            (remaining, eqs) <- Solver.solve env (const True) [] [] [TE.Sub info env w from to]
            return (w, remaining, eqs)
          shapes = [ (S.posNil, S.kwdNil, Builtin.tInt)
                   , (S.posRow Builtin.tStr S.posNil,
                      S.kwdRow (S.name "flag") Builtin.tBool S.kwdNil, Builtin.tStr)
                   ]
      it "gives one effect witness a generic function-transforming signature" $ do
        let (w, remaining, eqs) = solveEffect S.fxPure S.fxMut
        length remaining `shouldBe` 0
        case eqs of
          [TE.Eqn _ _ sc _] -> do
            map S.tvkind (S.qbound $ S.scbind sc) `shouldBe` [S.PRow, S.KRow, S.KType]
            let witnessEnv = Acton.Env.define [(w,I.NDef sc S.NoDec Nothing)] env
            forM_ shapes $ \(p,k,r) -> do
              let expected = S.tFun S.fxPure (S.posRow (S.tFun S.fxPure p k r) S.posNil)
                                   S.kwdNil (S.tFun S.fxMut p k r)
              QuickType.typeOf witnessEnv (S.tApp (S.eVar w) [p,k,r]) `shouldBe` expected
          _ -> expectationFailure "Expected a single generic witness equation"
      it "types function-subtyping adapters before reducing their effect witnesses" $ do
        forM_ shapes $ \(p,k,r) -> do
          let source = S.tFun S.fxPure p k r
              target = S.tFun S.fxMut p k Builtin.tValue
              (w, remaining, eqs) = TE.runTypeM $ do
                w <- TE.newWitness
                (remaining, eqs) <- Solver.solve env (const True) [] [] [TE.Sub info env w source target]
                return (w, remaining, eqs)
              f = S.name "function"
              witnessEnv = Acton.Env.define ((f,I.NVar source) :
                [(n,I.NDef sc S.NoDec Nothing) | TE.Eqn _ n sc _ <- eqs]) env
              expressions = [e | TE.Eqn _ n _ e <- eqs, n == w]
          length remaining `shouldBe` 0
          length [() | TE.Eqn _ _ sc _ <- eqs, not (null $ S.scbind sc)] `shouldBe` 1
          case expressions of
            [e] -> QuickType.typeOf witnessEnv e `shouldBe`
              S.tFun S.fxPure (S.posRow source S.posNil) S.kwdNil target
            _ -> expectationFailure "Expected the function-subtyping adapter"
          let use = S.sExpr $ S.eCall (S.eVar w) [S.eVar f]
              reduced = Transform.wtrans Transform.env0 (TE.bindWits eqs ++ [use])
          reduced `shouldBe` [S.sExpr (S.eVar f)]
      it "types pure-to-action conversion before and after reduction and captures its argument" $ do
        Acton.Env.castable env S.fxPure S.fxAction `shouldBe` False
        forM_ shapes $ \(p,k,r) -> do
          let (w, remaining, eqs) = solveEffect S.fxPure S.fxAction
              source = S.tFun S.fxPure p k r
              target = S.tFun S.fxAction p k r
              factory = S.name "factory"
              factoryType = S.tFun S.fxProc S.posNil S.kwdNil source
              expression = S.eCall (S.eVar factory) []
              witnessEnv = Acton.Env.define ((factory,I.NVar factoryType) :
                [(n,I.NDef sc S.NoDec Nothing) | TE.Eqn _ n sc _ <- eqs]) env
              use = S.eCall (S.tApp (S.eVar w) [p,k,r]) [expression]
              reduced = Transform.wtrans Transform.env0 (TE.bindWits eqs ++ [S.sExpr use])
          length remaining `shouldBe` 0
          QuickType.typeOf witnessEnv use `shouldBe` target
          QuickType.fxOf witnessEnv use `shouldBe` S.fxProc
          case reduced of
            [S.Expr _ e@(S.Let _ [S.Assign _ [_] captured] S.Lambda{})] -> do
              captured `shouldBe` expression
              QuickType.typeOf witnessEnv e `shouldBe` target
              QuickType.fxOf witnessEnv e `shouldBe` S.fxProc
            _ -> expectationFailure "Expected eager capture followed by an action adapter"
      it "specializes generic effect witnesses after term substitution" $ do
        forM_ shapes $ \(p,k,r) -> do
          let (w, _, eqs) = solveEffect S.fxPure S.fxAction
              f = S.name "function"
              replacement = S.name "replacement"
              source = S.tFun S.fxPure p k r
              target = S.tFun S.fxAction p k r
              use = S.sExpr $ S.eCall (S.tApp (S.eVar w) [p,k,r]) [S.eVar f]
              substituted = Transform.termsubst [(f,S.eVar replacement)] (TE.bindWits eqs ++ [use])
              reduced = Transform.wtrans Transform.env0 substituted
              valueEnv = Acton.Env.define [(replacement,I.NVar source)] env
          case reduced of
            [S.Expr _ e@(S.Let _ [S.Assign _ [_] captured] S.Lambda{})] -> do
              captured `shouldBe` S.eVar replacement
              QuickType.typeOf valueEnv e `shouldBe` target
            _ -> expectationFailure "Expected a specialized action adapter after substitution"
      it "does not capture effect variables named A, B, or C" $ do
        forM_ [("A","B"), ("B","C"), ("C","A")] $ \(from,to) -> do
          let fx1 = S.tVar $ S.TV S.KFX (S.name from)
              fx2 = S.tVar $ S.TV S.KFX (S.name to)
              sc = Solver.effectWitnessSchema fx1 fx2
              w = S.Internal S.Witness "fresh" 0
              witnessEnv = Acton.Env.define [(w,I.NDef sc S.NoDec Nothing)] env
          map S.tvkind (S.qbound $ S.scbind sc) `shouldBe` [S.PRow, S.KRow, S.KType]
          forM_ shapes $ \(p,k,r) -> do
            let expected = S.tFun S.fxPure (S.posRow (S.tFun fx1 p k r) S.posNil)
                                 S.kwdNil (S.tFun fx2 p k r)
            QuickType.typeOf witnessEnv (S.tApp (S.eVar w) [p,k,r]) `shouldBe` expected
      it "reduces two differently instantiated uses of the same witness to identities" $ do
        let (w, _, eqs) = solveEffect S.fxPure S.fxMut
            args = zip shapes [S.eVar (S.name "first"), S.eVar (S.name "second")]
            uses = [ S.sExpr $ S.eCall (S.tApp (S.eVar w) [p,k,r]) [f]
                   | ((p,k,r),f) <- args ]
        Transform.wtrans Transform.env0 (TE.bindWits eqs ++ uses)
          `shouldBe` map (S.sExpr . snd) args
      it "keeps unresolved effect subtyping until a typed witness can be selected" $ do
        let (remaining, eqs, inferred) = TE.runTypeM $ do
              fx <- TE.newUnivarOfKind S.KFX env
              w <- TE.newWitness
              (remaining, eqs) <- Solver.solve env (const True) [(S.name "effect", I.NVar fx)] []
                [TE.Sub info env w S.fxMut fx]
              inferred <- TE.usubst fx
              return (remaining, eqs, inferred)
        length remaining `shouldBe` 0
        inferred `shouldBe` S.fxMut
        case eqs of
          [TE.Eqn _ _ sc _] -> length (S.scbind sc) `shouldBe` 3
          _ -> expectationFailure "Expected a generic effect witness after inference"
      it "retains monomorphic bindings for ordinary value witnesses" $ do
        let eqs = TE.runTypeM $ do
              w <- TE.newWitness
              snd <$> Solver.solve env (const True) [] [] [TE.Sub info env w Builtin.tInt Builtin.tValue]
        case TE.bindWits eqs of
          [S.Assign{}] -> return ()
          _ -> expectationFailure "Expected an ordinary witness assignment"

    describe "Raw operator result types" $ do
      let raw t n = S.UnBox t (S.eInt n)
          shifted t op = S.BinOp NoLoc (raw t 16) op (raw Builtin.tInt 1)
      forM_ [("u64", Builtin.tU64), ("u8", Builtin.tU8), ("i32", Builtin.tI32)] $ \(label, t) ->
        forM_ [S.ShiftL, S.ShiftR] $ \op ->
          it ("preserves " ++ label ++ " through " ++ show op ++ " with an int count") $
            QuickType.typeOf env0 (shifted t op) `shouldBe` t
      it "keeps a nested raw shift and mask free of atom casts" $ do
        let t = Builtin.tU64
            expr = S.BinOp NoLoc (S.Paren NoLoc (shifted t S.ShiftR)) S.BAnd
                     (S.Box t (raw t 255))
            (result, _, rewritten) = QuickType.qType env0 Acton.CodeGen.adjust expr
        result `shouldBe` t
        -- Source-level Expr equality does not compare Box/UnBox nodes.
        show rewritten `shouldBe` show expr
      it "still joins the types of boxed logical operands" $
        QuickType.typeOf env0 (S.BinOp NoLoc (S.eInt 1) S.Or (S.Float NoLoc 2 "2.0"))
          `shouldBe` Builtin.tAtom

    describe "Local witness sharing" $ do
      let w i = S.Internal S.Witness "test" i
          dep i = S.eVar (w i)
          bind i t e = S.Assign NoLoc [S.pVar (w i) t] e
          recipe e = S.eCallVar (S.name "Ctor") [e]
          emit e = S.Expr NoLoc e
          reduce = Transform.wtrans Transform.env0
          t = S.tCon (S.TC (S.noQ "WitnessType") [])
          a = dep 0
          first = bind 1 t (recipe a)
      it "compares alias-expanded dependency recipes" $ do
        reduce [bind 3 t a, first, bind 2 t (recipe (dep 3)), emit (dep 2)]
          `shouldBe` [first, emit (dep 1)]
      it "normalizes aliases of projected witnesses" $ do
        let projected = S.eDot a (S.name "component")
            first = bind 1 t (recipe projected)
        reduce [bind 3 t projected, first, bind 2 t (recipe (dep 3)), emit (dep 2)]
          `shouldBe` [first, emit (dep 1)]
      it "keeps different types, dependencies and constructors distinct" $ do
        let otherType = bind 2 S.tNone (recipe a)
            otherDep = bind 3 t (recipe (dep 7))
            otherCtor = bind 4 t (S.eCallVar (S.name "OtherCtor") [a])
            ss = [first, otherType, otherDep, otherCtor]
        reduce ss `shouldBe` ss
      it "checks exact equality within a fingerprint bucket" $ do
        let x = S.Async NoLoc a
            y = S.Await NoLoc a
            ss = [bind 1 t (recipe x), bind 2 t (recipe y)]
        Witness.witnessHash t (recipe x) `shouldBe` Witness.witnessHash t (recipe y)
        reduce ss `shouldBe` ss
      it "ignores source locations in the fingerprint and equality" $ do
        let atLocation = S.Call (Loc 10 20) (S.Var (Loc 11 12) (S.noQ "Ctor")) (S.posarg [a]) S.KwdNil
        Witness.witnessHash t atLocation `shouldBe` Witness.witnessHash t (recipe a)
        reduce [first, bind 2 t atLocation, emit (dep 2)] `shouldBe` [first, emit (dep 1)]
      it "matches type equality for optional defaults and type-variable kinds" $ do
        let row e = S.TRow NoLoc S.PRow (S.name "x") S.tNone (Just (S.DfltExpr e e)) S.posNil
            r1 = row (S.eInt 1)
            r2 = row (S.eInt 2)
            v1 = S.tVar (S.TV S.KType (S.name "A"))
            v2 = S.tVar (S.TV S.KWild (S.name "A"))
        r1 `shouldBe` r2
        Witness.witnessHash r1 a `shouldBe` Witness.witnessHash r2 a
        Witness.witnessHash v1 a `shouldBe` Witness.witnessHash v2 a
      it "does not share with a witness whose dependency is shadowed by a parameter" $ do
        let inner = S.Def NoLoc (S.name "inner") [] (S.pospar [(w 0,t)]) S.KwdNIL (Just S.tNone)
                        [bind 2 t (recipe a), emit (dep 2)] S.NoDec S.fxPure Nothing
            ss = [first, S.sDecl [inner]]
        reduce ss `shouldBe` ss
      it "retains safe reuse of a dominating witness" $ do
        let inner = S.Def NoLoc (S.name "inner") [] S.PosNIL S.KwdNIL (Just S.tNone)
                        [bind 2 t (recipe a), emit (dep 2)] S.NoDec S.fxPure Nothing
            expected = inner{ S.dbody = [emit (dep 1)] }
        reduce [first, S.sDecl [inner]] `shouldBe` [first, S.sDecl [expected]]
      it "invalidates recipes when a type variable is shadowed" $ do
        let tv = S.TV S.KType (S.name "A")
            generic = S.eCall (S.tApp (S.eVar (S.name "Ctor")) [S.tVar tv]) []
            inner = S.Def NoLoc (S.name "inner") [S.QBind tv []] S.PosNIL S.KwdNIL (Just S.tNone)
                        [bind 2 t generic, emit (dep 2)] S.NoDec S.fxPure Nothing
            ss = [bind 1 t generic, S.sDecl [inner]]
        reduce ss `shouldBe` ss
      it "keeps branches separate" $ do
        let ss = [S.sIf1 (S.eBool True) [first] [bind 2 t (recipe a)], bind 3 t (recipe a)]
        reduce ss `shouldBe` ss
      it "uses an existing witness only after its definition" $ do
        let second = bind 2 t (recipe a)
        reduce [emit (dep 2), first, second, emit (dep 2)]
          `shouldBe` [emit (dep 2), first, emit (dep 1)]
      it "handles many distinct recipes followed by aliases" $ do
        let count = 4000
            originals = [bind i t (recipe (S.eInt (fromIntegral i))) | i <- [1..count]]
            duplicates = [bind (count+i) t (recipe (S.eInt (fromIntegral i))) | i <- [1..count]]
        length (reduce (originals ++ duplicates)) `shouldBe` count
    describe "Static builtin witness stores" $ do
      let wit = S.Internal S.Witness "static-store" 0
          ord = S.Derived Builtin.nOrd Builtin.nInt
          sequence = S.Derived Builtin.nSequence Builtin.nList
          call n ts = S.eCall (S.tApp (S.eVar n) ts) []
          canonical n ts = S.eCall (S.tApp (S.eQVar (Builtin.gBuiltin n)) ts) []
          local = Acton.Env.define [(ord,I.NClass [] [] [] S.NoDec Nothing),
                                    (sequence,I.NClass [] [] [] S.NoDec Nothing)]
                    (Acton.Env.setMod Builtin.mBuiltin env0)
          env = Acton.Boxing.boxEnv local
          rhs = Acton.Boxing.staticWitnessRHS env wit
      it "qualifies local builtin constructor names in witness bindings" $ do
        rhs (call ord []) `shouldBe` canonical ord []
      it "retains erased type arguments when qualifying a static sequence witness" $ do
        let ts = [S.tVar (S.TV S.KType (S.name "A"))]
        rhs (call sequence ts) `shouldBe` canonical sequence ts
      it "qualifies static super-witness projections stored in fields" $ do
        let field = S.Internal S.Witness "Collection" 0
            value = S.Dot NoLoc (call sequence [S.tNone]) field
            target = S.Dot NoLoc (S.eVar (S.name "self")) wit
        Acton.Boxing.staticWitnessTargetRHS env target value
          `shouldBe` S.Dot NoLoc (canonical sequence [S.tNone]) field
      it "keeps ordinary construction and shadowed constructor values unchanged" $ do
        let value = call ord []
            shadow = Acton.Env.define [(ord, I.NVar S.tNone)] env
        Acton.Boxing.staticWitnessRHS env (S.name "ordinary") value `shouldBe` value
        Acton.Boxing.staticWitnessRHS shadow wit value `shouldBe` value
      it "emits static pointers for witness field assignments" $ do
        let holder = S.name "Holder"
            self = S.name "self"
            t = S.tCon (S.TC (Builtin.gBuiltin ord) [])
            te = [(holder,I.NClass [] [] [(wit,I.NVar t)] S.NoDec Nothing),
                  (self,I.NVar (S.tCon (S.TC (S.NoQ holder) [])))]
            target = S.Dot NoLoc (S.eVar self) wit
            stmt = S.MutAssign NoLoc target (rhs (call ord []))
            genenv = Acton.CodeGen.genEnv (Acton.Env.define te local)
            code = Pretty.render (fst (Acton.CodeGen.genV genenv stmt))
        code `shouldContain` "B_OrdD_intG_witness"
        ("B_OrdD_intG_new(" `isInfixOf` code) `shouldBe` False

    describe "Module witness registry" $ do
      let w i = S.Internal S.Witness "registry-test" i
          dep = S.eVar . w
          bind i e = S.Assign NoLoc [S.pVar (w i) S.tNone] e
          ctor = S.eCallVar (S.name "Ctor")
          emit = S.Expr NoLoc
          fun n qs ps b = S.Def NoLoc (S.name n) qs ps S.KwdNIL (Just S.tNone) b S.NoDec S.fxPure Nothing
          registry b = Witness.buildRegistry resolve (const False)
                         (S.Module (S.modName ["registry_test"]) [] Nothing b)
          resolve q | q `elem` map S.noQ ["Ctor", "OtherCtor"] = Just q
                    | otherwise = Nothing
          recipes = IM.elems . Witness.registryRecipes
          constructors g = [r | r <- recipes g, Witness.Constructor{} <- [Witness.recipeKind r]]
          lifetimes = map Witness.recipeLifetime . constructors
          roots = map Witness.bindingRecipe . Witness.registryBindings
          tv = S.TV S.KType (S.name "A")
          generic = S.eCall (S.tApp (S.eVar (S.name "Ctor")) [S.tVar tv]) []
      it "canonicalizes closed descriptions across functions while retaining both sites" $ do
        let g = registry [S.sDecl [fun "f" [] S.PosNIL [bind 1 (ctor [])],
                                  fun "g" [] S.PosNIL [bind 2 (ctor [])]]]
        length (constructors g) `shouldBe` 1
        length (Witness.registrySites g) `shouldBe` 2
        length (nub $ map Witness.siteScope $ Witness.registrySites g) `shouldBe` 2
        lifetimes g `shouldBe` [Witness.Closed]
      it "keeps identically named witness parameters in different functions distinct" $ do
        let ps = S.pospar [(w 0,S.tNone)]
            g = registry [S.sDecl [fun "f" [] ps [bind 1 (ctor [dep 0])],
                                  fun "g" [] ps [bind 2 (ctor [dep 0])]]]
        lifetimes g `shouldBe` replicate 2 Witness.ParameterDependent
        length (nub $ roots g) `shouldBe` 2
      it "recognizes an outer witness parameter captured by a nested function" $ do
        let inner = fun "inner" [] S.PosNIL [bind 2 (ctor [dep 0])]
            outer = fun "outer" [] (S.pospar [(w 0,S.tNone)])
                      [bind 1 (ctor [dep 0]), S.sDecl [inner]]
            g = registry [S.sDecl [outer]]
        lifetimes g `shouldBe` [Witness.ParameterDependent]
        length (nub $ roots g) `shouldBe` 1
        length (nub $ map Witness.bindingScope $ Witness.registryBindings g) `shouldBe` 2
      it "treats constructions from type parameters only as closed" $ do
        let inner = fun "inner" [S.QBind tv []] S.PosNIL [bind 3 generic]
            outer = fun "outer" [S.QBind tv []] S.PosNIL
                      [bind 1 generic, bind 2 generic, S.sDecl [inner]]
            g = registry [S.sDecl [outer]]
        lifetimes g `shouldBe` [Witness.Closed]
        length (nub $ roots g) `shouldBe` 1
      it "normalizes aliases and projections into dependency edges" $ do
        let project = S.eDot (dep 1) (S.name "component")
            g = registry [bind 1 (ctor []), bind 2 project, bind 3 (ctor [dep 2]),
                          bind 4 project, bind 5 (ctor [dep 4])]
            rs = roots g
        rs !! 1 `shouldBe` rs !! 3
        rs !! 2 `shouldBe` rs !! 4
        length (recipes g) `shouldBe` 3
        map (Set.size . Witness.recipeDependencies) (constructors g) `shouldBe` [0,1]
      it "distinguishes implementations and concrete type applications" $ do
        let typed t = S.eCall (S.tApp (S.eVar (S.name "Ctor")) [t]) []
            g = registry [bind 1 (ctor []), bind 2 (S.eCallVar (S.name "OtherCtor") []),
                          bind 3 (typed S.tNone), bind 4 (typed (S.tOpt S.tNone))]
        length (constructors g) `shouldBe` 4
      it "classifies local values and unsupported helper calls conservatively" $ do
        let f = fun "f" [] (S.pospar [(S.name "x",S.tNone)])
                    [bind 1 (ctor [S.eVar (S.name "x")]),
                     bind 2 (ctor [S.eCallVar (S.name "helper") []])]
        lifetimes (registry [S.sDecl [f]]) `shouldBe` [Witness.Untracked,Witness.Untracked]
      it "never merges descriptions that depend on a local variable" $ do
        let x = S.eVar (S.name "x")
            g = registry [S.Assign NoLoc [S.pVar (S.name "x") S.tNone] (S.eInt 1),
                          bind 1 (ctor [x]), S.MutAssign NoLoc x (S.eInt 2), bind 2 (ctor [x]),
                          bind 3 (ctor [x])]
        lifetimes g `shouldBe` replicate 3 Witness.Untracked
        length (nub $ roots g) `shouldBe` 3
      it "keeps forward or cyclic dependencies unknown" $ do
        let g = registry [bind 1 (ctor [dep 2]), bind 2 (ctor [dep 1])]
        lifetimes g `shouldBe` replicate 2 Witness.Untracked
      it "excludes declaration defaults and type default metadata" $ do
        let dflt = ctor []
            row = S.TRow NoLoc S.PRow (S.name "x") S.tNone
                    (Just (S.DfltExpr dflt dflt)) S.posNil
            f = fun "f" [] (S.PosPar (S.name "x") (Just row) (Just dflt) S.PosNIL) [S.sPass]
            g = registry [S.sDecl [f], bind 1 (S.eCall (S.tApp (S.eVar (S.name "Ctor")) [row]) [])]
        length (Witness.registrySites g) `shouldBe` 1
        lifetimes g `shouldBe` [Witness.Closed]
      it "does not merge expressions merely because their fingerprints collide" $ do
        let x = S.Async NoLoc (S.eInt 1)
            y = S.Await NoLoc (S.eInt 1)
            g = registry [bind 1 (ctor [x]), bind 2 (ctor [y])]
        Witness.expressionHash (ctor [x]) `shouldBe` Witness.expressionHash (ctor [y])
        length (constructors g) `shouldBe` 2
      it "indexes thousands of recipes without recursively expanding dependencies" $ do
        let count = 4000
            originals = [bind i (ctor [S.eInt (fromIntegral i)]) | i <- [1..count]]
            copies = [bind (count+i) (ctor [S.eInt (fromIntegral i)]) | i <- [1..count]]
            g = registry (originals ++ copies)
        length (constructors g) `shouldBe` count
        length (Witness.registrySites g) `shouldBe` 2*count

    describe "Function-local witness placement" $ do
      let q = S.qName ["witness_placement"] "Ctor"
          other = S.qName ["witness_placement"] "Other"
          info n | n `elem` [q,other] = Just n
                 | otherwise = Nothing
          resolve = info
          ctor = S.eCall (S.eQVar q)
          emit x = S.Expr NoLoc x
          call xs = S.eCallVar (S.name "consume") xs
          w i = S.Internal S.Witness "parameter" i
          dep = S.eVar . w
          wt = S.tCon (S.TC q [])
          bind i x = S.Assign NoLoc [S.pVar (w i) wt] x
          fun p b = S.Def NoLoc (S.name "f") [] p S.KwdNIL (Just S.tNone) b S.NoDec S.fxPure Nothing
          optimize = Witness.shareFunction info (const False)
          sites d = Witness.registrySites (Witness.buildFunctionRegistry resolve (const False) d)
          count = length . sites
          plain b = fun S.PosNIL b
      it "shares repeated inline constructors at their first statement" $ do
        let before = plain [emit (call [ctor [],ctor []])]
            after = optimize before
        count before `shouldBe` 2
        count after `shouldBe` 1
        length (S.dbody after) `shouldBe` 2
      it "reuses a constructor from an earlier binding in later inline arguments" $ do
        let d = plain [bind 1 (ctor []),emit (call [dep 1,ctor [],ctor []])]
        count (optimize d) `shouldBe` 1
      it "normalizes dependency aliases when comparing inline constructions" $ do
        let d = plain [bind 1 (ctor []),bind 2 (dep 1),emit (call [ctor [dep 1],ctor [dep 2]])]
        count (optimize d) `shouldBe` 2
      it "keeps sibling branches separate without speculative allocation" $ do
        let d = plain [S.sIf1 (S.eBool True) [emit (call [ctor []])] [emit (call [ctor []])]]
        optimize d `shouldBe` d
      it "shares within branches but exports no branch definition to a join" $ do
        let d = plain [S.sIf1 (S.eBool True) [emit (call [ctor [],ctor []])] [],
                       emit (call [ctor [],ctor []])]
        count (optimize d) `shouldBe` 2
      it "keeps new definitions inside zero-trip loop bodies" $ do
        let d = plain [S.While NoLoc (S.eBool False) [emit (call [ctor [],ctor []])] []]
            after = optimize d
        count after `shouldBe` 1
        length (S.dbody after) `shouldBe` 1
      it "reuses an existing outer definition inside a loop" $ do
        let d = plain [emit (call [ctor []]),S.While NoLoc (S.eBool False) [emit (call [ctor []])] []]
        count (optimize d) `shouldBe` 1
      it "does not lift constructors out of conditional expressions or short circuits" $ do
        let cond = S.Cond NoLoc (ctor []) (S.eBool True) (ctor [])
            short = S.BinOp NoLoc (S.eBool False) S.And (call [ctor [],ctor []])
        forM_ [cond,short] $ \e -> do
          let d = plain [emit e]
          optimize d `shouldBe` d
      it "uses a dominating definition in conditional expression branches" $ do
        let d = plain [emit (call [ctor []]),emit (S.Cond NoLoc (ctor []) (S.eBool True) (ctor []))]
        count (optimize d) `shouldBe` 1
      it "does not move elif constructions ahead of the first condition" $ do
        let d = plain [S.If NoLoc [S.Branch (S.eBool True) [],S.Branch (call [ctor [],ctor []]) []] []]
        optimize d `shouldBe` d
      it "shares generic witness parameters within their invocation" $ do
        let d = fun (S.pospar [(w 0,wt)]) [emit (call [ctor [dep 0],ctor [dep 0]])]
        count (optimize d) `shouldBe` 1
      it "excludes optional witness parameters" $ do
        let optional = fun (S.pospar [(w 0,S.tOpt wt)]) [emit (call [ctor [dep 0],ctor [dep 0]])]
        optimize optional `shouldBe` optional
      it "keeps different implementations and dependencies distinct" $ do
        let d = fun (S.pospar [(w 0,wt),(w 1,wt)])
                     [emit (call [ctor [dep 0],ctor [dep 1],S.eCall (S.eQVar other) [dep 0]])]
        optimize d `shouldBe` d
      it "preserves static witness fast paths and initializer ordering" $ do
        let d = plain [emit (call [ctor [],ctor []])]
        Witness.shareFunction info (const True) d `shouldBe` d
        forM_ [S.name "__init__",S.globalName "init"] $ \n ->
          optimize d{S.dname = n} `shouldBe` d{S.dname = n}
      it "does not share across nested functions or change default metadata" $ do
        let inner = plain [emit (call [ctor []])]
            d = fun (S.PosPar (S.name "x") (Just wt) (Just (ctor [])) S.PosNIL)
                      [emit (call [ctor []]),S.sDecl [inner]]
        optimize d `shouldBe` d
      it "is idempotent and uses fresh names" $ do
        let occupied = S.Internal S.Witness "shared" 0
            d = plain [S.Assign NoLoc [S.pVar occupied wt] (ctor []),emit (call [S.eVar occupied,ctor []])]
            once = optimize d
        optimize once `shouldBe` once
        count once `shouldBe` 1
      it "does not shadow an existing free witness name" $ do
        let global = S.Internal S.Witness "shared" 0
            d = plain [emit (call [S.eVar global,ctor [],ctor []])]
            after = optimize d
            g = Witness.buildFunctionRegistry resolve (const False) after
        (global `elem` map Witness.bindingName (Witness.registryBindings g)) `shouldBe` False
        count after `shouldBe` 1
      it "prunes one-use intermediate definitions while sharing nested recipes" $ do
        let nested = ctor [ctor []]
            d = plain [emit (call [nested,nested])]
            after = optimize d
        count after `shouldBe` 2
        length (S.dbody after) `shouldBe` 2
      it "treats exception handlers and finally blocks as separate regions" $ do
        let d = plain [S.Try NoLoc [emit (call [ctor [],ctor []])]
                        [S.Handler (S.ExceptAll NoLoc) [emit (call [ctor [],ctor []])]] []
                        [emit (call [ctor [],ctor []])]]
        count (optimize d) `shouldBe` 3
      it "handles thousands of unsupported constructor arguments conservatively" $ do
        let d = plain [emit (ctor [S.Async NoLoc (S.eInt (fromIntegral i))]) | i <- [1..4000::Int]]
        optimize d `shouldBe` d
      it "retains type arguments and distinguishes generic instantiations" $ do
        let info' n | n == q = Just q
                    | otherwise = Nothing
            typed t = S.eCall (S.tApp (S.eQVar q) [t]) []
            tv = S.TV S.KType (S.name "T")
            d = (plain [emit (call [typed (S.tVar tv),typed (S.tVar tv),typed S.tNone])]){S.qbinds = [S.QBind tv []]}
            after = Witness.shareFunction info' (const False) d
            rs = Witness.buildFunctionRegistry info' (const False) after
        length (Witness.registrySites rs) `shouldBe` 2

    describe "Module-wide witness placement" $ do
      let mn = S.modName ["pool_fixture"]
          q = S.qName ["pool_impl"] "Ctor"
          other = S.qName ["pool_impl"] "Other"
          info = M.fromList [(q,q),(other,other)]
          ctor = S.eCall (S.eQVar q)
          wt = S.tCon (S.TC q [])
          w i = S.Internal S.Witness "global" i
          emit x = S.Expr NoLoc x
          bind i e = S.Assign NoLoc [S.pVar (w i) wt] e
          fun n p b = S.Def NoLoc (S.name n) [] p S.KwdNIL (Just S.tNone) b S.NoDec S.fxPure Nothing
          plain n e = S.sDecl [fun n S.PosNIL [emit e]]
          modul = S.Module mn [] Nothing
          optimize = Witness.poolModule info (const Nothing)
          graph m = Witness.buildRegistry (`M.lookup` info) (const False) m
          sites = Witness.registrySites . graph
          count = length . sites
          globals m = [n | S.Assign _ [S.PVar _ n _] _ <- S.mbody m]
          firstCtor m = [q' | S.Assign _ _ (S.Call _ (S.Var _ q') _ _) <- S.mbody m]
          localQName n = S.GName mn (S.name n)
          localMake n = S.eCall (S.eQVar $ localQName n) []
          localInfo ns = M.union (M.fromList [(localQName n,localQName n) | n <- ns]) info
          localClass n b = S.sDecl [S.Class NoLoc (S.name n) [] [] [S.sDecl [initializer]] S.NoDec Nothing]
            where initializer = (fun "__init__" S.PosNIL b){S.dname=Builtin.initKW}
          poolError infos m = do
            r <- E.try (E.evaluate (length (S.mbody (Witness.poolModule infos (const Nothing) m))))
            case r of
              Left (E.ErrorCall msg) -> return msg
              Right _ -> expectationFailure "expected witness pooling to fail" >> return ""
      it "shares closed witnesses across functions and repeated invocations" $ do
        let m = modul [plain "first" (ctor []),plain "second" (ctor [])]
            after = optimize m
        count m `shouldBe` 2
        count after `shouldBe` 1
        map Witness.siteScope (sites after) `shouldBe` [0]
      it "promotes a single function site instead of allocating on every call" $ do
        let m = modul [plain "first" (ctor [])]
        map Witness.siteScope (sites $ optimize m) `shouldBe` [0]
      it "merges existing module bindings while retaining their global names" $ do
        let m = modul [bind 1 (ctor []),bind 2 (ctor []),plain "f" (S.eVar $ w 2)]
            after = optimize m
        count after `shouldBe` 1
        Set.fromList (globals after) `shouldBe` Set.fromList [w 1,w 2]
      it "keeps generic witnesses dependent on their invocation" $ do
        let f = fun "f" (S.pospar [(w 0,wt)]) [emit (ctor [S.eVar $ w 0])]
            m = modul [S.sDecl [f]]
        optimize m `shouldBe` m
      it "pools closed occurrences without rewriting a lifted witness parameter" $ do
        let make = S.eCall (S.eQVar other) [S.eVar $ w 0]
            closed = fun "closed" S.PosNIL [bind 0 (ctor []),emit make]
            generic = fun "lifted" (S.pospar [(w 0,wt)]) [emit make]
        forM_ [[closed,generic],[generic,closed]] $ \ds -> do
          let after = optimize (modul [S.sDecl ds])
              g = graph after
          firstCtor after `shouldBe` [q,other]
          [Witness.recipeLifetime (Witness.registryRecipes g IM.! Witness.siteRecipe site)
            | site <- Witness.registrySites g, Witness.siteScope site /= 0]
            `shouldBe` [Witness.ParameterDependent]
          [d | S.Decl _ ds' <- S.mbody after, d <- ds', S.dname d == S.name "lifted"]
            `shouldBe` [generic]
      it "distinguishes identically named methods in different classes" $ do
        let make = S.eCall (S.eQVar other) [S.eVar $ w 0]
            method p b = S.sDecl [fun "method" p b]
            cls n b = S.sDecl [S.Class NoLoc (S.name n) [] [] b S.NoDec Nothing]
            closed = cls "First" [method S.PosNIL [bind 0 (ctor []),emit make]]
            generic = cls "Second" [method (S.pospar [(w 0,wt)]) [emit make]]
            after = optimize (modul [closed,generic])
        firstCtor after `shouldBe` [q,other]
        (generic `elem` S.mbody after) `shouldBe` True
      it "distinguishes a nested function's shadowing witness parameter" $ do
        let make = S.eCall (S.eQVar other) [S.eVar $ w 0]
            inner = S.sDecl [fun "inner" (S.pospar [(w 0,wt)]) [emit make]]
            outer = fun "outer" S.PosNIL [bind 0 (ctor []),inner,emit make]
            after = optimize (modul [S.sDecl [outer]])
            g = graph after
        firstCtor after `shouldBe` [q,other]
        [Witness.recipeLifetime (Witness.registryRecipes g IM.! Witness.siteRecipe site)
          | site <- Witness.registrySites g, Witness.siteScope site /= 0]
          `shouldBe` [Witness.ParameterDependent]
      it "pools actor-identity witnesses" $ do
        let identity = S.GName (S.modName ["$"]) (S.name "IdentityActor")
            known = Set.singleton identity
            m = modul [plain "f" (S.eCall (S.eQVar identity) []),plain "g" (S.eCall (S.eQVar identity) [])]
            infos = Witness.witnessConstructors env0 known m
            after = Witness.poolWitnesses env0 known (const Nothing) m
            g = Witness.buildRegistry (`M.lookup` infos) (const False) after
        M.lookup identity infos `shouldBe` Just identity
        map Witness.siteScope (Witness.registrySites g) `shouldBe` [0]
      it "orders nested constructor dependencies before their users" $ do
        let m = modul [plain "f" (S.eCall (S.eQVar other) [ctor []])]
            after = optimize m
        firstCtor after `shouldBe` [q,other]
        map Witness.recipeLifetime (IM.elems $ Witness.registryRecipes $ graph after)
          `shouldSatisfy` all (== Witness.Closed)
      it "distinguishes selected implementations" $ do
        let m = modul [plain "f" (ctor []),plain "g" (S.eCall (S.eQVar other) [])]
        count (optimize m) `shouldBe` 2
      it "pools closed constructor fields inside witness initializers" $ do
        let m = modul [localClass "Owner" [emit (ctor [])]]
            after = Witness.poolModule (localInfo ["Owner"]) (const Nothing) m
        count after `shouldBe` 1
        map Witness.siteScope (sites after) `shouldBe` [0]
      it "initializes pooled fields before their containing witness" $ do
        let infos = localInfo ["Owner"]
            m = modul [plain "first" (localMake "Owner"),localClass "Owner" [emit (ctor [])]]
            after = Witness.poolModule infos (const Nothing) m
        firstCtor after `shouldBe` [q,localQName "Owner"]
        Witness.poolModule infos (const Nothing) after `shouldBe` after
      it "orders initializer dependencies through an explicit parent init call" $ do
        let parent = S.Derived (S.name "Parent") Names.altInit
            m = modul [plain "first" (localMake "Child"),
                       localClass "Child" [emit (S.eCall (S.eVar parent) [])],
                       localClass "Parent" [emit (ctor [])]]
            after = Witness.poolModule (localInfo ["Child","Parent"]) (const Nothing) m
        firstCtor after `shouldBe` [q,localQName "Child"]
      it "keeps receiver-dependent fields local inside an initializer" $ do
        let init = (fun "__init__" (S.pospar [(w 0,wt)])
                     [emit (ctor [S.eVar $ w 0]),emit (ctor [S.eDot (S.eVar $ w 0) (S.name "field")])])
                     {S.dname=Builtin.initKW}
            cls = S.sDecl [S.Class NoLoc (S.name "Owner") [] [] [S.sDecl [init]] S.NoDec Nothing]
            m = modul [cls]
        Witness.poolModule (localInfo ["Owner"]) (const Nothing) m `shouldBe` m
      it "reports a witness needed for its own construction" $ do
        let direct = modul [localClass "Owner" [emit (localMake "Owner")]]
            mutual = modul [localClass "First" [emit (localMake "Second")],
                            localClass "Second" [emit (localMake "First")],plain "cycle" (localMake "First")]
        forM_ [(["Owner"],direct),(["First","Second"],mutual)] $ \(ns,m) -> do
          msg <- poolError (localInfo ns) m
          msg `shouldContain` "cyclic witness construction"
      it "orders initializers that depend on each other" $ do
        let made n = S.eCall (S.eQVar $ localQName n) [S.eVar selfW]
            selfW = S.Internal S.Witness "self" 0
            knot n other = S.sDecl [S.Class NoLoc (S.name n) [] [] [S.sDecl [initializer]] S.NoDec Nothing]
              where initializer = (fun "__init__" (S.pospar [(selfW,wt)]) [emit (made other),emit (ctor [])]){S.dname=Builtin.initKW}
            m = modul [knot "First" "Second",knot "Second" "First",plain "f" (localMake "First")]
            after = Witness.poolModule (localInfo ["First","Second"]) (const Nothing) m
        firstCtor after `shouldBe` [q,localQName "First"]
      it "orders long initializer chains without expanding transitive requirements" $ do
        let names = ["Link" ++ show i | i <- [0..499::Int]]
            bodies = [[emit (localMake n)] | n <- tail names] ++ [[S.sPass]]
            m = modul (plain "first" (localMake $ head names) : zipWith localClass names bodies)
            after = Witness.poolModule (localInfo names) (const Nothing) m
        firstCtor after `shouldBe` map localQName (reverse names)
      it "handles globals read by witness initializers before constructing them" $ do
        let cn = S.name "LocalCtor"
            qc = S.GName mn cn
            init = (fun "__init__" S.PosNIL [emit (S.eVar $ w 1)]){S.dname=Builtin.initKW}
            cls = S.Class NoLoc cn [] [] [S.sDecl [init]] S.NoDec Nothing
            infos = M.insert qc qc info
            m = modul [S.sDecl [cls],plain "f" (S.eCall (S.eQVar qc) []),bind 1 (ctor [])]
            after = Witness.poolModule infos (const Nothing) m
        firstCtor after `shouldBe` [q,qc]
        (w 1 `elem` globals after) `shouldBe` True
      it "pools a constructor whose initializer is implemented in C" $ do
        let cn = S.name "LocalCtor"
            qc = S.GName mn cn
            init = (fun "__init__" S.PosNIL [emit S.eNotImpl]){S.dname=Builtin.initKW}
            cls = S.Class NoLoc cn [] [] [S.sDecl [init]] S.NoDec Nothing
            infos = M.insert qc qc info
            m = modul [S.sDecl [cls],plain "f" (S.eCall (S.eQVar qc) [])]
        firstCtor (Witness.poolModule infos (const Nothing) m) `shouldBe` [qc]
      it "reports a witness initializer that reads the witness it constructs" $ do
        let cn = S.name "LocalCtor"
            qc = S.GName mn cn
            init = (fun "__init__" S.PosNIL [emit (S.eVar $ w 1)]){S.dname=Builtin.initKW}
            cls = S.Class NoLoc cn [] [] [S.sDecl [init]] S.NoDec Nothing
            infos = M.insert qc qc info
            m = modul [S.sDecl [cls],bind 1 (S.eCall (S.eQVar qc) [])]
        msg <- poolError infos m
        msg `shouldContain` "cyclic witness construction"
      it "reports a witness initializer that reads other module state" $ do
        let cn = S.name "LocalCtor"
            qc = S.GName mn cn
            n = S.name "config"
            init = (fun "__init__" S.PosNIL [emit (S.eVar n)]){S.dname=Builtin.initKW}
            cls = S.Class NoLoc cn [] [] [S.sDecl [init]] S.NoDec Nothing
            infos = M.insert qc qc info
            m = modul [S.sDecl [cls],S.Assign NoLoc [S.pVar n Builtin.tInt] (S.eInt 1),plain "f" (S.eCall (S.eQVar qc) [])]
        msg <- poolError infos m
        msg `shouldContain` "reads config"
      it "pools function constructions in modules with a C extension" $ do
        let external = S.sDecl [fun "external" S.PosNIL [emit S.eNotImpl]]
            m = modul [external,plain "f" (ctor [])]
        map Witness.siteScope (sites $ optimize m) `shouldBe` [0]
      it "keeps documentation strings in class bodies" $ do
        let doc = emit (S.mkStringLit "class documentation after a method")
            method = S.sDecl [fun "method" S.PosNIL [S.sPass]]
            cls = S.sDecl [S.Class NoLoc (S.name "Data") [] [] [method,doc] S.NoDec Nothing]
            after = optimize (modul [cls,plain "f" (ctor [])])
        map Witness.siteScope (sites after) `shouldBe` [0]
        (cls `elem` S.mbody after) `shouldBe` True
      it "uses qualified globals when a function shadows their original name" $ do
        let f = fun "f" (S.pospar [(w 1,wt)]) [emit (ctor [])]
            m = modul [bind 1 (ctor []),S.sDecl [f]]
            after = optimize m
        Set.member (S.GName mn $ w 1) (Set.fromList $ Names.freeQ (S.mbody after)) `shouldBe` True
      it "is idempotent" $ do
        let m = modul [bind 1 (ctor []),plain "f" (S.eCall (S.eQVar other) [ctor []])]
            after = optimize m
        optimize after `shouldBe` after

    describe "Witness statistics" $ do
      it "reports constructions at module level and left in functions" $ do
        let q = S.qName ["stats_impl"] "Ctor"
            resolve n = if n == q then Just q else Nothing
            ctor = S.eCall (S.eQVar q)
            w = S.Internal S.Witness "stats"
            fun n ps b = S.Def NoLoc (S.name n) [] ps S.KwdNIL (Just S.tNone) b S.NoDec S.fxPure Nothing
            m = S.Module (S.modName ["stats_test"]) [] Nothing
                  [S.Assign NoLoc [S.pVar (w 1) S.tNone] (ctor []),
                   S.sDecl [fun "f" S.PosNIL [S.Expr NoLoc (ctor [])],
                            fun "g" (S.pospar [(w 0,S.tNone)]) [S.Expr NoLoc (ctor [S.eVar (w 0)])]]]
            stats = Witness.sharingStats resolve (const False) m
            number key = AeTypes.parseMaybe (Ae.withObject "stats" (Ae..: key)) stats :: Maybe Int
        map number ["module_level","functions_closed","functions_parameter_dependent","functions_untracked"]
          `shouldBe` map Just [1,1,1,0]

    describe "Zig syntax" $ do
      let i64 = Z.Lit "i64"
          (a, b, c) = (Z.Id "a", Z.Id "b", Z.Id "c")
          call f = Z.Do (Z.Id f Z..$ [])
          use x = Z.Discard (Z.Id "use" Z..$ [Z.Id x])
          local x = Z.Local x (Just i64)
          -- The lines of a function f with these parameters and this body
          f ps body = lines $ Z.text $ Z.moduleFile [Z.Fn "" "f" [ (p, i64) | p <- ps ] False Z.void body]
          text e = case f [] [Z.Discard e] of
                     [_, l, _] -> drop (length ("    _ = " :: String)) (init l)
                     ls        -> unlines ls
          x -+ y = Z.binary "-" x y
          x -* y = Z.binary "*" x y
      it "makes a variable that changes a var, and any other a const" $
        f [] [local "x" (Z.num 1), local "y" (Z.num 2), Z.set (Z.Id "x") (Z.Id "y"), use "x"] `shouldBe`
          [ "fn f() void {", "    var x: i64 = 1;", "    const y: i64 = 2;", "    x = y;", "    _ = use(x);", "}" ]
      it "takes the address of a var, but not to reach what a pointer leads to" $
        f [] [local "x" (Z.num 1), Z.Do (Z.Id "g" Z..$ [Z.Addr (Z.Id "x")]), Z.Local "p" Nothing a, Z.Do (Z.Id "g" Z..$ [Z.Addr (Z.Id "p" Z..?. "next")])] `shouldBe`
          [ "fn f() void {", "    var x: i64 = 1;", "    g(&x);", "    const p = a;", "    g(&p.?.next);", "}" ]
      it "leaves out a variable that nothing uses, unless its value does something" $
        f [] [local "x" (Z.num 1), Z.Local "y" (Just i64) (Z.Id "x"), Z.Local "z" Nothing (Z.Id "g" Z..$ []), local "w" (Z.Id "g" Z..$ [])] `shouldBe`
          [ "fn f() void {", "    _ = g();", "    const w: i64 = g();", "    _ = &w;", "}" ]
      it "copies a parameter that changes, and has no name for an unused one" $
        f ["x", "y", "z"] [Z.set (Z.Id "x") (Z.Id "y"), use "x"] `shouldBe`
          [ "fn f(x_par: i64, y: i64, _: i64) void {", "    var x = x_par;", "    x = y;", "    _ = use(x);", "}" ]
      it "sees a use inside a block, a condition and the next round of a loop" $
        f [] [local "i" (Z.num 0), Z.While (Z.binary "<" (Z.Id "i") a) Nothing (Just "i") [Z.When [(b, Just "v", [use "v"]), (c, Just "w", [])] [call "g"]]] `shouldBe`
          [ "fn f() void {", "    var i: i64 = 0;", "    while (i < a) : (i += 1) {", "        if (b) |v| {", "            _ = use(v);"
          , "        } else if (c) |_| {} else {", "            g();", "        }", "    }", "}" ]
      it "has no name for a value that an arm of a switch does not use" $
        f [] [Z.Switch a [(Z.Enum "x", Just "v", Z.Id "g" Z..$ [Z.Id "v"]), (Z.Enum "y", Just "w", Z.Id "h" Z..$ [])]] `shouldBe`
          [ "fn f() void {", "    switch (a) {", "        .x => |v| g(v),", "        .y => h(),", "    }", "}" ]
      it "needs no braces for a block at the end of a block" $
        f [] [Z.Do (Z.Block Nothing [call "g"]), Z.Do (Z.Block Nothing [call "h", Z.Do (Z.Block Nothing [call "i"])])] `shouldBe`
          [ "fn f() void {", "    {", "        g();", "    }", "    h();", "    i();", "}" ]
      it "writes the parentheses that the order of the operators needs" $ do
        text ((a -+ b) -+ c) `shouldBe` "a - b - c"
        text (a -+ (b -+ c)) `shouldBe` "a - (b - c)"
        text ((a -* b) -+ (b -* c)) `shouldBe` "a * b - b * c"
        text ((a -+ b) -* c) `shouldBe` "(a - b) * c"
        text (Z.Prefix "-" (a -+ b) -* c) `shouldBe` "-(a - b) * c"
        text (Z.Prefix "!" (Z.Id "g" Z..$ [a -+ b])) `shouldBe` "!g(a - b)"
        text (Z.Unwrap (Z.Prefix "-" a)) `shouldBe` "(-a).?"
        text (Z.Op "and" [Z.binary "or" a b, Z.binary "==" (a -+ b) c]) `shouldBe` "(a or b) and a - b == c"
        text (Z.binary "&" (a -+ b) (Z.num 1)) `shouldBe` "(a - b) & 1"
      it "writes the parentheses that Zig demands between operators" $ do
        text (Z.binary "or" (Z.binary "and" a b) c) `shouldBe` "(a and b) or c"
        text (Z.binary "or" a (Z.binary "or" b c)) `shouldBe` "a or b or c"
        text (Z.binary "%" (Z.binary "*" a b) c) `shouldBe` "(a * b) % c"
        text (Z.binary "*" (Z.binary "%" a b) c) `shouldBe` "(a % b) * c"
        text (Z.binary "+" (Z.binary "%" a b) c) `shouldBe` "a % b + c"
        text (Z.binary "|" (Z.binary "&" a b) c) `shouldBe` "(a & b) | c"
        text (Z.binary "==" (Z.binary "==" a b) c) `shouldBe` "(a == b) == c"
        text (Z.binary "==" (Z.binary "orelse" a b) c) `shouldBe` "(a orelse b) == c"
        text (Z.If a b c -+ a) `shouldBe` "(if (a) b else c) - a"
        text (Z.If a (Z.If a b c) (Z.If a b c)) `shouldBe` "if (a) (if (a) b else c) else if (a) b else c"
        text (Z.binary "orelse" a (Z.Return Nothing)) `shouldBe` "a orelse return"
      it "gives what the compiler made up a plain name that nothing else has" $
        f [] [local "$x" a, local "x" b, local "$type" c, local "$1y" a, use "$x", use "x", use "$type", use "$1y"] `shouldBe`
          [ "fn f() void {", "    const x_: i64 = a;", "    const x: i64 = b;", "    const type_: i64 = c;", "    const _1y: i64 = a;"
          , "    _ = use(x_);", "    _ = use(x);", "    _ = use(type_);", "    _ = use(_1y);", "}" ]
      it "knows where its lines come from" $ do
        let (at1, at2, at3, at4) = (Loc 1 1, Loc 2 2, Loc 3 3, Loc 4 4)
            file = Z.moduleFile
              [ Z.Const False "x" a
              , Z.Fn "" "f" [] False Z.void
                  [ Z.Line at1, call "g"
                  , Z.Line at2, Z.When [(a, Nothing, [call "h", Z.Line at3, call "i"])] [], call "j"
                  , Z.Line at4, local "unused" b ]
              , Z.Fn "" "k" [] False Z.void [call "l", Z.Line at3, call "m"] ]
        zip (lines (Z.text file)) (Z.places file) `shouldBe`
          [ ("const x = a;", NoLoc), ("", NoLoc)
          , ("fn f() void {", at1), ("    g();", at1)
          , ("    if (a) {", at2), ("        h();", at2), ("        i();", at3), ("    }", at2), ("    j();", at2), ("}", at2)
          , ("", NoLoc)
          , ("fn k() void {", NoLoc), ("    l();", NoLoc), ("    m();", at3), ("}", at3) ]
      it "writes the places as lines and columns" $
        Acton.CodeGenZig.lineMap "../a.act" "# \229\228\n\nx = 1\n" [NoLoc, Loc 6 11, Loc 10 11] `shouldBe`
          unlines ["../a.act", "1:1", "1:1", "3:1", "3:5"]
      it "imports the modules that the file names, under the last part of their names" $
        Z.text (Z.moduleFile [Z.Imports, Z.Const False "x" (Z.Module "a.b" Z..> "x"), Z.Const False "y" (Z.Module "c.b" Z..> "type"), Z.Const False "z" (Z.Module "__builtin__" Z..> "int")]) `shouldBe`
          unlines [ "const B = @import(\"__builtin__\");", "const b = @import(\"a.b\");", "const c_b = @import(\"c.b\");"
                  , "const x = b.x;", "const y = c_b.@\"type\";", "const z = B.int;" ]
      it "writes the exports of a struct at the end of the file" $
        Z.text (Z.moduleFile [Z.Const True "T" (Z.Struct "struct" [Z.Field "x" i64, Z.Var "y" i64 (Z.num 0), Z.Export (Z.Id "T" Z..> "y") "T_y"]), Z.Const False "z" (Z.num 0)]) `shouldBe`
          unlines [ "pub const T = struct {", "    x: i64,", "    var y: i64 = 0;", "};", "", "const z = 0;", ""
                  , "comptime { @export(&T.y, .{ .name = \"T_y\" }); }" ]

    describe "Zon (build.zig.zon)" $ do
      let deps src = case Zon.parseZon src of
                       Left e  -> error ("parse failed: " ++ e)
                       Right v -> Zon.zonDependencies v
      it "escapes Zig string contents and preserves Unicode" $ do
        let value = "packages/wid\"gets\\dir\n\r\t\0\x01\&a\x1f\x7f/\x00e5\x1f600"
        Zon.escapeString value `shouldBe`
          "packages/wid\\\"gets\\\\dir\\n\\r\\t\\x00\\x01a\\x1f\\x7f/\x00e5\x1f600"
        Zon.parseZon ("\"" ++ Zon.escapeString value ++ "\"") `shouldBe` Right (Zon.ZString value)
        Zon.escapeString "" `shouldBe` ""
      it "extracts url/hash and defaults lazy to false" $ do
        let src = unlines
              [ ".{"
              , "    .name = .demo,"
              , "    .version = \"0.0.0\","
              , "    .fingerprint = 0x1234abcd5678ef00,"
              , "    .dependencies = .{"
              , "        .zlib_upstream = .{"
              , "            .url = \"https://example.com/zlib.tar.gz\","
              , "            .hash = \"N-V-__deadbeef\","
              , "            .lazy = false,"
              , "        },"
              , "    },"
              , "    .paths = .{ \"\" },"
              , "}"
              ]
        deps src `shouldBe`
          [ ("zlib_upstream", Zon.ZonDep (Just "https://example.com/zlib.tar.gz") (Just "N-V-__deadbeef") Nothing False) ]
      it "skips line comments and tolerates trailing commas" $ do
        let src = unlines
              [ ".{"
              , "    // a comment"
              , "    .dependencies = .{"
              , "        .a = .{ .url = \"u1\", .hash = \"h1\" }, // trailing comment"
              , "        .b = .{ .path = \"vendor/b\", },"
              , "    },"
              , "}"
              ]
        deps src `shouldBe`
          [ ("a", Zon.ZonDep (Just "u1") (Just "h1") Nothing False)
          , ("b", Zon.ZonDep Nothing Nothing (Just "vendor/b") False)
          ]
      it "records lazy = true" $ do
        let src = ".{ .dependencies = .{ .x = .{ .url = \"u\", .hash = \"h\", .lazy = true } } }"
        deps src `shouldBe` [ ("x", Zon.ZonDep (Just "u") (Just "h") Nothing True) ]
      it "returns no dependencies when the field is absent or empty" $ do
        deps ".{ .name = .demo, .version = \"1.0.0\" }" `shouldBe` []
        deps ".{ .dependencies = .{} }" `shouldBe` []
      it "is robust to field order (dependencies before metadata)" $ do
        let src = ".{ .dependencies = .{ .a = .{ .url = \"u\", .hash = \"h\" } }, .name = .demo }"
        deps src `shouldBe` [ ("a", Zon.ZonDep (Just "u") (Just "h") Nothing False) ]
      it "strips a leading UTF-8 BOM (zig accepts it)" $ do
        deps ("\xFEFF" ++ ".{ .dependencies = .{ .a = .{ .url = \"u\", .hash = \"h\" } } }")
          `shouldBe` [ ("a", Zon.ZonDep (Just "u") (Just "h") Nothing False) ]
      it "skips char, hex and multiline-string sibling fields before dependencies" $ do
        let src = unlines
              [ ".{"
              , "    .name = .demo,"
              , "    .fingerprint = 0xdead_beef_1234_5678,"
              , "    .ch = 'z',"
              , "    .note ="
              , "        \\\\hello"
              , "        \\\\world"
              , "    ,"
              , "    .dependencies = .{ .a = .{ .url = \"u\", .hash = \"h\", .lazy = true } },"
              , "    .paths = .{ \"\", \"src\" },"
              , "}"
              ]
        deps src `shouldBe` [ ("a", Zon.ZonDep (Just "u") (Just "h") Nothing True) ]
      it "readZonDependencies: missing file -> no deps; real file parses" $
        withSystemTempDirectory "zon" $ \dir -> do
          missing <- Zon.readZonDependencies (dir </> "nope.zon")
          missing `shouldBe` Right []
          let p = dir </> "build.zig.zon"
          Prelude.writeFile p ".{ .dependencies = .{ .a = .{ .url = \"u\", .hash = \"h\" } } }"
          got <- Zon.readZonDependencies p
          got `shouldBe` Right [ ("a", Zon.ZonDep (Just "u") (Just "h") Nothing False) ]
    sequential $ describe "InterfaceFiles" $ do
      it "round-trips payloads and preserves ordered name entries" $ do
        withSystemTempDirectory "acton-iface" $ \dir -> do
          let mn = S.modName ["iface"]
              tyPath = dir </> "iface.tydb"
              firstName = S.name "first"
              secondName = S.name "second"
              firstishName = S.name "firstish"
              sourcePlainName = S.name "foo_bar"
              derivedName = S.Derived (S.name "encode") (S.name "witness")
              longName = S.name (replicate 401 'x')
              unicodeName = S.name "\228x\0y"
              iface =
                [ (firstName, I.NVar S.tWild)
                , (secondName, I.NDef (S.tSchema [] S.tWild) S.NoDec Nothing)
                , (sourcePlainName, I.NVar S.tWild)
                , (derivedName, I.NVar S.tWild)
                , (longName, I.NVar S.tWild)
                , (unicodeName, I.NVar S.tWild)
                ] ++ [ (n, I.NVar S.tWild) | n <- pinNames ]
              pinHash i = nameHash (pinNames !! i) "srcp" "pubp" "implp"
              -- In nstr order, which is the order the rows are stored in.
              nameHashes =
                map pinHash [6, 4, 5, 2, 3] ++
                [ nameHash derivedName "src4" "pub4" "impl4"
                , nameHash firstName "src1" "pub1" "impl1"
                , nameHash sourcePlainName "src3" "pub3" "impl3"
                , nameHash secondName "src2" "pub2" "impl2"
                , pinHash 1
                , nameHash longName "src5" "pub5" "impl5"
                , nameHash unicodeName "src6" "pub6" "impl6"
                , pinHash 0
                ]
              roots = [secondName, firstName]
              tests = ["test_second", "test_first"]
              escapeSummaries =
                [ ([firstName], [(S.name "x", False)])
                , ([secondName], [(S.name "x", True)])
                ]
              nmod = I.NModule [] iface (Just "module docs")
              tmod = S.Module mn [] (Just "typed docs") []
          InterfaceFiles.writeFile tyPath "src" "pub" "impl" Nothing [] [] [] nameHashes escapeSummaries roots tests (Just "module docs") nmod tmod
          InterfaceFiles.keyNameInfo firstName `shouldBe` "name-info/p/first"
          InterfaceFiles.keyNameInfo firstName `shouldNotBe` InterfaceFiles.keyNameInfo firstishName
          InterfaceFiles.keyNameHash secondName `shouldBe` "name-hash/p/second"
          InterfaceFiles.keyNameInfo sourcePlainName `shouldBe` "name-info/p/foo_bar"
          InterfaceFiles.keyNameInfo derivedName `shouldBe` "name-info/p/encodeD_witness"
          InterfaceFiles.keyNameInfo longName `shouldSatisfy` B8.isPrefixOf "name-info/h/"
          map InterfaceFiles.keyNameInfo (unicodeName : pinNames) `shouldBe`
            [ "name-info/h/a239e3b0037f07073d3eb7c2c9c09515788c53c363522f616bfb50b876dff5c2"
            , "name-info/h/ff26e530e00bdc53799072c65b5114885413e1a792c03792beb7ca8d8d06113c"
            , "name-info/h/ce3890a816f5237a17aa7e1436113bbac398dfe216cf965537cd035bdbad900a"
            , "name-info/p/aD_b"
            , "name-info/p/aW_3w"
            , "name-info/p/G_-7g"
            , "name-info/p/W_"
            , "name-info/h/d411b79b67e5851ef731f1c9af75432996298398b69493e8bbcd0d9e9e7e5ce9"
            ]
          map InterfaceFiles.keyNameHash (unicodeName : pinNames) `shouldBe`
            [ "name-hash/h/a239e3b0037f07073d3eb7c2c9c09515788c53c363522f616bfb50b876dff5c2"
            , "name-hash/h/ff26e530e00bdc53799072c65b5114885413e1a792c03792beb7ca8d8d06113c"
            , "name-hash/h/ce3890a816f5237a17aa7e1436113bbac398dfe216cf965537cd035bdbad900a"
            , "name-hash/p/aD_b"
            , "name-hash/p/aW_3w"
            , "name-hash/p/G_-7g"
            , "name-hash/p/W_"
            , "name-hash/h/d411b79b67e5851ef731f1c9af75432996298398b69493e8bbcd0d9e9e7e5ce9"
            ]
          stored <- InterfaceFiles.readFile tyPath
          let I.NModule _ te mdoc = InterfaceFiles.storedInterface stored
          te `shouldBe` iface
          mdoc `shouldBe` Just "module docs"
          InterfaceFiles.storedTyped stored `shouldBe` tmod
          InterfaceFiles.storedSourceMeta stored `shouldBe` Nothing
          (InterfaceFiles.storedSourceHash stored, InterfaceFiles.storedPubHash stored, InterfaceFiles.storedImplHash stored)
            `shouldBe` ("src", "pub", "impl")
          InterfaceFiles.storedImports stored `shouldBe` []
          InterfaceFiles.storedSourceImports stored `shouldBe` []
          InterfaceFiles.storedDepModules stored `shouldBe` []
          InterfaceFiles.storedNames stored `shouldBe` nameHashes
          InterfaceFiles.storedRoots stored `shouldBe` roots
          InterfaceFiles.storedTests stored `shouldBe` tests
          InterfaceFiles.storedDoc stored `shouldBe` Just "module docs"
          db <- InterfaceFiles.openInterfaceDB tyPath
          InterfaceFiles.readInterfaceDBEscapeSummaries db `shouldReturn` escapeSummaries

          header <- InterfaceFiles.readHeaderSummary tyPath
          InterfaceFiles.summarySourceMeta header `shouldBe` Nothing
          moduleHashes header `shouldBe` ("src", "pub", "impl")
          InterfaceFiles.summaryImports header `shouldBe` []
          InterfaceFiles.summarySourceImports header `shouldBe` []
          InterfaceFiles.summaryDepModules header `shouldBe` []
          InterfaceFiles.summaryRoots header `shouldBe` roots
          InterfaceFiles.summaryTests header `shouldBe` tests
          InterfaceFiles.summaryDoc header `shouldBe` Just "module docs"
          InterfaceFiles.readNameHashes tyPath `shouldReturn` nameHashes

      it "retains builtin escape summaries only in the opt-in base environment" $ do
        withSystemTempDirectory "acton-iface-builtin-escape" $ \dir -> do
          let mn = S.modName ["__builtin__"]
              tyPath = dir </> "__builtin__.tydb"
              fName = S.name "f"
              xName = S.name "x"
              iface = [(fName, I.NDef (S.tSchema [] S.tWild) S.NoDec Nothing)]
              summaries = [([fName], [(xName, False)])]
              nmod = I.NModule [] iface Nothing
              tmod = S.Module mn [] Nothing []
              lookupSummary env = do
                mi <- Acton.Env.lookupModuleInfo mn env
                Acton.Env.moduleEscapeSummary mi [fName]
          InterfaceFiles.writeFile tyPath "src" "pub" "impl" Nothing [] [] [] [] summaries [] [] Nothing nmod tmod
          ordinaryEnv <- Acton.Env.initEnv dir False
          escapeEnv <- Acton.Env.initEnvWithEscapeSummaries True dir False
          lookupSummary ordinaryEnv `shouldBe` Nothing
          lookupSummary escapeEnv `shouldBe` Just [(xName, False)]

      it "reads module query indexes independently" $ do
        withSystemTempDirectory "acton-iface-indexes" $ \dir -> do
          let mn = S.modName ["iface_indexes"]
              tyPath = dir </> "iface_indexes.tydb"
              clsName = S.name "Cls"
              parentName = S.name "Parent"
              childName = S.name "Child"
              actorName = S.name "Worker"
              protoName = S.name "Proto"
              subProtoName = S.name "SubProto"
              extName = S.name "Ext"
              classAttr = S.name "class_attr"
              actorAttr = S.name "actor_attr"
              protoAttr = S.name "proto_attr"
              clsTC = S.TC (S.NoQ clsName) []
              parentTC = S.TC (S.NoQ parentName) []
              protoTC = S.TC (S.NoQ protoName) []
              iface =
                [ (clsName, I.NClass [] [] [(classAttr, I.NVar S.tWild)] S.NoDec Nothing)
                , (parentName, I.NClass [] [] [] S.NoDec Nothing)
                , (childName, I.NClass [] [([], parentTC)] [] S.NoDec Nothing)
                , (actorName, I.NAct [] (S.ActorParams S.Concrete S.posNil S.kwdNil) (S.leftpath [Builtin.cActor]) [(actorAttr, I.NVar S.tWild)] S.NoDec Nothing)
                , (protoName, I.NProto [] [] [(protoAttr, I.NVar S.tWild)] Nothing)
                , (subProtoName, I.NProto [] [([], protoTC)] [] Nothing)
                , (extName, I.NExt [] clsTC [([], protoTC)] [] [] Nothing)
                ]
              nmod = I.NModule [] iface Nothing
              tmod = S.Module mn [] Nothing []
              names = sort . map fst
          InterfaceFiles.writeFile tyPath "src" "pub" "impl" Nothing [] [] [] [] [] [] [] Nothing nmod tmod
          db <- InterfaceFiles.openInterfaceDB tyPath
          (do InterfaceFiles.readInterfaceDBNameInfoMaybe db clsName `shouldReturn` Just (clsName, I.NClass [] [] [(classAttr, I.NVar S.tWild)] S.NoDec Nothing)
              InterfaceFiles.readInterfaceDBNameInfoMaybe db (S.name "missing") `shouldReturn` Nothing
              InterfaceFiles.readInterfaceDBPublicNames db `shouldReturn` map fst iface
              names <$> InterfaceFiles.readInterfaceDBConstructors db `shouldReturn` sort [actorName, childName, clsName, parentName, protoName, subProtoName]
              names <$> InterfaceFiles.readInterfaceDBActors db `shouldReturn` [actorName]
              names <$> InterfaceFiles.readInterfaceDBDescendants db Builtin.qnActor `shouldReturn` [actorName]
              map S.tcname (Acton.Env.moduleDescendants (Acton.Env.mkModuleInfo mn [] iface Nothing) Builtin.qnActor)
                `shouldBe` [S.GName mn actorName]
              map S.tcname (Acton.Env.moduleDescendants (Acton.Env.mkTyFileModuleInfo mn [] Nothing db) Builtin.qnActor)
                `shouldBe` [S.GName mn actorName]
              names <$> InterfaceFiles.readInterfaceDBConAttr db classAttr `shouldReturn` [clsName]
              names <$> InterfaceFiles.readInterfaceDBConAttr db actorAttr `shouldReturn` [actorName]
              names <$> InterfaceFiles.readInterfaceDBProtoAttr db protoAttr `shouldReturn` [protoName]
              names <$> InterfaceFiles.readInterfaceDBDescendants db (S.NoQ parentName) `shouldReturn` [childName]
              names <$> InterfaceFiles.readInterfaceDBDescendants db (S.NoQ protoName) `shouldReturn` [subProtoName]
              names <$> InterfaceFiles.readInterfaceDBExtByProto db (S.NoQ protoName) `shouldReturn` [extName]
              names <$> InterfaceFiles.readInterfaceDBExtByType db (S.NoQ clsName) `shouldReturn` [extName]
              InterfaceFiles.readInterfaceDBEscapeSummaries db `shouldReturn` []
              fst <$> InterfaceFiles.readInterfaceDBModuleInfo db `shouldReturn` [])

      it "keeps lock files free of named-semaphore state" $ do
        withSystemTempDirectory "acton-iface-lockfmt" $ \dir -> do
          let tyPath = dir </> "lockfmt.tydb"
              nmod = I.NModule [] [] Nothing
              tmod = S.Module (S.modName ["lockfmt"]) [] Nothing []
          InterfaceFiles.writeFile tyPath "src" "pub" "impl" Nothing [] [] [] [] [] [] [] Nothing nmod tmod
          -- liblmdb's lock table must use process-shared mutexes, which live
          -- inside lock.mdb, on every platform. Its POSIX-semaphore variant
          -- (upstream's default on macOS) stores "/MDB[rw]..." names here
          -- instead and registers them in a global kernel table capped at
          -- kern.posix.sem.max, where entries stranded by killed processes
          -- and deleted caches survive until reboot - eventually failing
          -- every locking mdb_env_open on the machine with ENOSPC.
          lockBytes <- B8.readFile (tyPath </> "lock.mdb")
          B8.isInfixOf "/MDBr" lockBytes `shouldBe` False

      it "serves fresh data through a handle across rewrites" $ do
        withSystemTempDirectory "acton-iface-rewrite" $ \dir -> do
          let mn = S.modName ["iface_rewrite"]
              tyPath = dir </> "iface_rewrite.tydb"
              vName = S.name "v"
              wName = S.name "w"
              write iface = InterfaceFiles.writeFile tyPath "src" "pub" "impl" Nothing [] [] [] [] [] [] [] Nothing (I.NModule [] iface Nothing) (S.Module mn [] Nothing [])
          write [(vName, I.NVar S.tWild)]
          db <- InterfaceFiles.openInterfaceDB tyPath
          fmap fst <$> InterfaceFiles.readInterfaceDBNameInfoMaybe db vName `shouldReturn` Just vName
          -- Rewriting the same path retires the shared environment; reads
          -- through the existing handle must observe the new contents.
          write [(wName, I.NVar S.tWild)]
          InterfaceFiles.readInterfaceDBNameInfoMaybe db vName `shouldReturn` Nothing
          fmap fst <$> InterfaceFiles.readInterfaceDBNameInfoMaybe db wName `shouldReturn` Just wName

      it "reads selected statements by ownership" $ do
        withSystemTempDirectory "acton-iface-stmts" $ \dir -> do
          let mn = S.modName ["iface_stmts"]
              tyPath = dir </> "iface_stmts.tydb"
              aName = S.name "a"
              bName = S.name "b"
              cName = S.name "c"
              stmtFor n v = S.Assign NoLoc [S.pVar' n] (S.eInt v)
              body = [stmtFor aName 1, stmtFor bName 2, stmtFor cName 3]
              iface = [ (n, I.NVar S.tWild) | n <- [aName, bName, cName] ]
              nameHashes0 = [ nameHash n "s" "p" "i" | n <- [aName, bName, cName] ]
              nmod = I.NModule [] iface Nothing
              tmod = S.Module mn [] Nothing body
          InterfaceFiles.writeFile tyPath "src" "pub" "impl" Nothing [] [] [] nameHashes0 [] [] [] Nothing nmod tmod
          nameHashesH <- InterfaceFiles.readNameHashes tyPath
          [ InterfaceFiles.nhStmtIndices nh | nh <- nameHashesH, InterfaceFiles.nhName nh == bName ]
            `shouldBe` [[1]]
          selected <- InterfaceFiles.readSelectedModule tyPath nameHashesH (Set.fromList [aName, cName])
          case selected of
            Just (S.Module _ _ _ stmts) -> stmts `shouldBe` [stmtFor aName 1, stmtFor cName 3]
            Nothing -> expectationFailure "expected selected statements"
          missing <- InterfaceFiles.readSelectedModule tyPath nameHashesH (Set.fromList [S.name "nope"])
          missing `shouldBe` Nothing

      it "supports concurrent read-only access to one interface" $ do
        withSystemTempDirectory "acton-iface-concurrent" $ \dir -> do
          let mn = S.modName ["iface"]
              tyPath = dir </> "iface.tydb"
              firstName = S.name "first"
              iface = [(firstName, I.NVar S.tWild)]
              nameHashes = [nameHash firstName "src1" "pub1" "impl1"]
              nmod = I.NModule [] iface Nothing
              tmod = S.Module mn [] Nothing []
          InterfaceFiles.writeFile tyPath "src" "pub" "impl" Nothing [] [] [] nameHashes [] [] [] Nothing nmod tmod
          mapConcurrently_
            (\_ -> do
                moduleHashes <$> InterfaceFiles.readHeaderSummary tyPath `shouldReturn` ("src", "pub", "impl")
                InterfaceFiles.readNameHashes tyPath `shouldReturn` nameHashes)
            [1..64 :: Int]

      it "copies interface data without carrying LMDB lock state" $ do
        withSystemTempDirectory "acton-iface-copy" $ \dir -> do
          let mn = S.modName ["iface"]
              srcPath = dir </> "iface.tydb"
              dstPath = dir </> "iface-copy.tydb"
              firstName = S.name "first"
              iface = [(firstName, I.NVar S.tWild)]
              nameHashes = [nameHash firstName "src1" "pub1" "impl1"]
              nmod = I.NModule [] iface Nothing
              tmod = S.Module mn [] Nothing []
          InterfaceFiles.writeFile srcPath "src" "pub" "impl" Nothing [] [] [] nameHashes [] [] [] Nothing nmod tmod
          InterfaceFiles.copyInterface srcPath dstPath
          doesFileExist (dstPath </> "data.mdb") `shouldReturn` True
          doesFileExist (dstPath </> "lock.mdb") `shouldReturn` False
          moduleHashes <$> InterfaceFiles.readHeaderSummary dstPath `shouldReturn` ("src", "pub", "impl")
          InterfaceFiles.readNameHashes dstPath `shouldReturn` nameHashes

      it "keeps the previous copy and no temporary directory when a copy fails" $ do
        withSystemTempDirectory "acton-iface-copy-fail" $ \dir -> do
          let mn = S.modName ["iface"]
              srcPath = dir </> "iface.tydb"
              badPath = dir </> "bad.tydb"
              dstPath = dir </> "iface-copy.tydb"
              firstName = S.name "first"
              iface = [(firstName, I.NVar S.tWild)]
              nameHashes = [nameHash firstName "src1" "pub1" "impl1"]
              nmod = I.NModule [] iface Nothing
              tmod = S.Module mn [] Nothing []
          InterfaceFiles.writeFile srcPath "src" "pub" "impl" Nothing [] [] [] nameHashes [] [] [] Nothing nmod tmod
          InterfaceFiles.copyInterface srcPath dstPath
          createDirectoryIfMissing True badPath
          B8.writeFile (badPath </> "data.mdb") "garbage"
          copied <- E.try (InterfaceFiles.copyInterface badPath dstPath)
          either (\e -> const True (e :: E.SomeException)) (const False) copied `shouldBe` True
          moduleHashes <$> InterfaceFiles.readHeaderSummary dstPath `shouldReturn` ("src", "pub", "impl")
          InterfaceFiles.readNameHashes dstPath `shouldReturn` nameHashes
          sort <$> listDirectory dir `shouldReturn` ["bad.tydb", "iface-copy.tydb", "iface.tydb"]

      -- LMDB maps a data.mdb up to the last page its meta page names, so a
      -- read of a file cut short below that page would die with SIGBUS.
      it "treats a .tydb whose data.mdb is cut short as a cache miss and replaces it" $ do
        withSystemTempDirectory "acton-iface-short" $ \dir -> do
          let mn = S.modName ["iface_short"]
              tyPath = dir </> "iface_short.tydb"
              dataPath = tyPath </> "data.mdb"
              names = [ S.name ("name" ++ show i) | i <- [1 .. 2000 :: Int] ]
              iface = [ (n, I.NVar S.tWild) | n <- names ]
              nameHashes = [ nameHash n "src1" "pub1" "impl1" | n <- names ]
              nmod = I.NModule [] iface Nothing
              tmod = S.Module mn [] Nothing []
              write = InterfaceFiles.writeFile tyPath "src" "pub" "impl" Nothing [] [] [] nameHashes [] [] [] Nothing nmod tmod
          write
          size <- getFileSize dataPath
          -- Half of the file still holds both meta pages at any page size
          -- up to 64 KiB, so the open gets past them to the length check.
          size `shouldSatisfy` (>= 256 * 1024)
          withFile dataPath ReadWriteMode (\h -> hSetFileSize h (size `div` 2))
          InterfaceFiles.tryReadHeaderSummary tyPath `shouldReturn` Nothing
          InterfaceFiles.readNameHashesMaybe tyPath `shouldReturn` Nothing
          InterfaceFiles.readFileMaybe tyPath `shouldReturn` Nothing
          write
          moduleHashes <$> InterfaceFiles.readHeaderSummary tyPath `shouldReturn` ("src", "pub", "impl")
          length <$> InterfaceFiles.readNameHashes tyPath `shouldReturn` length nameHashes

      it "does not create lock files when reading registered system roots" $ do
        withSystemTempDirectory "acton-iface-syspath" $ \dir -> do
          let mn = S.modName ["iface"]
              typesRoot = dir </> "sys" </> "base" </> "out" </> "types"
              tyPath = typesRoot </> "iface.tydb"
              lockPath = tyPath </> "lock.mdb"
              firstName = S.name "first"
              iface = [(firstName, I.NVar S.tWild)]
              nameHashes = [nameHash firstName "src1" "pub1" "impl1"]
              nmod = I.NModule [] iface Nothing
              tmod = S.Module mn [] Nothing []
          InterfaceFiles.writeFile tyPath "src" "pub" "impl" Nothing [] [] [] nameHashes [] [] [] Nothing nmod tmod
          removeFile lockPath
          InterfaceFiles.registerSystemTypeRoots [typesRoot]
          moduleHashes <$> InterfaceFiles.readHeaderSummary tyPath `shouldReturn` ("src", "pub", "impl")
          InterfaceFiles.readNameHashes tyPath `shouldReturn` nameHashes
          doesFileExist lockPath `shouldReturn` False

      it "treats missing .tydb directories as cache misses" $ do
        withSystemTempDirectory "acton-iface-missing" $ \dir -> do
          let tyPath = dir </> "missing.tydb"
          InterfaceFiles.readNameHashesMaybe tyPath `shouldReturn` Nothing
          InterfaceFiles.readFileMaybe tyPath `shouldReturn` Nothing

      it "treats corrupt .tydb directories as cache misses" $ do
        withSystemTempDirectory "acton-iface-corrupt" $ \dir -> do
          let tyPath = dir </> "corrupt.tydb"
          createDirectoryIfMissing True tyPath
          B8.writeFile (tyPath </> "data.mdb") "garbage"
          InterfaceFiles.readNameHashesMaybe tyPath `shouldReturn` Nothing
          InterfaceFiles.readFileMaybe tyPath `shouldReturn` Nothing

      it "treats version mismatches as cache misses" $ do
        withSystemTempDirectory "acton-iface-version" $ \dir -> do
          let mn = S.modName ["iface_version"]
              tyPath = dir </> "iface_version.tydb"
              nmod = I.NModule [] [] Nothing
              tmod = S.Module mn [] Nothing []
          InterfaceFiles.writeFileWithVersion (map (+ 1) S.version) "" tyPath "" "" "" Nothing [] [] [] [] [] [] [] [] Nothing nmod tmod
          InterfaceFiles.readNameHashesMaybe tyPath `shouldReturn` Nothing
          InterfaceFiles.readFileMaybe tyPath `shouldReturn` Nothing

    describe "Names" $ do
      it "orders names as the <=-based instance did" $ do
        let plain = S.Name (Loc 1 2)
            names =
              [ plain "", plain "a", plain "ab", plain "abc", plain "b"
              , plain "_breaker1", plain "_breaker10"
              , plain "junos_conf_root__configuration__system"
              , plain "junos_conf_root__configuration__system__login"
              , plain "junos_conf_root__configuration__systen"
              , plain "\220n\239code", plain "x\0y", S.Name NoLoc "a"
              , plain "\x7F", plain "\x80", plain "\x7FF", plain "\x800", plain "\xE000"
              , plain "\xFFFD", plain "\xFFFF", plain "\x10000", plain "\x1F600", plain "a\x1F600"
              , S.Derived (plain "a") (plain "b"), S.Derived (plain "a") (plain "c")
              , S.Derived (plain "b") (plain "a")
              , S.Derived (S.Derived (plain "a") (plain "b")) (plain "c")
              , S.Derived (plain "a") (S.Internal S.Witness "" 1)
              , S.Internal S.Witness "x" 1, S.Internal S.Witness "x" 2
              , S.Internal S.Witness "y" 0, S.Internal S.Globvar "x" 1
              , S.Internal S.BoxPass "" 0
              ]
            -- The previous instance defined only <=, so compare was the
            -- class default built from == and <=.
            oldLe a b = case (a, b) of
              (S.Name _ s1, S.Name _ s2) -> TS.toString s1 <= TS.toString s2
              (S.Derived n1 s1, S.Derived n2 s2) -> case oldCompare n1 n2 of
                LT -> True
                EQ -> oldLe s1 s2
                GT -> False
              (S.Internal p1 s1 i1, S.Internal p2 s2 i2) -> (p1, TS.toString s1, i1) <= (p2, TS.toString s2, i2)
              (S.Name{}, S.Derived{}) -> True
              (S.Name{}, S.Internal{}) -> True
              (S.Derived{}, S.Internal{}) -> True
              _ -> False
            oldCompare a b
              | a == b = EQ
              | oldLe a b = LT
              | otherwise = GT
            mods = [ S.ModName ns | ns <- [ [], [plain "a"], [plain "a", plain "b"], [plain "ab"]
                                          , [plain "b"], [S.Derived (plain "a") (plain "b")] ] ]
        [ (a, b, compare a b) | a <- names, b <- names, compare a b /= oldCompare a b ] `shouldBe` []
        [ (a, b) | a <- mods, b <- mods, compare a b /= compare (S.modPath a) (S.modPath b) ] `shouldBe` []

      it "renders names as before" $ do
        map S.nstr pinNames `shouldBe`
          [ "\228\8364\120120"
          , "x\NULy"
          , "aD_b"
          , "aW_3w"
          , "G_-7g"
          , "W_"
          , "CD_\228V_12t"
          ]
        map show pinNames `shouldBe`
          [ "Name NoLoc \"\\228\\8364\\120120\""
          , "Name NoLoc \"x\\NULy\""
          , "Derived (Name NoLoc \"a\") (Name NoLoc \"b\")"
          , "Derived (Name NoLoc \"a\") (Internal Witness \"w\" 3)"
          , "Internal Globvar \"g\" (-7)"
          , "Internal Witness \"\" 0"
          , "Derived (Derived (Name NoLoc \"C\") (Name NoLoc \"\\228\")) (Internal Tempvar \"t\" 12)"
          ]
        show (S.QName (S.modName ["m"]) (S.Name (Loc 1 2) "\228")) `shouldBe` "QName {mname = ModName [Name NoLoc \"m\"], noq = Name (Loc 1 2) \"\\228\"}"
        show (Just (S.name "a")) `shouldBe` "Just (Name NoLoc \"a\")"

      it "encodes names in Binary as before" $ do
        let deps = [ (S.QName (S.modName ["m", "\228"]) n, B8.pack (show i)) | (i, n) <- zip [0 :: Int ..] pinNames ]
            small = [ S.QName (S.modName ["\228"]) (S.name "\228\8364\120120")
                    , S.GName (S.modName ["m"]) (S.Internal S.Globvar "g" (-7)) ]
        Base16.encode (BL.toStrict (Data.Binary.encode small)) `shouldBe` "000000000000000200000000000000000100000000000000000001c3a400000000000000000003c3a4e282acf09d94b8020000000000000001000000000000000000016d0200000000000000000167fffffffffffffff9"
        Base16.encode (Testing.hashDeps deps) `shouldBe` "7ce3aa098acffcf877dd15513c852ca5f64bcee91a795834adae5764f5ff6991"

      it "renders C identifiers for names as before" $ do
        let cname n = Pretty.render (Acton.CodeGen.gen (error "unused GenEnv") n)
            names = [ S.name "int", S.name "complex", S.name "complx", S.name "__complex__"
                    , S.name "x$y", S.name "9a", S.name "\228", S.name "a b" ] ++ pinNames
        map cname names `shouldBe`
          [ "A_int"
          , "complx"
          , "A_complex"
          , "__complx__"
          , "x$y"
          , "X_39_a"
          , "X_e4_"
          , "aX_20_b"
          , "X_e4_X_20ac_X_1d538_"
          , "xX_0_y"
          , "aD_b"
          , "aW_3w"
          , "G_X_2d_7g"
          , "W_"
          , "CD_X_e4_V_12t"
          ]

    describe "Hashing" $ do
      it "keeps public hashes independent of docs and source locations" $ do
        let infoA = I.NDef (S.TSchema (Loc 1 3) [] (locatedType (Loc 4 5))) S.NoDec (Just "old docs")
            infoB = I.NDef (S.TSchema (Loc 50 60) [] (locatedType (Loc 70 80))) S.NoDec (Just "new docs")
        publicHashFor infoA `shouldBe` publicHashFor infoB

      it "includes a visible default expression in the public function type" $ do
        let defaultType source checked =
              S.tFun S.fxPure
                (S.tDefRow S.PRow (S.name "x") Builtin.tInt
                  (S.DfltExpr (S.eInt source) (S.eInt checked)) S.posNil)
                S.kwdNil
                Builtin.tInt
            rendered = Pretty.print (defaultType 3 99)
        rendered `shouldSatisfy` isInfixOf "= 3"
        rendered `shouldSatisfy` (not . isInfixOf "99")

      it "changes the public hash when a default expression changes" $ do
        let info n =
              let d = S.DfltExpr (S.eInt n) (S.eInt n)
                  t = S.tFun S.fxPure (S.tDefRow S.PRow (S.name "x") Builtin.tInt d S.posNil)
                                      S.kwdNil Builtin.tInt
              in I.NDef (S.tSchema [] t) S.NoDec Nothing
        publicHashFor (info 3) `shouldNotBe` publicHashFor (info 4)

      it "keeps source AST hashes independent of source locations" $ do
        sourceHashFor (hashDecl (Loc 1 3) (Just "doc")) `shouldBe`
          sourceHashFor (hashDecl (Loc 100 130) (Just "doc"))

      it "keeps source AST hashes sensitive to docstrings" $ do
        sourceHashFor (hashDecl NoLoc (Just "doc A")) `shouldNotBe`
          sourceHashFor (hashDecl NoLoc (Just "doc B"))

      it "keeps source AST hashes sensitive to unicode and nul bytes in strings" $ do
        sourceHashFor (hashDecl NoLoc (Just "doc ä\0x")) `shouldNotBe`
          sourceHashFor (hashDecl NoLoc (Just "doc äx"))

      it "keeps source AST hashes sensitive to the after baseline" $ do
        let afterDecl now = (hashDecl NoLoc Nothing) { S.dbody = [S.After NoLoc now (S.Float NoLoc 1.0 "1.0") (S.eCallVar (S.name "f") [])] }
        sourceHashFor (afterDecl True) `shouldNotBe` sourceHashFor (afterDecl False)

      it "pins the source AST feed-operation hash format" $ do
        Base16.encode (sourceHashFor (hashDecl NoLoc (Just "doc"))) `shouldBe`
          "8c47274762de31c4eadf30ef3a01a17d2253a4514ab67745699c7989f8888b5b"

      it "hashes Int fields at minBound without overflowing" $ do
        let n = S.Internal S.Tempvar "tmp" (minBound :: Int)
            decl =
              S.Def NoLoc n [] S.PosNIL S.KwdNIL (Just S.tWild) [S.Pass NoLoc] S.NoDec S.fxPure Nothing
            h = case M.lookup n (Hashing.nameHashesFromItems [Hashing.TLDecl n decl]) of
                  Just hash -> hash
                  Nothing   -> error "missing source hash"
        Base16.encode h `shouldBe`
          "789782467b319c383a544eb7e882f9b07d9580bf638fa9df6294ab02be71b62c"

      it "pins content hashes of non-ASCII and generated names" $ do
        let decl n = S.Def NoLoc n [] S.PosNIL S.KwdNIL (Just S.tWild) [S.Pass NoLoc] S.NoDec S.fxPure Nothing
            srcHash n = fmap Base16.encode (M.lookup n (Hashing.nameHashesFromItems [Hashing.TLDecl n (decl n)]))
            numbered = zip [0 :: Int ..] pinNames
            bytes c i = B8.pack (c : show i)
            infos = [ nameHash n (bytes 's' i) (bytes 'p' i) (bytes 'i' i) | (i, n) <- numbered ]
            nmod = I.NModule [] [ (n, I.NVar S.tWild) | n <- pinNames ] Nothing
            hashMap c = M.fromList [ (n, bytes c i) | (i, n) <- numbered ]
            (pubH, implH) = Hashing.moduleHashesFromHashMaps nmod (Set.fromList pinNames) (hashMap 'p') (hashMap 'i')
        map srcHash pinNames `shouldBe`
          [ Just "98a22bef145ac4f9845f387485c62e7339979d677c040653d062de71508913fa"
          , Just "524ed79e15dd4fbb5f46e6a34e8d2cd90bf24c595277bc2ef91ce7339cf5a8bf"
          , Just "f1f8d902cd12aeaf0684a98e00af61dc48d29281ccc794955a0baa27e8626f6c"
          , Just "d216ebc7237d11e2133bb7903db38bcf69473b6717e1bd5c8c1612b089f7a583"
          , Just "5a58a33a4120b5305f05ad1fa31e5e47adb5bf8185063ec4213122fc00808784"
          , Just "a22c4801f5cb654b4d790cdf1ccd3ca292f8c8d296331127cee1d4d0278f312f"
          , Just "85d21d2ef4db812e5a50659b37a37796491083643ad0713b4368980c592a0176"
          ]
        Base16.encode (Hashing.moduleImplHashFromNameHashes infos) `shouldBe` "f8005395f3093ccad59c633dfcd524a29ef053e72de565e76f83652579c5b689"
        (Base16.encode pubH, Base16.encode implH) `shouldBe`
          ( "48d5c5735dc6a49a5b3a11cf7d91591eb7d40f419f820b92a8bebcd37e53405d"
          , "f8005395f3093ccad59c633dfcd524a29ef053e72de565e76f83652579c5b689"
          )

      it "pins cycle hashes of non-ASCII and generated names" $ do
        let numbered = zip [0 :: Int ..] pinNames
            count = length pinNames
            selfHashes = M.fromList [ (n, B8.pack ('h' : show i)) | (i, n) <- numbered ]
            localDeps = M.fromList [ (n, [pinNames !! ((i + 1) `mod` count)]) | (i, n) <- numbered ]
            extDeps = M.fromList [ (n, [(S.QName (S.modName ["\228"]) n, B8.pack ('e' : show i))]) | (i, n) <- numbered ]
            hashes = Hashing.computeHashes selfHashes localDeps extDeps
        [ Base16.encode h | n <- pinNames, Just h <- [M.lookup n hashes] ] `shouldBe`
          [ "568d773bb2eaf48b7a82aa9547c523ccd4997842c987c4ca27018ffcd181e4cf"
          , "6bfe68629135ebff9ee3986b33a332548be7b8706df1546ad7dac99357aff731"
          , "8719d24ab52eaa230728c5ff7c4165f08c165a17988b126d720ccaa00d6466a2"
          , "5c0a0f72be798d0c397fbd5dc96b94197b5cc450a708e5fac830651d1ed4422c"
          , "4e0cc6789fe8b53e4d1d27665d3b671c73546da46c5ca587bf35e15f4359d08f"
          , "d12efb3485852001e91052a31db9e472762568cab4f5f7609328202bb8f3a7b8"
          , "7d17ac3881df44298a9a642b165feda2771582e7a5fa617f92bf04d54afb5fbf"
          ]

      it "keeps same-name source fragments in input order" $ do
        let sig = Hashing.TLStmt hashTestName (S.Signature NoLoc [hashTestName] (S.tSchema [] S.tWild) S.NoDec)
            decl = Hashing.TLDecl hashTestName (hashDecl NoLoc (Just "doc"))
            hashItems items =
              case M.lookup hashTestName (Hashing.nameHashesFromItems items) of
                Just h  -> h
                Nothing -> error "missing source hash"
        hashItems [sig, decl] `shouldNotBe` hashItems [decl, sig]

      it "prepares structural hash inputs for all local names" $ do
        let mn = S.modName ["hash_structural_inputs"]
            env = Acton.Env.setMod mn env0
            names = [S.name ("value" ++ show i) | i <- [1 :: Int .. 8]]
            deps = [S.GName (S.modName ["dep"]) (S.name ("dep_value" ++ show i)) | i <- [1 :: Int .. 8]]
            nextNames = tail names ++ take 1 names
            decl name dep localName =
              S.Def
                NoLoc
                name
                []
                S.PosNIL
                S.KwdNIL
                Nothing
                [ S.Expr NoLoc (S.Var NoLoc dep)
                , S.Expr NoLoc (S.Var NoLoc (S.NoQ localName))
                ]
                S.NoDec
                S.fxPure
                Nothing
            sig name dep =
              S.Signature NoLoc [name] (S.tSchema [] (S.tCon (S.TC dep []))) S.NoDec
            srcItems =
              concat
                [ [ Hashing.TLStmt name (sig name dep)
                  , Hashing.TLDecl name (decl name dep localName)
                  ]
                | (name, dep, localName) <- zip3 names deps nextNames
                ]
            implItems =
              [ Hashing.TLDecl name (decl name dep localName)
              | (name, dep, localName) <- zip3 names deps nextNames
              ]
            info dep = I.NDef (S.tSchema [] (S.tCon (S.TC dep []))) S.NoDec Nothing
            infos = M.fromList [(name, info dep) | (name, dep) <- zip names deps]
            nameKeys = Set.fromList names
            depSet = Set.fromList deps
        let inputs = Hashing.prepareNameHashInputs mn env srcItems implItems infos
        Hashing.nhiNameKeys inputs `shouldBe` nameKeys
        M.keysSet (Hashing.nhiNameSrcHashes inputs) `shouldBe` nameKeys
        M.keysSet (Hashing.nhiNameImplHashes inputs) `shouldBe` nameKeys
        M.keysSet (Hashing.nhiSelfPubHashes inputs) `shouldBe` nameKeys
        M.map Set.fromList (Hashing.nhiPubSigExtDeps inputs) `shouldBe`
          M.fromList [(name, Set.singleton dep) | (name, dep) <- zip names deps]
        M.map Set.fromList (Hashing.nhiImplLocalDeps inputs) `shouldBe`
          M.fromList [(name, Set.singleton localName) | (name, localName) <- zip names nextNames]
        Set.unions (M.elems (M.map Set.fromList (Hashing.nhiImplExtDeps inputs))) `shouldBe` depSet

      it "collects public signature dependencies without derived names" $ do
        let depMod = S.modName ["dep"]
            depA = S.GName depMod (S.name "a")
            depB = S.GName depMod (S.name "b")
            depC = S.GName depMod (S.name "c")
            depD = S.GName depMod (S.name "d")
            localDepName = S.name "local_dep"
            localDep = S.NoQ localDepName
            derived = S.GName depMod (S.Derived (S.name "a") (S.name "generated"))
            qbind = S.QBind (S.TV S.KType (S.name "T")) [S.TC depB []]
            depAType = S.tCon (S.TC depA [S.tCon (S.TC derived [])])
            depBType = S.tCon (S.TC depB [])
            depCType = S.tCon (S.TC depC [S.tCon (S.TC localDep [])])
            depDType = S.TUnboxed NoLoc (S.tCon (S.TC depD []))
            info =
              I.NExt
                [qbind]
                (S.TC depA [depBType])
                [([Left depB, Right depC], S.TC depC [depAType])]
                [ (S.name "alias", I.NAlias depB)
                , (S.name "field", I.NSig (S.tSchema [] depCType) S.NoDec Nothing)
                , (S.name "unboxed_field", I.NSig (S.tSchema [] depDType) S.NoDec Nothing)
                ]
                []
                Nothing
            infos = M.singleton hashTestName info
            expectedDeps = M.singleton hashTestName (Set.fromList [depA, depB, depC, depD, localDep])
            mn = S.modName ["hash_pub_sig"]
            env = Acton.Env.setMod mn env0
            localNames = Set.fromList [hashTestName, localDepName]
            legacyRaw = Hashing.pubSigDepsFromNameInfoMap infos
            (legacyLocalDeps, legacyExtDeps) = Hashing.splitDeps mn env localNames legacyRaw
            (directLocalDeps, directExtDeps) = Hashing.pubSigSplitDepsFromNameInfoMap mn env localNames infos
        M.map Set.fromList legacyRaw `shouldBe` expectedDeps
        M.map Set.fromList directLocalDeps `shouldBe` M.map Set.fromList legacyLocalDeps
        M.map Set.fromList directExtDeps `shouldBe` M.map Set.fromList legacyExtDeps

      it "propagates acyclic local dependency hashes" $ do
        let a = S.name "a"
            b = S.name "b"
            c = S.name "c"
            selfA = M.fromList [(a, "a"), (b, "b"), (c, "c")]
            selfB = M.fromList [(a, "a"), (b, "b"), (c, "changed")]
            localDeps = M.fromList [(a, [b]), (b, [c]), (c, [])]
            hashesA = Hashing.computeHashes selfA localDeps M.empty
            hashesB = Hashing.computeHashes selfB localDeps M.empty
        M.lookup a hashesA `shouldNotBe` M.lookup a hashesB
        M.lookup b hashesA `shouldNotBe` M.lookup b hashesB
        M.lookup c hashesA `shouldNotBe` M.lookup c hashesB

      it "handles cyclic local dependency hashes" $ do
        let a = S.name "a"
            b = S.name "b"
            selfHashes = M.fromList [(a, "a"), (b, "b")]
            localDeps = M.fromList [(a, [b]), (b, [a])]
            hashes = Hashing.computeHashes selfHashes localDeps M.empty
        M.keysSet hashes `shouldBe` Set.fromList [a, b]
        all (not . B8.null) (M.elems hashes) `shouldBe` True

      it "propagates finalized outside dependencies into cyclic local hashes" $ do
        let a = S.name "a"
            b = S.name "b"
            c = S.name "c"
            d = S.name "d"
            selfA = M.fromList [(a, "a"), (b, "b"), (c, "c"), (d, "d")]
            selfB = M.fromList [(a, "a"), (b, "b"), (c, "c"), (d, "changed")]
            localDeps = M.fromList [(a, [b, c]), (b, [a]), (c, [d]), (d, [])]
            hashesA = Hashing.computeHashes selfA localDeps M.empty
            hashesB = Hashing.computeHashes selfB localDeps M.empty
        M.lookup a hashesA `shouldNotBe` M.lookup a hashesB
        M.lookup b hashesA `shouldNotBe` M.lookup b hashesB
        M.lookup c hashesA `shouldNotBe` M.lookup c hashesB
        M.lookup d hashesA `shouldNotBe` M.lookup d hashesB

      it "keeps external dependency order canonical" $ do
        let a = S.name "a"
            q1 = S.GName (S.modName ["dep", "z"]) (S.name "z")
            q2 = S.GName (S.modName ["dep", "a"]) (S.name "a")
            selfHashes = M.singleton a "a"
            extDepsA = M.singleton a [(q1, "h1"), (q2, "h2")]
            extDepsB = M.singleton a [(q2, "h2"), (q1, "h1")]
        Hashing.computeHashes selfHashes M.empty extDepsA `shouldBe`
          Hashing.computeHashes selfHashes M.empty extDepsB

      it "hashes module summaries from maps like assembled name hashes" $ do
        let publicName = S.name "public_value"
            privateName = S.name "__private_value"
            missingImplName = S.name "missing_impl"
            nmod =
              I.NModule
                []
                [ (publicName, I.NVar Builtin.tInt)
                , (privateName, I.NVar Builtin.tInt)
                ]
                Nothing
            nameKeys = Set.fromList [publicName, privateName, missingImplName]
            pubHashes = M.fromList [(publicName, "pub-public"), (privateName, "pub-private")]
            implHashes = M.fromList [(publicName, "impl-public"), (privateName, "impl-private")]
            nameHashes =
              [ nameHash publicName "src-public" "pub-public" "impl-public"
              , nameHash privateName "src-private" "pub-private" "impl-private"
              , nameHash missingImplName "src-missing" "pub-missing" ""
              ]
        Hashing.moduleHashesFromHashMaps nmod nameKeys pubHashes implHashes `shouldBe`
          ( Hashing.modulePubHashFromIface nmod nameHashes
          , Hashing.moduleImplHashFromNameHashes nameHashes
          )

      it "hashes public interface names outside implementation keys" $ do
        let publicName = S.name "public_value"
            ifaceOnlyName = S.name "iface_only"
            nmod =
              I.NModule
                []
                [ (publicName, I.NVar Builtin.tInt)
                , (ifaceOnlyName, I.NVar Builtin.tInt)
                ]
                Nothing
            nameKeys = Set.singleton publicName
            pubHashes = M.fromList [(publicName, "pub-public"), (ifaceOnlyName, "pub-iface-only")]
            implHashes = M.singleton publicName "impl-public"
            (modulePubHash, moduleImplHash) =
              Hashing.moduleHashesFromHashMaps nmod nameKeys pubHashes implHashes
            publicNameHashes =
              [ nameHash publicName "src-public" "pub-public" "impl-public"
              , nameHash ifaceOnlyName "" "pub-iface-only" ""
              ]
            implNameHashes =
              [ nameHash publicName "src-public" "pub-public" "impl-public" ]
        modulePubHash `shouldBe` Hashing.modulePubHashFromIface nmod publicNameHashes
        modulePubHash `shouldNotBe`
          Hashing.modulePubHashFromIface nmod implNameHashes
        moduleImplHash `shouldBe` Hashing.moduleImplHashFromNameHashes implNameHashes

      it "merges canonical dependency lists without rebuilding sets" $ do
        let a = S.name "a"
            b = S.name "b"
            c = S.name "c"
            d = S.name "d"
            q1 = S.GName (S.modName ["dep", "a"]) a
            q2 = S.GName (S.modName ["dep", "b"]) b
            q3 = S.GName (S.modName ["dep", "c"]) c
        Hashing.mergeSortedDistinct [a, c, d] [b, c] `shouldBe`
          Set.toList (Set.fromList [a, b, c, d])
        Hashing.mergeSortedDistinct [q1, q3] [q2, q3] `shouldBe`
          Set.toList (Set.fromList [q1, q2, q3])

      it "returns canonical dependency lists from splitDeps" $ do
        let owner = hashTestName
            mn = S.modName ["hash_split_order"]
            env = Acton.Env.setMod mn env0
            a = S.name "a"
            b = S.name "b"
            extA = S.GName (S.modName ["dep"]) a
            extB = S.GName (S.modName ["dep"]) b
            rawDeps = M.singleton owner [extB, S.NoQ b, extA, S.NoQ a, extB, S.NoQ b]
            localNames = Set.fromList [owner, a, b]
            (localDeps, extDeps) = Hashing.splitDeps mn env localNames rawDeps
        M.lookup owner localDeps `shouldBe` Just [a, b]
        M.lookup owner extDeps `shouldBe` Just [extA, extB]

      it "matches list-based impl dependency extraction after deduplication" $ do
        let value = hashTestName
            x = S.name "x"
            y = S.name "y"
            z = S.name "z"
            aDep = S.name "a"
            depA = S.GName (S.modName ["dep"]) aDep
            depB = S.GName (S.modName ["dep"]) (S.name "b")
            depZ = S.GName (S.modName ["dep"]) z
            body =
              [ S.For NoLoc
                  (S.PVar NoLoc y Nothing)
                  (S.Var NoLoc depZ)
                  [ S.Expr NoLoc (S.Var NoLoc (S.NoQ y))
                  , S.Expr NoLoc (S.Var NoLoc (S.NoQ z))
                  ]
                  []
              , S.With NoLoc
                  [S.WithItem (S.Var NoLoc (S.NoQ z)) (Just (S.PVar NoLoc x Nothing))]
                  [ S.Expr NoLoc (S.Var NoLoc (S.NoQ x))
                  , S.Expr NoLoc (S.Var NoLoc (S.NoQ z))
                  ]
              , S.Expr NoLoc (S.Var NoLoc depA)
              , S.Expr NoLoc (S.Var NoLoc depA)
              ]
            decl =
              S.Def
                NoLoc
                value
                []
                (S.PosPar x (Just (S.TUnboxed NoLoc (S.tCon (S.TC depB [])))) Nothing S.PosNIL)
                S.KwdNIL
                Nothing
                body
                S.NoDec
                S.fxPure
                Nothing
            items = [Hashing.TLDecl value decl]
        let mn = S.modName ["hash_split"]
            env = Acton.Env.setMod mn env0
            localNames = Set.fromList [value, z]
            (directLocalDeps, directExtDeps) = Hashing.implSplitDepsFromItems mn env localNames items
        implSplitDepSetMaps env mn localNames items `shouldBe`
          implSplitDepSetMapsSlow env mn localNames items
        M.lookup value directLocalDeps `shouldBe` Just [z]
        M.lookup value directExtDeps `shouldBe` Just (sort [depA, depB, depZ])

      it "merges same-name impl dependency splits across worker chunks" $ do
        let value = hashTestName
            localA = S.name "local_a"
            localB = S.name "local_b"
            extA = S.GName (S.modName ["dep"]) (S.name "ext_a")
            extB = S.GName (S.modName ["dep"]) (S.name "ext_b")
            mn = S.modName ["hash_split_chunks"]
            env = Acton.Env.setMod mn env0
            mkDecl dep =
              S.Def
                NoLoc
                value
                []
                S.PosNIL
                S.KwdNIL
                Nothing
                [S.Expr NoLoc (S.Var NoLoc dep)]
                S.NoDec
                S.fxPure
                Nothing
            items =
              [ Hashing.TLDecl value (mkDecl (S.NoQ localA))
              , Hashing.TLDecl value (mkDecl extA)
              , Hashing.TLDecl value (mkDecl (S.NoQ localB))
              , Hashing.TLDecl value (mkDecl extB)
              ]
            localNames = Set.fromList [value, localA, localB]
            expected =
              ( M.singleton value (Set.fromList [localA, localB])
              , M.singleton value (Set.fromList [extA, extB])
              )
        implSplitDepSetMaps env mn localNames items `shouldBe` expected

      it "keeps lexical local shadowing separate from qualified deps" $ do
        let value = hashTestName
            z = S.name "z"
            ext = S.GName (S.modName ["dep"]) (S.name "ext")
            mn = S.modName ["hash_shadow_local"]
            env = Acton.Env.setMod mn env0
            decl =
              S.Def
                NoLoc
                value
                []
                (S.PosPar z Nothing Nothing S.PosNIL)
                S.KwdNIL
                Nothing
                [ S.Expr NoLoc (S.Var NoLoc (S.NoQ z))
                , S.Expr NoLoc (S.Var NoLoc ext)
                ]
                S.NoDec
                S.fxPure
                Nothing
            items = [Hashing.TLDecl value decl]
            localNames = Set.fromList [value, z]
            (directLocalDeps, directExtDeps) = Hashing.implSplitDepsFromItems mn env localNames items
        implSplitDepSetMaps env mn localNames items `shouldBe`
          implSplitDepSetMapsSlow env mn localNames items
        M.lookup value directLocalDeps `shouldBe` Just []
        M.lookup value directExtDeps `shouldBe` Just [ext]

      it "keeps shadowed imported aliases out of impl dependencies" $ do
        let value = hashTestName
            shadowed = S.name "shadowed"
            dep = S.name "dep_value"
            mn = S.modName ["hash_shadow"]
            env =
              Acton.Env.addActiveNames
                [(shadowed, I.NAlias (S.GName (S.modName ["dep"]) dep))]
                (Acton.Env.setMod mn env0)
            decl =
              S.Def
                NoLoc
                value
                []
                (S.PosPar shadowed Nothing Nothing S.PosNIL)
                S.KwdNIL
                Nothing
                [S.Expr NoLoc (S.Var NoLoc (S.NoQ shadowed))]
                S.NoDec
                S.fxPure
                Nothing
            items = [Hashing.TLDecl value decl]
            localNames = Set.singleton value
        implSplitDepSetMaps env mn localNames items `shouldBe`
          implSplitDepSetMapsSlow env mn localNames items
        snd (Hashing.implSplitDepsFromItems mn env localNames items) `shouldBe`
          M.singleton value []

      it "keeps enclosing bindings across nested declarations" $ do
        let value = hashTestName
            inner = S.name "inner"
            shadowed = S.name "shadowed"
            dep = S.name "dep_value"
            mn = S.modName ["hash_nested_shadow"]
            env =
              Acton.Env.addActiveNames
                [(shadowed, I.NAlias (S.GName (S.modName ["dep"]) dep))]
                (Acton.Env.setMod mn env0)
            nested =
              S.Def
                NoLoc
                inner
                []
                S.PosNIL
                S.KwdNIL
                Nothing
                [S.Expr NoLoc (S.Var NoLoc (S.NoQ shadowed))]
                S.NoDec
                S.fxPure
                Nothing
            decl =
              S.Def
                NoLoc
                value
                []
                (S.PosPar shadowed Nothing Nothing S.PosNIL)
                S.KwdNIL
                Nothing
                [S.Decl NoLoc [nested]]
                S.NoDec
                S.fxPure
                Nothing
            items = [Hashing.TLDecl value decl]
            localNames = Set.fromList [value, inner]
        implSplitDepSetMaps env mn localNames items `shouldBe`
          implSplitDepSetMapsSlow env mn localNames items
        snd (Hashing.implSplitDepsFromItems mn env localNames items) `shouldBe`
          M.singleton value []

    describe "CompileScheduler" $ do
      it "waits for canceled generation cleanup before launching the replacement" $ do
        let gopts = C.defaultGlobalOptions { C.color = C.Never, C.quiet = True, C.jobs = 1 }
        sched <- Compile.newCompileScheduler gopts
        oldStarted <- newEmptyMVar
        oldCleanupStarted <- newEmptyMVar
        releaseOldCleanup <- newEmptyMVar
        newStarted <- newEmptyMVar
        _ <- Compile.startCompile sched 0 (\_ -> return ()) $ \_ ->
          E.finally
            (putMVar oldStarted () >> threadDelay 10000000)
            (putMVar oldCleanupStarted () >> takeMVar releaseOldCleanup)
        takeMVar oldStarted
        nextCompile <- async $
          Compile.startCompile sched 0 (\_ -> return ()) $ \_ -> putMVar newStarted ()
        takeMVar oldCleanupStarted
        E.finally
          (timeout 100000 (takeMVar newStarted) `shouldReturn` Nothing)
          (putMVar releaseOldCleanup ())
        _ <- wait nextCompile
        timeout 1000000 (takeMVar newStarted) `shouldReturn` Just ()

    describe "Project locks" $ do
      -- A cancel at any point of lockDependencies must leave every lock it
      -- took to withDependencyLocks to release.
      it "leaves no dependency lock taken after a cancel" $
        withSystemTempDirectory "acton-locks" $ \tmp -> do
          let dirs = [ tmp </> show n | n <- [1 .. 64 :: Int] ]
              lockAll = Project.withDependencyLocks $ \locks -> do
                Project.lockDependencies locks (\_ -> return ()) dirs
                threadDelay 10000000
              free dir = either (\(_ :: E.IOException) -> False) (const True)
                           <$> E.try (Project.withProjectLockOnWait dir (E.throwIO (userError "busy")) (return ()))
          mapM_ (createDirectoryIfMissing True) dirs
          forM_ [0, 25 .. 2500] $ \delay -> do
            build <- async lockAll
            threadDelay delay
            cancel build
            mapM free dirs `shouldReturn` map (const True) dirs

    describe "SIGTERM" $ do
      -- Under exitOnSigTerm a SIGTERM ends the action as a cancel would, so
      -- trySync passes it on, and the process exits with status 143.
      it "goes through trySync and exits with status 143" $ do
        ended <- E.try (exitOnSigTerm (void (trySync (raiseSignal sigTERM >> threadDelay 10000000))))
        ended `shouldBe` (Left (ExitFailure 143) :: Either ExitCode ())

    describe "ExtSource" $ do
      it "finds the file references of C code by text" $ do
        let code = B8.pack $ unlines
              [ "#include \"a.h\""
              , "  #  include <b/c.h>"
              , "#include_next \"d.h\""
              , "#import \"e.h\""
              , "#embed \"data.bin\""
              , "#if __has_include(\"f.h\") && __has_include_next(<g.h>)"
              , "#endif"
              , "// #include \"commented.h\""
              , "#define X \"x.h\""
              ]
        ExtSource.cFileRefs code `shouldBe`
          ( [ ExtSource.CRef True "a.h" True, ExtSource.CRef False "b/c.h" True, ExtSource.CRef True "d.h" True
            , ExtSource.CRef True "e.h" True, ExtSource.CRef True "data.bin" False
            , ExtSource.CRef True "f.h" True, ExtSource.CRef False "g.h" True ]
          , False )
      it "flags a directive that names its file through a macro" $ do
        snd (ExtSource.cFileRefs (B8.pack "#include HEADER\n")) `shouldBe` True
        snd (ExtSource.cFileRefs (B8.pack "#define HAS(h) __has_include(h)\n")) `shouldBe` True
      it "reads lines as the preprocessor does" $ do
        let code = B8.pack $ unlines
              [ "/* glue */ #include \"glue.h\""
              , "/*"
              , "#include \"hidden.h\""
              , "*/"
              , "#include \\"
              , "  \"continued.h\""
              , "static const char *s = \"/*\"; // don't"
              , "#include \"after.h\"\r"
              ]
        ExtSource.cFileRefs code `shouldBe`
          ( [ ExtSource.CRef True "glue.h" True, ExtSource.CRef True "continued.h" True, ExtSource.CRef True "after.h" True ]
          , False )
      it "resolves a reference the way clang does for the builder's include path" $
        withSystemTempDirectory "acton-ext-source" $ \root -> do
          createDirectoryIfMissing True (root </> "src")
          forM_ ["src/near.h", "src/both.h", "both.h", "top.h"] $ \f -> writeFile (root </> f) ""
          let ext = root </> "src" </> "native.ext.c"
              ref quoted name = ExtSource.CRef quoted name True
          ExtSource.resolveCRef root ext (ref True "near.h") >>= (`shouldBe` Just (root </> "src" </> "near.h"))
          ExtSource.resolveCRef root ext (ref True "both.h") >>= (`shouldBe` Just (root </> "src" </> "both.h"))
          ExtSource.resolveCRef root ext (ref True "top.h") >>= (`shouldBe` Just (root </> "top.h"))
          ExtSource.resolveCRef root ext (ref False "near.h") >>= (`shouldBe` Nothing)
          ExtSource.resolveCRef root ext (ref False "both.h") >>= (`shouldBe` Just (root </> "both.h"))
          ExtSource.resolveCRef root ext (ref True "stdio.h") >>= (`shouldBe` Nothing)
      it "finds the files that Zig code imports and embeds by text" $ do
        let code = B8.pack $ unlines
              [ "const std = @import(\"std\");"
              , "const a = @import(\"a.zig\");"
              , "const cfg = @import(\"build.zon\");"
              , "const data = @embedFile(\"data.bin\");"
              , "// const c = @import(\"commented.zig\");"
              , "const s = \"// no comment\"; const b = @import(\"b/c.zig\");"
              , "const t ="
              , "    \\\\@import(\"in_string.zig\")"
              , ";"
              , "const m = @import( \"spaced.zig\" );\r"
              ]
        ExtSource.zigFileRefs code `shouldBe`
          ( [ ExtSource.CRef True "a.zig" True, ExtSource.CRef True "build.zon" False
            , ExtSource.CRef True "data.bin" False, ExtSource.CRef True "b/c.zig" True
            , ExtSource.CRef True "spaced.zig" True ]
          , False )
      it "flags an @embedFile that names its file through an expression" $ do
        snd (ExtSource.zigFileRefs (B8.pack "const d = @embedFile(name);\n")) `shouldBe` True
        snd (ExtSource.zigFileRefs (B8.pack "// const d = @embedFile(name);\n")) `shouldBe` False
      it "resolves a Zig reference next to the importing file" $
        withSystemTempDirectory "acton-ext-source" $ \root -> do
          createDirectoryIfMissing True (root </> "src" </> "sub")
          forM_ ["src/near.zig", "src/sub/deep.zig", "top.zig"] $ \f -> writeFile (root </> f) ""
          let ext = root </> "src" </> "native.ext.zig"
              ref name = ExtSource.CRef True name True
          ExtSource.resolveZigRef ext (ref "near.zig") >>= (`shouldBe` Just (root </> "src" </> "near.zig"))
          ExtSource.resolveZigRef ext (ref "sub/deep.zig") >>= (`shouldBe` Just (root </> "src" </> "sub/deep.zig"))
          ExtSource.resolveZigRef ext (ref "top.zig") >>= (`shouldBe` Nothing)
      it "names the module source of an extension file" $ do
        ExtSource.extSourceOwner "/p/src/a/native.ext.c" `shouldBe` Just "/p/src/a/native.act"
        ExtSource.extSourceOwner "/p/src/a/native.ext.zig" `shouldBe` Just "/p/src/a/native.act"
        ExtSource.extSourceOwner "/p/src/.ext.c" `shouldBe` Nothing
        ExtSource.extSourceOwner "/p/src/.ext.zig" `shouldBe` Nothing
        ExtSource.extSourceOwner "/p/src/native.c" `shouldBe` Nothing
        ExtSource.extSourceOwner "/p/src/native.zig" `shouldBe` Nothing
      it "keeps the hash of an .ext.c that includes no project file" $
        ExtSource.extClosureHash (B8.pack "own") [] `shouldBe` B8.pack "own"
      it "never gives an .ext.zig the hash of an .ext.c" $
        ExtSource.zigClosureHash (B8.pack "own") [] `shouldNotBe` ExtSource.extClosureHash (B8.pack "own") []
      it "reads an .ext.zig with what it imports, and refuses a module with an .ext.c too" $
        withSystemTempDirectory "acton-ext-source" $ \root -> do
          createDirectoryIfMissing True (root </> "src")
          let paths = Project.Paths
                { Project.searchPath = [], Project.sysPath = root, Project.sysTypes = root
                , Project.projPath = root, Project.projOut = root </> "out", Project.projTypes = root </> "out" </> "types"
                , Project.binDir = root </> "out" </> "bin", Project.srcDir = root </> "src", Project.derived = Set.empty
                , Project.isTmp = False, Project.projName = "p", Project.runSource = Nothing }
              source = root </> "src" </> "m.act"
              mn = S.ModName [S.name "m"]
              hashOf = fmap (fmap ExtSource.extHash) (ExtSource.readExtSource paths mn source)
          writeFile (root </> "src" </> "m.ext.zig") "const helper = @import(\"helper.zig\");\n"
          writeFile (root </> "src" </> "helper.zig") "pub const x = 1;\n"
          ExtSource.readExtLang source >>= (`shouldBe` ExtSource.ExtZig)
          fmap (fmap ExtSource.extLang) (ExtSource.readExtSource paths mn source) >>= (`shouldBe` Just ExtSource.ExtZig)
          before <- hashOf
          writeFile (root </> "src" </> "helper.zig") "pub const x = 2;\n"
          after <- hashOf
          after `shouldNotBe` before
          writeFile (root </> "src" </> "m.ext.c") ""
          ExtSource.readExtLang source >>= (`shouldBe` ExtSource.ExtC)
          ExtSource.readExtSource paths mn source `shouldThrow` (\(_ :: Project.ProjectError) -> True)
      it "tells the files that editors leave next to the files they save" $ do
        forM_ [".x.swp", "x~", "#x#", "4913", ".DS_Store", ".#x.c", "x.c___jb_tmp___"] $ \f ->
          Project.isScratchFile ("/p/src" </> f) `shouldBe` True
        forM_ ["x.h", "native.ext.c", "a.act", "v2.h"] $ \f ->
          Project.isScratchFile ("/p/src" </> f) `shouldBe` False
      it "tells --tydb copies" $ do
        Project.isInterfaceCopy "/p/src/a.tydb/" `shouldBe` True
        Project.isInterfaceCopy "/p/src/a.tydb/data.mdb" `shouldBe` True
        Project.isInterfaceCopy "/p/src/a.act" `shouldBe` False

    describe "Actor witness placement" $ do
      let actorName = S.name "Example"
          modName = S.ModName [S.name "placement"]
          owner = S.GName modName actorName
          seed = S.name "seed"
          witness i = S.Internal S.Witness "evidence" i
          bind w deps = S.sAssign (S.pVar w Builtin.tInt)
                          (S.eCall (S.eVar $ S.name "make") $ map S.eVar deps)
          method deps = S.sDef (S.name "read") S.PosNIL Builtin.tInt
                          [S.sReturn $ S.eCall (S.eVar $ S.name "combine") $ map S.eVar deps] S.fxPure
          actor q body = S.Actor NoLoc actorName q
                           (S.ActorParams S.Concrete (S.pospar [(seed,Builtin.tInt)]) S.KwdNIL)
                           [Builtin.cActor] Nothing body S.NoDec Nothing
          place d = DeclWitnesses.placeActorWitnesses (Just modName) [S.Decl NoLoc [d]]
      it "hoists independent evidence, drops unused evidence and stores only method evidence" $ do
        let body = [bind (witness 0) [seed], bind (witness 1) [],
                    bind (witness 2) [seed], bind (witness 3) [witness 2],
                    method [witness 1,witness 3]]
            [global,S.Decl _ [result]] = place (actor [] body)
            fields = filter Names.isActorWitnessField $ Names.bound $ S.dbody result
        Names.bound global `shouldBe` [Names.actorWitnessGlobal owner 0]
        fields `shouldBe` [Names.actorWitnessField owner 0]
        filter Names.isWitness (Names.bound $ S.dbody result) `shouldBe` [witness 2]
        Names.free (filter S.isDecl $ S.dbody result) `shouldSatisfy`
          (\ns -> witness 1 `notElem` ns && witness 3 `notElem` ns && Names.actorWitnessField owner 0 `elem` ns)
      it "keeps constructor-only evidence local" $ do
        let body = [bind (witness 0) [seed],
                    S.sAssign (S.pVar (S.name "value") Builtin.tInt) (S.eVar $ witness 0)]
            [S.Decl _ [result]] = place (actor [] body)
        filter Names.isWitness (Names.bound $ S.dbody result) `shouldBe` [witness 0]
        filter Names.isActorWitnessField (Names.bound $ S.dbody result) `shouldBe` []
      it "does not hoist evidence whose type refers to an actor type parameter" $ do
        let tv = S.TV S.KType (S.name "T")
            body = [S.sAssign (S.pVar (witness 0) (S.tVar tv)) (S.eCall (S.eVar $ S.name "make") []),
                    method [witness 0]]
            [S.Decl _ [result]] = place (actor [S.QBind tv []] body)
        filter Names.isActorWitnessField (Names.bound $ S.dbody result) `shouldBe` [Names.actorWitnessField owner 0]
      it "does not hoist evidence whose type refers to its declaration group" $ do
        let body = [S.sAssign (S.pVar (witness 0) (S.tCon $ S.TC (S.NoQ actorName) []))
                      (S.eCall (S.eVar $ S.name "make") []), method [witness 0]]
            [S.Decl _ [result]] = place (actor [] body)
        filter Names.isActorWitnessField (Names.bound $ S.dbody result) `shouldBe` [Names.actorWitnessField owner 0]
      it "keeps field names stable when unused witness counters change" $ do
        let stored counter = case place (actor [] [bind (witness counter) [seed], method [witness counter]]) of
              [S.Decl _ [result]] -> filter Names.isActorWitnessField $ Names.bound $ S.dbody result
              _ -> []
        stored 3 `shouldBe` [Names.actorWitnessField owner 0]
        stored 73 `shouldBe` stored 3

    describe "Graph" $ do
      -- 1 imports 2 and 3, which both import 4.  9 is outside the graph.
      let diamond  = Graph.graph [(1, [2, 3, 9]), (2, [4]), (3, [4, 4]), (4, [])] :: Graph.Graph Int
          -- 2, 3 and 4 form a cycle that 1 enters and that leads to 5.
          cyclic   = Graph.graph [(1, [2]), (2, [3]), (3, [4]), (4, [2, 5]), (5, [])] :: Graph.Graph Int
          -- 1 imports itself.
          selfLoop = Graph.graph [(1, [1, 2]), (2, [])] :: Graph.Graph Int
      it "keeps the node order and each node's distinct dependencies inside the graph" $ do
        Graph.nodes diamond `shouldBe` [1, 2, 3, 4]
        map (Graph.depsOf diamond) [1, 3, 4, 9] `shouldBe` [[2, 3], [4], [], []]
        sort (Graph.usersOf diamond 4) `shouldBe` [2, 3]
        map (Graph.usersOf diamond) [1, 9] `shouldBe` [[], []]
      it "lists the reachable nodes once each in depth-first preorder" $ do
        Graph.preorder (Graph.depsOf diamond) [1] `shouldBe` [1, 2, 4, 3]
        Graph.preorder (Graph.depsOf diamond) [3, 1] `shouldBe` [3, 4, 1, 2]
        Graph.preorder (Graph.depsOf cyclic) [3] `shouldBe` [3, 4, 2, 5]
      it "closes over a step function, start nodes included" $ do
        Graph.closure (Graph.depsOf diamond) [2] `shouldBe` Set.fromList [2, 4]
        Graph.closure (Graph.depsOf cyclic) [3] `shouldBe` Set.fromList [2, 3, 4, 5]
        Graph.closure (Graph.depsOf cyclic) [] `shouldBe` Set.empty
      it "finds the dependents of nodes, the nodes included" $ do
        Graph.dependents diamond [4] `shouldBe` Set.fromList [1, 2, 3, 4]
        Graph.dependents diamond [2, 3] `shouldBe` Set.fromList [1, 2, 3]
        Graph.dependents cyclic [5] `shouldBe` Set.fromList [1, 2, 3, 4, 5]
      it "finds the strict dependents of a node, the node itself only on a cycle" $ do
        Graph.strictDependents diamond 4 `shouldBe` Set.fromList [1, 2, 3]
        Graph.strictDependents diamond 1 `shouldBe` Set.empty
        Graph.strictDependents cyclic 3 `shouldBe` Set.fromList [1, 2, 3, 4]
        Graph.strictDependents cyclic 5 `shouldBe` Set.fromList [1, 2, 3, 4]
        Graph.strictDependents selfLoop 1 `shouldBe` Set.fromList [1]
        Graph.strictDependents selfLoop 2 `shouldBe` Set.fromList [1]
      it "reports each cycle, a self-import included, dependencies first" $ do
        Graph.cycles diamond `shouldBe` []
        map sort (Graph.cycles cyclic) `shouldBe` [[2, 3, 4]]
        Graph.cycles selfLoop `shouldBe` [[1]]
        map sort (Graph.cycles (Graph.graph [(1, [2, 3]), (2, [1]), (3, [4]), (4, [3])]))
          `shouldBe` [[3, 4], [1, 2 :: Int]]
      it "finds the nodes on paths from start nodes to targets" $ do
        Graph.pathsTo diamond (== 4) [2] `shouldBe` Set.fromList [2, 4]
        Graph.pathsTo diamond (== 2) [1] `shouldBe` Set.fromList [1, 2]
        Graph.pathsTo diamond (== 1) [2] `shouldBe` Set.empty
        Graph.pathsTo diamond (const False) [1] `shouldBe` Set.empty
        Graph.pathsTo cyclic (== 5) [1] `shouldBe` Set.fromList [1, 2, 3, 4, 5]
        Graph.pathsTo cyclic (== 3) [4] `shouldBe` Set.fromList [2, 3, 4]
      it "selects for an edit what the hand-written searches select" $ do
        -- Every set of DBP providers and every non-empty set of edited modules.
        let mismatches =
              [ (adjacency, providers, changed)
              | adjacency <- selectionGraphs
              , let g    = Graph.graph adjacency
                    keys = map fst adjacency
              , providers <- subsequences keys
              , changed <- filter (not . null) (subsequences keys)
              , let isProvider = (`elem` providers)
              , Graph.affectedBy g isProvider changed /= searchedSelection adjacency isProvider changed
              ]
        mismatches `shouldBe` []

    describe "Environment" $ do
      it "forgets defaults when row expressions are no longer available" $ do
        let d = S.DfltExpr (S.eInt 3) (S.eInt 3)
            x = S.name "x"
            defaultRow = S.tDefRow S.PRow x Builtin.tInt d S.posNil
            requiredRow = S.tRow S.PRow x Builtin.tInt S.posNil
        Acton.Env.headcast env0 defaultRow requiredRow `shouldBe` True
        Acton.Env.glb env0 defaultRow defaultRow `shouldBe` Just requiredRow
        Acton.Env.lub env0 defaultRow defaultRow `shouldBe` Just requiredRow
        Acton.Env.glb env0 defaultRow requiredRow `shouldBe` Just requiredRow
        Acton.Env.lub env0 defaultRow requiredRow `shouldBe` Just requiredRow

      it "treats mismatched .tydb headers for loaded modules as stale" $ do
        withSystemTempDirectory "acton-env" $ \dir -> do
          let directMod = S.modName ["direct"]
              directTy = dir </> "direct.tydb"
              valueName = S.name "value"
              iface = [(valueName, I.NVar S.tWild)]
              directIface = I.NModule [] iface Nothing
              directModule = S.Module directMod [] Nothing []
              env1 = Acton.Env.addMod directMod [] iface Nothing env0
          InterfaceFiles.writeFile
            directTy
            B8.empty
            B8.empty
            B8.empty
            Nothing
            []
            []
            []
            []
            []
            []
            []
            Nothing
            directIface
            directModule
          stored <- InterfaceFiles.readFile directTy
          InterfaceFiles.writeFileWithVersion
            (map (+ 1) S.version)
            (InterfaceFiles.storedCompiler stored)
            directTy
            (InterfaceFiles.storedSourceHash stored)
            (InterfaceFiles.storedPubHash stored)
            (InterfaceFiles.storedImplHash stored)
            (InterfaceFiles.storedSourceMeta stored)
            (InterfaceFiles.storedEmbeds stored)
            (InterfaceFiles.storedImports stored)
            (InterfaceFiles.storedSourceImports stored)
            (InterfaceFiles.storedDepModules stored)
            (InterfaceFiles.storedNames stored)
            []
            (InterfaceFiles.storedRoots stored)
            (InterfaceFiles.storedTests stored)
            (InterfaceFiles.storedDoc stored)
            (InterfaceFiles.storedInterface stored)
            (InterfaceFiles.storedTyped stored)
          (_env2, mi) <- Acton.Env.doImp [dir] env1 directMod
          map fst (Acton.Env.modulePublicTEnv mi) `shouldBe` [valueName]

    describe "Pass 1: Parser" $ do

      it "reports rough parse progress by source offset" $ do
        progressRef <- newIORef []
        _ <- P.parseModule (S.modName ["progress"]) "progress.act" "x = 1\n" (Just $ \completed total ->
          modifyIORef' progressRef (++ [(completed, total)]))
        progress <- readIORef progressRef
        let completed = map fst progress
            monotonic xs = and (zipWith (<=) xs (drop 1 xs))
        progress `shouldSatisfy` (not . null)
        completed `shouldSatisfy` monotonic
        last progress `shouldBe` (6, 6)

      describe "Basic Syntax" $ do
        testParse env0 ["syntax1"]

      describe "Docstrings" $ do
        testParse env0 ["docstrings"]
        testDocstrings env0 "docstrings"

        it "preserves indented examples when printing and reparsing a method" $ do
          let src = unlines
                [ "class Example:"
                , "    \"Title\\n\" r\"    path\\name\""
                , "    def show(self):"
                , "        \"\"\""
                , "        Example"
                , ""
                , "            run(\"{value}\")"
                , "        \"\"\""
                , "        pass"
                ]
              parse s = P.parseModule (S.modName ["example"]) "example.act" s Nothing
              docs ss = concat [S.ddoc d : docs (S.declbody d) | S.Decl _ ds <- ss, d <- ds]
          parsed <- liftIO $ parse src
          docs (S.mbody parsed) `shouldBe`
            [Just "Title\npath\\name", Just "Example\n\n    run(\"{value}\")"]
          let printed = prstr parsed
          printed `shouldContain` "        \"\"\"\n        Example\n\n            run("
          reparsed <- liftIO $ parse printed
          reparsed `shouldBe` parsed
          DocP.printMdDoc (I.NModule [] [] Nothing) parsed `shouldContain`
            "Example\n\n    run(\"{value}\")"

      describe "Structural indentation" $ do
        forM_ ["    ", "\t"] $ \indent ->
          it ("accepts consistent " ++ show indent ++ " indentation") $ do
            expectChunkedParseMatchesSerial $ unlines
              [ "def first(flag):"
              , indent ++ "if flag:"
              , indent ++ indent ++ "return 1"
              , indent ++ "else:"
              , indent ++ indent ++ "return 2"
              , "def second():"
              , indent ++ "return 3"
              ]

        forM_ [("    ", "\t"), ("\t", "    ")] $ \(first, second) -> do
          it ("rejects mixing across lines after " ++ show first) $ do
            let prefix = "def first():\n" ++ first ++ "pass\n"
            expectMixedIndentation (length prefix) (prefix ++ second ++ "pass\n")

          it ("rejects mixing across chunks after " ++ show first) $ do
            let prefix = "def first():\n" ++ first ++ "pass\ndef second():\n"
            expectMixedIndentation (length prefix) (prefix ++ second ++ "pass\n")

          it ("points at the conflicting character within " ++ show (first ++ second)) $ do
            let prefix = "def first():\n" ++ first
            expectMixedIndentation (length prefix) (prefix ++ second ++ "pass\n")

          it ("merges a failed chunk's summary after " ++ show first) $ do
            let prefix = "def first():\n" ++ first ++ "pass\ndef second():\n"
                input = prefix ++ second ++ "pass\n" ++ first ++ "pass\n"
            expectMixedIndentation (length prefix) input

        it "rejects visually aligned indentation that changes return nesting" $ do
          let prefix = "def first(flag):\n    if flag:\n        pass\n"
          expectMixedIndentation (length prefix) (prefix ++ "\treturn\n")

        it "ignores comments, blank lines, literals, and continuation alignment" $ do
          expectChunkedParseMatchesSerial $ unlines
            [ "\"\"\"module docs"
            , "\t    arbitrary indentation"
            , "\"\"\""
            , "\t # before imports"
            , "import math"
            , "\t \t"
            , "def first():"
            , "\t # before the first statement"
            , "    text = \"\"\"literal"
            , "\t    arbitrary indentation"
            , "\"\"\""
            , "    values = ("
            , "\t 1,"
            , " \t2,"
            , "\t)"
            , "    total = 1 + \\"
            , "\t 2"
            , "    return text"
            , "\t # trailing comment"
            , "\t "
            ]

        it "allows space alignment in a tab-indented file" $ do
          expectChunkedParseMatchesSerial $ unlines
            [ "def first():"
            , "\tvalues = ("
            , "    1,"
            , "    2,"
            , "    )"
            , "\treturn values"
            ]

        it "checks indentation after imports and a module docstring" $ do
          let prefix = "\"\"\"docs\"\"\"\nimport math\ndef first():\n    pass\ndef second():\n"
          expectMixedIndentation (length prefix) (prefix ++ "\tpass\n")

        it "handles CRLF and a missing final newline" $ do
          let prefix = "def first():\r\n    pass\r\ndef second():\r\n"
          expectMixedIndentation (length prefix) (prefix ++ "\tpass")

        it "combines cached indentation summaries independently of grouping" $ do
          let a = P.Indentation (Just 10) Nothing
              b = P.noIndentation
              c = P.Indentation Nothing (Just 30)
              merge = P.mergeIndentation
          merge (merge a b) c `shouldBe` merge a (merge b c)
          merge a c `shouldBe` merge c a
          merge (P.Indentation (Just 40) Nothing) a `shouldBe` a

        testModuleParseError "mixed_indentation" "def first():\n\tpass\n\t pass\n"

      describe "Module Structure" $ do
        describe "Module-level docstrings" $ do
          it "allows single-line docstring before import" $ do
            let input = "\"\"\"Module docstring\"\"\"\nimport math\n"
            case parseModuleTest input of
              Left err -> expectationFailure $ "Parse failed: " ++ err
              Right _ -> return ()

          it "allows multi-line docstring before import" $ do
            let input = "\"\"\"Module docstring\nwith multiple lines\"\"\"\nimport math\n"
            case parseModuleTest input of
              Left err -> expectationFailure $ "Parse failed: " ++ err
              Right _ -> return ()

        describe "Invalid module structure (before imports)" $ do
          testModuleParseError "module_var_before_import" "x = 42\nimport math\n"
          testModuleParseError "module_call_before_import" "print(\"hello\")\nimport math\n"
          testModuleParseError "module_number_before_import" "42\nimport math\n"
          testModuleParseError "module_list_before_import" "[1, 2, 3]\nimport math\n"
          testModuleParseError "module_dict_before_import" "{\"key\": \"value\"}\nimport math\n"
          testModuleParseError "module_if_before_import" "if True:\n    pass\nimport math\n"
          testModuleParseError "module_for_before_import" "for i in range(10):\n    pass\nimport math\n"
          testModuleParseError "module_class_before_import" "class Foo:\n    pass\nimport math\n"
          testModuleParseError "module_func_before_import" "def foo():\n    pass\nimport math\n"
          testModuleParseError "module_actor_before_import" "actor Foo():\n    pass\nimport math\n"

        describe "Module-level constants" $ do
          it "allows top-level declarations, signatures, and assignments" $ do
            expectModuleParseSuccess $ unlines
              [ "value : int"
              , "def helper() -> int:"
              , "    return 41"
              , "value = helper()"
              ]

          it "rejects top-level expression statements" $ do
            err <- expectModuleParseFailure $ unlines
              [ "value = 1"
              , "1 + 2"
              ]
            err `shouldContain` "Only declarations and assignments are allowed at the module top level"

          it "rejects top-level control flow" $ do
            err <- expectModuleParseFailure $ unlines
              [ "import math"
              , "if True:"
              , "    value = 1"
              ]
            err `shouldContain` "Only declarations and assignments are allowed at the module top level"

          it "rejects top-level reassignment" $ do
            err <- expectModuleParseFailure $ unlines
              [ "value = 1"
              , "value = 2"
              ]
            err `shouldContain` "Module top-level name 'value' cannot be assigned more than once"

          it "allows top-level destructuring with at least one bound name" $ do
            expectModuleParseSuccess "left, _ = (1, 2)\n"

          it "rejects duplicate names within one top-level assignment" $ do
            err <- expectModuleParseFailure "left, left = (1, 2)\n"
            err `shouldContain` "Module top-level name 'left' cannot be assigned more than once"

          it "rejects top-level wildcard-only assignment" $ do
            _ <- expectModuleParseFailure "_ = 1\n"
            return ()

          it "rejects top-level assignments with no bound names" $ do
            err <- expectModuleParseFailure "[] = []\n"
            err `shouldContain` "Module top-level assignments must bind at least one name"

          it "rejects top-level wildcard-only destructuring assignment" $ do
            err <- expectModuleParseFailure "[_, _] = [1, 2]\n"
            err `shouldContain` "Module top-level assignments must bind at least one name"

        describe "Parser warm-up" $ do
          -- A parse error in the sample would leave parser CAFs cold; see
          -- Note [Parser warm-up] in Acton.Parser.
          it "runs every entry point over its sample without a parse error" $
            P.runParserWarmUp

          it "parses its sample the same chunked and serially" $
            expectChunkedParseMatchesSerial P.parserWarmUpSample

        describe "Chunked module parser" $ do
          it "matches the serial parser for mixed top-level forms" $ do
            expectChunkedParseMatchesSerial $ unlines
              [ "\"\"\"module docs\"\"\""
              , "import math"
              , "answer: int"
              , "answer = ("
              , "    40 +"
              , "    2"
              , ")"
              , "class Box:"
              , "    def get(self):"
              , "        return answer"
              , "actor Worker(env):"
              , "    def run(self):"
              , "        env.exit(0)"
              ]

          it "does not split on column-zero text inside strings" $ do
            expectChunkedParseMatchesSerial $ unlines
              [ "text = \"\"\""
              , "def not_a_chunk():"
              , "    pass"
              , "\"\"\""
              , "formatted = \"value {str('class also_not_a_chunk:')}\""
              , "def real():"
              , "    return text"
              ]

          it "matches triple-string quote run handling" $ do
            expectChunkedParseMatchesSerial $ unlines
              [ "quote_tail = \"\"\"foo\"\"\"\""
              , "two_quote_tail = \"\"\"foo\"\"\"\"\""
              , "formatted = \"\"\"value {str(\"class not_a_chunk:\")}\"\"\"\""
              , "def real():"
              , "    return formatted"
              ]

          it "preserves adjacent declaration grouping" $ do
            expectChunkedParseMatchesSerial $ unlines
              [ "def even(n):"
              , "    if n == 0:"
              , "        return True"
              , "    return odd(n - 1)"
              , "def odd(n):"
              , "    if n == 0:"
              , "        return False"
              , "    return even(n - 1)"
              , "value = even(2)"
              ]

          it "keeps a decorator and the class or actor it marks in one chunk" $ do
            expectChunkedParseMatchesSerial $ unlines
              [ "@final"
              , "class Box:"
              , "    pass"
              , "@final"
              , "class Crate(object):"
              , "    def get(self) -> int:"
              , "        return 1"
              , "@final"
              , "actor Counter():"
              , "    def get() -> int:"
              , "        return 1"
              , "value = Crate().get()"
              ]

          it "reports later chunk parse errors at original source lines" $ do
            let input = unlines
                  [ "ok = 1"
                  , "def broken():"
                  , "    if True"
                  , "        pass"
                  ]
                moduleName = S.modName ["chunked"]
            result <- E.try (P.parseModule moduleName "chunked.act" input Nothing)
            case result of
              Left (bundle :: ParseErrorBundle String P.CustomParseError) ->
                parseBundleErrorLine bundle `shouldBe` 3
              Right _ ->
                expectationFailure "Expected chunked parser to reject malformed input"

          it "returns diagnostics for chunk scanner failures" $ do
            let input = "    pass\n"
                moduleName = S.modName ["chunked"]
            result <- Compile.parseActSource C.defaultCompileOptions moduleName "chunked.act" input Nothing
            case result of
              Left [diagnostic] ->
                renderDiagnosticText diagnostic `shouldContain` "non-top-level text before first chunk"
              Left diagnostics ->
                expectationFailure ("Expected one diagnostic, got " ++ show (length diagnostics))
              Right _ ->
                expectationFailure "Expected scanner failure diagnostic"

          it "matches the serial parser for existing fixtures" $ do
            actFiles <- actFilesUnder ("test" </> "src")
            forM_ actFiles $ \actFile -> do
              input <- readFile actFile
              expectChunkedParseMatchesSerialFile actFile input

      describe "Numeric literals" $ do
        it "parses INT64_MIN as a single literal" $ do
          case parseStmtAst "a = -9223372036854775808" of
            Left err -> expectationFailure $ "Parse failed: " ++ err
            Right [S.Assign _ _ expr] -> case expr of
              S.Int _ ival lexeme -> do
                ival `shouldBe` (-9223372036854775808)
                lexeme `shouldBe` "-9223372036854775808"
              other -> expectationFailure $ "Expected Int literal, got " ++ show other
            Right other -> expectationFailure $ "Unexpected AST: " ++ show other

        it "keeps unary minus above exponentiation for -1**2" $ do
          case parseExprAst "-1**2" of
            Left err -> expectationFailure $ "Parse failed: " ++ err
            Right (S.UnOp _ S.UMinus inner) -> case inner of
              S.BinOp _ lhs op rhs -> do
                op `shouldBe` S.Pow
                case lhs of
                  S.Int _ ival lexeme -> do
                    ival `shouldBe` 1
                    lexeme `shouldBe` "1"
                  other -> expectationFailure $ "Expected left int literal, got " ++ show other
                case rhs of
                  S.Int _ ival lexeme -> do
                    ival `shouldBe` 2
                    lexeme `shouldBe` "2"
                  other -> expectationFailure $ "Expected right int literal, got " ++ show other
              other -> expectationFailure $ "Expected power expression, got " ++ show other
            Right other -> expectationFailure $ "Expected unary minus, got " ++ show other

        it "respects parentheses for (-1)**2" $ do
          case parseExprAst "(-1)**2" of
            Left err -> expectationFailure $ "Parse failed: " ++ err
            Right (S.BinOp _ lhs op rhs) -> do
              op `shouldBe` S.Pow
              case lhs of
                S.Paren _ (S.Int _ ival lexeme) -> do
                  ival `shouldBe` (-1)
                  lexeme `shouldBe` "-1"
                other -> expectationFailure $ "Expected parenthesized negative literal, got " ++ show other
              case rhs of
                S.Int _ ival lexeme -> do
                  ival `shouldBe` 2
                  lexeme `shouldBe` "2"
                other -> expectationFailure $ "Expected right int literal, got " ++ show other
            Right other -> expectationFailure $ "Expected power expression, got " ++ show other

      describe "Assignment" $ do
        -- "=" must not match the first character of "==", or "e = a == b" turns into
        -- the chained assignment "e = a = () = b" (the middle pattern being empty)
        testParseOutput "e = a == b" "e = a == b"
        testParseOutput "e = a = b" "e = a = b"

      describe "Optional chaining" $ do
        it "parses optional chaining expression statements without crashing" $ do
          case parseStmtAst "l?.append(1)" of
            Left err -> expectationFailure $ "Parse failed: " ++ err
            Right [S.Expr _ expr@S.OptChain{}] -> loc expr `shouldNotBe` NoLoc
            Right other -> expectationFailure $ "Unexpected AST: " ++ show other

      describe "After statements" $ do
        let afterIn body = parseStmtAst ("def f():\n    " ++ body)
            afterParts body = case afterIn body of
              Right [S.Decl _ [S.Def{S.dbody = [S.After _ now e _]}]] -> Right (now, e)
              other -> Left (show other)
            expectAfter body now delay = afterParts body `shouldBe` fmap ((,) now) (parseExprAst delay)

        it "measures the delay from the current time after the now keyword" $
          expectAfter "after now 3.8: g()" True "3.8"
        it "measures a plain delay from the inherited baseline" $
          expectAfter "after 3.8: g()" False "3.8"
        it "takes a parenthesized delay after the now keyword" $
          expectAfter "after now (d * 2): g()" True "(d * 2)"
        it "reads now without a following delay as a variable" $
          expectAfter "after now: g()" False "now"
        it "reads now followed by an attribute as a variable" $
          expectAfter "after now.delay: g()" False "now.delay"
        it "reads now as a variable inside the delay after the now keyword" $
          expectAfter "after now now: g()" True "now"
        it "prints the now keyword" $
          case afterIn "after now 3.8: g()" of
            Right [S.Decl _ [S.Def{S.dbody = [s]}]] -> Pretty.print s `shouldBe` "after now 3.8: g()"
            other -> expectationFailure $ "Unexpected parse: " ++ show other

      describe "The reserved word embed" $ do
        forM_ [ ("a variable of a module", "size = 3\n", " = size + 1\n")
              , ("a variable of a function", "def f():\n    size = 3\n    ", " = size + 1\n")
              , ("a function", "def ", "(path):\n    return path\n")
              , ("a method", "class Page(object):\n    def ", "(self):\n        pass\n")
              , ("a parameter", "def page(path, ", "):\n    return path\n")
              , ("a class", "class ", "(object):\n    pass\n")
              , ("the first part of a module name", "import ", ".files\n")
              , ("a later part of a module name without quotes", "import web.", "\n")
              , ("an attribute without quotes", "def f(page):\n    return page.", "\n")
              , ("a called attribute without quotes", "def f(page):\n    return page.", "(\"x\")\n")
              , ("a value", "def f():\n    return ", "\n")
              ] $ \(place, before, after) ->
          it ("refuses embed as " ++ place) $ expectEmbedRefused before after

        it "reads embed in quotes as an attribute name" $
          case parseExprAst "page.\"embed\"" of
            Right e@(S.Dot _ _ n) -> do
              S.nstr n `shouldBe` "embed"
              Pretty.print e `shouldBe` "page.'embed'"
              parseExprAst (Pretty.print e) `shouldBe` Right e
            other -> expectationFailure $ "Unexpected parse: " ++ show other

        it "reads embed in quotes as a later part of a module name" $
          (S.importedModules <$> P.parseModuleImports "quoted.act" "import web.\"embed\"\n")
            `shouldReturn` [S.modName ["web", "embed"]]

        it "reads a name that starts with embed as a name" $
          forM_ ["embedded", "embed_files", "Embed"] $ \n ->
            parseExprAst n `shouldBe` Right (S.Var NoLoc (S.NoQ (S.name n)))

      describe "The expression embed" $ do
        it "takes a relative path with / between its components" $
          forM_ ["web/index.html", "a", "a b/c d.txt", "a*/b", "web/\229\8364.txt", ".hidden", "a..b", "outer/x", "src/out/x.bin", "x.out"] $ \path ->
            Embed.pathProblem path `shouldBe` Nothing

        it "refuses a path that is not relative, a component that is empty, . or .., and a backslash" $ do
          Embed.pathProblem "../x" `shouldBe`
            Just "the path \"../x\" of embed must be a relative path inside the project, using / and without . or .. components"
          forM_ ["", "/etc/hosts", "a/../b", "./a", "a/.", "a//b", "a/", "a\\b", "out/../x", "a{b}/.."] $ \path ->
            Embed.pathProblem path `shouldBe`
              Just ("the path \"" ++ path ++ "\" of embed must be a relative path inside the project, using / and without . or .. components")

        it "refuses a path with a double quote, a brace or a control character" $ do
          Embed.pathProblem "a{b}.txt" `shouldBe`
            Just "the path \"a{b}.txt\" of embed has a double quote, a brace or a control character"
          forM_ ["a}", "a\"b", "a\tb", "a\DELb", "out/a{b}"] $ \path ->
            Embed.pathProblem path `shouldBe`
              Just ("the path \"" ++ path ++ "\" of embed has a double quote, a brace or a control character")

        it "refuses a path whose first component is out" $ do
          Embed.pathProblem "out/x.bin" `shouldBe`
            Just "\"out/x.bin\" is in out, which a build writes and which is not committed"
          Embed.pathProblem "out" `shouldBe`
            Just "\"out\" is in out, which a build writes and which is not committed"

        it "takes and refuses the paths of the list that the test of std.build.derive.embed_call reads" $ do
          -- embed_call writes an embed expression for a function of a
          -- derived module and has the rule of pathProblem, written in
          -- Acton.  Its test in test/stdlib_tests/src/test_build_derive.act
          -- runs it on the same list.
          Just paths <- Ae.decodeFileStrict "../../test/stdlib_tests/data/embed_paths.json" :: IO (Maybe (M.Map String [String]))
          forM_ (paths M.! "taken") $ \path -> (path, Embed.pathProblem path) `shouldBe` (path, Nothing)
          forM_ (paths M.! "refused") $ \path -> (path, Embed.pathProblem path) `shouldSatisfy` (isJust . snd)

        it "reads the form, prints it and reads it again" $
          forM_ ["web/index.html", "x", "web/a b.txt", "a*/b c.txt", "web/\229\8364\128512.txt"] $ \path -> do
            let src = "embed(\"" ++ path ++ "\")"
            case parseExprAst src of
              Right e@(S.Embed l p f) -> do
                (l, p, f) `shouldBe` (Loc 0 (length src), path, Nothing)
                Pretty.print e `shouldBe` src
                parseExprAst (Pretty.print e) `shouldBe` Right e
              other -> expectationFailure $ "Unexpected parse: " ++ show other

        it "reads white space, a line break and a comment between the parentheses" $
          forM_ ["embed ( \"x\" )", "embed(\n    \"x\"\n)", "embed(  # the page\n    \"x\")"] $ \src ->
            parseExprAst src `shouldBe` Right (S.Embed NoLoc "x" Nothing)

        it "reads the form wherever an expression may stand" $
          forM_ ["embed(\"a\").decode()", "[embed(\"a\"), embed(\"b\")]", "{\"/a\": (body = embed(\"a\"), size = 3)}", "len(embed(\"a\")) + 1"] $ \src ->
            (Pretty.print <$> parseExprAst src) `shouldBe` Right src

        it "finds the embed expressions of a module and fills each of them" $
          forM_ [P.parseModuleSerial, P.parseModule] $ \parse -> do
            m <- parse (S.modName ["page"]) "page.act" embedPlaces Nothing
            let paths     = [ "p" ++ show n | n <- [1 .. 71 :: Int] ]
                fill e    = Just e { S.efile = Just (toInteger (length (S.epath e)), S.epath e) }
                Just full = Embed.embeds fill m
            map S.epath (Embed.embedExprs m) `shouldBe` paths
            map S.efile (Embed.embedExprs m) `shouldBe` map (const Nothing) paths
            map S.efile (Embed.embedExprs full) `shouldBe` [ Just (toInteger (length path), path) | path <- paths ]

        forM_ [ ("no path", "embed()")
              , ("a name", "embed(path)")
              , ("two paths", "embed(\"a\", \"b\")")
              , ("a comma after the path", "embed(\"a\",)")
              , ("two literals", "embed(\"a\" \"b\")")
              , ("single quotes", "embed('a')")
              , ("triple quotes", "embed(\"\"\"a\"\"\")")
              , ("the prefix b", "embed(b\"a\")")
              , ("the prefix r", "embed(r\"a\")")
              , ("an operator", "embed(\"a\" + \"b\")")
              , ("a keyword argument", "embed(path=\"a\")")
              , ("a path over two lines", "embed(\"a\n.txt\")")
              , ("an escaped double quote", "embed(\"a\\\"b\")")
              ] $ \(what, form) ->
          it ("refuses " ++ what ++ " after the word") $
            expectEmbedError (Loc 7 12) P.EmbedForm ("page = " ++ form ++ "\n")

        it "refuses a path that breaks the rule, at the literal" $
          forM_ ["../x", "/etc/hosts", "", "a\\b", "a{b}.txt", "out/x.bin"] $ \path -> do
            let before        = "page = embed( "
                Just problem  = Embed.pathProblem path
            expectEmbedError (Loc (length before) (length before + length path + 2)) (P.EmbedPath problem)
              (before ++ "\"" ++ path ++ "\" )\n")

        it "has the type bytes and the effect pure" $ do
          let e   = S.Embed NoLoc "web/a.txt" Nothing
              src = unlines
                [ "data = embed(\"web/a.txt\")"
                , "pure def size() -> int:"
                , "    return len(embed(\"web/a.txt\"))"
                ]
          QuickType.qType env0 Acton.CodeGen.adjust e `shouldBe` (Builtin.tBytes, S.fxPure, e)
          parsed <- liftIO $ P.parseModule (S.modName ["page"]) "<page>" src Nothing
          env <- liftIO $ Acton.Env.mkEnv systemTypes env0 parsed
          kchecked <- liftIO $ Acton.Kinds.check env parsed
          (I.NModule _ te _, _, _, _) <- liftIO $ Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
          lookup (S.name "data") te `shouldBe` Just (I.NVar Builtin.tBytes)

        it "hashes the path of the expression and the size and the SHA-256 of its file" $ do
          let n          = S.name "data"
              hashOf p f = Hashing.nameHashesFromItems [Hashing.TLStmt n (S.Assign NoLoc [S.PVar NoLoc n Nothing] (S.Embed NoLoc p f))] M.! n
              hashes     = [ hashOf "web/a.txt" Nothing, hashOf "web/a.txt" (Just (3, "aa")), hashOf "web/a.txt" (Just (4, "aa"))
                           , hashOf "web/a.txt" (Just (3, "ab")), hashOf "web/b.txt" (Just (3, "aa")) ]
          nub hashes `shouldBe` hashes

        it "names a path in the generated C by 32 hexadecimal digits of its SHA-256" $ do
          Embed.pathDigits "web/app.js" `shouldBe` "e24e4bd32090b0c400a70f02d1b844df"
          Embed.pathDigits "web/\229.txt" `shouldBe` take 32 (B8.unpack (Base16.encode (SHA256.hash (B8.pack "web/\195\165.txt"))))

        it "generates a data C file with an array for each embedded file that has content" $
          Acton.CodeGen.tagged "7b0e" (Acton.CodeGen.genEmbedData env0 (S.modName ["shop", "assets"]) "../../../"
              (map (\file -> (file, Nothing)) [("data/empty.bin", 0, "e3b0"), ("web/a b*/app.js", 3, "ba78"), ("web/app.js", 1234, "5c1f")]))
            `shouldBe` init (unlines
              [ "/* Acton impl hash: 7b0e */"
              , "#pragma clang diagnostic push"
              , "#pragma clang diagnostic ignored \"-Wc23-extensions\""
              , "/* ba78 */"
              , "const _Alignas(16) unsigned char shopQ_assetsQ_embed$" ++ Embed.pathDigits "web/a b*/app.js" ++ "[] = {"
              , "#embed \"../../../web/a b*/app.js\""
              , "};"
              , "_Static_assert(sizeof shopQ_assetsQ_embed$" ++ Embed.pathDigits "web/a b*/app.js" ++ " == 3, \"web/a b*/app.js\");"
              , "/* 5c1f */"
              , "const _Alignas(16) unsigned char shopQ_assetsQ_embed$e24e4bd32090b0c400a70f02d1b844df[] = {"
              , "#embed \"../../../web/app.js\""
              , "};"
              , "_Static_assert(sizeof shopQ_assetsQ_embed$e24e4bd32090b0c400a70f02d1b844df == 1234, \"web/app.js\");"
              , "#pragma clang diagnostic pop"
              ])

        it "writes the bytes of a file that starts with a byte order mark which the C compiler refuses" $
          withSystemTempDirectory "acton-embed-marked" $ \dir -> do
            -- The mark of UTF-16, the mark of UTF-8, which the C compiler
            -- takes, and the mark of UTF-16 after another byte.
            let contents  = [ ("utf16.txt", B8.pack ("\255\254" ++ ['a' .. 'p'])), ("utf8.txt", B8.pack "\239\187\191hi"), ("second.bin", B8.pack "a\255\254") ]
                files     = [ InterfaceFiles.EmbeddedFile path (toInteger (B8.length content)) (Hashing.hashHex (SHA256.hash content)) (InterfaceFiles.SourceFileMeta 0 0 0 Nothing Nothing)
                            | (path, content) <- contents ]
                sha path  = head [ InterfaceFiles.embeddedSha256 f | f <- files, InterfaceFiles.embeddedPath f == path ]
                array p   = "shopQ_assetsQ_embed$" ++ Embed.pathDigits p
            forM_ contents $ \(path, content) -> B8.writeFile (dir </> path) content
            marked <- mapM (Compile.markedContent dir) files
            marked `shouldBe` [Just (snd (head contents)), Nothing, Nothing]
            Acton.CodeGen.genEmbedData env0 (S.modName ["shop", "assets"]) "../../../"
                (zip [ (InterfaceFiles.embeddedPath f, InterfaceFiles.embeddedSize f, InterfaceFiles.embeddedSha256 f) | f <- files ] marked)
              `shouldBe` init (unlines
                [ "#pragma clang diagnostic push"
                , "#pragma clang diagnostic ignored \"-Wc23-extensions\""
                , "/* " ++ sha "utf16.txt" ++ " */"
                , "const _Alignas(16) unsigned char " ++ array "utf16.txt" ++ "[18] = {"
                , "\"\\377\\376\\141\\142\\143\\144\\145\\146\\147\\150\\151\\152\\153\\154\\155\\156\""
                , "\"\\157\\160\""
                , "};"
                , "_Static_assert(sizeof " ++ array "utf16.txt" ++ " == 18, \"utf16.txt\");"
                , "/* " ++ sha "utf8.txt" ++ " */"
                , "const _Alignas(16) unsigned char " ++ array "utf8.txt" ++ "[] = {"
                , "#embed \"../../../utf8.txt\""
                , "};"
                , "_Static_assert(sizeof " ++ array "utf8.txt" ++ " == 5, \"utf8.txt\");"
                , "/* " ++ sha "second.bin" ++ " */"
                , "const _Alignas(16) unsigned char " ++ array "second.bin" ++ "[] = {"
                , "#embed \"../../../second.bin\""
                , "};"
                , "_Static_assert(sizeof " ++ array "second.bin" ++ " == 3, \"second.bin\");"
                , "#pragma clang diagnostic pop"
                ])
            -- The bytes are the ones that the .tydb records.
            Compile.markedContent dir (head files) { InterfaceFiles.embeddedSha256 = sha "utf8.txt" }
              `shouldThrow` (\e -> E.displayException (e :: Compile.FileChanged) == "utf16.txt changed while the build ran. Run the build again")

        it "generates a bytes value that borrows the array of the data C file" $ do
          let src    = unlines
                [ "page = embed(\"web/app.js\")"
                , "def empty() -> bytes:"
                , "    return embed(\"data/empty.bin\")"
                , "def again() -> bytes:"
                , "    return embed(\"web/app.js\")"
                ]
              fill e = Just e { S.efile = Just (if S.epath e == "web/app.js" then 1234 else 0, "5c1f") }
              array  = "shopQ_assetsQ_embed$e24e4bd32090b0c400a70f02d1b844df"
          parsed <- P.parseModule (S.modName ["shop", "assets"]) "<assets>" src Nothing
          let Just filled = Embed.embeds fill parsed
          env <- Acton.Env.mkEnv systemTypes env0 filled
          kchecked <- Acton.Kinds.check env filled
          (_, tchecked, typeEnv, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
          (normalized, normEnv) <- Acton.Normalizer.normalize typeEnv tchecked
          (deacted, deactEnv) <- Acton.Deactorizer.deactorize normEnv normalized
          (cpstyled, cpsEnv) <- Acton.CPS.convert deactEnv deacted
          (lifted, liftEnv) <- Acton.LambdaLifter.liftModule cpsEnv cpstyled
          boxed <- Acton.Boxing.doBoxing liftEnv lifted
          (_, _, c) <- Acton.CodeGen.generate liftEnv "src/assets" src True boxed "test-hash"
          filter ("extern const unsigned char" `isPrefixOf`) (lines c) `shouldBe` ["extern const unsigned char " ++ array ++ "[];"]
          length (filter (("actBytesFromCStringLength((const char *)" ++ array ++ ", 1234)") `isInfixOf`) (lines c)) `shouldBe` 2
          c `shouldContain` "actBytesFromCStringLength(\"\", 0)"

        it "gives the SHA-256 of the content of a file" $
          withSystemTempDirectory "acton-embed-hash" $ \dir -> do
            B8.writeFile (dir </> "empty") B8.empty
            B8.writeFile (dir </> "abc") (B8.pack "abc")
            B8.writeFile (dir </> "large") (B8.replicate 3000000 'a')
            Compile.hashOfFile (dir </> "empty") `shouldReturn` "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
            Compile.hashOfFile (dir </> "abc") `shouldReturn` "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
            Compile.hashOfFile (dir </> "large") `shouldReturn` B8.unpack (Base16.encode (SHA256.hash (B8.replicate 3000000 'a')))

        it "takes a regular file below the directory that the path counts from" $
          withSystemTempDirectory "acton-embed-file" $ \dir -> do
            -- A letter outside ASCII where file names are UTF-8.
            utf8 <- (== "UTF-8") . show <$> getFileSystemEncoding
            let nested = "web/a b*/" ++ (if utf8 then "\229" else "a") ++ ".txt"
                names  = fmap Set.fromList . listDirectory
                size   = fmap (bimap fst (toInteger . fileSize)) . Embed.embeddedFileStatus names dir
                -- Whether a reason comes with a stat.
                stat   = fmap (either (isJust . snd) (const False)) . Embed.embeddedFileStatus names dir
            createDirectoryIfMissing True (dir </> "web" </> "a b*")
            B8.writeFile (dir </> "web" </> "index.html") (B8.pack "hello\n")
            B8.writeFile (dir </> nested) (B8.pack "abc")
            B8.writeFile (dir </> "web" </> "empty") B8.empty
            createFileLink "index.html" (dir </> "web" </> "link.html")
            createFileLink "none.html" (dir </> "web" </> "dangling.html")
            createNamedPipe (dir </> "web" </> "pipe") ownerModes
            forM_ [("most", 2147483647), ("over", 2147483648)] $ \(name, bytes) -> do
              B8.writeFile (dir </> "web" </> name) B8.empty
              setFileSize (dir </> "web" </> name) bytes
            Embed.listedPath names dir nested `shouldReturn` Just nested
            Embed.listedPath names dir "web/none.html" `shouldReturn` Nothing
            size "web/index.html" `shouldReturn` Right 6
            size nested `shouldReturn` Right 3
            size "web/empty" `shouldReturn` Right 0
            size "web/link.html" `shouldReturn` Right 6
            size "web/none.html" `shouldReturn` Left ("no file web/none.html in " ++ dir)
            size "web/dangling.html" `shouldReturn` Left ("no file web/dangling.html in " ++ dir)
            size "none/index.html" `shouldReturn` Left ("no file none/index.html in " ++ dir)
            size "web/index.html/x" `shouldReturn` Left ("no file web/index.html/x in " ++ dir)
            let directory path = Left (path ++ " is a directory, and embed takes one file. For the files of a directory use a derived module, "
                                       ++ "for example with the function std.build.derive.embed_files")
            size "web" `shouldReturn` directory "web"
            size "web/a b*" `shouldReturn` directory "web/a b*"
            size "web/pipe" `shouldReturn` Left "web/pipe is not a regular file"
            size "web/most" `shouldReturn` Right 2147483647
            size "web/over" `shouldReturn` Left "web/over has 2147483648 bytes, and embed takes a file of fewer than 2147483648 bytes"
            -- The reason comes with the stat of what the path names.
            forM_ ["web", "web/pipe", "web/over"] $ \path -> stat path `shouldReturn` True
            forM_ ["web/none.html", "web/dangling.html", "web/index.html/x"] $ \path -> stat path `shouldReturn` False
            -- A directory without permissions.  Not every user is stopped by
            -- the mode, so the message is expected only when a listing fails.
            -- The directory gets its permissions back so that it can be removed.
            createDirectoryIfMissing True (dir </> "locked")
            B8.writeFile (dir </> "locked" </> "x.txt") (B8.pack "abc")
            setFileMode (dir </> "locked") nullFileMode
            stopped <- either (\(_ :: E.IOException) -> True) (const False) <$> E.try (listDirectory (dir </> "locked"))
            (when stopped $ size "locked/x.txt" `shouldReturn` Left "locked/x.txt cannot be read: Permission denied")
              `E.finally` setFileMode (dir </> "locked") ownerModes

        it "lists the directories on the way to a path through the given function" $
          withSystemTempDirectory "acton-embed-listing" $ \dir -> do
            createDirectoryIfMissing True (dir </> "web")
            forM_ ["a", "b", "c"] $ \name -> B8.writeFile (dir </> "web" </> name) (B8.pack name)
            listed <- newIORef []
            let names d = modifyIORef' listed (d :) >> (Set.fromList <$> listDirectory d)
            forM_ ["web/a", "web/b", "web/c", "web/none"] $ \path -> Embed.embeddedFileStatus names dir path
            sort <$> readIORef listed `shouldReturn` (replicate 4 dir ++ replicate 4 (dir </> "web"))

        it "names a path and the directories on the way to it as file system events name them" $
          withSystemTempDirectory "acton-embed-events" $ \tmp -> do
            dir <- canonicalizePath tmp
            let root  = dir </> "shop"
                paths = Embed.eventPaths canonicalizePath root
            createDirectoryIfMissing True (root </> "web" </> "js")
            createDirectoryIfMissing True (dir </> "shared")
            B8.writeFile (root </> "web" </> "js" </> "app.js") (B8.pack "let a = 1\n")
            B8.writeFile (dir </> "shared" </> "logo.png") (B8.pack "png")
            createDirectoryLink (dir </> "shared") (root </> "linked")
            createFileLink "app.js" (root </> "web" </> "js" </> "link.js")
            paths "top.txt" `shouldReturn` ([], [root </> "top.txt"])
            paths "web/js/app.js" `shouldReturn` ([root </> "web", root </> "web/js"], [root </> "web/js/app.js"])
            -- A directory that is a link: the link in the project, and the
            -- file in the directory that the link leads to.
            paths "linked/logo.png" `shouldReturn` ([root </> "linked"], [dir </> "shared/logo.png"])
            -- A file that is a link: the link and the file that it leads to.
            paths "web/js/link.js" `shouldReturn` ([root </> "web", root </> "web/js"], [root </> "web/js/link.js", root </> "web/js/app.js"])
            -- A file and directories that do not exist stay as they are written.
            paths "web/js/none.js" `shouldReturn` ([root </> "web", root </> "web/js"], [root </> "web/js/none.js"])
            paths "linked/none/x.txt" `shouldReturn` ([root </> "linked", dir </> "shared/none"], [dir </> "shared/none/x.txt"])

        it "resolves the links of a directory through the given function" $ do
          asked <- newIORef []
          let resolved dir = modifyIORef' asked (dir :) >> return ("/real" ++ dir)
          Embed.eventPaths resolved "/p" "web/js/app.js"
            `shouldReturn` (["/real/p/web", "/real/p/web/js"], ["/real/p/web/js/app.js"])
          reverse <$> readIORef asked `shouldReturn` ["/p", "/p/web", "/p/web/js"]

        it "watches the directories of the paths that exist" $
          withSystemTempDirectory "acton-embed-watch" $ \dir -> do
            createDirectoryIfMissing True (dir </> "shop" </> "web")
            createDirectoryIfMissing True (dir </> "shared")
            B8.writeFile (dir </> "shop" </> "web" </> "index.html") (B8.pack "hello\n")
            let paths = Set.fromList (map (dir </>) [ "shop/web", "shop/web/index.html", "shop/web/none.html", "shop/data", "shop/data/sub"
                                                    , "shop/data/sub/text.txt", "shop/web/index.html/x", "shared/logo.png" ])
            -- Where one watch tells of a whole tree, the watch of shop
            -- stands for the watch of shop/web.
            Embed.watchDirectories paths `shouldReturn`
              Set.fromList (map (dir </>) (["shop", "shared"] ++ [ "shop/web" | not Embed.watchesTrees ]))

        describe "The stat rule" $ do
          let stat mtime    = InterfaceFiles.SourceFileMeta mtime mtime 4 (Just 1) (Just 2)
              recorded      = Compile.Recorded (stat 1000) "recorded" 1001
              look facts r  = Compile.fileFact facts r :: FilePath -> Either (String, Maybe InterfaceFiles.SourceFileMeta) InterfaceFiles.SourceFileMeta -> IO (Either String String)
              changed path  = \(Compile.FileChanged file) -> file == path

          it "lets a record stand for a file with the recorded stat that is older than the record" $ do
            Compile.statRule (Just recorded) (stat 1000) `shouldBe` Just "recorded"
            Compile.statRule (Just recorded) (stat 999) `shouldBe` Nothing
            Compile.statRule (Just recorded { Compile.recordedWritten = 1000 }) (stat 1000) `shouldBe` Nothing
            Compile.statRule Nothing (stat 1000) `shouldBe` Nothing

          it "takes the recorded SHA-256 for a file with the recorded stat and reads nothing" $
            withSystemTempDirectory "acton-file-fact" $ \dir -> do
              -- The content is not the recorded one, and a path with no file
              -- cannot be read at all.
              B8.writeFile (dir </> "replaced") (B8.pack "new\n")
              facts <- Compile.newFileFacts
              look facts (Just recorded) (dir </> "replaced") (Right (stat 1000)) `shouldReturn` Right "recorded"
              look facts (Just recorded) (dir </> "none") (Right (stat 1000)) `shouldReturn` Right "recorded"

          it "reads a file with another stat, and one that is not older than the file that holds the record" $
            withSystemTempDirectory "acton-file-fact" $ \dir -> do
              B8.writeFile (dir </> "abc") (B8.pack "abc")
              let sha = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
              forM_ [ (Nothing, stat 1000)
                    , (Just recorded, stat 999)
                    , (Just recorded, (stat 1000) { InterfaceFiles.sfmCTimeNs = 999 })
                    , (Just recorded, (stat 1000) { InterfaceFiles.sfmSize = 3 })
                    , (Just recorded, (stat 1000) { InterfaceFiles.sfmDevice = Just 3 })
                    , (Just recorded, (stat 1000) { InterfaceFiles.sfmInode = Just 3 })
                    , (Just recorded { Compile.recordedWritten = 1000 }, stat 1000)
                    , (Just recorded { Compile.recordedWritten = 999 }, stat 1000)
                    ] $ \(r, st) -> do
                facts <- Compile.newFileFacts
                look facts r (dir </> "abc") (Right st) `shouldReturn` Right sha

          it "reads a file once in a plan" $
            withSystemTempDirectory "acton-file-fact" $ \dir -> do
              B8.writeFile (dir </> "abc") (B8.pack "abc")
              facts <- Compile.newFileFacts
              first <- look facts Nothing (dir </> "abc") (Right (stat 1000))
              removeFile (dir </> "abc")
              look facts Nothing (dir </> "abc") (Right (stat 1000)) `shouldReturn` first
              look facts (Just recorded) (dir </> "abc") (Right (stat 1000)) `shouldReturn` first
              -- Another plan has seen nothing of the file.
              other <- Compile.newFileFacts
              look other Nothing (dir </> "abc") (Right (stat 1000)) `shouldThrow` (\(_ :: E.IOException) -> True)

          it "reads a file again after a read that failed" $
            withSystemTempDirectory "acton-file-fact" $ \dir -> do
              facts <- Compile.newFileFacts
              look facts Nothing (dir </> "abc") (Right (stat 1000)) `shouldThrow` (\(_ :: E.IOException) -> True)
              B8.writeFile (dir </> "abc") (B8.pack "abc")
              look facts Nothing (dir </> "abc") (Right (stat 1000))
                `shouldReturn` Right "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"

          it "returns the reason where there is no file to read" $ do
            facts <- Compile.newFileFacts
            look facts (Just recorded) "none" (Left ("no file", Nothing)) `shouldReturn` Left "no file"
            look facts Nothing "web" (Left ("a directory", Just (stat 1000))) `shouldReturn` Left "a directory"

          it "stops at a later look of the plan that brings another stat" $
            withSystemTempDirectory "acton-file-fact" $ \dir -> do
              let path = dir </> "abc"
              B8.writeFile path (B8.pack "abc")
              facts <- Compile.newFileFacts
              _ <- look facts Nothing path (Right (stat 1000))
              look facts Nothing path (Right ((stat 1000) { InterfaceFiles.sfmCTimeNs = 999 })) `shouldThrow` changed path
              look facts Nothing path (Right ((stat 1000) { InterfaceFiles.sfmSize = 3 })) `shouldThrow` changed path
              look facts Nothing path (Right (stat 1001)) `shouldThrow` changed path
              look facts (Just recorded { Compile.recordedStat = stat 1001, Compile.recordedWritten = 1002 }) path (Right (stat 1001)) `shouldThrow` changed path
              look facts Nothing path (Left ("no file", Nothing)) `shouldThrow` changed path
              look facts Nothing path (Left ("too large", Just (stat 1001))) `shouldThrow` changed path
              gone <- Compile.newFileFacts
              _ <- look gone Nothing path (Left ("no file", Nothing))
              look gone Nothing path (Right (stat 1000)) `shouldThrow` changed path
              look gone Nothing path (Left ("too large", Just (stat 1000))) `shouldThrow` changed path

          it "takes a reason with the stat of an earlier look and keeps the SHA-256 of that look" $
            withSystemTempDirectory "acton-file-fact" $ \dir -> do
              let path = dir </> "abc"
              B8.writeFile path (B8.pack "abc")
              facts <- Compile.newFileFacts
              sha <- look facts Nothing path (Right (stat 1000))
              removeFile path
              look facts Nothing path (Left ("too large", Just (stat 1000))) `shouldReturn` Left "too large"
              look facts Nothing path (Right (stat 1000)) `shouldReturn` sha
              -- A reason with a stat reads nothing, and the look that
              -- follows it reads the file.
              other <- Compile.newFileFacts
              look other Nothing path (Left ("too large", Just (stat 1000))) `shouldReturn` Left "too large"
              look other Nothing path (Right (stat 1000)) `shouldThrow` (\(_ :: E.IOException) -> True)

          it "writes the row of the embedded files and no other row" $
            withSystemTempDirectory "acton-update-embeds" $ \dir -> do
              let mn        = S.modName ["page"]
                  tyPath    = dir </> "page.tydb"
                  meta      = stat 500
                  file m    = InterfaceFiles.EmbeddedFile "data/value.txt" 4 "aa" (stat m)
                  names     = [nameHash (S.name "value") "s" "p" "i"]
                  nmod      = I.NModule [] [(S.name "value", I.NVar S.tWild)] (Just "docs")
                  tmod      = S.Module mn [] (Just "docs") []
              InterfaceFiles.writeFile tyPath "src" "pub" "impl" (Just meta) [file 1000] [] [] names [] [] ["t"] (Just "docs") nmod tmod
              before <- InterfaceFiles.readFile tyPath
              InterfaceFiles.storedEmbeds before `shouldBe` [file 1000]
              InterfaceFiles.updateEmbeds tyPath [file 2000]
              after <- InterfaceFiles.readFile tyPath
              after `shouldBe` before { InterfaceFiles.storedEmbeds = [file 2000] }
              header <- InterfaceFiles.readHeaderSummary tyPath
              InterfaceFiles.summaryEmbeds header `shouldBe` [file 2000]
              InterfaceFiles.summarySourceMeta header `shouldBe` Just meta
              InterfaceFiles.interfaceModifiedTimeNs tyPath `shouldReturn` InterfaceFiles.summaryModified header
              -- A row of many files needs room that the .tydb does not have.
              let many = [ (file 3000) { InterfaceFiles.embeddedPath = "data/" ++ show n ++ ".txt" } | n <- [1 .. 20000 :: Int] ]
              InterfaceFiles.updateEmbeds tyPath many
              InterfaceFiles.summaryEmbeds <$> InterfaceFiles.readHeaderSummary tyPath `shouldReturn` many

      describe "Completion" $ do
        it "completes inherited transform input attributes" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , "import mini.layers.y_1 as y1"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        i.<CURSOR>"
                ]
          items <- Completion.memberCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          let labels = map Completion.completionLabel items
          forM_ ["interface_name", "vpn_name", "ipv4_address"] $ \label ->
            labels `shouldSatisfy` elem label

        it "completes explicitly typed transform input attributes" $ do
          let env = completionFixtureEnv env0
              inputTypeName = "y1.stratoweave_rfs__rfs__l3vpn_endpoint_entry"
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , "import mini.layers.y_1 as y1"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i: " ++ inputTypeName ++ ", di):"
                , "        i.v<CURSOR>"
                ]
          items <- Completion.memberCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldBe` ["vpn_name"]

        it "completes annotated parameters inside generic functions" $ do
          let env = completionFixtureEnv env0
              inputTypeName = "y1.stratoweave_rfs__rfs__l3vpn_endpoint_entry"
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.y_1 as y1"
                , ""
                , "def helper [T](i: " ++ inputTypeName ++ "):"
                , "    i.v<CURSOR>"
                ]
          items <- Completion.memberCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldBe` ["vpn_name"]

        it "completes local values assigned from typed calls" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o.<CURSOR>"
                ]
          items <- Completion.memberCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldSatisfy` elem "netinfra"

        it "completes local values assigned from nested member calls" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o_router = o.netinfra.router.create(i.name, id=i.id)"
                , "        o_router.<CURSOR>"
                ]
          items <- Completion.memberCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldSatisfy` elem "router_id"

        it "completes local values assigned from member paths" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o_router = o.netinfra.router.create(i.name, id=i.id)"
                , "        bc = o_router.base_config"
                , "        bc.<CURSOR>"
                ]
          items <- Completion.memberCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldSatisfy` elem "asn"
          [ Completion.completionDetail item
            | item <- items
            , Completion.completionLabel item == "asn"
            ] `shouldBe` [Just "int"]

        it "uses inherited parameter types inside generic classes" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint[T](base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        i.<CURSOR>"
                ]
          items <- Completion.memberCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldSatisfy` elem "interface_name"

        it "resolves inherited parameter types in the parent module" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class LocalEndpoint(base.LocalEndpoint):"
                , "    def transform(self, i):"
                , "        a = i.<CURSOR>"
                ]
          items <- Completion.memberCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldSatisfy` elem "local_field"

        it "uses direct imports when transitive interfaces are stale" $ do
          withSystemTempDirectory "acton-completion" $ \dir -> do
            let directMod = S.modName ["direct"]
                staleMod = S.modName ["stale"]
                directTy = dir </> "direct.tydb"
                staleTy = dir </> "stale.tydb"
                inputName = S.name "LocalInput"
                routerName = S.name "Router"
                inputType = S.tCon (S.TC (S.NoQ inputName) [])
                transformType =
                  S.tFun S.fxMut
                    (S.posRow inputType S.posNil)
                    S.kwdNil
                    S.tWild
                transformInfo = I.NSig (S.tSchema [] transformType) S.NoDec Nothing
                inputClass = I.NClass [] [] [(S.name "local_field", I.NVar S.tWild)] S.NoDec Nothing
                routerClass = I.NClass [] [] [(S.name "transform", transformInfo)] S.NoDec Nothing
                directIface = I.NModule []
                  [ (routerName, routerClass)
                  , (inputName, inputClass)
                  ] Nothing
                directModule = S.Module directMod [] Nothing []
                (src, cursor) = cursorSource $ unlines
                  [ "import direct as base"
                  , ""
                  , "class Router(base.Router):"
                  , "    def transform(self, i):"
                  , "        i.<CURSOR>"
                  ]
            createDirectoryIfMissing True dir
            createDirectoryIfMissing True staleTy
            B8.writeFile (staleTy </> "data.mdb") "not a current ty db"
            InterfaceFiles.writeFile
              directTy
              B8.empty
              B8.empty
              B8.empty
              Nothing
              []
              [(staleMod, B8.empty)]
              []
              []
              []
              []
              []
              Nothing
              directIface
              directModule
            items <- Completion.memberCompletions env0 [dir] (S.modName ["rfs"]) "rfs.act" src cursor
            map Completion.completionLabel items `shouldSatisfy` elem "local_field"

        it "shows signatures for nested member calls" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o.netinfra.router.create(\"r1\", <CURSOR>)"
                ]
          sigs <- Completion.callSignatures env [] (S.modName ["rfs"]) "rfs.act" src cursor
          case sigs of
            [sig] -> do
              Completion.callSignatureLabel sig `shouldSatisfy` isPrefixOf "o.netinfra.router.create("
              Completion.callSignatureLabel sig `shouldSatisfy` not . isInfixOf "__builtin__."
              Completion.callSignatureActiveParameter sig `shouldBe` 1
              let params = map Completion.signatureParameterLabel (Completion.callSignatureParameters sig)
              params `shouldSatisfy` any (isPrefixOf "arg1:")
              params `shouldSatisfy` any (isPrefixOf "id:")
              params `shouldSatisfy` all (not . isInfixOf "__builtin__.")
            other ->
              expectationFailure $ "Unexpected signatures: " ++ show other

        it "ignores string parentheses when finding call signatures" $ do
          let env = completionFixtureEnv env0
          forM_ ["\"(\"", "\"x)\""] $ \arg -> do
            let (src, cursor) = cursorSource $ unlines
                  [ "import mini.layers.base_1 as base"
                  , ""
                  , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                  , "    def transform(self, i, di):"
                  , "        o = base.o_root()"
                  , "        o.netinfra.router.create(" ++ arg ++ ", <CURSOR>)"
                  ]
            sigs <- Completion.callSignatures env [] (S.modName ["rfs"]) "rfs.act" src cursor
            case sigs of
              [sig] ->
                Completion.callSignatureActiveParameter sig `shouldBe` 1
              other ->
                expectationFailure $ "Unexpected signatures: " ++ show other

        it "completes keyword arguments for nested member calls" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o.netinfra.router.create(\"r1\", <CURSOR>)"
                ]
          items <- Completion.argumentCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldBe` ["id=", "role=", "mock="]
          map Completion.completionKind items `shouldBe` replicate 3 Completion.CompletionKeyword
          map Completion.completionDetail items `shouldBe` map Just ["int", "str", "bool"]

        it "filters supplied keyword argument completions" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o.netinfra.router.create(\"r1\", id=1, <CURSOR>)"
                ]
          items <- Completion.argumentCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldBe` ["role=", "mock="]

        it "prefixes keyword argument completions" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o.netinfra.router.create(\"r1\", id=1, r<CURSOR>)"
                ]
          items <- Completion.argumentCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldBe` ["role="]

        it "keeps escaped commas inside string arguments" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o.netinfra.router.create(\"r1\", id=1, role=\"a\\\",b\", m<CURSOR>)"
                ]
          items <- Completion.argumentCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          map Completion.completionLabel items `shouldBe` ["mock="]

        it "does not complete keyword names inside argument values" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o.netinfra.router.create(\"r1\", id=<CURSOR>)"
                ]
          items <- Completion.argumentCompletions env [] (S.modName ["rfs"]) "rfs.act" src cursor
          items `shouldBe` []

        it "hovers local values assigned from member paths" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o_router = o.netinfra.router.create(i.name, id=i.id)"
                , "        bc = o_router.base_config"
                , "        bc<CURSOR>.asn = 1"
                ]
          info <- Completion.hoverInfo env [] (S.modName ["rfs"]) "rfs.act" src cursor
          case info of
            Just hover -> do
              Completion.hoverDetail hover `shouldSatisfy` isInfixOf "BaseConfig"
              Completion.hoverDocumentation hover `shouldBe` Just "Base router configuration."
            Nothing ->
              expectationFailure "Expected hover info for bc"

        it "hovers nested member fields" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o_router = o.netinfra.router.create(i.name, id=i.id)"
                , "        bc = o_router.base_config"
                , "        bc.<CURSOR>asn = 1"
                ]
          info <- Completion.hoverInfo env [] (S.modName ["rfs"]) "rfs.act" src cursor
          case info of
            Just hover -> do
              Completion.hoverDetail hover `shouldBe` "bc.asn: int"
              Completion.hoverDocumentation hover `shouldBe` Just "Autonomous system number."
            Nothing ->
              expectationFailure "Expected hover info for bc.asn"

        it "hovers methods resolved through local call results" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource $ unlines
                [ "import mini.layers.base_1 as base"
                , ""
                , "class L3vpnEndpoint(base.L3vpnEndpoint):"
                , "    def transform(self, i, di):"
                , "        o = base.o_root()"
                , "        o.netinfra.router.<CURSOR>create(\"r1\", id=1)"
                ]
          info <- Completion.hoverInfo env [] (S.modName ["rfs"]) "rfs.act" src cursor
          case info of
            Just hover -> do
              Completion.hoverDetail hover `shouldSatisfy` isPrefixOf "o.netinfra.router.create:"
              Completion.hoverDetail hover `shouldSatisfy` isInfixOf "RouterEntry"
              Completion.hoverDetail hover `shouldSatisfy` not . isInfixOf "__builtin__."
              Completion.hoverDocumentation hover `shouldBe` Just "Create a router entry."
            Nothing ->
              expectationFailure "Expected hover info for create"

        it "ignores imported module path hovers" $ do
          let env = completionFixtureEnv env0
              (src, cursor) = cursorSource "import mini.layers.y_1<CURSOR>\n"
          result <- E.try (E.evaluate (Completion.hoverInfoWithEnv env src cursor))
          case result of
            Left (err :: E.SomeException) ->
              expectationFailure $ "Unexpected hover exception: " ++ E.displayException err
            Right info ->
              info `shouldBe` Nothing

      describe "String Interpolation" $ do
        -- Note: In these tests, we use Haskell string literals which require escaping.
        -- The test format is: testParseOutput <Haskell literal> <expected parser output>
        --
        -- Examples of what the Haskell escapes mean in actual Acton code:
        --   Haskell literal: "\"\""           → Acton code: ""
        --   Haskell literal: "\"hello\""      → Acton code: "hello"
        --   Haskell literal: "'world'"        → Acton code: 'world'
        --   Haskell literal: "f\"x = {x}\""   → Acton code: f"x = {x}"
        --   Haskell literal: "\"x = {x}\""    → Acton code: "x = {x}"
        --
        -- Interpolation is a core feature in standard Acton strings.
        -- Both "string {expr}" and f"string {expr}" support interpolation

        -- Basic functionality (simplest to more complex)
        describe "Basic string literals" $ do
          testParseOutput "\"\"" "\"\""
          testParseOutput "\"plain text\"" "\"plain text\""
          testParseOutput "'hello world'" "\"hello world\""  -- single quotes convert to double

        describe "Basic interpolation" $ do
          testParseOutput "\"hello {name}\"" "\"hello %s\" % Show.__str__(name)"  -- default interpolation
          testParseOutput "f\"hello {name}!\"" "\"hello %s!\" % Show.__str__(name)"  -- with f-prefix
          testParseOutput "'Value: {x}'" "\"Value: %s\" % Show.__str__(x)"  -- single quotes work too

        describe "Multiple interpolations" $ do
          testParseOutput "f\"Hello {name}, your score is {score}\"" "\"Hello %s, your score is %s\" % (Show.__str__(name), Show.__str__(score))"
          testParseOutput "\"First: {a}, Second: {b}, Third: {c}\"" "\"First: %s, Second: %s, Third: %s\" % (Show.__str__(a), Show.__str__(b), Show.__str__(c))"

        describe "Expressions in interpolation" $ do
          testParseOutput "\"Sum: {a + b}\"" "\"Sum: %s\" % Show.__str__(a + b)"  -- simple expression
          testParseOutput "f\"Calculation: {a * b // 2}\"" "\"Calculation: %s\" % Show.__str__(a * b // 2)"  -- complex expression
          testParseOutput "f\"Result: {func({a: b})}\"" "\"Result: %s\" % Show.__str__(func({a: b}))"  -- nested braces

        describe "Formatting specifications" $ do
          -- Width
          testParseOutput "f\"{num:5}\"" "\"%5s\" % Show.__str__(num)"
          testParseOutput "f\"{num:10}\"" "\"%10s\" % Show.__str__(num)"

          -- Alignment
          testParseOutput "f\"{name:<9}\"" "\"%-9s\" % Show.__str__(name)"           -- left
          testParseOutput "f\"{name:>10}\"" "\"%10s\" % Show.__str__(name)"         -- right
          testParseOutput "f\"{name:^10}\"" "\"%s\" % Show.__str__(name).center(10)" -- center

          -- Zero padding
          testParseOutput "f\"{num:05}\"" "\"%05d\" % num"
          testParseOutput "f\"{num:010}\"" "\"%010d\" % num"

          -- Floating point precision
          testParseOutput "f\"{pi:.2f}\"" "\"%.2f\" % pi"
          testParseOutput "f\"{pi:.4f}\"" "\"%.4f\" % pi"
          testParseOutput "f\"{pi:.0f}\"" "\"%.0f\" % pi"
          testParseOutput "f\"{pi:10.2f}\"" "\"%10.2f\" % pi"

          -- Combined formatting
          testParseOutput "f\"{a:>10}:{b:^10}:{c:<10}\"" "\"%10s:%s:%-10s\" % (Show.__str__(a), Show.__str__(b).center(10), Show.__str__(c))"
          testParseOutput "f\"{num:+08.2f}\"" "\"%08.2f\" % num"

          -- Spaces in format spec (various positions allowed)
          testParseOutput "f\"{ num : 10 }\"" "\"%10s\" % Show.__str__(num)"  -- spaces everywhere

        describe "String quote variations" $ do
          -- Triple quotes support interpolation by default
          testParseOutput "\"\"\"hello {name}!\"\"\"" "\"hello %s!\" % Show.__str__(name)"  -- triple double quotes
          testParseOutput "'''multi-line\n{value}'''" "\"multi-line\\\\n%s\" % Show.__str__(value)"  -- triple single quotes
          testParseOutput "f\"\"\"Name: {name}\nAge: {age}\"\"\"" "\"Name: %s\\\\nAge: %s\" % (Show.__str__(name), Show.__str__(age))"  -- f-prefix with multi-line
          testParseOutput "\"\"\"Plain text without interpolation\"\"\"" "\"Plain text without interpolation\""  -- no braces = no interpolation

        describe "Triple quotes with 4-5 quotes (ending with quotes)" $ do
          -- Triple double quotes with 4 quotes (string ends with single ")
          testParseOutput "\"\"\"\"foo\"\"\"" "\"\\\"foo\""  -- """"foo""" -> "foo (1 quote in content)
          testParseOutput "\"\"\"\"hello world\"\"\"\"" "\"\\\"hello world\\\"\""  -- """""hello world""""" -> ""hello world"" (2 quotes in content)
          testParseOutput "r\"\"\"\"raw quote\"\"\"" "\"\\\"raw quote\""  -- raw string with 4 quotes
          testParseOutput "r\"\"\"\"\"raw two quotes\"\"\"" "\"\\\"\\\"raw two quotes\""  -- raw string with 5 quotes

          -- Triple single quotes with 4 quotes (string ends with single ')
          testParseOutput "''''bar'''" "\"'bar\""  -- ''''bar''' -> 'bar (1 quote in content)
          testParseOutput "'''''test me'''''" "\"''test me''\""  -- '''''test me''''' -> ''test me'' (2 quotes in content)
          testParseOutput "r''''raw single'''" "\"'raw single\""  -- raw string with 4 quotes
          testParseOutput "r'''''raw two singles'''" "\"''raw two singles\""  -- raw string with 5 quotes

          -- Interpolation with trailing quotes
          testParseOutput "\"\"\"\"value: {x}\"\"\"" "\"\\\"value: %s\" % Show.__str__(x)"  -- interpolation with trailing quote
          testParseOutput "\"\"\"\"\"formatted {y}\"\"\"\"\"" "\"\\\"\\\"formatted %s\\\"\\\"\" % Show.__str__(y)"  -- 2 quotes before and after
          testParseOutput "f''''x = {x}'''" "\"'x = %s\" % Show.__str__(x)"  -- f-string with 4 single quotes
          testParseOutput "f'''''vals: {a}, {b}'''''" "\"''vals: %s, %s''\" % (Show.__str__(a), Show.__str__(b))"  -- f-string with 5 single quotes

        describe "Triple quotes with 6+ quotes (error cases)" $ do
          -- Triple double quotes with 6+ quotes should fail
          testParseError "triple_double_6quotes" "\"\"\"foo\"\"\"\"\"\""  -- 3 opening, 6 closing
          testParseError "triple_double_7quotes" "\"\"\"bar\"\"\"\"\"\"\""  -- 3 opening, 7 closing
          testParseError "triple_double_8quotes" "\"\"\"test\"\"\"\"\"\"\"\""  -- 3 opening, 8 closing
          testParseError "triple_double_10quotes" "\"\"\"content\"\"\"\"\"\"\"\"\"\""  -- 3 opening, 10 closing

          -- Triple single quotes with 6+ quotes should fail
          testParseError "triple_single_6quotes" "'''foo''''''"  -- 3 opening, 6 closing
          testParseError "triple_single_7quotes" "'''bar'''''''"  -- 3 opening, 7 closing
          testParseError "triple_single_8quotes" "'''test''''''''"  -- 3 opening, 8 closing
          testParseError "triple_single_10quotes" "'''content''''''''''"  -- 3 opening, 10 closing

          -- Raw strings with 6+ quotes should fail
          testParseError "raw_triple_double_6quotes" "r\"\"\"raw\"\"\"\"\"\""  -- raw with 6 closing quotes
          testParseError "raw_triple_single_6quotes" "r'''raw''''''"  -- raw with 6 closing quotes

          -- F-strings with 6+ quotes should fail
          testParseError "fstring_triple_double_6quotes" "f\"\"\"x={x}\"\"\"\"\"\""  -- f-string with 6 closing quotes
          testParseError "fstring_triple_single_6quotes" "f'''x={x}''''''"  -- f-string with 6 closing quotes

        describe "Special characters and escaping" $ do
          -- Escaped braces
          testParseOutput "f\"something but {{{substituted}}}\"" "\"something but {%s}\" % Show.__str__(substituted)"
          testParseOutput "\"{{a}}\"" "\"{a}\""  -- Escaped braces should not trigger interpolation
          testParseOutput "\"{{\"" "\"{\""  -- Just escaped opening brace
          testParseOutput "\"}}\"" "\"}\""  -- Just escaped closing brace
          testParseOutput "f\"{{hello}}\"" "\"{hello}\""  -- f-string with escaped braces
          testParseOutput "\"{{hello}} {world}\"" "\"{hello} %s\" % Show.__str__(world)"  -- Mix of escaped and interpolated

          -- Escaped quotes
          testParseOutput "f\"hello \\\"thing\\\"\"" "\"hello \\\"thing\\\"\""
          testParseOutput "f'hello \\'thing\\''" "\"hello 'thing'\""
          testParseOutput "f\"Value: {x} with \\\"quotes\\\"\"" "\"Value: %s with \\\"quotes\\\"\" % Show.__str__(x)"

          -- Unicode
          testParseOutput "f\"Hello, {name}! 你好!\"" "\"Hello, %s! \\20320\\22909!\" % Show.__str__(name)"

        describe "Slice expressions in interpolation" $ do
          -- Basic slice patterns
          testParseOutput "\"slice: {arr[1:3]}\"" "\"slice: %s\" % Show.__str__(arr[1:3])"  -- basic range
          testParseOutput "\"slice: {arr[:5]}\"" "\"slice: %s\" % Show.__str__(arr[:5])"  -- from start
          testParseOutput "\"slice: {arr[2:]}\"" "\"slice: %s\" % Show.__str__(arr[2:])"  -- to end

          -- Step parameter
          testParseOutput "\"step: {arr[1:10:2]}\"" "\"step: %s\" % Show.__str__(arr[1:10:2])"  -- with step
          testParseOutput "\"reverse: {arr[::-1]}\"" "\"reverse: %s\" % Show.__str__(arr[::-1])"  -- negative step

          -- Complex expressions
          testParseOutput "\"complex: {arr[i+1:j*2]}\"" "\"complex: %s\" % Show.__str__(arr[i + 1:j * 2])"  -- expressions in slice
          testParseOutput "\"nested: {matrix[i][j:k]}\"" "\"nested: %s\" % Show.__str__(matrix[i][j:k])"  -- nested indexing

        describe "Nested string interpolation" $ do
          testParseOutput "\"outer {\"inner {x}\"}\"" "\"outer %s\" % Show.__str__(\"inner %s\" % Show.__str__(x))"
          testParseOutput "\"outer {'inner {x}'}\"" "\"outer %s\" % Show.__str__(\"inner %s\" % Show.__str__(x))"
          testParseOutput "'outer {\"inner {x}\"}'" "\"outer %s\" % Show.__str__(\"inner %s\" % Show.__str__(x))"
          testParseOutput "\"level1 {\"level2 {\"level3 {x}\"}\"}\""  "\"level1 %s\" % Show.__str__(\"level2 %s\" % Show.__str__(\"level3 %s\" % Show.__str__(x)))"
          testParseOutput "\"outer {{literal}} {\"inner {x}\"}\"" "\"outer {literal} %s\" % Show.__str__(\"inner %s\" % Show.__str__(x))"

        describe "Escape sequences" $ do
          -- Standard escapes (preserved during parsing)
          testParseOutput "\"\\n\\t\\r\"" "\"\\\\n\\\\t\\\\r\""

          -- Hex escapes (note splitting behavior when followed by hex chars)
          testParseOutput "\"\\x48ello\"" "\"\\\\x48\" \"ello\""  -- splits to prevent C reading too many hex digits
          testParseOutput "\"\\x41BC\"" "\"\\\\x41\" \"BC\""

          -- Unicode escapes
          testParseOutput "\"\\u0041\"" "\"\\\\u0041\""  -- 4-digit unicode
          testParseOutput "\"\\U00000041\"" "\"\\\\U00000041\""  -- 8-digit unicode

          -- Octal escapes
          testParseOutput "\"\\123\"" "\"\\\\123\""  -- 3-digit octal
          testParseOutput "\"\\7\"" "\"\\\\007\""  -- 1-digit octal, padded to 3 digits
          testParseOutput "\"\\0\" \"1\"" "\"\\\\0001\""  -- adjacent literals: 1 stays outside the escape

          -- Mixed with interpolation
          testParseOutput "f\"Hello \\n{name}\\t!\"" "\"Hello \\\\n%s\\\\t!\" % Show.__str__(name)"

      -- ==== OTHER STRING LITERAL TESTS ====
      describe "Other String Literals" $ do

        describe "Raw strings (no interpolation)" $ do
          testParseOutput "r\"hello {world}\"" "\"hello {world}\""
          testParseOutput "r'test {x} value'" "\"test {x} value\""
          testParseOutput "r\"\"\"multi\nline {no} interpolation\"\"\"" "\"multi\\\\nline {no} interpolation\""
          testParseOutput "r\"path\\to\\file\"" "\"path\\\\\\\\to\\\\\\\\file\""
          testParseOutput "r\"regex: \\x[0-9a-f]+\"" "\"regex: \\\\\\\\x[0-9a-f]+\""
          testParseOutput "r\"test \\n \\t \\r\"" "\"test \\\\\\\\n \\\\\\\\t \\\\\\\\r\""

        describe "Bytes literals" $ do
          -- Basic bytes
          testParseOutput "b\"hello\"" " bhello"
          testParseOutput "b\"\"\"multi\nline\"\"\"" " bmulti\\nline"

          -- Bytes with hex escapes (note splitting behavior)
          testParseOutput "b\"\\x48ello\"" " b\\x48  bello"  -- splits hex from following text
          testParseOutput "b\"\\x48\\x65llo\"" " b\\x48\\x65llo"  -- multiple hex escapes

          -- Other escapes in bytes
          testParseOutput "b\"Hello\\nWorld\"" " bHello\\nWorld"

        describe "Raw bytes literals" $ do
          testParseOutput "rb\"hello\"" " bhello"
          testParseOutput "rb'world'" " bworld"
          testParseOutput "rb\"\"\"multi\nline\"\"\"" " bmulti\\nline"

        describe "Legacy percent formatting (not interpolated)" $ do
          testParseOutput "\"hello %s\" % name" "\"hello %s\" % name"
          testParseOutput "\"Value: %d\" % count" "\"Value: %d\" % count"

      -- ==== ERROR HANDLING TESTS ====
      describe "String Parsing Errors" $ do
        describe "Basic string errors" $ do
          testModuleParseError "unclosed_string" "a = \"hello"
          testModuleParseError "unclosed_string_triple" "z = 1\na = \"\"\"hello\nb = 3\ndef foo():\n    pass"
          testModuleParseError "unclosed_raw_string" "a = r\"hello"
          testModuleParseError "unclosed_bytes_string" "a = b\"hello"
          testModuleParseError "unclosed_raw_bytes_string" "a = rb\"hello"
          testModuleParseError "unclosed_raw_string_single" "a = r'hello"
          testModuleParseError "unclosed_bytes_string_single" "a = b'hello"
          testModuleParseError "unclosed_raw_bytes_string_single" "a = rb'hello"

        describe "Triple quote errors (6+ quotes)" $ do
          testModuleParseError "six_double_quotes" "a = \"\"\"\"\"\"test\"\"\"\"\"\""  -- 6 quotes each side
          testModuleParseError "six_single_quotes" "a = ''''''test''''''"  -- 6 quotes each side
          testModuleParseError "seven_double_quotes" "a = \"\"\"\"\"\"\"test\"\"\"\"\"\"\""  -- 7 quotes each side
          testModuleParseError "mixed_six_quotes_double" "a = \"\"\"\"\"\"mixed content with {interpolation}\"\"\"\"\"\""
          testModuleParseError "raw_six_quotes" "a = r\"\"\"\"\"\"raw test\"\"\"\"\"\""

        describe "Basic interpolation errors" $ do
          -- F-string errors
          testParseError "fstring_unclosed_brace" "f\"Unclosed brace: {name"
          testParseError "fstring_empty_expression" "f\"Empty expression {}\""
          testParseError "fstring_missing_expression" "f\"Missing expression {:10}\""
          testParseError "fstring_unbalanced_format" "f\"Unbalanced format {name:}:10}\""

          -- String interpolation errors (without f-prefix)
          testParseError "string_unclosed_brace" "\"Unclosed brace: {name"
          testParseError "tristring_unclosed_brace" "\"\"\"Unclosed brace: {name"
          testParseError "string_empty_expression" "\"Empty expression {}\""
          testParseError "string_missing_expression" "\"Missing expression {:10}\""

        describe "Format specification errors" $ do
          testParseError "fstring_invalid_format" "f\"Invalid format specifier {name:@Z}\""
          testParseError "fstring_invalid_alignment" "f\"{name:@10}\""
          testParseError "string_invalid_format" "\"{name:@Z}\""
          testParseError "fstring_empty_format_specifier" "f\"Empty format spec {x:}\""
          testParseError "fstring_missing_precision_digits_error" "f\"Missing precision digits {value:10.}\""
          testParseError "invalid_after_width" "\"value: {x:10@}\""
          testParseError "invalid_after_align" "\"value: {x:>10@}\""
          testParseError "invalid_after_precision" "\"value: {x:10.2@}\""
          testParseError "invalid_in_type_spec" "\"value: {x:10.2@f}\""

        describe "Nested interpolation errors" $ do
          testParseError "nested_unclosed_outer" "\"outer {\"inner"
          testParseError "nested_unclosed_inner" "\"outer {\"inner {x}\""
          testParseError "nested_empty_inner" "\"outer {\"inner {}\"}\""
          testParseError "nested_invalid_format" "\"outer {\"inner {x:@10}\"}\""
          testParseError "triple_nested_unclosed" "\"level1 {\"level2 {\"level3 {x"
          testParseError "mixed_quotes_unclosed" "\"outer {'inner {x"
          testParseError "escaped_brace_error" "\"outer {{broken {x}\""
          testParseError "nested_empty_format" "\"outer {\"inner {x:}\"}\""
          testParseError "nested_invalid_align" "\"outer {\"inner {x:@5}\"}\""
          testParseError "nested_bad_type_spec" "\"outer {\"inner {x:5@}\"}\""
          testParseError "deep_nesting_error" "\"a {\"b {\"c {\"d {\"e {f:@}\"}\"}\"}\"}\"}\""
          testParseError "alternating_quotes_error" "\"a {'b {\"c {'d {e'}\"}'}\""

        describe "Position-specific errors" $ do
          testParseError "error_at_start" "{x} at start"
          testParseError "error_at_end" "\"at end {x"
          testParseError "error_in_middle" "\"start {x:@} end\""
          testParseError "multiline_unclosed" "\"\"\"Line 1\nLine 2 {x\nLine 3\"\"\""
          testParseError "multiline_nested_error" "\"\"\"First line\n{\"inner\n  {broken}\n\"}\"\"\""
          testParseError "multiline_format_error" "\"\"\"\nValue: {x:@invalid}\nMore text\"\"\""
          testParseError "newline_in_expr" "\"value: {x\n}\""
          testParseError "tab_in_format" "\"value: {x:\t10}\""
          testParseError "unicode_format_error" "\"你好 {name:你}\""

        describe "Slice expression errors" $ do
          testParseError "slice_unclosed_bracket" "\"slice: {arr[1:3\""
          testParseError "slice_invalid_step" "\"slice: {arr[:::\""
          testParseError "slice_missing_bracket" "\"slice: {arr 1:3]}\""
          testParseError "slice_nested_error" "\"outer {arr[inner[}\""
          testParseError "slice_format_error" "\"slice: {arr[1:3]:@10}\""

      describe "Escape Sequence Errors" $ do

        describe "Hex escape errors" $ do
          testParseError "hex_incomplete_one_digit" "\"\\x4\""
          testParseError "hex_incomplete_no_digits" "\"\\x\""
          testParseError "hex_invalid_char" "\"\\xAG\""
          testParseError "hex_incomplete_in_interpolation" "f\"value: {x} and \\x4\""

        describe "Unicode escape errors" $ do
          testParseError "unicode_short_incomplete" "\"\\u123\""
          testParseError "unicode_short_no_digits" "\"\\u\""
          testParseError "unicode_short_invalid_char" "\"\\u123G\""
          testParseError "unicode_short_in_fstring" "f\"Hello \\u123\""
          testParseError "unicode_long_incomplete" "\"\\U1234567\""
          testParseError "unicode_long_no_digits" "\"\\U\""
          testParseError "unicode_long_invalid_char" "\"\\U1234567G\""
          testParseError "unicode_long_in_fstring" "f\"Hello \\U1234567\""
          testParseError "unicode_short_surrogate" "\"\\ud800\""
          testParseError "unicode_long_out_of_range" "\"\\U00110000\""

        describe "Octal escape errors" $ do
          testParseError "octal_out_of_range" "\"\\777\""
          testParseError "octal_invalid_first_digit" "\"\\8\""
          testParseError "octal_invalid_char" "\"\\12G\""
          testParseError "octal_out_of_range_in_fstring" "f\"value: {x} \\777\""

        describe "str literal UTF-8 errors" $ do
          testParseError "str_invalid_utf8_byte" "\"\\xff\""
          testParseError "str_invalid_utf8_truncated" "\"\\xc3\""
          testParseError "str_invalid_utf8_surrogate" "\"\\355\\240\\200\""
          testParseError "str_invalid_utf8_in_fstring" "f\"{x}\\xff\""
          -- Adjacent literals are joined before the check, and bytes
          -- literals hold any bytes
          testParseError "str_utf8_across_literals" "\"\\xc3\" \"\\xa9\""
          testParseError "bytes_not_utf8" "b\"\\xff\""

        describe "Unknown escape sequences" $ do
          testParseError "unknown_escape_p" "\"\\p\""
          testParseError "unknown_escape_z" "\"\\z\""
          testParseError "unknown_escape_in_fstring" "f\"unknown: \\q\""
          testParseError "unknown_escape_with_interpolation" "f\"value: {x} \\k\""

    describe "Documentation Generation" $ do
      testDocGen env0 ["bar", "foo", "final_decls", "star_params", "actor_members", "member_types"]

      it "dedents module and declaration docs and preserves relative example indentation" $ do
        let src = unlines
              [ "\"\"\""
              , "    Title"
              , "    "
              , "    Body"
              , "\"\"\""
              , "def example():"
              , "    \"\"\"Summary"
              , ""
              , "    Example"
              , "        if True:"
              , "            pass"
              , "    \"\"\""
              , "    pass"
              ]
            parse s = P.parseModule (S.modName ["example"]) "<example>" s Nothing
        parsed <- liftIO $ parse src
        S.mdoc parsed `shouldBe` Just "Title\n\nBody"
        [S.ddoc d | S.Decl _ ds <- S.mbody parsed, d <- ds] `shouldBe`
          [Just "Summary\n\nExample\n    if True:\n        pass"]
        (_, headerDoc) <- liftIO $ P.parseModuleHeader "<example>" src
        headerDoc `shouldBe` S.mdoc parsed
        expectChunkedParseMatchesSerial src
        reparsed <- liftIO $ parse (prstr parsed)
        reparsed `shouldBe` parsed
        let nm = I.NModule [] [] (S.mdoc parsed)
        DocP.printAsciiDoc False nm parsed `shouldBe`
          "example - Title\n\nBody\n\nexample()\n  Summary\n\n  Example\n      if True:\n          pass\n"
        DocP.printHtmlDoc nm parsed `shouldContain`
          "<p>Summary</p>\n<p class=\"lines\">Example\n    if True:\n        pass</p>"
        DocP.printMdDoc nm parsed `shouldContain` "Summary\n\nExample\n    if True:\n        pass"

      it "reflows HTML prose without merging paragraphs, list items or code" $ do
        let src = unlines
              [ "\"\"\"Comparisons"
              , ""
              , "Use < for"
              , "strict ordering."
              , ""
              , "For example:"
              , "- The first"
              , "  item"
              , "- The second item"
              , ""
              , "    if a < b:"
              , "        return a"
              , ""
              , "    return b"
              , ""
              , "An example:"
              , "```acton"
              , "a = 1"
              , "b = 2"
              , ""
              , "assert a < b"
              , "```"
              , "\"\"\""
              ]
        parsed <- liftIO $ P.parseModule (S.modName ["example"]) "<example>" src Nothing
        let html = DocP.printHtmlDoc (I.NModule [] [] (S.mdoc parsed)) parsed
        html `shouldContain` "<p>Use &lt; for strict ordering.</p>"
        html `shouldContain` "<p class=\"lines\">For example:\n- The first item\n- The second item</p>"
        html `shouldContain` "<pre>if a &lt; b:\n    return a\n\nreturn b</pre>"
        html `shouldContain` "<p>An example:</p>\n<pre>a = 1\nb = 2\n\nassert a &lt; b</pre>"

      it "links generic uses to the enclosing class or method that introduced them" $ do
        let src = unlines
              [ "class Box[T(Ord)]:"
              , "    value: T"
              , "    def pair[U](self, other: U) -> (T, U):"
              , "        return (self.value, other)"
              , "def identity[T](value: T) -> T:"
              , "    return value"
              ]
        parsed <- liftIO $ P.parseModule (S.modName ["example"]) "<example>" src Nothing
        let html = T.pack (DocP.printHtmlDoc (I.NModule [] [] Nothing) parsed)
        T.count "data-generic=\"T\" data-scope=\"class-Box\"" html `shouldBe` 3
        T.count "data-generic=\"U\" data-scope=\"class-Box.pair\"" html `shouldBe` 3
        T.count "data-generic=\"T\" data-scope=\"def-identity\"" html `shouldBe` 3
        T.count "Requires Ord (&lt; &gt;)" html `shouldBe` 3

      it "selects a theme only when the terminal reports its background and true colour support" $ do
        DocP.terminalStyle (Just "truecolor") (Just "0;15") `shouldBe` DocP.Light
        DocP.terminalStyle (Just "24bit") (Just "15;default;0") `shouldBe` DocP.Dark
        DocP.terminalStyle Nothing (Just "0;15") `shouldBe` DocP.Ansi
        DocP.terminalStyle (Just "truecolor") Nothing `shouldBe` DocP.Ansi

      it "shares the HTML palette and keeps 4.5:1 contrast on light and dark terminals" $ do
        parsed <- liftIO $ P.parseModule (S.modName ["example"]) "<example>"
          "class Box[T](object):\n    value: T\n" Nothing
        let nm = I.NModule [] [] Nothing
            html = T.pack (DocP.printHtmlDoc nm parsed)
            -- WCAG relative luminance in linear sRGB.
            linear n = let x = n / 255 in if x <= 0.04045 then x / 12.92 else ((x + 0.055) / 1.055) ** 2.4
            luminance :: [Double] -> Double
            luminance = sum . zipWith (*) [0.2126, 0.7152, 0.0722] . map linear
            contrast a b = (max a b + 0.05) / (min a b + 0.05)
            solarized = [(DocP.Light, [253, 246, 227]), (DocP.Dark, [0, 43, 54])]
        forM_ solarized $ \(style, bg) -> do
          let output = T.pack (DocP.printTerminalDoc style nm parsed)
              colors = nub [T.takeWhile (/= 'm') s | s <- drop 1 (T.splitOn "\ESC[38;2;" output)]
          length colors `shouldBe` 3
          forM_ colors $ \color -> do
            let channels = T.splitOn ";" color
            html `shouldSatisfy` T.isInfixOf ("rgb(" <> T.intercalate ", " channels <> ")")
            contrast (luminance bg) (luminance (map (read . T.unpack) channels)) `shouldSatisfy` (>= 4.5)

      it "keeps explicit generics and protocol annotations in the presence of inferred types" $ do
        let src = unlines
              [ "def first_or[A](items: Iterable[A], fallback: A) -> A:"
              , "    \"\"\"Find an item."
              , ""
              , "    Return fallback if empty."
              , "    \"\"\""
              , "    for item in items:"
              , "        return item"
              , "    return fallback"
              ]
        parsed <- liftIO $ P.parseModule (S.modName ["example"]) "<example>" src Nothing
        env <- liftIO $ Acton.Env.mkEnv systemTypes env0 parsed
        kinded <- liftIO $ Acton.Kinds.check env parsed
        (nm, _, _, _) <- liftIO $ Acton.Types.reconstruct Nothing Nothing env kinded Nothing
        let signature = "first_or[A](items: Iterable[A], fallback: A) -> A"
        DocP.printAsciiDoc False nm parsed `shouldContain` (signature ++ "\n  Find an item.\n\n  Return fallback if empty.")
        DocP.printMdDoc nm parsed `shouldContain`
          "## `first_or`\\[*A*\\](items: *Iterable*\\[*A*\\], fallback: *A*) → *A*\n\nFind an item.\n\nReturn fallback if empty."
        let html = T.pack (DocP.printHtmlDoc nm parsed)
        T.count "data-generic=\"A\" data-scope=\"def-first_or\"" html `shouldBe` 4

      it "keeps Markdown punctuation in default values separate from signature formatting" $ do
        let src = unlines
              [ "def greet(new_value: str = \"[hello](world) *text* `code` __init__\") -> str:"
              , "    return new_value"
              ]
        parsed <- liftIO $ P.parseModule (S.modName ["example"]) "<example>" src Nothing
        DocP.printMdDoc (I.NModule [] [] Nothing) parsed `shouldContain`
          "## `greet`(new_value: *str* = \"\\[hello\\](world) \\*text\\* \\`code\\` \\_\\_init\\_\\_\") → *str*"

    describe "Pass 2: Kinds" $ do
      testKinds env0 ["deact"]

    describe "Pass 3: Types" $ do
      testTypes env0 ["deact"]
      testTypes env0 ["test_discovery"]
      testTypes env0 ["witness_forward"]
      testTypes env0 ["witness_knot_methods"]

      -- A protocol's fresh Self can be separated from its argument by several
      -- subtype variables. Candidate declaration order must not widen Self.
      forM_ [False, True] $ \childFirst -> do
        let classes = unlines
              [ "protocol Render:"
              , "    render: () -> str"
              , "class Parent:"
              , "    def __init__(self):"
              , "        pass"
              , "class Child(Parent):"
              , "    pass"
              , "class Grandchild(Child):"
              , "    pass"
              , "extension value(Render):"
              , "    def render(self) -> str:"
              , "        return \"value\""
              ]
            extension name = unlines
              [ "extension " ++ name ++ "(Render):"
              , "    def render(self) -> str:"
              , "        return \"" ++ name ++ "\""
              ]
            extensions = concatMap extension
              (if childFirst then ["Child", "Parent"] else ["Parent", "Child"])
            order = if childFirst then "child first" else "parent first"
        forM_
          [ ("constructor", "def target() -> str:\n    return Render.render(Child())\n", "Child")
          , ("local binding", "def target() -> str:\n    x = Child()\n    return Render.render(x)\n", "Child")
          , ("inherited extension", "def target() -> str:\n    return Render.render(Grandchild())\n", "Child")
          , ("parent view", "def target(x: Parent) -> str:\n    return Render.render(x)\n", "Parent")
          ] $ \(label, body, expected) ->
            it ("selects the most specific protocol receiver for " ++ label ++ " (" ++ order ++ ")") $ do
              typed <- typecheckSource env0 "protocol_specificity" (classes ++ extensions ++ body)
              let code = Pretty.print typed
              code `shouldSatisfy` isInfixOf ("= RenderD_" ++ expected ++ "()")
              forM_ (filter (/= expected) ["value", "Parent", "Child"]) $ \other ->
                code `shouldSatisfy` (not . isInfixOf ("= RenderD_" ++ other ++ "()"))
        forM_ ["A(Render)", "A(Parent, Render)"] $ \bound ->
          it ("preserves supplied protocol evidence for " ++ bound ++ " (" ++ order ++ ")") $ do
            let body = "def target[" ++ bound ++ "](x: A) -> str:\n    return Render.render(x)\n"
            typed <- typecheckSource env0 "protocol_generic_specificity" (classes ++ extensions ++ body)
            Pretty.print typed `shouldSatisfy` isInfixOf "return W_RenderD_A.render(x)"
            Pretty.print typed `shouldSatisfy` (not . isInfixOf "= RenderD_")

      forM_ [False, True] $ \childFirst ->
        it ("selects the child extension for generic class constructors (" ++
            (if childFirst then "child first" else "parent first") ++ ")") $ do
          src <- T.pack <$> (liftIO $ readFile "../../test/regression_auto/protocol_generic_specificity.act")
          let (prefix, rest) = T.breakOn "extension point[" src
              (parent, rest') = T.breakOn "extension point3[" rest
              (child, suffix) = T.breakOn "actor main" rest'
              reordered = prefix <> child <> parent <> suffix
          typed <- typecheckSource env0 "protocol_generic_specificity"
            (T.unpack $ if childFirst then reordered else src)
          Pretty.print typed `shouldSatisfy` isInfixOf "= RenderD_point3@[__builtin__.int]("

      it "discovers functions with each testing context" $ do
        let src = unlines
              [ "import testing"
              , "def _test_sync(t: testing.SyncT):"
              , "    pass"
              , "def _test_async(t: testing.AsyncT):"
              , "    t.success()"
              , "def _test_env(t: testing.EnvT):"
              , "    t.success()"
              ]
            moduleName = S.modName ["context_test_discovery"]
        parsed <- liftIO $ P.parseModule moduleName "<context_test_discovery>" src Nothing
        env <- liftIO $ Acton.Env.mkEnv systemTypes env0 parsed
        kchecked <- liftIO $ Acton.Kinds.check env parsed
        (_, _, _, discovered) <- liftIO $ Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
        sort discovered `shouldBe` ["_test_async", "_test_env", "_test_sync"]

      testShowBoolInheritance env0

      testAttributesInitialization env0

      it "keeps generated names stable within unchanged defs" $ do
        let fooSource = unlines
              [ "def foo(xs: list[int], y: int):"
              , "    [xs][0][0] += y"
              ]
            warmSource = unlines
              [ "def warm(a):"
              , "    return (a + 1) * 2"
              , ""
              ]
        namesA <- typedDefGeneratedNames env0 "stable_names_a" fooSource "foo"
        namesB <- typedDefGeneratedNames env0 "stable_names_b" (warmSource ++ fooSource) "foo"
        namesA `shouldSatisfy` any ("W_foo_" `isPrefixOf`)
        namesA `shouldSatisfy` any ("V_foo_" `isPrefixOf`)
        namesA `shouldBe` namesB

      it "accepts docstrings and extension decls at top level" $ do
        let src = unlines
              [ "\"\"\"Module docstring\"\"\""
              , ""
              , "protocol Proto:"
              , "    f: () -> int"
              , ""
              , "class Cls:"
              , "    pass"
              , ""
              , "extension Cls(Proto):"
              , "    def f(self) -> int:"
              , "        return 0"
              ]
        tchecked <- typecheckSource env0 "tlname_doc_ext" src
        tchecked `shouldSatisfy` const True

      it "continues after a non-total top-level statement has been checked" $ do
        let src = unlines
              [ "value = 41"
              , ""
              , "def later() -> int:"
              , "    return value + 1"
              ]
        tchecked <- typecheckSource env0 "top_non_total_then_total" src
        tchecked `shouldSatisfy` const True

      it "reports inferred signatures for non-total top-level statements" $ do
        sigsRef <- liftIO $ newIORef []
        let src = "value = 41\n"
            moduleName = S.modName ["top_non_total_sig"]
            actFile = "<top_non_total_sig>"
            onInferred names sig = modifyIORef' sigsRef ((names, sig) :)
        parsed <- liftIO $ P.parseModule moduleName actFile src Nothing
        env <- liftIO $ Acton.Env.mkEnv systemTypes env0 parsed
        kchecked <- liftIO $ Acton.Kinds.check env parsed
        _ <- liftIO $ Acton.Types.reconstruct Nothing (Just onInferred) env kchecked Nothing
        sigs <- liftIO $ reverse <$> readIORef sigsRef
        sigs `shouldSatisfy` any (\(names, sig) -> names == ["value"] && "value : int" `isInfixOf` sig)

      it "collects errors from independent total top-level statements" $ do
        let src = unlines
              [ "proc def first() -> int:"
              , "    return \"one\""
              , ""
              , "value = 1"
              , ""
              , "proc def second() -> int:"
              , "    return \"two\""
              ]
        result <- E.try (do
          tchecked <- typecheckSource env0 "top_total_errors" src
          E.evaluate (length (show tchecked))
          return ()) :: IO (Either Acton.Types.TypeErrors ())
        case result of
          Left (Acton.Types.TypeErrors errs) -> length errs `shouldBe` 2
          Right _ -> expectationFailure "Expected multiple type errors but type checking succeeded"

    describe "Import Semantics" $ do
      it "selected imports only look up requested names" $ do
        lookedUp <- newIORef []
        let wanted = S.name "wanted"
            unused = S.name "unused"
            m = S.modName ["lazy_import"]
            mi = Acton.Env.ModuleInfo {
                    Acton.Env.moduleName = m,
                    Acton.Env.moduleImports = [],
                    Acton.Env.moduleDoc = Nothing,
                    Acton.Env.moduleLookupName = \n -> System.IO.Unsafe.unsafePerformIO $ do
                      modifyIORef' lookedUp (++ [S.nstr n])
                      if n == wanted
                        then return (Just (I.NVar S.tWild))
                        else error ("unexpected import lookup: " ++ S.nstr n),
                    Acton.Env.modulePublicNames = [unused, wanted],
                    Acton.Env.moduleConstructors = [],
                    Acton.Env.moduleActors = [],
                    Acton.Env.moduleConAttr = const [],
                    Acton.Env.moduleProtoAttr = const [],
                    Acton.Env.moduleDescendants = const [],
                    Acton.Env.moduleProtoDescendants = const [],
                    Acton.Env.moduleWitnessesByProto = const [],
                    Acton.Env.moduleWitnessesByType = const [],
                    Acton.Env.moduleEscapeSummary = const Nothing
                  }
            env = Acton.Env.importSome [S.ImportItem wanted Nothing] m mi env0

        case Acton.Env.lookupName wanted env of
          Just (I.NAlias qn) -> qn `shouldBe` S.GName m wanted
          other -> expectationFailure $ "Expected selected import alias, got " ++ show other
        readIORef lookedUp `shouldReturn` ["wanted"]

      it "qualifies selected imports with the module's canonical identity" $ do
        let imported = S.modName ["dep"]
            canonical = S.modName ["dep", "lib"]
            wanted = S.name "wanted"
            mi = Acton.Env.mkModuleInfo canonical [] [(wanted, I.NVar S.tWild)] Nothing
            env = Acton.Env.importSome [S.ImportItem wanted Nothing] imported mi env0

        case Acton.Env.lookupName wanted env of
          Just (I.NAlias qn) -> qn `shouldBe` S.GName canonical wanted
          other -> expectationFailure $ "Expected canonical selected import alias, got " ++ show other

      it "unaliases qualified names with the module's canonical identity" $ do
        let imported = S.modName ["dep"]
            canonical = S.modName ["dep", "lib"]
            wanted = S.name "wanted"
            mi = Acton.Env.mkModuleInfo canonical [] [(wanted, I.NVar S.tWild)] Nothing
            env = Acton.Env.addQualifier imported mi Nothing (Acton.Env.addImport imported (Acton.Env.addModuleInfo imported mi env0))

        (Acton.Env.unalias env imported :: S.ModName) `shouldBe` canonical
        Acton.Env.unalias env (S.QName imported wanted) `shouldBe` S.GName canonical wanted

      it "does not expand module aliases as prefixes" $ do
        let alias = S.modName ["c"]
            canonical = S.modName ["a", "b"]
            c = S.name "c"
            d = S.name "d"
            x = S.name "X"
            mi = Acton.Env.mkModuleInfo canonical [] [(d, I.NVar S.tWild), (x, I.NVar S.tWild)] Nothing
            env = Acton.Env.addQualifier canonical mi (Just alias) env0
            expr = S.Dot NoLoc (S.Dot NoLoc (S.Var NoLoc (S.NoQ c)) d) x
            parsed = S.Module (S.modName ["alias_prefix"]) [] Nothing [S.Expr NoLoc expr]
        checked <- liftIO $ Acton.Kinds.check env parsed
        S.mbody checked `shouldBe`
          [S.Expr NoLoc (S.Dot NoLoc (S.Var NoLoc (S.QName alias d)) x)]

      it "accepts nested module aliases" $ do
        let alias = S.modName ["c","b"]
            canonical = S.modName ["a", "b"]
            c = S.name "c"
            b = S.name "b"
            x = S.name "X"
            mi = Acton.Env.mkModuleInfo canonical [] [(x, I.NVar S.tWild)] Nothing
            env = Acton.Env.addQualifier canonical mi (Just alias) env0
            expr = S.Dot NoLoc (S.Dot NoLoc (S.Var NoLoc (S.NoQ c)) b) x
            parsed = S.Module (S.modName ["alias_nested"]) [] Nothing [S.Expr NoLoc expr]
        checked <- liftIO $ Acton.Kinds.check env parsed
        S.mbody checked `shouldBe`
          [S.Expr NoLoc (S.Var NoLoc (S.QName alias x))]

      it "lets local bindings shadow module aliases in dotted expressions" $ do
        let alias = S.modName ["c"]
            canonical = S.modName ["a", "b"]
            c = S.name "c"
            x = S.name "X"
            mi = Acton.Env.mkModuleInfo canonical [] [(x, I.NVar S.tWild)] Nothing
            env =
              Acton.Env.addActiveNames [(c, I.NVar S.tWild)] $
              Acton.Env.addQualifier canonical mi (Just alias) env0
            expr = S.Dot NoLoc (S.Var NoLoc (S.NoQ c)) x
            parsed = S.Module (S.modName ["alias_shadow"]) [] Nothing [S.Expr NoLoc expr]
        checked <- liftIO $ Acton.Kinds.check env parsed
        S.mbody checked `shouldBe` [S.Expr NoLoc expr]

      it "rejects selected imports of private names" $ do
        (envA, parsedA) <- parseAct env0 "import_private_a"
        kcheckedA <- liftIO $ Acton.Kinds.check envA parsedA
        (nmodA, _, _, _) <- liftIO $ Acton.Types.reconstruct Nothing Nothing envA kcheckedA Nothing
        let I.NModule impsA tenvA mdocA = nmodA
            env1 = Acton.Env.addMod (S.modname parsedA) impsA tenvA mdocA env0

        result <- liftIO $ (E.try (do
          (envB, _) <- parseAct env1 "import_private_selected"
          _ <- E.evaluate (Acton.Env.lookupName (S.name "__foo") envB)
          pure ()
          ) :: IO (Either CompilationError ()))

        case result of
          Left NoItem{} -> pure ()
          Left err -> expectationFailure $ "Expected NoItem error, got " ++ show err
          Right _ -> expectationFailure "Expected selected private import to fail"

      it "omits private names from the public interface" $ do
        (envA, parsedA) <- parseAct env0 "import_private_a"
        kcheckedA <- liftIO $ Acton.Kinds.check envA parsedA
        (nmodA, _, _, _) <- liftIO $ Acton.Types.reconstruct Nothing Nothing envA kcheckedA Nothing
        let I.NModule impsA tenvA mdocA = nmodA
            env1 = Acton.Env.addMod (S.modname parsedA) impsA tenvA mdocA env0

        (envB, _) <- parseAct env1 "import_private"
        case Acton.Env.lookupName (S.name "__foo") envB of
          Nothing -> pure ()
          Just _ -> expectationFailure "from import * should skip __foo"

        case Acton.Env.lookupName (S.name "public_value") envB of
          Just (I.NAlias _) -> pure ()
          _ -> expectationFailure "from import * should include public_value"

      it "blocks qualified access to private names" $ do
        (envA, parsedA) <- parseAct env0 "import_private_a"
        kcheckedA <- liftIO $ Acton.Kinds.check envA parsedA
        (nmodA, _, _, _) <- liftIO $ Acton.Types.reconstruct Nothing Nothing envA kcheckedA Nothing
        let I.NModule impsA tenvA mdocA = nmodA
            publicTEnvA = Acton.Env.publicTEnv tenvA
            env1 = Acton.Env.addMod (S.modname parsedA) impsA publicTEnvA mdocA env0

        (envB, parsedB) <- parseAct env1 "import_private_qualified"
        kcheckedB <- liftIO $ Acton.Kinds.check envB parsedB
        result <- liftIO $ (E.try (do
          (_, tcheckedB, _, _) <- Acton.Types.reconstruct Nothing Nothing envB kcheckedB Nothing
          _ <- E.evaluate (rnf tcheckedB)
          pure ()
          ) :: IO (Either CompilationError ()))

        case result of
          Left NoItem{} -> pure ()
          Left err -> expectationFailure $ "Expected NoItem error, got " ++ show err
          Right _ -> expectationFailure "Expected type check failure for private name access"

    describe "Constructor cycle-safety analysis" $ do
      let analyze src = liftIO $ Init.analyzeModule <$> P.parseModuleSerial (S.modName ["cycles"]) "cycles.act" (unlines src) Nothing
          usage report path param = listToMaybe
            [ safe | (q,ps) <- M.toList (Init.parameterSafety report), [S.nstr (S.noq q)] == path
                   , (n,safe) <- ps, S.nstr n == param ]
          selfSafe report path = listToMaybe
            [safe | (q,safe) <- M.toList (Init.selfSafety report), [S.nstr (S.noq q)] == path]
          expect report path param answer = usage report path param `shouldBe` Just answer
          box = [ "class Box:", "    def __init__(self, p):", "        self.saved = p" ]
      it "uses graph module identities for dump requests in special projects" $
        withSystemTempDirectory "initialization-module-name" $ \dir ->
          forM_ ["base", "acton_scratch", "ordinary"] $ \projectName -> do
            let root = dir </> projectName
                source = root </> "src" </> "__builtin__.act"
            createDirectoryIfMissing True (root </> "src")
            let prefix = Fingerprint.fingerprintPrefixForName projectName
                fp = Fingerprint.formatFingerprint ((fromIntegral prefix `shiftL` 32) .|. 0x1)
            writeFile (root </> "Build.act") ("name = \"" ++ projectName ++ "\"\nfingerprint = " ++ fp ++ "\n")
            writeFile source ""
            let opts = C.defaultCompileOptions { C.syspath = dir, C.initialization_analysis = True }
            (paths, requested) <- Project.findPaths source opts
            graphName <- Project.moduleNameFromFile (Project.srcDir paths) projectName source
            requested `shouldBe` graphName
      it "accepts unused parameters and references used only in methods" $ do
        report <- analyze
          [ "actor Child(parent, unused):", "    def get():", "        return parent.result" ]
        expect report ["Child"] "parent" True
        expect report ["Child"] "unused" True
      it "propagates unsafe uses backwards through actor aliases" $ do
        report <- analyze
          [ "actor Safe(p):", "    a = p", "    b = a"
          , "actor Unsafe(p):", "    a = p", "    b = a", "    value = b.item" ]
        expect report ["Safe"] "p" True
        expect report ["Unsafe"] "p" False
      it "equates bare actor fields with explicit self selections" $ do
        report <- analyze
          [ "actor Child(p):", "    saved = p", "    value = self.saved.item" ]
        expect report ["Child"] "p" False
      it "distinguishes class parameter names from their stored fields" $ do
        report <- analyze $ box ++
          [ "class Bad:", "    def __init__(self, saved):", "        self.saved = saved", "        value = self.saved.item" ]
        expect report ["Box"] "p" True
        expect report ["Bad"] "saved" False
      it "forwards positional and reordered keyword arguments" $ do
        report <- analyze
          [ "actor Child(parent, number=0):", "    saved = parent", "    n = number + 1"
          , "actor Forward(p):", "    child = Child(number=0, parent=p)"
          , "actor Bad(p):", "    child = Child(parent=None, number=p)" ]
        expect report ["Forward"] "p" True
        expect report ["Bad"] "p" False
      it "allows mutually recursive constructor contracts with no unsafe use" $ do
        report <- analyze
          [ "actor Alpha(p):", "    b = Beta(p)"
          , "actor Beta(p):", "    a = Alpha(p)"
          , "actor Root(probe):", "    child = Alpha(self)" ]
        expect report ["Alpha"] "p" True
        expect report ["Beta"] "p" True
        selfSafe report ["Root"] `shouldBe` Just True
      it "propagates a bad use through a recursive constructor group" $ do
        report <- analyze
          [ "actor Alpha(p):", "    b = Beta(p)"
          , "actor Beta(p):", "    a = Alpha(p)", "    value = p.item"
          , "actor Root(probe):", "    child = Alpha(self)" ]
        expect report ["Alpha"] "p" False
        expect report ["Beta"] "p" False
        selfSafe report ["Root"] `shouldBe` Just False
        finished <- liftIO $ timeout 2000000 $ E.evaluate $ length (show report)
        finished `shouldSatisfy` (/= Nothing)
      it "supports callback forwarding through class fields into actors" $ do
        report <- analyze
          [ "actor Driver(cb):", "    def run():", "        cb()"
          , "class Adapter:", "    def __init__(self, cb):", "        self.callback = cb"
          , "        self.driver = Driver(self.callback)"
          , "actor Parent(probe):", "    def done():", "        pass", "    adapter = Adapter(done)" ]
        expect report ["Driver"] "cb" True
        expect report ["Adapter"] "cb" True
        selfSafe report ["Parent"] `shouldBe` Just True
      it "distinguishes constructor parameters from class methods with the same name" $ do
        report <- analyze
          [ "class Box:", "    def __init__(self, cb, loop):"
          , "        self.callback = cb", "        if loop is not None:", "            self.saved = loop"
          , "    def loop(self):", "        pass"
          , "actor Parent(probe):", "    def done():", "        pass", "    box = Box(done, None)" ]
        expect report ["Box"] "cb" True
        expect report ["Box"] "loop" False
        selfSafe report ["Parent"] `shouldBe` Just True
      it "treats ordinary functions as opaque even when their body is available" $ do
        report <- analyze
          [ "def identity(x):", "    return x"
          , "actor Child(p):", "    saved = identity(p)"
          , "actor Parent(probe):", "    child = Child(self)" ]
        expect report ["Child"] "p" False
        selfSafe report ["Parent"] `shouldBe` Just False
      it "propagates parameter unsafety through constructor arguments" $ do
        report <- analyze
          [ "actor Child(env):", "    cap = env.cap"
          , "actor Parent(env):", "    child = Child(env)" ]
        expect report ["Child"] "env" False
        expect report ["Parent"] "env" False
      it "rejects initialization-time calls to own methods that hide parameter uses" $ do
        report <- analyze
          [ "actor Child(p):", "    def initial():", "        return p.item", "    value = initial()" ]
        expect report ["Child"] "p" False
      it "defers startup bodies but treats ordinary calls eagerly" $ do
        report <- analyze
          [ "actor Good(p):", "    action def __startup__():", "        print(p.item)"
          , "actor Bad(p):", "    action def __startup__():", "        print(p.item)", "    dispatch = __startup__()", "    saved = p" ]
        expect report ["Good"] "p" True
        expect report ["Bad"] "p" False
      it "retains self provenance through bound callback aliases and lambdas" $ do
        report <- analyze
          [ "actor Child(cb):", "    def run():", "        cb()"
          , "actor Good(probe):", "    def done():", "        pass", "    cb = done", "    child = Child(cb)"
          , "actor Lambda(probe):", "    def done():", "        pass", "    child = Child(lambda: self.done())"
          , "actor Bad(probe):", "    def done():", "        pass", "    cb = done", "    result = cb()" ]
        selfSafe report ["Good"] `shouldBe` Just True
        selfSafe report ["Lambda"] `shouldBe` Just True
        selfSafe report ["Bad"] `shouldBe` Just False
      it "recognizes implicit self captures in actor lambdas" $ do
        report <- analyze
          [ "actor Toucher(cb):", "    result = cb()"
          , "actor Parent(p):", "    child = Toucher(lambda: p.item)" ]
        expect report ["Parent"] "p" False
      it "retains provenance through constructor results and self aliases" $ do
        report <- analyze $ box ++
          [ "actor Good(probe):", "    me = self", "    child = Box(me)"
          , "actor Bad(probe):", "    child = Box(self)", "    value = child.saved.result" ]
        selfSafe report ["Good"] `shouldBe` Just True
        selfSafe report ["Bad"] `shouldBe` Just False
      it "propagates constructor result use into conditional parameter contracts" $ do
        report <- analyze $ box ++
          [ "actor Wrapper(p):", "    box = Box(p)", "    value = box.saved.item"
          , "actor Parent(probe):", "    wrapped = Wrapper(self)" ]
        expect report ["Wrapper"] "p" False
        selfSafe report ["Parent"] `shouldBe` Just False
      it "handles nonobserving tuple storage but rejects inspection" $ do
        report <- analyze
          [ "actor Child(p):", "    saved = p"
          , "actor Good(probe):", "    child = Child((self,))"
          , "actor Inspect(p):", "    x = p.0"
          , "actor Bad(probe):", "    child = Inspect((self,))" ]
        selfSafe report ["Good"] `shouldBe` Just True
        selfSafe report ["Bad"] `shouldBe` Just False
      it "does not borrow constructor contracts for shadowed callable parameters" $ do
        report <- analyze $ box ++
          [ "actor Parent(Box):", "    child = Box(self)" ]
        expect report ["Parent"] "Box" False
      it "rejects unmatched expanded arguments and existing-object publication" $ do
        report <- analyze $ box ++
          [ "actor Spread(probe):", "    args = (self,)", "    child = Box(*args)"
          , "actor KwSpread(probe):", "    child = Box(p=None, **probe)"
          , "class Publish:", "    def __init__(self, dst):", "        dst.saved = self" ]
        selfSafe report ["Spread"] `shouldBe` Just False
        expect report ["KwSpread"] "probe" False
        expect report ["Publish"] "dst" False
      it "does not certify opaque native or inherited initializers" $ do
        report <- analyze
          [ "class Native:", "    def __init__(self, p):", "        NotImplemented"
          , "class Inherited(Native):", "    pass"
          , "actor Parent(probe):", "    child = Inherited(self)" ]
        expect report ["Native"] "p" False
        selfSafe report ["Parent"] `shouldBe` Just False
      it "leaves native actor bodies opaque and their parameter contracts conservative" $ do
        report <- analyze
          [ "actor Native(p):", "    NotImplemented"
          , "actor Parent(probe):", "    child = Native(self)" ]
        expect report ["Native"] "p" False
        selfSafe report ["Native"] `shouldBe` Nothing
        selfSafe report ["Parent"] `shouldBe` Just False
      it "uses imported constructor contracts" $ do
        provider <- liftIO $ P.parseModuleSerial (S.modName ["provider"]) "provider.act" (unlines box) Nothing
        consumer <- liftIO $ P.parseModuleSerial (S.modName ["consumer"]) "consumer.act"
          "from provider import Box\nactor Parent(probe):\n    child = Box(self)\n" Nothing
        let resolve (S.NoQ n) | S.nstr n == "Box" = S.QName (S.modName ["provider"]) n
            resolve q = q
            report = Init.analyzeModules [(provider,id),(consumer,resolve)]
        selfSafe report ["Parent"] `shouldBe` Just True
      it "does not resolve arbitrary member calls as module-qualified constructors" $ do
        ast <- liftIO $ P.parseModuleSerial (S.modName ["cycles"]) "cycles.act"
          "actor Child(p):\n    saved = witness.method(p)\n" Nothing
        let resolve S.QName{} = error "member access was incorrectly treated as a module name"
            resolve q = q
            report = Init.analyzeModules [(ast,resolve)]
        expect report ["Child"] "p" False
      it "matches source module aliases for imported constructor calls" $ do
        provider <- liftIO $ P.parseModuleSerial (S.modName ["provider"]) "provider.act" (unlines box) Nothing
        consumer <- liftIO $ P.parseModuleSerial (S.modName ["consumer"]) "consumer.act"
          "import provider as dep\nactor Parent(probe):\n    child = dep.Box(self)\n" Nothing
        let resolve (S.QName m n) | S.modPath m == ["dep"] = S.QName (S.modName ["provider"]) n
            resolve q = q
            report = Init.analyzeModules [(provider,id),(consumer,resolve)]
        selfSafe report ["Parent"] `shouldBe` Just True
      it "analyzes reconstructed class and actor syntax including wrapped callbacks" $ do
        typed <- typecheckSource env0 "cycle_typed" $ unlines
          [ "actor Child(cb: action() -> None):", "    def run():", "        cb()"
          , "actor Parent(probe):", "    def done():", "        pass", "    child = Child(done)" ]
        selfSafe (Init.analyzeModule typed) ["Parent"] `shouldBe` Just True
      it "analyzes typed class storage of a partially initialized actor" $ do
        typed <- typecheckSource env0 "cycle_typed_class" $ unlines
          [ "class Box(object):", "    parent: Parent"
          , "    def __init__(self, parent: Parent):", "        self.parent = parent"
          , "actor Parent(probe):", "    box = Box(self)" ]
        let report = Init.analyzeModule typed
        expect report ["Box"] "parent" True
        selfSafe report ["Parent"] `shouldBe` Just True
      it "matches reconstructed generic class constructors with protocol witnesses" $ do
        typed <- typecheckSource env0 "cycle_typed_generic" $ unlines
          [ "class Box[T(Hashable)](object):", "    key: T", "    parent: Parent"
          , "    def __init__(self, key: T, parent: Parent):", "        self.key = key", "        self.parent = parent"
          , "actor Parent(probe):", "    box = Box(\"key\", self)" ]
        let report = Init.analyzeModule typed
        expect report ["Box"] "parent" True
        selfSafe report ["Parent"] `shouldBe` Just True
      it "keeps parent and child parameter contracts independent" $ do
        report <- analyze
          [ "actor Base(p):", "    saved = p"
          , "actor Alias(p) < Base(p):", "    copied = saved"
          , "actor Inspect(p) < Base(p):", "    value = saved.item" ]
        expect report ["Base"] "p" True
        expect report ["Alias"] "p" True
        expect report ["Inspect"] "p" False
      it "follows inherited self aliases without invalidating the parent" $ do
        report <- analyze $ box ++
          [ "actor Base():", "    me = self"
          , "actor Good() < Base():", "    alias = me", "    holder = Box(alias)"
          , "actor Bad() < Good():", "    value = alias.item" ]
        selfSafe report ["Base"] `shouldBe` Just True
        selfSafe report ["Good"] `shouldBe` Just True
        selfSafe report ["Bad"] `shouldBe` Just False
      it "does not expose parent constructor parameter bindings in children" $ do
        report <- analyze $ box ++
          [ "actor Base(Box):", "    def get(): return Box"
          , "actor Child() < Base(None):", "    holder = Box(self)" ]
        expect report ["Base"] "Box" True
        selfSafe report ["Child"] `shouldBe` Just True
      it "lets constructor parameters shadow inherited aliases of self" $ do
        report <- analyze
          [ "actor Base():", "    value = self"
          , "actor Child(value) < Base():", "    computed = value + 1" ]
        selfSafe report ["Base"] `shouldBe` Just True
        selfSafe report ["Child"] `shouldBe` Just True
        expect report ["Child"] "value" False
      it "lets callable constructor parameters shadow inherited methods" $ do
        report <- analyze
          [ "actor Base():", "    pure def read(): return 1"
          , "actor Child(read) < Base():", "    value = read()" ]
        selfSafe report ["Child"] `shouldBe` Just True
        expect report ["Child"] "read" False
      it "recognizes initialized fields from destructuring assignments" $ do
        report <- analyze ["actor Child():", "    x, y = (1, 2)", "    copied = self.x"]
        selfSafe report ["Child"] `shouldBe` Just True
      it "tracks implicit self in inherited and ancestor-qualified callbacks" $ do
        report <- analyze $ box ++
          [ "actor Base():", "    pure def read(): return 1"
          , "actor Good() < Base():", "    holder = Box(read)"
          , "actor Qualified() < Base():", "    holder = Box(Base.read)"
          , "actor Bad() < Base():", "    value = read()"
          , "actor BadQualified() < Base():", "    value = Base.read()" ]
        forM_ ["Base","Good","Qualified"] $ \n -> selfSafe report [n] `shouldBe` Just True
        forM_ ["Bad","BadQualified"] $ \n -> selfSafe report [n] `shouldBe` Just False
      it "includes abstract method signatures in the implicit-self scope" $ do
        report <- analyze
          [ "actor Base:", "    read: () -> int"
          , "actor Child() < Base:", "    callback = read", "    value = callback()"
          , "    pure def read() -> int: return 1" ]
        selfSafe report ["Base"] `shouldBe` Just True
        selfSafe report ["Child"] `shouldBe` Just False
      it "requires self-selected fields to have been initialized" $ do
        report <- analyze
          [ "actor Good():", "    value = 1", "    copied = self.value"
          , "actor Bad():", "    copied = self.value", "    value = 1" ]
        selfSafe report ["Good"] `shouldBe` Just True
        selfSafe report ["Bad"] `shouldBe` Just False
      it "evaluates superclass arguments before inherited initializers" $ do
        report <- analyze
          [ "actor Base(p):", "    saved = p", "    value = 1"
          , "actor Bare() < Base(value): pass"
          , "actor Explicit() < Base(self.value): pass"
          , "actor Shadow(value) < Base(value): pass" ]
        selfSafe report ["Base"] `shouldBe` Just True
        selfSafe report ["Bare"] `shouldBe` Just False
        selfSafe report ["Explicit"] `shouldBe` Just False
        selfSafe report ["Shadow"] `shouldBe` Just True
        expect report ["Shadow"] "value" True
      it "allows deferred superclass callbacks to capture not-yet-initialized fields" $ do
        report <- analyze
          [ "actor Base(callback):", "    value = 17", "    def run(): return callback()"
          , "actor Child() < Base(lambda: self.value): pass" ]
        expect report ["Base"] "callback" True
        selfSafe report ["Child"] `shouldBe` Just True
      it "does not treat abstract attribute requirements as initializations" $ do
        report <- analyze $ box ++
          [ "actor Base:", "    value: int"
          , "actor Child() < Base:", "    box = Box(self.value)", "    value = 1" ]
        selfSafe report ["Child"] `shouldBe` Just False
      it "distinguishes nested allocations from the selected superclass call" $ do
        report <- analyze
          [ "actor Base(p):", "    saved = p"
          , "actor Child(p) < Base(Base(p)):", "    value = saved.item" ]
        expect report ["Base"] "p" True
        expect report ["Child"] "p" False
      it "composes imported superclass bodies and constructor contracts" $ do
        provider <- liftIO $ P.parseModuleSerial (S.modName ["provider"]) "provider.act"
          "actor Base(p):\n    saved = p\n    me = self\n" Nothing
        consumer <- liftIO $ P.parseModuleSerial (S.modName ["consumer"]) "consumer.act"
          "from provider import Base\nactor Child(p) < Base(p):\n    value = saved.item\n    bad = me.item\n" Nothing
        let resolve (S.NoQ n) | S.nstr n == "Base" = S.QName (S.modName ["provider"]) n
            resolve q = q
            report = Init.analyzeModules [(provider,id),(consumer,resolve)]
        expect report ["Base"] "p" True
        expect report ["Child"] "p" False
        selfSafe report ["Base"] `shouldBe` Just True
        selfSafe report ["Child"] `shouldBe` Just False
      it "solves long constructor dependency chains without executing their bodies" $ do
        let actor i = ["actor Chain" ++ show i ++ "(p):", "    next = Chain" ++ show (i+1) ++ "(p)"]
        report <- analyze $ concatMap actor [0..199 :: Int] ++ ["actor Chain200(p):", "    value = p.item"]
        finished <- liftIO $ timeout 2000000 $ E.evaluate $ length (show report)
        finished `shouldSatisfy` (/= Nothing)
        expect report ["Chain0"] "p" False

    describe "Experimental parameter escape analysis" $ do
      it "propagates aliases and direct calls to escape sinks" $ do
        let src = unlines
              [ "def leaf(x: int):"
              , "    pass"
              , "def returned(x: int) -> int:"
              , "    return x"
              , "def alias_returned(x: int) -> int:"
              , "    y = x"
              , "    return y"
              , "def through_leaf(x: int):"
              , "    leaf(x)"
              , "def through_returned(x: int):"
              , "    returned(x)"
              , "def captured(x: int):"
              , "    f = lambda: x"
              ]
        tchecked <- typecheckSource env0 "escape_flow" src
        let report = Escape.analyzeModule tchecked
        escapeOf report "leaf" "x" `shouldBe` Just Escape.NoEscape
        escapeOf report "returned" "x" `shouldBe` Just Escape.MayEscape
        escapeOf report "alias_returned" "x" `shouldBe` Just Escape.MayEscape
        escapeOf report "through_leaf" "x" `shouldBe` Just Escape.NoEscape
        escapeOf report "through_returned" "x" `shouldBe` Just Escape.MayEscape
        escapeOf report "captured" "x" `shouldBe` Just Escape.MayEscape

      it "analyzes methods that nothing in the module calls" $ do
        let src = unlines
              [ "class Box(object):"
              , "    y: int"
              , "    def __init__(self):"
              , "        self.y = 0"
              , "    def keep(self, x: int):"
              , "        self.y = x"
              , "    def use(self, x: int):"
              , "        pass"
              ]
        tchecked <- typecheckSource env0 "escape_methods" src
        let report = Escape.analyzeModule tchecked
        escapeOf report "keep" "x" `shouldBe` Just Escape.MayEscape
        escapeOf report "use" "x" `shouldBe` Just Escape.NoEscape

      it "resolves bare call targets only to top-level functions of the module" $ do
        let src = unlines
              [ "class Kept(Exception):"
              , "    def __init__(self, h: hasher):"
              , "        self.error_message = \"kept\""
              , "        self.h = h"
              , "def leak(x: hasher) -> None:"
              , "    raise Kept(x)"
              , "class Box(object):"
              , "    def __init__(self, x: hasher):"
              , "        raise Kept(x)"
              , "class Other(object):"
              , "    def __init__(self):"
              , "        pass"
              , "    def Box(self, x: hasher) -> None:"
              , "        pass"
              , "keep = lambda y: leak(y)"
              , "class Pt(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension Pt(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, h):"
              , "        Box(h)"
              , "class Qt(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension Qt(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, h):"
              , "        keep(h)"
              ]
            -- An import with the same name as the module-level binding keep
            -- must not lend it its summary.
            pretendImported qn =
              case qn of
                S.NoQ n | S.nstr n == "keep" -> Just [(S.name "x", Escape.NoEscape)]
                _ -> Nothing
        tchecked <- typecheckSource env0 "escape_bare_call_scope" src
        let report = Escape.analyzeModuleWithImports pretendImported tchecked
        length (Escape.reportContractViolations report) `shouldBe` 2

      it "checks the inferred Hashable.hash hasher contract" $ do
        let src = unlines
              [ "class Good(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension Good(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, h):"
              , "        self.x.hash(h)"
              , "class Suspicious(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension Suspicious(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, h):"
              , "        f = lambda: h"
              ]
        tchecked <- typecheckSource env0 "escape_hashable" src
        let report = Escape.analyzeModule tchecked
            hashParams =
              [ p
              | (_, ps) <- Escape.reportFunctions report
              , p <- ps
              , Escape.parameterContract p
              ]
        length hashParams `shouldBe` 2
        length (Escape.reportContractViolations report) `shouldBe` 1
        map Escape.parameterEscape hashParams `shouldMatchList`
          [Escape.NoEscape, Escape.MayEscape]

      it "recognizes Hashable witnesses injected outside the method body" $ do
        let src = unlines
              [ "class InferredField(object):"
              , "    def __init__(self, text: str):"
              , "        self.text = text"
              , "extension InferredField(Hashable):"
              , "    def __eq__(self, other):"
              , "        return False"
              , "    def hash(self, h):"
              , "        self.text.hash(h)"
              , "class LiteralHash(object):"
              , "    def __init__(self):"
              , "        pass"
              , "extension LiteralHash(Hashable):"
              , "    def __eq__(self, other):"
              , "        return False"
              , "    def hash(self, h):"
              , "        1.hash(h)"
              ]
        tchecked <- typecheckSource env0 "escape_shared_witness" src
        let report = Escape.analyzeModule tchecked
            contractParams =
              [ p
              | (_, ps) <- Escape.reportFunctions report
              , p <- ps
              , Escape.parameterContract p
              ]
        map Escape.parameterEscape contractParams `shouldBe`
          [Escape.NoEscape, Escape.NoEscape]
        Escape.reportContractViolations report `shouldBe` []

      it "recognizes Hashable calls through projected generic witnesses" $ do
        let src = unlines
              [ "class GenericBox[X](object):"
              , "    item: X"
              , "    def __init__(self, item: X):"
              , "        self.item = item"
              , "extension GenericBox[A(Ord)] (Ord):"
              , "    def __eq__(a: GenericBox[A], b: GenericBox[A]) -> bool:"
              , "        return a.item == b.item"
              , "    def __lt__(a: GenericBox[A], b: GenericBox[A]) -> bool:"
              , "        return a.item < b.item"
              , "extension GenericBox[A(Ord,Hashable)] (Hashable):"
              , "    def hash(self, h):"
              , "        self.item.hash(h)"
              ]
        tchecked <- typecheckSource env0 "escape_generic_hashable_witness" src
        let report = Escape.analyzeModule tchecked
            contractParams =
              [ p
              | (_, ps) <- Escape.reportFunctions report
              , p <- ps
              , Escape.parameterContract p
              ]
        map Escape.parameterEscape contractParams `shouldBe` [Escape.NoEscape]
        Escape.reportContractViolations report `shouldBe` []

      it "trusts only builtin native implementations of the Hashable.hash contract" $ do
        let src = unlines
              [ "class NativeHash(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension NativeHash(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, h):"
              , "        NotImplemented"
              ]
            contractParams report =
              [ p
              | (_, ps) <- Escape.reportFunctions report
              , p <- ps
              , Escape.parameterContract p
              ]
        tchecked <- typecheckSource env0 "escape_native_hash" src
        let untrustedReport = Escape.analyzeModule tchecked
            S.Module _ imps mdoc body = tchecked
            builtinReport = Escape.analyzeModule (S.Module Builtin.mBuiltin imps mdoc body)
            [untrustedParam] = contractParams untrustedReport
            [builtinParam] = contractParams builtinReport
        Escape.parameterEscape untrustedParam `shouldBe` Escape.MayEscape
        Escape.parameterTrustedNative untrustedParam `shouldBe` False
        length (Escape.reportContractViolations untrustedReport) `shouldBe` 1
        Escape.parameterEscape builtinParam `shouldBe` Escape.NoEscape
        Escape.parameterTrustedNative builtinParam `shouldBe` True
        Escape.reportContractViolations builtinReport `shouldBe` []

      it "does not infer contracts from method names alone" $ do
        let src = unlines
              [ "class Unrelated(object):"
              , "    def hash(self, h: hasher):"
              , "        pass"
              , "def call_unrelated(x: Unrelated, h: hasher):"
              , "    x.hash(h)"
              , "def update_builtin(h: hasher, b: bytes):"
              , "    h.update(b)"
              ]
        tchecked <- typecheckSource env0 "escape_method_contracts" src
        let report = Escape.analyzeModule tchecked
        escapeOf report "call_unrelated" "h" `shouldBe` Just Escape.MayEscape
        escapeOf report "update_builtin" "h" `shouldBe` Just Escape.NoEscape
        escapeOf report "update_builtin" "b" `shouldBe` Just Escape.NoEscape

      it "does not resolve shadowed call targets as top-level or imported functions" $ do
        let src = unlines
              [ "def leaf(x: int):"
              , "    pass"
              , "def shadow_top(leaf, x: int):"
              , "    leaf(x)"
              , "def shadow_import(external, x: int):"
              , "    external(x)"
              ]
            pretendImported qn =
              case qn of
                S.NoQ n | S.nstr n == "external" -> Just [(S.name "x", Escape.NoEscape)]
                _ -> Nothing
        tchecked <- typecheckSource env0 "escape_shadowed_calls" src
        let report = Escape.analyzeModuleWithImports pretendImported tchecked
        ( escapeOf report "shadow_top" "x"
          , escapeOf report "shadow_import" "x"
          ) `shouldBe` (Just Escape.MayEscape, Just Escape.MayEscape)

      it "uses conservative summaries for direct imported calls" $ do
        let providerName = S.modName ["escape_provider"]
            providerSrc = unlines
              [ "def leaf(x: int):"
              , "    pass"
              , "def returned(x: int) -> int:"
              , "    return x"
              ]
            consumerSrc = unlines
              [ "import escape_provider"
              , "from escape_provider import leaf, returned"
              , "def through_leaf(x: int):"
              , "    escape_provider.leaf(x)"
              , "def through_returned(x: int):"
              , "    escape_provider.returned(x)"
              , "def through_leaf_unqualified(x: int):"
              , "    leaf(x)"
              , "def through_returned_unqualified(x: int):"
              , "    returned(x)"
              ]
            lookupImported mi qn = do
              (m,n) <- case qn of
                S.GName m' n' -> Just (m',n')
                S.QName m' n' -> Just (m',n')
                S.NoQ n' -> Just (providerName,n')
              if m /= providerName then Nothing else do
                stored <- Acton.Env.moduleEscapeSummary mi [n]
                return [ (pn, if mayEscape then Escape.MayEscape else Escape.NoEscape)
                       | (pn,mayEscape) <- stored ]
        let providerFile = "<escape_provider>"
        providerParsed <- liftIO $ P.parseModule providerName providerFile providerSrc Nothing
        providerEnv <- liftIO $ Acton.Env.mkEnv systemTypes env0 providerParsed
        providerKinds <- liftIO $ Acton.Kinds.check providerEnv providerParsed
        (providerNMod, providerTyped, _, _) <-
          liftIO $ Acton.Types.reconstruct Nothing Nothing providerEnv providerKinds Nothing
        let providerReport = Escape.analyzeModule providerTyped
            providerSummaries = Escape.interfaceSummaries providerReport
            I.NModule providerImports providerIface providerDoc = providerNMod
            providerMI = Acton.Env.withEscapeSummaries providerSummaries $
              Acton.Env.mkModuleInfo providerName providerImports providerIface providerDoc
            env1 = Acton.Env.addModuleInfo providerName providerMI env0
        consumerTyped <- typecheckSource env1 "escape_consumer" consumerSrc
        let conservative = Escape.analyzeModule consumerTyped
            report = Escape.analyzeModuleWithImports (lookupImported providerMI) consumerTyped
        escapeOf conservative "through_leaf" "x" `shouldBe` Just Escape.MayEscape
        escapeOf conservative "through_leaf_unqualified" "x" `shouldBe` Just Escape.MayEscape
        escapeOf report "through_leaf" "x" `shouldBe` Just Escape.NoEscape
        escapeOf report "through_returned" "x" `shouldBe` Just Escape.MayEscape
        escapeOf report "through_leaf_unqualified" "x" `shouldBe` Just Escape.NoEscape
        escapeOf report "through_returned_unqualified" "x" `shouldBe` Just Escape.MayEscape

      it "binds the Hashable.hash contract by position, not by annotation" $ do
        let src = unlines
              [ "class Kept(Exception):"
              , "    def __init__(self, h: value):"
              , "        self.error_message = \"kept\""
              , "        self.h = h"
              , "class AsValue(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension AsValue(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, h: value):"
              , "        raise Kept(h)"
              , "class KeptTuple(Exception):"
              , "    def __init__(self, h: (hasher,)):"
              , "        self.error_message = \"kept\""
              , "        self.h = h"
              , "class AsStar(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension AsStar(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, *args):"
              , "        raise KeptTuple(args)"
              ]
        tchecked <- typecheckSource env0 "escape_contract_by_position" src
        let report = Escape.analyzeModule tchecked
        length (Escape.reportContractViolations report) `shouldBe` 2

      it "binds the Hashable.hash contract to the parameter after self" $ do
        let src = unlines
              [ "class Kept(Exception):"
              , "    def __init__(self, h: hasher):"
              , "        self.error_message = \"kept\""
              , "        self.h = h"
              , "class Pt(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension Pt(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, h, extra: int = 0):"
              , "        raise Kept(h)"
              ]
        tchecked <- typecheckSource env0 "escape_contract_trailing_default" src
        let report = Escape.analyzeModule tchecked
        length (Escape.reportContractViolations report) `shouldBe` 1

      it "lets and/or results alias their operands" $ do
        let src = unlines
              [ "class Kept(Exception):"
              , "    def __init__(self, h: hasher):"
              , "        self.error_message = \"kept\""
              , "        self.h = h"
              , "class Pt(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension Pt(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, h):"
              , "        y = h or h"
              , "        raise Kept(y)"
              ]
        tchecked <- typecheckSource env0 "escape_or_alias" src
        let report = Escape.analyzeModule tchecked
        length (Escape.reportContractViolations report) `shouldBe` 1

      it "treats comprehension-bound names as local" $ do
        let src = unlines
              [ "class Kept(Exception):"
              , "    def __init__(self, h: hasher):"
              , "        self.error_message = \"kept\""
              , "        self.h = h"
              , "def keep(x: hasher) -> None:"
              , "    pass"
              , "def leak(x: hasher) -> None:"
              , "    raise Kept(x)"
              , "class Pt(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension Pt(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, h):"
              , "        fs = [lambda y: leak(y)]"
              , "        r = [keep(h) for keep in fs]"
              ]
        tchecked <- typecheckSource env0 "escape_comprehension_shadow" src
        let report = Escape.analyzeModule tchecked
        length (Escape.reportContractViolations report) `shouldBe` 1

      it "gives comprehension-bound names no outer type" $ do
        let src = unlines
              [ "class Kept(Exception):"
              , "    def __init__(self, h: hasher):"
              , "        self.error_message = \"kept\""
              , "        self.h = h"
              , "class Keeper(object):"
              , "    def __init__(self):"
              , "        pass"
              , "    def update(self, x: hasher) -> None:"
              , "        raise Kept(x)"
              , "class Pt(object):"
              , "    ks: list[Keeper]"
              , "    def __init__(self, ks: list[Keeper]):"
              , "        self.ks = ks"
              , "extension Pt(Hashable):"
              , "    def __eq__(a, b):"
              , "        return True"
              , "    def hash(self, h):"
              , "        k = hasher(0)"
              , "        r = [k.update(h) for k in self.ks]"
              ]
        tchecked <- typecheckSource env0 "escape_comprehension_type_shadow" src
        let report = Escape.analyzeModule tchecked
        length (Escape.reportContractViolations report) `shouldBe` 1

      it "treats a call with a splatted argument as unknown" $ do
        let src = unlines
              [ "def stash(*xs) -> None:"
              , "    pass"
              , "class Pt(object):"
              , "    x: int"
              , "    def __init__(self, x: int):"
              , "        self.x = x"
              , "extension Pt(Hashable):"
              , "    def __eq__(a, b):"
              , "        return a.x == b.x"
              , "    def hash(self, h):"
              , "        t = (1, h)"
              , "        stash(*t)"
              ]
        tchecked <- typecheckSource env0 "escape_splat_call" src
        let report = Escape.analyzeModule tchecked
        length (Escape.reportContractViolations report) `shouldBe` 1

    describe "Hashable.hash hasher contract" $ do
      let contractParams report =
            [ p
            | (_, ps) <- Escape.reportFunctions report
            , p <- ps
            , Escape.parameterContract p
            ]
      it "composes user-class and tuple fields and permits control flow" $ do
        let src = unlines
              [ "class Point(object):"
              , "    x: int"
              , "    y: int"
              , "    def __init__(self, x: int, y: int):"
              , "        self.x = x"
              , "        self.y = y"
              , ""
              , "extension Point(Hashable):"
              , "    def __eq__(self, other):"
              , "        return self.x == other.x and self.y == other.y"
              , "    def hash(self, h):"
              , "        self.x.hash(h)"
              , "        self.y.hash(h)"
              , ""
              , "class Entry(object):"
              , "    point: Point"
              , "    extra: (Point, str)"
              , "    def __init__(self, point: Point, extra: (Point, str)):"
              , "        self.point = point"
              , "        self.extra = extra"
              , ""
              , "extension Entry(Hashable):"
              , "    def __eq__(self, other):"
              , "        return self.point == other.point and self.extra == other.extra"
              , "    def hash(self, h):"
              , "        self.point.hash(h)"
              , "        Hashable.hash(self.extra, h)"
              , ""
              , "class SequenceKey(object):"
              , "    items: list[Point]"
              , "    def __init__(self, items: list[Point]):"
              , "        self.items = items"
              , ""
              , "extension SequenceKey(Hashable):"
              , "    def __eq__(self, other):"
              , "        return self.items == other.items"
              , "    def hash(self, h):"
              , "        len(self.items).hash(h)"
              , "        for item in self.items:"
              , "            if item.x >= 0:"
              , "                alias = h"
              , "                item.hash(alias)"
              , "            else:"
              , "                item.hash(h)"
              ]
        typed <- typecheckSource env0 "hash_check_composition" src
        let report = Escape.analyzeModule typed
        length (contractParams report) `shouldBe` 3
        Escape.reportContractViolations report `shouldBe` []

      it "allows local aliases and trusted hasher operations" $ do
        let src = unlines
              [ "class Key(object):"
              , "    def __init__(self):"
              , "        pass"
              , "extension Key(Hashable):"
              , "    def __eq__(self, other):"
              , "        return True"
              , "    def hash(self, h):"
              , "        alias = h"
              , "        alias.update(b'key')"
              , "        ignored = alias.finalize()"
              ]
        typed <- typecheckSource env0 "hash_check_alias" src
        let report = Escape.analyzeModule typed
        Escape.reportContractViolations report `shouldBe` []
        length (contractParams report) `shouldBe` 1

      it "follows the hasher into helper functions" $ do
        forM_ [("    value.hash(h)", 0), ("    return h", 1)] $ \(helperBody, violations) -> do
          let src = unlines
                [ "def feed[A(Hashable)](value: A, h: hasher):"
                , helperBody
                , "class Key(object):"
                , "    x: int"
                , "    def __init__(self, x: int):"
                , "        self.x = x"
                , "extension Key(Hashable):"
                , "    def __eq__(self, other):"
                , "        return self.x == other.x"
                , "    def hash(self, h):"
                , "        feed(self.x, h)"
                ]
          typed <- typecheckSource env0 "hash_check_helper" src
          length (Escape.reportContractViolations (Escape.analyzeModule typed)) `shouldBe` violations

      it "rejects capturing a local alias of the hasher" $ do
        let src = unlines
              [ "class Key(object):"
              , "    def __init__(self):"
              , "        pass"
              , "extension Key(Hashable):"
              , "    def __eq__(self, other):"
              , "        return True"
              , "    def hash(self, h):"
              , "        alias = h"
              , "        captured = lambda: alias"
              ]
        typed <- typecheckSource env0 "hash_check_capture_alias" src
        length (Escape.reportContractViolations (Escape.analyzeModule typed)) `shouldBe` 1

      it "checks implementations inherited through a Hashable subprotocol" $ do
        forM_ [("1.hash(h)", 0), ("captured = lambda: h", 1)] $ \(body, violations) -> do
          let src = unlines
                [ "protocol SpecialHash(Hashable):"
                , "    pass"
                , "class Key(object):"
                , "    def __init__(self):"
                , "        pass"
                , "extension Key(SpecialHash):"
                , "    def __eq__(self, other):"
                , "        return True"
                , "    def hash(self, h):"
                , "        " ++ body
                ]
          typed <- typecheckSource env0 "hash_check_inherited" src
          let report = Escape.analyzeModule typed
          length (contractParams report) `shouldBe` 1
          length (Escape.reportContractViolations report) `shouldBe` violations

      it "does not trust a projected witness for an unrelated protocol" $ do
        let src = unlines
              [ "protocol Other:"
              , "    hash: (hasher) -> None"
              , "class Key[X](object):"
              , "    value: X"
              , "    def __init__(self, value: X):"
              , "        self.value = value"
              , "extension Key[A(Other)](Hashable):"
              , "    def __eq__(self, other):"
              , "        return True"
              , "    def hash(self, h):"
              , "        self.value.hash(h)"
              ]
        typed <- typecheckSource env0 "hash_check_other_protocol" src
        length (Escape.reportContractViolations (Escape.analyzeModule typed)) `shouldBe` 1

      it "does not trust unrelated methods named hash or update" $ do
        forM_ ["hash", "update"] $ \method -> do
          let src = unlines
                [ "class Other(object):"
                , "    def " ++ method ++ "(self, h: hasher):"
                , "        pass"
                , "class Key(object):"
                , "    other: Other"
                , "    def __init__(self, other: Other):"
                , "        self.other = other"
                , "extension Key(Hashable):"
                , "    def __eq__(self, other):"
                , "        return True"
                , "    def hash(self, h):"
                , "        self.other." ++ method ++ "(h)"
                ]
          typed <- typecheckSource env0 ("hash_check_unrelated_" ++ method) src
          length (Escape.reportContractViolations (Escape.analyzeModule typed)) `shouldBe` 1

    describe "Pass 4: Normalizer" $ do
      testNorm env0 ["deact"]
      testNorm env0 ["norm_comprehension_condition"]
      testCodeGenContains env0 "normalizer_static_witnesses"
        [ "B_SequenceD_listG_witness", "B_dict_base_setitem(" ]
      testCodeGenDoesNotContain env0 "normalizer_static_witnesses"
        [ "B_SequenceD_listG_new(", "B_MappingD_dict" ]

    describe "Pass 5: Deactorizer" $ do
      testDeact env0 ["deact", "deact_from_import"]

    describe "Pass 6: CPS" $ do
      testCps env0 ["cps_andor"]
      testCps env0 ["cps_volatiles"]
      testCps env0 ["cps_captured_cells"]
      testCps env0 ["cps_optchain"]
      testCps env0 ["cps_nested_try"]
      testCps env0 ["cps_forwarding"]

    describe "Pass 7: Lambda Lifting" $ do
      testLL env0 ["deact"]
      testLL env0 ["action_proc_param"]
      testCodeGenDoesNotContain env0 "action_proc_param" ["__exec__"]

    describe "Pass 8: Boxing" $ do
      testBoxing env0 ["deact"]
      testBoxing env0 ["boxparam"]
      testBoxing env0 ["witness_type_params"]

    describe "Pass 9: CodeGen" $ do
      it "escapes C keywords and header macros" $
        map Acton.CodeGen.unCreserved ["switch", "typeof_unqual", "_Alignas", "stdin", "stdout", "stderr", "ERROR"] `shouldBe`
          ["A_switch", "A_typeof_unqual", "A__Alignas", "A_stdin", "A_stdout", "A_stderr", "A_ERROR"]
      it "keeps reserved C names distinct from their escaped spellings" $ do
        let names = [ S.name (prefix ++ n) | n <- ["int", "stdin", "stdout", "stderr", "ERROR"]
                                          , prefix <- ["", "A_", "A_A_"] ]
            cnames = map (Pretty.render . Acton.CodeGen.gen (error "unused GenEnv")) names
        length (nub cnames) `shouldBe` length names
        map Acton.CodeGen.unCreserved ["A_stdout", "A_A_stdout", "A_ERROR", "A_int", "A_value"] `shouldBe`
          ["A_A_stdout", "A_A_A_stdout", "A_A_ERROR", "A_A_int", "A_value"]
      testCodeGen env0 ["ints"]
      testCodeGenContains env0 "optional_int_fields"
        [ "optional_int_fieldsQ_SlotG_new_optional(B_optional_int_some(x))"
        , "optional_int_fieldsQ_SlotG_new_optional(B_optional_int_none())"
        , "optional_int_fieldsQ_SlotG_optional_set_item"
        ]
      testCodeGenContains env0 "optional_int_fields"
        [ "B_optional_float_some(real)"
        , "B_optional_bool_some(flag)"
        , "B_optional_i8_some(small)"
        , "B_optional_u64_some(large)"
        , "return optional_int_fieldsQ_SlotD___init___optional(self, B_optional_int_from_box(item));"
        ]
      testCodeGenDoesNotContain env0 "optional_int_fields"
        ["toB_int(x)", "toB_float(real)", "toB_bool(flag)", "toB_i8(small)", "toB_u64(large)"]
      testCodeGen env0 ["deact"]
      testCodeGen env0 ["lines"]
      testCodeGen env0 ["chunking"]
      testCodeGen env0 ["boxparam"]
      testCodeGen env0 ["witness_forward"]
      testCodeGen env0 ["init_call_barrier"]
      testCodeGen env0 ["cptr_fields"]
      testCodeGen env0 ["generic_field_storage"]
      testCodeGen env0 ["gc_field_lists"]
      testCodeGenContains env0 "protocol_generic_siblings" ["SecondD_InheritedD___init__"]
      -- Non-throwing iteration lowers for-loops to a bool/out __next__ call, so
      -- locals live across the loop no longer need StopIteration longjmp protection.
      testCodeGenContains env0 "forloop_volatile"
        [ "B_IteratorD_listD_next((B_IteratorD_list)N_1maybeG_next_iter, &N_1maybe.val)"
        , "B_str marker = B_None;"
        ]
      testCodeGenDoesNotContain env0 "forloop_volatile" ["volatile B_str marker", "$PUSH(", "->$class->__next__("]
      testCodeGenContains env0 "next_peephole"
        [ "$MaybeWord item;"
        , "itemG_next_iter->$class->__next__(itemG_next_iter, &item.val)"
        , "if ((item.just&&same))"
        , "(item.just ? (B_maybe)B_justG_new(item.val) : (B_maybe)B_nothingG_new())"
        , "B_range it = $rangeD_U_new(0LL, stop, 1LL);"
        , "identity_iterator_int((B_Iterator)it)"
        , "$MaybeI64 item;"
        , "$rangeD_U__next_i64(itemG_next_iter, &item.val)"
        , "B_justG_new(toB_int(item.val))"
        , "B_range heap2 = $rangeD_U_new(start, stop, 1LL);"
        , "B_range heap3 = $rangeD_U_new(start, stop, step);"
        , "const int64_t N_4iterG_limit = stop;"
        , "for (int64_t N_4iterG_counter = 0;"
        , "const int64_t N_8iterG_first = start;"
        , "for (uint64_t N_8iterG_counter = 0;"
        , "struct B_range N_12iterG_range_storage;"
        , "$rangeD_U_init(N_12iter, start, stop, step);"
        , "for (int64_t N_20iterG_counter = 0;"
        , "G_distance % 8ULL != 0"
        , "$arrayD_U__getitem_float(data,"
        , "*$next_out = item.val;"
        , "return $next_iter->$class->__next__($next_iter, $next_out);"
        ]
      testCodeGenDoesNotContain env0 "next_peephole"
        [ "B_next)(it)"
        , "$ISINSTANCE0(item, B_just)"
        , "B_rangeG_new"
        , "N_4iterG_range_storage"
        , "N_8iterG_range_storage"
        , "N_20iterG_range_storage"
        , "$rangeD_U_new(0LL, (((int64_t)(width + row)))"
        ]
      testCodeGenContains env0 "generator_fusion"
        [ "$rangeD_U__next_i64"
        , "struct B_range"
        ]
      testCodeGenDoesNotContain env0 "generator_fusion"
        [ "B_mapG_new"
        , "B_filterG_new"
        , "B_flatmapG_new"
        , "B_sum)("
        , "B_any)("
        , "B_all)("
        , "B_max)("
        , "B_min)("
        , "B_max_def)("
        , "B_min_def)("
        , "toB_int("
        ]
      testCodeGenContains env0 "generator_escape_fallback" ["B_mapG_new"]
      testCodeGenContains env0 "generator_short_circuit_fallback" ["B_mapG_new"]
      testCodeGenDoesNotContain env0 "generator_local_context_fusion"
        [ "B_mapG_new"
        , "B_filterG_new"
        , "B_flatmapG_new"
        , "B_sum)("
        ]
      testCodeGenContains env0 "generator_collection_fusion"
        [ "for (int64_t ", "G_limit = limit;", "G_limit = n;" ]
      testCodeGenDoesNotContain env0 "generator_collection_fusion"
        [ "$rangeD_U__next_i64"
        , "B_mapG_new"
        , "B_filterG_new"
        , "B_flatmapG_new"
        , "B_list)("
        , "B_set)("
        , "B_dict)("
        , "$NEWTUPLE(2"
        ]
      testCodeGenContains env0 "range_cps" ["$rangeD_U_new(0LL, 3LL, 1LL)"]
      testCodeGenDoesNotContain env0 "range_cps" ["struct B_range"]
      testCodeGenContains env0 "stack_iterators"
        [ "struct B_IteratorD_list "
        , "struct B_IteratorD_ilist "
        , "struct B_IteratorD_array "
        , "struct B_IteratorD_bitarray "
        , "struct B_IteratorD_bitset "
        , "struct B_IteratorD_dict "
        , "struct B_IteratorD_dict_values "
        , "struct B_IteratorD_dict_items "
        , "struct B_IteratorD_set "
        , "struct B_IteratorD_iset "
        , "struct B_IteratorD_str "
        , "struct B_IteratorD_bytes "
        , "struct B_IteratorD_bytearray "
        , "B_list_base_iter_init(&"
        , "B_ilist_iter_init(&"
        , "$arrayD_U_iter_init(&"
        , "$bitarrayD_U_iter_init(&"
        , "$bitsetD_U_iter_init(&"
        , "$dictD_U_keys_init(&"
        , "B_dict_i64_next((B_IteratorD_dict)"
        , "$dictD_U_values_init(&"
        , "$dictD_U_items_init(&"
        , "B_idict_keys_init(&"
        , "B_idict_values_init(&"
        , "B_idict_items_init(&"
        , "B_set_iter_init(&"
        , "B_iset_iter_init(&"
        , "B_str_iter_init(&"
        , "B_bytes_iter_init(&"
        , "B_bytearray_iter_init(&"
        ]
      testCodeGenDoesNotContain env0 "stack_iterators"
        [ "B_CollectionD_SequenceD_listD___iter__("
        , "B_CollectionD_ISequenceD_ilistD___iter__("
        , "B_MappingD_dictD_keys("
        , "B_MappingD_dictD_values("
        , "B_MappingD_dictD_items("
        , "B_IMappingD_idictD_keys("
        , "B_IMappingD_idictD_values("
        , "B_IMappingD_idictD_items("
        , "B_SequenceD_listG_new("
        , "->$class->__iter__"
        , "->$class->keys"
        , "->$class->values"
        , "->$class->items"
        ]
      testCodeGenContains env0 "stack_iterators_fallback"
        [ "B_list_base_iter(", "->$class->__next__(" ]
      testCodeGenDoesNotContain env0 "stack_iterators_fallback"
        [ "iterator_storage", "B_list_base_iter_init(", "B_IteratorD_listD_next(" ]
      testCodeGenContains env0 "static_witness_path"
        [ "B_list_base_setitem(((B_list_base)xs), index, toB_int(0LL))"
        , "B_list_base_setslice(((B_list_base)xs),"
        , "B_SequenceD_listG_witness->W_Collection"
        ]
      testCodeGenContains env0 "numeric_casts"
        [ "double N_tmp = ((double)(x));"
        , "int16_t N_1tmp = ((int16_t)(x));"
        , "int8_t N_2tmp = ((int8_t)($checked_int_from_i64(x, INT8_MIN, INT8_MAX, \"i8\")));"
        , "uint8_t N_3tmp = ((uint8_t)($checked_uint_from_i64(x, UINT8_MAX, \"u8\")));"
        , "int64_t N_4tmp = ((int64_t)($checked_int_from_u64(x, INT64_MAX, \"int\")));"
        , "uint8_t N_5tmp = ((uint8_t)($checked_uint_from_u64(x, UINT8_MAX, \"u8\")));"
        ]
      testCodeGenDoesNotContain env0 "numeric_casts" ["toB_int(x)", "B_bigintG_new", "B_floatG_new"]
      testCodeGenContains env0 "tuple_assign_scalar"
        [ "double N_tmp ="
        , "double N_1tmp ="
        , "zr = N_tmp;"
        , "zi = N_1tmp;"
        ]
      testCodeGenDoesNotContain env0 "tuple_assign_scalar"
        [ "$NEWTUPLE(2"
        , "toB_float("
        ]
      testCodeGenDoesNotContain env0 "static_witness_path" ["B_SequenceD_listG_new()"]
      testCodeGenContains env0 "raw_builtin_indexing"
        [ "B_list_read_int((B_list_base)xs, i, B_LIST_DYNAMIC)"
        , "B_list_append_int("
        , "B_list_kind(xs) == B_LIST_FLOAT"
        , "B_list_next_float("
        , "B_LIST_RAW_READ"
        , "B_LIST_BOXED_READ"
        , "B_list_base_setitem(((B_list_base)xs), i, toB_int(v))"
        , "B_list_base_delitem(((B_list_base)xs), i)"
        , "B_ilist_getitem(xs, i)"
        , "B_str_getitem(xs, i)"
        , "B_bytes_getitem(xs, i)"
        , "B_bytearray_getitem(xs, i)"
        , "B_bytearray_setitem(xs, i, v)"
        , "B_bytearray_delitem(xs, i)"
        , "B_dict_i64_getitem(((B_dict_base)xs), i,"
        , "B_dict_i64_setitem(((B_dict_base)xs), i,"
        , "B_dict_i64_contains(((B_dict_base)xs), i)"
        , "B_dict_i64_delitem(((B_dict_base)xs), i)"
        , "B_dict_i64_setdefault(((B_dict_base)xs), i,"
        , "B_dict_i64_get(((B_dict_base)xs), i,"
        , "B_dict_i64_pop(((B_dict_base)xs), i,"
        ]
      testCodeGenDoesNotContain env0 "raw_builtin_indexing"
        [ "toB_int(i)"
        , "$dictD_U__getitem__"
        , "B_int i"
        ]
      testCodeGenContains env0 "raw_array"
        [ "B_ArrayElementD_intG_witness;"
        , "B_arrayG_new(W_make_int_array_"
        , "B_arrayG_new(W_make_filled_int_array_"
        , "toB_int(initial)"
        , "$arrayD_U__getitem_int(xs, i)"
        , "$arrayD_U__setitem_int(xs, i, value)"
        , "$arrayD_U__getitem_int(xs, i) + value"
        , "$arrayD_U__len(xs)"
        , "$arrayD_U__getitem_float(xs, i)"
        , "$arrayD_U__setitem_float(xs, i, value)"
        , "$arrayD_U__next_int((B_IteratorD_array)"
        , "$arrayD_U__next_float((B_IteratorD_array)"
        ]
      testCodeGenDoesNotContain env0 "raw_array"
        [ "B_arrayD___getitem__(xs, i)"
        , "B_arrayD___setitem__(xs, i"
        , "toB_int(value)"
        , "toB_float(value)"
        , "((B_int)value)->val"
        , "((B_float)value)->val"
        , "->$class->__next__("
        ]
      testCodeGenContains env0 "raw_matrix"
        [ "matrixQ_get_int(values, row, column)"
        , "matrixQ_set_int(values, row, column, value)"
        , "matrixQ_get_int(values, row, column) + value"
        , "matrixQ_get_float(values, row, column)"
        , "matrixQ_set_float(values, row, column, value)"
        ]
      testCodeGenDoesNotContain env0 "raw_matrix"
        [ "$NEWTUPLE(2"
        , "toB_int(row)"
        , "toB_int(column)"
        , "toB_float(value)"
        , "matrixQ_MutIndexedD_matrixG_new"
        ]
      testCodeGenContains env0 "raw_bitarray"
        [ "B_bitarrayG_new(n, initial)"
        , "B_bitarrayG_new(n, false)"
        , "$bitarrayD_U__getitem__(xs, i)"
        , "$bitarrayD_U__setitem__(xs, i, value)"
        , "$bitarrayD_U__setitem__(xs, i, (!$bitarrayD_U__getitem__(xs, i)))"
        , "$bitarrayD_U__len(xs)"
        ]
      testCodeGenDoesNotContain env0 "raw_bitarray"
        [ "xs->$class->__getitem__"
        , "xs->$class->__setitem__"
        , "xs->$class->__len__"
        ]
      testCodeGenContains env0 "raw_bitset"
        [ "$bitsetD_U__contains__(xs, i)"
        , "$bitsetD_U__containsnot__(xs, i)"
        , "$bitsetD_U_add(xs, i)"
        , "$bitsetD_U_discard(xs, i)"
        ]
      testCodeGenDoesNotContain env0 "raw_bitset"
        [ "toB_int(i)"
        , "B_SetD_bitsetD___contains__"
        , "B_SetD_bitsetD___containsnot__"
        , "B_SetD_bitsetD_add"
        , "B_SetD_bitsetD_discard"
        ]
      testCodeGenContains env0 "local_shadows_function" ["B_str boom;", "return boom;"]
      testCodeGenContains env0 "identity_lambda"
        [ "return x;"
        , "toB_int("
        , "toB_float("
        ]
      testCodeGenDoesNotContain env0 "identity_lambda"
        [ "toB_int(((B_int)x)->val)"
        , "toB_float(((B_float)x)->val)"
        , "toB_i8(((B_i8)x)->val)"
        ]
      -- A str literal of two or more bytes points to a constant str of its
      -- module, which carries the character count the compiler decoded and
      -- serves every literal with the same bytes. The empty str and a str of
      -- one ASCII byte are shared objects of the builtin str. The format of
      -- the % operator is a C string.
      testCodeGenContains env0 "str_literal_chars"
        [ "static const struct B_str str_literal_charsQ_str$0 = {&B_strG_methods, 3, 3, (unsigned char *)\"abc\"};"
        , "static const struct B_str str_literal_charsQ_str$1 = {&B_strG_methods, 2, 1, (unsigned char *)\"\\303\\251\"};"
        , "static const struct B_str str_literal_charsQ_str$2 = {&B_strG_methods, 6, 2, (unsigned char *)\"\\346\\227\\245\\346\\234\\254\"};"
        , "static const struct B_str str_literal_charsQ_str$3 = {&B_strG_methods, 3, 3, (unsigned char *)\"a\\000b\"};"
        , "static const struct B_str str_literal_charsQ_str$4 = {&B_strG_methods, 4, 4, (unsigned char *)\"many\"};"
        , "((B_str)&str_literal_charsQ_str$1)"
        , "(&null_struct)"
        , "(&ascii_char_strs[97])"
        , "$FORMAT_len(\"%ld of %s\", 9,"
        ]
      testCodeGenDoesNotContain env0 "str_literal_chars"
        [ "str_literal_charsQ_str$5"
        , "actStrFromLiteral"
        ]
      -- Every bytes literal, the empty one too, points to a constant bytes of
      -- its module, which serves every literal with the same bytes.
      testCodeGenContains env0 "bytes_literals"
        [ "static const struct B_bytes bytes_literalsQ_bytes$0 = {&B_bytesG_methods, 3, (unsigned char *)\"abc\"};"
        , "static const struct B_bytes bytes_literalsQ_bytes$1 = {&B_bytesG_methods, 2, (unsigned char *)\"\\377\\000\"};"
        , "static const struct B_bytes bytes_literalsQ_bytes$2 = {&B_bytesG_methods, 0, (unsigned char *)\"\"};"
        , "static const struct B_bytes bytes_literalsQ_bytes$3 = {&B_bytesG_methods, 1, (unsigned char *)\"a\"};"
        , "((B_bytes)&bytes_literalsQ_bytes$0)"
        ]
      testCodeGenDoesNotContain env0 "bytes_literals"
        [ "bytes_literalsQ_bytes$4"
        , "actBytesFromCStringLength"
        ]
      -- A chain of three or more + on str or bytes, grouped or not, is one
      -- call over all its operands; a single + stays a call of B_str_add.
      testCodeGenContains env0 "str_concat_chains"
        [ "B_str_concat(4, (B_str[]){a, b, c, d})"
        , "B_str_concat(3, (B_str[]){a, b, c})"
        , "B_str_add(a, b)"
        , "B_bytes_concat(3, (B_bytes[]){a, b, c})"
        ]
      testCodeGenDoesNotContain env0 "str_concat_chains"
        [ "B_str_add(B_str_add("
        , "B_bytes_add("
        ]

    describe "Test run context" $ do
      let legacy = Ae.object
            [ "compilerVersion" Ae..= ("test" :: String)
            , "target" Ae..= ("native" :: String)
            , "optimize" Ae..= ("ReleaseFast" :: String)
            , "mode" Ae..= ("TestModeRun" :: String)
            , "args" Ae..= ([] :: [String])
            ]
          defaults = Testing.TestRunContext "test" "native" "ReleaseFast" "TestModeRun" [] M.empty M.empty M.empty M.empty
      it "preserves default build identities from earlier test caches" $ do
        Ae.fromJSON legacy `shouldBe` Ae.Success defaults
        Ae.toJSON defaults `shouldBe` legacy
      it "includes application build options in test cache keys" $ do
        let enabled = defaults { Testing.trcBuildOptions = M.singleton "lto" "true" }
            disabled = defaults { Testing.trcBuildOptions = M.singleton "lto" "false" }
        Ae.decode (Ae.encode enabled) `shouldBe` Just enabled
        (Testing.contextHashBytes enabled == Testing.contextHashBytes defaults) `shouldBe` False
        (Testing.contextHashBytes enabled == Testing.contextHashBytes disabled) `shouldBe` False
      it "includes the runtime environment in test cache keys" $ do
        let generational = defaults { Testing.trcEnvironment = M.singleton "ACTON_GC_MODE" "generational" }
            ordinary = defaults { Testing.trcEnvironment = M.singleton "ACTON_GC_MODE" "ordinary" }
        Ae.decode (Ae.encode generational) `shouldBe` Just generational
        (Testing.contextHashBytes generational == Testing.contextHashBytes defaults) `shouldBe` False
        (Testing.contextHashBytes generational == Testing.contextHashBytes ordinary) `shouldBe` False
      it "includes the build flags and Zig dependencies in test cache keys" $ do
        let noThreads = defaults { Testing.trcBuildFlags = M.singleton "no_threads" "true" }
            withZigDep = defaults { Testing.trcZigDependencies = M.singleton "zigfoo" "1234" }
            otherZigDep = defaults { Testing.trcZigDependencies = M.singleton "zigfoo" "5678" }
        Ae.decode (Ae.encode noThreads) `shouldBe` Just noThreads
        Ae.decode (Ae.encode withZigDep) `shouldBe` Just withZigDep
        (Testing.contextHashBytes noThreads == Testing.contextHashBytes defaults) `shouldBe` False
        (Testing.contextHashBytes withZigDep == Testing.contextHashBytes defaults) `shouldBe` False
        (Testing.contextHashBytes withZigDep == Testing.contextHashBytes otherZigDep) `shouldBe` False
      it "stamps a local Zig dependency by its files" $
        withSystemTempDirectory "acton-zig-dep-stamp" $ \tmp -> do
          let root = tmp </> "app"
              elsewhere = tmp </> "elsewhere"
          createDirectoryIfMissing True (root </> "zigfoo" </> ".zig-cache")
          createDirectoryIfMissing True elsewhere
          writeFile (root </> "zigfoo" </> "foo.c") "int foo(void) { return 42; }\n"
          writeFile (elsewhere </> "x.h") "#define X 1\n"
          -- Linked directories are not followed: neither a link back up the
          -- tree nor one that leads outside it.
          createDirectoryLink (root </> "zigfoo") (root </> "zigfoo" </> "loop")
          createDirectoryLink elsewhere (root </> "zigfoo" </> "out_of_tree")
          let dep = BuildSpec.ZigDep Nothing Nothing (Just "zigfoo") M.empty ["zigfoo"]
              spec = BuildSpec.BuildSpec "app" Nothing "0x0" M.empty (M.singleton "zigfoo" dep) M.empty M.empty [] M.empty
              stamps = Testing.zigDependencyStamps [(root, spec)]
          before <- stamps
          M.keys before `shouldBe` ["app:zigfoo"]
          writeFile (root </> "zigfoo" </> ".zig-cache" </> "x") "ignored"
          writeFile (elsewhere </> "x.h") "#define X 2 /* not followed */\n"
          ignored <- stamps
          ignored `shouldBe` before
          writeFile (root </> "zigfoo" </> "foo.c") "int foo(void) { return 43; } /* edited */\n"
          after <- stamps
          (after == before) `shouldBe` False
      it "leaves an enclosed Acton project's own directories out of a Zig dependency's stamp" $
        withSystemTempDirectory "acton-zig-dep-enclosing" $ \tmp -> do
          -- The Zig package is the project's parent directory.
          let lib = tmp </> "lib"
              root = lib </> "bindings"
          forM_ ["out/test", "snapshots", "src"] $ \d -> createDirectoryIfMissing True (root </> d)
          writeFile (root </> "Build.act") "name = \"bindings\"\n"
          writeFile (lib </> "lib.c") "int lib(void) { return 1; }\n"
          let dep = BuildSpec.ZigDep Nothing Nothing (Just "..") M.empty ["lib"]
              spec = BuildSpec.BuildSpec "bindings" Nothing "0x0" M.empty (M.singleton "lib" dep) M.empty M.empty [] M.empty
              stamps = Testing.zigDependencyStamps [(root, spec)]
          before <- stamps
          forM_ ["out/test/cache.json", "snapshots/a.txt", "src/m.act"] $ \f -> writeFile (root </> f) "changed"
          during <- stamps
          during `shouldBe` before
          writeFile (lib </> "lib.c") "int lib(void) { return 2; } /* edited */\n"
          after <- stamps
          (after == before) `shouldBe` False
      it "keys test results on the variables of the RTS and its collector" $
        Testing.testRunEnvironment
          [ ("ACTON_GC_MODE", "generational")
          , ("ACTON_GC_PAUSE_MS", "5")
          , ("GC_MARKERS", "2")
          , ("PATH", "/usr/bin")
          , ("HOME", "/home/user")
          , ("ACTON_GC_CHECK", "1")
          ]
          `shouldBe` M.fromList
            [ ("ACTON_GC_MODE", "generational")
            , ("ACTON_GC_PAUSE_MS", "5")
            , ("GC_MARKERS", "2")
            ]

    describe "Derive" $ do
      it "lets an input path stand for the files below it, except a file whose name starts with a dot, a file below a directory whose name starts with a dot, and a --tydb copy" $ do
        filter (Derive.standsFor "web")
          [ "web/index.html", "web/sub/app.js", "web/app.js~", "web/404", "web/.DS_Store", "web/.cache/kept.txt", "web/sub/.app.js.swp"
          , "web/page.tydb/data.mdb", "web/sub/page.tydb", "webs/index.html", "other.txt" ]
          `shouldBe` ["web/index.html", "web/sub/app.js", "web/app.js~", "web/404"]
        -- A path that is written in inputs is taken as it is written.
        filter (Derive.standsFor "web/.well-known") ["web/.well-known/acme.txt", "web/.well-known/.hidden"] `shouldBe` ["web/.well-known/acme.txt"]
        Derive.standsFor "data/.config" "data/.config" `shouldBe` True
        Derive.standsFor "src/page.tydb" "src/page.tydb/data.mdb" `shouldBe` True

    -- BuildSpec: parsing and update-in-place of Build.act (canonical layout)
    describe "BuildSpec" $ do
      let followsBuildAct fields = unlines
            [ "name = \"demo\""
            , "fingerprint = 0x1234abcd5678ef00"
            , "dependencies = {\"yang\": (" ++ fields ++ ")}"
            ]
          optionsBuildAct expr = unlines
            [ "name = \"demo\""
            , "fingerprint = 0x1234abcd5678ef00"
            , "# Application settings"
            , "build_options = " ++ expr
            , "# Keep this comment"
            ]
          optionsJSON opts = Ae.encode (Ae.object
            [ "name" Ae..= ("demo" :: String)
            , "fingerprint" Ae..= ("0x1234abcd5678ef00" :: String)
            , "build_options" Ae..= opts
            ])

      it "round-trips literal build options through JSON, rendering and updates" $ do
        let source = optionsBuildAct "{\"feature\": \"true\", \"label\": \"{{hello}} \\\"world\\\"\", \"empty\": \"\"}"
            expected = M.fromList [("feature", "true"), ("label", "{hello} \"world\""), ("empty", "")]
        case BuildSpec.parseBuildAct source of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            BuildSpec.build_options spec `shouldBe` expected
            let json = BuildSpec.encodeBuildSpecJSON spec
            Ae.eitherDecode' json `shouldBe` Right spec
            forM_ [Right (BuildSpec.renderBuildAct spec), BuildSpec.updateBuildActFromJSON source json] $ \result ->
              case result of
                Left err -> expectationFailure err
                Right rendered -> case BuildSpec.parseBuildAct rendered of
                  Left err -> expectationFailure err
                  Right (spec2,_,_) -> spec2 `shouldBe` spec

      it "decodes and round-trips escaped build option arguments" $ do
        let cases =
              [ ("\"C:\\\\tmp\\\\fleet\"", "C:\\tmp\\fleet")
              , ("r\"C:\\tmp\\fleet\"", "C:\\tmp\\fleet")
              , ("\"line\\n\\ttab\\rreturn\"", "line\n\ttab\rreturn")
              , ("\"\\a\\b\\f\\v\"", "\a\b\f\v")
              , ("\"\\x1fa\\177\"", "\x1f\&a\DEL")
              , ("\"\\x31a\"", "1a")
              , ("\"\\xc3\\xa5\"", "å")
              , ("\"\\u00e5\\U0001f30d\"", "å🌍")
              , ("\"å🌍\"", "å🌍")
              , ("'\\\"quoted\\\"'", "\"quoted\"")
              , ("r\"\\\"quoted\\\"\"", "\\\"quoted\\\"")
              , ("\"first\" \"second\"", "firstsecond")
              ]
        forM_ cases $ \(literal, expectedValue) -> do
          let source = optionsBuildAct ("{\"\\x6cabel\": " ++ literal ++ "}")
              expected = M.singleton "label" expectedValue
          case BuildSpec.parseBuildAct source of
            Left err -> expectationFailure (literal ++ ": " ++ err)
            Right (spec,_,_) -> do
              BuildSpec.build_options spec `shouldBe` expected
              Ae.eitherDecode' (optionsJSON expected) `shouldBe` Right spec
              forM_ [Right (BuildSpec.renderBuildAct spec), BuildSpec.updateBuildActFromJSON source (optionsJSON expected)] $ \result ->
                case result of
                  Left err -> expectationFailure err
                  Right rendered -> case BuildSpec.parseBuildAct rendered of
                    Left err -> expectationFailure (rendered ++ ": " ++ err)
                    Right (spec2,_,_) -> spec2 `shouldBe` spec

      it "defaults absent build options to an empty map" $ do
        let source = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n"
            json = "{\"name\":\"demo\",\"fingerprint\":\"0x1234abcd5678ef00\"}"
        case BuildSpec.parseBuildAct source of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            BuildSpec.build_options spec `shouldBe` M.empty
            BuildSpec.renderBuildAct spec `shouldSatisfy` (not . isInfixOf "build_options")
            Ae.eitherDecode' json `shouldBe` Right spec

      it "lets a cancel stop the parse of a Build.act" $ do
        -- The table is long enough that the parse still runs when the
        -- cancel arrives.  A parse that takes the cancel for a parse error
        -- ends with that error.
        let source = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n\nderived_modules = {\n"
                     ++ concat [ "    m" ++ show n ++ ": (function=gen.one),\n" | n <- [1 .. 20000 :: Int] ] ++ "}\n"
            failure text = either Just (const Nothing) (BuildSpec.parseBuildAct text)
        -- The first parse of a process warms up the parser.
        _ <- E.evaluate (failure "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n")
        started <- newEmptyMVar
        parse <- async (putMVar started () >> E.evaluate (failure source))
        takeMVar started
        threadDelay 100000
        cancel parse
        ended <- waitCatch parse
        case ended of
          Left e | Just AsyncCancelled <- E.fromException e -> return ()
          Left e                                            -> expectationFailure ("the parse ended with " ++ show e)
          Right result                                      -> expectationFailure ("the parse ended with " ++ show result)

      it "reads, renders and updates derived modules" $ do
        let source = unlines
              [ "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , "# The modules that functions return"
              , "derived_modules = {"
              , "    schema: ("
              , "        function=gen.rfcgen.schema,"
              , "        inputs=[\"gen/header.act\", \"yang/\", \"outer/x\", \"src/out/x\"],"
              , "        args=(strip=\"web/build\", braces=\"{{x}}\", depth=3, ratio=-1.5, flag=True, note=None,"
              , "              names=[\"a\", \"b\"], sizes={\"k\": 1})"
              , "    ),"
              , "    {fleetmgr, flotilla.layers}: (function=spec.modules),"
              , "    fleetmgr.webui_assets: (function=webui.gen.assets, inputs=[\"webui/build\"])"
              , "}"
              ]
            expected =
              [ BuildSpec.DerivedEntry (Set.singleton "schema") "gen.rfcgen.schema" ["gen/header.act", "yang/", "outer/x", "src/out/x"]
                  (M.fromList [ ("strip", Ae.String "web/build"), ("braces", Ae.String "{x}"), ("depth", Ae.Number 3), ("ratio", Ae.Number (-1.5))
                              , ("flag", Ae.Bool True), ("note", Ae.Null), ("names", Ae.toJSON ["a", "b" :: String])
                              , ("sizes", Ae.object [("k", Ae.Number 1)]) ])
              , BuildSpec.DerivedEntry (Set.fromList ["fleetmgr", "flotilla.layers"]) "spec.modules" [] M.empty
              , BuildSpec.DerivedEntry (Set.singleton "fleetmgr.webui_assets") "webui.gen.assets" ["webui/build"] M.empty
              ]
        case BuildSpec.parseBuildAct source of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            BuildSpec.derived_modules spec `shouldBe` expected
            let json = BuildSpec.encodeBuildSpecJSON spec
            Ae.eitherDecode' json `shouldBe` Right spec
            BuildSpec.renderBuildAct spec `shouldSatisfy` isInfixOf "    {\n        fleetmgr,\n        flotilla.layers\n    }: (\n        function=spec.modules\n    ),"
            BuildSpec.renderBuildAct spec `shouldSatisfy` isInfixOf "function=gen.rfcgen.schema"
            BuildSpec.renderBuildAct spec `shouldSatisfy` isInfixOf
              "args=(braces=\"{{x}}\", depth=3, flag=True, names=[\"a\", \"b\"], note=None, ratio=-1.5, sizes={\"k\": 1}, strip=\"web/build\")"
            forM_ [Right (BuildSpec.renderBuildAct spec), BuildSpec.updateBuildActFromJSON source json] $ \result ->
              case result of
                Left err -> expectationFailure err
                Right rendered -> case BuildSpec.parseBuildAct rendered of
                  Left err -> expectationFailure (rendered ++ ": " ++ err)
                  Right (spec2,_,_) -> spec2 `shouldBe` spec
            -- An update that does not mention the table keeps its entries,
            -- and the comment before it.
            case BuildSpec.updateBuildActFromJSON source "{\"build_options\":{\"feature\":\"true\"}}" of
              Left err -> expectationFailure err
              Right rendered -> do
                rendered `shouldSatisfy` isInfixOf "# The modules that functions return\nderived_modules = {\n    schema: ("
                fmap (\(s,_,_) -> BuildSpec.derived_modules s) (BuildSpec.parseBuildAct rendered) `shouldBe` Right expected
        -- The parser of a Build.act reads a text without .* as the parser
        -- of a module reads it.
        asBuildFile <- P.parseBuildFile source
        asModule <- P.parseModule (S.ModName []) "Build.act" source Nothing
        S.mbody asBuildFile `shouldBe` S.mbody asModule

      it "parses .* as an attribute in a Build.act and nowhere else" $ do
        let refused label parse = do
              result <- E.try parse :: IO (Either E.SomeException S.Module)
              case result of
                Left _  -> return ()
                Right m -> expectationFailure (label ++ " should not parse, got " ++ show (S.mbody m))
        -- The name * has the location of its one character, with or without
        -- spaces after it.
        forM_ ["x = a.b.*\n", "x = a.b.*   \n"] $ \text -> do
          m <- P.parseBuildFile text
          case S.mbody m of
            [S.Assign _ _ (S.Dot _ (S.Dot _ (S.Var _ (S.NoQ a)) b) star)] -> do
              map S.nstr [a, b, star] `shouldBe` ["a", "b", "*"]
              S.nloc star `shouldBe` Loc 8 9
            other -> expectationFailure ("Unexpected AST of " ++ show text ++ ": " ++ show other)
        forM_ ["x = a.**\n", "x = a.b*\n"] $ \text ->
          refused ("parseBuildFile " ++ show text) (P.parseBuildFile text)
        refused "parseModule \"x = a.*\"" (P.parseModule (S.ModName []) "m.act" "x = a.*\n" Nothing)
        refused "parseModuleSerial \"x = a.*\"" (P.parseModuleSerial (S.ModName []) "m.act" "x = a.*\n" Nothing)

      it "reads the module names of a derived module entry as a set" $ do
        let source names = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n\nderived_modules = {\n    " ++ names ++ ": (function=spec.modules)\n}\n"
            json names = BL.fromStrict (B8.pack ("{\"name\":\"demo\",\"fingerprint\":\"0x1234abcd5678ef00\",\"derived_modules\":[{\"names\":"
                                                 ++ names ++ ",\"function\":\"spec.modules\"}]}"))
            expected = [BuildSpec.DerivedEntry (Set.fromList ["fleetmgr", "flotilla.layers"]) "spec.modules" [] M.empty]
        -- The names are read the same on one line and on several, with and
        -- without a comma after the last name.
        forM_ [ "{fleetmgr, flotilla.layers}", "{flotilla.layers, fleetmgr}", "{fleetmgr, flotilla.layers,}"
              , "{\n        fleetmgr,\n        flotilla.layers\n    }", "{\n        flotilla.layers,\n        fleetmgr,\n    }" ] $ \names ->
          case BuildSpec.parseBuildAct (source names) of
            Left err -> expectationFailure err
            Right (spec,_,_) -> do
              BuildSpec.derived_modules spec `shouldBe` expected
              map BuildSpec.derivedLabel (BuildSpec.derived_modules spec) `shouldBe` ["fleetmgr"]
              BuildSpec.renderBuildAct spec `shouldSatisfy` isInfixOf "    {\n        fleetmgr,\n        flotilla.layers\n    }: ("
              BL.toStrict (BuildSpec.encodeBuildSpecJSON spec) `shouldSatisfy` B8.isInfixOf (B8.pack "[\"fleetmgr\",\"flotilla.layers\"]")
              Ae.eitherDecode' (json "[\"flotilla.layers\",\"fleetmgr\"]") `shouldBe` Right spec
        case Ae.eitherDecode' (json "[\"fleetmgr\",\"fleetmgr\"]") :: Either String BuildSpec.BuildSpec of
          Left err -> err `shouldSatisfy` isInfixOf "the entry fleetmgr names the module fleetmgr twice"
          Right _  -> expectationFailure "a name twice in one entry should be rejected"

      it "writes the names of a derived module entry one per line" $ do
        let header = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n"
            twelve = [ "adapters.platform_" ++ show i | i <- [10 .. 20 :: Int] ] ++ ["server_yang"]
            entries =
              [ BuildSpec.DerivedEntry (Set.singleton "schema") "gen.schema" ["gen/header.act"] M.empty
              , BuildSpec.DerivedEntry (Set.fromList ["tables", "layers.base"]) "gen.modules" [] M.empty
              , BuildSpec.DerivedEntry (Set.fromList twelve) "gen_adata.modules" [] M.empty
              ]
            table = unlines $
              [ "derived_modules = {"
              , "    schema: ("
              , "        function=gen.schema,"
              , "        inputs=[\"gen/header.act\"]"
              , "    ),"
              , "    {"
              , "        layers.base,"
              , "        tables"
              , "    }: ("
              , "        function=gen.modules"
              , "    ),"
              , "    {"
              ] ++ map (\name -> "        " ++ name ++ ",") (init twelve) ++
              [ "        server_yang"
              , "    }: ("
              , "        function=gen_adata.modules"
              , "    )"
              , "}"
              ]
            patch = Ae.encode (Ae.object [("derived_modules", Ae.toJSON entries)])
        -- acton spec update writes the table of its JSON.  The text is the
        -- same in a Build.act that has no table, in one with an empty table
        -- and in one whose table has other entries.
        forM_ ["", "derived_modules = {\n}\n", "derived_modules = {\n    {tables, schema}: (function=gen.old)\n}\n"] $ \old ->
          case BuildSpec.updateBuildActFromJSON (header ++ old) patch of
            Left err -> expectationFailure err
            Right written -> do
              written `shouldBe` header ++ table
              case BuildSpec.parseBuildAct written of
                Left err -> expectationFailure err
                Right (spec,_,_) -> do
                  BuildSpec.derived_modules spec `shouldBe` entries
                  BuildSpec.renderBuildAct spec `shouldSatisfy` isInfixOf table
                  -- A command such as acton pkg remove reads Build.act and
                  -- writes it from the JSON of what it read, which leaves
                  -- the table as it is.
                  BuildSpec.updateBuildActFromJSON written (BuildSpec.encodeBuildSpecJSON spec) `shouldBe` Right written

      it "reads names that end with .*" $ do
        let source = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n\nderived_modules = {\n    {tables, layers.*}: (function=gen.modules)\n}\n"
            expected = BuildSpec.DerivedEntry (Set.fromList ["layers.*", "tables"]) "gen.modules" [] M.empty
        case BuildSpec.parseBuildAct source of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            BuildSpec.derived_modules spec `shouldBe` [expected]
            BuildSpec.derivedLabel expected `shouldBe` "layers.*"
            BuildSpec.derivedFileLabel expected `shouldBe` "layers.all"
            BuildSpec.derivedModules expected `shouldBe` Set.singleton "tables"
            BuildSpec.derivedBelow expected `shouldBe` ["layers"]
            BuildSpec.renderBuildAct spec `shouldSatisfy` isInfixOf "    {\n        layers.*,\n        tables\n    }: ("
            let json = BuildSpec.encodeBuildSpecJSON spec
            BL.toStrict json `shouldSatisfy` B8.isInfixOf (B8.pack "\"names\":[\"layers.*\",\"tables\"]")
            Ae.eitherDecode' json `shouldBe` Right spec
            forM_ [Right (BuildSpec.renderBuildAct spec), BuildSpec.updateBuildActFromJSON source json] $ \result ->
              case result of
                Left err -> expectationFailure err
                Right rendered -> case BuildSpec.parseBuildAct rendered of
                  Left err -> expectationFailure (rendered ++ ": " ++ err)
                  Right (spec2,_,_) -> spec2 `shouldBe` spec

      it "accepts a module name next to the same name with .*" $ do
        let header = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n\n"
            names expr = fmap (\(spec,_,_) -> map (Set.toList . BuildSpec.derivedNames) (BuildSpec.derived_modules spec))
                              (BuildSpec.parseBuildAct (header ++ "derived_modules = " ++ expr ++ "\n"))
        names "{{a.b, a.b.*}: (function=gen.modules)}" `shouldBe` Right [["a.b", "a.b.*"]]
        names "{a.b: (function=gen.one), a.b.*: (function=gen.modules)}" `shouldBe` Right [["a.b"], ["a.b.*"]]
        names "{a.b.*: (function=gen.modules), a.bc.*: (function=gen.modules)}" `shouldBe` Right [["a.b.*"], ["a.bc.*"]]
        -- A part in quotes is the part without quotes.
        names "{devices.\"X1\": (function=gen.one)}" `shouldBe` Right [["devices.X1"]]

      it "derivedCovers goes by the parts of a name" $ do
        let entry = BuildSpec.DerivedEntry (Set.fromList ["a.b.*", "t"]) "gen.modules" [] M.empty
        filter (BuildSpec.derivedCovers entry) ["a.b.c", "a.b.c.d", "t", "a.b", "a.bc", "a", "t.x"] `shouldBe` ["a.b.c", "a.b.c.d", "t"]

      it "defaults absent derived modules to no entries" $ do
        let source = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n"
        case BuildSpec.parseBuildAct source of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            BuildSpec.derived_modules spec `shouldBe` []
            BuildSpec.renderBuildAct spec `shouldSatisfy` (not . isInfixOf "derived_modules")
            Ae.eitherDecode' "{\"name\":\"demo\",\"fingerprint\":\"0x1234abcd5678ef00\"}" `shouldBe` Right spec

      it "rejects derived modules that are not written as the table expects" $ do
        let cases =
              [ ("{\"schema\": (function=gen.schema)}", "to the left of its colon an entry has a name, or several names in braces")
              , ("{schema: (function=\"gen.schema\")}", "function of the entry schema is a module name followed by the function's name, written without quotes")
              , ("{schema: (function=schema)}", "for example function=gen.schema, found schema")
              , ("{schema: (inputs=[\"a\"])}", "the entry schema has no function")
              , ("{schema: (function=gen.schema, outputs=[\"a\"])}", "has the unknown field outputs")
              , ("{schema: (function=gen.schema, inputs=\"a\")}", "inputs of the entry schema must be a list of plain string literals")
              , ("{schema: (function=gen.schema, inputs=[\"/etc/passwd\"])}", "must be a relative path inside the project")
              , ("{schema: (function=gen.schema, inputs=[\"a/../../b\"])}", "must be a relative path inside the project")
              , ("{schema: (function=gen.schema, args={\"a\": 1})}", "args of the entry schema are the keyword arguments of its function")
              , ("{schema: (function=gen.schema, args=(a=b))}", "the argument a of the entry schema must be a literal")
              , ("{schema: (function=gen.schema, args=(a=[f(1)]))}", "the argument a of the entry schema must be a literal")
              , ("{schema: (function=gen.schema, args=(a={1: 2}))}", "the argument a of the entry schema must be a literal")
              , ("{schema: (function=gen.schema, args=(a=-\"x\"))}", "the argument a of the entry schema must be a literal")
              , ("{schema: (function=gen.schema), {other, schema}: (function=gen.schema)}", "two entries name the module schema")
              , ("{{schema, other, schema}: (function=gen.schema)}", "the entry {other, schema} names the module schema twice")
              , ("{(schema, other): (function=gen.schema)}", "to the left of its colon an entry has a name, or several names in braces")
              , ("{(schema): (function=gen.schema)}", "to the left of its colon an entry has a name, or several names in braces")
              , ("{{schema, *other}: (function=gen.schema)}", "to the left of its colon an entry has a name, or several names in braces")
              , ("{f(x): (function=gen.schema)}", "to the left of its colon an entry has a name, or several names in braces")
              , ("{schema: gen.schema}", "the entry schema must be written as (function=..., inputs=[...], args=(...))")
              , ("{schema: (gen.schema, inputs=[\"a\"])}", "the entry schema must be written as (function=..., inputs=[...], args=(...))")
              , ("{**other}", "an entry must be written as name: (function=...)")
              , ("{schema: (function=gen.schema, inputs=[\"a\", b])}", "inputs of the entry schema must be a list of plain string literals")
              , ("{schema: (function=gen.schema, inputs=[\"./a\"])}", "must be a relative path inside the project")
              , ("{schema: (function=gen.schema, inputs=[\"a\\\\b\"])}", "must be a relative path inside the project")
              , ("{schema: (function=gen.schema, inputs=[\"\"])}", "must be a relative path inside the project")
              , ("{schema: (function=gen.schema, inputs=[\"out/x\"])}", "the input path \"out/x\" of the entry schema is in out, which a build writes and which is not committed")
              , ("{schema: (function=gen.schema, inputs=[\"out/é\"])}", "the input path \"out/é\" of the entry schema is in out, which a build writes and which is not committed")
              , ("{schema: (function=gen.schema, inputs=[\"out\"])}", "is in out, which a build writes and which is not committed")
              , ("{schema: (function=gen.schema, inputs=[\"out//derived/\"])}", "is in out, which a build writes and which is not committed")
              , ("[schema]", "expected a dict of entries")
              , ("{layers.\"*\": (function=gen.modules)}", "to the left of its colon an entry has a name, or several names in braces, written without quotes: "
                                                          ++ "a module name such as schema, or a name such as layers.* for every module below layers. "
                                                          ++ "For example schema: (function=gen.schema) or {tables, layers.*}: (function=gen.modules)")
              , ("{a.\"b.c\": (function=gen.schema)}", "to the left of its colon an entry has a name, or several names in braces")
              , ("{a.\"b c\": (function=gen.schema)}", "to the left of its colon an entry has a name, or several names in braces")
              , ("{layers.*.types: (function=gen.modules)}", "\"layers.*.types\" is not a name of an entry: a * is written only as the .* at the end of a name, "
                                                             ++ "as in layers.* for every module below layers")
              , ("{layers.*.*: (function=gen.modules)}", "\"layers.*.*\" is not a name of an entry")
              , ("{schema: (function=gen.*)}", "function of the entry schema must be a module name followed by the function's name, found \"gen.*\"")
              , ("{{layers.*, layers.*}: (function=gen.modules)}", "the entry layers.* names the modules below layers twice")
              , ("{{layers.*, layers.base}: (function=gen.modules)}",
                 "the entry {layers.*, layers.base} names the module layers.base twice: layers.* stands for every module below layers, at any depth")
              , ("{{layers.*, layers.core.*}: (function=gen.modules)}",
                 "the entry {layers.*, layers.core.*} names the modules below layers.core twice: layers.* stands for every module below layers, at any depth")
              , ("{layers.*: (function=gen.modules), layers.core.types: (function=gen.schema)}",
                 "two entries name the module layers.core.types: layers.* stands for every module below layers, at any depth")
              , ("{layers.core.*: (function=gen.modules), layers.*: (function=gen.modules)}",
                 "two entries name the modules below layers.core: layers.* stands for every module below layers, at any depth")
              , ("{layers.*: (function=gen.modules), {other, layers.*}: (function=gen.modules)}", "two entries name the modules below layers")
              , ("{a.*: (function=gen.modules), a.all: (function=gen.schema)}", "two entries name the module a.all")
              , ("{Layers.base: (function=gen.schema), layers.*: (function=gen.modules)}",
                 "the names Layers.base and layers.* start with Layers and layers, which differ only in the case of letters. "
                 ++ "A file system that ignores the case of letters has one file or directory for both.")
              , ("{Foo: (function=gen.schema), foo: (function=gen.schema)}", "the names Foo and foo start with Foo and foo, which differ only in the case of letters")
              , ("{{p.Foo.x, p.foo.*}: (function=gen.modules)}", "the names p.Foo.x and p.foo.* start with p.Foo and p.foo, which differ only in the case of letters")
              ]
            header = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n\n"
        forM_ cases $ \(expr, expected) ->
          case BuildSpec.parseBuildAct (header ++ "derived_modules = " ++ expr ++ "\n") of
            Left err -> do
              err `shouldSatisfy` isInfixOf expected
              err `shouldSatisfy` isInfixOf "at line 4"
            Right _ -> expectationFailure (expr ++ " should be rejected")
        -- A message about an entry gives the line of the entry.
        case BuildSpec.parseBuildAct (header ++ "derived_modules = {\n    schema: (function=gen.schema),\n    other: (inputs=[\"a\"])\n}\n") of
          Left err -> err `shouldSatisfy` isInfixOf "at line 6: the entry other has no function"
          Right _  -> expectationFailure "an entry without a function should be rejected"
        -- These checks can fail only for an entry that is read from JSON.
        let decodeEntry entry = Ae.eitherDecode' (BL.fromStrict (B8.pack
              ("{\"name\":\"demo\",\"fingerprint\":\"0x1234abcd5678ef00\",\"derived_modules\":[" ++ entry ++ "]}"))) :: Either String BuildSpec.BuildSpec
        forM_ [ ("{\"names\":[],\"function\":\"gen.schema\"}", "an entry has at least one name")
              , ("{\"names\":[\"a/b\"],\"function\":\"gen.schema\"}", "\"a/b\" is not a module name")
              , ("{\"names\":[\"*\"],\"function\":\"gen.schema\"}", "\"*\" is not a name of an entry")
              , ("{\"names\":[\"a*\"],\"function\":\"gen.schema\"}", "\"a*\" is not a name of an entry")
              , ("{\"names\":[\".*\"],\"function\":\"gen.schema\"}", "\".*\" is not a name of an entry")
                -- The names of an entry are in its field names, and in no other field.
              , ("{\"modules\":[\"schema\"],\"function\":\"gen.schema\"}", "names")
              , ("{\"names\":[\"schema\"],\"modules\":[\"schema\"],\"function\":\"gen.schema\"}", "the entry schema has the unknown field modules")
              , ("{\"names\":[\"schema\"],\"function\":\"schema\"}", "function of the entry schema must be a module name followed by the function's name, found \"schema\"")
              , ("{\"names\":[\"schema\"],\"function\":\"gen.schema\",\"args\":{\"a-b\":1}}", "the argument name \"a-b\" of the entry schema is not a parameter name")
              , ("{\"names\":[\"schema\"],\"function\":\"gen.schema\",\"output\":\"x\"}", "the entry schema has the unknown field output. The fields are function, inputs and args")
              , ("{\"names\":[\"schema\"],\"function\":\"gen.schema\",\"inputs\":[\"out/x\"]}", "the input path \"out/x\" of the entry schema is in out")
              ] $ \(entry, expected) ->
          case decodeEntry entry of
            Left err -> err `shouldSatisfy` isInfixOf expected
            Right _  -> expectationFailure (entry ++ " should be rejected")

      it "reads, renders and updates generators" $ do
        let source = unlines
              [ "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , "# What acton generate runs"
              , "generators = {"
              , "    \"webui\": ("
              , "        actor=tools.webui,"
              , "        description=\"Build the web UI with npm\","
              , "        inputs=[\"webui/src/\", \"webui/static/\", \"webui/package.json\","
              , "                \"webui/package-lock.json\", \"webui/vite.config.ts\", \"webui/tsconfig.json\"],"
              , "        outputs=[\"webui/build/\"]"
              , "    ),"
              , "    \"db_messages\": ("
              , "        actor=tools.protocol.messages,"
              , "        inputs=[\"failure_detector/db_messages.proto\"],"
              , "        outputs=[\"failure_detector/db_messages.pb-c.c\", \"failure_detector/db_messages.pb-c.h\"]"
              , "    ),"
              , "    \"spec\": ("
              , "        actor=stratoweave.spec.write,"
              , "        inputs=[\"spec/yang/\"],"
              , "        outputs=[\"src/sorespo/sysspec.act\", \"src/sorespo/layers/\", \"src/sorespo/devices/\"]"
              , "    ),"
              , "    \"rfc7950\": (actor=tools.fetch_rfc, outputs=[\"gen/rfc7950.txt\"])"
              , "}"
              ]
            expected = M.fromList
              [ ("webui", BuildSpec.Generator "tools.webui" (Just "Build the web UI with npm")
                  ["webui/src/", "webui/static/", "webui/package.json", "webui/package-lock.json", "webui/vite.config.ts", "webui/tsconfig.json"]
                  ["webui/build/"])
              , ("db_messages", BuildSpec.Generator "tools.protocol.messages" Nothing
                  ["failure_detector/db_messages.proto"]
                  ["failure_detector/db_messages.pb-c.c", "failure_detector/db_messages.pb-c.h"])
              , ("spec", BuildSpec.Generator "stratoweave.spec.write" Nothing
                  ["spec/yang/"]
                  ["src/sorespo/sysspec.act", "src/sorespo/layers/", "src/sorespo/devices/"])
              , ("rfc7950", BuildSpec.Generator "tools.fetch_rfc" Nothing [] ["gen/rfc7950.txt"])
              ]
            parsedGenerators = fmap (\(s,_,_) -> BuildSpec.generators s) . BuildSpec.parseBuildAct
        case BuildSpec.parseBuildAct source of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            BuildSpec.generators spec `shouldBe` expected
            let json = BuildSpec.encodeBuildSpecJSON spec
            BL.toStrict json `shouldSatisfy` B8.isInfixOf (B8.pack "\"rfc7950\":{\"actor\":\"tools.fetch_rfc\",")
            Ae.eitherDecode' json `shouldBe` Right spec
            -- A generator is written with its actor as a name, and without
            -- inputs when it has none.
            BuildSpec.renderBuildAct spec `shouldSatisfy` isInfixOf
              "  \"rfc7950\": (\n        actor=tools.fetch_rfc,\n        outputs=[\"gen/rfc7950.txt\"]\n    ),"
            BuildSpec.renderBuildAct spec `shouldSatisfy` isInfixOf
              "  \"spec\": (\n        actor=stratoweave.spec.write,\n        inputs=[\"spec/yang/\"],\n        outputs=["
            BuildSpec.renderBuildAct spec `shouldSatisfy` isInfixOf
              "  \"webui\": (\n        actor=tools.webui,\n        description=\"Build the web UI with npm\",\n        inputs=["
            forM_ [Right (BuildSpec.renderBuildAct spec), BuildSpec.updateBuildActFromJSON source json] $ \result ->
              case result of
                Left err -> expectationFailure err
                Right rendered -> case BuildSpec.parseBuildAct rendered of
                  Left err -> expectationFailure (rendered ++ ": " ++ err)
                  Right (spec2,_,_) -> spec2 `shouldBe` spec
            -- An update that does not mention the table keeps its
            -- generators, and the comment before it.
            case BuildSpec.updateBuildActFromJSON source "{\"build_options\":{\"feature\":\"true\"}}" of
              Left err -> expectationFailure err
              Right rendered -> do
                rendered `shouldSatisfy` isInfixOf "# What acton generate runs\ngenerators = {\n    \"db_messages\": ("
                parsedGenerators rendered `shouldBe` Right expected
            -- An update with the table replaces its generators.
            case BuildSpec.updateBuildActFromJSON source "{\"generators\":{\"docs\":{\"actor\":\"tools.docs\",\"outputs\":[\"docs/api/\"]}}}" of
              Left err -> expectationFailure err
              Right rendered -> do
                rendered `shouldSatisfy` isInfixOf "# What acton generate runs\ngenerators = {\n    \"docs\": ("
                parsedGenerators rendered `shouldBe` Right (M.singleton "docs" (BuildSpec.Generator "tools.docs" Nothing [] ["docs/api/"]))
        -- An update of a Build.act without the table adds it.
        case BuildSpec.updateBuildActFromJSON "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n# Tail\n"
               "{\"generators\":{\"docs\":{\"actor\":\"tools.docs\",\"inputs\":[\"docs/src/\"],\"outputs\":[\"docs/api/\"]}}}" of
          Left err -> expectationFailure err
          Right rendered -> parsedGenerators rendered `shouldBe` Right (M.singleton "docs" (BuildSpec.Generator "tools.docs" Nothing ["docs/src/"] ["docs/api/"]))

      it "reads the paths of a generator back as they were rendered" $ do
        -- A space, a quote, a brace, a dollar sign, a star and characters
        -- outside ASCII.
        let generator = BuildSpec.Generator "tools.lists" (Just "Lists \"a\" {b} \\ å🌍") ["in put/", "data/{a}.txt", "å🌍/$x*"] ["gen/a \"b\".txt"]
            source = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\ngenerators = {\"old\": (actor=tools.old, outputs=[\"gen/\"])}\n"
        case BuildSpec.parseBuildAct source of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            let changed = spec { BuildSpec.generators = M.singleton "lists-1" generator }
                json = BuildSpec.encodeBuildSpecJSON changed
            Ae.eitherDecode' json `shouldBe` Right changed
            BuildSpec.renderBuildAct changed `shouldSatisfy` isInfixOf "inputs=[\"in put/\", \"data/{{a}}.txt\", \"å🌍/$x*\"]"
            BuildSpec.renderBuildAct changed `shouldSatisfy` isInfixOf "description=\"Lists \\\"a\\\" {{b}} \\\\ å🌍\""
            forM_ [Right (BuildSpec.renderBuildAct changed), BuildSpec.updateBuildActFromJSON source json] $ \result ->
              case result of
                Left err -> expectationFailure err
                Right rendered -> case BuildSpec.parseBuildAct rendered of
                  Left err -> expectationFailure (rendered ++ ": " ++ err)
                  Right (spec2,_,_) -> spec2 `shouldBe` changed

      it "defaults absent generators to an empty map" $ do
        let header = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n"
        forM_ [header, header ++ "generators = {}\n"] $ \source ->
          case BuildSpec.parseBuildAct source of
            Left err -> expectationFailure err
            Right (spec,_,_) -> do
              BuildSpec.generators spec `shouldBe` M.empty
              BuildSpec.renderBuildAct spec `shouldSatisfy` (not . isInfixOf "generators")
              Ae.eitherDecode' "{\"name\":\"demo\",\"fingerprint\":\"0x1234abcd5678ef00\"}" `shouldBe` Right spec

      it "rejects generators that are not written as the table expects" $ do
        let fields rest = "(actor=tools.webui" ++ concatMap (", " ++) rest ++ ")"
            webui rest = "{\"webui\": " ++ fields rest ++ "}"
            ok = fields ["outputs=[\"web/\"]"]
            notWritten = "the generator webui must be written as (actor=..., outputs=[...]), with description=\"...\" and inputs=[...] when it has them"
            unknown field = "the generator webui has the unknown field " ++ field ++ ". The fields are actor, description, outputs and inputs"
            actorForm found = "actor of the generator webui is a module name followed by the actor's name, written without quotes, "
                              ++ "for example actor=tools.webui, found " ++ found
            noOutputs = "the generator webui has no outputs. A generator names the files that its actor writes"
            notInside p = "the path " ++ show p ++ " of the generator webui must be a relative path inside the project, using / and without . or .. components"
            inOut p = "the path " ++ show p ++ " of the generator webui is in out, which a build writes and which is not committed"
            cases =
              [ ("[\"webui\"]", "expected a dict of generators, for example {\"webui\": (actor=tools.webui, outputs=[\"webui/build/\"])}")
              , ("{**other}", "expected a dict of generators")
              , ("{webui: " ++ ok ++ "}", "to the left of its colon an entry has the name of the generator, written as a string, for example \"webui\", found webui")
              , ("{\"web{x}\": " ++ ok ++ "}", "to the left of its colon an entry has the name of the generator, written as a string")
              , ("{\"web ui\": " ++ ok ++ "}", "\"web ui\" is not a name of a generator. A name starts with an ASCII letter or an underscore and has only ASCII letters, digits, underscores and hyphens")
              , ("{\"1st\": " ++ ok ++ "}", "\"1st\" is not a name of a generator")
              , ("{\"web.ui\": " ++ ok ++ "}", "\"web.ui\" is not a name of a generator")
              , ("{\"\": " ++ ok ++ "}", "\"\" is not a name of a generator")
                -- A message shows a name and a path as Build.act has them.
              , ("{\"wébui\": " ++ ok ++ "}", "\"wébui\" is not a name of a generator")
              , (webui ["outputs=[\"out/données\"]"], "the path \"out/données\" of the generator webui is in out")
              , ("{\"webui\": " ++ ok ++ ", \"webui\": " ++ fields ["outputs=[\"other/\"]"] ++ "}", "the generator webui is in the table twice")
              , ("{\"webui\": tools.webui}", notWritten)
              , ("{\"webui\": (tools.webui, outputs=[\"web/\"])}", notWritten)
              , ("{\"webui\": \"tools.webui\"}", notWritten)
              , (webui ["outputs=[\"web/\"]", "commands=[[\"npm\", \"run\", \"build\"]]"], unknown "commands")
              , (webui ["outputs=[\"web/\"]", "function=gen.schema"], unknown "function" ++ ". A function that returns the source of a module belongs to an entry of derived_modules")
              , (webui ["outputs=[\"web/\"]", "args=(a=1)"], unknown "args" ++ ". A function that returns the source of a module belongs to an entry of derived_modules")
              , (webui ["outputs=[\"web/\"]", "actor=tools.other"], "the generator webui has the field actor twice")
              , (webui ["outputs=[\"web/\"]", "**more"], "the generator webui has **more. Each field is written as name=value")
              , ("{\"webui\": (outputs=[\"web/\"])}", "the generator webui has no actor")
              , ("{\"webui\": (actor=\"tools.webui\", outputs=[\"web/\"])}", actorForm "\"tools.webui\"")
              , ("{\"webui\": (actor=tools.webui(), outputs=[\"web/\"])}", actorForm "tools.webui()")
              , ("{\"webui\": (actor=[tools.webui], outputs=[\"web/\"])}", actorForm "[tools.webui]")
              , ("{\"webui\": (actor=webui, outputs=[\"web/\"])}", "actor of the generator webui must be a module name followed by the actor's name, found \"webui\"")
              , ("{\"webui\": (actor=tools.*, outputs=[\"web/\"])}", "actor of the generator webui must be a module name followed by the actor's name, found \"tools.*\"")
              , (webui ["outputs=[\"web/\"]", "description=web"], "description of the generator webui must be a plain string literal")
              , (webui ["outputs=[\"web/\"]", "description=[\"web\"]"], "description of the generator webui must be a plain string literal")
              , (webui ["outputs=[\"web/\"]", "description=\"{web}\""], "description of the generator webui must be a plain string literal")
              , (webui ["outputs=[\"web/\"]", "description=\"two\\nlines\""],
                 "description of the generator webui is one line, which the help of acton build shows next to the name")
              , (webui [], noOutputs)
              , (webui ["outputs=[]"], noOutputs)
              , (webui ["outputs=\"web/\""], "outputs of the generator webui must be a list of plain string literals")
              , (webui ["outputs=[\"web/\", web]"], "outputs of the generator webui must be a list of plain string literals")
              , (webui ["outputs=[\"web/\"]", "inputs=\"src/\""], "inputs of the generator webui must be a list of plain string literals")
              , (webui ["outputs=[\"web/\"]", "inputs=[\"{src}\"]"], "inputs of the generator webui must be a list of plain string literals")
              , (webui ["outputs=[\"web/\"]", "inputs=[\"/etc/hosts\"]"], notInside "/etc/hosts")
              , (webui ["outputs=[\"web/\"]", "inputs=[\"a/../../b\"]"], notInside "a/../../b")
              , (webui ["outputs=[\"./web\"]"], notInside "./web")
              , (webui ["outputs=[\"a\\\\b\"]"], notInside "a\\b")
              , (webui ["outputs=[\"\"]"], notInside "")
              , (webui ["outputs=[\"out/bin/app\"]"], inOut "out/bin/app")
              , (webui ["outputs=[\"web/\"]", "inputs=[\"out\"]"], inOut "out")
              , (webui ["outputs=[\"web/\"]", "inputs=[\"out/\"]"], inOut "out/")
              , (webui ["outputs=[\"generate.json\"]"], "the path \"generate.json\" of the generator webui is a name that acton keeps for a file of its own")
              , (webui ["outputs=[\"web/\"]", "inputs=[\"generate.json\"]"], "the path \"generate.json\" of the generator webui is a name that acton keeps for a file of its own")
              , (webui ["inputs=[\"webui/\"]", "outputs=[\"webui/build/\"]"],
                 "the generator webui names \"webui/\" as an input and \"webui/build/\" as an output, and one is inside the other. "
                 ++ "Name as inputs the files and directories that the actor reads and does not write")
              , (webui ["inputs=[\"src/\", \"web/build/index.html\"]", "outputs=[\"web/build\"]"],
                 "the generator webui names \"web/build/index.html\" as an input and \"web/build\" as an output, and one is inside the other.")
              , (webui ["inputs=[\"web/build\"]", "outputs=[\"web/build/\"]"],
                 "the generator webui names \"web/build\" as an input and \"web/build/\" as an output, and they are one path.")
              , ("{\"a\": " ++ fields ["outputs=[\"gen/\"]"] ++ ", \"b\": " ++ fields ["outputs=[\"gen/x.c\"]"] ++ "}",
                 "the generators a and b both write \"gen/x.c\": a names the output path \"gen/\" and b names \"gen/x.c\". An output path belongs to one generator")
              , ("{\"b\": " ++ fields ["outputs=[\"gen/x.c\"]"] ++ ", \"a\": " ++ fields ["outputs=[\"other/\", \"gen\"]"] ++ "}",
                 "the generators a and b both write \"gen/x.c\": a names the output path \"gen\" and b names \"gen/x.c\".")
              , ("{\"a\": " ++ fields ["outputs=[\"gen\"]"] ++ ", \"b\": " ++ fields ["outputs=[\"gen/\"]"] ++ "}",
                 "the generators a and b both write \"gen\": a names the output path \"gen\" and b names \"gen/\".")
              , ("{\"a\": " ++ fields ["inputs=[\"x/\"]", "outputs=[\"y/\"]"] ++ ", \"b\": " ++ fields ["inputs=[\"y/\"]", "outputs=[\"x/\"]"] ++ "}",
                 "the generators a and b read each other's output: a reads \"x/\", which b writes, and b reads \"y/\", which a writes")
              ]
            header = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n\n"
        forM_ cases $ \(expr, expected) ->
          case BuildSpec.parseBuildAct (header ++ "generators = " ++ expr ++ "\n") of
            Left err -> err `shouldSatisfy` isInfixOf ("Invalid generators at line 4: " ++ expected)
            Right _  -> expectationFailure (expr ++ " should be rejected")
        -- A message about one generator gives the line of its entry, and a
        -- message about two gives the line of the table.
        let table second = header ++ "generators = {\n    \"first\": " ++ fields ["outputs=[\"gen/\"]"] ++ ",\n    \"second\": " ++ second ++ "\n}\n"
        forM_ [ ("(actor=tools.second)", "at line 6: the generator second has no outputs")
              , (fields ["outputs=[\"gen/x.c\"]"], "at line 4: the generators first and second both write \"gen/x.c\"")
              ] $ \(second, expected) ->
          case BuildSpec.parseBuildAct (table second) of
            Left err -> err `shouldSatisfy` isInfixOf expected
            Right _  -> expectationFailure (second ++ " should be rejected")
        -- A path that starts with the letters of out, or has out below
        -- another directory, is not in out.
        fmap (\(s,_,_) -> M.keys (BuildSpec.generators s))
             (BuildSpec.parseBuildAct (header ++ "generators = " ++ webui ["inputs=[\"output/\", \"spec/out/bin/gen\"]", "outputs=[\"outer\", \"web/generate.json\"]"] ++ "\n"))
          `shouldBe` Right ["webui"]
        -- The same checks hold for generators that are read from JSON.
        let decodeGenerators gens = Ae.eitherDecode' (BL.fromStrict (B8.pack
              ("{\"name\":\"demo\",\"fingerprint\":\"0x1234abcd5678ef00\",\"generators\":" ++ gens ++ "}"))) :: Either String BuildSpec.BuildSpec
        forM_ [ ("{\"webui\":{\"outputs\":[\"web/\"]}}", "the generator webui has no actor")
              , ("{\"webui\":{\"actor\":\"tools.webui\"}}", "the generator webui has no outputs")
              , ("{\"webui\":{\"actor\":\"webui\",\"outputs\":[\"web/\"]}}", "actor of the generator webui must be a module name followed by the actor's name, found \"webui\"")
              , ("{\"webui\":{\"actor\":\"tools/webui.x\",\"outputs\":[\"web/\"]}}", "actor of the generator webui must be a module name followed by the actor's name")
              , ("{\"webui\":{\"actor\":\"tools.webui\",\"outputs\":[\"web/\"],\"commands\":[]}}", "the generator webui has the unknown field commands")
              , ("{\"webui\":{\"actor\":\"tools.webui\",\"outputs\":[\"web/\"],\"description\":\"a\\nb\"}}", "description of the generator webui is one line")
              , ("{\"webui\":{\"actor\":\"tools.webui\",\"outputs\":[\"web/\"],\"description\":1}}", "description")
              , ("{\"web ui\":{\"actor\":\"tools.webui\",\"outputs\":[\"web/\"]}}", "\"web ui\" is not a name of a generator")
              , ("{\"webui\":{\"actor\":\"tools.webui\",\"outputs\":[\"../web\"]}}", "the path \"../web\" of the generator webui must be a relative path inside the project")
              , ("{\"webui\":{\"actor\":\"tools.webui\",\"outputs\":[\"web/\"],\"inputs\":[\"out\"]}}", "the path \"out\" of the generator webui is in out")
              , ("{\"a\":{\"actor\":\"t.a\",\"outputs\":[\"gen/\"]},\"b\":{\"actor\":\"t.b\",\"outputs\":[\"gen/x.c\"]}}", "the generators a and b both write \"gen/x.c\"")
              , ("{\"a\":{\"actor\":\"t.a\",\"inputs\":[\"x/\"],\"outputs\":[\"y/\"]},\"b\":{\"actor\":\"t.b\",\"inputs\":[\"y/\"],\"outputs\":[\"x/\"]}}",
                 "the generators a and b read each other's output")
              , ("[\"webui\"]", "generators")
              , ("{\"webui\":{\"actor\":[\"tools.webui\"],\"outputs\":[\"web/\"]}}", "actor")
              ] $ \(gens, expected) ->
          case decodeGenerators gens of
            Left err -> err `shouldSatisfy` isInfixOf expected
            Right _  -> expectationFailure (gens ++ " should be rejected")
        -- An update of Build.act from JSON makes the same checks.
        case BuildSpec.updateBuildActFromJSON header "{\"generators\":{\"webui\":{\"actor\":\"tools.webui\"}}}" of
          Left err -> err `shouldSatisfy` isInfixOf "the generator webui has no outputs"
          Right _  -> expectationFailure "an update with a generator without outputs should be rejected"

      it "orders generators by what they read and by name" $ do
        let generator ins outs = BuildSpec.Generator "tools.make" Nothing ins outs
            order = BuildSpec.generatorOrder . M.fromList
        order [] `shouldBe` Right []
        -- Generators that do not read from each other run by name.
        order [("b", generator [] ["b/"]), ("c", generator ["src/"] ["c/"]), ("a", generator ["src/"] ["a/"])] `shouldBe` Right ["a", "b", "c"]
        -- A generator runs after the one that it reads from, although its
        -- name sorts first.
        order [("a", generator ["x/"] ["a/"]), ("b", generator [] ["x/"])] `shouldBe` Right ["b", "a"]
        order [("a", generator ["c/"] ["a/"]), ("b", generator [] ["b/"]), ("c", generator [] ["c/"])] `shouldBe` Right ["b", "c", "a"]
        order [("a", generator ["b/"] ["a/"]), ("b", generator ["c/"] ["b/"]), ("c", generator [] ["c/"])] `shouldBe` Right ["c", "b", "a"]
        -- An input path inside an output path, and an output path inside an
        -- input path.
        order [("a", generator ["web/build/js/"] ["a/"]), ("b", generator [] ["web/build"])] `shouldBe` Right ["b", "a"]
        order [("a", generator ["web/"] ["a/"]), ("b", generator [] ["web/build/"])] `shouldBe` Right ["b", "a"]
        -- web/builder is not inside web/build.
        order [("a", generator ["web/builder"] ["a/"]), ("b", generator [] ["web/build"])] `shouldBe` Right ["a", "b"]
        order [("a", generator ["x/"] ["y/"]), ("b", generator ["y/"] ["x/"])]
          `shouldBe` Left "the generators a and b read each other's output: a reads \"x/\", which b writes, and b reads \"y/\", which a writes"
        -- The generator first reads from a circle and is not in it.
        order [ ("first", generator ["a/"] ["first/"]), ("ga", generator ["c/"] ["a/"]), ("gb", generator ["a/"] ["b/"]), ("gc", generator ["b/"] ["c/"]) ]
          `shouldBe` Left ("the generators ga, gc and gb read each other's output: ga reads \"c/\", which gc writes, "
                           ++ "gc reads \"b/\", which gb writes, and gb reads \"a/\", which ga writes")

      it "preserves omitted build options and replaces or clears explicit updates" $ do
        let source = optionsBuildAct "{\"feature\": \"true\", \"label\": \"old\"}"
            updates =
              [ ("{\"description\":\"Updated project\"}", M.fromList [("feature", "true"), ("label", "old")])
              , ("{\"build_options\":{\"other-feature\":\"false\"}}", M.singleton "other-feature" "false")
              , ("{\"build_options\":{}}", M.empty)
              ]
        forM_ updates $ \(json, expected) ->
          case BuildSpec.updateBuildActFromJSON source json of
            Left err -> expectationFailure err
            Right rendered -> do
              rendered `shouldSatisfy` isInfixOf "# Application settings"
              rendered `shouldSatisfy` isInfixOf "# Keep this comment"
              case BuildSpec.parseBuildAct rendered of
                Left err -> expectationFailure err
                Right (spec,_,_) -> BuildSpec.build_options spec `shouldBe` expected

      it "appends build options when updating a project without them" $ do
        let source = "name = \"demo\"\nfingerprint = 0x1234abcd5678ef00\n# Tail\n"
        case BuildSpec.updateBuildActFromJSON source "{\"build_options\":{\"feature\":\"true\"}}" of
          Left err -> expectationFailure err
          Right rendered -> do
            rendered `shouldSatisfy` isPrefixOf source
            case BuildSpec.parseBuildAct rendered of
              Left err -> expectationFailure err
              Right (spec,_,_) -> BuildSpec.build_options spec `shouldBe` M.singleton "feature" "true"

      it "rejects nonliteral build option dictionaries, keys and values" $ do
        forM_ ["options", "[]", "None", "{feature: \"true\"}", "{17: \"true\"}", "{\"feature\": True}", "{\"feature\": 17}", "{\"feature\": \"{value}\"}"] $ \expr ->
          case BuildSpec.parseBuildAct (optionsBuildAct expr) of
            Left err -> err `shouldSatisfy` isInfixOf "plain string literals"
            Right _ -> expectationFailure ("Accepted nonliteral build options: " ++ expr)
        forM_ [Ae.Null, Ae.Bool True, Ae.toJSON (["feature"] :: [String]), Ae.object ["feature" Ae..= True]] $ \value -> do
          case Ae.eitherDecode' (optionsJSON value) :: Either String BuildSpec.BuildSpec of
            Left _ -> pure ()
            Right _ -> expectationFailure ("Accepted invalid build options JSON: " ++ show value)
          case BuildSpec.updateBuildActFromJSON (optionsBuildAct "{}") (Ae.encode (Ae.object ["build_options" Ae..= value])) of
            Left _ -> pure ()
            Right _ -> expectationFailure ("Accepted invalid build option update: " ++ show value)

      it "rejects invalid and compiler-owned build option names in source and JSON" $ do
        let invalid = ["", "-feature", "1feature", "feature=value", "feature name", "feature.name"] :: [String]
            reserved = ["target", "cpu", "optimize", "debug_all", "ofmt", "dynamic-linker", "db", "static", "no_threads", "acton_modules", "acton_custom"]
        forM_ ([(key, "names must start") | key <- invalid] ++ [(key, "managed by the Acton compiler") | key <- reserved]) $ \(key, message) -> do
          let opts = M.singleton key ("true" :: String)
          case BuildSpec.parseBuildAct (optionsBuildAct ("{" ++ show key ++ ": \"true\"}")) of
            Left err -> err `shouldSatisfy` isInfixOf message
            Right _ -> expectationFailure ("Accepted build option name: " ++ show key)
          case Ae.eitherDecode' (optionsJSON opts) :: Either String BuildSpec.BuildSpec of
            Left err -> err `shouldSatisfy` isInfixOf message
            Right _ -> expectationFailure ("Accepted JSON build option name: " ++ show key)
          case BuildSpec.updateBuildActFromJSON (optionsBuildAct "{}") (Ae.encode (Ae.object ["build_options" Ae..= opts])) of
            Left err -> err `shouldSatisfy` isInfixOf message
            Right _ -> expectationFailure ("Accepted build option update name: " ++ show key)

      it "rejects build option values that cannot be passed as process arguments" $ do
        let opts = M.singleton "feature" "one\0two" :: M.Map String String
        case Ae.eitherDecode' (optionsJSON opts) :: Either String BuildSpec.BuildSpec of
          Left err -> err `shouldSatisfy` isInfixOf "NUL"
          Right _ -> expectationFailure "Accepted NUL in a build option value"
        forM_ ["\\0", "\\x00", "\\u0000", "\\U00000000"] $ \escape ->
          case BuildSpec.parseBuildAct (optionsBuildAct ("{\"feature\": \"one" ++ escape ++ "two\"}")) of
            Left err -> err `shouldSatisfy` isInfixOf "NUL"
            Right _ -> expectationFailure ("Accepted escaped NUL: " ++ escape)

      it "preserves archive subdirectories through JSON, rendering and updates" $ do
        forM_ ["packages/widgets", ".", "./packages/widgets/"] $ \dir -> do
          let source = followsBuildAct ("url=\"https://example.com/repo.tar.gz\", hash=\"abc\", subdir=" ++ show dir)
          case BuildSpec.parseBuildAct source of
            Left err -> expectationFailure err
            Right (spec,_,_) -> do
              (BuildSpec.subdir =<< M.lookup "yang" (BuildSpec.dependencies spec)) `shouldBe` Just dir
              let json = BuildSpec.encodeBuildSpecJSON spec
              Ae.eitherDecode' json `shouldBe` Right spec
              forM_ [ Right (BuildSpec.renderBuildAct spec)
                    , BuildSpec.updateBuildActFromJSON source json
                    ] $ \result -> case result of
                Left err -> expectationFailure err
                Right rendered -> case BuildSpec.parseBuildAct rendered of
                  Left err -> expectationFailure err
                  Right (spec2,_,_) -> spec2 `shouldBe` spec

      it "reads the path of a dependency back as it was rendered" $ do
        -- A character outside ASCII, a backslash, a quote and braces in the
        -- path of a dependency.
        forM_ ["deps/a", "/home/josé/demo", "C:\\Users\\josé\\demo", "/tmp/ƒ", "/tmp/a \"b\" {c}"] $ \dir -> do
          let source = followsBuildAct "path=\"deps/a\""
          case BuildSpec.parseBuildAct source of
            Left err -> expectationFailure err
            Right (spec,_,_) -> do
              let moved = spec { BuildSpec.dependencies = M.map (\dep -> dep { BuildSpec.path = Just dir }) (BuildSpec.dependencies spec) }
              forM_ [ Right (BuildSpec.renderBuildAct moved)
                    , BuildSpec.updateBuildActFromJSON source (BuildSpec.encodeBuildSpecJSON moved)
                    ] $ \result -> case result of
                Left err -> expectationFailure (dir ++ ": " ++ err)
                Right rendered -> case BuildSpec.parseBuildAct rendered of
                  Left err -> expectationFailure (rendered ++ ": " ++ err)
                  Right (spec2,_,_) -> spec2 `shouldBe` moved

      it "rejects invalid archive subdirectories in Build.act and JSON" $ do
        forM_ (["", "/tmp/widgets", "../widgets", "packages/../../widgets", "packages/../widgets", "C:/widgets", "C:widgets", "packages\\widgets", "one\0two"] :: [String]) $ \dir -> do
          case BuildSpec.parseBuildAct (followsBuildAct ("subdir=" ++ show dir)) of
            Left _ -> pure ()
            Right _ -> expectationFailure ("Accepted invalid subdir: " ++ show dir)
          let json = Ae.encode (Ae.object ["subdir" Ae..= dir])
          case Ae.eitherDecode' json :: Either String BuildSpec.PkgDep of
            Left err -> err `shouldSatisfy` isInfixOf "subdir must be"
            Right _ -> expectationFailure ("Accepted invalid JSON subdir: " ++ show dir)

      it "rejects nonliteral archive subdirectories" $ do
        forM_ ["17", "None", "[\"packages\"]", "directory", "\"{directory}\""] $ \value ->
          case BuildSpec.parseBuildAct (followsBuildAct ("subdir=" ++ value)) of
            Left err -> err `shouldSatisfy` isInfixOf "subdir must be a plain string literal"
            Right _ -> expectationFailure ("Accepted nonliteral subdir: " ++ value)
        forM_ ["17", "null", "[\"packages\"]"] $ \value ->
          case Ae.eitherDecode' (BL.fromStrict (B8.pack ("{\"subdir\":" ++ value ++ "}"))) :: Either String BuildSpec.PkgDep of
            Left _ -> pure ()
            Right _ -> expectationFailure ("Accepted non-string JSON subdir: " ++ value)

      it "preserves followed dependencies through JSON, rendering and updates" $ do
        let buildAct = followsBuildAct "follows=\"stratoweave.yang\""
        case BuildSpec.parseBuildAct buildAct of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            (BuildSpec.follows =<< M.lookup "yang" (BuildSpec.dependencies spec))
              `shouldBe` Just "stratoweave.yang"
            let json = BuildSpec.encodeBuildSpecJSON spec
            Ae.eitherDecode' json `shouldBe` Right spec
            forM_ [ Right (BuildSpec.renderBuildAct spec)
                  , BuildSpec.updateBuildActFromJSON buildAct json
                  ] $ \result -> case result of
              Left err -> expectationFailure err
              Right rendered -> case BuildSpec.parseBuildAct rendered of
                Left err -> expectationFailure err
                Right (spec2,_,_) -> spec2 `shouldBe` spec

      it "rejects malformed follows paths in Build.act and JSON" $ do
        forM_ (["", "yang", ".yang", "stratoweave.", "stratoweave..yang", "stratoweave/yang", "stratoweave.1yang", "strato-weave.yang"] :: [String]) $ \ref -> do
          case BuildSpec.parseBuildAct (followsBuildAct ("follows=" ++ show ref)) of
            Left err -> err `shouldSatisfy` isInfixOf "follows must name a dependency"
            Right _ -> expectationFailure ("Accepted malformed follows path: " ++ show ref)
          let json = Ae.encode (Ae.object ["follows" Ae..= ref])
          case Ae.eitherDecode' json :: Either String BuildSpec.PkgDep of
            Left err -> err `shouldSatisfy` isInfixOf "follows must name a dependency"
            Right _ -> expectationFailure ("Accepted malformed JSON follows path: " ++ show ref)

      it "rejects non-string follows values" $ do
        forM_ ["17", "None", "[\"stratoweave\", \"yang\"]", "\"{stratoweave}.yang\""] $ \value ->
          case BuildSpec.parseBuildAct (followsBuildAct ("follows=" ++ value)) of
            Left err -> err `shouldSatisfy` isInfixOf "follows must be a plain string literal"
            Right _ -> expectationFailure ("Accepted non-string follows value: " ++ value)
        forM_ ["17", "null", "[\"stratoweave\", \"yang\"]"] $ \value ->
          case Ae.eitherDecode' (BL.fromStrict (B8.pack ("{\"follows\":" ++ value ++ "}"))) :: Either String BuildSpec.PkgDep of
            Left _ -> pure ()
            Right _ -> expectationFailure ("Accepted non-string JSON follows value: " ++ value)

      it "rejects concrete source fields alongside follows" $ do
        forM_ ["url", "hash", "path", "repo_url", "repo_ref", "subdir"] $ \field -> do
          let fields = "follows=\"stratoweave.yang\", " ++ field ++ "=\"value\""
          case BuildSpec.parseBuildAct (followsBuildAct fields) of
            Left err -> err `shouldSatisfy` isInfixOf "follows cannot be combined"
            Right _ -> expectationFailure ("Accepted follows with " ++ field)
          let json = BL.fromStrict (B8.pack ("{\"follows\":\"stratoweave.yang\", \"" ++ field ++ "\":null}"))
          case Ae.eitherDecode' json :: Either String BuildSpec.PkgDep of
            Left err -> err `shouldSatisfy` isInfixOf "follows cannot be combined"
            Right _ -> expectationFailure ("Accepted JSON follows with " ++ field)

      it "parses canonical Build.act and dumps JSON" $ do
        let buildAct = unlines
              [ "# Canonical Build.act file"
              , "name = \"demo\""
              , "description = \"Demo project\""
              , "fingerprint = 0x1234abcd5678ef00"
              , ""
              , "# Dependencies section"
              , "dependencies = {"
              , "  \"a\": (path=\"deps/a\")"
              , "}"
              , ""
              , "# Zig dependencies section"
              , "zig_dependencies = {"
              , "  \"z\": ("
              , "        url=\"https://z\","
              , "        hash=\"abcd\","
              , "        artifacts=[\"z\"]"
              , "    )"
              , "}"
              , ""
              , "# bla bla bla"
              , "actor main(env: Env):"
              , "    pass"
              , ""
              ]
        case BuildSpec.parseBuildAct buildAct of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            BuildSpec.fingerprint spec `shouldBe` "0x1234abcd5678ef00"
            let json = BuildSpec.encodeBuildSpecJSON spec
            case Ae.eitherDecode' json of
              Left err2 -> expectationFailure err2
              Right spec2 -> spec2 `shouldBe` spec

      it "round-trips string values with literal braces through rewrite" $ do
        let buildAct0 = unlines
              [ "name = \"demo\""
              , "description = \"Demo {{project}}\""
              , "fingerprint = 0x1234abcd5678ef00"
              , ""
              , "dependencies = {"
              , "}"
              , ""
              , "zig_dependencies = {"
              , "  \"libssh\": ("
              , "        url=\"https://z\","
              , "        hash=\"abcd\","
              , "        options={\"acton_sysdeps\": \"{{sysdeps}}\"},"
              , "        artifacts=[\"ssh\"]"
              , "    )"
              , "}"
              , ""
              ]
        case BuildSpec.parseBuildAct buildAct0 of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            -- The parser unescapes {{ }} to literal braces in memory
            BuildSpec.specDescription spec `shouldBe` Just "Demo {project}"
            (BuildSpec.options <$> M.lookup "libssh" (BuildSpec.zig_dependencies spec))
              `shouldBe` Just (M.fromList [("acton_sysdeps", "{sysdeps}")])
            -- Rewriting Build.act must re-escape braces so values survive
            case BuildSpec.updateBuildActFromJSON buildAct0 (BuildSpec.encodeBuildSpecJSON spec) of
              Left err -> expectationFailure err
              Right buildAct1 -> do
                buildAct1 `shouldSatisfy` (isInfixOf "\"{{sysdeps}}\"")
                buildAct1 `shouldSatisfy` (isInfixOf "\"Demo {{project}}\"")
                case BuildSpec.parseBuildAct buildAct1 of
                  Left err -> expectationFailure err
                  Right (spec2,_,_) -> spec2 `shouldBe` spec

      it "errors on interpolated string in zig dependency options" $ do
        let buildAct = unlines
              [ "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , ""
              , "zig_dependencies = {"
              , "  \"libssh\": ("
              , "        url=\"https://z\","
              , "        options={\"acton_sysdeps\": \"{sysdeps}\"}"
              , "    )"
              , "}"
              , ""
              ]
        case BuildSpec.parseBuildAct buildAct of
          Left err -> do
            err `shouldSatisfy` (isInfixOf "acton_sysdeps")
            err `shouldSatisfy` (isInfixOf "{{")
          Right _ ->
            expectationFailure "Expected error for interpolated option value"

      it "errors when fingerprint prefix does not match name" $ do
        withSystemTempDirectory "acton-fp" $ \dir -> do
          let buildAct = unlines
                [ "name = \"demo\""
                , "fingerprint = 0x0000000000000000"
                , ""
                ]
          writeFile (dir </> "Build.act") buildAct
          res <- (E.try (Project.loadBuildSpec dir) :: IO (Either Project.ProjectError BuildSpec.BuildSpec))
          case res of
            Left (Project.ProjectError msg) ->
              msg `shouldSatisfy` (isInfixOf "Fingerprint mismatch")
            Right _ ->
              expectationFailure "Expected fingerprint mismatch error"

      it "accepts matching fingerprint for name" $ do
        withSystemTempDirectory "acton-fp" $ \dir -> do
          let prefix = Fingerprint.fingerprintPrefixForName "demo"
              fp = Fingerprint.formatFingerprint ((fromIntegral prefix `shiftL` 32) .|. 0x1)
              buildAct = unlines
                [ "name = \"demo\""
                , "fingerprint = " ++ fp
                , ""
                ]
          writeFile (dir </> "Build.act") buildAct
          res <- (E.try (Project.loadBuildSpec dir) :: IO (Either Project.ProjectError BuildSpec.BuildSpec))
          case res of
            Left (Project.ProjectError msg) ->
              expectationFailure ("Unexpected fingerprint error: " ++ msg)
            Right spec ->
              BuildSpec.fingerprint spec `shouldBe` fp

      it "errors when fingerprint is malformed" $ do
        withSystemTempDirectory "acton-fp" $ \dir -> do
          let buildAct = unlines
                [ "name = \"demo\""
                , "fingerprint = \"not-a-number\""
                , ""
                ]
          writeFile (dir </> "Build.act") buildAct
          res <- (E.try (Project.loadBuildSpec dir) :: IO (Either Project.ProjectError BuildSpec.BuildSpec))
          case res of
            Left (Project.ProjectError msg) ->
              msg `shouldSatisfy` (isInfixOf "Invalid fingerprint")
            Right _ ->
              expectationFailure "Expected invalid fingerprint error"

      it "errors when fingerprint is quoted hex" $ do
        withSystemTempDirectory "acton-fp" $ \dir -> do
          let buildAct = unlines
                [ "name = \"demo\""
                , "fingerprint = \"0x1234abcd5678ef00\""
                , ""
                ]
          writeFile (dir </> "Build.act") buildAct
          res <- (E.try (Project.loadBuildSpec dir) :: IO (Either Project.ProjectError BuildSpec.BuildSpec))
          case res of
            Left (Project.ProjectError msg) ->
              msg `shouldSatisfy` (isInfixOf "Invalid fingerprint")
            Right _ ->
              expectationFailure "Expected invalid fingerprint error"

      it "errors when fingerprint is decimal" $ do
        withSystemTempDirectory "acton-fp" $ \dir -> do
          let buildAct = unlines
                [ "name = \"demo\""
                , "fingerprint = 1234"
                , ""
                ]
          writeFile (dir </> "Build.act") buildAct
          res <- (E.try (Project.loadBuildSpec dir) :: IO (Either Project.ProjectError BuildSpec.BuildSpec))
          case res of
            Left (Project.ProjectError msg) ->
              msg `shouldSatisfy` (isInfixOf "Invalid fingerprint")
            Right _ ->
              expectationFailure "Expected invalid fingerprint error"

      it "errors when name is missing" $ do
        withSystemTempDirectory "acton-fp" $ \dir -> do
          let buildAct = unlines
                [ "fingerprint = 0x1234abcd5678ef00"
                , ""
                ]
          writeFile (dir </> "Build.act") buildAct
          res <- (E.try (Project.loadBuildSpec dir) :: IO (Either Project.ProjectError BuildSpec.BuildSpec))
          case res of
            Left (Project.ProjectError msg) ->
              msg `shouldSatisfy` (isInfixOf "Missing project name")
            Right _ ->
              expectationFailure "Expected missing project name error"

      it "errors when fingerprint is missing" $ do
        withSystemTempDirectory "acton-fp" $ \dir -> do
          let buildAct = unlines
                [ "name = \"demo\""
                , ""
                ]
          writeFile (dir </> "Build.act") buildAct
          res <- (E.try (Project.loadBuildSpec dir) :: IO (Either Project.ProjectError BuildSpec.BuildSpec))
          case res of
            Left (Project.ProjectError msg) ->
              msg `shouldSatisfy` (isInfixOf "Missing fingerprint")
            Right _ ->
              expectationFailure "Expected missing fingerprint error"

      it "updates Build.act in-place, preserving comments and main actor" $ do
        let buildAct0 = unlines
              [ "# Canonical Build.act file"
              , "name = \"demo\""
              , "description = \"Demo project\""
              , "fingerprint = 0x1234abcd5678ef00"
              , ""
              , "# Dependencies section (keep my comments)"
              , "dependencies = {"
              , "  \"a\": (path=\"deps/a\")"
              , "}"
              , ""
              , "# Zig dependencies section"
              , "zig_dependencies = {"
              , "}"
              , ""
              , "# bla bla bla"
              , "actor main(env: Env):"
              , "    pass"
              , ""
              ]
        let prefix = Fingerprint.fingerprintPrefixForName "demo2"
            newFp = Fingerprint.formatFingerprint ((fromIntegral prefix `shiftL` 32) .|. 0x1)
            newJson = unlines
              [ "{"
              , "  \"name\": \"demo2\","
              , "  \"description\": \"Demo project v2\","
              , "  \"fingerprint\": \"" ++ newFp ++ "\","
              , "  \"dependencies\": {"
              , "    \"a\": {\"path\": \"deps/aa\"},"
              , "    \"b\": {\"url\": \"u\", \"hash\": \"h\"}"
              , "  },"
              , "  \"zig_dependencies\": {"
              , "    \"z\": {\"url\": \"zu\", \"hash\": \"zh\", \"artifacts\": [\"z\"]}"
              , "  }"
              , "}"
              ]
        case BuildSpec.updateBuildActFromJSON buildAct0 (BL.fromStrict (B8.pack newJson)) of
          Left err -> expectationFailure err
          Right buildAct1 -> do
            let expected = unlines
                  [ "# Canonical Build.act file"
                  , "name = \"demo2\""
                  , "description = \"Demo project v2\""
                  , "fingerprint = " ++ newFp
                  , ""
                  , "# Dependencies section (keep my comments)"
                  , "dependencies = {"
                  , "    \"a\": ("
                  , "        path=\"deps/aa\""
                  , "    ),"
                  , "    \"b\": ("
                  , "        url=\"u\","
                  , "        hash=\"h\""
                  , "    )"
                  , "}"
                  , ""
                  , "# Zig dependencies section"
                  , "zig_dependencies = {"
                  , "    \"z\": ("
                  , "        url=\"zu\","
                  , "        hash=\"zh\","
                  , "        artifacts=[\"z\"]"
                  , "    )"
                  , "}"
                  , ""
                  , "# bla bla bla"
                  , "actor main(env: Env):"
                  , "    pass"
                  , ""
                  ]
            buildAct1 `shouldBe` expected

      it "keeps hex fingerprints zero-padded when rewriting Build.act" $ do
        let buildAct0 = unlines
              [ "name = \"demo\""
              , "fingerprint = 0x056275683c869ace"
              , ""
              , "dependencies = {}"
              , ""
              , "zig_dependencies = {}"
              , ""
              ]
        case BuildSpec.parseBuildAct buildAct0 of
          Left err -> expectationFailure err
          Right (spec, _, _) ->
            case BuildSpec.updateBuildActFromJSON buildAct0 (BuildSpec.encodeBuildSpecJSON spec) of
              Left err -> expectationFailure err
              Right buildAct1 -> do
                buildAct1 `shouldSatisfy` (isInfixOf "fingerprint = 0x056275683c869ace")
                buildAct1 `shouldSatisfy` (not . isInfixOf "fingerprint = 0x56275683c869ace")

      it "rejects non-hex fingerprints in Build.act updates" $ do
        let buildAct0 = unlines
              [ "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , ""
              , "dependencies = {}"
              , ""
              , "zig_dependencies = {}"
              , ""
              ]
            newJson = "{\"fingerprint\": \"1234\"}"
        case BuildSpec.updateBuildActFromJSON buildAct0 (BL.fromStrict (B8.pack newJson)) of
          Left err ->
            err `shouldSatisfy` (isInfixOf "64-bit hex literal")
          Right _ ->
            expectationFailure "Expected Build.act update to reject decimal fingerprint"

      it "parses Build.act with only dependencies (zig deps missing)" $ do
        let buildAct = unlines
              [ "# Only dependencies"
              , "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , "dependencies = {"
              , "    \"a\": (path=\"deps/a\")"
              , "}"
              , ""
              , "actor main(env: Env):"
              , "    pass"
              , ""
              ]
        case BuildSpec.parseBuildAct buildAct of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            -- deps present, zig deps empty
            BuildSpec.dependencies spec `shouldSatisfy` (not . null)
            BuildSpec.zig_dependencies spec `shouldSatisfy` null

      it "parses Build.act with only zig_dependencies (deps missing)" $ do
        let buildAct = unlines
              [ "# Only zig deps"
              , "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , "zig_dependencies = {"
              , "    \"z\": ("
              , "        url=\"zu\","
              , "        hash=\"zh\","
              , "        artifacts=[\"z\"]"
              , "    )"
              , "}"
              , ""
              , "actor main(env: Env):"
              , "    pass"
              , ""
              ]
        case BuildSpec.parseBuildAct buildAct of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            -- zig present, deps empty
            BuildSpec.zig_dependencies spec `shouldSatisfy` (not . null)
            BuildSpec.dependencies spec `shouldSatisfy` null

      it "parses Build.act with no dependency blocks" $ do
        let buildAct = unlines
              [ "# No deps here"
              , "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , ""
              , "actor main(env: Env):"
              , "    pass"
              , ""
              ]
        case BuildSpec.parseBuildAct buildAct of
          Left err -> expectationFailure err
          Right (spec,_,_) -> do
            BuildSpec.dependencies spec `shouldSatisfy` null
            BuildSpec.zig_dependencies spec `shouldSatisfy` null

      it "appends missing zig_dependencies block when absent" $ do
        let buildAct0 = unlines
              [ "# Build with only dependencies"
              , "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , "dependencies = {"
              , "    \"a\": (path=\"deps/a\")"
              , "}"
              , ""
              , "actor main(env: Env):"
              , "    pass"
              , ""
              ]
        let newJson = "{\n  \"zig_dependencies\": {\n    \"z\": {\"url\": \"zu\", \"hash\": \"zh\", \"artifacts\": [\"z\"]}\n  }\n}\n"
        case BuildSpec.updateBuildActFromJSON buildAct0 (BL.fromStrict (B8.pack newJson)) of
          Left err -> expectationFailure err
          Right buildAct1 -> do
            -- Original dependencies remain
            buildAct1 `shouldSatisfy` (isInfixOf $ unlines
              [ "    \"a\": ("
              , "        path=\"deps/a\""
              , "    )"
              ])
            -- Missing zig_dependencies appended with expected formatting
            buildAct1 `shouldSatisfy` (isInfixOf $ unlines
              [ "zig_dependencies = {"
              , "  \"z\": ("
              , "        url=\"zu\","
              , "        hash=\"zh\","
              , "        artifacts=[\"z\"]"
              , "    )"
              , "}"
              ])

      it "appends missing dependencies block when absent" $ do
        let buildAct0 = unlines
              [ "# Build with only zig deps"
              , "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , "zig_dependencies = {"
              , "    \"z\": (url=\"zu\", hash=\"zh\", artifacts=[\"z\"])"
              , "}"
              , ""
              , "actor main(env: Env):"
              , "    pass"
              , ""
              ]
        let newJson = "{\n  \"dependencies\": {\n    \"a\": {\"path\": \"deps/a\"}\n  }\n}\n"
        case BuildSpec.updateBuildActFromJSON buildAct0 (BL.fromStrict (B8.pack newJson)) of
          Left err -> expectationFailure err
          Right buildAct1 -> do
            -- Original zig deps remain
            buildAct1 `shouldSatisfy` (isInfixOf $ unlines
              [ "    \"z\": ("
              , "        url=\"zu\","
              , "        hash=\"zh\","
              , "        artifacts=[\"z\"]"
              , "    )"
              ])
            -- Missing dependencies appended with expected formatting
            buildAct1 `shouldSatisfy` (isInfixOf $ unlines
              [ "dependencies = {"
              , "  \"a\": ("
              , "        path=\"deps/a\""
              , "    )"
              , "}"
              ])

      it "updates dependencies block with non-canonical whitespace, preserving outer line" $ do
        let buildAct0 = unlines
              [ "# Whitespace variant Build.act"
              , "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , "dependencies  =   {"
              , ""
              , "  \"a\"  :  ( path = \"deps/a\" )"
              , "}"
              , ""
              , "actor main(env: Env):"
              , "    pass"
              , ""
              ]
        let newJson = "{\n  \"dependencies\": {\n    \"a\": {\"path\": \"deps/aa\"}\n  }\n}\n"
        case BuildSpec.updateBuildActFromJSON buildAct0 (BL.fromStrict (B8.pack newJson)) of
          Left err -> expectationFailure err
          Right buildAct1 -> do
            -- Outer label line (with extra spaces) is preserved
            buildAct1 `shouldSatisfy` (isInfixOf "dependencies  =   {")
            -- Inner body is canonicalised and updated
            buildAct1 `shouldSatisfy` (isInfixOf $ unlines
              [ "    \"a\": ("
              , "        path=\"deps/aa\""
              , "    )"
              ])

      it "updates only the overlaid dependency entry, preserving others" $ do
        let buildAct0 = unlines
              [ "# Multiple dependencies"
              , "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , "dependencies = {"
              , "    \"a\": (path=\"deps/a\"),"
              , "    \"b\": (path=\"deps/b\")"
              , "}"
              , ""
              , "actor main(env: Env):"
              , "    pass"
              , ""
              ]
        let newJson = "{\n  \"dependencies\": {\n    \"b\": {\"path\": \"deps/bb\"}\n  }\n}\n"
        case BuildSpec.updateBuildActFromJSON buildAct0 (BL.fromStrict (B8.pack newJson)) of
          Left err -> expectationFailure err
          Right buildAct1 -> do
            -- JSON dependencies is treated as full set: only "b" remains, with updated path.
            buildAct1 `shouldSatisfy` (not . isInfixOf "    \"a\": (path=\"deps/a\"),")
            buildAct1 `shouldSatisfy` (isInfixOf $ unlines
              [ "    \"b\": ("
              , "        path=\"deps/bb\""
              , "    )"
              ])

      it "removes all dependencies and zig deps when new spec objects are empty" $ do
        let buildAct0 = unlines
              [ "# Canonical Build.act file"
              , "name = \"demo\""
              , "fingerprint = 0x1234abcd5678ef00"
              , ""
              , "# Dependencies section (keep my comments)"
              , "dependencies = {"
              , "    \"a\": (path=\"deps/a\")"
              , "}"
              , ""
              , "# Zig dependencies section"
              , "zig_dependencies = {"
              , "    \"z\": ("
              , "        url=\"zu\","
              , "        hash=\"zh\","
              , "        artifacts=[\"z\"]"
              , "    )"
              , "}"
              , ""
              , "# bla bla bla"
              , "actor main(env: Env):"
              , "    pass"
              , ""
              ]
        let newJson = "{\n  \"dependencies\": {},\n  \"zig_dependencies\": {}\n}\n"
        case BuildSpec.updateBuildActFromJSON buildAct0 (BL.fromStrict (B8.pack newJson)) of
          Left err -> expectationFailure err
          Right buildAct1 -> do
            let expected = unlines
                  [ "# Canonical Build.act file"
                  , "name = \"demo\""
                  , "fingerprint = 0x1234abcd5678ef00"
                  , ""
                  , "# Dependencies section (keep my comments)"
                  , "dependencies = {"
                  , "}"
                  , ""
                  , "# Zig dependencies section"
                  , "zig_dependencies = {"
                  , "}"
                  , ""
                  , "# bla bla bla"
                  , "actor main(env: Env):"
                  , "    pass"
                  , ""
                  ]
            buildAct1 `shouldBe` expected


-- Helper function to format custom parse errors consistently
formatCustomParseError :: String -> String -> SrcLoc -> P.CustomParseError -> String
formatCustomParseError filename input loc err =
  let diagnostic = Diag.customParseErrorDiagnostic "Syntax error" filename input loc err
      doc = prettyDiagnostic WithUnicode (TabSize 4) diagnostic
      layout = layoutPretty defaultLayoutOptions (unAnnotate doc)
  in T.unpack $ renderStrict layout

withTrailingNewline :: String -> String
withTrailingNewline s
  | null s = s
  | last s == '\n' = s
  | otherwise = s ++ "\n"

parseActon :: String -> Either String String
parseActon input =
  System.IO.Unsafe.unsafePerformIO $
    E.catch
      (E.evaluate $ case runParser (St.evalStateT P.stmt P.initState) "" inputWithNewline of
        Left err -> Left $ renderDiagnostic err
        Right result -> Right $ concatMap (Pretty.print) result)
      handleCustomParseException
  where
    inputWithNewline = withTrailingNewline input
    handleCustomParseException :: P.CustomParseException -> IO (Either String String)
    renderDiagnostic err =
      let diagnostic = Diag.parseDiagnosticFromBundle "test" inputWithNewline err
          doc = prettyDiagnostic WithUnicode (TabSize 4) diagnostic
          layout = layoutPretty defaultLayoutOptions (unAnnotate doc)
      in T.unpack $ renderStrict layout
    handleCustomParseException (P.CustomParseException loc err) =
      return $ Left $ formatCustomParseError "test" inputWithNewline loc err

-- Helper function to parse a full module (for testing module-level constructs)
parseModuleTest :: String -> Either String String
parseModuleTest input =
  System.IO.Unsafe.unsafePerformIO $
    E.catch
      (E.evaluate $ case runParser (St.evalStateT P.file_input P.initState) "test.act" inputWithNewline of
        Left err -> Left $ renderDiagnostic err
        Right (_imports, _mdoc, _suite) -> Right $ "Module parsed successfully")
      handleCustomParseException
  where
    inputWithNewline = withTrailingNewline input
    renderDiagnostic err =
      let diagnostic = Diag.parseDiagnosticFromBundle "test.act" inputWithNewline err
          doc = prettyDiagnostic WithUnicode (TabSize 4) diagnostic
          layout = layoutPretty defaultLayoutOptions (unAnnotate doc)
      in T.unpack $ renderStrict layout
    handleCustomParseException :: P.CustomParseException -> IO (Either String String)
    handleCustomParseException (P.CustomParseException loc err) =
      return $ Left $ formatCustomParseError "test.act" inputWithNewline loc err

expectChunkedParseMatchesSerial :: String -> Expectation
expectChunkedParseMatchesSerial input = do
  let actFile = "chunked.act"
  expectChunkedParseMatchesSerialFile actFile input

expectChunkedParseMatchesSerialFile :: FilePath -> String -> Expectation
expectChunkedParseMatchesSerialFile actFile input = do
  let moduleName = S.modName ["chunked"]
  serial <- P.parseModuleSerial moduleName actFile input Nothing
  chunked <- P.parseModule moduleName actFile input Nothing
  when (chunked /= serial) $
    expectationFailure ("Chunked parser AST differs from serial parser for " ++ actFile)

expectMixedIndentation :: Int -> String -> Expectation
expectMixedIndentation offset input =
  forM_ [P.parseModuleSerial, P.parseModule] $ \parse -> do
    result <- E.try (parse (S.modName ["indentation"]) "indentation.act" input Nothing)
    case result of
      Left (P.CustomParseException l (P.MixedIndentation _)) ->
        l `shouldBe` Loc offset (offset + 1)
      Left err -> expectationFailure ("Expected mixed indentation, got " ++ show err)
      Right _ -> expectationFailure "Expected mixed indentation to be rejected"

-- | Both module parsers refuse the word embed between the two texts as a name,
-- at the word.
expectEmbedRefused :: String -> String -> Expectation
expectEmbedRefused before after =
  forM_ [P.parseModuleSerial, P.parseModule] $ \parse -> do
    result <- E.try (parse (S.modName ["reserved"]) "reserved.act" (before ++ "embed" ++ after) Nothing)
    case result of
      Left (bundle :: ParseErrorBundle String P.CustomParseError) ->
        NE.head (bundleErrors bundle) `shouldBe` FancyError (length before) (Set.singleton (ErrorCustom P.EmbedAsName))
      Right _ -> expectationFailure "Expected embed to be refused as a name"

-- | Both module parsers refuse a source with the given error of the embed
-- form at the given place.
expectEmbedError :: SrcLoc -> P.CustomParseError -> String -> Expectation
expectEmbedError l err src =
  forM_ [P.parseModuleSerial, P.parseModule] $ \parse -> do
    result <- E.try (parse (S.modName ["page"]) "page.act" src Nothing)
    case result of
      Left (P.CustomParseException l' err') -> (l', err') `shouldBe` (l, err)
      Right _ -> expectationFailure "Expected the embed form to be refused"

-- | A module with an embed expression in each kind of place that holds an
-- expression, with the paths p1, p2 and so on in the order of the source.
embedPlaces :: String
embedPlaces = unlines
  [ "a = embed(\"p1\")"
  , "b, c = (embed(\"p2\"), [embed(\"p3\"), *[embed(\"p4\")]])"
  , "d = {embed(\"p5\"): embed(\"p6\"), **{1: embed(\"p7\")}}"
  , "e = {embed(\"p8\")}"
  , "f = (body=embed(\"p9\"), size=len(embed(\"p10\")))"
  , "g = embed(\"p11\")[1:len(embed(\"p12\")):int(embed(\"p13\")[0])]"
  , "h = embed(\"p14\") if embed(\"p15\") == embed(\"p16\") else -embed(\"p17\")[0]"
  , "i = [embed(\"p18\") for x in [embed(\"p19\")] if x in embed(\"p20\")]"
  , "j = lambda x: x + embed(\"p21\")"
  , "k = isinstance(embed(\"p22\"), bytes)"
  , "l = (embed(\"p23\")).decode(\"x\", errors=embed(\"p24\"))"
  , "def m(x = embed(\"p25\"), y = embed(\"p26\")):"
  , "    z = embed(\"p27\")"
  , "    z += embed(\"p28\")"
  , "    x[embed(\"p29\")] = embed(\"p30\")"
  , "    assert embed(\"p31\"), embed(\"p32\")"
  , "    del x[embed(\"p33\")]"
  , "    if embed(\"p34\"):"
  , "        print(embed(\"p35\"))"
  , "    elif embed(\"p36\"):"
  , "        pass"
  , "    else:"
  , "        embed(\"p37\")"
  , "    while embed(\"p38\"):"
  , "        break"
  , "    else:"
  , "        embed(\"p39\")"
  , "    for q in embed(\"p40\"):"
  , "        embed(\"p41\")"
  , "    try:"
  , "        embed(\"p42\")"
  , "    except ValueError:"
  , "        embed(\"p43\")"
  , "    else:"
  , "        embed(\"p44\")"
  , "    finally:"
  , "        embed(\"p45\")"
  , "    with open(embed(\"p46\")) as r:"
  , "        embed(\"p47\")"
  , "    return embed(\"p48\")"
  , "class Nn(object):"
  , "    def o(self):"
  , "        return embed(\"p49\")"
  , "actor Oo():"
  , "    var o = embed(\"p50\")"
  , "    def o2():"
  , "        after embed(\"p51\"): o2(embed(\"p52\"))"
  , "        x = await async o3(embed(\"p53\"))"
  , "        return x?.o(embed(\"p54\"))"
  , "protocol Pp:"
  , "    def o4(self):"
  , "        return embed(\"p55\")"
  , "extension Nn (Pp):"
  , "    def o5(self):"
  , "        return embed(\"p56\")"
  , "def r(x):"
  , "    raise ValueError(embed(\"p57\"))"
  , "s = {embed(\"p58\"): embed(\"p59\") for x in embed(\"p60\") if embed(\"p61\")}"
  , "t = {embed(\"p62\") for x in embed(\"p63\")}"
  , "u = sum(len(embed(\"p64\")) for x in embed(\"p65\"))"
  , "v = \"<{embed(\"p66\")}>\""
  , "w = (embed(\"p67\"), 1).0"
  , "actor Qq(x = embed(\"p68\"), y = embed(\"p69\")):"
  , "    pass"
  , "z = lambda x=embed(\"p70\"), y=embed(\"p71\"): x"
  ]

parseBundleErrorLine :: ParseErrorBundle String P.CustomParseError -> Int
parseBundleErrorLine bundle =
  let firstError = NE.head (bundleErrors bundle)
      (_, posState) = reachOffset (errorOffset firstError) (bundlePosState bundle)
  in unPos (sourceLine (pstateSourcePos posState))

renderDiagnosticText diagnostic =
  let doc = prettyDiagnostic WithUnicode (TabSize 4) diagnostic
      layout = layoutPretty defaultLayoutOptions (unAnnotate doc)
  in T.unpack $ renderStrict layout

actFilesUnder :: FilePath -> IO [FilePath]
actFilesUnder root = do
  entries <- sort <$> listDirectory root
  fmap concat $ mapM (\entry -> do
    let path = root </> entry
    isDir <- doesDirectoryExist path
    if isDir
      then actFilesUnder path
      else return [path | Project.isActFile path]
    ) entries

expectModuleParseSuccess :: String -> IO ()
expectModuleParseSuccess input =
  case parseModuleTest input of
    Left err -> expectationFailure $ "Parse failed: " ++ err
    Right _ -> return ()

expectModuleParseFailure :: String -> IO String
expectModuleParseFailure input =
  case parseModuleTest input of
    Left err -> return err
    Right result -> expectationFailure $ "Expected parse failure, got: " ++ result

completionFixtureEnv :: Acton.Env.Env0 -> Acton.Env.Env0
completionFixtureEnv env0 =
  let y1Mod = S.modName ["mini", "layers", "y_1"]
      baseMod = S.modName ["mini", "layers", "base_1"]
      inputName = S.name "stratoweave_rfs__rfs__l3vpn_endpoint_entry"
      inputType = S.tCon (S.TC (S.GName y1Mod inputName) [])
      localInputName = S.name "LocalInput"
      localInputType = S.tCon (S.TC (S.NoQ localInputName) [])
      transformType =
        S.tFun S.fxMut
          (S.posRow inputType (S.posRow S.tWild S.posNil))
          S.kwdNil
          S.tWild
      transformInfo = I.NSig (S.tSchema [] transformType) S.NoDec Nothing
      localTransformType =
        S.tFun S.fxMut
          (S.posRow localInputType S.posNil)
          S.kwdNil
          S.tWild
      localTransformInfo = I.NSig (S.tSchema [] localTransformType) S.NoDec Nothing
      outputRootName = S.name "OutputRoot"
      outputRootType = S.tCon (S.TC (S.GName baseMod outputRootName) [])
      netinfraName = S.name "Netinfra"
      netinfraType = S.tCon (S.TC (S.GName baseMod netinfraName) [])
      routerCollectionName = S.name "RouterCollection"
      routerCollectionType = S.tCon (S.TC (S.GName baseMod routerCollectionName) [])
      routerEntryName = S.name "RouterEntry"
      routerEntryType = S.tCon (S.TC (S.GName baseMod routerEntryName) [])
      baseConfigName = S.name "BaseConfig"
      baseConfigType = S.tCon (S.TC (S.GName baseMod baseConfigName) [])
      oRootType = S.tFun S.fxPure S.posNil S.kwdNil outputRootType
      oRootInfo = I.NDef (S.tSchema [] oRootType) S.NoDec Nothing
      createType =
        S.tFun S.fxMut
          (S.posRow Builtin.tStr S.posNil)
          (S.kwdRow (S.name "id") Builtin.tInt
            (S.kwdRow (S.name "role") Builtin.tStr
              (S.kwdRow (S.name "mock") Builtin.tBool S.kwdNil)))
          routerEntryType
      createInfo = I.NDef (S.tSchema [] createType) S.NoDec (Just "Create a router entry.")
      baseClass = I.NClass [] [] [(S.name "transform", transformInfo)] S.NoDec (Just "Base transform class.")
      localBaseClass = I.NClass [] [] [(S.name "transform", localTransformInfo)] S.NoDec Nothing
      outputRootClass = I.NClass [] []
        [ fieldOf "netinfra" netinfraType
        , field "l3vpns"
        ] S.NoDec Nothing
      netinfraClass = I.NClass [] []
        [ fieldOf "router" routerCollectionType
        ] S.NoDec Nothing
      routerCollectionClass = I.NClass [] []
        [ (S.name "create", createInfo)
        ] S.NoDec Nothing
      routerEntryClass = I.NClass [] []
        [ field "router_id"
        , field "hostname"
        , fieldOf "base_config" baseConfigType
        ] S.NoDec Nothing
      baseConfigClass = I.NClass [] []
        [ docFieldOf "asn" Builtin.tInt "Autonomous system number."
        , fieldOf "ipv4_address" Builtin.tStr
        ] S.NoDec (Just "Base router configuration.")
      localInputClass = I.NClass [] []
        [ field "local_field"
        ] S.NoDec Nothing
      inputClass = I.NClass [] []
        [ field "interface_name"
        , field "vpn_name"
        , field "customer_name"
        , field "ipv4_address"
        ] S.NoDec (Just "L3VPN endpoint input.")
      field n = fieldOf n S.tWild
      fieldOf n typ = (S.name n, I.NVar typ)
      docFieldOf n typ doc = (S.name n, I.NSig (S.tSchema [] typ) S.NoDec (Just doc))
  in Acton.Env.addMod baseMod []
       [ (S.name "L3vpnEndpoint", baseClass)
       , (S.name "LocalEndpoint", localBaseClass)
       , (localInputName, localInputClass)
       , (outputRootName, outputRootClass)
       , (netinfraName, netinfraClass)
       , (routerCollectionName, routerCollectionClass)
       , (routerEntryName, routerEntryClass)
       , (baseConfigName, baseConfigClass)
       , (S.name "o_root", oRootInfo)
       ] Nothing $
     Acton.Env.addMod y1Mod [] [(inputName, inputClass)] Nothing env0

cursorSource :: String -> (String, Int)
cursorSource src =
  let marker = T.pack "<CURSOR>"
      (before, after) = T.breakOn marker (T.pack src)
  in if T.null after
       then (src, length src)
       else (T.unpack before ++ T.unpack (T.drop (T.length marker) after), T.length before)

parseStmtAst :: String -> Either String [S.Stmt]
parseStmtAst input =
  System.IO.Unsafe.unsafePerformIO $
    E.catch
      (E.evaluate $ case runParser (St.evalStateT P.stmt P.initState) "" inputWithNewline of
        Left err -> Left $ renderDiagnostic err
        Right result -> Right result)
      handleCustomParseException
  where
    inputWithNewline = withTrailingNewline input
    renderDiagnostic err =
      let diagnostic = Diag.parseDiagnosticFromBundle "test" inputWithNewline err
          doc = prettyDiagnostic WithUnicode (TabSize 4) diagnostic
          layout = layoutPretty defaultLayoutOptions (unAnnotate doc)
      in T.unpack $ renderStrict layout
    handleCustomParseException :: P.CustomParseException -> IO (Either String [S.Stmt])
    handleCustomParseException (P.CustomParseException loc err) =
      return $ Left $ formatCustomParseError "test" inputWithNewline loc err

parseExprAst :: String -> Either String S.Expr
parseExprAst input =
  System.IO.Unsafe.unsafePerformIO $
    E.catch
      (E.evaluate $ case runParser (St.evalStateT P.expr P.initState) "" inputWithNewline of
        Left err -> Left $ renderDiagnostic err
        Right result -> Right result)
      handleCustomParseException
  where
    inputWithNewline = withTrailingNewline input
    renderDiagnostic err =
      let diagnostic = Diag.parseDiagnosticFromBundle "test" inputWithNewline err
          doc = prettyDiagnostic WithUnicode (TabSize 4) diagnostic
          layout = layoutPretty defaultLayoutOptions (unAnnotate doc)
      in T.unpack $ renderStrict layout
    handleCustomParseException :: P.CustomParseException -> IO (Either String S.Expr)
    handleCustomParseException (P.CustomParseException loc err) =
      return $ Left $ formatCustomParseError "test" inputWithNewline loc err

-- Helper function to test module-level parser errors with golden files
testModuleParseError :: String -> String -> Spec
testModuleParseError testName input = do
  it testName $ do
    case parseModuleTest input of
      Left err -> goldenTextFile ("test/parser_golden/" ++ testName ++ ".golden") $
        return $ T.pack $ "ERROR: " ++ err
      Right result -> goldenTextFile ("test/parser_golden/" ++ testName ++ ".golden") $
        return $ T.pack $ "PARSED: " ++ result

-- Helper function to test parsing (just that it succeeds)
testParse :: Acton.Env.Env0 -> [String] -> Spec
testParse env0 modulePaths = do
  let dir = "test" </> "1-parse"

  modules <- runIO $ do
    let processModule (accEnv, accModules) modulePath = do
          (env, parsed) <- parseAct accEnv modulePath
          return (accEnv, accModules ++ [(takeFileName modulePath, parsed)])

    (_, modules) <- foldM processModule (env0, []) modulePaths
    return modules

  forM_ modules $ \(modName, parsed) ->
    genTests "Parse Check" dir modName parsed parsed

-- Helper function to test parsing with output validation
testParseOutput :: String -> String -> Spec
testParseOutput input expected = do
  it (show input) $ do
    case parseActon input of
      Left err -> expectationFailure $ "Parse failed: " ++ err
      Right output -> output `shouldBe` expected

-- Helper function to test parser errors with golden files
testParseError :: String -> String -> Spec
testParseError testName input = do
  it testName $ do
    case parseActon input of
      Left err -> goldenTextFile ("test/parser_golden/" ++ testName ++ ".golden") $
        return $ T.pack $ "ERROR: " ++ err
      Right result -> goldenTextFile ("test/parser_golden/" ++ testName ++ ".golden") $
        return $ T.pack $ "PARSED: " ++ result

-- Helper function for documentation golden tests
-- Takes a list of module paths in dependency order
-- Examples: ["bar", "foo"] or ["utils/math", "utils/strings", "app"]
-- Generates golden files for all formats: .txt (ASCII), .md (Markdown), .html (HTML)
testDocGen :: Acton.Env.Env0 -> [String] -> Spec
testDocGen env0 modulePaths = do
  oldDir <- runIO getCurrentDirectory
  let goldenDir = oldDir </> "test" </> "doc-golden"

  modules <- runIO $ do
    let processModule (accEnv, accModules) modulePath = do
          (env, parsed) <- parseAct accEnv modulePath
          kchecked <- Acton.Kinds.check env parsed
          (nmod, _, _, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
          let I.NModule imps moduleTypeEnv moduleDoc = nmod
          let newAccEnv = Acton.Env.addMod (S.modname parsed) imps moduleTypeEnv moduleDoc accEnv
          return (newAccEnv, accModules ++ [((takeFileName modulePath), parsed, nmod)])

    (finalEnv, modules) <- foldM processModule (env0, []) modulePaths
    return modules

  -- Generate documentation for each module
  forM_ modules $ \(modName, parsed, nmod) -> do
    describe modName $ do
      it "generates ASCII documentation (plain)" $ do
        let asciiDoc = DocP.printAsciiDoc False nmod parsed
        goldenTextFile (goldenDir </> modName ++ ".txt") $ return $ T.pack asciiDoc

      it "generates ASCII documentation (styled)" $ do
        let asciiDoc = DocP.printAsciiDoc True nmod parsed
        goldenTextFile (goldenDir </> modName ++ "-color.txt") $ return $ T.pack asciiDoc

      it "generates Markdown documentation" $ do
        let mdDoc = DocP.printMdDoc nmod parsed
        goldenTextFile (goldenDir </> modName ++ ".md") $ return $ T.pack mdDoc

      it "generates HTML documentation" $ do
        let htmlDoc = DocP.printHtmlDoc nmod parsed
        goldenTextFile (goldenDir </> modName ++ ".html") $ return $ T.pack htmlDoc

-- Parse an Acton module by module path
-- Examples: "foo" -> src/foo.act, module foo
--           "foo/bar" -> src/foo/bar.act, module foo.bar
parseAct env0 modulePath = do
  let moduleComponents = splitDirectories modulePath
      moduleName = S.modName moduleComponents
      act_file = "test" </> "src" </> modulePath ++ ".act"

  src <- liftIO $ readFile act_file
  parsed <- liftIO $ P.parseModule moduleName act_file src Nothing
  env <- liftIO $ Acton.Env.mkEnv systemTypes env0 parsed
  return (env, parsed)

typecheckSource env0 modName src = do
  let moduleName = S.modName [modName]
      actFile = "<" ++ modName ++ ">"
  parsed <- liftIO $ P.parseModule moduleName actFile src Nothing
  env <- liftIO $ Acton.Env.mkEnv systemTypes env0 parsed
  kchecked <- liftIO $ Acton.Kinds.check env parsed
  (_, tchecked, _, _) <- liftIO $ Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
  return tchecked

escapeOf report function parameter =
  listToMaybe
    [ Escape.parameterEscape p
    | (Escape.FunctionId path, ps) <- Escape.reportFunctions report
    , not (null path)
    , S.nstr (last path) == function
    , p <- ps
    , S.nstr (Escape.parameterName p) == parameter
    ]

typedDefGeneratedNames env0 modName src defName = do
  tchecked <- typecheckSource env0 modName src
  case findTypedDef defName tchecked of
    Just d ->
      pure $ generatedInternalNames (Pretty.print d)
    Nothing ->
      expectationFailure ("Definition not found: " ++ defName) >> pure []

findTypedDef defName (S.Module _ _ _ ss) = findInSuite ss
  where findInSuite [] = Nothing
        findInSuite (S.Decl _ ds : ss) =
          case [ d | d@(S.Def _ n _ _ _ _ _ _ _ _) <- ds, prstr n == defName ] of
            d : _ -> Just d
            [] -> findInSuite ss
        findInSuite (_ : ss) = findInSuite ss

generatedInternalNames s = sort . nub . filter isGenerated $ words $ map keep s
  where keep c
          | isAlphaNum c || c == '_' = c
          | otherwise                = ' '
        isGenerated n                = "W_" `isPrefixOf` n || "V_" `isPrefixOf` n


genTests pass_name dir testname input_data output_data = do
  let input_golden = dir </> testname ++ ".input"
      output_golden = dir </> testname ++ ".output"

  describe testname $ do
    it ("Check " ++ pass_name ++ " input") $ do
      goldenTextFile input_golden $ return $ T.pack $ Pretty.print input_data
    it ("Check " ++ pass_name ++ " output") $ do
      goldenTextFile output_golden $ return $ T.pack $ Pretty.print output_data

-- pass 2 Kinds check
testKinds :: Acton.Env.Env0 -> [String] -> Spec
testKinds env0 modulePaths = do
  let dir = "test" </> "2-kinds"

  modules <- runIO $ do
    let processModule (accEnv, accModules) modulePath = do
          (env, parsed) <- parseAct accEnv modulePath
          kchecked <- Acton.Kinds.check env parsed
          return (accEnv, accModules ++ [(takeFileName modulePath, parsed, kchecked)])

    (_, modules) <- foldM processModule (env0, []) modulePaths
    return modules

  forM_ modules $ \(modName, parsed, kchecked) ->
    genTests "Kinds Check" dir modName parsed kchecked

-- pass 3 Type check
testTypes :: Acton.Env.Env0 -> [String] -> Spec
testTypes env0 modulePaths = do
  let dir = "test" </> "3-types"

  modules <- runIO $ do
    let processModule (accEnv, accModules) modulePath = do
          (env, parsed) <- parseAct accEnv modulePath
          kchecked <- Acton.Kinds.check env parsed
          (nmod, tchecked, _, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
          let I.NModule imps tenv mdoc = nmod
          let newAccEnv = Acton.Env.addMod (S.modname parsed) imps tenv mdoc accEnv
          return (newAccEnv, accModules ++ [(takeFileName modulePath, kchecked, tchecked)])

    (_, modules) <- foldM processModule (env0, []) modulePaths
    return modules

  forM_ modules $ \(modName, kchecked, tchecked) ->
    genTests "Type Check" dir modName kchecked tchecked

-- pass 4 Normalizer
testNorm :: Acton.Env.Env0 -> [String] -> Spec
testNorm env0 modulePaths = do
  let dir = "test" </> "4-normalizer"

  modules <- runIO $ do
    let processModule (accEnv, accModules) modulePath = do
          (env, parsed) <- parseAct accEnv modulePath
          kchecked <- Acton.Kinds.check env parsed
          (nmod, tchecked, env0Typed, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
          let I.NModule imps tenv mdoc = nmod
          (normalized, normEnv) <- Acton.Normalizer.normalize env0Typed tchecked
          let newAccEnv = Acton.Env.addMod (S.modname parsed) imps tenv mdoc accEnv
          return (newAccEnv, accModules ++ [(takeFileName modulePath, tchecked, normalized)])

    (_, modules) <- foldM processModule (env0, []) modulePaths
    return modules

  forM_ modules $ \(modName, tchecked, normalized) ->
    genTests "Normalizer" dir modName tchecked normalized

-- pass 5 Deactorizer
testDeact :: Acton.Env.Env0 -> [String] -> Spec
testDeact env0 modulePaths = do
  let dir = "test" </> "5-deactorizer"

  modules <- runIO $ do
    let processModule (accEnv, accModules) modulePath = do
          (env, parsed) <- parseAct accEnv modulePath
          kchecked <- Acton.Kinds.check env parsed
          (nmod, tchecked, env0Typed, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
          let I.NModule imps tenv mdoc = nmod
          (normalized, normEnv) <- Acton.Normalizer.normalize env0Typed tchecked
          (deacted, deactEnv) <- Acton.Deactorizer.deactorize normEnv normalized
          let newAccEnv = Acton.Env.addMod (S.modname parsed) imps tenv mdoc accEnv
          return (newAccEnv, accModules ++ [(takeFileName modulePath, normalized, deacted)])

    (_, modules) <- foldM processModule (env0, []) modulePaths
    return modules

  forM_ modules $ \(modName, normalized, deacted) ->
    genTests "Deactorizer" dir modName normalized deacted

-- pass 6 CPS
testCps :: Acton.Env.Env0 -> [String] -> Spec
testCps env0 modulePaths = do
  let dir = "test" </> "6-cps"

  modules <- runIO $ do
    let processModule (accEnv, accModules) modulePath = do
          (env, parsed) <- parseAct accEnv modulePath
          kchecked <- Acton.Kinds.check env parsed
          (nmod, tchecked, env0Typed, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
          let I.NModule imps tenv mdoc = nmod
          (normalized, normEnv) <- Acton.Normalizer.normalize env0Typed tchecked
          (deacted, deactEnv) <- Acton.Deactorizer.deactorize normEnv normalized
          (cpstyled, _) <- Acton.CPS.convert deactEnv deacted
          let newAccEnv = Acton.Env.addMod (S.modname parsed) imps tenv mdoc accEnv
          return (newAccEnv, accModules ++ [(takeFileName modulePath, deacted, cpstyled)])

    (_, modules) <- foldM processModule (env0, []) modulePaths
    return modules

  forM_ modules $ \(modName, deacted, cpstyled) ->
    genTests "CPS" dir modName deacted cpstyled

-- pass 7 Lambda Lifting
testLL :: Acton.Env.Env0 -> [String] -> Spec
testLL env0 modulePaths = do
  let dir = "test" </> "7-lambdalifting"

  modules <- runIO $ do
    let processModule (accEnv, accModules) modulePath = do
          (env, parsed) <- parseAct accEnv modulePath
          kchecked <- Acton.Kinds.check env parsed
          (nmod, tchecked, env0Typed, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
          let I.NModule imps tenv mdoc = nmod
          (normalized, normEnv) <- Acton.Normalizer.normalize env0Typed tchecked
          (deacted, deactEnv) <- Acton.Deactorizer.deactorize normEnv normalized
          (cpstyled, cpsEnv) <- Acton.CPS.convert deactEnv deacted
          (lifted,liftEnv) <- Acton.LambdaLifter.liftModule cpsEnv cpstyled
          let newAccEnv = Acton.Env.addMod (S.modname parsed) imps tenv mdoc accEnv
          return (newAccEnv, accModules ++ [(takeFileName modulePath, cpstyled, lifted)])

    (_, modules) <- foldM processModule (env0, []) modulePaths
    return modules

  forM_ modules $ \(modName, cpstyled, lifted) ->
    genTests "Lambda Lifting" dir modName cpstyled lifted

-- pass 8 Boxing
testBoxing :: Acton.Env.Env0 -> [String] -> Spec
testBoxing env0 modulePaths = do
  let dir = "test" </> "8-boxing"

  modules <- runIO $ do
    let processModule (accEnv, accModules) modulePath = do
          (env, parsed) <- parseAct accEnv modulePath
          kchecked <- Acton.Kinds.check env parsed
          (nmod, tchecked, env0Typed, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
          let I.NModule imps tenv mdoc = nmod
          (normalized, normEnv) <- Acton.Normalizer.normalize env0Typed tchecked
          (deacted, deactEnv) <- Acton.Deactorizer.deactorize normEnv normalized
          (cpstyled, cpsEnv) <- Acton.CPS.convert deactEnv deacted
          (lifted,liftEnv) <- Acton.LambdaLifter.liftModule cpsEnv cpstyled
          boxed <- Acton.Boxing.doBoxing liftEnv lifted
          let newAccEnv = Acton.Env.addMod (S.modname parsed) imps tenv mdoc accEnv
          return (newAccEnv, accModules ++ [(takeFileName modulePath, lifted, boxed)])

    (_, modules) <- foldM processModule (env0, []) modulePaths
    return modules

  forM_ modules $ \(modName, lifted, boxed) ->
    genTests "Boxing" dir modName lifted boxed

-- pass 9 CodeGen
testCodeGen :: Acton.Env.Env0 -> [String] -> Spec
testCodeGen env0 modulePaths = do
  let dir = "test" </> "9-codegen"

  modules <- runIO $ do
    let processModule (accEnv, accModules) modulePath = do
          (env, parsed) <- parseAct accEnv modulePath
          kchecked <- Acton.Kinds.check env parsed
          (nmod, tchecked, env0Typed, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
          let I.NModule imps tenv mdoc = nmod
          (normalized, normEnv) <- Acton.Normalizer.normalize env0Typed tchecked
          (deacted, deactEnv) <- Acton.Deactorizer.deactorize normEnv normalized
          (cpstyled, cpsEnv) <- Acton.CPS.convert deactEnv deacted
          (lifted,liftEnv) <- Acton.LambdaLifter.liftModule cpsEnv cpstyled
          boxed <- Acton.Boxing.doBoxing liftEnv lifted
          let act_file = "test" </> "src" </> modulePath ++ ".act"
          srcText <- readFile act_file
          let srcbase = "test" </> "src" </> modulePath
          (n,h,c) <- Acton.CodeGen.generate liftEnv srcbase srcText True boxed "test-hash"
          let newAccEnv = Acton.Env.addMod (S.modname parsed) imps tenv mdoc accEnv
          return (newAccEnv, accModules ++ [(takeFileName modulePath, boxed, n, h, c)])

    (_, modules) <- foldM processModule (env0, []) modulePaths
    return modules

  forM_ modules $ \(modName, boxed, n, h, c) -> do
    let pass_name = "CodeGen"
    let input_golden = dir </> modName ++ ".input"
        h_golden = dir </> modName ++ ".h"
        c_golden = dir </> modName ++ ".c"

    describe modName $ do
      it ("Check " ++ pass_name ++ " input") $ do
        goldenTextFile input_golden $ return $ T.pack $ Pretty.print boxed
      it ("Check " ++ pass_name ++ " .h output") $ do
        goldenTextFile h_golden $ return $ T.pack $ Pretty.print h
      it ("Check " ++ pass_name ++ " .c output") $ do
        goldenTextFile c_golden $ return $ T.pack $ Pretty.print c


-- pass 9 CodeGen, targeted: run the full pipeline (through Boxing) and assert that
-- specific substrings appear in the generated C, without a brittle full-file golden.
codeGenCFor :: Acton.Env.Env0 -> String -> IO String
codeGenCFor env0 modulePath = do
  (env, parsed) <- parseAct env0 modulePath
  kchecked <- Acton.Kinds.check env parsed
  (nmod, tchecked, env0Typed, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
  (normalized, normEnv) <- Acton.Normalizer.normalize env0Typed tchecked
  (deacted, deactEnv) <- Acton.Deactorizer.deactorize normEnv normalized
  (cpstyled, cpsEnv) <- Acton.CPS.convert deactEnv deacted
  (lifted, liftEnv) <- Acton.LambdaLifter.liftModule cpsEnv cpstyled
  boxed <- Acton.Boxing.doBoxing liftEnv lifted
  let act_file = "test" </> "src" </> modulePath ++ ".act"
  srcText <- readFile act_file
  let srcbase = "test" </> "src" </> modulePath
  (_, _, c) <- Acton.CodeGen.generate liftEnv srcbase srcText True boxed "test-hash"
  return c

testCodeGenContains :: Acton.Env.Env0 -> String -> [String] -> Spec
testCodeGenContains env0 modulePath expected = do
  c <- runIO $ codeGenCFor env0 modulePath

  describe modulePath $
    forM_ expected $ \sub ->
      it ("generated C contains " ++ show sub) $
        c `shouldContain` sub

testCodeGenDoesNotContain :: Acton.Env.Env0 -> String -> [String] -> Spec
testCodeGenDoesNotContain env0 modulePath forbidden = do
  c <- runIO $ codeGenCFor env0 modulePath

  describe modulePath $
    forM_ forbidden $ \sub ->
      it ("generated C does not contain " ++ show sub) $
        c `shouldSatisfy` (not . isInfixOf sub)


testDocstrings :: Acton.Env.Env0 -> String -> Spec
testDocstrings env0 testname = do
  (env, parsed) <- parseAct env0 testname

  kchecked <- liftIO $ Acton.Kinds.check env parsed
  (nmod, _, _, _) <- liftIO $ Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
  let I.NModule _ tenv mdoc = nmod

  -- Extract docstrings from the parsed AST
  let S.Module _ _ _ stmts = parsed
      extractDeclDocstrings (S.Decl _ decls) = concatMap extractDocFromDecl decls
      extractDeclDocstrings _ = []

      extractDocFromDecl (S.Def _ n _ _ _ _ _ _ _ ddoc) = [(S.nstr n, ddoc)]
      extractDocFromDecl (S.Class _ n _ _ _ _ ddoc) = [(S.nstr n, ddoc)]
      extractDocFromDecl (S.Actor _ n _ _ us _ _ _ ddoc) = [(S.nstr n, ddoc)]
      extractDocFromDecl (S.Protocol _ n _ _ _ ddoc) = [(S.nstr n, ddoc)]
      extractDocFromDecl (S.Extension _ _ _ _ _ ddoc) = [("extension", ddoc)]

      docstrings = concatMap extractDeclDocstrings stmts

  describe testname $ do
    -- Basic functionality tests
    it "extracts module docstrings" $ do
      case mdoc of
        Just doc -> do
          doc `shouldContain` "Test module"
          doc `shouldContain` "{braces}"
        Nothing -> expectationFailure "Module docstring not extracted"

    it "extracts function docstrings" $ do
      case lookup "test_function" docstrings of
        Just (Just doc) -> doc `shouldContain` "Test function"
        Just Nothing -> expectationFailure "Function should have docstring"
        Nothing -> expectationFailure "Function not found"

    it "handles functions without docstrings" $ do
      case lookup "no_docstring_function" docstrings of
        Just Nothing -> return ()  -- Expected: no docstring
        Just (Just _) -> expectationFailure "Function should not have docstring"
        Nothing -> expectationFailure "Function not found"

    it "extracts class docstrings" $ do
      case lookup "TestClass" docstrings of
        Just (Just doc) -> doc `shouldContain` "Test class"
        Just Nothing -> expectationFailure "Class should have docstring"
        Nothing -> expectationFailure "Class not found"

    it "extracts actor docstrings" $ do
      case lookup "TestActor" docstrings of
        Just (Just doc) -> doc `shouldContain` "Test actor"
        Just Nothing -> expectationFailure "Actor should have docstring"
        Nothing -> expectationFailure "Actor not found"

    it "extracts protocol docstrings" $ do
      case lookup "TestProtocol" docstrings of
        Just (Just doc) -> doc `shouldContain` "Test protocol"
        Just Nothing -> expectationFailure "Protocol should have docstring"
        Nothing -> expectationFailure "Protocol not found"

    it "extracts extension docstrings" $ do
      case lookup "extension" docstrings of
        Just (Just doc) -> doc `shouldContain` "Extension"
        Just Nothing -> expectationFailure "Extension should have docstring"
        Nothing -> expectationFailure "Extension not found"

    -- Edge case tests
    it "ignores non-first string statements" $ do
      case lookup "function_with_non_first_string" docstrings of
        Just Nothing -> return ()  -- Expected: no docstring
        Just (Just _) -> expectationFailure "Non-first string should not be docstring"
        Nothing -> expectationFailure "Function not found"

    it "extracts only first string as docstring" $ do
      case lookup "function_with_multiple_strings" docstrings of
        Just (Just doc) -> do
          doc `shouldContain` "First string is docstring"
          when ("Second string" `isInfixOf` doc) $
            expectationFailure "Later strings should not be in docstring"
        Just Nothing -> expectationFailure "Function should have docstring"
        Nothing -> expectationFailure "Function not found"

    it "does not treat f-prefixed strings as docstrings" $ do
      case lookup "function_with_f_prefix_docstring" docstrings of
        Just Nothing -> return ()
        Just (Just _) -> expectationFailure "f-prefixed string should not be docstring"
        Nothing -> expectationFailure "Function not found"

    it "handles single quote docstrings" $ do
      case lookup "function_with_single_quotes" docstrings of
        Just (Just doc) -> doc `shouldContain` "Single quote"
        Just Nothing -> expectationFailure "Function should have docstring"
        Nothing -> expectationFailure "Function not found"

    it "handles triple single quote docstrings" $ do
      case lookup "function_with_triple_single_quotes" docstrings of
        Just (Just doc) -> doc `shouldContain` "Triple quote"
        Just Nothing -> expectationFailure "Function should have docstring"
        Nothing -> expectationFailure "Function not found"

    it "handles mixed quotes in docstrings" $ do
      case lookup "function_with_mixed_quotes" docstrings of
        Just (Just doc) -> doc `shouldContain` "Mixed 'quotes'"
        Just Nothing -> expectationFailure "Function should have docstring"
        Nothing -> expectationFailure "Function not found"

    it "does not interpolate docstrings" $ do
      case lookup "function_with_braces_docstring" docstrings of
        Just (Just doc) -> doc `shouldContain` "{braces}"
        Just Nothing -> expectationFailure "Function should have docstring"
        Nothing -> expectationFailure "Function not found"

    it "handles empty docstrings" $ do
      case lookup "function_empty_docstring" docstrings of
        Just (Just doc) -> doc `shouldBe` ""
        Just Nothing -> expectationFailure "Function should have empty docstring"
        Nothing -> expectationFailure "Function not found"

    it "ignores strings in control flow" $ do
      case lookup "function_with_control_flow" docstrings of
        Just Nothing -> return ()  -- Expected: no docstring
        Just (Just _) -> expectationFailure "String in control flow should not be docstring"
        Nothing -> expectationFailure "Function not found"

    it "handles functions with just docstrings" $ do
      case lookup "function_just_docstring" docstrings of
        Just (Just doc) -> doc `shouldContain` "Just a docstring"
        Just Nothing -> expectationFailure "Function should have docstring"
        Nothing -> expectationFailure "Function not found"

testShowBoolInheritance :: Acton.Env.Env0 -> Spec
testShowBoolInheritance env0 = describe "Inherited Show and Bool witnesses" $ do
  let check label source = liftIO $ do
        let mn = S.modName [label]
        parsed <- P.parseModule mn ("<" ++ label ++ ">") (unlines source) Nothing
        env <- Acton.Env.mkEnv systemTypes env0 parsed
        kinded <- Acton.Kinds.check env parsed
        result@(iface, typed, _, _) <- Acton.Types.reconstruct Nothing Nothing env kinded Nothing
        E.evaluate (rnf iface `seq` rnf typed)
        pure result
      extensions (I.NModule _ te _) = [n | (n, I.NExt{}) <- te]
      keep =
        [ "def keep[A(Show, Bool)](x: A) -> A:"
        , "    return x"
        ]

  it "declares both protocols and supplies the four root extensions" $ do
    Acton.Env.isProto env0 Builtin.qnShow `shouldBe` True
    Acton.Env.isProto env0 Builtin.qnBoolProtocol `shouldBe` True
    forM_ [Builtin.tValue, Builtin.tObject] $ \t ->
      forM_ [Builtin.pShow, Builtin.pBoolProtocol] $ \p ->
        Solver.hasWitness (TypeEnv.initTypeEnv env0) t p `shouldBe` True

  forM_ [("value", ""), ("object", "(object)")] $ \(label, base) ->
    it ("preserves a generic result type using inherited " ++ label ++ " defaults") $ do
      (iface, typed, _, _) <- check ("show_bool_" ++ label)
        ([ "class Example" ++ base ++ ":", "    pass" ] ++ keep ++
         [ "def use(x: Example) -> Example:", "    return keep(x)" ])
      extensions iface `shouldBe` []
      let listing = Pretty.print typed
      listing `shouldSatisfy` isInfixOf "keep@[Example]"
      listing `shouldSatisfy` isInfixOf ("__builtin__.ShowD_" ++ label ++ "()")
      listing `shouldSatisfy` isInfixOf ("__builtin__.BoolD_" ++ label ++ "()")

  it "does not constrain the fields of a class using default formatting" $ do
    (iface, _, _, _) <- check "show_bool_fields"
      ([ "class Box[A]:", "    item: A"
       , "    def __init__(self, item: A):", "        self.item = item"
       , "class Plain:", "    pass" ] ++ keep ++
       [ "def use(x: Box[Plain]) -> Box[Plain]:", "    return keep(x)" ])
    extensions iface `shouldBe` []

  it "preserves supplied generic evidence ahead of inherited defaults" $ do
    (_, typed, _, _) <- check "show_bool_evidence"
      [ "def display[A(Show)](x: A) -> str:", "    return Show.__str__(x)"
      , "def truth[A(Bool)](x: A) -> bool:", "    return Bool.__bool__(x)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "return W_ShowD_A.__str__(x)"
    listing `shouldSatisfy` isInfixOf "return W_BoolD_A.__bool__(x)"
    listing `shouldSatisfy` (not . isInfixOf "ShowD_value()")
    listing `shouldSatisfy` (not . isInfixOf "BoolD_value()")

  it "uses the class bound when an unconstrained generic needs a default" $ do
    (_, typed, _, _) <- check "show_bool_unconstrained"
      [ "def display[A](x: A) -> str:", "    return Show.__str__(x)"
      , "def truth[A](x: A) -> bool:", "    return Bool.__bool__(x)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "ShowD_value()"
    listing `shouldSatisfy` isInfixOf "BoolD_value()"

  it "keeps existing generic dict signatures valid with default key formatting" $ do
    (_, typed, _, _) <- check "keyerror_default_key"
      [ "def lookup[K(Hashable),V](d: dict[K,V], key: K) -> V:"
      , "    return d[key]" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "MappingD_dict@[K, V](W_HashableD_K,"
    listing `shouldSatisfy` isInfixOf "ShowD_value()"

  it "forwards explicit key Show evidence into builtin Mapping witnesses" $ do
    (_, typed, _, _) <- check "keyerror_supplied_key"
      [ "def lookup[K(Hashable,Show),V](d: dict[K,V], key: K) -> V:"
      , "    return d[key]"
      , "def frozen[K(Hashable,Show),V](d: idict[K,V], key: K) -> V:"
      , "    return d[key]" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "MappingD_dict@[K, V](W_HashableD_K, W_ShowD_K)"
    listing `shouldSatisfy` isInfixOf "IMappingD_idict@[K, V](W_HashableD_K, W_ShowD_K)"
    listing `shouldSatisfy` (not . isInfixOf "ShowD_value()")

  it "instantiates captured witnesses in an inherited generic extension" $ do
    (_, typed, _, _) <- check "show_bool_parent_capture"
      [ "class Parent[A]:", "    item: A"
      , "    def __init__(self, item: A):", "        self.item = item"
      , "class Child[A](Parent[A]):", "    pass"
      , "class Plain:", "    pass"
      , "extension Parent[A(Show)](Show):"
      , "    def __str__(self) -> str:", "        return Show.__str__(self.item)"
      , "    def __repr__(self) -> str:", "        return Show.__repr__(self.item)"
      , "def keep[A(Show)](x: A) -> A:", "    return x"
      , "def use(x: Child[Plain]) -> Child[Plain]:", "    return keep(x)" ]
    Pretty.print typed `shouldSatisfy` isInfixOf "ShowD_Parent@[Plain]("

  it "uses the nearest class implementation in a bound type variable" $ do
    (_, typed, _, _) <- check "show_bool_class_bound"
      [ "class Parent:", "    pass", "class Child(Parent):", "    pass"
      , "extension Parent(Show):"
      , "    def __str__(self) -> str:", "        return \"parent\""
      , "    def __repr__(self) -> str:", "        return \"Parent()\""
      , "def display[A(Child)](x: A) -> str:", "    return Show.__str__(x)" ]
    Pretty.print typed `shouldSatisfy` isInfixOf "ShowD_Parent()"

  it "does not inherit an unrelated Self-producing protocol" $ do
    let src =
          [ "protocol Show:", "    clone: () -> Self"
          , "class Parent:", "    pass", "class Child(Parent):", "    pass"
          , "extension Parent(Show):"
          , "    def clone(self) -> Parent:", "        return self"
          , "def keep[A(Show)](x: A) -> A:", "    return x"
          , "def use(x: Child) -> Child:", "    return keep(x)" ]
    result <- liftIO $ E.try $ do
      let mn = S.modName ["show_bool_unrelated"]
      parsed <- P.parseModule mn "<show_bool_unrelated>" (unlines src) Nothing
      env <- Acton.Env.mkEnv systemTypes env0 parsed
      kinded <- Acton.Kinds.check env parsed
      (_, typed, _, _) <- Acton.Types.reconstruct Nothing Nothing env kinded Nothing
      E.evaluate (rnf typed)
    case result of
      Left (_ :: TypeError) -> pure ()
      Right _ -> expectationFailure "A parent clone cannot produce an arbitrary child"

  it "declares direct Show/Bool witnesses for native builtin types" $ do
    let env = TypeEnv.initTypeEnv env0
    forM_ ["int", "i32", "i16", "i8", "u64", "u32", "u16", "u8", "u1"
          ,"bigint", "float", "bool", "complex", "str", "bytes", "bytearray"
          ,"slice", "range", "hasher", "bitarray", "bitset"] $ \name -> do
      let t = S.tCon (S.TC (Builtin.gBuiltin (S.name name)) [])
      forM_ [Builtin.pShow, Builtin.pBoolProtocol] $ \p ->
        length (Solver.findWitness env t p) `shouldBe` 1

  it "captures the element Show witness for list formatting" $ do
    typed <- typecheckSource env0 "show_builtin_list" $ unlines
      [ "def render[A(Show)](xs: list[A]) -> str:"
      , "    return Show.__repr__(xs)" ]
    Pretty.print typed `shouldSatisfy` isInfixOf "ShowD_list@[A](W_ShowD_A)"

  it "does not require Show to test the truth of a list" $ do
    typed <- typecheckSource env0 "bool_builtin_list" $ unlines
      [ "def truth(xs: list[(int)->str]) -> bool:"
      , "    return Bool.__bool__(xs)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "BoolD_list@"
    listing `shouldSatisfy` (not . isInfixOf "ShowD_")

  it "keeps array formatting evidence for an opaque generic element" $ do
    typed <- typecheckSource env0 "show_builtin_array" $ unlines
      [ "def render[A(ArrayElement)](xs: array[A]) -> str:"
      , "    return Show.__str__(xs)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "ShowD_array@[A]("
    listing `shouldSatisfy` isInfixOf "ShowD_value()"

  it "derives optional Show and Bool from the supplied present-value evidence" $ do
    typed <- typecheckSource env0 "show_bool_optional" $ unlines
      [ "def render[A(Show)](x: ?A) -> str:", "    return Show.__repr__(x)"
      , "def truth[A(Bool)](x: ?A) -> bool:", "    return Bool.__bool__(x)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "$ShowOpt@[A](W_ShowD_A)"
    listing `shouldSatisfy` isInfixOf "$BoolOpt@[A](W_BoolD_A)"

  it "derives tuple Show from component evidence, including keyword rows" $ do
    typed <- typecheckSource env0 "show_tuple" $ unlines
      [ "def render[A(Show)](x: (A, label: str)) -> str:"
      , "    return Show.__str__(x)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "$ShowTuple@"
    listing `shouldSatisfy` isInfixOf "W_ShowD_A"
    listing `shouldSatisfy` isInfixOf "ShowD_str()"

  it "typechecks the native variadic evidence regression" $ do
    src <- liftIO $ readFile "../../test/regression_auto/show_variadic_evidence.act"
    typed <- typecheckSource env0 "show_variadic_evidence" src
    Pretty.print typed `shouldSatisfy` isInfixOf "W_ShowD_"

  it "uses root Show and Bool defaults for actor references before deactorization" $ do
    typed <- typecheckSource env0 "show_bool_actor_defaults" $ unlines
      [ "actor Worker():", "    pass"
      , "def convert(x: Worker) -> (str, str, bool):"
      , "    return (str(x), repr(x), bool(x))" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "ShowD_value()"
    listing `shouldSatisfy` isInfixOf "BoolD_value()"

  it "infers callback receivers before selecting inherited Show evidence" $ do
    typed <- typecheckSource env0 "show_callback_inference" $ unlines
      [ "emit: [P(Show)] => (*P) -> None"
      , "def emit(*args):"
      , "    pass"
      , ""
      , "actor Channel():"
      , "    def cb_install(callback: action(Channel, bytes) -> None):"
      , "        pass"
      , "    def write(data: bytes):"
      , "        pass"
      , "    def close():"
      , "        pass"
      , ""
      , "actor Server(conn):"
      , "    def on_receive(c, data):"
      , "        emit(c, data)"
      , "        c.write(data)"
      , "        c.close()"
      , ""
      , "actor Listener():"
      , "    def accept(c):"
      , "        s = Server(c)"
      , "        c.cb_install(s.on_receive)"
      , "    action def __startup__():"
      , "        accept(Channel())" ]
    Pretty.print typed `shouldSatisfy` isInfixOf "ShowD_value()"

  it "carries Show evidence through inferred variadic wrappers" $ do
    typed <- typecheckSource env0 "show_variadic_forward" $ unlines
      [ "def render(*args) -> str:", "    return str(args)"
      , "def forward(*args) -> str:", "    return render(*args)"
      , "def supplied[A(Show)](x: A) -> str:", "    return forward(x, [x])" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "W_ShowD_A"
    listing `shouldSatisfy` (not . isInfixOf "ShowD_value()")
    case findTypedDef "render" typed of
      Just d -> S.qbinds d `shouldSatisfy` any (\(S.QBind v _) -> S.tvkind v == S.PRow)
      Nothing -> expectationFailure "missing inferred variadic function"

  it "preserves inferred row evidence in an imported interface" $ do
    (iface, _, _, _) <- check "show_row_provider"
      [ "def render(*args) -> str:", "    return str(args)" ]
    let I.NModule imports stored doc = iface
        entries = Data.Binary.decode (Data.Binary.encode stored)
        env1 = Acton.Env.addMod (S.modName ["show_row_provider"]) imports entries doc env0
    typed <- typecheckSource env1 "show_row_consumer" $ unlines
      [ "import show_row_provider"
      , "def forward(*args) -> str:", "    return show_row_provider.render(*args)"
      , "def supplied[A(Show)](x: A) -> str:", "    return forward(x, [x])" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "W_ShowD_A"
    listing `shouldSatisfy` (not . isInfixOf "ShowD_value()")

  it "matches a variadic Show signature and preserves keyword defaults" $ do
    typed <- typecheckSource env0 "show_variadic_signature" $ unlines
      [ "render: [P(Show)] => (*P, end: str) -> str"
      , "def render(*args, end: str=\"done\") -> str:", "    return str(args) + end"
      , "def forward(*args) -> str:", "    return render(*args)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "W_ShowD_P"
    listing `shouldSatisfy` isInfixOf "end = \"done\""
    listing `shouldSatisfy` (not . isInfixOf "ShowD_value()")

  it "accepts supplied Show bounds on positional and keyword rows" $ do
    typed <- typecheckSource env0 "show_open_rows" $ unlines
      [ "def positional[P(Show)](xs: (*P)) -> str:", "    return str(xs)"
      , "def keyword[K(Show)](xs: (**K)) -> str:", "    return repr(xs)"
      , "def extend[P(Show)](xs: (int, *P)) -> str:", "    return str(xs)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "W_ShowD_P"
    listing `shouldSatisfy` isInfixOf "W_ShowD_K"
    listing `shouldSatisfy` (not . isInfixOf "ShowD_value()")

  it "rejects a rigid row without its required Show evidence" $ do
    result <- liftIO $ E.try $ do
      let mn = S.modName ["show_missing_row_bound"]
          src = "def render[P](xs: (*P)) -> str:\n    return str(xs)\n"
      parsed <- P.parseModule mn "<show_missing_row_bound>" src Nothing
      env <- Acton.Env.mkEnv systemTypes env0 parsed
      kinded <- Acton.Kinds.check env parsed
      (_, typed, _, _) <- Acton.Types.reconstruct Nothing Nothing env kinded Nothing
      E.evaluate (rnf typed)
    case result of
      Left (_ :: TypeError) -> pure ()
      Right _ -> expectationFailure "An unconstrained row must not use value's default Show witness"

  it "does not require element evidence for tuple truth" $ do
    typed <- typecheckSource env0 "bool_tuple" $ unlines
      [ "def truth(x: ((int)->str,)) -> bool:"
      , "    return Bool.__bool__(x)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "$BoolTuple@"
    listing `shouldSatisfy` (not . isInfixOf "BoolD_value")

  it "supports tuple truth with an open row and no component evidence" $ do
    typed <- typecheckSource env0 "bool_tuple_open" $ unlines
      [ "def truth(x: (first: int, **)) -> bool:"
      , "    return Bool.__bool__(x)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "$BoolTuple@"
    listing `shouldSatisfy` (not . isInfixOf "BoolD_value")

  it "uses dedicated Show and Bool evidence for None" $ do
    typed <- typecheckSource env0 "show_bool_none" $ unlines
      [ "def display() -> str:", "    return Show.__str__(None)"
      , "def truth() -> bool:", "    return Bool.__bool__(None)" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "$wShowNone"
    listing `shouldSatisfy` isInfixOf "$wBoolNone"

  it "preserves optional and tuple types in generic Show/Bool calls" $ do
    (_, typed, _, _) <- check "show_bool_structural_keep"
      (keep ++ [ "def optional(x: ?int) -> ?int:", "    return keep(x)"
               , "def tuple(x: (int, str)) -> (int, str):", "    return keep(x)" ])
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "keep@[?__builtin__.int]"
    listing `shouldSatisfy` isInfixOf "keep@[(__builtin__.int, __builtin__.str)]"

  it "passes supplied evidence to ordinary str, repr and bool conversion" $ do
    typed <- typecheckSource env0 "show_bool_typed_conversions" $ unlines
      [ "def convert[A(Show, Bool)](x: A) -> (str, str, bool):"
      , "    return (str(x), repr(x), bool(x))" ]
    let listing = Pretty.print typed
    forM_ ["str@[A](W_ShowD_A", "repr@[A](W_ShowD_A", "bool@[A](W_BoolD_A"] $ \call ->
      listing `shouldSatisfy` isInfixOf call
    listing `shouldSatisfy` (not . isInfixOf "ShowD_value()")
    listing `shouldSatisfy` (not . isInfixOf "BoolD_value()")

  it "requires the supplied Bool evidence in generic conditions" $ do
    typed <- typecheckSource env0 "show_bool_typed_conditions" $ unlines
      [ "def truth[A(Bool)](x: A) -> bool:"
      , "    if x:", "        return True", "    return False" ]
    Pretty.print typed `shouldSatisfy` isInfixOf "if W_BoolD_A.__bool__(x):"

  it "preserves the operand type of generic and/or" $ do
    typed <- typecheckSource env0 "show_bool_typed_andor" $ unlines
      [ "def either[A(Bool)](x: A, y: A) -> A:", "    return x or y"
      , "def both[A(Bool)](x: A, y: A) -> A:", "    return x and y" ]
    let listing = Pretty.print typed
    listing `shouldSatisfy` isInfixOf "W_BoolD_A.__bool__("
    listing `shouldSatisfy` (not . isInfixOf "BoolD_value()")

-- Tests for uninitialized class attribute checking

testAttributesInitialization :: Acton.Env.Env0 -> Spec
testAttributesInitialization env0 = do
  describe "Class Attribute Initialization Check" $ do
    testTypeSuccess env0 "class_init_attrs/init_basic"
    testTypeSuccess env0 "class_init_attrs/init_inferred_only"
    testTypeError   env0 "class_init_attrs/uninit_basic"
    testTypeError   env0 "class_init_attrs/uninit_basic_inferred"

    testTypeSuccess env0 "class_init_attrs/init_multiple"
    testTypeError   env0 "class_init_attrs/uninit_partial"

    testTypeSuccess env0 "class_init_attrs/init_inherited"
    testTypeError   env0 "class_init_attrs/uninit_inherited"
    testTypeSuccess env0 "class_init_attrs/init_parent_call"
    testTypeSuccess env0 "class_init_attrs/init_mixed_parent_self"
    testTypeSuccess env0 "class_init_attrs/init_grandparent_call"
    testTypeError   env0 "class_init_attrs/uninit_no_parent_init"
    testTypeError   env0 "class_init_attrs/uninit_grandparent"
    testTypeError   env0 "class_init_attrs/uninit_grandparent2"
    testTypeSuccess env0 "class_init_attrs/init_no_init_uses_parent"

    testTypeSuccess env0 "class_init_attrs/init_conditional"

    testTypeSuccess env0 "class_init_attrs/init_nested_if"
    testTypeSuccess env0 "class_init_attrs/init_nested_if_raise"
    testTypeError   env0 "class_init_attrs/uninit_nested_if"
    testTypeError   env0 "class_init_attrs/uninit_elif_missing"

    testTypeSuccess env0 "class_init_attrs/init_try_except"
    testTypeSuccess env0 "class_init_attrs/init_try_finally"
    testTypeSuccess env0 "class_init_attrs/init_try_except_finally"
    testTypeError   env0 "class_init_attrs/uninit_try_except"
    testTypeSuccess env0 "class_init_attrs/init_try_except_raise"
    testTypeSuccess env0 "class_init_attrs/init_try_else_combined"
    testTypeSuccess env0 "class_init_attrs/init_multiple_except_handlers"
    testTypeSuccess env0 "class_init_attrs/init_except_raise_after_assignment"
    testTypeSuccess env0 "class_init_attrs/init_try_inside_if"
    testTypeSuccess env0 "class_init_attrs/init_constant_condition"
    testTypeSuccess env0 "class_init_attrs/init_raise_after_assignment"
    testTypeSuccess env0 "class_init_attrs/init_both_branches_with_raise"
    testTypeSuccess env0 "class_init_attrs/init_elif_raise_after_assignment"
    testTypeSuccess env0 "class_init_attrs/init_after_statements"

    testTypeSuccess env0 "class_init_attrs/init_self_attr_access"
    testTypeSuccess env0 "class_init_attrs/init_self_attr_in_expr"
    testTypeError   env0 "class_init_attrs/uninit_self_attr_access"
    testTypeSuccess env0 "class_init_attrs/init_self_attr_conditional"
    testTypeSuccess env0 "class_init_attrs/init_self_attr_in_loop"
    testTypeError   env0 "class_init_attrs/uninit_method_reference"

    testTypeSuccess env0 "class_init_attrs/init_function_call"
    testTypeSuccess env0 "class_init_attrs/init_nested_function_call"
    testTypeError   env0 "class_init_attrs/uninit_method_call"
    testTypeError   env0 "class_init_attrs/uninit_method_call_assign"
    testTypeSuccess env0 "class_init_attrs/init_actor"
    testTypeSuccess env0 "class_init_attrs/init_actor_call"

    testTypeSuccess env0 "class_init_attrs/init_notimplemented"
    testTypeSuccess env0 "class_init_attrs/init_notimpl_call"
    testTypeError   env0 "class_init_attrs/uninit_notimpl_call_other"
    testTypeError   env0 "class_init_attrs/uninit_augmented_assign"
    testTypeError   env0 "class_init_attrs/uninit_for_loop"
    testTypeSuccess env0 "class_init_attrs/init_after_loop"
    testTypeSuccess env0 "class_init_attrs/init_after_while"
    testTypeError   env0 "class_init_attrs/uninit_loop_references_self"
    testTypeError   env0 "class_init_attrs/uninit_init_in_method"
    testTypeError   env0 "class_init_attrs/uninit_return_early"

    testTypeError   env0 "class_init_attrs/uninit_self_reference"
    testTypeSuccess env0 "class_init_attrs/init_self_attr_reference"
    testTypeError   env0 "class_init_attrs/uninit_self_in_list"

    testTypeSuccess env0 "class_init_attrs/init_loop_break"
    testTypeSuccess env0 "class_init_attrs/init_loop_continue"
    testTypeSuccess env0 "class_init_attrs/init_assert"
    testTypeSuccess env0 "class_init_attrs/init_assert_with_self"
    testTypeError   env0 "class_init_attrs/uninit_assert_uninit_attr"
    testTypeSuccess env0 "class_init_attrs/init_delete"
    testTypeSuccess env0 "class_init_attrs/init_nested_function"
    testTypeError   env0 "class_init_attrs/uninit_nested_function_with_self"
    testTypeError   env0 "class_init_attrs/uninit_nested_function_escape"

    testTypeSuccess env0 "class_init_attrs/init_function_attr"
    testTypeError   env0 "class_init_attrs/uninit_function_attr"
    testTypeError   env0 "class_init_attrs/assign_inherited_method"
    testTypeError   env0 "class_init_attrs/assign_own_method"


-- Test a file that should produce a type error
-- Path can be "testname" or "subdir/testname"
testTypeError :: Acton.Env.Env0 -> String -> Spec
testTypeError env0 path = do
  let (subdir, testname) = case break (=='/') path of
                             (name, "") -> ("", name)
                             (dir, '/':name) -> (dir, name)
                             _ -> error $ "Invalid test path: " ++ path
      act_file = "test" </> "src" </> path ++ ".act"
      golden_file = "test" </> "3-types" </> path ++ ".golden"
      -- For error display, use just the basename like acton does
      display_file = testname ++ ".act"

  it testname $ do
    goldenTextFile golden_file $ liftIO $ do
      -- Read the source file for error formatting
      srcContent <- readFile act_file

      result <- E.try $ do
        (env, parsed) <- parseAct env0 path
        kchecked <- Acton.Kinds.check env parsed
        (nmod, tchecked, _, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
        -- Force evaluation to trigger any lazy exceptions
        E.evaluate $ length (show tchecked)
        return ()

      case result of
        Left (e :: E.SomeException) -> do
          -- Format the error like acton does
          let diagnostic = case E.fromException e :: Maybe TypeError of
                Just typeErr ->
                  -- Use the typeReport function to format all TypeError variants with richer diagnostics
                  let report = typeReport typeErr display_file srcContent
                      diag = addReport mempty report
                  in addFile diag display_file srcContent
                _ -> case E.fromException e :: Maybe CompilationError of
                  Just (IllegalSigOverride n) ->
                    Diag.actErrToDiagnostic "Compilation error" display_file srcContent (loc n) ("Illegal signature override: " ++ prettyText n)
                  Just (OtherError loc msg) ->
                    Diag.actErrToDiagnostic "Compilation error" display_file srcContent loc msg
                  Just compErr ->
                    -- For other compilation errors, use the default show instance
                    Diag.actErrToDiagnostic "Compilation error" display_file srcContent (loc compErr) (show compErr)
                  _ ->
                    -- For now, just use the default formatting for other errors
                    let diagnostic = addReport mempty $ Err (Just "error") (show e) [] []
                    in addFile diagnostic display_file srcContent

          -- Pretty print the diagnostic
          return $ T.pack $ show $
            unAnnotate (prettyDiagnostic WithoutUnicode (TabSize 4) diagnostic)
        Right _ ->
          return $ T.pack "ERROR: Expected type error but compilation succeeded"

-- Test a file that should type check successfully
-- Path can be "testname" or "subdir/testname"
testTypeSuccess :: Acton.Env.Env0 -> String -> Spec
testTypeSuccess env0 path = do
  let testname = takeBaseName path
      act_file = "test" </> "src" </> path ++ ".act"

  it testname $ do
    result <- E.try $ do
      (env, parsed) <- parseAct env0 path
      kchecked <- Acton.Kinds.check env parsed
      (nmod, tchecked, _, _) <- Acton.Types.reconstruct Nothing Nothing env kchecked Nothing
      -- Force evaluation to trigger any lazy exceptions
      E.evaluate $ length (show tchecked)
      return ()

    case result of
      Left (e :: E.SomeException) ->
        expectationFailure $ "Expected success but got error: " ++ show e
      Right _ ->
        return ()
