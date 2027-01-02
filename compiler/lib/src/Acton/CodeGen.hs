-- Copyright (C) 2019-2021 Data Ductus AB
--
-- Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
--
-- 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
--
-- 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
--
-- 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.
--
-- THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
--

{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances, FlexibleContexts, DeriveGeneric #-}
module Acton.CodeGen where

import qualified Data.Set
import qualified Data.HashSet as HashSet
import qualified Data.List
import qualified Data.Map.Strict as Map
import qualified Acton.Env
import Utils
import Pretty
import Acton.Syntax
import Acton.Names
import Acton.Builtin
import Acton.Printer
import Acton.Prim
import Acton.BuiltinCalls
import Acton.NameInfo
import Acton.Env
import Acton.QuickType
import Acton.Subst
import Acton.Transform (termsubst)
import Acton.Embed (embedExprs, pathDigits)
import Acton.ExtSource (ExtLang(..))
import qualified Acton.Boxing as B
import qualified Acton.Specialise as Spec
import qualified Acton.LoopOpt as Loop
import qualified Acton.ZigSyntax as Zig
import Acton.LoopOpt (isNormalizedForIterator, RangeBounds(..))
import qualified Acton.WitnessSharing as W
import Data.Functor.Identity (Identity(..))
import Control.Monad (foldM, guard)
import Control.Monad.State.Lazy
import Prelude hiding ((<>))
import System.FilePath.Posix
import Numeric
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Char (intToDigit, isSpace, toUpper)
import Data.Int (Int64)
import Data.Word (Word8)
-- For fast SrcLoc offset->line lookup when emitting #line
import qualified Data.IntMap.Strict as IM

generate                            :: Acton.Env.Env0 -> FilePath -> String -> Bool -> Module -> String -> IO (String,String,String)
generate env srcbase srcText emitLines m hash = do
    (n,h,c,_) <- generateCode Nothing env srcbase srcText emitLines m
    return (n, tagged hash h, tagged hash c)

-- | A module's name and the text of its generated header, .c and closure
-- support fragment, each without the tag line that starts its file (see
-- 'tagged').  File builds keep mechanical support in a fragment of its own,
-- which the .c includes by the name 'supportInclude' gives.  Diagnostics and
-- golden tests request a complete listing with Nothing.
generateCode                        :: Maybe FilePath -> Acton.Env.Env0 -> FilePath -> String -> Bool -> Module -> IO (String,String,String,String)
generateCode supportInclude env srcbase srcText emitLines =
    generateOptimized supportInclude env srcbase srcText emitLines . Loop.optimize

generateOptimized                   :: Maybe FilePath -> Acton.Env.Env0 -> FilePath -> String -> Bool -> Loop.Optimized -> IO (String,String,String,String)
generateOptimized supportInclude env srcbase srcText emitLines = generateModule Map.empty supportInclude Nothing ExtC env srcbase srcText emitLines

-- | The code of a module, given the contents of its .ext.h, which the header
-- copies, and the language of its extension, which decides whether the .c
-- includes the .ext.c.
generateModule                      :: Spec.Plans -> Maybe FilePath -> Maybe String -> ExtLang -> Acton.Env.Env0 -> FilePath -> String -> Bool -> Loop.Optimized -> IO (String,String,String,String)
generateModule specialisations supportInclude extHeader extLang env srcbase srcText emitLines (Loop.Optimized m plans) =
    return (n,h,render cDoc,render supportDoc)
  where n                           = modNameToString (modname m)
        h                           = render $ hModule extHeader env0 m
        (cDoc,supportDoc)           = cModuleParts supportInclude extLang env0 srcbase srcText emitLines m
        env0                        = modX (moduleGenEnv env plans m) $ \x -> x{specialisationsX = specialisations}

-- | The environment that the code of module 'm' is generated in, with the
-- loop plans of the module.
moduleGenEnv                        :: Acton.Env.Env0 -> Loop.Plans -> Module -> GenEnv
moduleGenEnv env plans (Module m _ _ stmts)
                                    = setCStructs stmts $ shareClosureLayouts (classdefine stmts moduleEnv) stmts
  where moduleEnv                   = modX (genEnv $ setMod m env) $ \x -> x{loopPlansX = plans}

-- | The environment that the top-level declarations 'stmts' of module 'm'
-- are generated in, from its environment 'env' (moduleGenEnv): the
-- closures that share a field table and the witnesses of the module.
moduleDeclEnv                       :: GenEnv -> ModName -> [Stmt] -> GenEnv
moduleDeclEnv env m stmts           = modX (shareClosureFields (declEnv env stmts) stmts) $ \x -> x
                                        { moduleWitnessesX = Map.mapMaybe unique $ Map.fromListWith (++)
                                            [(GName m n,[e]) | Assign _ [PVar _ n _] e <- stmts, isWitness n],
                                          unboxedModuleWitnessesX = Map.fromList
                                            [(GName m n,e) | Assign _ [PVar _ n _] e <- stmts, isWitness n,
                                                 Map.lookup n moduleWrites == Just 1] }
  where moduleWrites                = Map.fromListWith (+) [(n,1 :: Int) | n <- assigned stmts, isWitness n]
        unique [e]                  = Just e
        unique _                    = Nothing

-- | The first line of each generated file of a module starts with this tag:
-- of its .c, its .h, its closure support file and its data C file.  The
-- text that 'tagged' is given follows: the file's tag in hex, in a build the
-- stamp of the compiler that wrote it, and on the .c the tag of the header
-- generated with it.
implHashTag                         :: String
implHashTag                         = "/* Acton impl hash:"

-- | The text of a generated file: its tag line, holding the given text, then
-- its body.
tagged                              :: String -> String -> String
tagged tag body                     = render (text implHashTag <+> text tag <+> text "*/") ++ "\n" ++ body

genRoot                            :: Acton.Env.Env0 -> QName -> IO String
genRoot env0 qn@(GName m n)         = do return $ render (cInclude $+$ cIncludeMods $+$ cInit $+$ cRoot)
  where env                         = genEnv $ setMod m env0
        cInclude                    = text "#include \"rts/common.h\""
        cIncludeMods                = include env "out/types" m
        cInit                       = (text "void" <+> gen env primROOTINIT <+> parens empty <+> char '{') $+$
                                       nest 4 (initName env m <> parens empty <> semi) $+$
                                       char '}'
        cRoot                       = (gen env tActor <+> gen env primROOT <+> parens empty <+> char '{') $+$
                                       nest 4 (text "return" <+> parens (gen env tActor) <> gen env primNEWACTOR <> parens (gen env qn) <> semi) $+$
                                       char '}'

-- | The C name of the function that initializes module 'm'.
initName                            :: GenEnv -> ModName -> Doc
initName env m                      = gen env (GName m initKW)

genInitName                         :: Acton.Env.Env0 -> ModName -> String
genInitName env0 m                  = render (initName (genEnv env0) m)

-- | The C name of the array that holds the content of the file that module
-- 'm' embeds by the path 'p'.  A path may hold characters that a C name
-- cannot, so the name is made from the SHA-256 of the path.
embedName                           :: GenEnv -> ModName -> String -> Doc
embedName env m p                   = gen env (GName m (name ("embed$" ++ pathDigits p)))

-- | The text of the data C file of module 'm', without the tag line that
-- starts the file (see 'tagged'): an array for each file that the module
-- embeds and that has content, filled by the C compiler from the file itself
-- (#embed).  'files' gives the path, the size and the SHA-256 of each embedded
-- file, and 'prefix' leads from the directory of the data C file to the
-- directory that the paths count from.  A file that the C compiler does not
-- load comes with its content.  Its array is filled from string literals
-- that hold each byte as an octal escape, 16 bytes a line, and has its size
-- written out, so that no zero byte follows the content.  The comment before
-- an array holds the SHA-256 of its file and not the path, which may hold
-- */.  The assertion stops the C compiler when the file has another size
-- than the one that the module was compiled with.  The text is made of lines
-- and not of a Doc, so that a writer takes the string literals of a large
-- file piece by piece.
genEmbedData                        :: Acton.Env.Env0 -> ModName -> FilePath -> [((FilePath,Integer,String), Maybe BS.ByteString)] -> String
genEmbedData env0 m prefix files    = Data.List.intercalate "\n" $
                                        [ "#pragma clang diagnostic push"
                                        , "#pragma clang diagnostic ignored \"-Wc23-extensions\"" ] ++
                                        concat [ array (render (embedName env m p)) p size sha content | ((p,size,sha),content) <- files, size > 0 ] ++
                                        [ "#pragma clang diagnostic pop" ]
  where env                         = genEnv env0
        array n p size sha content  = [ "/* " ++ sha ++ " */"
                                      , "const _Alignas(16) unsigned char " ++ n ++ "[" ++ maybe "" (show . BS.length) content ++ "] = {" ] ++
                                      maybe [ "#embed \"" ++ prefix ++ p ++ "\"" ] literals content ++
                                      [ "};"
                                      , "_Static_assert(sizeof " ++ n ++ " == " ++ show size ++ ", \"" ++ p ++ "\");" ]
        literals content
          | BS.null content         = []
          | otherwise               = ('"' : concatMap octalEscape (BS.unpack line) ++ "\"") : literals rest
          where (line, rest)        = BS.splitAt 16 content




myPretty (GName m n)
      | m == mBuiltin               = text ("B_" ++ nstr n)
      | otherwise                   = pretty m <> dot <> pretty n
myPretty (NoQ w@(Internal _ _ _))   = pretty w

instName (GName m n)                = GName m (Derived n (globalName "instance"))
methName (GName m n)                = GName m (Derived n (globalName "methods"))

derivedHead (Derived d@(Derived{}) _) = derivedHead d
derivedHead (Derived n _)           = n

staticWitnessName (Dot _ c a)       = (nm, NoQ a:as)
   where (nm,as)                    = staticWitnessName c
-- Inherited Show/Bool evidence changes its receiver type without changing the
-- witness object. Retain static recognition through that representation cast.
staticWitnessName (Call _ (TApp _ (Var _ q) _) (PosArg e PosNil) KwdNil)
    | q == primCAST                 = staticWitnessName e
staticWitnessName (Call _ (Var _ v@(GName m n)) PosNil KwdNil)
    | m == mBuiltin, not (isInternal n)
                                    = (Just v, [])
staticWitnessName (Call _ (Var _ (QName m n)) PosNil KwdNil)
    | m == mBuiltin, not (isInternal n)
                                    = (Just (GName m n), [])
staticWitnessName (Call _ (TApp _ (Var _ (GName m n)) ts) _ KwdNil)
   | m == mBuiltin,
     not (isInternal n),
     Just key <- specialStaticKey n ts
                                    = (Just (gBuiltin (Derived n key)),[])
staticWitnessName (Call _ (TApp _ (Var _ (QName m n)) ts) _ KwdNil)
   | m == mBuiltin,
     not (isInternal n),
     Just key <- specialStaticKey n ts
                                    = (Just (gBuiltin (Derived n key)),[])
staticWitnessName (Call _ (TApp _ (Var _ v@(GName m n)) _) PosNil KwdNil)
    | m == mBuiltin, not (isInternal n)
                                    = (Just v, [])
staticWitnessName (Call _ (TApp _ (Var _ (QName m n)) _) PosNil KwdNil)
    | m == mBuiltin, not (isInternal n)
                                    = (Just (GName m n), [])
staticWitnessName _                 = (Nothing, [])

specialStaticKey (Derived n1 n2) [TCon _ (TC gn1 []), _]
   | n1 == nMapping && n2 == nDict  = builtinStaticKey gn1
   | n1 == nSetP && n2 == nSetT     = builtinStaticKey gn1
specialStaticKey _ _                = Nothing

builtinStaticKey gn                 = case gn of
                                        GName m key
                                          | m == mBuiltin,
                                            key `elem` [nInt, nU64, nStr, nBytes]
                                              -> Just key
                                        _ -> Nothing

-- Environment --------------------------------------------------------------------------------------

genEnv env0                         = setX env0 GenX{ globalX = HashSet.empty,
                                                      localX = HashSet.empty,
                                                      retX = tNone, maybeOutX = Nothing, localRepX = [],
                                                      volVarsX = [], lineEmitX = Nothing,
                                                      closureFieldsX = Map.empty,
                                                      sharedClosuresX = Map.empty,
                                                      closureAdaptersX = Map.empty,
                                                      closureAdapterDefsX = [],
                                                      stackIteratorsX = [], dictKeysX = [], iteratorWitnessesX = [], listEncodingX = [],
                                                      moduleWitnessesX = Map.empty,
                                                      unboxedCallWitnessesX = Map.empty,
                                                      unboxedModuleWitnessesX = Map.empty,
                                                      optionalLocalsX = Map.empty,
                                                      optionalParamsX = Map.empty,
                                                      functionParamsX = HashSet.empty,
                                                      specialisationsX = Map.empty,
                                                      loopPlansX = Map.empty,
                                                      plainClassX = False, freshSelfX = Nothing, verifiedArraysX = Map.empty, verifiedZigX = Map.empty,
                                                      literalConstsX = Map.empty,
                                                      cStructsX = [], extHeaderX = False, extZigX = False,
                                                      topNamesX = HashSet.empty, structX = Nothing, newactsX = Map.empty, nativeX = HashSet.empty, declaredX = Map.empty }

type GenEnv                         = EnvF GenX

-- A local maybe normally carries a boxed $WORD payload.  Specialized
-- producers, currently range[int], may instead keep the payload unboxed.
data PayloadRep                     = PayloadWord
                                    | PayloadRaw Type

-- A newly declared range iterator can use B_range directly.  A declaration
-- hoisted out of a conditional already has the protocol-level B_Iterator
-- type, so raw range operations must recover its concrete pointer type.
data RangePointerRep                = ConcreteRange
                                    | ErasedIterator

-- Physical representations known only to CodeGen; the type checker still
-- sees these bindings as ordinary maybe[A] and Iterator[int] values.
data LocalRep                       = MaybeLocal Type PayloadRep
                                    | RangeLocal RangePointerRep
                                    | ArrayIterLocal Type

type StackIteratorSpec              = (String, String) -- concrete C type, initializer

data SharedClosure                  = SharedCont | SharedProc0 | SharedAction Int deriving Eq

data GenX                           = GenX { globalX :: HashSet.HashSet Name
                                           , localX :: HashSet.HashSet Name
                                           , retX :: Type
                                           , maybeOutX :: Maybe Type
                                           , localRepX :: [(Name, LocalRep)]
                                           , volVarsX :: [Name]
                                           , lineEmitX :: Maybe (SrcLoc -> Doc)
                                           , closureFieldsX :: Map.Map Name (Name, [Name])
                                           , sharedClosuresX :: Map.Map QName (SharedClosure, [(Name, Type)])
                                           , closureAdaptersX :: Map.Map (Name, Name) Name
                                           , closureAdapterDefsX :: [(Name, QBinds, Decl)]
                                           , dictKeysX :: [Name]
                                           , stackIteratorsX :: [(Name, StackIteratorSpec)]
                                           , listEncodingX :: [(Name, Bool)]
                                           , iteratorWitnessesX :: [(Name, Expr)]
                                           , moduleWitnessesX :: Map.Map QName Expr
                                           , unboxedCallWitnessesX :: Map.Map Name Expr
                                           , unboxedModuleWitnessesX :: Map.Map QName Expr
                                           , optionalLocalsX :: Map.Map Name Type -- tagged local -> scalar payload type
                                           , optionalParamsX :: Map.Map Name Type -- private initializer parameters
                                           , functionParamsX :: HashSet.HashSet Name
                                           , specialisationsX :: Spec.Plans
                                           , loopPlansX :: Loop.Plans
                                           , plainClassX :: Bool
                                           , freshSelfX :: Maybe Name
                                           , verifiedArraysX :: Map.Map Name (Doc -> Doc) -- verified array element or matrix row
                                           , verifiedZigX :: Map.Map Name (Zig.Expr -> Zig.Expr) -- the same in Zig
                                           , literalConstsX :: Map.Map Literal Doc -- str or bytes literal -> its constant
                                           , cStructsX :: [Name]
                                           , extHeaderX :: Bool -- the module has an .ext.h: see extCopies
                                           , extZigX :: Bool -- the NotImplemented bodies are in an .ext.zig, for Zig
                                           , topNamesX :: HashSet.HashSet String -- the names of the module in Zig
                                           , structX :: Maybe (Name, HashSet.HashSet String) -- the class whose Zig struct the code is in, and the names in it
                                           , newactsX :: Map.Map Name Decl -- the function that makes an actor, by its class
                                           , nativeX :: HashSet.HashSet Name -- the classes of the module with a NotImplemented method, for Zig
                                           , declaredX :: Map.Map Name Zig.Expr -- the Zig type that a function declares a local variable with
                                           }

gdefine te env                      = modX env1 $ \x -> x{ globalX = foldr HashSet.insert (globalX x) (dom te) }
  where env1                        = define te env

ldefine te env                      = modX env1 $ \x -> x{ localX = foldr HashSet.insert (localX x) (dom te) }
  where env1                        = define te env

classdefine stmts env               = gdefine [ (n,i) | (n,i@NClass{}) <- envOf stmts ] env

setRet t env                        = modX env $ \x -> x{ retX = t }

setMaybeOut t env                   = modX env $ \x -> x{ maybeOutX = t }

-- LocalRep records CodeGen-only physical representations that differ from a
-- binding's Acton type.
setLocalRep n rep env               = modX env $ \x -> x{ localRepX = (n,rep) : filter ((/= n) . fst) (localRepX x) }

clearLocalReps ns env               = modX env $ \x -> x{ localRepX = filter ((`notElem` ns) . fst) (localRepX x) }

isGlobal env n                      = n `HashSet.member` globalX x && not (n `HashSet.member` localX x)
  where x                           = envX env

isDefined env n                     = n `HashSet.member` globalX x || n `HashSet.member` localX x
  where x                           = envX env

excludeDefined env te               = filter (not . isDefined env . fst) te

-- What of te is new in a function, where a local can have the name of a
-- definition of the module
excludeLocalDefined env te          = filter (not . (`HashSet.member` localDefined env) . fst) te

filterDefined env ns                = filter (isDefined env) ns

ret env                             = retX $ envX env

maybeOut env                        = maybeOutX $ envX env

localRep env n                      = lookup n (localRepX $ envX env)

maybeLocal env n                    = case localRep env n of
                                        Just ml@MaybeLocal{} -> Just ml
                                        _                    -> Nothing

rangeIter env n                     = case localRep env n of
                                        Just (RangeLocal _) -> True
                                        _                   -> False

rangeIterNeedsCast env n            = case localRep env n of
                                        Just (RangeLocal ErasedIterator) -> True
                                        _                                -> False

arrayIter env n                     = case localRep env n of
                                        Just (ArrayIterLocal t) -> Just t
                                        _                       -> Nothing

setVolVars as env                   = modX env $ \x -> x{ volVarsX = as }

isVolVar a env                      = a `elem` volVarsX (envX env)

-- The methods of a class that is neither an actor class nor a closure are
-- generated with plainClassX set. In its __init__ and G_init methods that
-- are not static, freshSelfX names the self parameter. That object was
-- allocated by a constructor that still holds it, or an explicit call set
-- the barrier on it first, over the struct of the class named in the call,
-- which begins with the fields of every class it inherits from (see
-- genDotCall). So the stores into its attributes need no write barrier (see
-- genV MutAssign), and neither does a parent's __init__ or G_init called on
-- it.
setPlainClass b env                 = modX env $ \x -> x{ plainClassX = b }

setFreshSelf n env                  = modX env $ \x -> x{ freshSelfX = n }

freshSelf env                       = freshSelfX (envX env)

-- True for the fresh self, also inside the $CAST to a parent class that a
-- call such as Base.__init__(self) puts around it.
isFreshSelf env (Var _ (NoQ x))     = Just x == freshSelf env
isFreshSelf env (Call _ f (PosArg e PosNil) KwdNil)
  | Var _ q <- stripTApp f,
    q == primCAST                   = isFreshSelf env e
isFreshSelf _ _                     = False

isInitName n                        = n == initKW || n == altInit

-- The Boxing pass wraps a condition's value in a single Box/UnBox node; its
-- combinators collapse adjacent ones, so they never nest. Strip that one layer
-- so structural checks like isPUSH can still recognize the underlying primitive call
-- (e.g. a try's $PUSH() reaches CodeGen as `Box tBool (PUSH())`).
stripBoxing (Box _ e)               = e
stripBoxing (UnBox _ e)             = e
stripBoxing e                       = e

localDefined env                    = localX (envX env)

-- Line emission helpers
setLineEmit :: (SrcLoc -> Doc) -> GenEnv -> GenEnv
setLineEmit f env                   = modX env $ \x -> x{ lineEmitX = Just f }

getLineEmit :: GenEnv -> (SrcLoc -> Doc)
getLineEmit env                     = case lineEmitX (envX env) of
                                        Just f  -> f
                                        Nothing -> const empty


-- Helpers ------------------------------------------------------------------------------------------

include                             :: GenEnv -> String -> ModName -> Doc
include env dir m                   = text "#include" <+> doubleQuotes (text (joinPath $ dir : modPath m) <> text ".h")

modNames (Import _ ms : is)         = [ m | ModuleItem m _ <- ms ] ++ modNames is
modNames (FromImport _ m _ : is)    = m : modNames is
modNames (FromImportAll _ m : is)   = m : modNames is
modNames []                         = []

tnm env (Derived _ (Derived _ n))           
    | B.isUnboxable (tCon0 (gBuiltin n) []) = gen env (tCon0 (gBuiltin n) [])
tnm env (Derived _ n)           
    | B.isUnboxable (tCon0 (gBuiltin n) []) = gen env (tCon0 (gBuiltin n) [])
tnm _  _                            = word
        

settype env True t                  = rawType env t
settype env _ t                     = repType env t

-- C ABI type renderers.
--
-- repType/repParams render the representation already recorded in the Type:
-- only explicit TUnboxed markers become raw C types.  rawType/rawParams are
-- for ABI boundaries that deliberately force builtin value classes to their raw
-- constructors/storage representation.
repType env t                       = gen env t

repParams env (TNil _ _)            = empty
repParams env (TRow _ _ _ t _ r@TRow{})
                                    = repType env t <> comma <+> repParams env r
repParams env (TRow _ _ _ t _ TNil{}) = repType env t
repParams env (TRow _ _ _ t _ TVar{}) = repType env t
repParams env t@TVar{}              = gen env t
repParams env t                     = error ("codegen unexpected row: " ++ prstr t)

rawType env t
  | B.isUnboxable t'                = text (unboxed_c_type t')
  | otherwise                       = repType env t
  where t'                          = boxedRepType t

rawParams env (TNil _ _)            = empty
rawParams env (TRow _ _ _ t _ r@TRow{})
                                    = rawType env t <> comma <+> rawParams env r
rawParams env (TRow _ _ _ t _ TNil{}) = rawType env t
rawParams env (TRow _ _ _ t _ TVar{}) = rawType env t
rawParams env t@TVar{}              = gen env t
rawParams env t                     = error ("codegen unexpected row: " ++ prstr t)

maybeOutParamName                   = text "$next_out"

tryFrameName                        = text "$frame"

maybeOutParam                       = word <+> char '*' <> maybeOutParamName

boolType                            = text "bool"

isNextMethodName (Derived _ n)      = n == nextKW
isNextMethodName n                  = n == nextKW

maybeValueType (TCon _ (TC q [t]))
  | q == qnMaybe                    = Just t
maybeValueType _                    = Nothing

isMaybeOutFunction n (TFun _ fx _ _ t)
                                    = isNextMethodName n && case maybeValueType (exposeMsg fx t) of
                                                                  Just _ -> True
                                                                  Nothing -> False
isMaybeOutFunction _ _              = False

maybeOutArgs env args               = repParams env args <> comma' maybeOutParam

storageType env t                   = rawType env t

-- Only lambda-lifter classes use the closure backend. User classes with similar
-- names or bases must retain ordinary construction and serialization behavior.
isClosureName (Internal LLiftPass s _) = s `elem` map packText ["Cont", "proc", "action", "mut", "pure"]
isClosureName _                     = False

emitClosureMethod env c n         = n /= initKW && Map.notMember (c,n) (closureAdaptersX $ envX env)

-- These adapters never inspect captures. Give their receiver the instantiated
-- primitive base type and canonical parameter names. Boxed pointers use the
-- RTS's existing $WORD calling convention; raw values keep their exact types.
-- Share only identical emitted signatures AND bodies. This retains result
-- conversions and effect families.
closureAdapter                     :: GenEnv -> Name -> QBinds -> Decl -> Maybe Decl
closureAdapter env c q d@Def{dname=n, pos=p@(PosPar receiver _ Nothing (PosPar cont _ Nothing _)),
                            dbody=[Return _ (Just (Call l f (PosArg (Var _ (NoQ k)) (PosArg result PosNil)) KwdNil))]}
  | n == attr_call_, k == cont, adapterPars p,
    Just baseName <- adapterBase c,
    Just (_,TC _ [_,_]) <- findAncestor env tc baseName,
    Just primitive <- adapterPrimitive f,
    primitive == primRCont,
    adapterResult receiver target (drop 2 $ bound p) result,
    all (`elem` bound p) (free result)
                                    = Just d{ dloc=NoLoc, dname=methodname c n, pos=p',
                                        dbody=[sReturn (termsubst ren (Call l f (PosArg (eVar cont) (PosArg result' PosNil)) KwdNil))] }
  where tc                          = TC (NoQ c) (map tVar $ qbound q)
        target                      = attr_eval_
        names                       = map (Internal Tempvar (packText "adapter")) [0..]
        ren                         = zip (bound p) (map eVar names)
        targetABI                   = B.rtypeOf env tc target
        base                        = TC (fromJust $ adapterBase c)
                                        [adapterRow (posrow targetABI), adapterRep (restype targetABI)]
        p'                          = renamePars names p
        renamePars (n:ns) (PosPar _ (Just t) Nothing rest)
                                    = PosPar n (Just t') Nothing (renamePars ns rest)
          where t' | n == head names = tCon base
                   | n == names !! 1 = tCont tValue
                   | otherwise      = adapterRep t
        renamePars _ PosNIL         = PosNIL
        renamePars _ _              = error "Internal error CodeGen.closureAdapter: non-positional adapter"
        localEnv                    = ldefine (envOf p) (defineTVars q env)
        -- Boxing adds a Box around concrete scalar results even though the
        -- inherited generic evaluation ABI already returns a boxed value.
        result'                     = case result of
                                        Box t e | boxedExpr localEnv e,
                                                  boxedRepType (typeOf localEnv e) == boxedRepType t -> e
                                        _ -> result
closureAdapter _ _ _ _              = Nothing

adapterRep t@TUnboxed{}             = t
adapterRep _                        = tWild

adapterRow row@TRow{}               = row{ rtype=adapterRep (rtype row), rtail=adapterRow (rtail row) }
adapterRow row                      = row

adapterBase (Internal LLiftPass s _)
  | s == packText "pure"            = Just primPure
  | s == packText "mut"             = Just primMut
adapterBase _                       = Nothing

adapterPrimitive (TApp _ (Var _ n) _) = Just n
adapterPrimitive _                  = Nothing

adapterPars (PosPar _ (Just _) Nothing rest) = adapterPars rest
adapterPars PosNIL                  = True
adapterPars _                       = False

adapterResult receiver target args (Box _ e) = adapterResult receiver target args e
adapterResult receiver target args (Call _ (Dot _ (Var _ (NoQ self)) method) p KwdNil)
                                    = self == receiver && method == target &&
                                      map adapterArgName (posargs p) == map Just args
adapterResult _ _ _ _               = False

adapterArgName (Var _ (NoQ n))       = Just n
adapterArgName (Box _ e)             = adapterArgName e
adapterArgName (UnBox _ e)           = adapterArgName e
adapterArgName _                    = Nothing

shareClosureAdapters env stmts      = modX env $ \x -> x{ closureAdaptersX=methods, closureAdapterDefsX=reverse defs }
  where (_,methods,defs)            = Data.List.foldl' add (Map.empty,Map.empty,[])
                                        [ (n,q,d) | Decl _ ds <- stmts, Class _ n q _ b _ _ <- ds, isClosureName n,
                                          isNothing (sharedClosureSpec env (NoQ n)),
                                          Decl _ ms <- b, d@Def{} <- vsubst [(tvSelf,tCon (TC (NoQ n) (map tVar $ qbound q)))] ms ]
        add acc@(seen,methods,defs) (c,q,d)
          | Just adapter <- closureAdapter env c q d,
            let key = render $ declFunction env1 (text "$adapter") adapter
                                    = case Map.lookup key seen of
                                        Just owner -> (seen,Map.insert (c,dname d) owner methods,defs)
                                        Nothing -> (Map.insert key helper seen,Map.insert (c,dname d) helper methods,
                                                    (helper,q,adapter) : defs)
          | otherwise               = acc
          where env1                = setInClass (defineTVars q env)
                helper              = Internal Tempvar (packText "closure_adapter") (Map.size seen + 1)

closureProps env n q                = [ (i,sctype sc) | (i,NSig sc Property _) <- fullAttrEnv env tc ]
  where tc                          = TC (NoQ n) (map tVar $ qbound q)

-- The instance attributes of class n, those of its ancestors first, each with
-- the type that the class declaring it gives it, which is what the objects of
-- n store in it (see B.fieldType)
declaredProps env n                 = classProps env (NoQ n)

classProps env c                    = case findQName c env of
                                        NClass q _ _ _ _ -> props (TC c (map tVar $ qbound q))
                                        _              -> error ("Internal error: classProps of " ++ prstr c ++ ", which is no class")
  where props tc                    = [ (i, B.fieldType env tc i) | (i, NSig _ Property _) <- fullAttrEnv env tc ]

-- The attributes of declaredProps in the order of the members of the instance
-- struct: each class puts its own after those of its parent, the ones held as
-- pointers first. So where no ancestor holds a scalar, the pointers of an
-- object are the words right after its class, which lets the collector name
-- them by their number. A closure holds an optional scalar as a pointer to its
-- box. A class holds it as a scalar, but as a pointer if it is written partly
-- in C, and so it puts it between the two.
memberProps env n                   = concatMap (Data.List.sortOn (rank . boxedRepType . snd)) $
                                      Data.List.groupBy (\(i,_) (j,_) -> owner i == owner j) (declaredProps env n)
  where (_,us,_)                    = findConName (NoQ n) env
        owner i                     = listToMaybe (reverse [ tcname c | (_,c) <- us, hasAttr env c i ])
        rank :: Type -> Int
        rank t
          | t `elem` B.pointerTypes = 0
          | B.isUnboxable t         = 2
          | isOptionalScalar t, not (isClosureName n)
                                    = 1
          | otherwise               = 0

propSig _ (NSig sc Property _) i    = Just (i, sctype sc)
propSig _ _ _                       = Nothing

-- The instance attributes that class q declares itself
ownProps env q                      = [ p | p@(i,_) <- attributes' propSig env q, not (any (\(_,c) -> hasAttr env c i) us) ]
  where (_,us,_)                    = findConName q env

-- The instance attributes that the instance struct of class n holds, which
-- the code generated over the struct reads and writes: those of
-- declaredProps, but for a class written in C outside __builtin__ the ones
-- that it declares itself. Such a class inherits no attribute (see
-- gcChecks), and for one that does, this code adds no error to the message
-- of the rule.
structProps env n
  | n `elem` cStructsX (envX env)   = ownProps env (NoQ n)
  | otherwise                       = declaredProps env n

-- The classes of the module outside __builtin__ whose instance struct is
-- written in C
setCStructs stmts env               = modX env $ \x -> x{ cStructsX = [ n | not (inBuiltin env), Decl _ ds <- stmts,
                                                                          Class _ n _ _ b _ _ <- ds, definedInC env n b ] }

closureFieldId t
  | B.isUnboxable t                 = class_id t
  | otherwise                       = "$CLOSURE_REF"

-- Cont R1-R8, Proc0 R1-R4, and Action0-3 R1 share storage and cold support
-- with the runtime. Keep a class identity and a typed body for each one.
-- Constructor and property order must agree: do not reorder/evaluate captures
-- here. Other arities, scalar captures and larger environments use the usual
-- generated representation. Compute this once for both declarations and
-- definitions.
shareClosureLayouts env stmts       = modX env $ \x -> x{ sharedClosuresX = Map.fromList entries }
  where entries                    = [ (gname env n, (family,props))
                                     | Decl _ ds <- stmts, Class _ n q _ b _ _ <- ds,
                                       Internal LLiftPass s _ <- [n], s `elem` map packText ["Cont", "proc", "action"],
                                       let props = closureProps (defineTVars q env) n q,
                                       not (null props),
                                       all ((/= tFixed8) . snd) props,
                                       all ((== "$CLOSURE_REF") . closureFieldId . snd) props,
                                       let captures = concat [ drop 1 (bound p) | Decl _ ds <- b,
                                                               Def{dname=i,pos=p} <- ds, i == initKW ],
                                       captures == map fst props,
                                       Just family <- [select n q s b (length props)] ]
        select n q s b k
          | s == packText "action", k == 1,
            [Def{pos=PosPar _ _ Nothing args}] <- methods attr_asyn_ b',
            let ts = parTypes args, length ts <= 3,
            adapterPars args, all (not . isRaw) ts
                                    = Just (SharedAction $ length ts)
          | [Def{pos=PosPar _ _ Nothing (PosPar _ (Just t) Nothing PosNIL)}] <- methods attr_call_ b,
            s == packText "Cont", k <= 8, not (isRaw t) = Just SharedCont
          | [Def{pos=PosPar _ _ Nothing (PosPar _ (Just t) Nothing PosNIL)}] <- methods attr_call_ b,
            s == packText "proc", k <= 4,
            TCon _ (TC c [_]) <- t, c == primCont = Just SharedProc0
          | otherwise             = Nothing
          where b'                = vsubst [(tvSelf,tCon (TC (NoQ n) (map tVar $ qbound q)))] b
        methods i b               = [d | Decl _ ds <- b, d@Def{dname=n} <- ds, n == i]
        isRaw TUnboxed{}           = True
        isRaw _                    = False

parTypes (PosPar _ (Just t) Nothing rest) = t : parTypes rest
parTypes _                         = []

sharedClosureSpec env n            = Map.lookup (unalias env n) (sharedClosuresX $ envX env)
sharedClosureProps env n           = snd <$> sharedClosureSpec env n
closureDescriptor env n            = gen env $ tableName $ unalias env n
sharedPrefix SharedCont            = "$Cont"
sharedPrefix SharedProc0           = "$Proc0"
sharedPrefix (SharedAction k)       = "$Action" ++ show k
sharedReceiver SharedCont          = text "$Cont"
sharedReceiver SharedProc0         = text "$proc"
sharedReceiver (SharedAction _)    = text "$action"
sharedClass family@SharedAction{}  = text (sharedPrefix family ++ "G_class")
sharedClass family                 = text (sharedPrefix family ++ "Class")
sharedPayload (SharedAction _,_)   = text "$Action_R1"
sharedPayload (family,props)        = text (sharedPrefix family ++ "_R" ++ show (length props))
sharedHelper SharedCont suffix     = text ("$cont_" ++ suffix)
sharedHelper SharedProc0 suffix    = text ("$proc0_" ++ suffix)
sharedHelper (SharedAction k) "class_init" = text ("$action" ++ show k ++ "_class_init")
sharedHelper (SharedAction _) suffix = text ("$action_r1_" ++ suffix)
sharedPrimary SharedAction{}       = attr_asyn_
sharedPrimary _                    = attr_call_
sharedArgs SharedCont              = [(text "$WORD", text "$result")]
sharedArgs SharedProc0             = [(text "$Cont", text "$continuation")]
sharedArgs (SharedAction k)        = [(text "$WORD", text ("$arg" ++ show i)) | i <- [1..k]]
sharedBodySig env n family         = result <+> genTopName env (methodname n $ sharedPrimary family) <>
                                      parens (hsep $ punctuate comma
                                        (sharedReceiver family <+> text "$closure" : [t <+> arg | (t,arg) <- sharedArgs family]))
  where result                     = if sharedPrimary family == attr_asyn_ then text "B_Msg" else text "$R"
sharedMethods SharedAction{}       = empty
sharedMethods _                    = text ".methods"
sharedRestoreSig env n family      = sharedReceiver family <+> genTopName env (methodname n deserializeKW) <>
                                      parens (sharedReceiver family <+> text "self, $Serial$state state")

-- Share only the field walk, in capture order. Scalar IDs remain distinct even
-- when their C widths agree. Reference types and capture names may differ; the
-- generated C checks their actual offsets and widths before reusing an array.
shareClosureFields env stmts        = modX env $ \x -> x{ closureFieldsX = owners }
  where (_,owners)                  = Data.List.foldl' add (Map.empty, Map.empty)
                                        [ (n, closureProps (defineTVars q env) n q)
                                          | Decl _ ds <- stmts, Class _ n q _ _ _ _ <- ds, isClosureName n,
                                            all ((/= tFixed8) . snd) (closureProps (defineTVars q env) n q),
                                            isNothing (sharedClosureSpec env (NoQ n)) ]
        add tables (_,[])           = tables
        add (shapes,owners) (n,props) = (Map.insert key owner shapes, Map.insert n owner owners)
          where key                 = map (closureFieldId . snd) props
                owner               = Map.findWithDefault (n, map fst props) key shapes

-- Header -------------------------------------------------------------------------------------------

-- The header declares the names of the module's source, which other modules
-- use, or those that a deferred module selected.  The names that the passes
-- made up, such as the lambda-lifted closures, functions and continuations
-- of the bodies and the witnesses of top-level expressions, are declared at
-- the top of the module's own .c (cModuleParts), since nothing else uses
-- them.  So an edit of a body that selects no other name leaves the header
-- as it is, and with it the objects of the modules that include it.
hModule extHeader env (Module m imps _ stmts)
                                    = text "#pragma" <+> text "once" $+$
                                      (if inBuiltin env
                                       then empty
                                       else text "#include \"builtin/builtin.h\"" $+$ -- TODO: can we include out/types/__builtin__.h instead?
                                            include env "rts" (modName ["rts"])) $+$
                                      vcat (map (include env "out/types") $ modNames imps) $+$
                                      -- Define static inline functions before their generated
                                      -- prototypes so the latter inherit internal linkage.
                                      inlineDefs $+$
                                      hDecls (not . isInternal) (declEnv env stmts) stmts $+$
                                      text "void" <+> genTopName env initKW <+> parens empty <> semi
  where inlineDefs
          | Just body <- extHeader, hasNotImpl stmts = vcat (map text (lines body))
          | otherwise                                = empty

-- | The environment that a module's top-level names are declared in.
declEnv env stmts                   = shareClosureAdapters (classdefine stmts env) stmts

-- | The declarations of the top-level names that 'select' accepts, in the
-- order of the statements: first their structs, typedefs, prototypes and
-- method tables, then their variables.
hDecls select env stmts             = hSuite select 1 env stmts $+$ hSuite select 2 env stmts

hSuite select phase env []          = empty
hSuite select phase env (s:ss)      = hStmt select phase env s $+$ hSuite select phase (gdefine (envOf s) env) ss

hStmt select 1 env (Decl _ ds)      = vmap (declstub env1) ds' $+$
                                      vmap (typedef env1) ds' $+$
                                      vmap (decl env1) ds' $+$
                                      vmap (methstub env1) ds'
  where env1                        = gdefine (envOf ds) env
        ds'                         = filter (select . dname') ds
hStmt select 2 env s                = vcat [ text "extern" <+> genTypeDecl env n t <+> genTopName env n <> semi | (n,NVar t) <- envOf s, select n ]
hStmt _ _ env s                     = empty

declstub env (Class _ n q a b _ ddoc)
  | Just _ <- sharedClosureSpec env (NoQ n) = empty
  | otherwise                       = text "struct" <+> genTopName env n <> semi
declstub env Def{}                  = empty
declstub env Typedef{}              = empty

typedef env (Class _ n q a b _ ddoc) = text "typedef struct" <+> payload <+> char '*' <> genTopName env n <> semi
  where payload                    = maybe (genTopName env n) sharedPayload (sharedClosureSpec env (NoQ n))
typedef env Def{}                   = empty
typedef env Typedef{}               = empty

decl env (Class _ n q a b _ ddoc)
  | Just _ <- sharedClosureSpec env (NoQ n) = empty
  | otherwise                       = (text "struct" <+> classname env n <+> char '{') $+$
                                      nest 4 (vcat $ stdprefix env ++ initdef : serialize env tc : deserialize env tc : meths) $+$
                                      char '}' <> semi $+$
                                      optionalFields $+$ ownAccessors env n a b $+$ inst_struct
  where tc                          = TC (NoQ n) [ tVar v | QBind v _ <- q ]
        initdef : meths             = fields (setInClass env) tc
        (optionalFields,properties,gcFields) = optionalFieldDecls env n a (memberProps env n) (nativeLayout b) property
        property i t
          | i == name "_exception_show", isExceptionClass env tc
                                    = text "_Atomic(B_value)" <+> gen env i
          | otherwise               = varsig env i t
        inst_struct | definedInC env n b
                                    = if inBuiltin env then empty else gcKindMacro env n
                    | otherwise     = (text "struct" <+> genTopName env n <+> char '{') $+$
                                      nest 4 (classlink env n $+$ vcat properties) $+$
                                      char '}' <> semi $+$
                                      gcFieldMacros env n gcFields
decl env (Def _ n q p _ (Just t) _ _ fx ddoc)
                                    = workerStorage env n <+> repType env (exposeMsg fx t) <+> genTopName env n <+> parens (repParams env $ prowOf p) <> semi
decl env Typedef{}                  = empty

-- A generated class holds the optional attributes that it inherits from a
-- class written in C in its own struct, and the macros that read and write
-- them delegate to the macros of that class, over its struct, which is
-- complete only in the .c of its module. The header of the module of the
-- generated class redefines get, box and set of each such attribute over the
-- struct of the generated class, where every module that uses the class sees
-- them: for an ancestor written in C of the module (cStructsX), and for an
-- ancestor of another module but __builtin__ and $ when its list is missing,
-- as it is exactly where the ancestor is written in C. A class with such an
-- ancestor breaks a rule (see gcChecks), and its accessors add no error to
-- the message of the rule.
ownAccessors env n a b
  | definedInC env n b              = empty
  | otherwise                       = vcat [ guard m q (vcat (map accessors is))
                                           | c <- a, let q = tcname c, GName m p <- [unalias env q],
                                             m `notElem` [mBuiltin, mPrim],
                                             Just m /= thismod env || p `elem` cStructsX (envX env),
                                             let is = [ i | (i,t) <- ownProps env q, optionalFieldCandidate t ], not (null is) ]
  where guard m q d
          | Just m == thismod env   = d
          | otherwise               = text "#ifndef" <+> gcFieldsName env q $+$ d $+$ text "#endif"
        accessors i                 = vcat [ text "#undef" <+> optionalFieldName env (NoQ n) op i $+$
                                             text "#define" <+> optionalFieldName env (NoQ n) op i <> args <+> body
                                           | (op,args,body) <- [ ("get", text "($receiver)", member),
                                                                 ("box", text "($receiver)", text "B_optional_box_field" <> parens member),
                                                                 ("set", text "($receiver, $input)", text "B_optional_store_field" <>
                                                                   parens (text "($receiver)," <+> gen env i <> text ", ($input)")) ] ]
          where member              = parens (text "($receiver)->" <> gen env i)

-- The checks of the field lists of the instance structs of the module's
-- classes, in the module's .c after its C extension, where the structs written
-- in C and the structs of the parents are complete: the parent of the actors
-- of __builtin__ is struct B_Actor of rts/rts.h, which its C extension
-- includes. Outside __builtin__, a class written in C cannot be subclassed,
-- and it can only subclass classes whose objects hold no attributes, so that
-- its struct never has to follow the layout of another struct. The build stops
-- with a message that states the rule if a struct written in C has no field
-- list, if a class subclasses a class written in C or if a class written in C
-- subclasses a class whose objects hold attributes. The list of a generated
-- class is in the header of its module, a list written in C only in the C
-- extension, so a guard on the list of each ancestor from another module finds
-- the classes written in C there. Base defines the lists of the classes of
-- __builtin__ and $ in its headers. A class gets one message at most, and its
-- checks only without one. The code generated over a struct written in C
-- reaches only the attributes that its class declares itself (structProps),
-- and an attribute that the class inherits in the struct of an ancestor
-- (genAttrReceiver), which the .c names in a macro where the lists decide it.
-- The guards and these macros see only the lists that C code defines: the
-- missing ones are defined as empty after all the checks, so that the module
-- initialization, which describes the class struct from the list, adds no
-- error of its own.
gcChecks env stmts                  = vcat [ guards (cLists n a b) (checks n a b) $+$ holders n | (n,a,b) <- classes ] $+$
                                      vcat [ text "#ifndef" <+> l $+$ text "#define" <+> l <> text "($F, $X)" $+$ text "#endif"
                                           | l <- map (gcFieldsName env) (Data.List.nub [ unalias env q | (n,a,b) <- classes,
                                                                                                         (q,_) <- cLists n a b ]) ]
  where classes                     = [ (n,a,b) | Decl _ ds <- stmts, Class _ n _ a b _ _ <- ds,
                                                  isNothing (sharedClosureSpec env (NoQ n)) ]
        writtenInC                  = cStructsX (envX env)
        -- The lists that the checks of class n need and that only C code can
        -- define, each with the message for n if it is missing
        cLists n a b                = [ (NoQ n, ownList n) | definedInC env n b ] ++ ancestorLists n a
        ancestorLists n a           = [ (q, subclasses n p (text " of module" <+> pretty m)) | c <- a, let q = tcname c,
                                        GName m p <- [unalias env q], Just m /= thismod env, m `notElem` [mBuiltin, mPrim] ]
        checks n a b
          | p : _ <- [ p | c <- a, GName m p <- [unalias env (tcname c)], Just m == thismod env, p `elem` writtenInC ]
                                    = stop (subclasses n p empty)
          | otherwise               = noAttributes n a $+$ gcFieldChecks env n (declaredProps env n) $+$ gcParentCheck env n a b
        -- The first missing list of gs gives its message
        guards [] rest              = rest
        guards ((q,msg) : gs) rest  = text "#ifndef" <+> gcFieldsName env q $+$ stop msg $+$
                                      vcat [ text "#elif !defined" <> parens (gcFieldsName env q') $+$ stop msg' | (q',msg') <- gs ] $+$
                                      text "#else" $+$ rest $+$ text "#endif"
        stop msg                    = text "#error" <+> doubleQuotes (msg <+> parens (text cStructGuide))
        -- For each attribute that a class written in C inherits, when the
        -- nearest ancestor that can hold it is of another module and others
        -- follow (attrHolders), a macro that names the ancestor whose struct
        -- the Acton code of the module reads and writes it in
        -- (genAttrReceiver): the first of these ancestors of other modules
        -- whose list is defined here, else the ancestor after them, or the
        -- last one
        holders n
          | n `elem` writtenInC     = vcat [ holderChain i hs | (i,_) <- declaredProps env n, i `notElem` own,
                                             let hs = attrHolders env n i, (_,False) : _ : _ <- [hs] ]
          | otherwise               = empty
          where own                 = map fst (ownProps env (NoQ n))
                holderChain i hs    = vcat (zipWith (\k (d,_) -> text (if k == 0 then "#if defined" else "#elif defined") <>
                                                          parens (gcFieldsName env (tcname d)) $+$ define i d)
                                                    [0 :: Int ..] tests) $+$
                                      text "#else" $+$ define i final $+$ text "#endif"
                  where (conds, rest) = span (not . snd) hs
                        (tests, final) = case rest of
                                           (d,_) : _ -> (conds, d)
                                           []        -> (init conds, fst (last conds))
                define i d          = text "#define" <+> holderName env (NoQ n) i <+> gen env (tCon d)
        ownList n                   = text "class" <+> text (nstr n) <+>
                                      text "has its instance struct written in C: define its field list" <+>
                                      gcFieldsName env (NoQ n) <+> text "next to" <+> instStruct env n
        subclasses n p from         = text "class" <+> text (nstr n) <+> text "subclasses" <+> text (nstr p) <> from <>
                                      text ", whose instance struct is written in C: a class written in C cannot be subclassed"
        -- The struct of each ancestor of a class written in C but object and
        -- value, whose structs hold only $class, is as large as the struct of
        -- object. The C compiler names the struct that is not.
        noAttributes n a
          | n `elem` writtenInC, c : cs <- [ c | c <- a, tcname c `notElem` [qnObject, qnValue] ]
                                    = text "_Static_assert" <>
                                      parens (vcat (size c : [ text "&&" <+> size c' | c' <- cs ]) <> comma $+$
                                              doubleQuotes (text "class" <+> text (nstr n) <+>
                                                text "has its instance struct written in C and subclasses" <+>
                                                text (nstr (noq (tcname c))) <> colon <+>
                                                text "a class written in C can only subclass classes whose objects hold no attributes" <+>
                                                parens (text cStructGuide))) <> semi
          | otherwise               = empty
        size c                      = text "sizeof" <> parens (text "struct" <+> gen env (unalias env (tcname c))) <+> text "==" <+>
                                      text "sizeof" <> parens (text "struct" <+> gen env (unalias env qnObject))

-- The section of the Acton guide on classes written in C
cStructGuide                        = "https://acton.guide/ext/integrating_c_library.html#classes-written-in-c"

methstub env (Class _ n q a b _ ddoc)
  | Just (family,_) <- sharedClosureSpec env (NoQ n)
                                    = text "extern struct" <+> sharedClass family <+> closureDescriptor env (NoQ n) <> semi $+$
                                      sharedBodySig env n family <> semi $+$ sharedRestoreSig env n family <> semi
  | otherwise                       = text "extern" <+> text "struct" <+> classname env n <+> methodtable env n <> semi $+$
                                      constub env t n r b $+$
                                      vcat [ methodDefStub env1 d{ dname = methodname n (dname d) } | Decl _ ds <- b', d@Def{} <- ds,
                                             not (isClosureName n) || emitClosureMethod env1 n (dname d) ]
  where TFun _ _ r _ t              = sctype $ fst $ schemaOf env (eVar n)
        b'                          = vsubst [(tvSelf, tCon c)] b
        c                           = TC (NoQ n) (map tVar $ qbound q)
        env1                        = setInClass (defineTVars q env)
methstub env Def{}                  = empty
methstub env Typedef{}              = empty

constub env t n r b
  | hasConstructor env n b          = rawType env t <+> newcon env n <> parens (rawParams env r) <> semi $+$
                                      optionalConstructorStub env t n r b
  | otherwise                       = empty

-- A class is written in C when its __init__ is NotImplemented, or when its
-- body is NotImplemented and its __init__ is abstract, as Msg's is. Its
-- instance struct is written in C, next to its field list: in base/builtin
-- for the classes of __builtin__, else in the C extension of its module
definedInC env n b                  = any hasNotImpl [ b' | Decl _ ds <- b, Def{dname=n',dbody=b'} <- ds, n' == initKW ] ||
                                      notImplBody b && initKW `elem` abstractAttrs env (NoQ n)

-- A class with a method written in C keeps its optional scalars boxed
-- (optionalFieldDecls)
nativeLayout b                      = any hasNotImpl [ ss | Decl _ ds <- b, Def{dbody=ss} <- ds ]

-- A class has a constructor unless its __init__ is abstract, or another
-- attribute is abstract and nothing in the class is NotImplemented
hasConstructor env n b              = initKW `notElem` abstr && (null abstr || hasNotImpl b)
  where abstr                       = abstractAttrs env (NoQ n)

methodDefStub env (Def _ n q p KwdNIL (Just t) _ d fx _)
                                    = t3 <+> genTopName env n <> parens (genPosPar env n d t1 p) <> semi $+$
                                      rawStub
  where rawStub = case unboxedMethodParams env n p of
                    Just (_, _, rawType, rawParams) ->
                        t3 <+> unboxedMethodSymbol (genTopName env n) <>
                        parens (genPosPar env n d rawType rawParams) <> semi
                    Nothing -> empty
        methnm n@(Derived c n0)
          | n0 == suffixNewact      = n
          | otherwise               = n0
        methnm n0                   = n0
        t1                          = case methodType n of
                                         Just t' -> t'
                                         Nothing -> error "Internal error: CodeGen.methodDefStub"
        methodType n@(Derived c n0)
          | contextIs env CtxClass,
            NClass q _ _ _ _ <- findQName (NoQ c) env
                                    = Just $ B.rtypeOf env (TC (NoQ c) (map tVar $ qbound q)) n0
        methodType n                = B.generalType env (methnm n)
        t2                          = exposeMsg fx t
        t3 | isMaybeOutFunction n t1 = boolType
           | otherwise              = settype env (rawReturn (restype t1)) t2
        rawReturn TUnboxed{}        = True
        rawReturn _                 = False
methodDefStub _ _                   = empty

fields env c                        = map field (vsubst [(tvSelf,tCon c)] te)
  where te                          = fullAttrEnv env c
        field (n, NDef sc Static _) = funsig2 env (Just n) (B.rtypeOf env c n) <> semi
        field (n, NDef sc NoDec _)  
                                    = methsig2 env c (Just n) (B.rtypeOf env c n) <> semi
        field (n, NVar t)           = varsig env n t <> semi
        field (n, NSig sc Static _) = funsig2 env (Just n) (B.rtypeOf env c n) <> semi
        field (n, NSig sc NoDec _)  = methsig2 env c (Just n) (B.rtypeOf env c n) <> semi
        field (n, NSig sc Property _)
                                    = empty

funsig env n (TFun _ _ r _ t)       = repType env t <+> parens (char '*' <> gen env n) <+> parens (repParams env r)
funsig env n t                      = varsig env n t

funsig2 :: GenEnv -> Maybe Name -> Type -> Doc
funsig2 env mbn ft@(TFun _ fx p _ t)
  | maybe False (`isMaybeOutFunction` ft) mbn
                                    = boolType <+> parens (char '*' <> maybe empty (gen env) mbn) <+> parens (maybeOutArgs env p)
  | otherwise                       = repType env (exposeMsg fx t) <+> parens (char '*' <> maybe empty (gen env) mbn) <+> parens (repParams env p)

methsig env c n ft@(TFun _ fx r _ t)
  | isMaybeOutFunction n ft         = boolType <+> parens (char '*' <> gen env n) <+> parens (maybeOutArgs env $ posRow (tCon c) r)
  | otherwise                       = repType env (exposeMsg fx t) <+> parens (char '*' <> gen env n) <+> parens (repParams env $ posRow (tCon c) r)
methsig env c n t                   = varsig env n t

methsig2 :: GenEnv -> TCon -> Maybe Name -> Type -> Doc
methsig2 env c mbn ft               = methsig2Name env c mbn mbn ft

methsig2Name :: GenEnv -> TCon -> Maybe Name -> Maybe Name -> Type -> Doc
methsig2Name env c slot mbn ft@(TFun _ fx p _ t)
  | maybe False (`isMaybeOutFunction` ft) slot
                                    = boolType <+> parens (char '*' <> maybe empty (gen env) mbn) <+> parens (maybeOutArgs env (posRow (tCon c) p))
  | otherwise                       = repType env (exposeMsg fx t) <+> parens (char '*' <> maybe empty (gen env) mbn) <+> parens (repParams env (posRow (tCon c) p))

{-
params env (TNil _ _)               = empty
params env (TRow _ _ _ t r@TRow{})  = gen env t <> comma <+> params env r
params env (TRow _ _ _ t TNil{})    = gen env t
params env (TRow _ _ _ t TVar{})    = gen env t                                         -- Ignore param tails for now...
params env t                        = error ("codegen unexpected row: " ++ prstr t)
-}

exposeMsg fx t                      = if fx == fxAction then tMsg t else t

exposeMsg' t@TFun{}                 = t{ restype = exposeMsg (effect t) (restype t) }
exposeMsg' t                        = t

varsig env n t                      = storageType env t <+> gen env n

stdprefix env                       = [classnamefield env, gcdescr env, classid env, superlink env]

classnamefield env                  = text "char" <+> text "*" <> gen env classnameKW <> semi

gcdescr env                         = text "GC_word" <+> gen env gcdescrKW <> semi

classid env                         = text "int" <+> gen env classidKW <> semi

superlink env                       = gen env tSuperclass <+> gen env superclassKW <> semi
  where tSuperclass                 = tCon $ TC qnSuperClass []

qnSuperClass                        = GName mPrim (Derived (name "Super") suffixClass)

serialize env c                     = text "void" <+> parens (char '*' <> gen env serializeKW) <+> parens (gen env c <> comma <+> gen env tSerialstate) <> semi

deserialize env c                   = gen env (tCon c) <+> parens (char '*' <> gen env deserializeKW) <+> parens (gen env c <> comma <+> gen env tSerialstate) <> semi

classlink env n                     = text "struct" <+> classname env n <+> text "*" <> gen env classKW <> semi

classname env n                     = genTopName env (Derived n suffixClass)

-- The field list of the instance struct of class n, the macro <n>G_GCFIELDS,
-- and the collector kind that the list gives, <n>G_GCKIND (rts/common.h).
-- The list of a subclass starts with the list of its parent, which names the
-- members that the parent declares in the struct of the parent, and goes on
-- with the members that the class declares itself. The C compiler decides
-- from the C type of each member whether it is a pointer, which the collector
-- scans, or a scalar. No member is called $F or $X, the parameters of the
-- list.
gcFieldMacros env n (inherited, own) = defineLines (gcFieldsName env (NoQ n) <> text "($F, $X)")
                                        ([ gcFieldsName env (tcname c) <> text "($F, $X)" | Just c <- [inherited] ] ++
                                         [ text "$F" <> parens (instStruct env n <> comma <+> m <> comma <+> text "$X") | m <- own ]) $+$
                                      gcKindMacro env n
  where defineLines d []            = text "#define" <+> d
        defineLines d ls            = text "#define" <+> d <+> char '\\' $+$
                                      nest 4 (vcat (map (<+> char '\\') (init ls) ++ [last ls]))

-- The kind of the objects of class n, which the code generated for the class
-- allocates them in. The header defines it also for a class written in C
-- outside __builtin__, whose list is in the C extension of its module.
gcKindMacro env n                   = text "#define" <+> gcName env (NoQ n) "GCKIND" <+>
                                        text "ACTON_GC_KIND" <> parens (instStruct env n <> comma <+> gcFieldsName env (NoQ n))

-- Stops the C build unless the field list of the instance struct of class n
-- covers every word of the struct. The check takes chunks of 64 words, as
-- many as the struct can have: a word for the class, one for each attribute
-- but eight for a FixedArray[8, float], whose vector of eight floats the
-- struct holds, and one more for each optional scalar, which may start a
-- presence word.
gcFieldChecks env n props           = text "ACTON_GC_CHECK_FIELDS" <> parens (args <> comma <+> pretty chunks) <> semi $+$
                                      vcat [ text "ACTON_GC_CHECK_WORDS" <> parens (args <> comma <+> pretty k) <> semi | k <- [1 .. chunks - 1] ]
  where args                        = instStruct env n <> comma <+> gcFieldsName env (NoQ n)
        chunks                      = (1 + sum (map (attrWords . snd) props) + length (filter (isOptionalScalar . snd) props) + 63) `div` 64
        attrWords t                 = if t == tFixed8 then 8 else 1

-- For a class n with parents a and body b whose struct is generated and holds
-- members of its own after those of its parent: stops the C build unless every
-- member of the list of the parent, which the list of n starts with
-- (gcFieldMacros), ends at or before the start of the first member that n
-- declares itself
gcParentCheck env n a b
  | not (definedInC env n b), (Just c, f : _) <- gcFields
                                    = text "ACTON_GC_CHECK_PARENT" <> parens (instStruct env n <> comma <+> gcFieldsName env (tcname c) <> comma <+> f) <> semi
  | otherwise                       = empty
  where (_,_,gcFields)              = optionalFieldDecls env n a (memberProps env n) (nativeLayout b) (varsig env)

-- Stores the descriptor of the objects of the class of method table table,
-- whose instance struct and field list are struct and fields, into the table
gcDescribe table struct fields      = text "ACTON_GC_DESCRIBE" <> parens (table <> comma <+> struct <> comma <+> fields) <> semi

gcName env q s                      = gen env (unalias env q) <> text ("G_" ++ s)

gcFieldsName env q                  = gcName env q "GCFIELDS"

instStruct env n                    = text "struct" <+> genTopName env n

methodtable env n                   = methodtable' env (NoQ n)

staticwitness env n                 = gen env (witName n)

methodtable' env n                  = closureDescriptor env n <>
                                      maybe empty (sharedMethods . fst) (sharedClosureSpec env n)

tableName (GName m n)               = GName m (Derived n suffixMethods)
tableName n                         = error ("#### tableName " ++ show n)

witName (GName m n)                 = GName m (Derived n suffixWitness)
witName n                           = error ("#### witName " ++ show n)

newcon env n                        = gen env (conName $ gname env n)

newcon' env (NoQ n)                 = newcon env n
newcon' env n                       = gen env $ conName $ unalias env n

conName (GName m n)                 = GName m (Derived n suffixNew)

serializeSup env c                  = methodtable' env c <> dot <> gen env serializeKW
deserializeSup env c                = methodtable' env c <> dot <> gen env deserializeKW

classKW                             = primKW "class"
classnameKW                         = primKW "name"
gcdescrKW                           = primKW "GCdescr"
classidKW                           = primKW "class_id"
superclassKW                        = primKW "superclass"
componentsKW                        = name "components"

primROOT                            = gPrim "ROOT"
primROOTINIT                        = gPrim "ROOTINIT"
primRegister                        = gPrim "register"

primToInt                           = name "toB_int"
primToU64                           = name "toB_u64"
primToBigInt                        = name "toB_bigint"
primToBigInt2                       = name "toB_bigint2"
primToFloat                         = name "to$float"
primToStr                           = name "actStrFromCString"
primToBytearray                     = name "to$bytearray"
primToBytes                         = name "actBytesFromCStringLength"
primFORMATLen                       = gPrim "FORMAT_len"

tmpV                                = primKW "tmp"

tSerialstate                        = tCon $ TC (GName mPrim (name "Serial$state")) []
primStepSerialize                   = gPrim "step_serialize"
primStepDeserialize                 = gPrim "step_deserialize"
primValSerialize                    = gPrim "val_serialize"
primValDeserialize                  = gPrim "val_deserialize"
primDREGISTER                       = gPrim "DREGISTER"
primNEWTUPLE                        = gPrim "NEWTUPLE"
primNEWTUPLE0                       = gPrim "NEWTUPLE0"


-- Implementation -----------------------------------------------------------------------------------

cModule env srcbase srcText emitLines m = fst $ cModuleParts Nothing ExtC env srcbase srcText emitLines m

cModuleParts supportInclude extLang env0 srcbase srcText emitLines (Module m imps _ stmts)
                                    = (mainDoc, supportDoc)
  where adapterDocs                 = vcat [ declFunctionWithStorage (setInClass (defineTVars q env1)) (text "static") (genTopName env helper) adapter
                                           | (helper,q,adapter) <- closureAdapterDefsX $ envX envWithFields ]
        split                       = isJust supportInclude
        mainDoc                     = (if inBuiltin env then text "#include \"builtin/builtin.c\"" else empty) $+$
                                      text "#include \"rts/common.h\"" $+$
                                      include env (if inBuiltin env then "" else "out/types") m $+$
                                      vcat [ literalConstDef n l | (l,n) <- literalConsts ] $+$
                                      -- The names the passes made up, which the header leaves out.
                                      hDecls isInternal envDecl stmts $+$
                                      ext_include $+$
                                      gcChecks envDecl stmts $+$
                                      embedDecls env m stmts $+$
                                      (if split then empty else adapterDocs) $+$
                                      declModuleSelect (\d -> not split || not (closureDecl d)) True envWithLine stmts $+$
                                      maybe globalChunkDefs (\file -> text "#include" <+> doubleQuotes (text file)) supportInclude $+$
                                      text "int" <+> genTopName env initFlag <+> equals <+> text "0" <> semi $+$
                                      (text "void" <+> genTopName env initKW <+> parens empty <+> char '{') $+$
                                      nest 4 (text "if" <+> parens (genTopName env initFlag) <+> text "return" <> semi $+$
                                              genTopName env initFlag <+> equals <+> text "1" <> semi $+$
                                              ext_init $+$
                                              initImports $+$
                                              (if split then supportInitName <> parens empty <> semi else initTables envWithFields stmts) $+$
                                              globalChunkCalls) $+$
                                      char '}'
        supportDoc                  = text "/* Generated closure support and module initialization. */" $+$
                                      adapterDocs $+$
                                      declModuleSelect closureDecl False envWithLine stmts $+$ globalChunkDefs $+$
                                      text "static void" <+> supportInitName <> parens empty <+> char '{' $+$
                                      nest 4 (initTables envWithFields stmts) $+$ char '}'
        supportInitName             = genTopName env initKW <> text "$support"
        -- A constant for each distinct str literal of the module that is not
        -- a shared str (sharedStr) and for each distinct bytes literal,
        -- numbered per kind in the order that the statements hold them.
        lits                        = nubOrd (literals stmts)
        literalConsts               = zip [ l | l@(StrLit bs) <- lits, isNothing (sharedStr bs) ] (constNames "str$") ++
                                      zip [ l | l@BytesLit{} <- lits ] (constNames "bytes$")
        constNames prefix           = [ gen env0 (GName m (name (prefix ++ show i))) | i <- [0 :: Int ..] ]
        env                         = modX env0 $ \x -> x{ literalConstsX = Map.fromList literalConsts }
        closureDecl (Class _ n _ _ _ _ _) = isClosureName n
        closureDecl _               = False
        initImports                 = vcat [ initName env m <> parens empty <> semi | m <- modNames imps ]
        (globalChunkDefs, globalChunkCalls) = initGlobalChunks env1 stmts
        external                    = notImpl && not (inBuiltin env)
        -- The NotImplemented bodies: an .ext.c, which the .c includes, or an
        -- .ext.zig, which the build compiles on its own and whose __ext_init__
        -- the .c declares
        ext_include
          | not notImpl             = empty
          | extLang == ExtZig       = text "void" <+> genTopName env (name "__ext_init__") <+> parens (text "void") <> semi
          | otherwise               = text "#include" <+> doubleQuotes (text srcbase <> text ".ext.c")
        ext_init                    = if notImpl then genTopName env (name "__ext_init__") <+> parens empty <> semi else empty
        notImpl                     = hasNotImpl stmts
        env1                        = classdefine stmts env
        envDecl                     = declEnv env stmts
        -- Emit a C #line directive for a given Acton SrcLoc if available
        actFile                     = srcbase ++ ".act"
        -- Our AST source locations (SrcLoc) carry byte offsets (start,end), not (row,col).
        -- C's #line requires a 1-based line number, so we convert offsets -> line numbers.
        -- We precompute line start offsets and use an IntMap + lookupLE for O(log n) mapping.
        lineStarts :: [Int]
        lineStarts                  = 0 : [ i+1 | (i,c) <- zip ([0..] :: [Int]) srcText, c == '\n' ]
        lineMap    :: IM.IntMap Int
        lineMap                     = IM.fromList (zip lineStarts ([1..] :: [Int]))
        offsetToLine :: Int -> Int
        offsetToLine off            = case IM.lookupLE off lineMap of
                                         Just (_, ln) -> ln
                                         Nothing      -> 1
        emitLine NoLoc              = empty
        emitLine (Loc startOffset _) =
            text "#line" <+> pretty (offsetToLine startOffset) <+> doubleQuotes (text actFile)
        envWithFields               = moduleDeclEnv env m stmts
        envWithLine                 = if emitLines then setLineEmit emitLine envWithFields else envWithFields


-- | The arrays of the module's data C file that the embed expressions of
-- 'stmts' name.  A file without content has no array.
embedDecls env m stmts              = vcat [ text "extern const unsigned char" <+> embedName env m p <> text "[]" <> semi
                                           | p <- Data.Set.toList (Data.Set.fromList [ p | Embed _ p (Just (size,_)) <- embedExprs stmts, size > 0 ]) ]


declModule                         = declModuleSelect (const True) True

-- Thread the complete environment through both partitions, even for omitted
-- declarations. Fragments share the main translation unit, its header and
-- the declarations at its top.
declModuleSelect :: (Decl -> Bool) -> Bool -> GenEnv -> Suite -> Doc
declModuleSelect select globals env [] = empty
declModuleSelect select globals env (Decl _ ds : ss)
                                    = vcat [ declDecl env1 d | d <- ds, select d ] $+$
                                      declModuleSelect select globals env1 ss
  where env1                        = gdefine (envOf ds) env
declModuleSelect select globals env (Signature{} : ss) = declModuleSelect select globals env ss
declModuleSelect select globals env (s : ss)
                                    = (if globals then vcat [ genTypeDecl env n t <+> genTopName env n <> semi | (n,NVar t) <- te ] else empty) $+$
                                      declModuleSelect select globals env1 ss
  where te                          = excludeDefined env (envOf s)
        env1                        = gdefine te env


genPosPar env n d t p
    | isMaybeOutFunction n t        = args <> comma' maybeOutParam
    | otherwise                     = args
    where PosPar x y z p1           = p
          args
            | not (contextIs env CtxClass) || d == Static
                                    = match p (posrow t)
            | isInit n              = gen env p
            | p1 == PosNIL          = genTypeDecl env x (fromJust y) <+> gen env x
            | otherwise             = genTypeDecl env x (fromJust y) <+> gen env x <> comma <+> match p1 (posrow t)
          match (PosPar n (Just t) Nothing PosNIL) (TRow _ _ _ t' _ _)
                                    = genVolatile env n <+> settype env (rawParam t' t) t <+> gen env n
          match (PosPar n (Just t) Nothing r) (TRow _ _ _ t' _ tl)
                                    = genVolatile env n <+> settype env (rawParam t' t) t <+> gen env n <> comma <+> match r tl
          match PosNIL (TNil _ _)   = empty
          match p TVar{}            = gen env p
          match p t                 = error ("Internal error CodeGen.genPosPar: n = "++show n++", p = "++show p++", t ="++show t)
          rawParam _ TUnboxed{}     = True
          rawParam _ _              = False
          isInit (Derived _ n)      = n == initKW 
          isInit n                  = n == initKW
        
workerStorage :: GenEnv -> Name -> Doc
workerStorage env n = case Map.lookup n (specialisationsX (envX env)) of
    Just Spec.PrivateWorker -> text "static __attribute__((noinline))"
    _ -> empty

-- Only the original entry point accepts arbitrary witnesses. Compare all
-- of them before unboxing an argument or touching the caller's storage.
workerDispatch :: GenEnv -> Name -> Doc
workerDispatch env n
    | not (contextIs env CtxClass),
      Just (Spec.Dispatch calls) <- Map.lookup n (specialisationsX (envX env)) = vmap dispatch calls
    | otherwise = empty
  where
    dispatch plan = text "if" <+> parens condition <+> text "return" <+> result <> semi
      where condition = hsep (punctuate (text " &&") guards)
            guards = map same (Spec.checks plan) ++ map sameClass (Spec.classChecks plan)
            call = genTopName env (Spec.targetName plan) <> parens (commaSep arg (Spec.arguments plan))
            result = maybe call (\ty -> genBoxed env ty call) (Spec.boxResult plan)
    sameClass (v,cls) = gen env v <+> text "&& (void *)" <> gen env v <> text "->" <> gen env classKW
                        <+> text "== (void *)&" <> methodtable env cls
    same (v,sw) = text "(void *)" <> gen env v <+> text "== (void *)"
                  <> staticWitnessValue env (B.staticWitnessExpr sw)
    arg (v,Nothing) = gen env v
    arg (v,Just ty) = genUnboxed env ty (gen env v)

declDecl :: GenEnv -> Decl -> Doc
declDecl env d@Def{dname=n}         = declFunctionWithStorage env (workerStorage env n) (genTopName env n) d

declDecl env (Class _ n q as b _ ddoc)
    | Just (family,_) <- sharedClosureSpec env (NoQ n) = declSharedClosure env1 n q b' family
    | isClosureName n               = declClosure env1 n q b'
    | cDefinedClass                 = vcat [ declDecl env1 d{ dname = methodname n (dname d) } | Decl _ ds <- b', d@Def{} <- ds ] $+$
                                      text "struct" <+> classname env n <+> methodtable env n <> semi
    | otherwise                     = optionalInitializer (setPlainClass (null sup_c) env1) n b' $+$
                                      vcat [ method d | Decl _ ds <- b', d@Def{} <- ds ] $+$
                                      serialization $+$
                                      declCleanup env1 n sup_c $+$
                                      declCon env1 n q b $+$
                                      text "struct" <+> classname env n <+> methodtable env n <> semi
  where b'                          = vsubst [(tvSelf, tCon c)] b
        c                           = TC (NoQ n) (map tVar $ qbound q)
        env1                        = setInClass (defineTVars q env)
        props                       = structProps env n
        sup_c                       = filter ((`elem` special_repr) . tcname) as
        special_repr                = [qnActor] -- To be extended...
        cDefinedClass               = inBuiltin env && definedInC env n b
        serialization
          | definedInC env n b      = text "#ifndef" <+> genTopName env n <> text "G_CUSTOM_SERIALIZATION" $+$
                                      defaultSerialization $+$ text "#endif"
          | otherwise              = defaultSerialization
        defaultSerialization       = declSerialize env1 n c props sup_c $+$
                                      declDeserialize env1 n c props sup_c
        method d
          | dname d == initKW,
            Just _ <- optionalInitializerDef b',
            TFun _ _ r _ _ <- sctype $ fst $ schemaOf env (eVar n),
            optionalConstructorRow r = optionalInitializerAdapter env1 n c d
          | otherwise               = declDecl (setPlainClass (null sup_c) env1) d{ dname = methodname n (dname d) }

declDecl env Typedef{}              = empty

declFunction env symbol            = declFunctionWithStorage env empty symbol

declFunctionWithStorage env storage symbol def@Def{dname=n,pos=p,dbody=b,deco=d}
  | Just spec <- unboxedMethodParams env n p
                                    = original $+$ worker spec
  where original                     = declFunctionWithABI env storage symbol Nothing def
        rawSymbol                    = unboxedMethodSymbol symbol
        worker (recv, t, rt, rawParams)
          | usesRawReceiverOnly recv t b
                                    = declFunctionWithABI env storage rawSymbol (Just rt) def{pos=rawParams}
          | otherwise               = storage <+> repType env (restype rt) <+> rawSymbol <>
                                      parens (genPosPar env n d rt rawParams) <+> char '{' $+$
                                      nest 4 (text "return" <+> symbol <>
                                              parens (commaSep (arg recv t) (bound rawParams)) <> semi) $+$
                                      char '}'
        arg recv t n | n == recv     = genBoxed env t (gen env n)
                     | otherwise    = gen env n
declFunctionWithStorage env storage symbol def
                                    = declFunctionWithABI env storage symbol Nothing def

declFunctionWithABI env storage symbol abi (Def dloc n q p KwdNIL (Just t) b d fx ddoc)
  | hasNotImpl b                    = storage <+> t3 <+> symbol <+> parens (genPosPar env n d t1 p) <> semi $+$
                                      text "/*" $+$ 
                                      decl $+$
                                      text "*/"
  | otherwise                       = decl
  where methnm n@(Derived c n0)
          |n0 == suffixNewact        = n
          |otherwise                = n0
        methnm n0                   = n0
        t1                          = fromMaybe defaultType abi
        defaultType                 = case methodType n of
                                         Just t' -> t'
                                         Nothing -> error "Internal error: CodeGen.declDecl"
        methodType n@(Derived c n0)
          | contextIs env CtxClass,
            NClass q _ _ _ _ <- findQName (NoQ c) env
                                    = Just $ B.rtypeOf env (TC (NoQ c) (map tVar $ qbound q)) n0
        methodType n                = B.generalType env (methnm n)
        -- The synthesized reflective getter carries an empty body (return None)
        -- through type checking and hashing so it pins no fields; here we ignore
        -- that body and emit the real field-reflecting if-chain from the class
        -- property set (see genGetAttr). __get_attr__ is a reserved name (a user
        -- definition is rejected in Types), so the only method reaching this guard
        -- is the compiler-synthesized placeholder.
        (ss',vs)
          | Derived c n0 <- n, n0 == getAttrKW
                                    = (genGetAttr env1 c, [])
          | Just body <- genVersionedList env1 p b = body
          | Just body <- genVersionedRows env1 p b = body
          | otherwise               = genSuite env1 b
        decl                        = emit dloc $+$
                                      storage <+> t3 <+> symbol <+> parens (genPosPar (setVolVars vs env) n d t1 p) <+> char '{' $+$
                                      nest 4 (workerDispatch env1 n $+$ stackIteratorDecls env1 $+$ ss') $+$
                                      char '}'
        env1                        = modX env3 $ \x -> x{ stackIteratorsX = if t2 == tR then [] else loops,
                                                         dictKeysX = keyLoops loops,
                                                         optionalLocalsX = optionalParamsX x `Map.union` Map.fromList
                                                           [ (v,s) | (v,NVar vt) <- envOf b, Just s <- [optionalScalar vt], v `notElem` bound p ] }
        env3                        = modX env2 $ \x -> x{ iteratorWitnessesX = witnessBindings
                                                         , unboxedCallWitnessesX = Map.fromList [(v,e) | (v,e) <- witnessBindings,
                                                               Map.lookup v witnessWrites == Just 1, v `notElem` bound p]
                                                         , functionParamsX = HashSet.fromList (bound p) }
        loops                       = stackIteratorLocals env3 b
        witnessBindings             = [(v,e) | Assign _ [PVar _ v _] e <- b, isWitness v]
        witnessWrites               = Map.fromListWith (+) [(v,1 :: Int) | v <- assigned b, isWitness v]
        env2                        = setFreshSelf freshSelfName $ setMaybeOut mbMaybeOut $ setRet t2 $ ldefine (envOf p) $ defineTVars q env
        freshSelfName
          | plainClassX (envX env),
            Derived _ n0 <- n,
            isInitName n0,
            d == NoDec,
            PosPar x _ _ _ <- p     = Just x
          | otherwise               = Nothing
        t2                          = exposeMsg fx t
        t3 | isMaybeOutFunction n t1 = genVolatile env n <+> boolType
           | otherwise              = genVolatile env n <+> settype env (rawReturn (restype t1)) t2
        mbMaybeOut
          | isMaybeOutFunction n t1 = maybeValueType t2
          | otherwise               = Nothing
        rawReturn TUnboxed{}        = True
        rawReturn _                 = False
        emit                        = getLineEmit env



-- Add a second ABI for concrete, synchronous methods on a generated
-- witness class. The table and its ordinary boxed entry are untouched.
unboxedProtocolMethod env tc n
  | TC qn@(GName m Derived{}) [] <- tc,
    m /= mBuiltin, m /= mPrim,
    NClass [] _ attrs _ _ <- findQName qn env,
    Just (NDef (TSchema _ [] _) NoDec _) <- findAttrInfoIn n attrs,
    TFun l fx (TRow rl k label t def rest) kw result <- B.rtypeOf env tc n,
    fx == fxPure,
    t == tFixed8,
    not (isMaybeOutFunction n (B.rtypeOf env tc n))
                                    = Just (t, TFun l fx (TRow rl k label (TUnboxed NoLoc t) def rest) kw result)
unboxedProtocolMethod _ _ _          = Nothing

unboxedMethodParams env (Derived c n) (PosPar wit wt wd (PosPar recv (Just t) Nothing rest))
  | Just m <- thismod env,
    isWitness wit,
    Just (receiver, rt) <- unboxedProtocolMethod env (TC (GName m c) []) n,
    t == receiver                   = Just (recv, t, rt, PosPar wit wt wd (PosPar recv (Just (TUnboxed NoLoc t)) Nothing rest))
unboxedMethodParams _ _ _            = Nothing

unboxedMethodSymbol symbol          = symbol <> text "_unboxed_receiver"

-- The boxed body uses an explicit UnBox for raw reads of this parameter.
-- If it also needs the object itself, route the raw entry through the boxed
-- implementation with one box, preserving object identity within that call.
usesRawReceiverOnly n t body        = n `notElem` assigned body && n `notElem` free (suite body)
  where suite                       = map (runIdentity . W.walkStmt (Identity . expr) (Identity . suite))
        expr (UnBox t' (Var _ (NoQ x)))
          | x == n, t' == t         = eNone
        expr e                      = runIdentity $ W.walkExpr (Identity . expr) e

-- Only the typed body and a tiny restore wrapper remain class-specific. The
-- latter supplies the class when deserializing NULL: the
-- ordinary dispatcher has already consumed the object's class-id header.
declSharedClosure env n q b family  = resume $+$ restore $+$
                                      text "struct" <+> sharedClass family <+> closureDescriptor env (NoQ n) <> semi
  where [Def{pos=p@(PosPar self (Just selfT) Nothing args),dbody=body,ann=Just result,dfx=fx}]
                                    = [d | Decl _ ds <- b, d@Def{dname=i} <- ds, i == sharedPrimary family]
        env1                       = setMaybeOut Nothing $ setRet (exposeMsg fx result) $ ldefine (envOf p) env
        (ss,_)                     = genSuite env1 body
        resume                     = sharedBodySig env n family <+> char '{' $+$
                                      nest 4 (repType env selfT <+> gen env self <+> equals <+>
                                                parens (repType env selfT) <> text "$closure" <> semi $+$
                                              vcat [ repType env t <+> gen env arg <+> equals <+>
                                                       parens (repType env t) <> value <> semi
                                                     | ((arg,t),(_,value)) <- zip (zip (bound args) (parTypes args)) (sharedArgs family) ] $+$ ss) $+$ char '}'
        restore                    = sharedRestoreSig env n family <+> char '{' $+$
                                      nest 4 (text "return" <+> sharedHelper family "restore" <> parens
                                        (char '&' <> closureDescriptor env (NoQ n) <> text ", self, state") <> semi) $+$ char '}'

-- Keep named, typed capture fields and per-body class identity. Share the cold
-- serialization walk and effect adapters; invocation has no extra indirection or
-- per-instance descriptor pointer.
declClosure env n q b               = vcat [ declDecl env d{ dname = methodname n (dname d) }
                                            | Decl _ ds <- b, d@Def{} <- ds, emitClosureMethod env n (dname d) ] $+$
                                      adapterGuard $+$ layout $+$ serializer $+$ deserializer $+$ constructor $+$
                                      text "struct" <+> classname env n <+> methodtable env n <> semi
  where tc                          = TC (NoQ n) (map tVar $ qbound q)
        props                       = closureProps env n q
        -- Shared adapters dispatch through the primitive method-table prefix.
        -- Check the target slot before using it with another arity/signature.
        adapterGuard
          | Just base <- adapterBase n,
            Map.member (n,attr_call_) (closureAdaptersX $ envX env)
                                    = text "_Static_assert" <> parens
                                        (slotOffset (genTopName env n) ==: slotOffset (gen env base) <+> text "&&" <+>
                                         slotSize (genTopName env n) ==: slotSize (gen env base) <> comma <+>
                                         doubleQuotes (text "Closure adapter slot mismatch")) <> semi
          | otherwise               = empty
        target                      = attr_eval_
        slotOffset c                = text "offsetof" <> parens (text "struct" <+> c <> text "G_class" <> comma <+> gen env target)
        slotSize c                  = text "sizeof" <> parens (parens (parens c <> text "0") <> text "->$class->" <> gen env target)
        a ==: b                     = a <+> text "==" <+> b
        layoutName                  = genTopName env (Derived n (name "layout"))
        (fieldsOwner,ownerCaptures)  = Map.findWithDefault (n, map fst props) n (closureFieldsX $ envX env)
        fieldsName                  = genTopName env (Derived fieldsOwner (name "fields"))
        -- The compact closure codec uses word-sized temporaries. Use the
        -- existing per-field boxing codec when a capture is an eight-lane value.
        hasVectorCapture            = any ((== tFixed8) . snd) props
        layout | hasVectorCapture   = empty
               | otherwise          = (if null props || fieldsOwner /= n then empty else
                                        text "static const struct $ClosureField" <+> fieldsName <> text "[] = {" $+$
                                        nest 4 (vcat [ field i t <> comma | (i,t) <- props ]) $+$ text "};") $+$
                                      -- No runtime check or extra object state is needed.
                                      (if null props || fieldsOwner == n then empty else
                                        text "_Static_assert" <> parens
                                          (hcat (punctuate (text " && ")
                                            [ text "$CLOSURE_FIELD_EQ" <> parens (hsep $ punctuate comma
                                                [ genTopName env n, gen env i, genTopName env fieldsOwner, gen env j ])
                                              | ((i,_),j) <- zip props ownerCaptures ]) <>
                                           comma <+> doubleQuotes (text "Closure capture layout mismatch")) <> semi) $+$
                                      text "static const struct $ClosureLayout" <+> layoutName <+> text "= {" $+$
                                      nest 4 (hsep $ punctuate comma
                                        [ text "sizeof" <> parens (text "struct" <+> genTopName env n),
                                          text "($SerializableG_class)&" <> methodtable env n,
                                          gcName env (NoQ n) "GCKIND",
                                          pretty (length props), if null props then text "NULL" else fieldsName ]) $+$ text "};"
        field i t                   = braces $ hsep $ punctuate comma
                                        [ fieldOffset n i, fieldSize n i, text (closureFieldId t) ]
        fieldOffset c i             = text "offsetof" <> parens (text "struct" <+> genTopName env c <> comma <+> gen env i)
        fieldSize c i               = text "sizeof" <> parens (parens (parens (genTopName env c) <> text "0") <> text "->" <> gen env i)
        self                        = name "self"
        st                          = name "state"
        pars                        = PosPar self (Just $ tCon tc) Nothing $ PosPar st (Just tSerialstate) Nothing PosNIL
        codecArgs                   = hsep $ punctuate comma [gen env self, char '&' <> layoutName, gen env st]
        serializer
          | hasVectorCapture        = declSerialize env n tc props []
          | otherwise               = text "void" <+> genTopName env (methodname n serializeKW) <> parens (gen env pars) <+> char '{' $+$
                                      nest 4 (text "$closure_serialize" <> parens codecArgs <> semi) $+$ char '}'
        deserializer
          | hasVectorCapture        = declDeserialize env n tc props []
          | otherwise               = gen env (tCon tc) <+> genTopName env (methodname n deserializeKW) <> parens (gen env pars) <+> char '{' $+$
                                      nest 4 (text "return" <+> text "$closure_deserialize" <> parens codecArgs <> semi) $+$ char '}'
        TFun _ _ r _ _              = sctype $ fst $ schemaOf env (eVar n)
        conPars                     = pPar paramNames r
        captures                    = concat [ drop 1 (bound p) | Decl _ ds <- b, Def{dname=i,pos=p} <- ds, i == initKW ]
        captureArgs                 = zip captures (bound conPars)
        assignments
          | Data.List.sort captures == Data.List.sort (map fst props), length captures == length (bound conPars)
                                    = vcat [ gen env tmpV <> text "->" <> gen env i <+> equals <+> gen env arg <> semi
                                             | (i,arg) <- captureArgs ]
          | otherwise               = error "Internal error CodeGen.declClosure: capture/constructor mismatch"
        constructor                 = gen env (tCon tc) <+> newcon env n <> parens (gen env conPars) <+> char '{' $+$
                                      nest 4 (gen env (tCon tc) <+> gen env tmpV <+> equals <+> acton_new env n <> semi $+$
                                              assignments $+$
                                              text "return" <+> gen env tmpV <> semi) $+$ char '}'

-- The external copies, for the Zig backend, of the top-level NotImplemented
-- functions of a module with an .ext.h. Its definitions are static inline,
-- so a function that it defines has no symbol that Zig can call. A copy
-- takes the name extCopyName gives and calls the function by its own name,
-- which reaches a definition in the .ext.c as well.
extCopies env stmts                 = vcat [ extCopy env1 d | Decl _ ds <- stmts, let env1 = gdefine (envOf ds) env,
                                                              d@Def{} <- ds, hasNotImpl (dbody d) ]

extCopy env (Def _ n q p KwdNIL (Just t) _ d fx _)
                                    = result <+> genTopName env (extCopyName n) <> parens (genPosPar env1 n d t1 p) <+> char '{' $+$
                                      nest 4 (text "return" <+> genTopName env n <> parens (hsep (punctuate comma args)) <> semi) $+$
                                      char '}'
  where env1                        = defineTVars q env
        t1                          = fromMaybe (error ("Internal error: CodeGen.extCopy " ++ show n)) (B.generalType env n)
        result
          | isMaybeOutFunction n t1 = boolType
          | otherwise               = settype env (unboxed (restype t1)) (exposeMsg fx t)
        unboxed TUnboxed{}          = True
        unboxed _                   = False
        args                        = map (gen env) (bound p) ++ [ maybeOutParamName | isMaybeOutFunction n t1 ]

extCopyName n                       = Derived n (globalName "ext")

declCleanup env n sup_c
  -- TODO: only match if this is an actor, or even better if this actor has a __cleanup__ method defined (not empty!?)
  | not (null sup_c)                = -- Only for actors
                                      text "void" <+> genTopName env (methodname n attr_finalizer) <+> parens (text "void *obj, void *cdata") <+> char '{' $+$
                                      -- t_cleanupQ_Foo self = (t_cleanupQ_Foo)obj;
                                      -- self->$class->__cleanup__(self);
                                      nest 4 ((genTopName env n) <+> gen env self <+> equals <+> parens (genTopName env n) <> text "obj" <> semi $+$
                                              gen env self <> text "->" <> gen env classKW <> text "->" <> gen env cleanupKW <> parens (gen env self) <> semi) $+$
                                      char '}'
  | otherwise                       = empty
  where self                        = name "self"

declSerialize env n c props sup_c   = (text "void" <+> genTopName env (methodname n serializeKW) <+> parens (gen env pars) <+> char '{') $+$
                                      nest 4 (super_step $+$ vcat [ step i | i <- props, fst i `notElem`super_attrs ]) $+$
                                      char '}'
  where pars                        = PosPar self (Just $ tCon c) Nothing $ PosPar st (Just tSerialstate) Nothing PosNIL
        st                          = name "state"
        self                        = name "self"
        super_step | [c] <- sup_c   = serializeSup env (tcname c) <> parens (parens (gen env $ tcname c) <> gen env self <> comma <+> gen env st) <> semi
                   | otherwise      = empty
        super_attrs                 = [ i | c <- sup_c, i <- conAttrs env (tcname c) ]
        step (i,t)
          | isOptionalScalar t         = gen env primStepSerialize <> parens (optionalFieldName env (NoQ n) "box" i <>
                                        parens (gen env self) <> comma <+> gen env st) <> semi
          | t == tFixed8            = gen env primStepSerialize <>
                                      parens (genBoxed env t (gen env self <> text "->" <> gen env i) <> comma <+> gen env st) <> semi
          | B.isUnboxable t         = gen env primValSerialize <> parens (text (class_id t) <> comma <+> text "&" <> gen env self <> text "->" <> gen env i <> comma <+> gen env st) <> semi
          | otherwise               = gen env primStepSerialize <> parens (gen env self <> text "->" <> gen env i <> comma <+> gen env st) <> semi 

declDeserialize env n c props sup_c = (gen env (tCon c) <+> genTopName env (methodname n deserializeKW) <+> parens (gen env pars) <+> char '{') $+$
                                      nest 4 (word <+> gen env tmpV <> semi $+$ optcreate $+$ super_step $+$ vcat [ step i | i <- props, fst i `notElem` super_attrs ] $+$ ret) $+$
                                      char '}'
  where pars                        = PosPar self (Just $ tCon c) Nothing $ PosPar st (Just tSerialstate) Nothing PosNIL
        st                          = name "state"
        self                        = name "self"
        -- An object of the pointer-free kind is not cleared, so the presence
        -- words of its optional scalars are set before either phase returns
        optcreate                   = (text "if" <+> parens (text "!" <> gen env self) <+> char '{') $+$
                                      nest 4 (alloc $+$
                                              (text "if" <+> parens (text "!" <> gen env st) <+> char '{') $+$
                                              nest 4 (text "return" <+> gen env self <> semi) $+$
                                              char '}' $+$
                                              register) $+$
                                      char '}'
        register                    = gen env primDREGISTER <> parens (gen env self <> comma <+> gen env st) <> semi
        alloc                       = gen env self <+> equals <+> acton_new env n <> semi $+$
                                      optionalMaskInit env n (gen env self)
        super_step | [c] <- sup_c   = deserializeSup env (tcname c) <> parens (parens (gen env $ tcname c) <> gen env self <> comma <+> gen env st) <> semi
                   | otherwise      = empty
        super_attrs                 = [ i | c <- sup_c, i <- conAttrs env (tcname c) ]
        step (i,t)
           | Just s <- optionalScalar t = genOptionalStore env (NoQ n) (gen env self) i
                                         (optionalHelper s "from_box" <> parens (gen env primStepDeserialize <> parens (gen env st)))
           -- A pointer comes back NULL whatever its row holds
           | t `elem` B.pointerTypes = gen env primValDeserialize <> parens (gen env st) <> semi $+$
                                      gen env self <> text "->" <> gen env i <+> text "= NULL" <> semi
           | t == tFixed8           = gen env self <> text "->" <> gen env i <+> equals <+>
                                      genUnboxed env t (gen env primStepDeserialize <> parens (gen env st)) <> semi
           | B.isUnboxable t        = gen env tmpV <+> text "=" <+> gen env primValDeserialize <> parens (gen env st) <> semi $+$
                                      text "memcpy" <> parens (text "&" <> gen env self <> text "->" <> gen env i <> comma <+> text "&" <> gen env tmpV <> comma <+> text "sizeof" <> parens (gen env self <> text "->" <> gen env i)) <> semi
           -- The --db restore fills objects that an earlier pass allocated
           | otherwise              = genStoreAttr env (gen env self) i (gen env primStepDeserialize <> parens (gen env st))
        ret                         = text "return" <+> gen env self <> semi


-- Emit the body of the synthesized reflective getter __get_attr__(self, name).
-- One branch per instance property: `if name == "attr": return self.attr`,
-- comparing UTF-8 bytes to C literals without allocating, then `return None`.
-- Object/list/value fields are returned by a plain pointer cast to B_value
-- (valid even when the field's class was pruned to an opaque forward
-- declaration); unboxable fields, scalars and the pointers cptr and ?cptr,
-- are boxed with the builtin toB_* helpers, and toB_cptr gives None for
-- NULL. Reading an un-vivified optional field yields B_None, which the
-- caller treats as absent.
genGetAttr env cname                = case findQName (NoQ cname) env of
                                        NClass{} -> body
                                        _        -> retNone
  where body                        = vcat [ branch n t | (n,t) <- structProps env cname ] $+$ retNone
        retNone                     = text "return" <+> gen env eNone <> semi
        self                        = name "self"
        branch n t                  = (text "if" <+> parens (nameEq n) <+> char '{') $+$
                                      nest 4 (text "return" <+> parens (text "B_value") <> retval n t <> semi) $+$
                                      char '}'
        nameEq n                    = text "B_str_eq_lit" <> parens (gen env nameKW <> comma <+> lit <> comma <+> len)
          where lit                 = doubleQuotes (text (nstr n))
                len                 = text "sizeof" <> parens lit <+> text "- 1"
        retval n t
          | isOptionalScalar t         = optionalFieldName env (NoQ cname) "box" n <> parens (gen env self)
          | B.isUnboxable t         = genBoxed env t (field n)
          | otherwise               = parens (field n)
        field n                     = gen env self <> text "->" <> gen env n


initTables env []                   = empty
initTables env (Decl _ ds : ss)     = vcat [ initOne n q as b | Class _ n q as b _ ddoc <- ds ] $+$
                                      initTables env1 ss
  where env1                        = gdefine (envOf ds) env
        initOne n q as b
          | Just spec@(family,_) <- sharedClosureSpec env1 (NoQ n)
                                    = sharedHelper family "class_init" <> parens (hsep $ punctuate comma $
                                        [ char '&' <> closureDescriptor env1 (NoQ n), doubleQuotes (genTopName env1 n)
                                          ] ++ shapeArg family spec ++
                                        [ genTopName env1 (methodname n $ sharedPrimary family),
                                          genTopName env1 (methodname n deserializeKW) ]) <> semi $+$
                                      gcDescribe (char '&' <> methodtable' env1 (NoQ n)) (text "struct" <+> sharedPayload spec)
                                        (sharedPayload spec <> text "G_GCFIELDS")
          | otherwise              = char '{' $+$ nest 4 (initClassBase env1 n q as hC $+$ initClass env1 n q b hC) $+$ char '}'
          where hC                 = inBuiltin env && definedInC env1 n b
        shapeArg SharedAction{} _  = [] -- R1's fixed layout needs no per-class shape pointer.
        shapeArg _ spec            = [char '&' <> sharedPayload spec <> text "_shape"]

initTables env (s : ss)             = initTables env ss


-- Emit module-global init as helpers of <= globalsPerChunk statements, returning
-- (definitions, in-order calls). At -O0 each temporary gets its own never-reused
-- stack slot, so one function over a generated module's tens of thousands of
-- globals (e.g. YANG) builds a multi-MB frame that overflows the startup stack.
-- Sound because each statement is self-contained: it writes a global, and later
-- statements read that global, not a C local (see initGlobalDocs).
globalsPerChunk                     = 250 :: Int

initGlobalChunks env stmts          = (vcat defs, vcat calls)
  where chunks                      = chunksOf globalsPerChunk (initGlobalDocs env stmts)
        chunkName k                 = genTopName env initKW <> text "$g" <> pretty k
        defs                        = [ (text "static void" <+> chunkName k <+> parens empty <+> char '{') $+$
                                        nest 4 (vcat chunk) $+$
                                        char '}'
                                      | (k,chunk) <- zip [0 :: Int ..] chunks ]
        calls                       = [ chunkName k <> parens empty <> semi | k <- [0 .. length chunks - 1] ]

-- Thread env across the module's top-level statements, one Doc per global init
-- in source order (decls/signatures only advance env). Each statement sees the
-- globals defined before it, so cross-statement references resolve to a global,
-- not a C local -- which is what makes the list safe to split into chunks.
initGlobalDocs env []               = []
initGlobalDocs env (Decl _ ds : ss) = initGlobalDocs (gdefine (envOf ds) env) ss
initGlobalDocs env (Signature{} : ss) = initGlobalDocs env ss
initGlobalDocs env (s : ss)         = initGlobalDoc env s
                                      : initGlobalDocs (gdefine (excludeDefined env (envOf s)) env) ss

-- Render one module-global init, independent of chunking: a typed single-name
-- target writes straight to its global; anything else is emitted generically,
-- then each global it defines is copied from the C local genStmt1 bound (dead
-- at once, since later refs use the global).
initGlobalDoc env (Assign _ [PVar _ n (Just t)] e)
  | not (n `HashSet.member` localDefined env)
                                    = genTopName env n <+> equals <+> assignRHS env n t e <> semi
initGlobalDoc env s                 = genStmt1 env s $+$
                                      vcat [ genTopName env n <+> equals <+> gen env n <> semi | (n,_) <- excludeDefined env (envOf s) ]

initClassBase env c q as hasCDef    = methodtable env c <> dot <> gen env classnameKW <+> equals <+> doubleQuotes (genTopName env c) <> semi $+$
                                      gcDescribe (char '&' <> methodtable env c) (instStruct env c) (gcFieldsName env (NoQ c)) $+$
                                      methodtable env c <> dot <> gen env superclassKW <+> equals <+> super <> semi $+$
                                      vcat [ inherit c' n | (c',n) <- inheritedAttrs env (NoQ c) ]
  where tc                          = TC (NoQ c) [ tVar v | QBind v _ <- q ]
        super                       = if null as then text "NULL" else parens (gen env qnSuperClass) <> text "&" <> methodtable' env (tcname $ head as)
        inherit c' n
          | hasCDef                 = methodtable env c <> dot <> gen env n <+> equals <+> genTopName env (methodname c n) <> semi
          | otherwise               = methodtable env c <> dot <> gen env n <+> equals <+> inheritedCast n <> methodtable' env c' <> dot <> gen env n <> semi
        inheritedCast n             = case lookup n (fullAttrEnv env tc) of
                                        Just (NVar t) -> parens (gen env (vsubst [(tvSelf,tCon tc)] t))
                                        _             -> methodCast env c q n

initClass env c q [] hasCDef        = vcat [ methodtable env c <> dot <> gen env n <+> equals <+> genTopName env (methodname c n) <> semi | n <- [serializeKW,deserializeKW] ] $+$
                                      if hasCDef then empty else gen env primRegister <> parens (char '&' <> methodtable env c) <> semi
initClass env c q (Decl _ ds : ss) b
                                    = vcat [ methodAssign env c q n | Def{dname=n} <- ds ] $+$
                                      initClass env1 c q ss b
  where env1                        = gdefine (envOf ds) env
initClass env c q (Signature{} : ss) b = initClass env c q ss b
initClass env c q (s : ss) b
  | isNotImpl s                     = initClass env c q ss b
  | otherwise                       = genStmt1 env s $+$
                                      vcat [ genTopName env c <> dot <> gen env n <+> equals <+> gen env n <> semi | (n,_) <- te ] $+$
                                      initClass env1 c q ss b
  where te                          = excludeDefined env (envOf s)
        env1                        = ldefine te env

-- A direct method implementation can have a more specific C signature than the
-- class-table slot, for example when a method returns Self.  The table slot is
-- the public ABI, so cast the generated function pointer to that shape.
methodAssign env c q n
  | isClosureName c, n == initKW    = methodtable env c <> dot <> gen env n <+> text "= NULL;"
  | Just helper <- Map.lookup (c,n) (closureAdaptersX $ envX env)
                                    = methodtable env c <> dot <> gen env n <+> equals <+> methodCast env c q n <> genTopName env helper <> semi
  | otherwise                       = methodtable env c <> dot <> gen env n <+> equals <+> methodCast env c q n <> genTopName env (methodname c n) <> semi

methodCast env c q n                = case lookup n (fullAttrEnv env tc) of
                                        Just (NDef _ Static _) -> parens (funsig2 env Nothing rt)
                                        Just (NSig _ Static _) -> parens (funsig2 env Nothing rt)
                                        Just (NDef _ _ _)      -> parens (methsig2Name env tc (Just n) Nothing rt)
                                        Just (NSig _ _ _)      -> parens (methsig2Name env tc (Just n) Nothing rt)
                                        _                     -> empty
  where tc                          = TC (NoQ c) (map tVar $ qbound q)
        rt                          = B.rtypeOf env tc n

initFlag                            = name "done$"

methodname c n                      = Derived c n

class Gen a where
    gen                             :: GenEnv -> a -> Doc
    genV                            :: GenEnv -> a -> (Doc,[Name])

    genV env x                      = (gen env x,[])
    gen env x                       = fst(genV env x)

instance (Gen a) => Gen (Maybe a) where
    gen env x                       = maybe empty (gen env) x
    genV env x                      = maybe (empty,[]) (genV env) x

instance Gen ModName where
    gen env (ModName ns)            = hcat $ punctuate (text "Q_") $ map (gen env) ns

instance Gen QName where
    gen env (GName m n)
      | m == mPrim                  = char '$' <> text (nstr n)
      | m == mBuiltin               = text "B_" <> text (nstr n)
      | otherwise                   = gen env m <> text "Q_" <> text (mkCident $ nstr n)
    gen env (NoQ n)                 = gen env n
    gen env n@QName{}
--      | n `elem` B.mathfuns         = text (nstr (noq n))
      | otherwise                   = gen env (unalias env n)

instance Gen Name where
    gen env nm                      = text $ unCreserved $ mkCident $ nstr nm

genTopName env n                    = gen env (gname env n)

genQName env (NoQ n)
  | isGlobal env n                  = genTopName env n
  | isAlias n env                   = genTopName env n
genQName env n                      = gen env n

gname env n                         = unalias env (NoQ n)

mkCident "complex"                  = "complx"
mkCident "__complex__"              = "__complx__"
mkCident "complx"                   = "A_complex"
mkCident "__complx__"               = "A___complex__"

mkCident (c:s)
  | isAlpha c                       = c : esc s
  | otherwise                       = hex c ++ esc s
  where isAlpha c                   = c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c `elem` ['_','$']
        isAlphaNum c                = isAlpha c || c `elem` ['0'..'9']
        esc (c:s) | isAlphaNum c    = c : esc s
                  | otherwise       = hex c ++ esc s
        esc ""                      = ""
        hex c                       = "X_" ++ showHex (fromEnum c) "_"

-- Reserve the escaped spellings too, so stdout and A_stdout stay distinct.
unCreserved str
  | reserved str                    = preEscape str
  | otherwise                       = str
  where reserved ('A':'_':s)         = reserved s
        reserved s                  = s `Data.Set.member` rws
        rws                         = Data.Set.fromList [
                                        "stdin",
                                        "stdout",
                                        "stderr",
                                        "ERROR",
                                        "alignas",
                                        "alignof",
                                        "auto",
                                        "bool",
                                        "break",
                                        "case",
                                        "char",
                                        "const",
                                        "constexpr",
                                        "continue",
                                        "default",
                                        "do",
                                        "double",
                                        "else",
                                        "enum",
                                        "extern",
                                        "false",
                                        "float",
                                        "for",
                                        "goto",
                                        "if",
                                        "inline",
                                        "int",
                                        "long",
                                        "nullptr",
                                        "register",
                                        "restrict",
                                        "return",
                                        "short",
                                        "signed",
                                        "sizeof",
                                        "static",
                                        "static_assert",
                                        "struct",
                                        "switch",
                                        "thread_local",
                                        "true",
                                        "typedef",
                                        "typeof",
                                        "typeof_unqual",
                                        "union",
                                        "unsigned",
                                        "void",
                                        "volatile",
                                        "while",
                                        "_Alignas",
                                        "_Alignof",
                                        "_Atomic",
                                        "_BitInt",
                                        "_Bool",
                                        "_Complex",
                                        "_Decimal128",
                                        "_Decimal32",
                                        "_Decimal64",
                                        "_Generic",
                                        "_Imaginary",
                                        "_Noreturn",
                                        "_Static_assert",
                                        "_Thread_local"
                                      ]



preEscape str                       = "A_" ++ str

word                                = text "$WORD"

-- A subclass can override _linear_index2. Only project storage when
-- the receiver has the standard class and the expected dense layout.
matrixObject :: GenEnv -> Name -> Doc
matrixObject env m = parens (parens (gen env qnMatrix) <> parens (gen env m))

standardMatrix :: GenEnv -> Doc -> Doc
standardMatrix env obj = obj <> text "->" <> gen env classKW <+> text "== &" <> methodtable' env qnMatrix

denseLayout :: Doc -> Doc -> [Doc]
denseLayout obj width =
    [obj <> text "->_offset == 0", obj <> text "->_row_stride ==" <+> width,
     obj <> text "->_column_stride == 1"]

-- Repeated passes over flat records or dense float matrices. A matrix
-- index has a row counter and a constant column, and a flat index has
-- an aligned counter and a constant offset. Keep the same loop schedule.
data RowStorage = FlatRows | MatrixRows deriving Eq

data VersionedRows = VersionedRows
    { rowStorage :: RowStorage
    , rowArray   :: Name       -- the array or the matrix
    , rowCount   :: Name       -- the local with its length or the number of rows
    , rowCountOptional :: Bool -- whether that local is an ?int
    , rowStride  :: Integer    -- the elements of a flat record
    , rowWidth   :: Integer    -- the elements that a record or a row needs
    }

-- The plan for a function whose body passes over rows alone: the first
-- statement sets the number of rows and the next two are the outer loop.
versionedRows :: GenEnv -> PosPar -> Suite -> Maybe VersionedRows
versionedRows env params body@[lengthStmt, iterStmt, timeLoop, end@(Return _ (Just None{}))] = do
    (len, lenType, lenExpr) <- rowBinding lengthStmt
    (kind, arr) <- case Loop.arrayLength lenExpr of
        Just a -> do
            Just (NVar t) <- pure (lookup a (envOf params))
            guard (boxedRepType t == tArray tFloat && boxedRepType lenType == tInt)
            return (FlatRows, a)
        Nothing -> do
            guard (boxedRepType lenType == tInt || optionalScalar lenType == Just tInt)
            [a] <- pure [n | (n, NVar t) <- envOf params,
                              TCon _ (TC q [elemT]) <- [unalias env t],
                              q == qnMatrix, elemT == tFloat]
            return (MatrixRows, a)
    let env1 = genEnvAfter env lengthStmt
    (RangeTo limit, 1, _, payload, inner, valueStmt : ignoredStmt : rows) <-
        countedRangeLoop env1 iterStmt timeLoop [end]
    limitName <- rowLocal limit
    guard (limitName `elem` bound params)
    (value, _, valueExpr) <- rowBinding valueStmt
    guard (maybeJustValueExpr inner valueExpr == Just payload)
    (_, _, ignored) <- rowBinding ignoredStmt
    guard (rowLocal ignored == Just value)
    guard (arr `notElem` assigned body &&
           length (filter (== len) (assigned body)) == 1)
    let rowEnv = genEnvAfterSuite inner [valueStmt, ignoredStmt]
    stride <- case kind of
        MatrixRows -> return 1
        FlatRows -> do
            firstInit : firstLoop : rest <- pure rows
            (_, step, _, _) <- rowTraversal kind rowEnv len [] firstInit firstLoop rest
            guard (step > 0 && 2 * step <= toInteger (maxBound :: Int64))
            return step
    width <- verifyRows kind rowEnv arr len stride [] rows
    guard (kind == FlatRows || width > 0)
    return (VersionedRows kind arr len (kind == MatrixRows && optionalScalar lenType == Just tInt) stride width)
versionedRows _ _ _ = Nothing

-- Split short, single-loop functions on a stable numeric list
-- parameter. Only the element representation is invariant. Length and
-- data are re-read by the ordinary checked accessors on both paths.
genVersionedList :: GenEnv -> PosPar -> Suite -> Maybe (Doc,[Name])
genVersionedList env params body = do
    guard (length body <= 7 && ret env /= tR)
    [(a, ty)] <- pure [(n,t) | (n,NVar t) <- envOf params, t == tList tInt || t == tList tFloat]
    guard (a `notElem` assigned body)
    [Loop.NormalizedFor it t src _ _ _ consumer] <-
        pure [loop | (s,w) <- zip body (drop 1 body), Just loop <- [Loop.normalizedFor s w]]
    guard (length consumer <= 7 && a `elem` free src)
    let aliases = case builtinIteratorSource env t src of
            Just (spec,_,xs) | spec == listIteratorSpec, rowLocal xs == Just a -> [a,it]
            _ -> [a]
        emit mode = genSuite (modX env $ \x -> x{listEncodingX = [(n,mode) | n <- aliases]}) body
        (fast,fv) = emit True
        (slow,sv) = emit False
        test = text "B_list_kind" <> parens (gen env a) <+> text "==" <+> text (if ty == tList tInt then "B_LIST_INT" else "B_LIST_FLOAT")
    return (text "if" <+> parens test <+> lbrace $+$ nest 4 fast $+$ text "} else {" $+$ nest 4 slow $+$ rbrace, Data.List.nub (fv++sv))

listMode :: GenEnv -> Expr -> Doc
listMode env e = case rowLocal e >>= (\n -> lookup n (listEncodingX (envX env))) of
                   Just True  -> text "B_LIST_RAW_READ"
                   Just False -> text "B_LIST_BOXED_READ"
                   Nothing    -> text "B_LIST_DYNAMIC"

genVersionedRows :: GenEnv -> PosPar -> Suite -> Maybe (Doc, [Name])
genVersionedRows env params body = do
    VersionedRows kind arr len opt stride width <- versionedRows env params body
    guard (not opt || optionalLocal env len)
    lengthStmt : _ <- pure body
    let env1 = genEnvAfter env lengthStmt
        lenDoc = gen env len
        storage base = text "double *const" <+> rowDataName <+> equals <+> text "(double *)" <> base <> text "->data;"
        (lengthDoc, vol0) = genSuite env [lengthStmt]
        (slow, vol2) = genSuite env1 (tail body)
        emit decl tests locals slot =
            let fastEnv = modX env1 $ \x -> x{ verifiedArraysX = Map.singleton arr slot }
                (fast, vol1) = genSuite fastEnv (tail body)
                cond = nest 4 (vcat (punctuate (text " &&") tests))
                c = lengthDoc $+$ decl $+$ text "if" <+> parens cond <+> lbrace
                    $+$ nest 4 (locals $+$ fast) $+$ text "} else {" $+$ nest 4 slow $+$ rbrace
            in (c, vol0 ++ vol1 ++ vol2)
    case kind of
        FlatRows -> do
            -- Allow room for the induction update and the next loop condition.
            let tests = [lenDoc <+> text ">= 0", lenDoc <+> text "<= INT64_MAX -" <+> pretty (2 * stride),
                         lenDoc <+> text "%" <+> pretty stride <+> text "== 0"]
            return (emit empty tests (storage (gen env arr)) (arraySlot rowDataName))
        MatrixRows -> do
            -- The largest column accessed determines the minimum width.
            -- Index with the actual width, even when some columns are unused.
            let obj = matrixObject env arr
                cols = obj <> text "->_columns"
                buf = obj <> text "->_data"
                height = if opt then lenDoc <> text ".value" else genRawExprAs env1 tInt (eVar len)
                tests = [lenDoc <> text ".present" | opt] ++
                    [height <+> text "> 0", height <+> text "<= INT64_MAX - 2",
                     standardMatrix env obj, obj <> text "->_rows >=" <+> height,
                     cols <+> text ">=" <+> pretty width] ++ denseLayout obj cols ++
                    [buf <+> text "!= NULL",
                     text "!__builtin_mul_overflow" <> parens (height <> comma <+> cols <> comma <+> text "&$row_extent"),
                     text "$row_extent <=" <+> buf <> text "->length"]
                locals = text "const int64_t $row_width =" <+> cols <> semi $+$ storage buf
                rowAt i = parens (rowDataName <+> text "+" <+> parens i <+> text "* $row_width")
            return (emit (text "int64_t $row_extent;") tests locals rowAt)

rowDataName = text "$verified_row_data"

rowBinding (Assign _ [PVar _ n (Just t)] e) = Just (n, t, e)
rowBinding _ = Nothing

rowAssignment (Assign _ [PVar _ n _] e) = Just (n, e)
rowAssignment _ = Nothing

rowUnwrap (Paren _ e) = rowUnwrap e
rowUnwrap (Box _ e) = rowUnwrap e
rowUnwrap (UnBox _ e) = rowUnwrap e
rowUnwrap e = e

rowLocal e | Var _ (NoQ n) <- rowUnwrap e = Just n
rowLocal _ = Nothing

rowInt e | Int _ value _ <- rowUnwrap e = Just value
rowInt _ = Nothing

rowTrue e | Bool _ True <- rowUnwrap e = True
rowTrue _ = False

rowCondition (If _ [Branch test [Pass _]] [Break _]) = Just (rowUnwrap test)
rowCondition _ = Nothing

rowOffset e
  | Just n <- rowLocal e = Just (n, 0)
  | BinOp _ lhs Plus rhs <- rowUnwrap e = (,) <$> rowLocal lhs <*> rowInt rhs
rowOffset _ = Nothing

rowLoop :: Name -> Name -> Stmt -> Maybe (Integer, Integer, Suite)
rowLoop len i (While _ true (test : body) []) = do
    guard (rowTrue true)
    CompOp _ lhs [OpArg Lt rhs] <- rowCondition test
    guard (rowLocal rhs == Just len)
    (index, margin) <- rowOffset lhs
    guard (index == i)
    (statements, AugAssign _ (UnBox t target) PlusA increment) <- Data.List.unsnoc body
    guard (t == tInt && rowLocal target == Just i)
    stride <- rowInt increment
    return (margin, stride, statements)
rowLoop _ _ _ = Nothing

-- A counted range and an explicit induction variable can visit the same
-- rows. Both must start at zero or one stride past a proven row. Reuse
-- the counted-loop checks and verify that the target takes its payload.
rowTraversal :: RowStorage -> GenEnv -> Name -> [Name] -> Stmt -> Stmt -> Suite
             -> Maybe (Name, Integer, GenEnv, Suite)
rowTraversal kind env len active start loop rest
  | Just (bounds, step, _, payload, inner, bind : body) <-
        countedRangeLoop env start loop rest = do
      (i, t, rhs) <- rowBinding bind
      guard (boxedRepType t == tInt && maybeJustValueExpr inner rhs == Just payload)
      guard (not (i `HashSet.member` localDefined env))
      case bounds of
          RangeTo stop -> guard (rowLocal stop == Just len)
          RangeFromTo first stop -> guard (rowLocal stop == Just len && validStart step first)
          -- Reaching the fast path proves the saved optional stop is present.
          RangeOptional first stop -> guard (kind == MatrixRows && rowLocal stop == Just len && validStart step first)
      return (i, step, genEnvAfter inner bind, body)
  | otherwise = do
      (i, first) <- rowAssignment start
      (margin, step, body) <- rowLoop len i loop
      guard (margin `elem` [0, step] && validStart step first)
      return (i, step, genEnvAfter env start, body)
  where
    validStart step e = rowInt e == Just 0 || case rowOffset e of
        Just (n, off) -> n `elem` active && off == step
        Nothing -> False

-- Compute the minimum width from all reads and writes. Reject the whole
-- region if any access or effect cannot be verified.
verifyRows :: RowStorage -> GenEnv -> Name -> Name -> Integer -> [Name] -> Suite -> Maybe Integer
verifyRows kind env arr len stride active = go env
  where
    go here (start : loop@While{} : rest) = do
        (i, step, inner, body) <- rowTraversal kind here len active start loop rest
        guard (i `notElem` (arr : len : active) && step == stride)
        max <$> verifyRows kind inner arr len stride (i:active) body <*> go here rest
    go here (stmt:rest) = max <$> validStmt stmt <*> go (genEnvAfter here stmt) rest
    go _ [] = Just 0
    validStmt stmt
      | Just (n, e) <- rowAssignment stmt, n `notElem` (arr : len : active) = scalar e
    validStmt (Expr _ (Call _ f (PosArg a (PosArg idx (PosArg value PosNil))) KwdNil))
      | kind == FlatRows, Var _ q <- stripTApp f, q == primUArraySetFloat =
          max <$> validIndex a idx <*> scalar value
    validStmt (Expr _ (Call _ f (PosArg a (PosArg i (PosArg j (PosArg value PosNil)))) KwdNil))
      | kind == MatrixRows, Var _ q <- stripTApp f, q == qnMatrixSetFloat =
          max <$> cell a i j <*> scalar value
    validStmt _ = Nothing
    validIndex a idx = do
        guard (rowLocal a == Just arr)
        (n, off) <- rowOffset idx
        guard (n `elem` active && off >= 0 && off < stride)
        return (off + 1)
    cell a i j = do
        guard (rowLocal a == Just arr)
        r <- rowLocal i
        col <- rowInt j
        guard (r `elem` active && col >= 0 && col < toInteger (maxBound :: Int64))
        return (col + 1)
    scalar e = case rowUnwrap e of
      Var _ (NoQ n) | n /= arr -> Just 0
      Int{} -> Just 0
      Float{} -> Just 0
      BinOp _ lhs op rhs | op `elem` [Plus, Minus, Mult, Div] -> max <$> scalar lhs <*> scalar rhs
      Call _ f (PosArg value PosNil) KwdNil
        | stdSqrt env f -> scalar value
      Call _ f (PosArg a (PosArg idx PosNil)) KwdNil
        | kind == FlatRows, Var _ q <- stripTApp f, q == primUArrayGetFloat -> validIndex a idx
      Call _ f (PosArg a (PosArg i (PosArg j PosNil))) KwdNil
        | kind == MatrixRows, Var _ q <- stripTApp f, q == qnMatrixGetFloat -> cell a i j
      _ -> Nothing

stdSqrt :: GenEnv -> Expr -> Bool
stdSqrt env f
  | Var _ q <- stripTApp f           = unalias env q == GName (modName ["std", "math"]) (name "sqrt")
stdSqrt _ _ = False

arraySlot :: Doc -> Doc -> Doc
arraySlot ptr idx = ptr <> brackets idx

genVerifiedAccess :: GenEnv -> Expr -> PosArg -> Maybe Doc
genVerifiedAccess env f p = do
    let arrays = verifiedArraysX (envX env)
    guard (not (Map.null arrays))
    Var _ primitive <- pure (stripTApp f)
    PosArg arrayExpr (PosArg idx rest) <- pure p
    access <- rowLocal arrayExpr >>= (`Map.lookup` arrays)
    let slot = access (genRawExprAs env tInt idx)
    case rest of
      PosNil | primitive == primUArrayGetFloat -> Just slot
      PosArg value PosNil | primitive == primUArraySetFloat ->
          Just (slot <+> equals <+> genRawExprAs env tFloat value)
      PosArg col PosNil | primitive == qnMatrixGetFloat ->
          Just (slot <> brackets (genRawExprAs env tInt col))
      PosArg col (PosArg value PosNil) | primitive == qnMatrixSetFloat ->
          Just (slot <> brackets (genRawExprAs env tInt col) <+> equals <+> genRawExprAs env tFloat value)
      _ -> Nothing

-- Eight consecutive float reads in a FixedArray literal can share one range
-- check. Require local variables so no effectful expression is elided.
genFloatLoad8 :: GenEnv -> PosArg -> Maybe Doc
genFloatLoad8 env p = do
    (a, i) <- floatLoad8 p
    return $ text "$arrayD_U_load8_float" <> parens (gen env a <> comma <+> genRawExprAs env tInt i)

-- The array and the first index of the reads
floatLoad8 :: PosArg -> Maybe (Expr, Expr)
floatLoad8 p = do
    lanes@((a, i) : _) <- mapM lane (posargs p)
    arr <- rowLocal a
    start <- rowLocal i
    guard (all ((== Just arr) . rowLocal . fst) lanes)
    offsets <- mapM (rowOffset . snd) lanes
    guard (offsets == [(start, k) | k <- [0..7]])
    return (a, i)
  where
    lane e = do
        Call _ f (PosArg a (PosArg i PosNil)) KwdNil <- pure (rowUnwrap e)
        Var _ q <- pure (stripTApp f)
        guard (q == primUArrayGetFloat)
        return (a, i)

-- Match a range(8) loop that copies vec[lane] to arr[start + lane].
-- The inputs must be parameters so evaluating them once cannot skip any
-- side effects.
genFloatStore8 :: GenEnv -> Name -> GenEnv -> Suite -> Suite -> Maybe Doc
genFloatStore8 env payload consumerEnv consumer following = do
    (arr, start, vec) <- floatStore8 env payload consumerEnv consumer following
    guard (all (maybe False (`HashSet.member` functionParamsX (envX env)) . rowLocal) [arr, start, vec])
    return $ text "$arrayD_U_store8_float" <> parens (gen env arr <> comma <+>
              genRawExprAs env tInt start <> comma <+> genRawExprAs env tFixed8 vec) <> semi

-- The array, the first index and the vector of the writes, all variables.
-- Both bindings must be private to the loop.
floatStore8 :: GenEnv -> Name -> GenEnv -> Suite -> Suite -> Maybe (Expr, Expr, Expr)
floatStore8 env payload consumerEnv [bindLane, bindValue, Expr _ store] following = do
    (lane, _, source) <- rowBinding bindLane
    guard (maybeJustValueExpr consumerEnv source == Just payload)
    (value, _, rhs) <- rowBinding bindValue
    let loopLocal n = not (n `HashSet.member` localDefined env) && n `notElem` free following
    guard (loopLocal lane && loopLocal value)
    Call _ readFn (PosArg vec (PosArg k PosNil)) KwdNil <- pure (rowUnwrap rhs)
    Var _ getLane <- pure (stripTApp readFn)
    guard (getLane == primFixed8Index && rowLocal k == Just lane)
    Call _ writeFn (PosArg arr (PosArg ix (PosArg x PosNil))) KwdNil <- pure (rowUnwrap store)
    Var _ setItem <- pure (stripTApp writeFn)
    guard (setItem == primUArraySetFloat && rowLocal x == Just value)
    BinOp _ start Plus offset <- pure (rowUnwrap ix)
    guard (rowLocal offset == Just lane)
    guard (all (isJust . rowLocal) [arr, start, vec])
    return (arr, start, vec)
floatStore8 _ _ _ _ _ = Nothing

-- A failed guard must run the checked loop from index zero. It can write
-- a prefix before raising IndexError on the first invalid array access.
genPointwise :: GenEnv -> Name -> Expr -> Loop.Pointwise -> Doc -> Doc
genPointwise env iter stop plan checked =
    lbrace $+$ nest 4 (limitDecl $+$ paths) $+$ rbrace
  where
    dst = Loop.destination plan
    inputs = Loop.inputs plan
    counter = gen env (Derived iter (globalName "counter"))
    limit = gen env (Derived iter (globalName "limit"))
    limitDecl = text "const int64_t" <+> limit <+> equals <+> genRawExprAs env tInt stop <> semi
    fits n = gen env n <> text "->length >=" <+> limit
    -- Array storage is fixed and there are no intervening calls. Do not
    -- promise restrict: the caller may pass dst as any or all inputs.
    pointer n = gen env (Derived iter (Derived n (globalName "storage")))
    binding n = text "double *const" <+> pointer n <+> equals <+> gen env n <> text "->data;"
    slot n = pointer n <> brackets counter
    coefficient n = genRawExprAs env tFloat (eVar n)
    scalar (Loop.Load n) = slot n
    scalar (Loop.Coefficient n) = coefficient n
    scalar (Loop.Arithmetic op l r) = parens (scalar l <+> binPretty op <+> scalar r)
    fast = vcat (map binding (dst : inputs)) $+$
           loop (slot dst <+> equals <+> scalar (Loop.value plan) <> semi)
    loop b = rangeHeader "int64_t" counter limit <+> lbrace $+$ nest 4 b $+$ rbrace
    paths | null inputs = fast
          | otherwise = text "if" <+> parens (hsep (punctuate (text " &&") (map fits inputs))) <+> lbrace
                        $+$ nest 4 fast $+$ text "} else {" $+$ nest 4 (loop checked) $+$ rbrace

-- Validate each dimension with the same range and payload checks as the
-- normal counted loop. LoopOpt derives invariant bounds for these ranges.
nestLimits :: GenEnv -> Loop.Nest -> Maybe Loop.Limits
nestLimits env plan@(Loop.Nest _ domains _ _) = do
    (_, bounds) <- foldM dimension (env, []) domains
    Loop.proveRanges plan (reverse bounds)
  where
    dimension (outer, ranges) (Loop.Domain i prefix start loop rest) = do
        let here = genEnvAfterSuite outer prefix
        (bounds, 1, _, payload, inner, Assign _ [PVar _ ix _] src : _) <-
            countedRangeLoop here start loop rest
        guard (i == ix && not (i `HashSet.member` localDefined here) &&
               maybeJustValueExpr inner src == Just payload)
        return (inner, bounds : ranges)

-- Reuse normal statement generation for arithmetic and verified accesses.
genSchedule :: GenEnv -> Map.Map Name Doc -> Loop.Schedule -> Doc
genSchedule env limits (Loop.Then first second) =
    genSchedule env limits first $+$ genSchedule env limits second
genSchedule env limits (Loop.Counted i body) =
    rangeHeader "int64_t" (gen env i) (limits Map.! i) <+> lbrace
    $+$ nest 4 (steps (ldefine [(i, NVar (TUnboxed NoLoc tInt))] env) body)
    $+$ rbrace
  where
    steps _ [] = empty
    steps e (Loop.Run ss : rest) = fst (genSuite e ss) $+$ steps (genEnvAfterSuite e ss) rest
    steps e (loop : rest) = genSchedule e limits loop $+$ steps e rest
genSchedule env _ (Loop.Run ss) = fst (genSuite env ss)

-- Retain both the original checked nest and its hoisted version. Only a
-- proven independent reduction may use the output as temporary storage.
genNest :: GenEnv -> Name -> Loop.Nest -> Loop.Limits -> [Loop.MatrixAccess] ->
           (Map.Map Name Doc -> Doc) -> Doc -> Doc
genNest outer iter plan@(Loop.Nest _ _ checks _) proof matrices fast checked =
    lbrace $+$ nest 4 (decls $+$ paths) $+$ rbrace
  where
    buffers = Map.fromList [(slot,m) | Loop.MatrixAccess m slot _ _ <- matrices]
    env = ldefine [(slot,NVar (tArray tFloat)) | slot <- Map.keys buffers] outer
    obj = matrixObject outer
    project (slot,m) = text "B_array const" <+> gen env slot <+> equals <+>
        standardMatrix env (obj m) <+> char '?' <+> obj m <> text "->_data : NULL;"
    dense (Loop.MatrixAccess m slot i j) =
        [gen env slot <> text " != NULL",
         obj m <> text "->_rows ==" <+> (limits Map.! i),
         obj m <> text "->_columns ==" <+> (limits Map.! j)] ++ denseLayout (obj m) (limits Map.! j)
    stops = Loop.scheduleBounds proof
    strict = Loop.strictColumn proof
    widths = Loop.differenceBounds proof
    limits = Map.mapWithKey limit stops
    limit i stop | Just i == strict = parens (extent stop <+> text "- 1")
                 | otherwise = extent stop
    -- Do not repeat the loop header's builtin length call in each guard.
    extent e | Just arr <- Loop.arrayLength e = gen env arr <> text "->length"
             | otherwise = genRawExprAs env tInt e
    storage n = gen env (Derived iter (Derived n (globalName "storage")))
    arrays = Map.fromList [(n, storage n) | Loop.Fits _ n _ <- checks]
    bindings = vcat [ text "double *const" <+> p <+> equals <+> gen env n <> text "->data;"
                    | (n, p) <- Map.toList arrays ]
    -- Empty dimensions take the original path. In particular, an empty
    -- reduction can still store its initial value into a nonempty output.
    -- Check the unadjusted row count before subtracting one for range(i).
    positive | Just col <- strict = [extent (stops Map.! col) <+> text "> 1"]
             | otherwise = [extent e <+> text "> 0"
                           | e <- Data.List.nubBy sameLimit (Map.elems stops)]
    sameLimit a b = rowUnwrap a == rowUnwrap b
    (_, (num, tests)) = runState (foldM check Map.empty checks) (0, [])
    temp i = gen env (Derived iter (globalName ("bound" ++ show i)))
    decls = vcat (map project (Map.toList buffers)) $+$
            vcat [text "int64_t" <+> temp i <> semi | i <- [0 .. num-1]]
    -- For a dense product there is a single checked fallback. Check
    -- storage separation and minimum dimensions in the outer guard too.
    matrixGuards = case choice of
        Just (Loop.Interchange requirements Nothing _) | not (null matrices) ->
            map (requirement (\n -> gen env n <> text "->data")) requirements
        _ -> []
    condition = nest 4 (vcat (punctuate (text " &&")
                    (positive ++ concatMap dense matrices ++ reverse tests ++ matrixGuards)))
    paths = text "if" <+> parens condition <+> lbrace
            $+$ nest 4 (bindings $+$ verified)
            $+$ text "} else {" $+$ nest 4 checked $+$ rbrace
    -- Each builtin array owns one whole allocation. Views use the same
    -- base pointer with separate offsets and strides.
    requirement ptr (Loop.Separate a b) = ptr a <+> text "!=" <+> ptr b
    requirement _ (Loop.UnitStride e) = genRawExprAs env tInt e <+> text "== 1"
    requirement _ (Loop.AtLeast i n) = limits Map.! i <+> text ">=" <+> integer n
    -- Positive extents make both differences safe even if m+n overflows.
    -- A full span also proves k+j fits and is a valid output index.
    requirement _ (Loop.FullSpan i k j) =
        limits Map.! i <+> text "-" <+> limits Map.! k <+> text "==" <+> limits Map.! j <+> text "- 1"
    choice = Loop.scheduleFor stops plan
    guarded requirements extra body =
        let eligible = hsep (punctuate (text " &&") (map (requirement storage) requirements ++ extra))
        in text "if" <+> parens eligible <+> lbrace
           $+$ nest 4 body
           $+$ text "} else {" $+$ nest 4 (fast arrays) $+$ rbrace
    verified = case choice of
        Nothing | Just fill <- Loop.fillSchedule plan ->
            genSchedule (modX env $ \x -> x{verifiedArraysX = Map.map arraySlot arrays}) limits fill
        Nothing -> fast arrays
        Just (Loop.Interchange requirements copy schedule) ->
            let slots = Map.map arraySlot arrays
                run layout = genSchedule (modX env $ \x -> x{verifiedArraysX = layout}) limits schedule
                choose = guarded requirements
            in case copy of
                Nothing | not (null matrixGuards) -> run slots
                        | otherwise -> choose [] (run slots)
                Just t -> transposed t choose (\src slot -> run (Map.insert src (const slot) slots))
    -- Check the positive dimensions against the workspace budget before
    -- multiplying. On failure keep the original loop order and storage.
    tmp = gen env (Derived iter (globalName "transpose"))
    allocate choose fits cols depth body =
        text "double *" <> tmp <> semi $+$ choose [fits, alloc] body
      where
        bytes = cols <+> text "*" <+> depth <+> text "* sizeof(double)"
        alloc = parens (tmp <+> equals <+> text "acton_malloc_atomic" <> parens bytes) <+> text "!= NULL"
    -- All reads of src in this schedule have the same proven subscript.
    -- Only the interchanged path reads the temporary, never the fallbacks.
    transposed (Loop.Transpose src j k maxElems) choose run =
        allocate choose fits nc nk (copy $+$ run src slot)
      where
        nc = limits Map.! j
        nk = limits Map.! k
        index x stride y = gen env x <+> text "*" <+> stride <+> text "+" <+> gen env y
        slot = arraySlot tmp (index k nc j)
        -- Both dimensions are positive. Divide before multiplying so
        -- the element and byte counts cannot overflow, even on 32-bit.
        fits = nc <+> text "<=" <+> integer maxElems <+> text "/" <+> nk
        copy = rangeHeader "int64_t" (gen env k) nk <+> lbrace
            $+$ nest 4 (rangeHeader "int64_t" (gen env j) nc <+> lbrace
                $+$ nest 4 (slot <+> equals <+> arraySlot (storage src) (index j nk k) <> semi)
                $+$ rbrace)
            $+$ rbrace
    require test = modify (\(ts, cs) -> (ts, test : cs))
    check saved proof = case proof of
        Loop.Representable b -> boundDoc b >> return saved
        Loop.Remember n b -> do
            d <- boundDoc b
            return (Map.insert n d saved)
        Loop.Fits _ n (Loop.Counter i) | Loop.arrayLength (stops Map.! i) == Just n -> return saved
        Loop.Fits _ n b -> do
            top <- boundDoc b
            require (top <+> text "<" <+> gen env n <> text "->length")
            return saved
      where
        boundDoc :: Loop.Bound -> State (Int, [Doc]) Doc
        boundDoc (Loop.Fixed e) = case rowInt e of
            Just k -> return (integer k <> text "LL")
            _ -> do
                let d = genRawExprAs env tInt e
                require (d <+> text ">= 0")
                return d
        boundDoc (Loop.Counter i) = return (parens (limits Map.! i <+> text "- 1"))
        boundDoc (Loop.Count i) = return (limits Map.! i)
        boundDoc (Loop.Difference i k) =
            return (parens (extent (widths Map.! (i,k)) <+> text "- 1"))
        -- With positive clip sizes, both endpoints lie in [0, i+1].
        boundDoc (Loop.LowerClip i _) = return (limits Map.! i)
        boundDoc (Loop.UpperClip i _) = return (limits Map.! i)
        boundDoc (Loop.Saved n) = return (saved Map.! n)
        boundDoc (Loop.Sum x y) = checkedOp "add" x y
        boundDoc (Loop.Scale x y) = checkedOp "mul" x y
        -- Short-circuit on overflow, including the last induction update.
        checkedOp op x y = do
            a <- boundDoc x
            b <- boundDoc y
            (i, cs) <- get
            let tmp = temp i
                test = text ("!__builtin_" ++ op ++ "_overflow") <>
                       parens (a <> comma <+> b <> comma <+> text "&" <> tmp)
            put (i+1, test : cs)
            return tmp

genSuite :: GenEnv -> Suite -> (Doc,[Name])
genSuite env [] = (empty,[])
genSuite env (initIter : loop : ss)
  | Just plan <- countedRangeLoop env initIter loop ss = emitLoop plan
  where (cs,vs) = genSuite env ss
        emitLoop (bounds, stride, n, payload, consumerEnv, consumer)
          | Just candidate <- Loop.nested (loopPlansX (envX env)) n,
            Just limits <- nestLimits env candidate,
            Just (nestPlan,matrices) <- Loop.lowerMatrices (unalias env) candidate limits =
              finish (genNest env n nestPlan limits matrices fast forLoop)
          | RangeTo stop <- bounds, stride == 1, rowInt stop == Just 8,
            Just store <- genFloatStore8 env payload consumerEnv consumer ss =
              (getLineEmit env (sloc loop) $+$ store $+$ cs, filterDefined env vs)
          | RangeTo stop <- bounds, stride == 1,
            Just point <- Loop.pointwise (loopPlansX (envX env)) n stop,
            (Assign _ [PVar _ ix _] src : _) <- consumer,
            ix == Loop.indexName point, not (ix `HashSet.member` localDefined env),
            maybeJustValueExpr consumerEnv src == Just payload =
              finish (genPointwise env n stop point checked)
          | otherwise = finish forLoop
          where finish doc          = (getLineEmit env (sloc loop) $+$ doc $+$ cs, bodyVols ++ filterDefined env vs)
                (header, item)      = genRangeCounter env n bounds stride
                (bodyDoc, bodyVols) = genSuite (setVolVars vs consumerEnv) consumer
                value               = text "$MaybeI64" <+> gen env payload <+> equals <+>
                                      braces (text "true," <+> item) <> semi
                checked             = value $+$ bodyDoc
                emitBody b          = header <+> lbrace $+$ nest 4 b $+$ rbrace
                forLoop             = emitBody checked
                fast arrays         = emitBody (value $+$ fst (genSuite fastEnv consumer))
                  where fastEnv     = modX (setVolVars vs consumerEnv) $ \x -> x{ verifiedArraysX = Map.map arraySlot arrays }
genSuite env (s:ss)
  | Just valT <- maybeOut env,
    Just c <- genMaybeOutAssignReturn env valT s ss
                                    = (emit (sloc s) $+$ c, [])
  | otherwise                       = ((emit (sloc s) $+$ c) $+$ cs, vs' ++ filterDefined env vs)
    where (cs,vs) = genSuite (genEnvAfter env s) ss
          (c,vs') = genStmt (setVolVars vs env) s
          emit = getLineEmit env

rangeHeader :: String -> Doc -> Doc -> Doc
rangeHeader ty counter end = text "for" <+> parens
    (text ty <+> counter <+> text "= 0;" <+> counter <+> text "<" <+> end <> semi <+>
     text "++" <> counter)

-- Evaluate the bounds once, even if the body changes a variable in them.
-- For range(stop) the counter itself is the next value. Its last increment
-- can reach INT64_MAX but never exceeds it.
genRangeCounter :: GenEnv -> Name -> RangeBounds -> Integer -> (Doc, Doc)
genRangeCounter env iter bounds stride
  | RangeTo stop <- bounds, stride == 1 =
      case rowInt stop of
        Just k | k >= 0, k <= toInteger (maxBound :: Int64) ->
            (header "int64_t" (integer k <> text "LL"), counter)
        _ -> (limitDecl stop $+$ header "int64_t" limit, counter)
  | otherwise = (arguments $+$ tripCount $+$ header "uint64_t" trips, current)
  where
    local suffix = gen env (Derived iter (globalName suffix))
    counter = local "counter"
    first = local "first"
    limit = local "limit"
    distance = local "distance"
    trips = local "trips"
    step = integer stride <> text "ULL"
    header ty end = rangeHeader ty counter end
    decl ty v e = text ty <+> v <+> equals <+> e <> semi
    limitDecl stop = decl "const int64_t" limit (genRawExprAs env tInt stop)
    arguments = case bounds of
        RangeTo stop -> decl "const int64_t" first (text "0LL") $+$ limitDecl stop
        RangeFromTo start stop -> decl "const int64_t" first (genRawExprAs env tInt start) $+$ limitDecl stop
        -- range(x, None) means range(0, x). Resolve the optional argument
        -- once, after evaluating x, even if the body changes either bound.
        RangeOptional start stop ->
            let arg = local "start"
                opt = local "stop"
                choose yes no = opt <> text ".present ?" <+> yes <+> text ":" <+> no
            in decl "const int64_t" arg (genRawExprAs env tInt start)
               $+$ text "const" <+> optionalType tInt <+> opt <+> equals <+> genOptionalRaw env tInt stop <> semi
               $+$ decl "const int64_t" first (choose arg (text "0LL"))
               $+$ decl "const int64_t" limit (choose (opt <> text ".value") arg)
    -- A positive span can exceed INT64_MAX. Count in unsigned arithmetic
    -- and form only the values actually visited, never last + stride.
    tripCount = decl "const uint64_t" distance
                (first <+> text "<" <+> limit <+> text "? (uint64_t)" <> limit
                 <+> text "- (uint64_t)" <> first <+> text ": 0")
         $+$ decl "const uint64_t" trips
                (distance <+> text "/" <+> step <+> text "+" <+>
                 parens (distance <+> text "%" <+> step <+> text "!= 0"))
    current = text "(int64_t)" <> parens (text "(uint64_t)" <> first <+>
                               text "+" <+> counter <+> text "*" <+> step)

-- Only replace the normalized loop over a private range with a known
-- positive step. Other steps retain the runtime's direction and zero checks.
-- The ordinary loop body consumes the original raw payload and binds its
-- own target. Specialized stores and pointwise loops check that binding.
countedRangeLoop env initIter loop@(While _ _ loopBody _) following
  | ret env /= tR,
    Just (Loop.NormalizedFor iter t source next tested ctor consumer) <- Loop.normalizedFor initIter loop,
    not (iter `HashSet.member` localDefined env),
    let iterEnv = genEnvAfter env initIter,
    let consumerEnv = genEnvAfter iterEnv next,
    Just range <- rangeIterSource env t source,
    Just (bounds, step) <- rangeCallArgs env range,
    Just stride <- maybe (Just 1) rowInt step,
    stride > 0, stride <= toInteger (maxBound :: Int64),
    Just (payload, Var _ (NoQ iter'), MaybeLocal elemT (PayloadRaw rawT)) <- nextMaybeLocal iterEnv next,
    iter == iter', elemT == tInt, rawT == tInt,
    tested == payload, unalias consumerEnv ctor == qnJust,
    iter `notElem` (free consumer ++ free following),
    payload `notElem` free following,
    -- Keep the existing guarded storage hoist for generic FixedArray reads.
    maybe True (Data.Set.null . snd) (fixedArrayLoopPlan (functionParamsX $ envX env) loopBody)
                                    = Just (fromZero bounds, stride, iter, payload, loopLocals consumerEnv consumer, consumer)
  where
    fromZero (RangeFromTo start stop) | rowInt start == Just 0 = RangeTo stop
    fromZero bounds = bounds
    -- The function's envOf does not descend into loops. Keep fresh ?int
    -- locals such as a nested range's upper bound in tagged storage too.
    loopLocals e ss = modX e $ \x -> x{optionalLocalsX = optionalLocalsX x `Map.union` Map.fromList
        [ (n,tInt) | Assign _ [PVar _ n (Just t)] _ <- ss,
                     optionalScalar t == Just tInt, not (n `HashSet.member` localDefined e) ]}
countedRangeLoop _ _ _ _            = Nothing

-- Extend both the ordinary name environment and CodeGen's representation
-- facts after a statement, so production and consumption may be separated.
genEnvAfter env s                   = localRepEnvAfter env s $ ldefine (envOf s) env

genEnvAfterSuite                    = foldl genEnvAfter

-- Track locals whose C representation differs from their Acton type.  A new
-- binding either introduces one such representation or clears any stale one.
localRepEnvAfter env s env1
  | Just (n, _, ml) <- nextMaybeLocal env s
                                    = setLocalRep n ml env1
localRepEnvAfter env (Assign _ [PVar _ n (Just t)] e) env1
  | Just _ <- rangeIterSource env t e
                                    = setLocalRep n (RangeLocal pointerRep) env1
  where pointerRep                  = if n `HashSet.member` localDefined env
                                      then ErasedIterator
                                      else ConcreteRange
localRepEnvAfter env (Assign _ [PVar _ n (Just t)] e) env1
  | Just elemT <- arrayIterSource env t e
                                    = setLocalRep n (ArrayIterLocal elemT) env1
localRepEnvAfter _ s env1           = clearLocalReps (bound s) env1

genMaybeOutAssignReturn env valT (Assign _ [PVar _ n _] e) (Return _ (Just (Var _ n')) : ss)
  | sameLocalName n n'              = Just $ genMaybeOutReturn env valT e $+$ fst (genSuite env ss)
genMaybeOutAssignReturn _ _ _ _     = Nothing

sameLocalName n (NoQ n')            = n == n'
sameLocalName _ _                   = False

genMaybeOutReturn env valT e
  | Just it <- nextIterator env e   = lbrace $+$
                                      nest 4 (gen env (tIterator valT) <+> text "$next_iter" <+> equals <+> genExp env (tIterator valT) it <> semi $+$
                                              text "return $next_iter->$class->__next__($next_iter, $next_out);") $+$
                                      rbrace
  | Just (n, _) <- maybeLocalVar env e
                                    = text "if" <+> parens (genMaybeTag env n) <+> lbrace $+$
                                      nest 4 (char '*' <> maybeOutParamName <+> equals <+> genMaybePayloadBoxed env n <> semi $+$
                                              text "return true" <> semi) $+$
                                      rbrace $+$
                                      text "return false" <> semi
  | Just v <- justValue env e       = char '*' <> maybeOutParamName <+> equals <+> genMaybeOutValue env valT v <> semi $+$
                                      text "return true" <> semi
  | isNothingValue env e            = text "return false" <> semi
  | otherwise                       = lbrace $+$
                                      nest 4 (gen env (tMaybe valT) <+> text "$next_tmp" <+> equals <+> genExp env (tMaybe valT) e <> semi $+$
                                              text "if" <+> parens (text "$ISINSTANCE0" <> parens (text "$next_tmp" <> comma <+> gen env qnJust)) <+> lbrace $+$
                                              nest 4 (char '*' <> maybeOutParamName <+> equals <+> parens (parens (gen env tJustValue) <> text "$next_tmp") <> text "->val" <> semi $+$
                                                      text "return true" <> semi) $+$
                                              rbrace $+$
                                              text "return false" <> semi) $+$
                                      rbrace
  where tJustValue                  = tJust valT

genMaybeOutValue env valT e         = genExp env (typeOf env e) e

justValue env (Call _ f (PosArg v PosNil) KwdNil)
  | isJustCtor env f                = Just v
justValue env (Box _ e)             = justValue env e
justValue env (Paren _ e)           = justValue env e
justValue _ _                       = Nothing

isNothingValue env (Call _ f PosNil KwdNil)
  | isNothingCtor env f             = True
isNothingValue env (Box _ e)        = isNothingValue env e
isNothingValue env (Paren _ e)      = isNothingValue env e
isNothingValue _ _                  = False

isJustCtor env (Var _ n)            = unalias env n == qnJust
isJustCtor env (TApp _ f _)         = isJustCtor env f
isJustCtor _ _                      = False

isNothingCtor env (Var _ n)         = unalias env n == qnNothing
isNothingCtor env (TApp _ f _)      = isNothingCtor env f
isNothingCtor _ _                   = False

-- Extract the receiver from either it.__next__() or next(it).
nextIterator env (Call _ f PosNil KwdNil)
  | Dot _ e n <- stripTApp f,
    n == nextKW                     = Just e
nextIterator env (Call _ f (PosArg e PosNil) KwdNil)
  | isNextFunction env f            = Just e
nextIterator env (Box _ e)          = nextIterator env e
nextIterator env (Paren _ e)        = nextIterator env e
nextIterator _ _                    = Nothing

stripTApp (TApp _ f _)              = stripTApp f
stripTApp e                         = e

isNextFunction env (Var _ n)        = unalias env n == gBuiltin (name "next")
isNextFunction env (TApp _ f _)     = isNextFunction env f
isNextFunction _ _                  = False

-- Recognize iterator variables initialized from range, either directly or
-- through the protocol __iter__ call inserted by earlier passes.
rangeIterSource env t e
  | boxedRepType t == tIterator tInt = rangeNextSource env e
  | otherwise                       = Nothing

-- Peel the forms introduced around a range by typing and protocol lowering.
rangeIterExpr env e
  | boxedRepType (typeOf env e) == tRange
                                    = Just e
rangeIterExpr env (Paren _ e)       = rangeIterExpr env e
rangeIterExpr env (Box _ e)         = rangeIterExpr env e
rangeIterExpr env e@(Call _ f _ KwdNil)
  | isRangeFunction env f           = Just e
rangeIterExpr env (Call _ f (PosArg _ (PosArg r PosNil)) KwdNil)
  | isIteratorIterCall env f        = rangeIterExpr env r
rangeIterExpr _ _                   = Nothing

isRangeFunction env f
  | Var _ n <- stripTApp f          = unalias env n == qnRange
isRangeFunction _ _                 = False

-- Omitted arguments reach CodeGen as None.
rangeCallArgs env (Call _ f (PosArg first (PosArg stop (PosArg step PosNil))) KwdNil)
  | isRangeFunction env f,
    rawIntArg env first,
    missingRangeArg step || rawIntArg env step
                                    = (\b -> (b, presentRangeArg step)) <$> bounds
  where bounds
          | missingRangeArg stop    = Just (RangeTo first)
          | rawIntArg env stop      = Just (RangeFromTo first stop)
          | optionalScalar (typeOf env stop) == Just tInt = Just (RangeOptional first stop)
          | otherwise               = Nothing
rangeCallArgs _ _                   = Nothing

-- Only counted loops resolve a dynamic stop. Range objects still use the
-- general constructor when the raw runtime arguments are not known.
data RawRangeArgs                   = RawRangeArgs (Maybe Expr) Expr (Maybe Expr)

rawRangeArgs env call = do
    (bounds, step) <- rangeCallArgs env call
    case bounds of
        RangeTo stop -> Just (RawRangeArgs Nothing stop step)
        RangeFromTo start stop -> Just (RawRangeArgs (Just start) stop step)
        RangeOptional{} -> Nothing

missingRangeArg (None _)            = True
missingRangeArg (Paren _ e)         = missingRangeArg e
missingRangeArg (Box _ e)           = missingRangeArg e
missingRangeArg (Call _ f (PosArg e PosNil) KwdNil)
  | Var _ q <- stripTApp f, q == primCAST = missingRangeArg e
missingRangeArg _                   = False

presentRangeArg e
  | missingRangeArg e               = Nothing
  | otherwise                       = Just e

rawIntArg env e                     = boxedRepType (typeOf env e) == tInt

genRawRangeArgs env (RawRangeArgs start stop step)
                                    = genArg "0LL" start <> comma <+>
                                      genRawExprAs env tInt stop <> comma <+>
                                      genArg "1LL" step
  where genArg d                    = maybe (text d) (genRawExprAs env tInt)

genRawRangeNew env args             = text "$rangeD_U_new" <> parens (genRawRangeArgs env args)

listIteratorSpec :: StackIteratorSpec
listIteratorSpec                    = ("B_IteratorD_list", "B_list_base_iter_init")

dictKeyIteratorSpec :: StackIteratorSpec
dictKeyIteratorSpec                 = ("B_IteratorD_dict", "$dictD_U_keys_init")

-- These native constructors only initialize a small iterator over their source.
-- Matching the resolved builtin name also excludes user-defined __iter__ calls.
-- Reversed iterators and combinators have additional construction semantics.
builtinIteratorCalls               =
    [ ("CollectionD_SequenceD_listD___iter__", listIteratorSpec)
    , ("CollectionD_ISequenceD_ilistD___iter__", ("B_IteratorD_ilist", "B_ilist_iter_init"))
    , ("CollectionD_arrayD___iter__", ("B_IteratorD_array", "$arrayD_U_iter_init"))
    , ("ContainerD_arrayD___iter__", ("B_IteratorD_array", "$arrayD_U_iter_init"))
    , ("ContainerD_bitarrayD___iter__", ("B_IteratorD_bitarray", "$bitarrayD_U_iter_init"))
    , ("SetD_bitsetD___iter__", ("B_IteratorD_bitset", "$bitsetD_U_iter_init"))
    , ("MappingD_dictD___iter__", keys)
    , ("MappingD_dictD_keys", keys)
    , ("MappingD_dictD_values", values)
    , ("MappingD_dictD_items", items)
    , ("IMappingD_idictD___iter__", idict "B_idict_keys_init")
    , ("IMappingD_idictD_keys", idict "B_idict_keys_init")
    , ("IMappingD_idictD_values", idict "B_idict_values_init")
    , ("IMappingD_idictD_items", idict "B_idict_items_init")
    , ("SetD_setD___iter__", ("B_IteratorD_set", "B_set_iter_init"))
    , ("ISetD_isetD___iter__", ("B_IteratorD_iset", "B_iset_iter_init"))
    , ("ContainerD_strD___iter__", ("B_IteratorD_str", "B_str_iter_init"))
    , ("ContainerD_bytesD___iter__", ("B_IteratorD_bytes", "B_bytes_iter_init"))
    , ("CollectionD_SequenceD_bytearrayD___iter__", ("B_IteratorD_bytearray", "B_bytearray_iter_init"))
    ]
  where keys                        = dictKeyIteratorSpec
        values                      = ("B_IteratorD_dict_values", "$dictD_U_values_init")
        items                       = ("B_IteratorD_dict_items", "$dictD_U_items_init")
        idict init                  = ("B_IteratorD_idict", init)

builtinCallIteratorCalls =
    [ (bwName w, spec)
      | w <- builtinCallWorkers,
      Just spec <- [lookup (bwCName w)
        [("B_list_base_iter", listIteratorSpec),
         ("B_ilist_iter", ("B_IteratorD_ilist", "B_ilist_iter_init")),
         ("B_dict_base_key_iterator", dictKeyIteratorSpec),
         ("B_dict_base_values_iterator", ("B_IteratorD_dict_values", "$dictD_U_values_init")),
         ("B_dict_base_items_iterator", ("B_IteratorD_dict_items", "$dictD_U_items_init")),
         ("B_idict_keys", ("B_IteratorD_idict", "B_idict_keys_init")),
         ("B_idict_values", ("B_IteratorD_idict", "B_idict_values_init")),
         ("B_idict_items", ("B_IteratorD_idict", "B_idict_items_init")),
         ("B_set_iter", ("B_IteratorD_set", "B_set_iter_init")),
         ("B_iset_iter", ("B_IteratorD_iset", "B_iset_iter_init")),
         ("B_str_iter", ("B_IteratorD_str", "B_str_iter_init")),
         ("B_bytes_iter", ("B_IteratorD_bytes", "B_bytes_iter_init")),
         ("B_bytearray_iter", ("B_IteratorD_bytearray", "B_bytearray_iter_init"))]] ]

builtinIteratorSource env t e
  | Just _ <- iteratorElementType (boxedRepType t)
                                    = source e
  | otherwise                       = Nothing
  where source (Paren _ e)           = source e
        source (Box _ e)             = source e
        source (Call _ f (PosArg wit (PosArg xs PosNil)) KwdNil)
          | Var _ q <- stripTApp f,
            GName m n <- unalias env q, m == mBuiltin,
            Just spec <- lookup (nstr n) builtinIteratorCalls
                                    = Just (spec, [wit], xs)
          | isIteratorIterCall env f,
            Just (spec, wits, xs') <- source xs
                                    = Just (spec, wit:wits, xs')
        source (Call _ f (PosArg xs PosNil) KwdNil)
          -- Boxing can remove a concrete builtin iterator's receiver witness.
          -- Recognize that worker too, so normalized for-loops still use
          -- automatic iterator storage rather than falling back to the heap.
          | Var _ q <- stripTApp f,
            Just spec <- lookup q builtinCallIteratorCalls
                                    = Just (spec, [], xs)
          | Dot _ wit method <- stripTApp f,
            Just ctor <- builtinIteratorWitness env [] wit,
            Just spec <- lookup (ctor ++ "D_" ++ nstr method) builtinIteratorCalls
                                    = Just (spec, [wit], xs)
        source _                    = Nothing

-- Some builtin extensions (notably sets and immutable dictionaries) retain
-- local protocol witnesses rather than exposing a direct method call. Follow
-- only compiler-created witness bindings, casts and inherited witness fields;
-- a witness parameter or an arbitrary helper result is deliberately unknown.
builtinIteratorWitness env seen e
  | Just (GName m n) <- witnessConstructor env seen e, m == mBuiltin
                                    = Just (nstr n)
  | otherwise                       = Nothing

witnessConstructor env = witnessConstructorThrough True env

witnessConstructorThrough fields env seen (Var _ (NoQ n))
  | n `notElem` seen,
    Just e <- localBinding
                                    = witnessConstructorThrough fields env (n:seen) e
  where localBinding
          | fields                  = lookup n (iteratorWitnessesX $ envX env)
          | otherwise               = Map.lookup n (unboxedCallWitnessesX $ envX env)
witnessConstructorThrough fields env seen (Var _ (NoQ n))
  | isGlobal env n, Just mn <- thismod env
                                    = witnessConstructorThrough fields env seen (eQVar $ GName mn n)
witnessConstructorThrough fields env seen (Var _ q@(GName mn n))
  | n `notElem` seen,
    Just e <- Map.lookup q (if fields then moduleWitnessesX (envX env) else unboxedModuleWitnessesX (envX env))
                                    = witnessConstructorThrough fields env (n:seen) (qualify e)
  where -- Aliases in a module initializer refer to module globals even when
        -- a function parameter happens to shadow their original spelling.
        qualify (Var l (NoQ n))     = Var l (GName mn n)
        qualify (Paren l e)         = Paren l (qualify e)
        qualify (Box t e)           = Box t (qualify e)
        qualify (Dot l e n)         = Dot l (qualify e) n
        qualify (Call l f (PosArg e PosNil) KwdNil)
          | Var _ q <- stripTApp f, q == primCAST
                                    = Call l f (PosArg (qualify e) PosNil) KwdNil
        qualify e                  = e
witnessConstructorThrough fields env seen (Paren _ e)
                                    = witnessConstructorThrough fields env seen e
witnessConstructorThrough fields env seen (Box _ e)
                                    = witnessConstructorThrough fields env seen e
witnessConstructorThrough fields env seen (Dot _ e _)
  | fields                          = witnessConstructorThrough fields env seen e
witnessConstructorThrough fields env seen (Call _ f (PosArg e PosNil) KwdNil)
  | Var _ q <- stripTApp f, q == primCAST
                                    = witnessConstructorThrough fields env seen e
witnessConstructorThrough fields env _ (Call _ f _ KwdNil)
  | Var _ q <- stripTApp f,
    q'@GName{} <- unalias env q     = Just q'
witnessConstructorThrough _ _ _ _           = Nothing

-- Only Normalizer's private for-loop temporaries qualify. A user-visible
-- iterator may escape even when its creation and use happen in one function.
-- Declaring backing storage at function scope keeps hoisted and conditional
-- initializations alive for every use. CPS functions are excluded above: an
-- iterator saved in a continuation can outlive the current C activation.
stackIteratorLocals env             = Data.List.nubBy (\(n,_) (m,_) -> n == m) . concatMap collect
  where collect (Assign _ [PVar _ n (Just t)] e)
          | isNormalizedForIterator n,
            Just (spec, _, _) <- builtinIteratorSource env t e
                                    = [(n,spec)]
        collect (If _ bs els)        = concat [ stackIteratorLocals env b | Branch _ b <- bs ] ++ stackIteratorLocals env els
        collect (While _ _ b els)    = stackIteratorLocals env b ++ stackIteratorLocals env els
        collect _                   = []

stackIteratorStorage n             = Derived n (globalName "iterator_storage")

stackIteratorDecls env              = vcat [ text "struct" <+> text ctype <+> gen env (stackIteratorStorage n) <> semi
                                          | (n,(ctype,_)) <- stackIteratorsX (envX env) ]

genStackIterator env n t (_,init) wits src
                                    = vcat [ text "(void)" <> parens (staticWitnessValue env wit) <> semi | wit <- wits ] $+$
                                      target <+> equals <+>
                                      text init <> parens (char '&' <> gen env (stackIteratorStorage n) <> comma <+> gen env src) <> semi
  where target
          | n `HashSet.member` localDefined env = gen env n
          | otherwise               = genTypeDecl env n t <+> gen env n

rangeStorageName n                  = Derived n (globalName "range_storage")

-- A direct for-loop range cannot escape: Normalizer creates this private
-- iterator solely for the loop.  CPS functions are excluded because their
-- iterator may be stored in a continuation after the C frame returns.  Store
-- a synchronous loop's B_range object in the C frame and point the iterator
-- local at it.
genStackRange env n args            = text "struct B_range" <+> storage <> semi $+$
                                      gen env tRange <+> iter <+> equals <+> char '&' <> storage <> semi $+$
                                      text "$rangeD_U_init" <> parens (iter <> comma <+> genRawRangeArgs env args) <> semi
  where storage                     = gen env (rangeStorageName n)
        iter                        = gen env n

-- Locals defined by a conditional are sometimes declared before the
-- conditional and initialized inside it.  This is the shape produced for a
-- range loop nested in another normalized for-loop.  Keep the existing
-- iterator declaration, but point it at automatic range storage at the
-- initialization site instead of allocating a fresh range on every entry.
genStackRangeAssign env n args      = text "struct B_range" <+> storage <> semi $+$
                                      iter <+> equals <+> parens (gen env (tIterator tInt)) <> char '&' <> storage <> semi $+$
                                      text "$rangeD_U_init" <> parens (char '&' <> storage <> comma <+> genRawRangeArgs env args) <> semi
  where storage                     = gen env (rangeStorageName n)
        iter                        = gen env n

isIteratorIterCall env f
  | Var _ n <- stripTApp f          = let q = unalias env n
                                      in q == gBuiltin (name "iter") ||
                                         q == gBuiltin (Derived (Derived nIterable nIterator) iterKW)
isIteratorIterCall _ _              = False

-- Array iteration has the same public, boxed Iterator[A] type as every other
-- iterable.  Remember the concrete source only as a CodeGen fact, allowing a
-- direct array loop to use the raw next worker without changing that protocol.
arrayIterSource env t e
  | Just elemT <- iteratorElementType (boxedRepType t),
    elemT == tInt || elemT == tFloat,
    Just _ <- arrayIterExpr env elemT e
                                    = Just elemT
  | otherwise                       = Nothing

iteratorElementType (TCon _ (TC q [t]))
  | q == qnIterator                 = Just t
iteratorElementType _               = Nothing

arrayIterExpr env elemT (Call _ f (PosArg _ (PosArg xs PosNil)) KwdNil)
  | isArrayIteratorCall env f,
    boxedRepType (typeOf env xs) == tArray elemT
                                    = Just xs
arrayIterExpr env elemT (Paren _ e) = arrayIterExpr env elemT e
arrayIterExpr env elemT (Box _ e)   = arrayIterExpr env elemT e
arrayIterExpr _ _ _                 = Nothing

isArrayIteratorCall env f
  | Var _ n <- stripTApp f          = unalias env n `elem`
                                      [gBuiltin (Derived (Derived p nArray) iterKW) | p <- [nCollection,nContainer]]
isArrayIteratorCall _ _             = False

-- Return an array iterator whose raw element representation agrees with the
-- value produced by next.  The normalizer always binds a for-loop iterator,
-- while the direct-expression case also covers next(iter(xs)).
arrayNextSource env elemT e@(Var _ (NoQ n))
  | arrayIter env n == Just elemT   = Just e
arrayNextSource env elemT (Paren _ e)
                                    = arrayNextSource env elemT e
arrayNextSource env elemT (Box _ e) = arrayNextSource env elemT e
arrayNextSource env elemT e
  | Just _ <- arrayIterExpr env elemT e
                                    = Just e
arrayNextSource _ _ _               = Nothing

-- Return the physical range value underlying an iterator expression.  This
-- covers both a previously bound range iterator and next(iter(range(...))).
rangeNextSource env e@(Var _ (NoQ n))
  | rangeIter env n                 = Just e
rangeNextSource env (Paren _ e)     = rangeNextSource env e
rangeNextSource env (Box _ e)       = rangeNextSource env e
rangeNextSource env e               = rangeIterExpr env e

castedMaybeJustVar env (Call _ f (PosArg (Var _ (NoQ n)) PosNil) KwdNil)
  | isCastToJust env f              = Just n
castedMaybeJustVar env (Paren _ e)  = castedMaybeJustVar env e
castedMaybeJustVar env (Box _ e)    = castedMaybeJustVar env e
castedMaybeJustVar env (UnBox _ e)  = castedMaybeJustVar env e
castedMaybeJustVar _ _              = Nothing

isCastToJust env (TApp _ (Var _ n) [_, TCon _ (TC c _)])
                                    = unalias env n == primCAST && unalias env c == qnJust
isCastToJust env (TApp _ f _)       = isCastToJust env f
isCastToJust _ _                    = False

-- Recognize the cast-to-just followed by .val that narrowing inserts after an
-- isinstance test.  It can then read the tagged local's payload directly.
maybeJustValueExpr env (Dot _ e n)
  | n == attrVal,
    Just v <- castedMaybeJustVar env e,
    Just _ <- maybeLocal env v      = Just v
maybeJustValueExpr env (Paren _ e)  = maybeJustValueExpr env e
maybeJustValueExpr env (Box _ e)    = maybeJustValueExpr env e
maybeJustValueExpr env (UnBox _ e)  = maybeJustValueExpr env e
maybeJustValueExpr _ _              = Nothing

maybeLocalType (MaybeLocal _ PayloadWord)
                                    = text "$MaybeWord"
maybeLocalType (MaybeLocal _ (PayloadRaw t))
                                    = rawTypeForMaybe t

rawTypeForMaybe t
  | boxedRepType t == tInt          = text "$MaybeI64"
  | boxedRepType t == tFloat        = text "$MaybeF64"
  | otherwise                       = error ("unsupported raw maybe payload type: " ++ prstr t)

genMaybeTag env n                   = gen env (NoQ n) <> text ".just"

genMaybePayload env n               = gen env (NoQ n) <> text ".val"

-- Produce the payload in the representation requested by its context.
genMaybePayloadRaw env t n          = case maybeLocal env n of
                                        Just (MaybeLocal _ PayloadWord) -> genUnboxed env t payload
                                        Just (MaybeLocal _ PayloadRaw{}) -> payload
                                        Nothing -> error ("missing maybe local: " ++ prstr n)
  where payload                     = genMaybePayload env n

-- Convert only when necessary: raw range payloads are boxed on demand, while
-- the usual $WORD payload is already in its boxed representation.
genMaybePayloadBoxed env n          = case maybeLocal env n of
                                        Just (MaybeLocal _ PayloadWord) -> payload
                                        Just (MaybeLocal t PayloadRaw{}) -> genBoxed env t payload
                                        Nothing -> error ("missing maybe local: " ++ prstr n)
  where payload                     = genMaybePayload env n

-- Reconstruct a normal heap maybe[A] when the tagged local is used as a whole
-- value (for example as an argument or return value).
genMaterializedMaybe env n (MaybeLocal t _)
                                    = parens (genMaybeTag env n <+> text "?" <+> justValue <+> text ":" <+> nothingValue)
  where castMaybe d                 = parens (gen env (tMaybe t)) <> d
        justValue                   = castMaybe (newcon' env qnJust <> parens (genMaybePayloadBoxed env n))
        nothingValue                = castMaybe (newcon' env qnNothing <> parens empty)

maybeLocalVar env (Var _ (NoQ n))
  | Just ml <- maybeLocal env n     = Just (n, ml)
maybeLocalVar env (Call _ f (PosArg e PosNil) KwdNil)
  | isCastToJust env f              = maybeLocalVar env e
maybeLocalVar env (Paren _ e)       = maybeLocalVar env e
maybeLocalVar env (Box _ e)         = maybeLocalVar env e
maybeLocalVar env (UnBox _ e)       = maybeLocalVar env e
maybeLocalVar _ _                   = Nothing

-- Lower just/nothing tests on tagged locals to their boolean tag.  Returning
-- Nothing leaves unrelated isinstance expressions to the general generator.
genMaybeInstance env e c
  | Just (n, _) <- maybeLocalVar env e,
    unalias env c == qnJust         = Just (genMaybeTag env n)
  | Just (n, _) <- maybeLocalVar env e,
    unalias env c == qnNothing      = Just (char '!' <> parens (genMaybeTag env n))
genMaybeInstance _ _ _              = Nothing

-- Keep the source proof for private loop iterators even in CPS code.
-- There the iterator itself must remain on the heap.
keyLoops :: [(Name, StackIteratorSpec)] -> [Name]
keyLoops loops                      = [n | (n, spec) <- loops, spec == dictKeyIteratorSpec]

dictKeyLoop env (Var _ (NoQ n))     = n `elem` dictKeysX (envX env)
dictKeyLoop _ _                     = False

-- Ranges, numeric lists and arrays, and private integer dict key iterators
-- can fill a tagged local directly. Other iterators use the boxed-word ABI.
nextMaybeLocal env (Assign _ [PVar _ n (Just t)] e)
  | not (n `HashSet.member` localDefined env),
    Just valT <- maybeValueType t,
    Just it <- nextIterator env e   = case if valT == tInt then rangeNextSource env it else Nothing of
                                        Just range -> Just (n, range, MaybeLocal valT (PayloadRaw tInt))
                                        Nothing
                                          | valT `elem` [tInt,tFloat], isListIterator env it
                                              -> Just (n, it, MaybeLocal valT (PayloadRaw valT))
                                          | valT == tInt, dictKeyLoop env it
                                              -> Just (n, it, MaybeLocal valT (PayloadRaw tInt))
                                          | Just _ <- arrayNextSource env valT it
                                              -> Just (n, it, MaybeLocal valT (PayloadRaw valT))
                                          | otherwise
                                              -> Just (n, it, MaybeLocal valT PayloadWord)
nextMaybeLocal _ _                  = Nothing

nextIterName n                      = Derived n (globalName "next_iter")

-- Whether an expression is the private iterator of a loop over a known
-- builtin list, whose __next__ needs no dispatch
isListIterator env (Var _ (NoQ n))  = lookup n (stackIteratorsX $ envX env) == Just listIteratorSpec
isListIterator _ _                  = False

genNextBoolCallOn env it recv out
  | isListIterator env it           = text "B_IteratorD_listD_next" <>
                                      parens (parens (text (fst listIteratorSpec)) <> recv <> comma <+> char '&' <> out)
  | otherwise                       = recv <> text "->$class->__next__" <> parens (recv <> comma <+> char '&' <> out)

genRangeNextBoolCallOn recv out     = text "$rangeD_U__next_i64" <> parens (recv <> comma <+> char '&' <> out)

genArrayNextBoolCallOn env t recv out
                                    = worker <> parens (parens (text "B_IteratorD_array") <> recv <>
                                                       comma <+> char '&' <> out)
  where worker
          | boxedRepType t == tInt  = text "$arrayD_U__next_int"
          | boxedRepType t == tFloat = text "$arrayD_U__next_float"
          | otherwise               = error ("unsupported raw array iterator element type: " ++ prstr t)

-- A range-backed iterator is stored as B_range locally.  Keep that physical
-- representation for the specialized next call; ordinary expression uses
-- are cast back to their declared Iterator[int] representation below.
genRangePhysical env (Var _ (NoQ n))
  | rangeIterNeedsCast env n        = parens (gen env tRange) <> gen env (NoQ n)
  | rangeIter env n                 = gen env (NoQ n)
genRangePhysical env e              = genExp env tRange e

-- Emit production independently of any later consumer.  The receiver
-- temporary both evaluates the iterator expression once and gives the
-- bool/out call a stable C expression.
genNextMaybeLocal env n it ml@(MaybeLocal _ payloadRep)
                                    = genVolatile env n <+> maybeLocalType ml <+> gen env n <> semi $+$
                                      iterType <+> iterNameDoc <+> equals <+> iterValue <> semi $+$
                                      genMaybeTag env n <+> equals <+> call <> semi
  where iterName                    = nextIterName n
        iterNameDoc                 = gen env iterName
        rangeSource                 = case payloadRep of
                                        PayloadRaw t | boxedRepType t == tInt -> rangeNextSource env it
                                        _                                    -> Nothing
        iterType                    = case (payloadRep, rangeSource) of
                                        (PayloadWord, _) -> repType env (boxedRepType (typeOf env it))
                                        (PayloadRaw{}, Just _) -> gen env tRange
                                        (PayloadRaw{}, Nothing) -> repType env (boxedRepType (typeOf env it))
        iterValue                   = case (payloadRep, rangeSource) of
                                        (PayloadWord, _) -> gen env it
                                        (PayloadRaw{}, Just _) -> genRangePhysical env it
                                        (PayloadRaw{}, Nothing) -> gen env it
        call                        = case (payloadRep, rangeSource) of
                                        (PayloadWord, _) -> genNextBoolCallOn env it iterNameDoc (genMaybePayload env n)
                                        (PayloadRaw{}, Just _) -> genRangeNextBoolCallOn iterNameDoc (genMaybePayload env n)
                                        (PayloadRaw t, Nothing) | isListIterator env it ->
                                            text ("B_list_next_" ++ numericListName t) <>
                                            parens (text "(B_IteratorD_list)" <> iterNameDoc <> comma <+> char '&' <> genMaybePayload env n <> comma <+> listMode env it)
                                        (PayloadRaw _, Nothing) | dictKeyLoop env it ->
                                            text "B_dict_i64_next" <> parens (parens (text "B_IteratorD_dict") <> iterNameDoc <>
                                                                              comma <+> char '&' <> genMaybePayload env n)
                                        (PayloadRaw t, Nothing) -> genArrayNextBoolCallOn env t iterNameDoc (genMaybePayload env n)

-- Optional scalar storage ---------------------------------------------------

-- This is a storage representation, not a new protocol/function ABI. A boxed
-- optional still crosses generic and native boundaries as a box/NULL. Locals
-- keep tag and payload together; object fields share presence words below.
-- A ?cptr is no optional scalar: it is a raw void *, NULL for None.
optionalScalar t                   = case boxedRepType t of
                                        TOpt _ s | s `elem` B.scalarTypes -> Just s
                                        _ -> Nothing

isOptionalScalar                   = isJust . optionalScalar

optionalType s                     = text ("B_Optional" ++ upper (nstr $ noq $ tcname $ tcon s))
  where upper (c:cs)                = toUpper c : cs

optionalHelper s op                = text ("B_optional_" ++ nstr (noq $ tcname $ tcon s) ++ "_" ++ op)

-- An object's optional payloads share presence words. Each declaring class
-- owns its words; subclasses copy the inherited declarations in offset order.
-- The small header macros carry that physical layout across module boundaries,
-- including the boxes of generic fields, whatever type a subclass gives them.
-- Native-backed classes and closure captures retain their boxed field layout.
optionalFieldCandidate t
  | isOptionalScalar t                 = True
optionalFieldCandidate TVar{}       = True
optionalFieldCandidate (TOpt _ TVar{}) = True
optionalFieldCandidate _            = False

optionalFieldName env q op field    = gen env (unalias env q) <> text ("G_optional_" ++ op ++ "_") <> gen env field

optionalInitName env q             = gen env (unalias env q) <> text "G_optional_init"

-- Also returns the field list of the class (gcFieldMacros): the parent whose
-- list it starts with, if it inherits attributes, and the C names of the
-- members that it declares itself, in struct order, the presence words of the
-- optional scalars that it packs included.
optionalFieldDecls env n parents props native property
  | isClosureName n                 = (empty, [property i t <> semi | (i,t) <- props], (Nothing, [gen env i | (i,_) <- props]))
  | otherwise                       = (vcat [definitions i t | (i,t) <- candidates] $+$ initDef,
                                       [declaration i t | (i,t) <- props],
                                       (inherited, concat [own i | (i,_) <- props, isNothing (parent i)]))
  where q                           = NoQ n
        owners                      = Map.fromList [(i,c) | (i,_) <- props,
                                        Just c <- [listToMaybe [c | c <- parents, hasAttr env c i]]]
        parent i                    = Map.lookup i owners
        inherited
          | Map.null owners         = Nothing
          | otherwise               = listToMaybe parents
        own i                       = [mask p | Just p <- [position i], p `mod` 64 == 0] ++ [gen env i]
        candidates                  = filter (optionalFieldCandidate . snd) props
        payloads                    = Map.fromList [(i,s) | (i,t) <- props, Just s <- [optionalScalar t]]
        position i
          | native                  = Nothing
          | otherwise               = do (c,p) <- optionalFieldPosition env q i
                                         guard (c == q)
                                         return p
        mask p                      = text "$optional_" <> genTopName env n <> char '_' <> pretty (p `div` 64)
        bit p                       = text "UINT64_C(1)" <+> text "<<" <+> pretty (p `mod` 64)
        field op i                  = optionalFieldName env q op i
        parentField c op i          = optionalFieldName env (tcname c) op i
        macro nm args body          = text "#define" <+> nm <> args <+> body
        object                      = text "$opt_obj"
        value                       = text "$opt_value"
        objField i                  = object <> text "->" <> gen env i
        typedObject                 = genTopName env n <+> object <+> text "= ($receiver);"
        getter body                 = text "({" <+> typedObject <+> body <> semi <+> text "})"
        setter body                 = text "do { __auto_type" <+> value <+> text "= ($input);" <+>
                                      typedObject <+> body <+> text "} while (0)"
        packedDecl i p              = [text "uint64_t" <+> mask p <> semi | p `mod` 64 == 0] ++
                                      [rawType env (payloads Map.! i) <+> gen env i <> semi]
        declaration i t
          | optionalFieldCandidate t, Just _ <- parent i
                                    = field "layout" i
          | Just p <- position i    = vcat (packedDecl i p)
          | otherwise               = property i t <> semi
        definitions i t
          | Just c <- parent i      = text "#ifdef" <+> parentField c "layout" i $+$
                                      macro (field "layout" i) empty (parentField c "layout" i) $+$
                                      macro (field "get" i) (text "($receiver)") (delegate c "get" i False) $+$
                                      macro (field "box" i) (text "($receiver)") (delegate c "box" i False) $+$
                                      macro (field "set" i) (text "($receiver, $input)") (delegate c "set" i True) $+$
                                      macro (field "init" i) (text "($receiver)") (delegate c "init" i False) $+$
                                      text "#else" $+$ boxed i (inheritedDecl c i) $+$ text "#endif"
          | Just p <- position i    = macro (field "layout" i) empty (hsep $ packedDecl i p) $+$
                                      macro (field "get" i) (text "($receiver)")
                                        (getter $ optionalHelper (fromJust $ optionalScalar t) "load_packed" <> parens
                                          (char '&' <> objField i <> comma <+> char '&' <> object <> text "->" <> mask p <> comma <+> parens (bit p))) $+$
                                      macro (field "box" i) (text "($receiver)")
                                        (optionalHelper (fromJust $ optionalScalar t) "box" <> parens (field "get" i <> text "($receiver)")) $+$
                                      macro (field "set" i) (text "($receiver, $input)")
                                        (setter $ optionalHelper (fromJust $ optionalScalar t) "store_packed" <> parens
                                          (char '&' <> objField i <> comma <+> char '&' <> object <> text "->" <> mask p <> comma <+>
                                           parens (bit p) <> comma <+> value) <> semi) $+$
                                      macro (field "init" i) (text "($receiver)")
                                        (if p `mod` 64 == 0 then parens (parens (genTopName env n) <> text "($receiver)") <>
                                          text "->" <> mask p <+> text "= 0" else text "((void)0)")
          | otherwise               = boxed i (property i t <> semi)
        inheritedDecl c i           = text "__typeof__" <> parens (parens (parens (gen env (tCon c)) <> text "0") <>
                                      text "->" <> gen env i) <+> gen env i <> semi
        delegate c op i withValue   = parentField c op i <> parens
                                      (parens (gen env (tCon c)) <> text "($receiver)" <> if withValue then text ", ($input)" else empty)
        boxed i layout              = macro (field "layout" i) empty layout $+$
                                      macro (field "get" i) (text "($receiver)")
                                        (getter $ objField i) $+$
                                      macro (field "box" i) (text "($receiver)")
                                        (getter $ text "B_optional_box_field" <> parens (objField i)) $+$
                                      macro (field "set" i) (text "($receiver, $input)")
                                        (setter $ text "B_optional_store_field" <> parens
                                          (object <> comma <+> gen env i <> comma <+> value) <> semi) $+$
                                      macro (field "init" i) (text "($receiver)") (text "((void)0)")
        -- The init macro covers the attributes that the struct holds (structProps)
        inits                       = [ p | p@(i,_) <- candidates, i `elem` map fst (structProps env n) ]
        initDef
          | null inits              = empty
          | otherwise               = macro (optionalInitName env q) (text "($receiver)")
                                      (text "do {" <+> hsep [field "init" i <> text "($receiver);" | (i,_) <- inits] <+> text "} while (0)")

-- The class whose header macros own the storage of field i of class c: the
-- macros of a class delegate to the first parent that has the field, up to
-- the class that declares it (optionalFieldDecls).
optionalFieldOwner env c i          = case [ p | (_,p) <- us, hasAttr env p i ] of
                                        p : _ -> optionalFieldOwner env (tcname p) i
                                        []    -> c
  where NClass _ us _ _ _           = findQName c env

-- The declaring class of field i of class c, and the position of i among
-- the optional scalars that class packs, bit p `mod` 64 of mask word p `div`
-- 64. A class with a native layout keeps them boxed, which only its header
-- shows: it declares no mask words.
optionalFieldPosition env c i       = do p <- Data.List.elemIndex i packed
                                         return (owner, p)
  where owner                       = optionalFieldOwner env c i
        packed                      = [ j | (j,t) <- classProps env owner, isOptionalScalar t,
                                            optionalFieldOwner env owner j == owner ]

optionalMaskInit env n receiver
  | not (isClosureName n), any (optionalFieldCandidate . snd) (structProps env n)
                                    = optionalInitName env (NoQ n) <> parens receiver <> semi
  | otherwise                       = empty

optionalReceiverClass env e
  | TCon _ (TC q _) <- typeOf env e,
    not (isClosureName (noq q)),
    GName m _ <- unalias env q, m /= mPrim = Just q
  | otherwise                       = Nothing

-- A generic getter returns a box; a packed getter returns a tagged scalar.
-- The concrete use selects its converter from the getter's actual C type.
genOptionalField env op recv field = convert actual
  where actual
          | Just q <- optionalReceiverClass env recv
                                    = optionalFieldName env q op field <> parens (genReceiver env recv)
          | op == "box"             = text "B_optional_box_field" <> parens (genDot env [] recv field)
          | otherwise               = genDot env [] recv field
        convert d
          | op == "get",
            Just s <- optionalScalar (typeOf env $ Dot NoLoc recv field)
                                    = optionalHelper s "load" <> parens d
          | otherwise               = d

optionalLocal env n                = Map.member n (optionalLocalsX $ envX env)

optionalLocalScalar env n          = fromJust $ Map.lookup n (optionalLocalsX $ envX env)

optionalConstructorRow (TRow _ _ _ t _ r)
                                    = isOptionalScalar t || optionalConstructorRow r
optionalConstructorRow _           = False

optionalConstructorName env n       = newcon env n <> text "_optional"

optionalConstructorPars env r       = commaSep id
                                      [ maybe (storageType env t) optionalType (optionalScalar t) <+> gen env n
                                        | (n,t) <- zip paramNames (rowTypes r) ]

rowTypes (TRow _ _ _ t _ r)        = t : rowTypes r
rowTypes _                         = []

optionalInitializerDef b            = listToMaybe [ d | Decl _ ds <- b, d@Def{dname=i,ann=Just t,dbody=ss} <- ds,
                                                        i == initKW, t == tNone, not (hasNotImpl ss) ]

-- Non-builtin classes with concrete optional-scalar constructor arguments expose
-- a raw entry name. Native/inherited initializers bridge to their existing
-- ABI; an Acton initializer can consume the tagged arguments directly.
optionalConstructorStub env t n r b
  | inBuiltin env || isClosureName n || not (optionalConstructorRow r) = empty
  | Just _ <- optionalInitializerDef b
                                    = rawType env t <+> optionalConstructorName env n <> parens (optionalConstructorPars env r) <> semi
  | otherwise                       = text "static inline" <+> rawType env t <+> optionalConstructorName env n <>
                                      parens (optionalConstructorPars env r) <+> lbrace $+$
                                      nest 4 (text "return" <+> newcon env n <> parens (commaSep id args) <> semi) $+$ rbrace
  where args                        = [ maybe v (\s -> optionalHelper s "box" <> parens v) (optionalScalar ty)
                                        | (pn,ty) <- zip paramNames (rowTypes r), let v = gen env pn ]

optionalInitializer env n b
  | not (isClosureName n),
    Just d <- optionalInitializerDef b,
    TFun _ _ r _ _ <- sctype $ fst $ schemaOf env (eVar n),
    optionalConstructorRow r        = let env' = modX env $ \x -> x{ optionalParamsX = Map.fromList
                                                                [ (v,s) | (v,NVar t) <- envOf (pos d), Just s <- [optionalScalar t] ] }
                                     in declFunctionWithStorage env' (text "static") symbol d{dname=methodname n initKW}
    where symbol                    = genTopName env (methodname n initKW) <> text "_optional"
optionalInitializer _ _ _          = empty

-- Keep one initializer body. Its ordinary method-table entry only adapts the
-- existing boxed optional ABI to the private worker's tagged arguments.
optionalInitializerAdapter env n tc d
                                    = gen env tNone <+> genTopName env meth <+>
                                      parens (genPosPar env meth (deco d) (B.rtypeOf env tc initKW) (pos d)) <+> lbrace $+$
                                      nest 4 (text "return" <+> genTopName env meth <> text "_optional" <>
                                        parens (commaSep id $ arguments $ pos d) <> semi) $+$ rbrace
  where meth                        = methodname n initKW
        arguments PosNIL            = []
        arguments (PosPar pn (Just t) _ rest)
                                    = maybe v (\s -> optionalHelper s "from_box" <> parens v) (optionalScalar t) : arguments rest
          where v                   = gen env pn

genOptionalRaw env s (None _)      = optionalHelper s "none" <> text "()"
genOptionalRaw env s (Paren _ e)   = parens (genOptionalRaw env s e)
genOptionalRaw env s (Box t e)
  | boxedRepType t == s             = optionalHelper s "some" <> parens (genRawExprAs env s e)
genOptionalRaw env s (Var _ (NoQ n))
  | optionalLocal env n             = gen env (NoQ n)
genOptionalRaw env s e@(Dot _ recv field)
  | isOptionalScalar (typeOf env e)    = genOptionalField env "get" recv field
genOptionalRaw env s (Call _ f (PosArg e PosNil) KwdNil)
  | Var _ q <- stripTApp f, q == primCAST
                                    = genOptionalRaw env s e
genOptionalRaw env s (Cond _ yes condition no)
                                    = parens (genRawExprAs env tBool condition <+> text "?" <+>
                                              genOptionalRaw env s yes <+> text ":" <+> genOptionalRaw env s no)
genOptionalRaw env s e
  | boxedRepType (typeOf env e) == s
                                    = optionalHelper s "some" <> parens (genRawExprAs env s e)
  | otherwise                       = optionalHelper s "from_box" <> parens (gen env e)

genOptionalPayload env s e         = castRawResult s (parens (genOptionalRaw env s e) <> text ".value")

-- Narrowing inserts a cast from ?T to T. Read the stored payload at that cast,
-- without constructing a scalar box just to unbox it again.
optionalNarrowed env (Call _ f (PosArg e PosNil) KwdNil)
  | Var _ q <- stripTApp f, q == primCAST,
    Just s <- optionalScalar (typeOf env e) = Just (s,e)
optionalNarrowed env (Box _ e)  = optionalNarrowed env e
optionalNarrowed env (Paren _ e)= optionalNarrowed env e
optionalNarrowed _ _           = Nothing

-- Both identity tests and optional equality against None depend only on the
-- tag; the present-value Eq implementation is never called in this case.
optionalPresence env (Call _ f (PosArg e PosNil) KwdNil)
  | Var _ q <- stripTApp f,
    q `elem` [primISNONE,primISNONE0,primISNOTNONE,primISNOTNONE0],
    Just s <- optionalScalar (typeOf env e) = Just $ tag s (q `elem` [primISNOTNONE,primISNOTNONE0]) e
  where tag s present e             = (if present then id else (char '!' <>)) (parens (genOptionalRaw env s e) <> text ".present")
optionalPresence env (Call _ f p KwdNil)
  | Dot _ wit@Var{} op <- stripTApp f, op `elem` [eqKW,neKW],
    Just ctor <- witnessConstructor env [] wit, ctor == primEqOpt,
    [x,y] <- posargs p,
    Just e <- if missingRangeArg x then Just y else if missingRangeArg y then Just x else Nothing,
    Just s <- optionalScalar (typeOf env e) = Just $ (if op == neKW then id else (char '!' <>))
                                           (parens (genOptionalRaw env s e) <> text ".present")
optionalPresence env (Box _ e)  = optionalPresence env e
optionalPresence _ _           = Nothing

-- The scalar classes are final, so a value of scalar type s, or of ?s when
-- present, has class s. isinstance(x, T) is then true when T is s or an
-- ancestor of s (for ?s, when x is present) and false otherwise, and x is
-- not boxed for the test. Look through casts inserted by narrowing.
genScalarInstance env (Paren _ e) c = genScalarInstance env e c
genScalarInstance env (Call _ f (PosArg e PosNil) KwdNil) c
  | Var _ q <- stripTApp f, q == primCAST
                                    = genScalarInstance env e c
genScalarInstance env e c
  | Just s <- optionalScalar t      = Just $ answer s (genOptionalRaw env s e) (\d -> parens d <> text ".present")
  | t `elem` B.scalarTypes          = Just $ answer t (genRawExprAs env t e) (\d -> discard d (text "true"))
  | otherwise                       = Nothing
  where t                           = boxedRepType (typeOf env e)
        q                           = unalias env c
        answer s d yes
          | sc == q || hasAncestor' env sc q
                                    = yes d
          | otherwise               = discard d (text "false")
          where sc                  = tcname (tcon s)
        discard d r                 = parens (parens (text "void") <> parens d <> comma <+> r)

genOptionalStore env q recv field value
                                    = optionalFieldName env q "set" field <> parens (recv <> comma <+> value) <> semi

genTypeDecl env n t                 = genVolatile env n <+>
                                      maybe (storageType env t) optionalType
                                        (Map.lookup n $ optionalLocalsX (envX env) `Map.union` optionalParamsX (envX env))

genVolatile env n                   = if isVolVar n env then text "volatile" else empty

genStmt env (Decl _ ds)             = (empty, [])
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | optionalLocal env n         = ((if n `HashSet.member` localDefined env then empty else genTypeDecl env n t) <+>
                                       gen env n <+> equals <+> genOptionalRaw env (optionalLocalScalar env n) e <> semi, [])
genStmt env s
  | Just (n, it, ml) <- nextMaybeLocal env s
                                    = (genNextMaybeLocal env n it ml, [])
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | Just spec <- lookup n (stackIteratorsX $ envX env),
    Just (actual, wits, src) <- builtinIteratorSource env t e, actual == spec
                                    = (genStackIterator env n t spec wits src, [])
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | not (n `HashSet.member` localDefined env),
    ret env /= tR,
    isNormalizedForIterator n,
    Just r <- rangeIterSource env t e,
    Just args <- rawRangeArgs env r
                                    = (genStackRange env n args, [])
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | n `HashSet.member` localDefined env,
    ret env /= tR,
    isNormalizedForIterator n,
    Just r <- rangeIterSource env t e,
    Just args <- rawRangeArgs env r
                                    = (genStackRangeAssign env n args, [])
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | not (n `HashSet.member` localDefined env),
    Just r <- rangeIterSource env t e
                                    = (gen env tRange <+> gen env n <+> equals <+> genRangePhysical env r <> semi, [])
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | not (n `HashSet.member` localDefined env)
                                    = (genTypeDecl env n t <+> gen env n <+> equals <+> assignRHS env n t e <> semi, [])
genStmt env s                       = (vcat [ genTypeDecl env n t <+> gen env n <> semi | (n,NVar t) <- te ] $+$ s', vs)
  where te                          = excludeLocalDefined env (envOf s)
        env1                        = ldefine te env
        (s', vs)                    = genV env1 s

genStmt1 env s                      = fst $ genStmt env s

-- RHS of a typed single-name assignment: a witness becomes a cast of its static
-- instance pointer, everything else a normal boxed expression.
assignRHS env n t e
  | isWitness n                     = case staticWitnessName e of
                                        (Just nm,as) -> foldr (\x y -> y <> text "->" <> myPretty x) (parens (myPretty (tcname (tcon t))) <> myPretty (witName nm)) as
                                        _            -> genExp env t e
  | otherwise                       = genExp env t e

-- A failed preflight runs the original loop: moving a throwing wrapper
-- check could otherwise change the behavior of an empty or conditional loop.
genHoistedFixedArrayLoop :: GenEnv -> Expr -> Suite -> Maybe (Doc, [Name])
genHoistedFixedArrayLoop env condition body = do
    (fastBody, receiverSet) <- fixedArrayLoopPlan (functionParamsX $ envX env) body
    guard (not $ Data.Set.null receiverSet)
    let receivers = Data.Set.toList receiverSet
        storageNames = map fixedArrayStorageName receivers
        envWithStorage = ldefine [(n, NVar (tArray tFloat)) | n <- storageNames] env
        bindings = vcat [ text "B_array" <+> gen env slot <+> equals <+>
                          text "$fixedarrayD_U_try_storage" <> parens (gen env (eVar receiver)) <> semi
                        | (receiver, slot) <- zip receivers storageNames ]
        ready = hsep (punctuate (text " &&") (map (gen env) storageNames))
        (fast, fastVols) = genBranch envWithStorage "while" (Branch condition fastBody)
        (slow, slowVols) = genBranch env "while" (Branch condition body)
        paths = (text "if" <+> parens ready <+> lbrace) $+$ nest 4 fast $+$
                (rbrace <+> text "else" <+> lbrace) $+$ nest 4 slow $+$ rbrace
    return (lbrace $+$ nest 4 (bindings $+$ paths) $+$ rbrace, fastVols ++ slowVols)

fixedArrayStorageName n = Derived n (Internal BoxPass (packText "fixed_storage") 0)

-- Accept a subset of the boxed loop IR whose writes we can enumerate.
-- A receiver must be a plain parameter and cannot be assigned in the loop.
fixedArrayLoopPlan :: HashSet.HashSet Name -> Suite -> Maybe (Suite, Data.Set.Set Name)
fixedArrayLoopPlan params body = runStateT (mapM rewriteStmt body) Data.Set.empty
  where
    rewriteStmt s@Assign{} = do
        guard (all (not . inParams) (bound (patterns s)))
        e <- rewriteExpr (expr s)
        return s{expr=e}
    rewriteStmt s@MutAssign{} = rewriteUpdate s
    rewriteStmt s@AugAssign{} = rewriteUpdate s
    rewriteStmt (If l bs els) = If l <$> mapM rewriteBranch bs <*> mapM rewriteStmt els
    rewriteStmt (Expr l e) = Expr l <$> rewriteExpr e
    rewriteStmt (Return l e) = Return l <$> mapM rewriteExpr e
    rewriteStmt s@Break{} = return s
    rewriteStmt s@Continue{} = return s
    rewriteStmt s@Pass{} = return s
    rewriteStmt _ = lift Nothing

    rewriteUpdate s = do
        case stripBoxing (target s) of
            Var _ (NoQ n) | not (inParams n) -> return ()
            _ -> lift Nothing
        e <- rewriteExpr (expr s)
        return s{expr=e}

    rewriteBranch (Branch e ss) = Branch <$> rewriteExpr e <*> mapM rewriteStmt ss

    rewriteExpr (Call _ f (PosArg (Var _ (NoQ n)) (PosArg index PosNil)) KwdNil)
      | Var _ q <- stripTApp f, q == primUFixedArrayGetFloat, inParams n = do
        modify (Data.Set.insert n)
        index' <- rewriteExpr index
        return $ eCallV primUArrayGetFloat [eVar (fixedArrayStorageName n), index']
    rewriteExpr (Call l f p KwdNil) = Call l <$> rewriteExpr f <*> rewriteArgs p <*> pure KwdNil
    rewriteExpr (TApp l f ts) = TApp l <$> rewriteExpr f <*> pure ts
    rewriteExpr (BinOp l a op b) = BinOp l <$> rewriteExpr a <*> pure op <*> rewriteExpr b
    rewriteExpr (CompOp l e ops) = CompOp l <$> rewriteExpr e <*> mapM rewriteOpArg ops
    rewriteExpr (Cond l a e b) = Cond l <$> rewriteExpr a <*> rewriteExpr e <*> rewriteExpr b
    rewriteExpr (UnOp l op e) = UnOp l op <$> rewriteExpr e
    rewriteExpr (Paren l e) = Paren l <$> rewriteExpr e
    rewriteExpr (Box t e) = Box t <$> rewriteExpr e
    rewriteExpr (UnBox t e) = UnBox t <$> rewriteExpr e
    rewriteExpr (Dot l e n) = Dot l <$> rewriteExpr e <*> pure n
    rewriteExpr (IsInstance l e q) = IsInstance l <$> rewriteExpr e <*> pure q
    rewriteExpr e@Var{} = return e
    rewriteExpr e@Int{} = return e
    rewriteExpr e@Float{} = return e
    rewriteExpr e@Bool{} = return e
    rewriteExpr e@None{} = return e
    rewriteExpr _ = lift Nothing

    rewriteOpArg (OpArg op e) = OpArg op <$> rewriteExpr e
    rewriteArgs PosNil = return PosNil
    rewriteArgs (PosArg e p) = PosArg <$> rewriteExpr e <*> rewriteArgs p
    rewriteArgs _ = lift Nothing

    inParams n = n `HashSet.member` params

instance Gen Stmt where
    genV env s | isNotImpl s        = (text "//" <+> text "NotImplemented", [])
    genV env (Expr _ Strings{})     = (semi, [])
    genV env (Expr _ e)
      | isRAISE e                   = (genExp' env e <> semi $+$ text "__builtin_unreachable();" , [])
    genV env (Expr _ e)             = (genExp' env e <> semi, [])
    genV env (Assign _ [p] e)
        | PVar _ n _ <- p, optionalLocal env n
                                    = (gen env n <+> equals <+> genOptionalRaw env (optionalLocalScalar env n) e <> semi, [])
        | isUnboxedRep t            = (gen env p <+> equals <+> gen env e <> semi, [])
        | otherwise                 = (gen env p <+> equals <+> genExp env t e <> semi, [])

      where t                       = typeOf env p
    genV env (AugAssign _ tg op e)
      | boxedRepType t == tU1,
        Just d <- genU1RawAugOp env op tg e
                                    = (genTarget env tg <+> equals <+> d <> semi, [])
      -- The same C helpers as the BinOp case: ** has no C operator, // and % check for zero.
      | Just f <- augHelper op      = (genTarget env tg <+> equals <+> text (tstr ++ '_' : f) <> parens (genTarget env tg <> comma <+> genRawExpr env e) <> semi, [])
      | otherwise                   = (genTarget env tg <+> augPretty op <+> genExp env t e <> semi, [])
      where t                       = targetType env tg
            tstr                    = nstr (noq (tcname (tcon (boxedRepType t))))
            augHelper PowA          = Just "pow"
            augHelper ModA          = Just "MOD"
            augHelper EuDivA        = Just "FLOORDIV"
            augHelper _             = Nothing
    genV env (MutAssign _ tg e)
      | Var _ (NoQ n) <- tg, optionalLocal env n
                                    = (gen env n <+> equals <+> genOptionalRaw env (optionalLocalScalar env n) e <> semi, [])
      | Dot _ r a <- tg, Just s <- optionalScalar t
                                    = (case optionalReceiverClass env r of
                                         Just q -> genOptionalStore env q (genReceiver env r) a (genOptionalRaw env s e)
                                         -- Primitive cells and closure captures retain
                                         -- boxed slots. Keep an existing box intact.
                                         Nothing -> genStoreAttr env (genAttrReceiver env r a) a rhs, [])
      | Dot _ r a <- tg,
        needsWriteBarrier env r t e = (genStoreAttr env (genAttrReceiver env r a) a rhs, [])
      | otherwise                   = (genTarget env tg <+> equals <+> rhs <> semi, [])
      where t                       = targetType env tg
            -- Lifted witness initializers store super-witnesses in fields.
            -- Apply the same static substitution as for a local witness.
            rhs                     = case tg of
                                        Dot _ _ n -> assignRHS env n t e
                                        Var _ (NoQ n) -> assignRHS env n t e
                                        _ -> genExp env t e
    genV env (Pass _)               = (empty, [])
    genV env (Return _ Nothing)     = (text "return" <+> gen env eNone <> semi, [])
    genV env (Return _ (Just e))
      | Just valT <- maybeOut env   = (genMaybeOutReturn env valT e, [])
    genV env (Return _ (Just e))    = (text "return" <+> genExp env (ret env) e <> semi, [])
    genV env (Break _)              = (text "break" <> semi, [])
    genV env (Continue _)           = (text "continue" <> semi, [])
    genV _ (If _ (Branch (Bool _ True) [Pass _] : _) _)
                                    = (empty, [])
    genV env (If  _ [b@(Branch e ss)] fin)
      | isPUSH (stripBoxing e)      = (genTryFrame (b' $+$ fin'), v1 ++ v2 ++ volatiles)
      where (b',v1)                 = genBranch env "if" b
            (fin',v2)               = genElse env fin
            volatiles               = filterDefined env (bound ss)
    genV env (If _ (b:bs) b2)       = (b' $+$ vcat bs' $+$ b2', v1 ++ concat v2 ++ v3)
       where (b',v1)                = genBranch env "if" b
             (bs',v2)               = unzip (map (genBranch env "else if") bs)
             (b2',v3)               = genElse env b2
    genV env (While _ e b [])
      | Bool _ True <- stripBoxing e,
        Just hoisted <- genHoistedFixedArrayLoop env e b
                                    = hoisted
      | otherwise                   = genBranch env "while" (Branch e b)
    genV env _                      = (empty, [])

genBranch env kw (Branch e b)       = ((text kw <+> parens(genBool env (B.unbox t e)) <+> char '{') $+$ nest 4 b' $+$ char '}', vs)
   where (b',vs)                    = genSuite env b
         t | containsGeneratedMethodCall env e = tBool
           | otherwise              = typeOf env e

-- A try that CPS left as a plain $PUSH keeps its exception frame in a C local,
-- declared in a block around the try. Every way out of the try pops the frame,
-- with $DROP or $POP, before it leaves the block.
genTryFrame d                       = lbrace $+$ nest 4 (text "struct JumpBuf" <+> tryFrameName <> semi $+$ d) $+$ rbrace

genElse env []                      = (empty, [])
genElse env b                       = ((text "else" <+> char '{') $+$ nest 4 b' $+$ char '}', vs)
   where (b',vs)                    = genSuite env b

instance Gen PosPar where
    gen env (PosPar n (Just t) _ PosNIL)
                                    = genTypeDecl env n t <+> gen env n
    gen env (PosPar n (Just t) _ p) = genTypeDecl env n t <+> gen env n <> comma <+> gen env p
    gen env PosNIL                  = empty

instance Gen PosArg where
    gen env (PosArg e PosNil)       = gen env e
    gen env (PosArg e p)            = gen env e <> comma <+> gen env p
    gen env PosNil                  = empty


formatLit (Strings l ss)            = Strings l [format $ concat ss]
  where format []                   = []
        format ('%':s)              = '%' : flags s
        format (c:s)                = c : format s
        flags (f:s)
          | f `elem` "#0- +"        = f : flags s
        flags s                     = width s
        width ('*':s)               = '*' : dot s
        width (n:s)
          | n `elem` "123456789"    = let (n',s') = span (`elem` "0123456789") s in n : n' ++ dot s'
        width s                     = dot s
        dot ('.':s)                 = '.' : prec s
        dot s                       = len s
        prec ('*':s)                = '*' : len s
        prec (n:s)
          | n `elem` "0123456789"   = let (n',s') = span (`elem` "0123456789") s in n : n' ++ len s'
        prec s                      = len s
        len (l:s)
          | l `elem` "hlL"          = 'l' : conv s
        len s                       = conv0 s
        conv0 (t:s)
          | t `elem` "diouxXc"      = 'l' : conv (t:s)
        conv0 s                     = conv s
        conv (t:s)                  = t : format s

castLit env (Strings l ss) p        = format (concat ss) p
  where format [] p                 = empty
        format ('%':s) p            = flags s p
        format (c:s) p              = format s p
        flags (f:s) p
          | f `elem` "#0- +"        = flags s p
        flags s p                   = width s p
        width ('*':s) (PosArg e p)  = comma <+> parens (text "int") <> expr <> dot s p
          where expr                = text "fromB_int" <> parens (gen env e)
        width (n:s) p
          | n `elem` "123456789"    = let (n',s') = span (`elem` "0123456789") s in dot s' p
        width s p                   = dot s p
        dot ('.':s) p               = prec s p
        dot s p                     = len s p
        prec ('*':s) (PosArg e p)   = comma <+> parens (text "int") <> expr <> len s p
          where expr                = text "fromB_int" <> parens (gen env e)  --parens (parens (gen env tInt) <> gen env e) <> text "->val"
        prec (n:s) p
          | n `elem` "0123456789"   = let (n',s') = span (`elem` "0123456789") s in len s' p
        prec s p                    = len s p
        len (l:s) p
          | l `elem` "hlL"          = conv s p
        len s p                     = conv s p
        conv (t:s) (PosArg e p)
          | t `elem` "diouxXc"      = comma <+> expr <> format s p
          where expr                = text "fromB_int" <> parens (gen env e) --parens (parens (gen env tInt) <> gen env e) <> text "->val"
        conv (t:s) (PosArg e p)
          | t `elem` "eEfFgG"       = comma <+> expr <> format s p
          where expr                = parens (parens (gen env tFloat) <> gen env e) <> text "->val"
        conv (t:s) (PosArg e p)
          | t `elem` "rsa"          = comma <+> expr <> format s p
          where expr                = parens (parens (gen env tStr) <> gen env e)
        conv ('%':s) p              = format s p

-- Helpers for choosing the C representation at call boundaries.
--
-- Boxing decides where Acton values are represented raw in the IR, but CodeGen
-- still has to match the C ABI of the callee.  The predicates below describe
-- the representation generated by an expression, not just its Acton type.

-- Render normal call arguments against the formal positional row.  Only
-- parameters whose formal type is TUnboxed are forced to raw C values.
genCallPosArgs env (TRow _ _ _ t _ r) (PosArg e PosNil)
                                    = genCallArg env t e
genCallPosArgs env (TRow _ _ _ t _ r) (PosArg e p)
                                    = genCallArg env t e <> comma <+> genCallPosArgs env r p
genCallPosArgs env _ p              = gen env p

-- Render constructor arguments.  Constructor C signatures use raw values for
-- unboxable Acton types even when the source-level parameter type is boxed.
genUCallPosArgs env (TRow _ _ _ t _ r) (PosArg e PosNil)
                                    = genUCallArg env t e
genUCallPosArgs env (TRow _ _ _ t _ r) (PosArg e p)
                                    = genUCallArg env t e <> comma <+> genUCallPosArgs env r p
genUCallPosArgs env _ p             = gen env p

-- Render one normal call argument.  A TUnboxed formal parameter must receive a
-- raw C value; if the actual expression is not already raw, emit an UnBox.
genCallArg env TUnboxed{} e@UnBox{} = gen env e
genCallArg env (TUnboxed _ t) (Box _ e)
  | boxedExpr env e                 = gen env (UnBox t e)
  | otherwise                       = gen env e
genCallArg env (TUnboxed _ t) e
  | rawExpr env e                   = gen env e
  | otherwise                       = gen env (B.unbox t e)
genCallArg env t e                  = genExp env t e

-- Render one constructor argument in the representation used by generated
-- constructors: raw for unboxable values, normal boxed generation otherwise.
genUCallArg env t e
  | B.isUnboxable t'                = genRawExpr env e
  | otherwise                       = genExp env t e
  where t'                          = boxedRepType t

-- Generate an expression as raw C when its boxed representation is unboxable.
-- Already-raw expressions are left alone; boxed values are unboxed here.
genRawExpr env e
  | Just n <- maybeJustValueExpr env e
                                    = genMaybePayloadRaw env (typeOf env e) n
  | rawExpr env e                   = gen env e
  | B.isUnboxable t                 = gen env (B.unbox t e)
  | otherwise                       = gen env e
  where t                           = boxedRepType (typeOf env e)

-- Generate a raw C expression for a known target representation.  This is
-- needed when the expression's own source type is boxed or optional, but the
-- surrounding context has established that the C value must be raw.
genRawExprAs env t e
  | Just (s,source) <- optionalNarrowed env e,
    boxedRepType t == s            = genOptionalPayload env s source
  | Just n <- maybeJustValueExpr env e
                                    = genMaybePayloadRaw env t n
  | rawExpr env e                   = gen env e
genRawExprAs env t (Box _ e)
  | boxedExpr env e                 = gen env (B.unbox t' e)
  | otherwise                       = genRawExprAs env t' e
  where t'                          = boxedRepType t
genRawExprAs env t e                = gen env (B.unbox t' e)
  where t'                          = boxedRepType t

-- True when gen will already produce the raw C representation for this
-- expression.  Unboxable arithmetic is raw even when its operands are boxed,
-- since the arithmetic generator unboxes its operands internally.
rawExpr env UnBox{}                 = True
rawExpr env (Var _ n)               = unboxedVar env n
rawExpr env (Dot _ e n)             = unboxedField env e n
rawExpr env (Paren _ e)             = rawExpr env e
rawExpr env c@(Call _ f _ KwdNil)
  | rawClassConstructor env c f     = True
  | callableReturnsRaw env f        = True
rawExpr env (Call _ (Var _ n) _ KwdNil)
  | n == primUNext                  = True
rawExpr env e@(BinOp _ e1 op e2)
  | op `elem` [And, Or]             = boxedRepType (typeOf env e) == tBool
rawExpr env e@(BinOp _ e1 op e2)
  | op `notElem` [And, Or]          = B.isUnboxable (boxedRepType (typeOf env e)) ||
                                      rawExpr env e1 && rawExpr env e2
rawExpr env CompOp{}                = True
rawExpr env e@(UnOp _ Not _)        = boxedRepType (typeOf env e) == tBool
rawExpr env e@(UnOp _ op e1)
  | op /= Not                       = B.isUnboxable (boxedRepType (typeOf env e)) ||
                                      rawExpr env e1
rawExpr env (Cond _ e1 _ e2)        = rawExpr env e1 && rawExpr env e2
rawExpr env _                       = False

-- True when gen is known to produce a boxed Acton value.  This is used to
-- avoid double boxing and to decide whether an explicit UnBox is meaningful.
boxedExpr env (Var _ n)             = not $ unboxedVar env n
boxedExpr env (Dot _ e n)           = not $ unboxedField env e n
boxedExpr env DotI{}                = True
boxedExpr env (Paren _ e)           = boxedExpr env e
boxedExpr env Box{}                 = True
boxedExpr env (Call _ (TApp _ (Var _ n) _) _ KwdNil)
  | n == primCAST                   = True
  | n `elem` [primUGetItem, primUIListGetItem]
                                    = True
boxedExpr env (Call _ (Var _ n) _ KwdNil)
  | n == primUNext                  = False
  | n `elem` [primUGetItem, primUIListGetItem]
                                    = True
boxedExpr env c@(Call _ f _ KwdNil)
  | rawClassConstructor env c f     = False
boxedExpr env (Call _ f _ KwdNil)   = callReturnsBoxed env f
boxedExpr env _                     = False

-- Some builtin class constructors, such as int/u64/i16, are written as class
-- calls in Acton but return the raw C value for their unboxable result type.
rawClassConstructor env c f         = callIsClass env f && t /= tFixed8 && B.isUnboxable t
  where t                            = boxedRepType (typeOf env c)

-- Class calls normally return boxed objects.  Non-class calls are classified by
-- their callable return type.
callReturnsBoxed env f@(TApp _ f0 _)
  | generatedMethodCallable env f   = False
callReturnsBoxed env f@(TApp _ f0 _)
  | Just _ <- directMethodCallableType env f
                                    = callableReturnsBoxed env f
callReturnsBoxed env f@(TApp _ f0 _)
  | callIsClass env f0              = True
  | otherwise                       = callableReturnsBoxed env f
callReturnsBoxed env f@(Var _ n)
  | generatedMethodCallable env f   = False
callReturnsBoxed env f@(Var _ n)
  | Just _ <- generatedMethodType env n []
                                    = callableReturnsBoxed env f
callReturnsBoxed env f@(Var _ n)
  | NClass{} <- findQName n env     = True
  | otherwise                       = callableReturnsBoxed env f
callReturnsBoxed env f              = callableReturnsBoxed env f

-- Identify class constructor calls, ignoring type application wrappers.
callIsClass env f@(TApp _ _ _)
  | generatedMethodCallable env f   = False
callIsClass env f@(TApp _ _ _)
  | Just _ <- directMethodCallableType env f
                                    = False
callIsClass env (TApp _ f _)        = callIsClass env f
callIsClass env (Var _ n)
  | generatedMethodCallable env (Var NoLoc n)
                                    = False
callIsClass env (Var _ n)
  | Just _ <- generatedMethodType env n []
                                    = False
callIsClass env (Var _ n)           = case findQName n env of
                                        NClass{} -> True
                                        _        -> False
callIsClass env _                   = False

-- A normal callable returning an unboxable Acton type returns the boxed object
-- unless its type has already been changed to TUnboxed.
callableReturnsBoxed env f
  | generatedMethodCallable env f   = False
callableReturnsBoxed env f
  | Just rt <- directMethodCallableType env f
                                    = callableTypeReturnsBoxed rt
  | otherwise                       = callableTypeReturnsBoxed (B.rtypeOfFun env f)

callableTypeReturnsBoxed rt         = case rt of
                                        TFun _ _ _ _ t -> B.isUnboxable t
                                        _              -> False

-- A callable whose return type is explicitly TUnboxed returns raw C.
callableReturnsRaw env f
  | Just rt <- directMethodCallableType env f
                                    = callableTypeReturnsRaw rt
  | otherwise                       = callableTypeReturnsRaw (B.rtypeOfFun env f)

callableTypeReturnsRaw rt           = case rt of
                                        TFun _ _ _ _ TUnboxed{} -> True
                                        _                       -> False

generatedMethodName (GName m (Derived c n))
  | m == mBuiltin                  = Just (GName m c, n)
generatedMethodName (QName m (Derived c n))
  | m == mBuiltin                  = Just (GName m c, n)
generatedMethodName _              = Nothing

generatedMethodQName qn@(GName _ (Derived _ _))
                                    = qn
generatedMethodQName (QName m n@(Derived _ _))
                                    = GName m n
generatedMethodQName qn             = qn

generatedMethodCallable env (TApp _ (Var _ n) ts)
                                    = maybe False (const True) (generatedMethodType env n ts)
generatedMethodCallable env (TApp _ f _)
                                    = generatedMethodCallable env f
generatedMethodCallable env (Var _ n)
                                    = maybe False (const True) (generatedMethodType env n [])
generatedMethodCallable _ _         = False

directMethodCallableType env (TApp _ (Var _ n) ts)
                                    = generatedMethodType env n ts
directMethodCallableType env (TApp _ f _)
                                    = directMethodCallableType env f
directMethodCallableType env (Var _ n)
                                    = generatedMethodType env n []
directMethodCallableType _ _        = Nothing

generatedMethodType env qn ts       = do (tc, n) <- generatedMethodClass env qn ts
                                         return (B.rtypeOf env tc n)

generatedMethodClass env qn ts      = do (c, n) <- generatedMethodName qn
                                         generatedClass env c n ts

generatedClass env qn n ts
  | isClass env qn,
    hasAttr env tc n                = Just (tc, n)
  | otherwise                       = Nothing
  where tc                          = TC qn ts

directMethodCallResult env (Call _ f _ KwdNil)
                                    = case directMethodCallableType env f of
                                        Just (TFun _ fx _ _ t) -> Just (exposeMsg fx t)
                                        _                     -> Nothing
directMethodCallResult _ _          = Nothing

isGeneratedMethodCall env (Call _ f _ KwdNil)
                                    = generatedMethodCallable env f
isGeneratedMethodCall _ _           = False

containsGeneratedMethodCall env (Call _ f p k)
  | generatedMethodCallable env f   = True
  | otherwise                       = containsGeneratedMethodCallPos env p || containsGeneratedMethodCallKwd env k
containsGeneratedMethodCall env (Let _ _ e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (TApp _ e _)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (Async _ e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (Await _ e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (Index _ e i)
                                    = containsGeneratedMethodCall env e || containsGeneratedMethodCall env i
containsGeneratedMethodCall env (Slice _ e (Sliz _ mb1 mb2 mb3))
                                    = containsGeneratedMethodCall env e || any (containsGeneratedMethodCall env) [ x | Just x <- [mb1, mb2, mb3] ]
containsGeneratedMethodCall env (Cond _ e1 e e2)
                                    = any (containsGeneratedMethodCall env) [e1, e, e2]
containsGeneratedMethodCall env (IsInstance _ e _)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (BinOp _ e1 _ e2)
                                    = containsGeneratedMethodCall env e1 || containsGeneratedMethodCall env e2
containsGeneratedMethodCall env (CompOp _ e ops)
                                    = containsGeneratedMethodCall env e || any (containsGeneratedMethodCallOpArg env) ops
containsGeneratedMethodCall env (UnOp _ _ e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (Dot _ e _)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (Rest _ e _)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (DotI _ e _)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (RestI _ e _)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (Opt _ e _)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (OptChain _ e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (Lambda _ _ _ e _)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (Yield _ (Just e))
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (YieldFrom _ e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (Tuple _ p k)
                                    = containsGeneratedMethodCallPos env p || containsGeneratedMethodCallKwd env k
containsGeneratedMethodCall env (List _ es)
                                    = any (containsGeneratedMethodCallElem env) es
containsGeneratedMethodCall env (ListComp _ e c)
                                    = containsGeneratedMethodCallElem env e || containsGeneratedMethodCallComp env c
containsGeneratedMethodCall env (Dict _ as)
                                    = any (containsGeneratedMethodCallAssoc env) as
containsGeneratedMethodCall env (DictComp _ a c)
                                    = containsGeneratedMethodCallAssoc env a || containsGeneratedMethodCallComp env c
containsGeneratedMethodCall env (Set _ es)
                                    = any (containsGeneratedMethodCallElem env) es
containsGeneratedMethodCall env (SetComp _ e c)
                                    = containsGeneratedMethodCallElem env e || containsGeneratedMethodCallComp env c
containsGeneratedMethodCall env (Paren _ e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (Box _ e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall env (UnBox _ e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCall _ _     = False

containsGeneratedMethodCallPos env (PosArg e p)
                                    = containsGeneratedMethodCall env e || containsGeneratedMethodCallPos env p
containsGeneratedMethodCallPos env (PosStar e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCallPos _ PosNil
                                    = False

containsGeneratedMethodCallKwd env (KwdArg _ e k)
                                    = containsGeneratedMethodCall env e || containsGeneratedMethodCallKwd env k
containsGeneratedMethodCallKwd env (KwdStar e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCallKwd _ KwdNil
                                    = False

containsGeneratedMethodCallElem env (Elem e)
                                    = containsGeneratedMethodCall env e
containsGeneratedMethodCallElem env (Star e)
                                    = containsGeneratedMethodCall env e

containsGeneratedMethodCallAssoc env (Assoc k v)
                                    = containsGeneratedMethodCall env k || containsGeneratedMethodCall env v
containsGeneratedMethodCallAssoc env (StarStar e)
                                    = containsGeneratedMethodCall env e

containsGeneratedMethodCallOpArg env (OpArg _ e)
                                    = containsGeneratedMethodCall env e

containsGeneratedMethodCallComp env (CompFor _ _ e c)
                                    = containsGeneratedMethodCall env e || containsGeneratedMethodCallComp env c
containsGeneratedMethodCallComp env (CompIf _ e c)
                                    = containsGeneratedMethodCall env e || containsGeneratedMethodCallComp env c
containsGeneratedMethodCallComp _ NoComp
                                    = False

genGeneratedMethodCall env n ts (PosArg w p)
  | Just (tc, _) <- generatedMethodClass env n ts
                                    = gen env (generatedMethodQName n) <> parens (witness <> comma' (genCallPosArgs env row p))
  where witness                     = parens (gen env (tCon tc')) <> staticWitnessValue env w
        Just (tc', _)               = generatedMethodClass env n ts
        Just (TFun _ _ row _ _)     = generatedMethodType env n ts
genGeneratedMethodCall env n _ p    = gen env (generatedMethodQName n) <> parens (gen env p)

staticWitnessValue env e            = case staticWitnessName e of
                                        (Just obj, path) -> foldr field (staticwitness env (unalias env obj)) path
                                        _                -> gen env e
  where field n d                   = d <> text "->" <> gen env n

-- Compute the C-facing callable type used for argument rendering.  Public
-- polymorphic callables are matched against a wildcard instantiation so
-- polymorphic positions keep their boxed ABI; internal/generated functions and
-- selected C primitives use the fully instantiated type directly.
genCallableType env ts e@(Var _ n)
  | Just rt <- generatedMethodType env n ts
                                    = rt
genCallableType env ts e@(Var _ n)
  | boxedCPrim n                    = typeInstOf env ts e
  | isInternalQName n               = B.matchTypes t t
  | otherwise                       = B.matchTypes t t0
  where t                           = typeInstOf env ts e
        t0                          = typeInstOf env (map (const tWild) ts) e
genCallableType env ts e            = typeInstOf env ts e

boxedCPrim n                        = n `elem` [primAFTER, primAFTERc, primAFTERf, primAFTER_NOW, primAFTER_NOWc, primAFTER_NOWf]

isInternalQName (NoQ n)             = isInternal n
isInternalQName (GName _ n)         = isInternal n
isInternalQName (QName _ n)         = isInternal n

genCall env [] (TApp _ e ts) p      = genCall env ts e p
genCall env [_,t] (Var _ n) (PosArg e PosNil)
  | n == primCAST                   = parens (parens (gen env t) <> gen env e)
genCall env [row] (Var _ n) (PosArg s@Strings{} (PosArg tup PosNil))
  | n == primFORMAT                 = gen env primFORMATLen <> parens (cLiteral fmt <> comma <+> pretty (length fmt) <> castLit env s (flatten tup))
  where fmt                         = literalTokenBytes (sval (formatLit s))
        -- unbox (TNil _ _) p          = empty
        -- unbox (TRow _  _ _ t r) (PosArg e p)
        --  | t == tStr               = comma <+> expr <> text "->str" <> unbox r p
        --  | otherwise               = comma <+> expr <> text "->val" <> unbox r p
        --  where expr                = parens (parens (gen env t) <> gen env e)
        flatten (Tuple _ p KwdNil)  = p
        flatten e                   = foldr PosArg PosNil $ map (DotI l0 e) [0..]
genCall env [t] (Var _ n) PosNil
  | n == primNEWACTOR               = gen env n <> parens (gen env t)
genCall env ts (Var _ n) (PosArg e (PosArg ix PosNil))
  | n == primUGetItem               = gen env n <> parens (gen env e <> comma <+> genRawExprAs env tInt ix)
genCall env [] (Var _ n) PosNil
  | n `elem` [primPUSH,primPUSHF]   = gen env n <> parens (char '&' <> tryFrameName)
-- Only install GCfinalizer if one is defined, i.e. we don't have the default
-- B_ActorD___cleanup__
-- TODO: would be even better to determine this in the compiler and not emit
-- this line rather than inspect the method table at run time
genCall env [TCon _ tc] (Var _ n) p
  | n == primInstallFinalizer       = text "if" <+> parens (text "(void*)" <> gen env p <> text "->" <> gen env classKW <> text "->" <> gen env cleanupKW <+> text "!= (void*)B_ActorD___cleanup__") <+> gen env n <> parens (gen env p <> comma <+> genTopName env (methodname (noq $ tcname tc) attr_finalizer))
genCall env ts (Var _ n) p
  | Just _ <- generatedMethodClass env n ts
                                    = genGeneratedMethodCall env n ts p
genCall env ts e@(Var _ n) p
  | NClass{} <- info                = genNew env n p
  | NDef{} <- info                  = (instCast env ts e $ gen env e) <> parens (genCallPosArgs env r p)
  where info                        = findQName n env
        TFun _ _ r _ _              = genCallableType env ts e
genCall env ts (Async _ e) p        = genCall env ts e p
genCall env ts e0@(Dot _ e n) p     = genDotCall env ts (snd $ schemaOf env e0) e n p
genCall env ts e p                  = gen env e <> parens (gen env p)

instCast env [] e                   = id
instCast env ts e@(Var _ x)
  | GName m _ <- x, m == mPrim      = id
instCast env ts e                   = parens . (parens (gen env t) <>)
  where t                           = B.matchTypes (typeInstOf env ts e) (typeInstOf env (map (\_ -> tWild) ts) e)  -- to cast to the general type

targetType env tg@Dot{}             = B.targetType env tg
targetType env e                    = typeOf env e                  -- Must be a Var with a monomorphic type since it is assignable

isUnboxedRep :: Type -> Bool
isUnboxedRep TUnboxed{}             = True
isUnboxedRep t                      = B.isUnboxable t

boxedRepType :: Type -> Type
boxedRepType (TUnboxed _ t)         = t
boxedRepType t                      = t

unboxedField :: GenEnv -> Expr -> Name -> Bool
unboxedField env e n                = isJust (B.unboxedFieldType env e n)

unboxedVar :: GenEnv -> QName -> Bool
unboxedVar env n
  | Just _ <- generatedMethodType env n []
                                    = False
unboxedVar env n                    = case findQName n env of
                                        NVar t  -> isRawVar t
                                        NSVar t -> isRawVar t
                                        _       -> False
  where isRawVar TUnboxed{}         = True
        isRawVar t                  = isGlobalVar n && B.isUnboxable t
        isGlobalVar (NoQ n)         = isGlobal env n || isAlias n env
        isGlobalVar GName{}         = True
        isGlobalVar QName{}         = True

dotCast env ent ts (Var _ x) n
  | GName m _ <- x, m == mPrim      = id
dotCast env ent ts e n
  | gen_t == gen env t1,
    not (needsPrimCallableCast t0 n) = id
  | otherwise                       = parens . (parens gen_t <>)
  where t0                          = typeOf env e
        (argsubst, c0, rtc)         = case t0 of
                                         TCon _ tc -> let (s,c) = splitTC env tc in (s, c, tc)
                                         TVar _ tv -> let tc = findTVBound env tv
                                                          (s,c) = splitTC env tc
                                                      in (s, c, tc)
                                         TTuple{}  -> ([], cValue, cValue)
        (sc, dec)                   = findAttr' env c0 n
        t                           = vsubst fullsubst $ if ent then addSelf t1 dec else t1
        t1                          = exposeMsg' (sctype sc)
        fullsubst                   = (tvSelf,t0) : (qbound (scbind sc) `zip` ts) ++ argsubst
        -- rtypeOf has already matched the selected method against the oldest
        -- slot declaration, so its TUnboxed annotations describe the actual C
        -- ABI.  Substitute method type arguments into that representation
        -- type without recomputing the match: recomputation can misalign
        -- witness and defaulted rows in a generic method (list.index was the
        -- concrete failure) and unbox the neighbouring generic argument.
        gen_t                       = gen env $ vsubst (qbound (scbind sc) `zip` ts) $
                                                 if ent then addSelf rt dec else rt
        rt                          = exposeMsg' (B.rtypeOf env rtc n)

needsPrimCallableCast (TCon _ (TC q _)) n
  | q == primCont                   = n == attr_call_
  | q == primProc                   = n == attr_call_
  | q == primAction                 = n == attr_asyn_
  | q == primMut                    = n `elem` [attr_call_, attr_eval_]
  | q == primPure                   = n `elem` [attr_call_, attr_eval_]
needsPrimCallableCast _ _           = False
                                        
-- Select the implementation's ABI before instantiating its class variables:
-- Parent[int].__init__ still receives boxed values in its generic positions.
classCallableType env ts x q n      = vsubst fullsubst $ addSelf (B.rtypeOf env tc n) dec
  where (ts0,ts1)                   = splitAt (length q) ts
        tc                          = TC x (map tVar $ qbound q)
        (sc, dec)                   = findAttr' env tc n
        fullsubst                   = (tvSelf,tCon $ TC x ts0) : (qbound q `zip` ts0) ++ (qbound (scbind sc) `zip` ts1)

classCast env ts x q n              = parens . (parens (gen env (classCallableType env ts x q n)) <>)

genNew env n p
  | Just spec <- sharedClosureSpec env n = parens (parens (gen env $ unalias env n) <>
                                      (sharedPayload spec <> text "_new") <> parens
                                        (char '&' <> closureDescriptor env n <> comma' (gen env p)))
  | not (isClosureName (noq n)), not nativeBuiltin, optionalConstructorRow r
                                    = newcon' env n <> text "_optional" <> parens (rawOptionalArgs r p)
  | otherwise                       = newcon' env n <> parens (genUCallPosArgs env r p)
  where TFun _ _ r _ _              = sctype $ fst $ schemaOf env (Var NoLoc n)
        -- Builtin constructors keep their native boxed optional ABI. In
        -- particular, do not unbox an existing bound only to box it again in
        -- an adapter (escaping slice descriptors must retain those boxes).
        nativeBuiltin               = case unalias env n of GName m _ -> m == mBuiltin; _ -> False
        rawOptionalArgs (TRow _ _ _ t _ rest) (PosArg e args)
                                    = (maybe (genUCallArg env t e) (\s -> genOptionalRaw env s e) (optionalScalar t)) <>
                                      comma' (rawOptionalArgs rest args)
        rawOptionalArgs _ _         = empty

-- Builtin fixed-width numeric constructors can consume their argument in its
-- raw representation.  This avoids boxing followed by atom inspection; an
-- integer narrowing conversion still goes through a raw checked helper.
genRawNumericConstructor env dst (PosArg e PosNil)
  | Just (src, e') <- rawNumericSource env e,
    dst == tFloat,
    src == tFloat || src `elem` fixedIntegralTypes
                                    = Just $ genRawNumericCast env src tFloat e'
genRawNumericConstructor env dst (PosArg e (PosArg none PosNil))
  | missingRangeArg none,
    Just (src, e') <- rawNumericSource env e,
    dst `elem` fixedIntegralTypes,
    src `elem` fixedIntegralTypes   = Just $ genRawNumericCast env src dst e'
genRawNumericConstructor _ _ _      = Nothing

-- Upcasting a concrete constructor argument to atom is represented by the
-- internal $CAST primitive.  Recover its static source type so the conversion
-- can bypass both the pointer cast and the Box inserted for the atom ABI.
rawNumericSource env (Call _ (TApp _ (Var _ n) [src, dst]) (PosArg e PosNil) KwdNil)
  | n == primCAST,
    boxedRepType dst == tAtom       = Just (boxedRepType src, e)
rawNumericSource env e              = Just (boxedRepType $ typeOf env e, e)

-- The Bool in the metadata is True for a signed representation.
fixedIntegralInfo t
  | t == tInt                       = Just (True, 64)
  | t == tI32                       = Just (True, 32)
  | t == tI16                       = Just (True, 16)
  | t == tI8                        = Just (True, 8)
  | t == tU64                       = Just (False, 64)
  | t == tU32                       = Just (False, 32)
  | t == tU16                       = Just (False, 16)
  | t == tU8                        = Just (False, 8)
  | t == tU1                        = Just (False, 1)
  | otherwise                      = Nothing

genRawNumericCast env src dst e
  | src == dst                      = raw
  | dst == tFloat                   = castRawResult dst raw
  | Just (srcSigned, srcBits) <- fixedIntegralInfo src,
    Just (dstSigned, dstBits) <- fixedIntegralInfo dst,
    safeIntegralCast srcSigned srcBits dstSigned dstBits
                                    = castRawResult dst raw
  | Just (srcSigned, _) <- fixedIntegralInfo src,
    Just (dstSigned, _) <- fixedIntegralInfo dst
                                    = castRawResult dst $ checkedIntegralCast srcSigned dstSigned dst raw
  | otherwise                       = error ("Internal error: unsupported raw numeric cast from " ++ show src ++ " to " ++ show dst)
  where raw                         = genRawExprAs env src e

safeIntegralCast srcSigned srcBits dstSigned dstBits
  | srcSigned == dstSigned          = srcBits <= dstBits
  | not srcSigned && dstSigned      = srcBits < dstBits
  | otherwise                       = False

checkedIntegralCast True True dst e = ccall "$checked_int_from_i64" [e, signedMin dst, signedMax dst, typeName dst]
checkedIntegralCast True False dst e= ccall "$checked_uint_from_i64" [e, unsignedMax dst, typeName dst]
checkedIntegralCast False True dst e= ccall "$checked_int_from_u64" [e, signedMax dst, typeName dst]
checkedIntegralCast False False dst e
                                    = ccall "$checked_uint_from_u64" [e, unsignedMax dst, typeName dst]

ccall n es                         = text n <> parens (hsep $ punctuate comma es)

signedMin t
  | t == tInt                       = text "INT64_MIN"
  | t == tI32                       = text "INT32_MIN"
  | t == tI16                       = text "INT16_MIN"
  | t == tI8                        = text "INT8_MIN"
  | otherwise                      = error ("Internal error: no signed minimum for " ++ show t)

signedMax t
  | t == tInt                       = text "INT64_MAX"
  | t == tI32                       = text "INT32_MAX"
  | t == tI16                       = text "INT16_MAX"
  | t == tI8                        = text "INT8_MAX"
  | otherwise                      = error ("Internal error: no signed maximum for " ++ show t)

unsignedMax t
  | t == tU64                       = text "UINT64_MAX"
  | t == tU32                       = text "UINT32_MAX"
  | t == tU16                       = text "UINT16_MAX"
  | t == tU8                        = text "UINT8_MAX"
  | t == tU1                        = text "1"
  | otherwise                      = error ("Internal error: no unsigned maximum for " ++ show t)

typeName t
  | t == tInt                       = doubleQuotes $ text "int"
  | t == tI32                       = doubleQuotes $ text "i32"
  | t == tI16                       = doubleQuotes $ text "i16"
  | t == tI8                        = doubleQuotes $ text "i8"
  | t == tU64                       = doubleQuotes $ text "u64"
  | t == tU32                       = doubleQuotes $ text "u32"
  | t == tU16                       = doubleQuotes $ text "u16"
  | t == tU8                        = doubleQuotes $ text "u8"
  | t == tU1                        = doubleQuotes $ text "u1"
  | otherwise                      = error ("Internal error: no numeric type name for " ++ show t)

declCon env n q b
  | hasConstructor env n b          = (gen env tRes <+> newcon env n <> parens (gen env pars) <+> char '{') $+$
                                      nest 4 (gen env tObj <+> gen env tmpV <+> equals <+> acton_new env n <> semi $+$
                                              optionalMaskInit env n (gen env tmpV) $+$
                                              exceptionInit $+$
                                              altcall $+$
                                              initcall) $+$
                                      char '}' $+$ optionalCon
  | otherwise                       = empty
  where TFun _ fx r _ t             = sctype $ fst $ schemaOf env (eVar n)
        tc                          = TC (NoQ n) (map tVar $ qbound q)
        tObj                        = tCon tc
        tRes                        = if t == tR then tR else tObj
        -- A struct written in C holds the member only if the class declares
        -- the attribute itself (structProps)
        exceptionInit
          | isExceptionClass env tc, name "_exception_show" `elem` map fst (structProps env n)
                                    = gen env tmpV <> text "->_exception_show = NULL;"
          | otherwise               = empty
        pars                        = pPar paramNames r
        args                        = pArg pars
        altcall
          | Just (_,sc,_) <- alt    = let i = arity $ posrow $ sctype sc
                                          args' = pArg (chop i pars)
                                      in methodtable env n <> dot <> gen env altInit <> parens (gen env1 tmpV <> comma' (gen env1 args')) <> semi
          | otherwise               = empty
          where alt                 = findAttr env tc altInit
        initcall
          | t == tR                 = text "return" <+> methodtable env n <> dot <> gen env initKW <> parens (gen env1 tmpV <> comma <+> gen env1 (retobj args)) <> semi
          | otherwise               = methodtable env n <> dot <> gen env initKW <> parens (gen env1 tmpV <> comma' (gen env1 args)) <> semi $+$
                                      text "return" <+> gen env tmpV <> semi
        retobj (PosArg e p)         = PosArg (eCall (tApp (eQVar primCONSTCONT) [tObj]) [eVar tmpV, e]) p
        env1                        = ldefine ((tmpV, NVar tObj) : envOf pars) env
        optionalCon
          | not (isClosureName n), optionalConstructorRow r,
            Just _ <- optionalInitializerDef b
                                    = gen env tRes <+> optionalConstructorName env n <>
                                      parens (optionalConstructorPars env r) <+> lbrace $+$
                                      nest 4 (gen env tObj <+> gen env tmpV <+> equals <+> acton_new env n <> semi $+$
                                              optionalMaskInit env n (gen env tmpV) $+$
                                              exceptionInit $+$
                                              optionalAlt $+$
                                              genTopName env (methodname n initKW) <> text "_optional" <>
                                                parens (gen env tmpV <> comma' (commaSep (gen env) (bound pars))) <> semi $+$
                                              text "return" <+> gen env tmpV <> semi) $+$ rbrace
          | otherwise               = empty
        optionalAlt
          | Just (_,sc,_) <- findAttr env tc altInit
                                    = methodtable env n <> dot <> gen env altInit <>
                                      parens (gen env tmpV <> comma' (commaSep id
                                        [ maybe v (\s -> optionalHelper s "box" <> parens v) (optionalScalar ty)
                                          | (pn,ty) <- take (arity $ posrow $ sctype sc) (zip paramNames (rowTypes r)),
                                            let v = gen env pn ])) <> semi
          | otherwise               = empty

isExceptionClass env tc            = any ((== qnBaseException) . unalias env . tcname . snd) (findAncestry env tc)

-- An object of class n of the module, in the kind that its field list gives
acton_new env n                     = text "acton_new" <> parens (structSize env (gname env n) <> comma <+>
                                                                  char '&' <> methodtable env n <> comma <+> gcName env (NoQ n) "GCKIND")

structSize env n                    = text "sizeof" <> parens (text "struct" <+> gen env n)

comma' x                            = if isEmpty x then empty else comma <+> x

genDotCall env ts dec e@(Var _ x) n p
  | NClass q _ _ _ _ <- info,
    Just _ <- dec                   =
      let TFun _ _ r _ _            = classCallableType env ts x q n
      in classCast env ts x q n (methodtable' env x <> text "." <> gen env n) <> parens (args r p)
  where info                        = findQName x env
        -- An __init__ or G_init method stores into its self without barriers
        -- (see setPlainClass), so an explicit call on an object other than
        -- the fresh self passes the object through acton_wbar_object, which
        -- sets the dirty bits of its blocks first.
        args (TRow _ _ _ t _ r) (PosArg a p')
          | isInitName n,
            Just NoDec <- dec,
            not (isFreshSelf env a) = wbarObject (genCallArg env t a) <> comma' (genCallPosArgs env r p')
        args r p'                   = genCallPosArgs env r p'
        wbarObject obj              = text "acton_wbar_object" <> parens (obj <> comma <+> structSize env (unalias env x))
genDotCall env ts dec e n p
  | Just NoDec <- dec               = genEnter env ts e n p
  | Just Static <- dec              = dotCast env False ts e n (genReceiver env e <> text "->" <> gen env classKW <> text "->" <> gen env n) <> parens (gen env p)


genDot env ts e@(Var _ x) n
  | NClass q _ _ _ _ <- findQName x env = classCast env ts x q n $ methodtable' env x <> text "." <> gen env n
genDot env ts e n
  | TCon _ (TC c _) <- typeOf env e,
    Just props <- sharedClosureProps env c,
    Just i <- Data.List.elemIndex n (map fst props)
                                    = parens (gen env $ typeOf env (Dot NoLoc e n)) <>
                                      parens (genReceiver env e <> text "->ref" <> pretty i)
genDot env ts e n                   = dotCast env False ts e n $ genAttrReceiver env e n <> text "->" <> gen env n
-- NOTE: all method references are eta-expanded by the lambda-lifter at this point, so n cannot be a method (i.e., require methodtable lookup) here

genReceiver env e                   = parens (parens (gen env t) <> parens (gen env e))
  where t                           = boxedRepType (typeOf env e)

-- The receiver of attribute n, cast to the class whose instance struct holds
-- the member of n: the class of e, but for an attribute that a class written
-- in C of the module inherits, the nearest ancestor whose struct holds it and
-- is complete in the module (attrHolders), since the struct written in C holds
-- only the attributes that its class declares itself (structProps). When that
-- ancestor may be of another module, the .c names it in a macro (gcChecks).
-- Such a class inherits no attribute (see gcChecks), and for one that does,
-- the uses of the attribute add no error to the message of the rule, unless no
-- struct that holds the attribute is complete in the module: when the class
-- inherits it, directly or only through classes written in C, from a class
-- written in C of another module.
genAttrReceiver env e n
  | not (null (cStructsX (envX env))),
    TCon _ (TC q _) <- boxedRepType (typeOf env e),
    GName m c <- unalias env q, Just m == thismod env, c `elem` cStructsX (envX env),
    n `notElem` map fst (structProps env c),
    hs@(_ : _) <- attrHolders env c n
                                    = parens (parens (holder c hs) <> parens (gen env e))
  | otherwise                       = genReceiver env e
  where holder c ((_,False) : _ : _) = holderName env (NoQ c) n
        holder _ ((d,_) : _)        = gen env (tCon d)

-- The ancestors of class c, written in C in the module, whose structs hold its
-- attribute n, nearest first, each with whether its struct is complete in the
-- module: a generated class of the module and a class of __builtin__ or $,
-- whose structs hold every attribute that their classes have, and a class
-- written in C of the module that declares n itself. A class of another module
-- comes with False, since its struct is complete there only if the class is
-- generated, which the preprocessor sees: its list is defined.
attrHolders env c n                 = [ (d,sure) | (_,d) <- us, hasAttr env d n, GName m p <- [unalias env (tcname d)],
                                                   Just sure <- [holds m p (tcname d)] ]
  where (_,us,_)                    = findConName (NoQ c) env
        holds m p q
          | m `elem` [mBuiltin, mPrim]          = Just True
          | Just m /= thismod env               = Just False
          | p `notElem` cStructsX (envX env)    = Just True
          | n `elem` map fst (ownProps env q)   = Just True
          | otherwise                           = Nothing

-- The macro that names the class whose struct the Acton code of the module
-- reads and writes attribute i of class q in (gcChecks)
holderName env q i                  = gen env (unalias env q) <> text "G_holder_" <> gen env i

genTarget env (Dot _ e n)           = genAttrReceiver env e n <> text "->" <> gen env n
genTarget env e                     = gen env e

-- recv->attr = value with the write barrier (rts/wbar.h). The macro
-- evaluates the value first, then the receiver, as clang does for the plain
-- assignment.
genStoreAttr env recv attr value    = text "ACTON_STORE_ATTR" <> parens (recv <> comma <+> gen env attr <> comma <+> value) <> semi

-- A store into an attribute of a heap object sets the dirty bit of the
-- object's block for generational collection, unless the attribute holds a
-- raw scalar or the eight floats of a FixedArray, the value is None, or the
-- object is the fresh self of an __init__ or G_init method (see
-- setPlainClass). A raw cptr or ?cptr is a pointer, which can point into the
-- collector's heap.
needsWriteBarrier env r t v
  | boxedRepType t `elem` tFixed8 : B.scalarTypes = False
  | None{} <- stripBoxing v         = False
  | isFreshSelf env r               = False
  | otherwise                       = True


genEnter env [] e n p@(PosArg (Box t _) _)
  | t == tFixed8,
    Just qn@(GName m c) <- witnessConstructorThrough False env [] e,
    Just (_, TFun _ _ row _ _) <- unboxedProtocolMethod env (TC qn []) n
                                    = unboxedMethodSymbol (gen env (GName m (methodname c n))) <>
                                      parens (parens (gen env (tCon (TC qn []))) <> gen env e <>
                                              comma' (genCallPosArgs env row p))
genEnter env ts e n p
  | costly e                        = parens (lbrace <+> (gen env t <+> gen env tmpV <+> equals <+> gen env e <> semi $+$
                                                          genEnter env1 ts (eVar tmpV) n p <> semi) <+> rbrace)
  where costly Var{}                = False
        costly (Dot _ e n)          = costly e
        costly (DotI _ e i)         = costly e
        costly e                    = True
        t                           = typeOf env e
        env1                        = ldefine [(tmpV,NVar t)] env
genEnter env ts e n PosNil
  | n == nextKW                     = genNextCallAsMaybe env ts e n
genEnter env ts e n p               = dotCast env True ts e n (genReceiver env e <> text "->" <> gen env classKW <> text "->" <> gen env n) <> parens (gen env e <> comma' (genCallPosArgs env r p))
  where TFun _ _ r _ _              = dotCallRType env ts e n

genNextCallAsMaybe env ts e n       = text "({" <+>
                                      word <+> text "$next_val" <> semi $+$
                                      gen env (tMaybe valT) <+> text "$next_res" <> semi $+$
                                      text "if" <+> parens (callee <> parens (gen env e <> comma <+> char '&' <> text "$next_val")) <+> lbrace $+$
                                      nest 4 (text "$next_res" <+> equals <+> parens (gen env (tMaybe valT)) <> newcon' env qnJust <> parens (text "$next_val") <> semi) $+$
                                      rbrace <+> text "else" <+> lbrace $+$
                                      nest 4 (text "$next_res" <+> equals <+> parens (gen env (tMaybe valT)) <> newcon' env qnNothing <> parens empty <> semi) $+$
                                      rbrace $+$
                                      text "$next_res;" <+> text "})"
  where TFun _ fx _ _ rt            = dotCallRType env ts e n
        valT                        = case maybeValueType (exposeMsg fx rt) of
                                        Just t -> t
                                        Nothing -> tValue
        callee                      = genReceiver env e <> text "->" <> gen env classKW <> text "->" <> gen env n

dotCallRType env [] e n             = B.rtypeOfFun env (Dot NoLoc e n)
dotCallRType env ts e n             = B.rtypeOfFun env (TApp NoLoc (Dot NoLoc e n) ts)

genInst env ts e@(Var _ n)
  | Just _ <- generatedMethodClass env n ts
                                    = gen env (generatedMethodQName n)
genInst env ts e@Var{}              = instCast env ts e $ gen env e
genInst env ts (Dot _ e n)          = genDot env ts e n

adjust t t' e
  | t == t'                         = e
adjust (TUnboxed _ t) t' e          = adjust t t' e
adjust t (TUnboxed _ t') e          = adjust t t' e
adjust t@TNone{} t'@TOpt{} e
  | not (missingRangeArg e)          = typecast t t' e
adjust (TOpt _ t) t' e              = adjust t t' e
adjust t (TOpt _ t') e              = adjust t t' e
adjust TNone{} t' e                 = e
adjust t t'@TVar{} e                = e
adjust (TCon _ c) (TCon _ c') e
  | tcname c == tcname c'           = e
adjust t t' e
   | B.isUnboxable t'               = e
   | otherwise                      = typecast t t' e

numericListName :: Type -> String
numericListName t | t == tInt = "int"
                  | t == tFloat = "float"
                  | otherwise = error "non-numeric list"

numericListLiteral :: Type -> Expr -> Maybe Type
numericListLiteral t List{} | t == tList tInt = Just tInt
                            | t == tList tFloat = Just tFloat
numericListLiteral _ _ = Nothing

genExp env t' e
  | Just el <- numericListLiteral t' e
                                    = text ("B_list_pack_" ++ numericListName el) <> parens (gen env e)
  | containsGeneratedMethodCall env e
                                    = gen env e
  | Just dt <- directMethodCallResult env e
                                    = gen env (adjust dt t' e)
  | otherwise                       = gen env (adjust t t' e')
  where (t, fx, e')                 = qType env adjust e

genExp' env e
  | containsGeneratedMethodCall env e
                                    = gen env e
  | Just _ <- directMethodCallResult env e
                                    = gen env e
  | otherwise                       = gen env e'
  where (t, fx, e')                 = qType env adjust e

genBoxed env t e                    = text ("toB_" ++ boxName (boxedRepType t)) <> parens e

-- The builtin class whose box holds a raw value; both pointers box as cptr
boxName t
  | t `elem` B.pointerTypes         = "cptr"
  | t == tFixed8                    = "FixedArray8Float"
  | otherwise                       = render (pretty (noq (tcname (tcon t))))

-- The raw value of a box; fromB_cptr gives NULL for None
genUnboxed env t d                  = case boxedRepType t of
                                        t' | t' `elem` B.pointerTypes -> text "fromB_cptr" <> parens d
                                           | t' == tFixed8            -> text "fromB_FixedArray8Float" <> parens (parens (gen env t') <> d)
                                           | otherwise                -> parens (parens (gen env t') <> d) <> text "->val"

-- A chain of three or more + on str or bytes is one call of B_str_concat or
-- B_bytes_concat over its operands, which copies each short operand once,
-- where nested calls of B_str_add copy it again for every + after it
concatWorker :: QName -> Maybe (String, String)
concatWorker q
  | q == primUStrAdd                = Just ("B_str_concat", "B_str")
  | q == primUBytesAdd              = Just ("B_bytes_concat", "B_bytes")
  | otherwise                       = Nothing

-- The operands of a chain of calls of q, an associative +, in order: the
-- operands of the calls of q nested in either operand, in parentheses or not
plusChain :: QName -> Expr -> [Expr]
plusChain q (Call _ f (PosArg a (PosArg b PosNil)) KwdNil)
  | Var _ q' <- stripTApp f,
    q' == q                         = plusChain q a ++ plusChain q b
plusChain q (Paren _ e)
  | parts@(_:_:_) <- plusChain q e  = parts
plusChain _ e                       = [e]

-- The type application is the actual dictionary instantiation from Boxing.
-- The runtime still checks the dictionary's own Hashable witness.
intDictWorker :: Expr -> BuiltinWorker -> Maybe String
intDictWorker (Call _ (TApp _ _ (k:_)) _ _) w
  | bwType w == qnDict, boxedRepType k == tInt,
    Just op <- Data.List.stripPrefix "B_dict_base_" (bwCName w),
    op `elem` ["get","getitem","setitem","delitem","contains","pop","setdefault"]
                                    = Just ("B_dict_i64_" ++ op)
intDictWorker _ _                   = Nothing

-- Native builtin calls use typed implementations or shared storage views. Each actual
-- expression appears once, including when comparisons reverse their operands.
-- Base routines perform the real work. The receiver-returning inplace
-- adapters are header-inline, so they introduce no out-of-line call layer.
genBuiltinCall env call w (PosArg e PosNil)
  | OptionalShow ctype <- bwABI w =
      let native = text (bwCName w) <> parens (parens (text ctype) <> text "$show_value")
          -- str's own formatter returns its input, which B_str_from_str
          -- copies unless it is a block or static.
          result = if bwType w == qnStr then text "B_str_from_str" <> parens native else native
      in text "({ $WORD $show_value =" <+> gen env e <> semi <+>
         text "$show_value ?" <+> result <+> text ": B_None_str; })"
genBuiltinCall env (Call _ (TApp _ _ [t]) _ _) w (PosArg a (PosArg val PosNil))
  | bwName w == primUListAppend, t `elem` [tInt,tFloat]
                                    = text ("B_list_append_" ++ numericListName t) <>
                                      parens (text "(B_list_base)" <> gen env a <> comma <+> genRawExprAs env t val)
genBuiltinCall env call w p = scope $ result $ negateResult $ text (maybe (bwCName w) id rawKey) <> parens (commaSep id args)
  where rawKey = intDictWorker call w
        actuals = zip [0..] (posargs p)
        slices = [ (i,ds,d) | (i,e) <- actuals, Just i == builtinSliceArgument w,
                             Just (ds,d) <- [genTemporarySlice env e] ]
        converted = [ case lookup i [(i,d) | (i,_,d) <- slices] of
                        Just d -> d
                        _ | i == 1, Just _ <- rawKey -> genRawExprAs env tInt e
                          | i < bwContainerArgs w -> container e
                          | otherwise -> gen env e
                    | (i,e) <- actuals ]
        scope d = case concat [ds | (_,ds,_) <- slices] of
            [] -> d
            ds -> text "({" <+> hsep ds <+> d <> semi <+> text "})"
        ordered = if bwReverse w then reverse converted else converted
        args = ordered ++ map text (bwExtraArgs w) ++ classArg
        cast ty e = parens (parens (text ty) <> gen env e)
        container e = case bwABI w of
            ListBase -> cast "B_list_base" e
            ListBuild _ -> cast "B_list_base" e
            ListInplace -> cast "B_list_base" e
            NativeArgs -> gen env e
            NativeCompare _ -> gen env e
            BoxedValue ty -> cast ty e
            OptionalShow ty -> cast ty e
            DictBase -> cast "B_dict_base" e
        classArg = case bwABI w of
            ListBuild q -> resultClass q
            _ -> []
        resultClass q = [parens (text "$SuperG_class") <> char '&' <> gen env q <> text "G_methods"]
        negateResult d = if bwNegate w then char '!' <> parens d else d
        result d = case bwABI w of
            NativeCompare op -> parens (d <+> text op <+> char '0')
            ListBuild _ | bwMethod w /= reversedKW -> castResult d
            ListInplace -> castResult d
            _ -> d
        castResult d = parens (parens (gen env $ boxedRepType $ typeOf env call) <> d)

-- These synchronous builtin workers only read their slice argument during the
-- call (including slice assignment, which first consumes its input iterable).
-- Never use this proof for generic/user dispatch, a stored slice, or an
-- arbitrary slice-taking function. It also applies inside CPS functions: the
-- native worker finishes before the current C activation can suspend.
builtinSliceArgument w
  | bwType w `elem` [qnList,qnIList,qnStr,qnBytes,qnBytearray],
    bwMethod w `elem` [getsliceKW,delsliceKW], bwArity w == 2
                                    = Just 1
  | bwType w `elem` [qnList,qnBytearray],
    bwMethod w == setsliceKW, bwArity w == 4
                                    = Just 2
  | otherwise                       = Nothing

-- C compound literals give both the descriptor and its bound cells automatic
-- storage. Generate known integer bounds directly, avoiding their boxes too.
-- Optional bounds are evaluated once into boxed locals; the enclosing statement
-- expression must include the CONSUMING CALL, so its compound literals remain
-- alive until that call returns. Returning a pointer from a statement expression
-- around just the descriptor would instead leave dangling stack pointers.
genTemporarySlice env (Call _ f p KwdNil)
  | Var _ q <- stripTApp f, unalias env q == qnSlice,
    [_,_,_] <- posargs p           = Just (concatMap fst bounds, descriptor)
  where bounds = zipWith bound ["start","stop","step"] (posargs p)
        descriptor = text "&(struct B_slice)" <> braces (commaSep id
            (text ".$class = &B_sliceG_methods" :
             [text ('.':field ++ " = ") <> d | (field,(_,d)) <- zip ["start","stop","step"] bounds]))
        cell d = text "&(int64_t)" <> braces d
        bound field e
          | missingRangeArg e       = ([],text "NULL")
          | rawIntArg env e         = ([],cell $ genRawExprAs env tInt e)
          | otherwise               = ([text "B_int" <+> v <+> char '=' <+> gen env e <> semi],
                                       parens (v <+> char '?' <+> cell (text "fromB_int" <> parens v) <+>
                                               text ": NULL"))
          where v = text ("$slice_" ++ field)
genTemporarySlice _ _              = Nothing

instance Gen Expr where
    gen env (Var _ (NoQ n))
      | optionalLocal env n        = optionalHelper (optionalLocalScalar env n) "box" <> parens (gen env (NoQ n))
    gen env (Var _ (NoQ n))
      | Just ml <- maybeLocal env n = genMaterializedMaybe env n ml
    gen env (Var _ (NoQ n))
      | rangeIter env n             = parens (gen env (tIterator tInt)) <> gen env (NoQ n)
    gen env (Var _ n)
      | Just _ <- generatedMethodClass env n []
                                    = gen env (generatedMethodQName n)
    gen env (Var _ n)
      | NClass{} <- findQName n env = newcon' env n
      | otherwise                   = genQName env n
    gen env (Int _ i str)
        | i < 0                     = gen env primToBigInt2 <> parens (doubleQuotes $ text str)       -- negative → string
        | i <= 9223372036854775807  = gen env primToBigInt  <> parens (text (str++"UL"))             -- fits i64 → toB_bigint
        | i <= 18446744073709551615 = gen env primToU64     <> parens (text (str++"UL"))             -- fits u64  → toB_u64
        | otherwise                 = gen env primToBigInt2 <> parens (doubleQuotes $ text str)       -- large → string
    gen env (Float _ _ str)         = gen env primToFloat <> parens (text str)
    gen env (Bool _ True)           = gen env qnTrue
    gen env (Bool _ False)          = gen env qnFalse
    gen env (None _)                = gen env qnNone
    gen env e@Strings{}             = parens (fromMaybe (parens (text "B_str") <> char '&' <> literalConst env (StrLit bs)) (sharedStr bs))
      where bs                      = BS.pack (literalTokenBytes (sval e))
    gen env e@BStrings{}            = parens (parens (text "B_bytes") <> char '&' <> literalConst env (BytesLit bs))
      where bs                      = BS.pack (literalTokenBytes (sval e))
    -- The bytes value borrows the array of the module's data C file, so
    -- no content is copied.
    gen env (Embed _ p (Just (size,_)))
      | size == 0                   = gen env primToBytes <> parens (cLiteral [] <> comma <+> pretty size)
      | Just m <- thismod env       = gen env primToBytes <> parens (parens (text "const char *") <> embedName env m p <> comma <+> pretty size)
    gen env (Call l  (TApp _ e@(Var _ mk) _) p@(PosArg w (PosArg (Set _ es) PosNil)) KwdNil)
      | mk == primMkSet             = text "B_mk_set" <> parens (pretty (length es) <> comma <+> gen env w <> hsep [comma <+> gen env e | e <- es])
    gen env (Call l  (TApp _ e@(Var _ mk) _) p@(PosArg w (PosArg (Dict _ es) PosNil)) KwdNil)
      | mk == primMkDict            = text "B_mk_dict" <> parens (pretty (length es) <> comma <+> gen env w <>  hsep [comma <+> gen env e | e <- es])
    gen env c@Call{}
      | Just d <- optionalPresence env c
                                    = if rawExpr env c then d else genBoxed env tBool d
    gen env c@Call{}
      | Just args <- rawRangeArgs env c
                                    = genRawRangeNew env args
    -- The runtime raise helper returns a generic pointer in C. A typed
    -- raise expression needs its own result type in a conditional branch.
    gen env (Call _ (TApp _ (Var _ n) [t]) (PosArg e PosNil) KwdNil)
      | n == primRAISE, t /= tNone  = parens (parens (gen env (boxedRepType t)) <> gen env n <> parens (gen env e))
    gen env (Call _ (TApp _ (Var _ n) _) (PosArg w (PosArg e PosNil)) KwdNil)
      | n == primExceptionShow      = text "$exceptionShow" <> parens
                                        (parens (text "B_Show") <> gen env w <> comma <+> parens (text "B_BaseException") <> gen env e)
    gen env (Call _ f p KwdNil)
      | Var _ q <- stripTApp f, q == primFixed8Make,
        Just load <- genFloatLoad8 env p = load
      | Just access <- genVerifiedAccess env f p = access
    gen env c@(Call _ f _ KwdNil)
      | Var _ q <- stripTApp f,
        Just (fn,ty) <- concatWorker q,
        parts <- plusChain q c,
        length parts >= 3           = text fn <> parens (text (show (length parts)) <> comma <+>
                                        parens (text ty <> text "[]") <> braces (commaSep (gen env) parts))
    gen env c@(Call _ f p KwdNil)
      | Var _ q <- stripTApp f,
        Just w <- builtinCallPrimitive q
                                    = genBuiltinCall env c w p
    gen env c@(Call _ f p KwdNil)
      | callIsClass env f,
        Just d <- genRawNumericConstructor env (boxedRepType $ typeOf env c) p
                                    = d
    gen env c@(Call _ e p _)        = genCall env [] e p
    gen env (Async _ e)             = gen env e
    gen env (TApp _ e ts)           = genInst env ts e
    gen env (Let _ ss e)            = text "({" <+> fst(genSuite env ss) $+$ gen (genEnvAfterSuite env ss) e <> text ";})"
    gen env (IsInstance _ e c)
      | Just d <- genMaybeInstance env e c
                                    = genBoxed env tBool d
      | Just d <- genScalarInstance env e c
                                    = genBoxed env tBool d
    gen env (IsInstance _ e c)      = gen env primISINSTANCE <> parens (gen env e <> comma <+> genQName env c)
    gen env e@(Dot _ _ _)
      | Just n <- maybeJustValueExpr env e
                                    = genMaybePayloadBoxed env n
    gen env d@(Dot _ e n)
      | isOptionalScalar (typeOf env d)
                                    = genOptionalField env "box" e n
    gen env (Dot _ e n)             = genDot env [] e n
    gen env e0@(DotI _ e i)         = parens $ parens (parens (gen env t) <> parens (gen env e)) <> text "->" <> gen env componentsKW <> brackets (pretty i)
      where t                       = boxedRepType (typeOf env e)
    gen env (RestI _ e i)           = gen env eNone <> semi <+> text "// CodeGen for tuple tail not implemented"
    gen env (Tuple _ p KwdNil)
       | n == 0                     = gen env primNEWTUPLE0
       | otherwise                  = gen env primNEWTUPLE <> parens (text (show n) <> comma' (gen env p))
       where n                      = nargs p
    gen env (List _ es)             = text "B_mk_list" <> parens (pretty (length es) <> hsep [comma <+> gen env e | e <- es])
    -- Types lowers operand-valued and/or to conditionals and supplies Bool
    -- evidence for truth tests. Remaining logical operators act on bools.
    gen env (BinOp _ e1 op e2)
         | op `elem` [And, Or]       = parens (genRawExprAs env tBool e1 <> binPretty op <> genRawExprAs env tBool e2)
    gen env (BinOp _ e1 op e2)
            | boxedRepType t == tFixed8,
              Just fn <- lookup op [(Plus,"B_vec8_add"), (Minus,"B_vec8_sub"), (Mult,"B_vec8_mul"), (Div,"B_vec8_div")]
                                    = text fn <> parens (genRawExpr env e1 <> comma <+> genRawExpr env e2)
            | boxedRepType t == tU1,
              Just d <- genU1RawBinOp env op e1 e2
                                    = d
            | op == Div && t /= tFloat
             || op `elem` [Pow, Mod, EuDiv]     -- Pow since there is no C operator, the others since they need to check for division by zero
                                    = gencFunCall env (tstr ++ '_' : opstr op) [e1, e2]
            | B.isUnboxable (boxedRepType t)
                                    = castRawResult t (genRawExpr env e1 <+> binPretty op <+> genRawExpr env e2)
            | otherwise             = gen env e1 <+> binPretty op <+> gen env e2
      where t                       = typeOf env e1
            tstr                    = nstr (noq (tcname (tcon (boxedRepType t))))
            opstr Pow               = "pow"
            opstr Div               = "DIV"
            opstr Mod               = "MOD"
            opstr EuDiv             = "FLOORDIV"
    gen env (CompOp _ e [a])        = gen env e <+> gen env a
    gen env (UnOp _ Not e)          = parens (text "!" <> genRawExprAs env tBool e)
    gen env (UnOp _ op e)
      | t == tU1
                                    = genU1RawUnOp env op e
      | B.isUnboxable t             = castRawResult t (genRawUnOp env op e)
      where t                       = boxedRepType (typeOf env e)
    gen env (UnOp _ op e)           = parens (pretty op <+> gen env e)
    gen env (Cond _ e1 e e2)        = parens (parens (gen env (B.unbox tBool e)) <+> text "?" <+> gen env e1 <+> text ":" <+> gen env e2)
    gen env (Paren _ e)             = parens (gen env e)
    gen env (Box t e)
      -- Generic closure arguments can already carry the required scalar box.
      -- Preserve it only when both the C representation and Acton type agree.
      | B.isUnboxable t', boxedExpr env e, typeOf env e == t'
                                    = gen env e
      | B.isUnboxable t'            = genBoxed env t' (genRawExprAs env t' e)
      where t'                      = boxedRepType t
    gen env (Box t e)
      | boxedExpr env e             = gen env e
      | otherwise                   = genBoxed env t (gen env e)
    gen env (UnBox t e)
      | boxedRepType t == tBool,
        Just d <- optionalPresence env e
                                    = d
      | Just (s,source) <- optionalNarrowed env e,
        boxedRepType t == s         = genOptionalPayload env s source
    gen env (UnBox t (Call _ f (PosArg a (PosArg ix PosNil)) KwdNil))
        | Var _ q <- stripTApp f, q == primUGetItem, t `elem` [tInt,tFloat]
                                    = text ("B_list_read_" ++ numericListName t) <>
                                      parens (text "(B_list_base)" <> gen env a <> comma <+> genRawExprAs env tInt ix <> comma <+> listMode env a)
    gen env (UnBox t (Call _ f p KwdNil))
        | callIsClass env f,
          Just d <- genRawNumericConstructor env (boxedRepType t) p
                                    = d
    gen env (UnBox _ e@(Call _ (Var _ f) p KwdNil))
        | f == primISNOTNONE        = genCall env [] (Var NoLoc primISNOTNONE0) p
        | f == primISNONE           = genCall env [] (Var NoLoc primISNONE0) p
        | f == primUNext            = genCall env [] e p
        | f `elem` [primPUSH,primPUSHF]
                                    = genCall env [] e p
  --      | f `elem` B.mathfuns       = genCall env [] e p
        | tCon (TC (gBuiltin (noq f)) []) `elem` B.integralTypes   -- f is the constructor for an integer type, so check if argument e is a literal
                                    = genUnboxedInt env (posargs p) e
    gen env (UnBox t e@(Call _ (Dot _ (Var _ w) op) (PosArg x (PosArg y PosNil)) KwdNil))  -- use macro for int (in)equality tests
                                    = case findQName w env of
                                        NVar (TCon _ (TC p [TCon _ (TC t [])]))
                                          | (p==qnOrd || p==qnEq) &&  t == qnBigint ->
                                             text "ORD_" <> tname <> text (nstr op) <> parens(parens (parens tname <> gen env x) <> comma <+> parens (parens tname <> gen env y))
                                        _ ->  genUnboxed env t (gen env e)
      where tname                   = genQName env qnBigint 

    gen env (UnBox _ (IsInstance _ e c))
      | Just d <- genMaybeInstance env e c
                                    = d
      | Just d <- genScalarInstance env e c
                                    = d
    gen env (UnBox _ (IsInstance _ e c))
                                    = gen env primISINSTANCE0 <> parens(gen env e <> comma <+> genQName env c)
    gen env (UnBox t e)
      | Just n <- maybeJustValueExpr env e
                                    = genMaybePayloadRaw env t n
    gen env (UnBox t (Int _ n s))   = genUnboxedIntLiteral t n s
             
    gen env (UnBox _ (Float _ x s)) = text s
    gen env (UnBox _ (Bool _ b))    = if b then text "true" else text "false"
    -- None as a raw ?cptr
    gen env (UnBox _ (None _))      = text "NULL"
    gen env (UnBox t (Cond _ e1 e e2))
                                    = parens (parens (gen env (B.unbox tBool e)) <+> text "?" <+> genRawExprAs env t e1 <+> text ":" <+> genRawExprAs env t e2)
    gen env (UnBox _ v@(Var _ n))
      | unboxedVar env n             = gen env v
    gen env (UnBox _ d@(Dot _ e n))
      | unboxedField env e n         = gen env d
    gen env (UnBox t e)             = genUnboxed env t (gen env e)
--    gen env (UnBox t e)             = parens (gen env e) <> text "->val"
    gen env e                       = error ("CodeGen.gen for Expr: e = " ++ show e)

genUnboxedIntLiteral t n s
  | t == tInt && n == -9223372036854775808
                                    = text "(-9223372036854775807LL - 1LL)"
  | t == tInt                       = text (s++"LL")
  | t == tU64                       = text (s++"UL")
  | otherwise                       = text s

gencFunCall env nm []               = text nm <> parens empty
gencFunCall env nm (x : xs)         = text nm <> parens (genRawExpr env x <> hsep [ comma <+> genRawExpr env x | x <- xs ])

genU1RawBinOp env Plus e1 e2        = Just $ genU1Norm (genU1Raw2 env "+" e1 e2)
genU1RawBinOp env Minus e1 e2       = Just $ genU1Norm (genU1Raw2 env "-" e1 e2)
genU1RawBinOp env Mult e1 e2        = Just $ genU1Norm (genU1Raw2 env "*" e1 e2)
genU1RawBinOp env BOr e1 e2         = Just $ genU1Norm (genU1Raw2 env "|" e1 e2)
genU1RawBinOp env BXor e1 e2        = Just $ genU1Norm (genU1Raw2 env "^" e1 e2)
genU1RawBinOp env BAnd e1 e2        = Just $ genU1Norm (genU1Raw2 env "&" e1 e2)
genU1RawBinOp env ShiftL e1 e2      = Just $ genU1Norm (genU1Raw2 env "<<" e1 e2)
genU1RawBinOp env ShiftR e1 e2      = Just $ genU1Norm (genU1Raw2 env ">>" e1 e2)
genU1RawBinOp _ _ _ _               = Nothing

genU1Raw2 env op e1 e2              = genRawExpr env e1 <+> text op <+> genRawExpr env e2

genRawUnOp env UPlus e              = genRawExpr env e
genRawUnOp env op e                 = parens (pretty op <+> genRawExpr env e)

genU1RawUnOp env UPlus e            = genRawExpr env e
genU1RawUnOp env UMinus e           = genU1Norm (text "-" <> parens (genRawExpr env e))
genU1RawUnOp env BNot e             = genU1Norm (text "~" <> parens (genRawExpr env e))
genU1RawUnOp env op e               = parens (pretty op <+> gen env e)

genU1RawAugOp env PlusA tg e        = Just $ genU1Norm (genU1RawAug2 env "+" tg e)
genU1RawAugOp env MinusA tg e       = Just $ genU1Norm (genU1RawAug2 env "-" tg e)
genU1RawAugOp env MultA tg e        = Just $ genU1Norm (genU1RawAug2 env "*" tg e)
genU1RawAugOp env BOrA tg e         = Just $ genU1Norm (genU1RawAug2 env "|" tg e)
genU1RawAugOp env BXorA tg e        = Just $ genU1Norm (genU1RawAug2 env "^" tg e)
genU1RawAugOp env BAndA tg e        = Just $ genU1Norm (genU1RawAug2 env "&" tg e)
genU1RawAugOp env ShiftLA tg e      = Just $ genU1Norm (genU1RawAug2 env "<<" tg e)
genU1RawAugOp env ShiftRA tg e      = Just $ genU1Norm (genU1RawAug2 env ">>" tg e)
genU1RawAugOp _ _ _ _               = Nothing

genU1RawAug2 env op tg e            = genTarget env tg <+> text op <+> genRawExpr env e

genU1Norm d                         = parens (parens d <+> text "& 1")

castRawResult t d                   = parens (parens (text (unboxed_c_type (boxedRepType t))) <> parens d)

genUnboxedInt env [Int _ n s, None _] _
                                    = text s
genUnboxedInt env _ c               = parens (gen env c) <> text "->val"

instance Gen OpArg where
    gen env (OpArg  op e)           = compPretty op <+> gen env e

-- compPretty Is                       = text "=="
-- compPretty IsNot                    = text "!="
compPretty op                       = pretty op

binPretty And                       = text "&&"
binPretty Or                        = text "||"
binPretty EuDiv                     = text "/"
binPretty op                        = pretty op

augPretty op                        = pretty op

-- After the Normalizer, each sval fragment is a C string literal token: the
-- parser's escaped text in double quotes (formatLit may join several tokens
-- into one string). Decode each token separately, so an escape can never run
-- on into the next token.
literalTokenBytes                   :: [String] -> [Word8]
literalTokenBytes                   = concatMap tokens
  where tokens s                    = case dropWhile isSpace s of
                                        '"' : r -> let (t, r') = token r in bytes t ++ tokens r'
                                        []      -> []
                                        r       -> error ("literalTokenBytes: not a C string literal: " ++ show r)
        token ('\\':c:r)            = let (t, r') = token r in ('\\':c:t, r')
        token ('"':r)               = ([], r)
        token (c:r)                 = let (t, r') = token r in (c:t, r')
        token []                    = ([], [])
        bytes t                     = fromMaybe (error ("literalTokenBytes: malformed escape in " ++ show t)) (literalBytes t)

-- A C string literal holding exactly the given bytes. Bytes outside printable
-- ASCII are written as three-digit octal escapes: unlike \x, which takes every
-- hex digit that follows, these cannot absorb the next character. To keep NUL
-- bytes, the caller must pass the length along; strlen stops at the first NUL.
cLiteral                            :: [Word8] -> Doc
cLiteral bs                         = doubleQuotes (text (concatMap esc bs))
  where esc b
          | b == 0x22               = "\\\""
          | b == 0x5c               = "\\\\"
          | b == 0x0a               = "\\n"
          | b == 0x0d               = "\\r"
          | b == 0x09               = "\\t"
          | b >= 0x20 && b < 0x7f   = [toEnum (fromIntegral b)]
          | otherwise               = octalEscape b

-- A byte as an octal escape of three digits.
octalEscape                         :: Word8 -> String
octalEscape b                       = '\\' : [ intToDigit (fromIntegral (b `shiftR` s .&. 7)) | s <- [6, 3, 0] ]

-- Str and bytes literals ---------------------------------------------------------------------------

-- A str or bytes literal allocates nothing when it is evaluated. The empty
-- str and the strs of one ASCII byte are the shared objects of the builtin
-- str (see sharedStr), and every other literal points to a constant that the
-- C file of its module defines at its top (cModuleParts). A constant serves
-- every literal of its kind and bytes in the module. It may be read-only
-- data, since nothing changes a str or bytes after it is made.

-- | A str or bytes literal, by its bytes.
data Literal                        = StrLit BS.ByteString | BytesLit BS.ByteString
                                      deriving (Eq, Ord)

-- | The constant of a literal of the module.
literalConst                        :: GenEnv -> Literal -> Doc
literalConst env l                  = fromMaybe (error ("CodeGen: no constant for the literal " ++ show bs))
                                                (Map.lookup l (literalConstsX $ envX env))
  where bs                          = case l of StrLit b -> b; BytesLit b -> b

-- | The definition of the constant 'n' of a literal.
literalConstDef                     :: Doc -> Literal -> Doc
literalConstDef n (StrLit bs)       = strConstDef n bs
literalConstDef n (BytesLit bs)     = text "static const struct B_bytes" <+> n <+> equals <+>
                                      braces (commaSep id [ text "&B_bytesG_methods", pretty (BS.length bs),
                                                            parens (text "unsigned char *") <> cLiteral (BS.unpack bs) ]) <> semi

-- | The shared str object of the builtin str with the given bytes, for the
-- empty str and the strs of one ASCII byte.
sharedStr                           :: BS.ByteString -> Maybe Doc
sharedStr bs                        = case BS.unpack bs of
                                        []             -> Just (text "&null_struct")
                                        [b] | b < 0x80 -> Just (text "&ascii_char_strs" <> brackets (text (show b)))
                                        _              -> Nothing

-- | The definition of the constant str 'n' with the bytes of a str literal.
strConstDef                         :: Doc -> BS.ByteString -> Doc
strConstDef n bs                    = text "static const struct B_str" <+> n <+> equals <+>
                                      braces (commaSep id [ text "&B_strG_methods", pretty (BS.length bs), pretty nchars,
                                                            parens (text "unsigned char *") <> cLiteral (BS.unpack bs) ]) <> semi
  where -- The parser checks literals from source; this catches a literal
        -- built by a later pass
        nchars                      = fromMaybe (error ("CodeGen: str literal is not valid UTF-8: " ++ show bs)) (utf8Chars (BS.unpack bs))

-- | Each str and bytes literal in a piece of syntax that its C makes a str or
-- bytes of, in the order that the syntax holds them. The passes before
-- CodeGen leave expressions only in the forms below. A str statement makes no
-- C, and the format of a FORMAT call is a C string (genCall).
class Literals a where
    literals                        :: a -> [Literal]

instance Literals a => Literals [a] where
    literals                        = concatMap literals

instance Literals a => Literals (Maybe a) where
    literals                        = maybe [] literals

instance Literals Stmt where
    literals (Expr _ Strings{})     = []
    literals (Expr _ e)             = literals e
    literals (Assign _ _ e)         = literals e
    literals (MutAssign _ t e)      = literals t ++ literals e
    literals (AugAssign _ t _ e)    = literals t ++ literals e
    literals (Return _ e)           = literals e
    literals (If _ bs els)          = concat [ literals e ++ literals b | Branch e b <- bs ] ++ literals els
    literals (While _ e b els)      = literals e ++ literals b ++ literals els
    literals (Decl _ ds)            = literals ds
    literals _                      = []

instance Literals Decl where
    literals d@Def{}                = literals (dbody d)
    literals d@Class{}              = literals (dbody d)
    literals _                      = []

instance Literals Expr where
    literals e@Strings{}            = [StrLit (BS.pack (literalTokenBytes (sval e)))]
    literals e@BStrings{}           = [BytesLit (BS.pack (literalTokenBytes (sval e)))]
    literals (Call _ (TApp _ (Var _ n) [_]) (PosArg Strings{} p@(PosArg _ PosNil)) _)
      | n == primFORMAT             = literals p
    literals (Call _ f p _)         = literals f ++ literals p
    literals (Let _ ss e)           = literals ss ++ literals e
    literals (TApp _ e _)           = literals e
    literals (Async _ e)            = literals e
    literals (IsInstance _ e _)     = literals e
    literals (Dot _ e _)            = literals e
    literals (DotI _ e _)           = literals e
    literals (RestI _ e _)          = literals e
    literals (Tuple _ p _)          = literals p
    literals (List _ es)            = literals es
    literals (Set _ es)             = literals es
    literals (Dict _ as)            = literals as
    literals (BinOp _ e _ e')       = literals e ++ literals e'
    literals (CompOp _ e ops)       = literals e ++ concat [ literals e' | OpArg _ e' <- ops ]
    literals (UnOp _ _ e)           = literals e
    literals (Cond _ e c e')        = literals e ++ literals c ++ literals e'
    literals (Paren _ e)            = literals e
    literals (Box _ e)              = literals e
    literals (UnBox _ e)            = literals e
    literals _                      = []

instance Literals PosArg where
    literals (PosArg e p)           = literals e ++ literals p
    literals (PosStar e)            = literals e
    literals PosNil                 = []

instance Literals Elem where
    literals (Elem e)               = literals e
    literals (Star e)               = literals e

instance Literals Assoc where
    literals (Assoc k v)            = literals k ++ literals v
    literals (StarStar e)           = literals e

genBool env (Paren _ e)             = genBool env e
genBool env e
  | containsGeneratedMethodCall env e
                                    = genExp env tBool e
genBool env e                       = genExp env tBool e
  where t                           = typeOf env e

nargs                               :: PosArg -> Int
nargs PosNil                        = 0
nargs (PosArg _ p)                  = 1 + nargs p

instance Gen Elem where
    gen env (Elem e)                = gen env e

instance Gen Assoc where
    gen env (Assoc e1 e2)           = gen env primNEWTUPLE <> parens (text "2" <> comma <+> gen env e1 <> comma <+> gen env e2)

instance Gen Pattern where
    gen env (PVar _ n _)            = gen env n

instance Gen TSchema where
    gen env (TSchema _ _ t)         = gen env t

instance Gen TVar where
    gen env (TV k n)                = word

instance Gen TCon where
    gen env (TC n ts)               = gen env (unalias env n)

instance Gen Type where
    gen env (TVar _ v)              = gen env v
    gen env (TCon  _ c)             = gen env c
    gen env (TFun _ _ p _ t)        = gen env t <+> parens (text "*") <+> parens (gen env p)
    gen env (TTuple _ pos _)        = gen env qnTuple
    gen env (TOpt _ t)              = gen env t
    gen env (TNone _)               = gen env qnNoneType
    gen env (TWild _)               = word
    gen env (TRow _ _ _ t _ TNil{}) = gen env t
    gen env (TRow _ _ _ t _ r)      = gen env t <> comma <+> gen env r
    gen env (TNil _ _)              = empty
    gen env (TUnboxed _ t)          = text (unboxed_c_type t)

unboxed_c_type t
    | t == tFixed8 = "acton_vec8"
    | t == tInt = "int64_t"
    | t == tU64 = "uint64_t"
    | t == tI32 = "int32_t"
    | t == tU32 = "uint32_t"
    | t == tI16 = "int16_t"
    | t == tU16 = "uint16_t"
    | t == tI8  = "int8_t"
    | t == tU8  = "uint8_t"
    | t == tU1  = "uint8_t"  -- ????
    | t == tFloat = "double"
    | t == tBool  = "bool"
    -- void * as a typedef, so that a volatile local is a volatile pointer
    | t `elem` B.pointerTypes = "$WORD"
    | otherwise = error ("Internal error: trying to find unboxed type for " ++ show t)

class_id t
    | t == tInt = "I64_ID"
    | t == tU64 = "U64_ID"
    | t == tI32 = "I32_ID"
    | t == tU32 = "U32_ID"
    | t == tI16 = "I16_ID"
    | t == tU16 = "U16_ID"
    | t == tI8  = "I8_ID"
    | t == tU8  = "U8_ID"
    | t == tU1  = "U1_ID"
    | t == tFloat = "FLOAT_ID"
    | t == tBool = "BOOL_ID"
    | t `elem` B.pointerTypes = "CPTR_ID"
    | otherwise = error ("Internal error: trying to find class id for " ++ show t)
