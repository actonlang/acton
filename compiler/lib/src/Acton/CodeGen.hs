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

-- | What the Zig code of a module (Acton.CodeGenZig) is generated from: the
-- environment of a module's code, the layouts and calling conventions of its
-- classes and functions, and what can be known of an expression or a loop. It
-- also has the C that a build needs: the header of a module, which C
-- extensions and base include, the data of its embedded files and the root of
-- a program.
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
import Acton.Prim
import Acton.BuiltinCalls
import Acton.NameInfo
import Acton.Env
import Acton.QuickType
import Acton.Subst
import Acton.Embed (pathDigits)
import qualified Acton.Boxing as B
import qualified Acton.Specialise as Spec
import qualified Acton.LoopOpt as Loop
import qualified Acton.ZigSyntax as Zig
import Acton.LoopOpt (isNormalizedForIterator, RangeBounds(..))
import Control.Monad (foldM, guard)
import Control.Monad.State.Lazy
import Prelude hiding ((<>))
import System.FilePath.Posix
import Numeric
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.Char (intToDigit, isSpace, toUpper)
import Data.Int (Int64)
import Data.Word (Word8)

-- | The text of a module's C header, without the tag line that starts the
-- file (see 'tagged'), given the contents of its .ext.h, which it copies.
generateHeader                      :: Maybe String -> Acton.Env.Env0 -> Module -> String
generateHeader extHeader env m      = render $ hModule extHeader (moduleGenEnv env Map.empty m) m

-- | The environment that the code of module 'm' is generated in, with the
-- loop plans of the module.
moduleGenEnv                        :: Acton.Env.Env0 -> Loop.Plans -> Module -> GenEnv
moduleGenEnv env plans (Module m _ _ stmts)
                                    = shareClosureLayouts (classdefine stmts moduleEnv) stmts
  where moduleEnv                   = modX (genEnv $ setMod m env) $ \x -> x{loopPlansX = plans}

-- | The first line of each generated C file of a module starts with this tag:
-- of its .h, its .native.c and its data C file.  The text that 'tagged' is
-- given follows: the file's tag in hex, and in a build the stamp of the
-- compiler that wrote it.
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

-- A byte as an octal escape of three digits.
octalEscape                         :: Word8 -> String
octalEscape b                       = '\\' : [ intToDigit (fromIntegral (b `shiftR` s .&. 7)) | s <- [6, 3, 0] ]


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
                                                      marksX = [],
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
                                                      plainClassX = False, freshSelfX = Nothing, verifiedArraysX = Map.empty,
                                                      extHeaderX = False, extZigX = False,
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
                                           , marksX :: [Name] -- where in a function the code is, for Zig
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
                                           , verifiedArraysX :: Map.Map Name (Zig.Expr -> Zig.Expr) -- verified array element or matrix row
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

ret env                             = retX $ envX env

maybeOut env                        = maybeOutX $ envX env

localRep env n                      = lookup n (localRepX $ envX env)

maybeLocal env n                    = case localRep env n of
                                        Just ml@MaybeLocal{} -> Just ml
                                        _                    -> Nothing

rangeIter env n                     = case localRep env n of
                                        Just (RangeLocal _) -> True
                                        _                   -> False

arrayIter env n                     = case localRep env n of
                                        Just (ArrayIterLocal t) -> Just t
                                        _                       -> Nothing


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

-- Helpers ------------------------------------------------------------------------------------------

include                             :: GenEnv -> String -> ModName -> Doc
include env dir m                   = text "#include" <+> doubleQuotes (text (joinPath $ dir : modPath m) <> text ".h")

modNames (Import _ ms : is)         = [ m | ModuleItem m _ <- ms ] ++ modNames is
modNames (FromImport _ m _ : is)    = m : modNames is
modNames (FromImportAll _ m : is)   = m : modNames is
modNames []                         = []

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
-- box. A class holds it as a scalar, but as a pointer if one of its methods is
-- handwritten, and so it puts it between the two.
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

-- Whether every parameter is positional, with a type and no default
adapterPars (PosPar _ (Just _) Nothing rest) = adapterPars rest
adapterPars PosNIL                  = True
adapterPars _                       = False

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
sharedMethods SharedAction{}       = empty
sharedMethods _                    = text ".methods"
-- Share only the field walk, in capture order. Scalar IDs remain distinct even
-- when their C widths agree. Reference types and capture names may differ; the
-- generated code checks their actual offsets and widths before reusing an array.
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

-- The header declares the names of the module's source, which the C of an
-- extension and of base uses, or those that a deferred module selected: first
-- their structs, typedefs, prototypes and method tables, then their variables.
-- It leaves out the names that the passes made up, such as the lambda-lifted
-- closures, functions and continuations of the bodies and the witnesses of
-- top-level expressions. So an edit of a body that selects no other name
-- leaves the header as it is, and with it the objects of the C that includes
-- it.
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
                                      hSuite 1 env1 stmts $+$ hSuite 2 env1 stmts $+$
                                      text "void" <+> genTopName env initKW <+> parens empty <> semi
  where env1                        = classdefine stmts env
        inlineDefs
          | Just body <- extHeader, hasNotImpl stmts = vcat (map text (lines body))
          | otherwise                                = empty

hSuite phase env []                 = empty
hSuite phase env (s:ss)             = hStmt phase env s $+$ hSuite phase (gdefine (envOf s) env) ss

hStmt 1 env (Decl _ ds)             = vmap (declstub env1) ds' $+$
                                      vmap (typedef env1) ds' $+$
                                      vmap (decl env1) ds' $+$
                                      vmap (methstub env1) ds'
  where env1                        = gdefine (envOf ds) env
        ds'                         = filter (not . isInternal . dname') ds
hStmt 2 env s                       = vcat [ text "extern" <+> genTypeDecl env n t <+> genTopName env n <> semi | (n,NVar t) <- envOf s, not (isInternal n) ]
hStmt _ env s                       = empty

declstub env Class{dname=n}         = text "struct" <+> genTopName env n <> semi
declstub env Def{}                  = empty
declstub env Typedef{}              = empty

typedef env Class{dname=n}          = text "typedef struct" <+> genTopName env n <+> char '*' <> genTopName env n <> semi
typedef env Def{}                   = empty
typedef env Typedef{}               = empty

decl env (Class _ n q a b _ ddoc)   = (text "struct" <+> classname env n <+> char '{') $+$
                                      nest 4 (vcat $ stdprefix env ++ initdef : serialize env tc : deserialize env tc : meths) $+$
                                      char '}' <> semi $+$
                                      optionalFields $+$ inst_struct
  where tc                          = TC (NoQ n) [ tVar v | QBind v _ <- q ]
        initdef : meths             = fields (setInClass env) tc
        (optionalFields,properties,gcFields) = optionalFieldDecls env n a (memberProps env n) (nativeLayout b) property
        property i t
          | i == name "_exception_show", isExceptionClass env tc
                                    = text "_Atomic(B_value)" <+> gen env i
          | otherwise               = varsig env i t
        inst_struct | handwrittenStruct env n b
                                    = empty
                    | otherwise     = (text "struct" <+> genTopName env n <+> char '{') $+$
                                      nest 4 (classlink env n $+$ vcat properties) $+$
                                      char '}' <> semi $+$
                                      gcFieldMacros env n gcFields
decl env (Def _ n q p _ (Just t) _ _ fx ddoc)
                                    = repType env (exposeMsg fx t) <+> genTopName env n <+> parens (repParams env $ prowOf p) <> semi
decl env Typedef{}                  = empty

methstub env (Class _ n q a b _ ddoc)
                                    = text "extern" <+> text "struct" <+> classname env n <+> methodtable env n <> semi $+$
                                      constub env t n r b $+$
                                      vcat [ methodDefStub env1 d{ dname = methodname n (dname d) } | Decl _ ds <- b', d@Def{} <- ds ]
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

-- The instance struct of a class is written by hand when its __init__ is
-- NotImplemented, or when its body is NotImplemented and its __init__ is
-- abstract, as Msg's is: in base/builtin for a class of __builtin__, else in
-- the .ext.zig of its module
handwrittenStruct env n b           = any hasNotImpl [ b' | Decl _ ds <- b, Def{dname=n',dbody=b'} <- ds, n' == initKW ] ||
                                      notImplBody b && initKW `elem` abstractAttrs env (NoQ n)

-- A class with a handwritten method keeps its optional scalars boxed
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

funsig2 :: GenEnv -> Maybe Name -> Type -> Doc
funsig2 env mbn ft@(TFun _ fx p _ t)
  | maybe False (`isMaybeOutFunction` ft) mbn
                                    = boolType <+> parens (char '*' <> maybe empty (gen env) mbn) <+> parens (maybeOutArgs env p)
  | otherwise                       = repType env (exposeMsg fx t) <+> parens (char '*' <> maybe empty (gen env) mbn) <+> parens (repParams env p)

methsig2 :: GenEnv -> TCon -> Maybe Name -> Type -> Doc
methsig2 env c mbn ft               = methsig2Name env c mbn mbn ft

methsig2Name :: GenEnv -> TCon -> Maybe Name -> Maybe Name -> Type -> Doc
methsig2Name env c slot mbn ft@(TFun _ fx p _ t)
  | maybe False (`isMaybeOutFunction` ft) slot
                                    = boolType <+> parens (char '*' <> maybe empty (gen env) mbn) <+> parens (maybeOutArgs env (posRow (tCon c) p))
  | otherwise                       = repType env (exposeMsg fx t) <+> parens (char '*' <> maybe empty (gen env) mbn) <+> parens (repParams env (posRow (tCon c) p))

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
                                      text "#define" <+> gcName env (NoQ n) "GCKIND" <+>
                                        text "ACTON_GC_KIND" <> parens (instStruct env n <> comma <+> gcFieldsName env (NoQ n))
  where defineLines d []            = text "#define" <+> d
        defineLines d ls            = text "#define" <+> d <+> char '\\' $+$
                                      nest 4 (vcat (map (<+> char '\\') (init ls) ++ [last ls]))

-- Stores the descriptor of the objects of the class of method table table,
-- whose instance struct and field list are struct and fields, into the table
gcDescribe table struct fields      = text "ACTON_GC_DESCRIBE" <> parens (table <> comma <+> struct <> comma <+> fields) <> semi

gcName env q s                      = gen env (unalias env q) <> text ("G_" ++ s)

gcFieldsName env q                  = gcName env q "GCFIELDS"

instStruct env n                    = text "struct" <+> genTopName env n

methodtable env n                   = methodtable' env (NoQ n)

methodtable' env n                  = closureDescriptor env n <>
                                      maybe empty (sharedMethods . fst) (sharedClosureSpec env n)

tableName (GName m n)               = GName m (Derived n suffixMethods)
tableName n                         = error ("#### tableName " ++ show n)

witName (GName m n)                 = GName m (Derived n suffixWitness)
witName n                           = error ("#### witName " ++ show n)

newcon env n                        = gen env (conName $ gname env n)

conName (GName m n)                 = GName m (Derived n suffixNew)

classKW                             = primKW "class"
classnameKW                         = primKW "name"
gcdescrKW                           = primKW "GCdescr"
classidKW                           = primKW "class_id"
superclassKW                        = primKW "superclass"
componentsKW                        = name "components"

primROOT                            = gPrim "ROOT"
primROOTINIT                        = gPrim "ROOTINIT"

tSerialstate                        = tCon $ TC (GName mPrim (name "Serial$state")) []
-- Implementation -----------------------------------------------------------------------------------

-- The parameters p of definition n, of type t, in its prototype
genPosPar env n d t p               = commaSep id (args ++ [ maybeOutParam | isMaybeOutFunction n t ])
  where args
          | not (contextIs env CtxClass) || d == Static
                                    = typed p (posrow t)
          | isInit n                = declared p
          | PosPar x (Just t') _ r <- p
                                    = param x t' : if r == PosNIL then [] else typed r (posrow t)
          | otherwise               = []
        param x t'                  = genTypeDecl env x t' <+> gen env x
        -- each with the type that it declares
        declared (PosPar x (Just t') _ r)
                                    = param x t' : declared r
        declared _                  = []
        -- each raw if its type in t is
        typed (PosPar x (Just t') Nothing r) (TRow _ _ _ t'' _ tl)
                                    = settype env (raw t'') t' <+> gen env x : typed r tl
        typed PosNIL TNil{}         = []
        typed r TVar{}              = declared r
        typed r t'                  = error ("Internal error CodeGen.genPosPar: n = " ++ show n ++ ", p = " ++ show r ++ ", t = " ++ show t')
        raw TUnboxed{}              = True
        raw _                       = False
        isInit (Derived _ m)        = m == initKW
        isInit m                    = m == initKW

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

-- Emit module-global init as helpers of <= globalsPerChunk statements, returning
-- (definitions, in-order calls). At -O0 each temporary gets its own never-reused
-- stack slot, so one function over a generated module's tens of thousands of
-- globals (e.g. YANG) builds a multi-MB frame that overflows the startup stack.
-- Sound because each statement is self-contained: it writes a global, and later
-- statements read that global, not a local.
globalsPerChunk                     = 250 :: Int

initFlag                            = name "done$"

methodname c n                      = Derived c n

class Gen a where
    gen                             :: GenEnv -> a -> Doc

instance (Gen a) => Gen (Maybe a) where
    gen env x                       = maybe empty (gen env) x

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

rangeStorageName n                  = Derived n (globalName "range_storage")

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

maybeLocalVar env (Var _ (NoQ n))
  | Just ml <- maybeLocal env n     = Just (n, ml)
maybeLocalVar env (Call _ f (PosArg e PosNil) KwdNil)
  | isCastToJust env f              = maybeLocalVar env e
maybeLocalVar env (Paren _ e)       = maybeLocalVar env e
maybeLocalVar env (Box _ e)         = maybeLocalVar env e
maybeLocalVar env (UnBox _ e)       = maybeLocalVar env e
maybeLocalVar _ _                   = Nothing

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

-- Whether an expression is the private iterator of a loop over a known
-- builtin list, whose __next__ needs no dispatch
isListIterator env (Var _ (NoQ n))  = lookup n (stackIteratorsX $ envX env) == Just listIteratorSpec
isListIterator _ _                  = False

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
        inits                       = [ p | p@(i,_) <- candidates, i `elem` map fst (declaredProps env n) ]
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

optionalReceiverClass env e
  | TCon _ (TC q _) <- typeOf env e,
    not (isClosureName (noq q)),
    GName m _ <- unalias env q, m /= mPrim = Just q
  | otherwise                       = Nothing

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

genTypeDecl env n t                 = maybe (storageType env t) optionalType
                                        (Map.lookup n $ optionalLocalsX (envX env) `Map.union` optionalParamsX (envX env))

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

-- Helpers for choosing the C representation at call boundaries.
--
-- Boxing decides where Acton values are represented raw in the IR, but CodeGen
-- still has to match the C ABI of the callee.  The predicates below describe
-- the representation generated by an expression, not just its Acton type.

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

safeIntegralCast srcSigned srcBits dstSigned dstBits
  | srcSigned == dstSigned          = srcBits <= dstBits
  | not srcSigned && dstSigned      = srcBits < dstBits
  | otherwise                       = False

isExceptionClass env tc            = any ((== qnBaseException) . unalias env . tcname . snd) (findAncestry env tc)

comma' x                            = if isEmpty x then empty else comma <+> x

-- NOTE: all method references are eta-expanded by the lambda-lifter at this point, so n cannot be a method (i.e., require methodtable lookup) here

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

-- Types in C ---------------------------------------------------------------------------------------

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

numericListLiteral :: Type -> Expr -> Maybe Type
numericListLiteral t List{} | t == tList tInt = Just tInt
                            | t == tList tFloat = Just tFloat
numericListLiteral _ _ = Nothing
