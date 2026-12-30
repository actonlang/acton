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

{-# LANGUAGE MultiParamTypeClasses, FlexibleInstances, FlexibleContexts #-}

-- | Zig code for a module: a Zig file with its definitions, which the build
-- compiles on its own, and a declaration file (.h.zig) with the types and
-- the symbols that the Zig files of other modules use.
--
-- A name of module m is a name in the Zig namespace of m: bare in the file
-- of m and B.x for x of __builtin__. Elsewhere it is x in a namespace with the
-- last name of m, as in Acton code that imports m, but written D.@"m".x until
-- importModules gives the namespaces their names. The runtime is the
-- namespace rt, base/rt.zig. The names that link the objects are those of
-- the C backend (symbol), and appear only where a definition is exported
-- and a declaration links to it. Layouts and calling conventions are C's,
-- which base and the C backend share.
module Acton.CodeGenZig where

import qualified Data.List
import qualified Data.HashSet as HashSet
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Maybe (fromJust, fromMaybe, isJust, isNothing)
import Data.Int (Int64)
import Data.Word (Word8)
import Numeric (showHex)
import qualified Acton.Env
import Utils
import Pretty
import Acton.Syntax
import Acton.Names
import Acton.Builtin
import Acton.BuiltinCalls
import Acton.Printer
import Acton.Prim
import Acton.NameInfo
import Acton.Env
import Acton.QuickType
import Acton.Subst
import Acton.Embed (embedExprs)
import Acton.ExtSource (ExtLang(..))
import qualified Acton.Boxing as B
import qualified Acton.CodeGen as CG
import qualified Acton.Specialise as Spec
import Acton.ZigTidy (tidy, plainNames, importModules, zigKeywords, zigPrimitive)
import Acton.LoopOpt (isNormalizedForIterator, RangeBounds(..))
import qualified Acton.LoopOpt as Loop
import qualified Acton.ZigGen as Kernel
import Control.Monad (foldM, guard)
import Control.Monad.State.Strict (State, get, modify, put, runState)
import Acton.CodeGen ( GenEnv, genEnv, gdefine, ldefine, classdefine, setRet, ret,
                       isGlobal, isDefined, excludeDefined, localDefined,
                       modNames, exposeMsg, exposeMsg', methodname, tableName, witName, conName,
                       qnSuperClass, classKW, classnameKW, superclassKW, componentsKW,
                       initFlag, mkCident, unCreserved, class_id,
                       boxedRepType, isUnboxedRep, unboxedVar, unboxedField,
                       rawExpr, boxedExpr,
                       genCallableType, targetType,
                       staticWitnessName, formatLit, adjust,
                       gname )
import Prelude hiding ((<>))
import System.FilePath.Posix
import Data.Char (isDigit)

-- Entry point --------------------------------------------------------------------------------------

-- | The Zig file of a module, given the module with the plans for its loops.
generate                            :: Acton.Env.Env0 -> Bool -> ExtLang -> Spec.Plans -> Loop.Optimized -> String
generate env ext lang specialisations (Loop.Optimized m plans)
                                    = importModules True $ plainNames (const True) $ ownNamespace $ tidy $ render $ zModule env1 m
  where env1                        = modX (zigGenEnv env ext lang m) $ \x -> x{ CG.loopPlansX = plans, CG.specialisationsX = specialisations }

-- | The environment that module m is generated in. ext says whether the module
-- has an .ext.h, and lang is the language of its NotImplemented bodies.
zigGenEnv                           :: Acton.Env.Env0 -> Bool -> ExtLang -> Module -> GenEnv
zigGenEnv env ext lang m@(Module mn _ _ stmts)
                                    = modX (CG.moduleGenEnv env Map.empty m) $ \x -> x{ CG.extHeaderX = ext && lang == ExtC, CG.extZigX = lang == ExtZig && hasNotImpl stmts,
                                                                                                CG.topNamesX = names, CG.nativeX = native, CG.newactsX = newacts }
  where names                       = HashSet.fromList [ topName mn n | (n,_) <- envOf stmts ]
        native                      = HashSet.fromList [ n | Decl _ ds <- stmts, Class{dname=n,dbody=b} <- ds, CG.nativeLayout b ]
        newacts                     = Map.fromList [ (c,d) | Decl _ ds <- stmts, d@Def{dname=Derived c s} <- ds, s == suffixNewact ]

-- The name of the file's own namespace, for a name that a class in it hides,
-- goes where nothing uses it
ownNamespace                        :: String -> String
ownNamespace src
  | any (Data.List.isInfixOf "@\"$module\".") ls = src
  | otherwise                       = unlines (filter (not . Data.List.isPrefixOf "const @\"$module\" =") ls)
  where ls                          = lines src

-- | The text at the start of the first line of a generated Zig file, which
-- its tag follows.
zigHashTag                          :: String
zigHashTag                          = "// Acton impl hash:"

-- | The text of a generated Zig file: its tag line, then its body.
tagged                              :: String -> String -> String
tagged tag body                     = zigHashTag ++ " " ++ tag ++ "\n" ++ body

-- Whether the module's own Zig (ext, its .ext.zig) has its NotImplemented bodies
extZig env                          = CG.extZigX (envX env)

-- Whether base's C defines class n of __builtin__, whose body is b. The
-- layout of a class of another module comes from Acton or from the module's
-- own Zig, never from C.
definedInC env n b                  = inBuiltin env && CG.definedInC env n b

-- Whether the module's own Zig has the instance struct of class n
definedInExt env n b                = extZig env && CG.definedInC env n b

-- | The native C of a module: its C extension, which Zig calls, and for
-- __builtin__ the C files of base.
generateNative                     :: Acton.Env.Env0 -> Bool -> ExtLang -> FilePath -> Module -> String
generateNative env0 ext lang srcbase (Module m _ _ stmts)
  | not (inBuiltin env || hasNotImpl stmts && lang == ExtC) = ""
  | otherwise                       = render $ (if inBuiltin env then text "#include \"builtin/builtin.c\"" else empty) $+$
                                      text "#include \"rts/common.h\"" $+$
                                      (if inBuiltin env then CG.include env "" m else
                                        CG.include env "out/types" m) $+$
                                      (if hasNotImpl stmts then text "#include" <+> doubleQuotes (text srcbase <> text ".ext.c") else empty) $+$
                                      -- Zig defines the tables of closure classes, whose
                                      -- structs only the module's Zig has.
                                      vcat [ text "struct" <+> CG.classname env n <+> CG.methodtable env n <> semi
                                           | inBuiltin env, Decl _ ds <- stmts, Class{dname=n} <- ds, not (CG.isClosureName n) ] $+$
                                      vcat [ nativeDescribe env n | Decl _ ds <- stmts, Class _ n _ _ b _ _ <- ds, definedInC env n b ] $+$
                                      (if ext then CG.extCopies env stmts else empty)
  where env                         = classdefine stmts $ genEnv $ setMod m env0

-- The function of the native C of __builtin__ that stores the descriptor of the
-- objects of class c, whose instance struct C has, into its class struct, as
-- ACTON_GC_DESCRIBE does in the initialization of a C module
nativeDescribeName c               = CG.methodname c (name "$GCdescribe")

nativeDescribe env n                = text "void" <+> CG.genTopName env (nativeDescribeName n) <> text "(void) {" $+$
                                      nest 4 (CG.gcDescribe (char '&' <> CG.methodtable env n) (CG.instStruct env n) (CG.gcFieldsName env (NoQ n))) $+$
                                      char '}'

-- Strip representation wrappers off an expression (to recognize prim calls)
pushUnwrap (UnBox _ e)              = pushUnwrap e
pushUnwrap (Box _ e)                = pushUnwrap e
pushUnwrap (Paren _ e)              = pushUnwrap e
pushUnwrap e                        = e

-- True when a suite contains a synchronous try form (an If with a $PUSH
-- condition) at any statement depth.
hasSyncTry ss                       = any sT ss
  where sT (If _ bs els)            = any bT bs || hasSyncTry els
        sT (While _ _ b els)        = hasSyncTry b || hasSyncTry els
        sT _                        = False
        bT (Branch e b)             = isPUSH (pushUnwrap e) || hasSyncTry b

-- True when the body of such a try has a return
tryReturns ss                       = any sT ss
  where sT (If _ bs els)            = any bT bs || tryReturns els
        sT (While _ _ b els)        = tryReturns b || tryReturns els
        sT _                        = False
        bT (Branch e b)
          | isPUSH (pushUnwrap e)   = any returns b
          | otherwise               = tryReturns b

-- Name rendering -----------------------------------------------------------------------------------

-- The C symbol name is computed exactly as in Acton.CodeGen (mkCident +
-- unCreserved); Zig-side we additionally quote identifiers that Zig cannot
-- spell bare (Zig keywords, $-characters, leading digits).
zident                              :: String -> Doc
zident s
  | needsQuote                      = text ("@\"" ++ s ++ "\"")
  | otherwise                       = text s
  where needsQuote                  = s `Set.member` zigKeywords || any (== '$') s || leadingDigit s || s == "_"
        leadingDigit (c:_)          = isDigit c
        leadingDigit []             = True

-- The names that a Zig file imports
zigImports                          = ["std", "rt", "B", "D", "ext"]

-- The name of a field, or of a local variable before genLocal
cnameStr                            :: Name -> String
cnameStr nm                         = unCreserved $ mkCident $ nstr nm

-- The symbol of a qualified name, the name that C gives it
cqnameStr                           :: GenEnv -> QName -> String
cqnameStr env (GName m n)
  | m == mPrim                      = '$' : nstr n
  | m == mBuiltin                   = "B_" ++ nstr n
  | otherwise                       = cmodStr m ++ "Q_" ++ mkCident (nstr n)
cqnameStr env (NoQ n)               = cnameStr n
cqnameStr env n@QName{}             = cqnameStr env (unalias env n)

cmodStr (ModName ns)                = concat $ Data.List.intersperse "Q_" $ map cnameStr ns

-- The symbol of name n of the module
symbol env n                        = cqnameStr env (gname env n)

-- Name n of module m in the Zig namespace of m
topName m n
  | m == mPrim, nstr n == "Serial$state"
                                    = "State"
  | m == mPrim || m == mBuiltin     = nstr n
  | s `elem` zigImports             = s ++ "$"
  | otherwise                       = s
  where s                           = mkCident (nstr n)

isOwn env m                         = thismod env == Just m

-- The declaration of a qualified name of a module: a type, a function, a
-- pointer to a methods table or, outside its module, to a variable
declRef env qn
  | Just (c@(GName m n), s) <- memberOf env qn
                                    = if isOwn env m && inStructOf env n && s `elem` ["Class","methods"] && not (s `HashSet.member` CG.topNamesX (envX env))
                                      then text s else declRef env c <> dot <> declName s
declRef env qn                      = case unalias env qn of
                                        GName m n
                                          | isOwn env m, topName m n `HashSet.member` structNames env
                                                        -> zident "$module" <> dot <> declName (topName m n)
                                          | isOwn env m, zigPrimitive (topName m n)
                                                        -> text ("@\"" ++ topName m n ++ "\"")
                                          | isOwn env m -> zident (topName m n)
                                          | otherwise   -> namespace m <> zident (topName m n)
                                        qn'             -> zident (cqnameStr env qn')

-- A name that a declaration takes: Zig has primitive names only quoted
declName s
  | zigPrimitive s                  = text ("@\"" ++ s ++ "\"")
  | otherwise                       = zident s

-- The struct of a class holds what belongs to the class: its methods, the
-- struct of its methods table, that table and its constructor. This gives the
-- class of such a name and the name in the struct. The closures of the runtime's
-- families have theirs beside the struct, with the names of C.
memberOf                            :: GenEnv -> QName -> Maybe (QName, String)
memberOf env qn                     = case unalias env qn of
                                        GName m (Derived c x)
                                          | m /= mPrim,
                                            isClass (GName m c), not (isClass (GName m (Derived c x))),
                                            x `elem` added || hasAttr env (TC (GName m c) []) x,
                                            isNothing (CG.sharedClosureSpec env (if isOwn env m then NoQ c else GName m c))
                                                    -> Just (GName m c, memberName env (GName m c) x)
                                        _           -> Nothing
  where isClass (GName m n)         = any class' ((lookupModuleInfo m env >>= \mi -> moduleLookupName mi n) : [ lookupName n env | isOwn env m ])
        isClass _                   = False
        class' (Just NClass{})      = True
        class' _                    = False
        added                       = [ suffixClass, suffixMethods, suffixNew, suffixNewact, suffixWitness, serializeKW, deserializeKW, attr_finalizer,
                                        closureFields, closureLayout, ownLayout ]

-- The name that x of class c has in the struct of c. What the compiler adds to
-- a class takes a name that none of its attributes has.
memberName env c x
  | x == suffixClass                = free "Class"
  | x == suffixMethods              = free "methods"
  | x == suffixNew                  = free "new"
  | x == suffixNewact               = free "newact"
  | x == suffixWitness              = free "witness"
  | x == ownLayout                  = free "own_layout"
  | s `elem` zigImports             = free (s ++ "_")
  | otherwise                       = s
  where s                           = mkCident (nstr x)
        free s                      = head [ s' | s' <- iterate (++ "_") s, not (hasAttr env (TC c []) (name s')) ]

closureFields                       = name "fields"
closureLayout                       = name "layout"

-- Marks the struct of a class whose objects have the struct of an .ext.zig
ownLayout                           = name "own_layout"

-- The name that a definition of the module gets, in the struct of its class
-- if it has one
defName env n                       = case memberOf env (gname env n) of
                                        Just (_, s) -> declName s
                                        Nothing     -> genTopName env n

-- Whether the struct of class n of the module holds what belongs to the class
nested env n                        = isJust (memberOf env (gname env (Derived n suffixMethods)))

-- Inside the struct of class n, whose names no local variable may take
inStruct env n ds                   = modX env $ \x -> x{ CG.structX = Just (n, HashSet.fromList (map (memberName env (gname env n)) members ++
                                                                                                   (if inBuiltin env then map fst (workersOf env n) else []))) }
  where members                     = [ suffixClass, suffixMethods, suffixNew, suffixNewact, suffixWitness, serializeKW, deserializeKW, attr_finalizer ] ++ map dname ds

inStructOf env n                    = fmap fst (CG.structX (envX env)) == Just n
structNames env                     = maybe HashSet.empty snd (CG.structX (envX env))

namespace m
  | m == mPrim                      = text "rt."
  | m == mBuiltin                   = text "B."
  | otherwise                       = text ("D.@\"" ++ modNameToString m ++ "\".")

-- What the runtime calls s, a C name of the runtime or of the builtin module
rtn                                 :: String -> Doc
rtn s                               = text "rt." <> zident (case s of
                                                              '$':s'     -> s'
                                                              'B':'_':s' -> s'
                                                              _          -> s)

-- What the builtin module calls s, its C name
btn                                 :: GenEnv -> String -> Doc
btn env s
  | t : _ <- [ t | t <- nativeClasses, s == "B_" ++ t ++ "G_new" ]
                                    = declRef env (GName mBuiltin (Derived (name t) suffixNew))
  | Just (t, m) <- workerMember env s
                                    = declRef env (GName mBuiltin (name t)) <> dot <> declName m
  | otherwise                       = declRef env (GName mBuiltin (name (drop 2 s)))

-- A name that the passes made up, which the module's header leaves out, or
-- a name derived from one
madeUp (Derived n _)                = madeUp n
madeUp n                            = isInternal n

class Gen a where
    gen                             :: GenEnv -> a -> Doc

instance (Gen a) => Gen (Maybe a) where
    gen env x                       = maybe empty (gen env) x

instance Gen QName where
    gen env (NoQ n)                 = gen env n
    gen env qn                      = globalRef env qn

instance Gen Name where
    gen env nm                      = zident (cnameStr nm)

-- The value of a module-level name: outside its module, a variable is known
-- by its address
globalRef env qn
  | GName m _ <- unalias env qn, not (isOwn env m), isVar
                                    = declRef env qn <> text ".*"
  | otherwise                       = declRef env qn
  where isVar                       = case nameInfo env qn of
                                        Just NVar{}  -> True
                                        Just NSVar{} -> True
                                        _            -> False

-- What the environment knows of a name, but for the names of the methods that
-- calls reach directly, which it does not hold
nameInfo env qn                     = case qn of
                                        GName _ Derived{} -> Nothing
                                        QName _ Derived{} -> Nothing
                                        _                 -> tryQName qn env

genTopName env n                    = declRef env (gname env n)

genQName env (NoQ n)
  | isGlobal env n                  = globalRef env (gname env n)
  | isAlias n env                   = globalRef env (gname env n)
  | isCaptured env n                = capRef env n
  | otherwise                       = genLocal env n
genQName env n                      = gen env n

-- The struct of class qn, or of the methods table of a class
zstructRef env qn                   = declRef env qn

-- The methods table of class n: tableVal as the operand of a field access,
-- tableRef its address. The closures of a runtime family have a descriptor
-- that holds the table.
tableVal env n                      = declRef env (tableName $ unalias env n) <>
                                      maybe empty (CG.sharedMethods . fst) (CG.sharedClosureSpec env n)

tableRef env n                      = tableAddr env n <> maybe empty (CG.sharedMethods . fst) (CG.sharedClosureSpec env n)

tableAddr env n
  | tableIsPointer env n            = declRef env (tableName $ unalias env n)
  | otherwise                       = char '&' <> declRef env (tableName $ unalias env n)

-- Outside its module a table is known by its address, and so are those of
-- the classes of the builtin module, which C defines
tableIsPointer env n                = case unalias env n of
                                        GName m c -> not (isOwn env m) || m == mBuiltin && not (CG.isClosureName c)
                                        _         -> False

methodtable env n                   = tableVal env (NoQ n)
methodtable' env n                  = tableVal env n

staticwitness env n                 = declRef env (witName (unalias env n)) <> text ".*"

newcon' env n                       = declRef env (conName (unalias env n))

serializeSup env c                  = tableVal env c <> dot <> gen env serializeKW
deserializeSup env c                = tableVal env c <> dot <> gen env deserializeKW

-- Rendering context, smuggled through the (otherwise unused) volVarsX field
-- of the shared CodeGen env.  The list holds marker names plus the names of
-- variables captured by the innermost lifted try-body:
--   $blk   one per nested block expression / lifted body (unique labels)
--   $loop  one per while loop entered (scoped per lifted body)
--   $infn  set while generating a function body (return statements legal)
--   $body  boundary marker of a lifted sync-try body; the capture names of
--          that body sit immediately after it in the list
mBlk                                = name "$blk"
mLoop                               = name "$loop"
mInFn                               = name "$infn"
mBody                               = name "$body"
zmarkers                            = [mBlk, mLoop, mInFn, mBody]

-- Marks a captured name that the body has the value of, and not the address
byValue n                           = Derived n (name "$value")

vols env                            = CG.volVarsX (envX env)
pushV n env                         = CG.setVolVars (n : vols env) env

blkDepth env                        = length [ v | v <- vols env, v == mBlk ]
pushBlk env                         = pushV mBlk env
blkLabel env                        = "blk" ++ show (blkDepth env)
tmpN env                            = name ("$tmp" ++ show (blkDepth env))

-- Enter a lifted try-body capturing the given names
enterBody ns env                    = CG.setVolVars (mBlk : ns ++ [mBody] ++ vols env) env

inLiftedBody env                    = mBody `elem` vols env
inFn env                            = mInFn `elem` vols env

-- markers/captures visible inside the innermost lifted body (or the whole
-- function when not inside one)
volsHere env                        = takeWhile (/= mBody) (vols env)
loopsHere env                       = length [ v | v <- volsHere env, v == mLoop ]
capturedHere env                    = [ v | v <- volsHere env, v `notElem` zmarkers ]
isCaptured env n                    = n `elem` capturedHere env || byValue n `elem` capturedHere env

-- Reference to a captured variable inside a lifted body.  Nested lifted
-- bodies need distinct context/parameter names (Zig forbids shadowing), so
-- they are suffixed with the body nesting level.
bodyLevel env                       = length [ v | v <- vols env, v == mBody ]
zctxV env                           = zident ("$try" ++ show (bodyLevel env))
capRef env n
  | byValue n `elem` capturedHere env = zctxV env <> dot <> genLocal env n
  | otherwise                       = zctxV env <> dot <> genLocal env n <> text ".*"

-- A local variable takes no name that a declaration of the file or Zig has:
-- Zig has no shadowing, and quoting does not avoid it.
genLocal env n
  | s `HashSet.member` CG.topNamesX (envX env) || s `HashSet.member` structNames env || s `elem` zigImports || zigPrimitive s
                                    = zident ('$' : s)
  | otherwise                       = zident s
  where s                           = cnameStr n

-- Function parameters are renamed with a $par suffix and copied into mutable
-- locals in the prologue: Zig parameters are immutable and not addressable,
-- but Acton code may assign to them and lifted try-bodies capture by pointer.
parName n                           = zident (cnameStr n ++ "$par")
retSlot                             = name "$return"

-- Types ---------------------------------------------------------------------------------------------

word                                = text "rt.Word"

-- A reference to an object of struct d: null is None
refTo d                             = text "?*" <> d

instance Gen TSchema where
    gen env (TSchema _ _ t)         = gen env t

instance Gen TVar where
    gen env (TV k n)                = word

instance Gen TCon where
    gen env (TC n ts)               = genTypeName env n

-- A class is the reference to its objects, but for the types of the runtime
-- that are values
genTypeName env qn                  = case unalias env qn of
                                        GName m n
                                          | m == mPrim, nstr n == "R"     -> text "rt.R"
                                          | m == mPrim, nstr n == "Lock"  -> text "rt.Lock"
                                          | m == mPrim, nstr n == "int64" -> text "i64"
                                        _ -> refTo (zstructRef env qn)

instance Gen Type where
    gen env (TVar _ v)              = gen env v
    gen env (TCon  _ c)             = gen env c
    gen env t@TFun{}                = zFunPtrType env t
    gen env (TTuple _ pos _)        = refTo (text "rt.tuple")
    gen env (TOpt _ t)              = gen env t
    gen env (TNone _)               = refTo (text "rt.NoneType")
    gen env (TWild _)               = word
    gen env (TRow _ _ _ t _ TNil{})   = gen env t
    gen env (TRow _ _ _ t _ r)        = gen env t <> comma <+> gen env r
    gen env (TNil _ _)              = empty
    gen env (TUnboxed _ t)          = text (unboxed_zig_type t)

unboxed_zig_type t
    | t == tBool                    = "bool"
    | t == tInt                     = "i64"
    | t == tU64                     = "u64"
    | t == tI32                     = "i32"
    | t == tU32                     = "u32"
    | t == tI16                     = "i16"
    | t == tU16                     = "u16"
    | t == tI8                      = "i8"
    | t == tU8                      = "u8"
    | t == tU1                      = "u8"
    | t == tFloat                   = "f64"
    | t == tFixed8                  = "rt.vec8"
    | t `elem` B.pointerTypes       = "?*anyopaque"     -- cptr and ?cptr, as $WORD
    | otherwise                     = error ("Internal error: unboxed_zig_type: " ++ show t)

-- Function pointer types
zFunPtrType env (TFun _ fx p _ t)   = zFnType env (repParams env p) (exposeMsg fx t)
zFunPtrType env t                   = gen env t

zFnType env params rt               = text "?*const fn" <+> parens params <+> text "callconv(.c)" <+> gen env rt

-- Same, non-optional: used when casting a known-valid slot for calling.
zFnTypeNN env params rt             = text "*const fn" <+> parens params <+> text "callconv(.c)" <+> gen env rt

zFunPtrTypeNN env (TFun _ fx p _ t) = zFnTypeNN env (repParams env p) (exposeMsg fx t)
zFunPtrTypeNN env t                 = gen env t

repType env t                       = gen env t

repParams env (TNil _ _)            = empty
repParams env (TRow _ _ _ t _ r@TRow{})
                                    = repType env t <> comma <+> repParams env r
repParams env (TRow _ _ _ t _ TNil{}) = repType env t
repParams env (TRow _ _ _ t _ TVar{}) = repType env t
repParams env t@TVar{}              = gen env t
repParams env t                     = error ("codegenzig unexpected row: " ++ prstr t)

rawType env t
  | B.isUnboxable t'                = text (unboxed_zig_type t')
  | otherwise                       = repType env t
  where t'                          = boxedRepType t

settype env True t                  = rawType env t
settype env _ t                     = repType env t

storageType env t                   = rawType env t

-- The type of an attribute or class variable in a struct: its storageType,
-- but an array for FixedArray[8, float], as an extern struct holds no
-- vector. The vector has the layout of the array.
memberType env t
  | boxedRepType t == tFixed8       = text "[8]f64"
  | otherwise                       = storageType env t

-- Casts ----------------------------------------------------------------------------------------------

-- Every reference is a pointer to the struct of its class, and Zig converts
-- none of them to another by itself but to rt.Word. So a cast stands where
-- the class that an expression has in Zig is not the one that its context
-- takes.

-- The Zig type of the reference that gen gives for e, where it is certain
refType                             :: GenEnv -> Expr -> Maybe String
refType env (Paren _ e)             = refType env e
refType env e
  | rawExpr env e                   = Nothing
refType env (Var _ n)
  | isPrim (unalias env n)          = Nothing
  | NoQ v <- n, isJust (CG.maybeLocal env v)
                                    = Nothing
  | NoQ v <- n, not (isGlobal env v), Just t <- declaredType env v
                                    = if isRef t then Just t else Nothing
  | Just (NVar t) <- nameInfo env n = knownRef env t
refType env e@(Dot _ r n)
  | isJust (CG.maybeJustValueExpr env e) || isJust (sharedField env r n)
                                    = Nothing
  | Just (_, Just Property) <- fieldAttr env r n
                                    = knownRef env (typeOf env e)
refType env (Call _ (TApp _ (Var _ q) [_,t]) (PosArg _ PosNil) KwdNil)
  | q == primCAST                   = knownRef env t
refType env (Call _ (TApp _ (Var _ mk) _) _ KwdNil)
  | mk == primMkSet                 = Just (render (refTo (declRef env qnSetT)))
  | mk == primMkDict                = Just (render (refTo (declRef env qnDict)))
refType env (Call _ f _ KwdNil)
  | Var _ q <- CG.stripTApp f, isPrim (unalias env q),
    Just t <- lookup (nstr (noq q)) results
                                    = Just t
  where msg                         = render (refTo (btn env "B_Msg"))
        results                     = [ ("ASYNC",msg), ("AFTER",msg), ("AFTER_NOW",msg), ("COMPLETED",msg), ("CONSTCONT","?*rt.Cont"),
                                        ("ConstructionBegin", render (refTo (btn env "B_Actor"))) ]
refType env (Call _ (TApp _ (Var _ q) [t]) PosNil KwdNil)
  | q == primNEWACTOR               = knownRef env t
refType env e@(Call _ f _ KwdNil)
  | Var _ q <- CG.stripTApp f, not (isPrim q),
    Just NClass{} <- nameInfo env q = knownRef env (typeOf env e)
  | Var _ q <- CG.stripTApp f, isJust (builtinCallPrimitive q)
                                    = Nothing
  | CG.containsGeneratedMethodCall env e
                                    = Nothing
  | otherwise                       = callRef env f
refType env (Box t e)
  | B.isUnboxable t', boxedExpr env e, typeOf env e == t'
                                    = refType env e
  | B.isUnboxable t', t' /= tFixed8 = Just (render (refTo (boxType env t')))
  | t' == tFixed8                   = knownBoxed t'
  | boxedExpr env e                 = refType env e
  where t'                          = boxedRepType t
        knownBoxed                  = Just . render . gen env
refType env Strings{}               = Just (render (gen env tStr))
refType env BStrings{}              = Just (render (gen env tBytes))
refType env List{}                  = Just (render (refTo (declRef env qnList)))
refType env (Tuple _ _ KwdNil)      = Just (render (refTo (text "rt.tuple")))
refType _ _                         = Nothing

isPrim (GName m _)                  = m == mPrim
isPrim _                            = False

knownRef env t
  | B.isUnboxable (boxedRepType t)  = Nothing
  | otherwise                       = Just (render (gen env t))

-- The reference e, whatever its Zig type
genLoose                            :: GenEnv -> Expr -> Doc
genLoose env (Paren _ e)            = genLoose env e
genLoose env e@(Call _ (TApp _ (Var _ q) [_,t]) (PosArg x PosNil) KwdNil)
  | q == primCAST, not (isRaw t), not (rawExpr env x), notNone x
                                    = genLoose env x
  where isRaw TUnboxed{}            = True
        isRaw _                     = False
        notNone None{}              = False
        notNone _                   = True
genLoose env (Box t e)
  | B.isUnboxable (boxedRepType t), boxedExpr env e, typeOf env e == boxedRepType t
                                    = genLoose env e
genLoose env (Dot _ e n)
  | Just v <- CG.maybeJustValueExpr env (Dot NoLoc e n)
                                    = genMaybePayloadBoxed env v
  | Just i <- sharedField env e n   = genReceiver env e <> arrow <> text "refs" <> brackets (pretty i)
genLoose env (DotI _ e i)           = genReceiver env e <> text ".?.components()" <> brackets (pretty i)
genLoose env (Call _ f (PosArg e (PosArg ix PosNil)) KwdNil)
  | Var _ n <- CG.stripTApp f, n == primUGetItem, isNothing (builtinCallPrimitive n)
                                    = gen env n <> parens (zArgW env e <> comma <+> genRawExprAs env tInt ix)
genLoose env c@(Call _ f p KwdNil)
  | Var _ q <- CG.stripTApp f,
    Nothing <- CG.concatWorker q,
    Just w <- builtinCallPrimitive q
                                    = genBuiltinCall False env c w p
genLoose env e                      = gen env e

-- The reference e where the context gives its type, that of t
genInto                             :: GenEnv -> Type -> Expr -> Doc
genInto env t e                     = intoType env (render (gen env t)) e

intoType env t e
  | None{} <- e                     = text "null"
  | Call _ (TApp _ (Var _ q) [_,t']) (PosArg x PosNil) KwdNil <- e, q == primCAST, not (isUnboxedRep t'), not (rawExpr env x)
                                    = intoType env t x
  | Just t' <- refType env e, t' == t || t == "rt.Word"
                                    = gen env e
  | Paren _ e' <- e                 = intoType env t e'
  | t == "rt.Word", TFun{} <- typeOf env e
                                    = text "@ptrCast" <> parens (genLoose env e)
  | t == "rt.Word"                  = genLoose env e
  | otherwise                       = text "@ptrCast(@alignCast" <> parens (genLoose env e) <> text ")"

-- The reference e with the type of t
castTo                              :: GenEnv -> Type -> Expr -> Doc
castTo env t e
  | refType env e == Just t'        = gen env e
  | otherwise                       = text "@as" <> parens (text t' <> comma <+> intoType env t' e)
  where t'                          = render (gen env t)

-- A cast of a reference that is rendered already: @as(T, @ptrCast(@alignCast(e)))
zCastTo tdoc d                      = text "@as" <> parens (tdoc <> comma <+> text "@ptrCast" <> parens (text "@alignCast" <> parens d))

zCast env t d                       = zCastTo (gen env t) d

-- Function pointer cast for calling: non-optional fn pointer, called directly.
zCastFn tdoc d                      = text "@as" <> parens (tdoc <> comma <+> text "@ptrCast" <> parens d)

-- Cast a value to a rendered type that may be a raw scalar: where the C
-- backend relabels a raw value with a scalar cast, the Zig value already has
-- that type, so the cast is a no-op.
zCastVal tdoc d
  | render tdoc `elem` rawScalarTypes = d
  | otherwise                       = zCastTo tdoc d

rawScalarTypes                      = ["bool","i64","u64","i32","u32","i16","u16","i8","u8","f64","rt.vec8"]

-- Initial value for a global of the given type
zZero env t
  | t' == tBool                    = text "false"
  | B.isUnboxable t'                = text "0"
  | TUnboxed{} <- t                 = text "0"
  | otherwise                       = text "null"
  where t'                          = boxedRepType t

-- Module ---------------------------------------------------------------------------------------------

zModule env (Module m imps _ stmts) = text "const std = @import(\"std\");" $+$
                                      zImports env $+$
                                      zDecls False (CG.declEnv env stmts) stmts $+$
                                      (if inBuiltin env then zWorkers env stmts $+$ zSpecialWitnesses env else empty) $+$
                                      zEmbedDecls env m stmts $+$
                                      (if hasNotImpl stmts && not (extZig env) then text "extern fn" <+> zident (symbol env extInit) <> text "() callconv(.c) void;" else empty) $+$
                                      adapters $+$
                                      declModule env1 stmts $+$
                                      globalDefs $+$
                                      text "var" <+> genTopName env initFlag <> colon <+> text "c_int = 0;" $+$
                                      zExport env initFlag $+$
                                      (text "fn" <+> genTopName env initKW <> parens empty <+> text "callconv(.c) void" <+> char '{') $+$
                                      nest 4 (text "if" <+> parens (genTopName env initFlag <+> text "!= 0") <+> text "return;" $+$
                                              genTopName env initFlag <+> equals <+> text "1;" $+$
                                              callExtInit $+$
                                              initImports $+$
                                              initTables env1 stmts $+$
                                              globalCalls) $+$
                                      char '}' $+$
                                      zExport env initKW
  where initImports                 = vcat [ declRef env (GName m initKW) <> parens empty <> semi | m <- modNames imps ]
        extInit                     = name "__ext_init__"
        callExtInit
          | extZig env              = text "if (@hasDecl(ext, \"__ext_init__\")) ext.__ext_init__();"
          | hasNotImpl stmts        = zident (symbol env extInit) <> text "();"
          | otherwise               = empty
        env1                        = CG.moduleDeclEnv env m stmts
        (globalDefs, globalCalls)   = initGlobalChunks env1 stmts
        -- The methods of closures that share one implementation.
        adapters                    = vcat [ declFunction (setInClass (defineTVars q env1)) helper adapter
                                           | (helper,q,adapter) <- CG.closureAdapterDefsX (envX env1) ]

-- The namespaces that a Zig file names (zigImports). importModules imports the
-- modules that it finds in D.
zImports env                        = text "const" <+> zident "$module" <+> text "= @This();" $+$
                                      text "const rt = @import(\"acton_zig\").rt;" $+$
                                      (if inBuiltin env then empty else
                                        text "const D = @import(\"acton_decls\");" $+$
                                        text "const B = D.@\"__builtin__\";") $+$
                                      (if extZig env then text "pub const ext = @import(\"ext\");" else empty)

-- Gives definition n of the module its symbol
zExport env n                       = text "comptime { @export(&" <> genTopName (modX env $ \x -> x{ CG.structX = Nothing }) n <> text ", .{ .name =" <+> doubleQuotes (text (symbol env n)) <+> text "}); }"

-- A definition of another object, of type t, by its symbol
zExtern env n t                     = text "@extern" <> parens (t <> comma <+> text ".{ .name =" <+> doubleQuotes (text (symbol env n)) <+> text "}")

-- The arrays of the module's data C file that its embed expressions name
zEmbedDecls env m stmts             = vcat [ text "const" <+> zident symbol <+> equals <+> text "@extern(*const" <+> brackets (pretty size) <> text "u8, .{ .name =" <+> doubleQuotes (text symbol) <+> text "});"
                                           | (p,size) <- Data.List.nub [ (p,size) | Embed _ p (Just (size,_)) <- embedExprs stmts, size > 0 ], let symbol = render (CG.embedName env m p) ]

-- Declaration files -----------------------------------------------------------------------------------

-- | What the Zig files of other modules use of module m: its types, and the
-- functions, methods tables and variables of its source, by their symbols
generateDecls                       :: Acton.Env.Env0 -> Bool -> ExtLang -> Module -> String
generateDecls env ext lang m        = importModules False $ plainNames (== "@\"$module\"") $ ownNamespace $ render $ zDeclFile (zigGenEnv env ext lang m) m

zDeclFile env (Module m _ _ stmts)  = zImports env $+$
                                      zDecls True (CG.declEnv env stmts) stmts $+$
                                      (if inBuiltin env then zWorkers env stmts $+$ zSpecialWitnesses env else empty) $+$
                                      text "pub const" <+> genTopName env initKW <+> equals <+> zExtern env initKW (text "*const fn () callconv(.c) void") <> semi

-- The types of the classes of stmts and, in a declaration file (decl), the
-- functions, methods tables and variables of the names of the source. The Zig
-- file defines those, and its declaration file leaves out the names that the
-- passes made up.
zDecls decl env []                  = empty
zDecls decl env (s : ss)            = zDeclStmt decl env s $+$ zDecls decl (gdefine (envOf s) env) ss

zDeclStmt decl env (Decl _ ds)      = vcat [ zDecl decl env1 d | d <- ds, not (decl && madeUp (dname' d)) ]
  where env1                        = gdefine (envOf ds) env
zDeclStmt True env s                = vcat [ text "pub const" <+> genTopName env n <+> equals <+> zExtern env n (char '*' <> storageType env t) <> semi
                                           | (n,NVar t) <- envOf s, not (madeUp n) ]
zDeclStmt False _ _                 = empty

zDecl decl env (Class _ n q as b _ _)
  | Just spec <- CG.sharedClosureSpec env (NoQ n)
                                    = public <+> genTopName env n <+> equals <+> rtn (render (CG.sharedPayload spec)) <> semi
  | nested env n                    = if decl then zStruct env public n q as b members (\env -> zTableStruct env public n q $+$ witness env $+$ externs env $+$
                                                                                               maybe empty (zFunction env) (newactOf env n)) else empty
  | otherwise                       = empty
  where public                      = if decl then text "pub const" else text "const"
        members                     = [ d | Decl _ ds <- b, d@Def{} <- ds ]
        tc                          = TC (NoQ n) (map tVar $ qbound q)
        -- The one object of a builtin witness class whose constructor takes
        -- no arguments, which base defines
        witness env
          | inBuiltin env           = public <+> defName env w <+> equals <+> zExtern env w (text "**" <> genTopName env n) <> semi
          | otherwise               = empty
          where w                   = Derived n suffixWitness
        externs env                 = text "pub const" <+> defName env t <+> equals <+> zExtern env t (char '*' <> genTopName env (Derived n suffixClass)) <> semi $+$
                                      zConstructor env public n b $+$
                                      vcat [ zFunDecl (setInClass (defineTVars q env)) (methodname n (dname d)) d{ dname = methodname n (dname d) }
                                           | Decl _ ds <- vsubst [(tvSelf, tCon tc)] b, d@Def{} <- ds,
                                             not (CG.isClosureName n) || CG.emitClosureMethod env n (dname d) ]
          where t                   = Derived n suffixMethods
zDecl True env d@Def{}
  | Derived c _ <- dname d, nested env c
                                    = empty
  | otherwise                       = zFunction env d
zDecl _ _ _                         = empty

-- Function d of the module, which another object defines
zFunction env d                     = text "pub const" <+> defName env (dname d) <+> equals <+>
                                      zExtern env source (text "*const fn" <+> parens (repParams env (prowOf (pos d))) <+> text "callconv(.c)" <+>
                                                          repType env (exposeMsg (dfx d) (fromJust (ann d)))) <> semi
  where source | extCopied env d    = CG.extCopyName (dname d)
               | otherwise          = dname d

-- The function that makes an actor of class n, if n is an actor's
newactOf env n                      = Map.lookup n (CG.newactsX (envX env))

-- The struct of the objects of class n, which holds what belongs to the class
-- after its fields: those of its attributes in Acton. The struct of a class
-- whose __init__ is in the .ext.zig of the module is there. It starts with the
-- same fields and may have more, which generated code does not know of.
zStruct env public n q as b defs members
  | CG.definedInC env n b, not (inBuiltin env), not (extZig env)
                                    = public <+> genTopName env n <+> equals <+>
                                      text ("@compileError(\"the layout of class " ++ nstr n ++ " is written in C: with --zig-codegen it belongs in Zig, in the .ext.zig of its module\");")
  | not (definedInC env n b)        = public <+> genTopName env n <+> equals <+> text "extern struct" <+> char '{' $+$
                                      nest 4 (text "class: *" <> genTopName env1 (Derived n suffixClass) <> comma $+$
                                              vcat [ f <> colon <+> t <> comma | (f,t) <- zProps env1 n tc as b ] $+$
                                              (if definedInExt env n b then text "pub const" <+> defName env1 (Derived n ownLayout) <+> text "= true;" else empty) $+$
                                              members env1) $+$
                                      text "};"
  | otherwise                       = public <+> genTopName env n <+> equals <+> text "extern struct" <+> char '{' $+$
                                      nest 4 (text "class: *" <> genTopName env1 (Derived n suffixClass) <> comma $+$
                                              nativeFields env n $+$
                                              members env1 $+$
                                              vcat [ zWorker env1 m w | (m,w) <- workersOf env n ]) $+$
                                      text "};"
  where env1                        = inStruct env n defs
        tc                          = TC (NoQ n) (map tVar $ qbound q)

-- What generated code sees of the objects of a class of base after the class:
-- the value of a scalar, with what rt needs to box it. It reaches the rest
-- through rt and the functions of base, and never makes such an object itself.
nativeFields env n
  | Just (t,i) <- lookup (nstr n) scalars
                                    = text "val:" <+> text t <> comma $+$
                                      text "pub const Raw =" <+> text t <> semi $+$
                                      text "pub const type_name =" <+> doubleQuotes (text (nstr n)) <> semi $+$
                                      text "pub const id = rt." <> text i <> semi $+$
                                      text "pub const box = rt.Boxing(@This()).box;"
  | otherwise                       = empty
  where scalars                     = [ ("int",("i64","I64_ID")), ("i32",("i32","I32_ID")), ("i16",("i16","I16_ID")), ("i8",("i8","I8_ID")),
                                        ("u64",("u64","U64_ID")), ("u32",("u32","U32_ID")), ("u16",("u16","U16_ID")), ("u8",("u8","U8_ID")), ("u1",("u8","U1_ID")),
                                        ("float",("f64","FLOAT_ID")), ("bool",("bool","BOOL_ID")), ("cptr",("?*anyopaque","CPTR_ID")) ]

-- The struct of the methods table of class n
zTableStruct env public n q         = public <+> defName env (Derived n suffixClass) <+> equals <+> text "extern struct" <+> char '{' $+$
                                      nest 4 (text "class: rt.Class," $+$ vcat [ f <> colon <+> t <> comma | (f,t) <- initdef : serial ++ meths ]) $+$
                                      text "};"
  where tc                          = TC (NoQ n) (map tVar $ qbound q)
        serial                      = [ (gen env serializeKW, zFnPtr (gen env tc <> comma <+> gen env tSerialstate) (text "void")),
                                        (gen env deserializeKW, zFnPtr (gen env tc <> comma <+> gen env tSerialstate) (gen env tc)) ]
        initdef : meths             = zFields (setInClass env) tc

-- The constructor of class n, which another object defines
zConstructor env keyword n b
  | CG.hasConstructor env n b,
    TFun _ _ r _ t <- sctype $ fst $ schemaOf env (eVar n)
                                    = keyword <+> defName env c <+> equals <+>
                                      zExtern env c (text "*const fn" <+> parens (zRawParams env r) <+> text "callconv(.c)" <+> rawType env t) <> semi
  | otherwise                       = empty
  where c                           = Derived n suffixNew

-- Method n, whose definition is def, by its symbol
zFunDecl env n def                  = text "pub const" <+> defName env n <+> equals <+>
                                      zExtern env n (text "*const fn" <+> parens (commaSep snd params) <+> text "callconv(.c)" <+> result) <> semi
  where (params, _, result)         = defSignature env def

-- The objects of builtin witness classes for the common types of an element
-- or key (CG.staticWitnessName, Boxing), which base defines
zSpecialWitnesses env               = vcat [ text "pub const" <+> genTopName env w <+> equals <+> zExtern env w (text "**" <> genTopName env c) <> semi
                                           | (p,t,keys) <- [ (nMapping, nDict, [nInt,nU64,nStr,nBytes]), (nMutIndexed, nArray, [nInt,nFloat]),
                                                             (nContainer, nArray, [nInt,nFloat]) ],
                                             let c = Derived p t, k <- keys, let w = Derived (Derived c k) suffixWitness ]

-- The functions of builtin types that the compiler calls without a witness
-- (Acton.BuiltinCalls). Those of a type are in its struct (workersOf), and the
-- others have their C names without the prefix.
zWorkers env stmts                  = vcat [ zWorker env (drop 2 c) w | (c,w) <- Map.toList builtinWorkers, c `notElem` constructors, isNothing (workerMember env c) ]
  where constructors                = [ symbol env (Derived n suffixNew) | Decl _ ds <- stmts, Class{dname=n} <- ds ]

-- Worker w by its C name. rt.worker links to the function, or takes the one
-- that the runtime has inline.
zWorker env n w                     = text "pub const" <+> declName n <+> equals <+>
                                      text "rt.worker" <> parens (doubleQuotes (text (bwCName w)) <> comma <+>
                                                                  text "*const fn" <+> parens (commaSep id params) <+> text "callconv(.c)" <+> result) <> semi
  where (params,result)             = signature
        signature                   = (zipWith param [0..] (rows r) ++ map extra (bwExtraArgs w) ++ classArg, resultType t)
          where TFun _ _ r _ t      = sctype (bwSchema w)
        rows (TRow _ _ _ t _ r)     = t : rows r
        rows _                      = []
        param i t                   = case bwABI w of
                                        BoxedValue c   -> cref c
                                        OptionalShow c -> cref c
                                        _              -> raw t
        cref "B_tuple"              = refTo (text "rt.tuple")
        cref c                      = refTo (btn env c)
        raw t                       = rawType env t
        extra "B_None"              = word
        extra _                     = text "i64"
        classArg                    = case bwABI w of
                                        ListBuild _ -> [text "*const rt.Class"]
                                        _           -> []
        resultType t                = case bwABI w of
                                        NativeCompare _ -> text "c_int"
                                        _               -> raw t

builtinWorkers                      = Map.fromList [ (bwCName w, w) | w <- builtinCallWorkers, take 2 (bwCName w) == "B_" ]

-- The builtin type that the worker with C name c belongs to and its name
-- there: B_list_base_append is append of list. A name that the class has for
-- something else keeps the prefix.
workerMember env c                  = listToMaybe [ (t, if taken t short then long else short)
                                                  | t <- nativeClasses, Just long <- [Data.List.stripPrefix ("B_" ++ t ++ "_") c],
                                                    let short = fromMaybe long (Data.List.stripPrefix "base_" long) ]
  where taken t x                   = x `elem` ["Class","methods","new","witness","box","id","val","class"] || hasAttr env (TC (GName mBuiltin (name t)) []) (name x)

workersOf env n                     = [ (m,w) | (c,w) <- Map.toList builtinWorkers, Just (t,m) <- [workerMember env c], t == nstr n ]

-- The slots of the method table of class c after its prefix, as the C
-- header's (CG.fields): its __init__ first, then its other methods and its
-- class variables
zFields env c                       = concatMap field (vsubst [(tvSelf,tCon c)] (fullAttrEnv env c))
  where field (n, NDef _ Static _)  = [(gen env n, slot n Nothing)]
        field (n, NDef _ NoDec _)   = [(gen env n, slot n (Just c))]
        field (n, NVar t)           = [(gen env n, memberType env t)]
        field (n, NSig _ Static _)  = [(gen env n, slot n Nothing)]
        field (n, NSig _ NoDec _)   = [(gen env n, slot n (Just c))]
        field (n, NSig _ Property _) = []
        slot n self                 = case B.rtypeOf env c n of
                                        ft@(TFun _ fx p _ t)
                                          | CG.isMaybeOutFunction n ft -> zFnPtr (params self p <> comma <+> text "*" <> word) (text "bool")
                                          | otherwise                 -> zFnPtr (params self p) (repType env (exposeMsg fx t))
                                        t                           -> memberType env t
        params self p               = repParams env (maybe p (\c -> posRow (tCon c) p) self)

-- The fields of the instance struct of class n after its method table link,
-- as the C header lays them out (CG.optionalFieldDecls). An optional scalar
-- that n declares sits in place, with its presence bit in a mask word of n,
-- unless n has a native layout. An optional field of a parent class has the
-- layout of the class that declares it, which its instance struct shows.
zProps env n tc as b
  | CG.isClosureName n              = [ property i t | (i,t) <- props ]
  | otherwise                       = concat [ declaration i t | (i,t) <- props ]
  where props                       = CG.memberProps env n
        native                      = any hasNotImpl [ ss | Decl _ ds <- b, Def{dbody=ss} <- ds ]
        property i t
          | i == name "_exception_show", CG.isExceptionClass env tc
                                    = (gen env i, gen env tValue)
          | otherwise               = (gen env i, memberType env t)
        declaration i t
          | CG.optionalFieldCandidate t,
            c : _ <- [ c | c <- as, hasAttr env c i ]
                                    = inherited (CG.optionalFieldOwner env (tcname c) i) i t
          | not native,
            Just (o,p) <- CG.optionalFieldPosition env (NoQ n) i, o == NoQ n,
            Just s <- CG.optionalScalar t
                                    = [ (zident (optMask env o p), presence o (p `div` 64)) | p `mod` 64 == 0 ] ++ [ (gen env i, rawType env s) ]
          | otherwise               = [ property i t ]
        -- The presence bits of the optional scalars of class o in mask word k
        presence o k                = text "bitpack struct(u64) {" <+> hsep [ gen env j <> text ": bool = false," | j <- fields ] <+>
                                      (if length fields == 64 then empty else text ("_: u" ++ show (64 - length fields) ++ " = 0")) <+> text "}"
          where fields              = [ j | (j,_) <- CG.classProps env o, Just (o',p) <- [CG.optionalFieldPosition env o j], o' == o,
                                            isJust (CG.optionalScalar (B.fieldType env (TC o (map tVar $ classTVars o)) j)), p `div` 64 == k ]
                classTVars c        = case findQName c env of
                                        NClass q _ _ _ _ -> qbound q
                                        _                -> []
        inherited o i t             = [ (zident m, layout o m (text "void"))
                                      | Just (_,p) <- [CG.optionalFieldPosition env o i], p `mod` 64 == 0, let m = optMask env o p ] ++
                                      [ (gen env i, layout o (cnameStr i) (memberType env t)) ]
        layout o f absent           = text "rt.FieldOr" <> parens (zstructRef env o <> comma <+> doubleQuotes (text f) <> comma <+> absent)

-- The parameters of the C ABI of a constructor, raw
zRawParams env (TNil _ _)           = empty
zRawParams env (TRow _ _ _ t _ r@TRow{})
                                    = rawType env t <> comma <+> zRawParams env r
zRawParams env (TRow _ _ _ t _ _)   = rawType env t
zRawParams env t@TVar{}             = gen env t
zRawParams env t                    = error ("codegenzig unexpected row: " ++ prstr t)

-- The type of a slot of a methods table: null for a method without a body
zFnPtr params result                = text "?*const fn" <+> parens params <+> text "callconv(.c)" <+> result


-- Declarations ----------------------------------------------------------------------------------------

declModule env []                   = empty
declModule env (Decl _ ds : ss)     = vcat [ declDecl env1 d | d <- ds ] $+$
                                      declModule env1 ss
  where env1                        = gdefine (envOf ds) env
declModule env (Signature{} : ss)   = declModule env ss
declModule env (s : ss)             = vcat [ text "var" <+> genTopName env n <> colon <+> storageType env t <+> equals <+> zZero env t <> semi $+$ zExport env n | (n,NVar t) <- te ] $+$
                                      declModule env1 ss
  where te                          = excludeDefined env (envOf s)
        env1                        = gdefine te env

-- The parameters p of function n of type t with their Zig types
parZigTypes env n d t p
  | not (contextIs env CtxClass) || d == Static
                                    = match p (posrow t)
  | isInit n                        = pars p
  | otherwise                       = take 1 (pars p) ++ match (rest p) (posrow t)
  where pars (PosPar x (Just a) _ p') = (x, render (storageType env a)) : pars p'
        pars _                      = []
        rest (PosPar _ _ _ p')      = p'
        rest p'                     = p'
        match (PosPar x (Just a) _ p') (TRow _ _ _ _ _ r)
                                    = (x, render (settype env (raw a) a)) : match p' r
        match PosNIL _              = []
        match p' TVar{}             = pars p'
        match p' t'                 = error ("Internal error CodeGenZig.parZigTypes: n = "++show n++", p = "++show p'++", t ="++show t')
        raw TUnboxed{}              = True
        raw _                       = False
        isInit (Derived _ x)        = x == initKW
        isInit x                    = x == initKW

instance Gen PosPar where
    gen env (PosPar n (Just t) _ PosNIL)
                                    = genLocal env n <> colon <+> storageType env t
    gen env (PosPar n (Just t) _ p) = genLocal env n <> colon <+> storageType env t <> comma <+> gen env p
    gen env PosNIL                  = empty

-- Zig requires function parameters to be (syntactically) used; discard them
-- all up front.  Discard-then-use is legal.
discardPars env ns                  = vcat [ text "_ =" <+> genLocal env n <> semi | n <- ns ]

parNames (PosPar n _ _ p)           = n : parNames p
parNames _                          = []

-- The parameters of function def with their types, as its C prototype has
-- them, its Acton type and the type of its result
defSignature env (Def _ n q p KwdNIL (Just t) _ d fx _)
                                    = ([ (parName x, text a) | (x,a) <- parZigTypes env1 n d t1 p ] ++ [ nextOutPar | CG.isMaybeOutFunction n t1 ], t1, t3)
  where methnm n@(Derived c n0)
          | n0 == suffixNewact      = n
          | otherwise               = n0
        methnm n0                   = n0
        t1                          = case methodType n of
                                         Just t' -> t'
                                         Nothing -> error "Internal error: CodeGenZig.defSignature"
        methodType n@(Derived c n0)
          | contextIs env CtxClass,
            NClass q _ _ _ _ <- findQName (NoQ c) env
                                    = Just $ B.rtypeOf env (TC (NoQ c) (map tVar $ qbound q)) n0
        methodType n                = B.generalType env (methnm n)
        env1                        = defineTVars q env
        t2                          = exposeMsg fx t
        t3 | CG.isMaybeOutFunction n t1 = text "bool"
           | otherwise              = settype env (rawReturn (restype t1)) t2
        rawReturn TUnboxed{}        = True
        rawReturn _                 = False

-- Whether Zig calls top-level function def through its external copy in the
-- module's native C (see CG.extCopies)
extCopied env d                     = CG.extHeaderX (envX env) && not (contextIs env CtxClass) && hasNotImpl (dbody d)

-- Function def, which another object defines with the symbol of name s
zForeign env s def                  = text "extern fn" <+> zident (symbol env s) <> parens (commaSep snd params) <+> text "callconv(.c)" <+> result <> semi $+$
                                      text "const" <+> defName env (dname def) <+> equals <+> zident (symbol env s) <> semi
  where (params, _, result)         = defSignature env def

-- The body of function f: a call of its implementation in the module's own
-- Zig, a function of the same name, in the struct of its class for a method
extCall env f result args           = text "return rt.call" <> parens (result <> comma <+> implementation f <> comma <+> text ".{" <+> commaSep id args <+> text "}") <> semi
  where implementation (Derived c n)
          | contextIs env CtxClass  = text "ext." <> genTopName env c <> dot <> gen env n
        implementation n            = text "ext." <> genTopName env n

-- The public function accepts arbitrary witnesses. Compare their addresses
-- before converting any argument, leaving the original body as the fallback.
workerDispatch :: GenEnv -> Name -> Doc
workerDispatch env n
    | not (contextIs env CtxClass),
      Just (Spec.Dispatch calls) <- Map.lookup n (CG.specialisationsX (envX env)) = vcat (map dispatch calls)
    | otherwise = empty
  where
    dispatch plan = text "if" <+> parens condition <+> text "return" <+> result <> semi
      where condition = hsep (punctuate (text " and") (map same (Spec.checks plan)))
            call = genTopName env (Spec.targetName plan) <> parens (commaSep arg (Spec.arguments plan))
            result = maybe call (\ty -> genBoxed env ty call) (Spec.boxResult plan)
    address p = text "@intFromPtr" <> parens p
    same (v,sw) = address (genLocal env v) <+> text "==" <+> address (staticWitnessValue env (B.staticWitnessExpr sw))
    arg (v,Nothing) = genLocal env v
    arg (v,Just ty) = zUnboxVal env ty (genLocal env v)

declFunction env f def@(Def dloc n q p KwdNIL (Just t) b d fx ddoc)
  | hasNotImpl b, not (extZig env)  = zForeign env f def
  | Just Spec.PrivateWorker <- Map.lookup f (CG.specialisationsX (envX env))
                                    = decl
  | otherwise                       = decl $+$ zExport env f
  where (params, t1, t3)            = defSignature env def
        decl                        = text "fn" <+> defName env f <> parens (commaSep (\(x,a) -> x <> colon <+> a) params) <+> text "callconv(.c)" <+> t3 <+> char '{' $+$
                                      nest 4 (prologue $+$ workerDispatch env2 f $+$ retslot $+$ body $+$ capstone) $+$
                                      char '}'
        -- The C backend lets control fall off the end (UB that never happens:
        -- the front end guarantees all paths return).  Zig must be told.
        body
          | hasNotImpl b            = extCall env f t3 (map (genLocal env) (parNames p))
          | Derived c n0 <- n, n0 == getAttrKW = genGetAttr env2 c
          | Just rows <- CG.versionedRows env2 p b = genVersionedRows env2 rows b
          | otherwise               = genSuite env2 b
        capstone | hasNotImpl b     = empty
                 | fallsThrough b   = text "unreachable;"
                 | otherwise        = empty
        -- copy every parameter into an addressable, mutable local
        prologue                    = vcat [ text "var" <+> genLocal env pn <+> equals <+> parName pn <> semi $+$
                                             text "_ = &" <> genLocal env pn <> semi
                                           | pn <- parNames p ]
        -- functions containing sync-try forms get a slot for relayed returns
        retslot | tryReturns b
                                    = text "var" <+> genLocal env retSlot <> colon <+> t3 <+> equals <+> text "undefined" <> semi $+$
                                      text "_ = &" <> genLocal env retSlot <> semi
                | otherwise         = empty
        env1                        = CG.setFreshSelf freshSelfName $ CG.setMaybeOut mbMaybeOut $ setRet t2 $ declareAs parTypes $ ldefine (envOf p) $ defineTVars q env
        freshSelfName
          | CG.plainClassX (envX env),
            Derived _ n0 <- n,
            CG.isInitName n0,
            d == NoDec,
            PosPar x _ _ _ <- p     = Just x
          | otherwise               = Nothing
        env2                        = pushV mInFn $ modX env3 $ \x -> x{ CG.stackIteratorsX = if t2 == tR then [] else CG.stackIteratorLocals env3 b }
        env3                        = modX env1 $ \x -> x{ CG.iteratorWitnessesX = [ (n,e) | Assign _ [PVar _ n _] e <- b, isWitness n ] }
        t2                          = exposeMsg fx t
        parTypes                    = parZigTypes (defineTVars q env) n d t1 p
        mbMaybeOut
          | CG.isMaybeOutFunction n t1 = CG.maybeValueType t2
          | otherwise               = Nothing

declDecl env d@Def{}
  | Derived c s <- dname d, s == suffixNewact, nested env c
                                    = empty       -- in the struct of the actor's class
  | extCopied env d                 = zForeign env (CG.extCopyName (dname d)) d
  | otherwise                       = declFunction env (dname d) d

declDecl env (Class _ n q as b _ ddoc)
  | Just (family,_) <- CG.sharedClosureSpec env (NoQ n)
                                    = declSharedClosure env1 n q b' family
  | CG.isClosureName n              = zStruct env (text "const") n q as b' [ d | Decl _ ds <- b', d@Def{} <- ds ]
                                        (\env -> zTableStruct env (text "const") n q $+$ declClosure (setInClass (defineTVars q env)) n q b')
  where b'                          = vsubst [(tvSelf, tCon c)] b
        c                           = TC (NoQ n) (map tVar $ qbound q)
        env1                        = setInClass (defineTVars q env)

declDecl env (Class _ n q as b _ ddoc)
  | nested env n                    = checkLayout $+$ checkParents $+$
                                      zStruct env (text (if definedInC env n b then "pub const" else "const")) n q as b defs
                                        (\env -> zTableStruct env (text "const") n q $+$ members env $+$ maybe empty (\d -> declFunction env (dname d) d) (newactOf env n))
  | otherwise                       = members env
  -- Builtin C owns storage so its bootstrap initializers survive until the
  -- registry is ready. Zig fills the same tables during module initialization.
  where -- The Zig of the module has a struct of its own for a class with methods there
        checkLayout
          | extZig env, CG.nativeLayout b
                                    = text "comptime { rt." <> text (if definedInExt env n b then "startsLayout" else "sameLayout") <>
                                      parens (genTopName env n <> comma <+> extStruct env n) <> text "; }"
          | otherwise               = empty
        -- The fields that a subclass adds would have the place of those that
        -- only an .ext.zig knows of
        checkParents                = vcat [ text "comptime { if (@hasDecl" <> parens (zstructRef env p <> comma <+> doubleQuotes (text (memberName env p ownLayout))) <>
                                             text ") @compileError(\"class" <+> text (nstr n) <+> text "subclasses" <+> pretty p <>
                                             text ", whose struct is in the .ext.zig of its module: such a class cannot be subclassed\"); }"
                                           | Name{} <- [n], a <- as, let p = unalias env (tcname a), GName m _ <- [p], m `notElem` [mBuiltin, mPrim],
                                             extZig env || not (isOwn env m) ]
        members env                 = let env1 = setInClass (defineTVars q env)
                                      in witness env $+$
                                         vcat [ declDecl (CG.setPlainClass (null sup_c) env1) d{ dname = methodname n (dname d) } | d <- defs ] $+$
                                         support env1 $+$ table env
        defs                        = [ d | Decl _ ds <- b', d@Def{} <- ds ]
        witness env
          | inBuiltin env, nested env n
                                    = text "const" <+> defName env w <+> equals <+> zExtern env w (text "**" <> genTopName env n) <> semi
          | otherwise               = empty
          where w                   = Derived n suffixWitness
        table env
          | inBuiltin env           = text "const" <+> defName env t <+> equals <+> zExtern env t (char '*' <> tableType env) <> semi
          | otherwise               = zTable env n (tableType env)
        t                           = Derived n suffixMethods
        tableType env               = genTopName env (Derived n suffixClass)
        b'                          = vsubst [(tvSelf, tCon c)] b
        c                           = TC (NoQ n) (map tVar $ qbound q)
        props                       = CG.declaredProps env n
        sup_c                       = filter ((== qnActor) . tcname) as
        support env1
          | definedInC env n b      = nativeDecls env1 n b c
          | definedInExt env n b    = extSerialization env1 n c $+$ declCleanup env1 n sup_c $+$ declCon env1 n q b
          | otherwise               = declSerialize env1 n c props sup_c $+$
                                      declDeserialize env1 n c props sup_c $+$
                                      declCleanup env1 n sup_c $+$ declCon env1 n q b

declDecl env Typedef{}              = empty

-- The methods table of class n, which the module initialization fills in
zTable env n t                      = text "var" <+> defName env (Derived n suffixMethods) <> colon <+> t <+> equals <+> text "std.mem.zeroes" <> parens t <> semi $+$
                                      zExport env (Derived n suffixMethods)

-- A closure of a runtime family: its typed body, a restore wrapper that
-- supplies its descriptor, and the descriptor, which the family's class_init
-- fills in (initTables).
declSharedClosure env n q b family  = resume $+$ restore $+$
                                      text "var" <+> genTopName env table <> colon <+> descriptorType <+> equals <+> text "undefined" <> semi $+$
                                      zExport env table
  where [Def{pos=p@(PosPar self (Just selfT) Nothing args),dbody=body,ann=Just result,dfx=fx}]
                                    = [d | Decl _ ds <- b, d@Def{dname=i} <- ds, i == CG.sharedPrimary family]
        env1                        = pushV mInFn $ CG.setMaybeOut Nothing $ setRet (exposeMsg fx result) $ declare (envOf p) $ ldefine (envOf p) env
        table                       = Derived n suffixMethods
        descriptorType              = rtn (render (CG.sharedClass family))
        receiver                    = char '*' <> rtn (render (CG.sharedReceiver family))
        sharedArgs                  = [ (if render t == "$WORD" then word else char '*' <> rtn (render t), zident (render v)) | (t,v) <- CG.sharedArgs family ]
        resultType
          | CG.sharedPrimary family == attr_asyn_ = refTo (btn env "B_Msg")
          | otherwise               = text "rt.R"
        call                        = methodname n $ CG.sharedPrimary family
        restorer                    = methodname n deserializeKW
        local v t value             = text "var" <+> genLocal env v <> colon <+> repType env t <+> equals <+> text "@ptrCast(@alignCast" <> parens value <> text ")" <> semi $+$
                                      text "_ = &" <> genLocal env v <> semi
        resume                      = text "fn" <+> genTopName env call <>
                                        parens (hsep $ punctuate comma (zident "$closure" <> colon <+> receiver : [ v <> colon <+> t | (t,v) <- sharedArgs ])) <+>
                                        text "callconv(.c)" <+> resultType <+> char '{' $+$
                                      nest 4 (local self selfT (zident "$closure") $+$
                                              vcat [ local arg t value | ((arg,t),(_,value)) <- zip (zip (bound args) (parTypes args)) sharedArgs ] $+$
                                              genSuite env1 body $+$
                                              (if fallsThrough body then text "unreachable;" else empty)) $+$
                                      char '}' $+$
                                      zExport env call
        restore                     = text "fn" <+> genTopName env restorer <>
                                        parens (text "self: ?" <> receiver <> text ", state:" <+> gen env tSerialstate) <+> text "callconv(.c)" <+> receiver <+> char '{' $+$
                                      nest 4 (text "return" <+> rtn (render (CG.sharedHelper family "restore")) <> parens (tableAddr env (NoQ n) <> text ", self, state") <> semi) $+$
                                      char '}' $+$
                                      zExport env restorer
        parTypes (PosPar _ (Just t) Nothing rest) = t : parTypes rest
        parTypes _                  = []

-- Any other closure: its methods, except those it shares (adapters), the
-- table of its capture fields, which closures with the same field types
-- share, the layout that the runtime serializes it with, and its constructor.
declClosure env n q b               = vcat [ declDecl env d{ dname = methodname n (dname d) }
                                           | Decl _ ds <- b, d@Def{} <- ds, CG.emitClosureMethod env n (dname d) ] $+$
                                      fields $+$ layout $+$ serializer $+$ deserializer $+$ constructor $+$
                                      zTable env n tableType
  where tc                          = TC (NoQ n) (map tVar $ qbound q)
        tableType                   = zstructRef env (NoQ (Derived n suffixClass))
        props                       = CG.closureProps env n q
        (owner,ownerCaptures)       = Map.findWithDefault (n, map fst props) n (CG.closureFieldsX $ envX env)
        local c s                   = genTopName env (Derived c s)
        define s                    = text "const" <+> defName env (Derived n s)
        struct c                    = zstructRef env (NoQ c)
        offset c i                  = text "@offsetOf" <> parens (struct c <> comma <+> doubleQuotes (text (cnameStr i)))
        size c i                    = text "@sizeOf(@FieldType" <> parens (struct c <> comma <+> doubleQuotes (text (cnameStr i))) <> text ")"
        -- The compact closure codec uses word-sized temporaries. A closure
        -- with an eight-lane capture serializes field by field, as in C.
        hasVectorCapture            = any ((== tFixed8) . snd) props
        fields
          | null props || hasVectorCapture
                                    = empty
          | owner == n              = define closureFields <+> equals <+> text "[_]rt.ClosureField{" $+$
                                      nest 4 (vcat [ text ".{ .offset =" <+> offset n i <> text ", .size =" <+> size n i <>
                                                     text ", .class_id =" <+> rtn (CG.closureFieldId t) <+> text "}," | (i,t) <- props ]) $+$
                                      text "};"
          | otherwise               = text "comptime" <+> char '{' $+$
                                      nest 4 (vcat [ text "if" <+> parens (offset n i <+> text "!=" <+> offset owner j <+> text "or" <+> size n i <+> text "!=" <+> size owner j) <+>
                                                     text "@compileError(\"Closure capture layout mismatch\");" | ((i,_),j) <- zip props ownerCaptures ]) $+$
                                      char '}'
        layout
          | hasVectorCapture        = empty
          | otherwise               = define closureLayout <+> equals <+> text "rt.closureLayout" <>
                                        parens (struct n <> comma <+> tableRef env (NoQ n) <> comma <+>
                                                (if null props then text "&.{}" else char '&' <> local owner closureFields)) <> semi
        self                        = gen env (tCon tc)
        state                       = gen env tSerialstate
        serializer
          | hasVectorCapture        = declSerialize env n tc props []
          | otherwise               = text "fn" <+> defName env (methodname n serializeKW) <> parens (text "self:" <+> self <> text ", state:" <+> state) <+>
                                        text "callconv(.c) void {" $+$
                                      nest 4 (text "rt.closure_serialize(@ptrCast(self), &" <> local n closureLayout <> text ", state);") $+$
                                      char '}' $+$
                                      zExport env (methodname n serializeKW)
        deserializer
          | hasVectorCapture        = declDeserialize env n tc props []
          | otherwise               = text "fn" <+> defName env (methodname n deserializeKW) <> parens (text "self:" <+> self <> text ", state:" <+> state) <+>
                                        text "callconv(.c)" <+> self <+> char '{' $+$
                                      nest 4 (text "return @ptrCast(@alignCast(rt.closure_deserialize(@ptrCast(self), &" <> local n closureLayout <> text ", state)));") $+$
                                      char '}' $+$
                                      zExport env (methodname n deserializeKW)
        TFun _ _ r _ _              = sctype $ fst $ schemaOf env (eVar n)
        conPars                     = pPar paramNames r
        captures                    = concat [ drop 1 (bound p) | Decl _ ds <- b, Def{dname=i,pos=p} <- ds, i == initKW ]
        assignments
          | Data.List.sort captures == Data.List.sort (map fst props), length captures == length (bound conPars)
                                    = vcat [ gen env tmpV <> arrow <> gen env i <+> equals <+> capture i arg <> semi | (i,arg) <- zip captures (bound conPars) ]
          | otherwise               = error "Internal error CodeGenZig.declClosure: capture/constructor mismatch"
        capture i arg
          | Just t <- lookup i props, B.isUnboxable (boxedRepType t) = gen env arg
          | otherwise               = text "@ptrCast(@alignCast(" <> gen env arg <> text "))"
        constructor                 = text "fn" <+> defName env (Derived n suffixNew) <> parens (gen env conPars) <+> text "callconv(.c)" <+> gen env (tCon tc) <+> char '{' $+$
                                      nest 4 (text "const" <+> gen env tmpV <> colon <+> gen env (tCon tc) <+> equals <+> text "@ptrCast" <> parens (act_new env n) <> semi $+$
                                              assignments $+$
                                              text "return" <+> gen env tmpV <> semi) $+$
                                      char '}' $+$
                                      zExport env (Derived n suffixNew)

-- The body of __get_attr__(self, name), as CG.genGetAttr: one branch per
-- property, comparing the bytes of name without allocating, then None
genGetAttr env cname                = vcat [ branch n t | (n,t) <- CG.declaredProps env cname, not (isWitness n) ] $+$ text "return null;"
  where branch n t                  = text "if" <+> parens (text "rt.strIs" <> parens (genLocal env nameKW <> comma <+> doubleQuotes (text (nstr n)))) <+> text "{" $+$
                                      nest 4 (text "return @ptrCast(@alignCast(" <> value t n <> text "));") $+$ text "}"
        value t n
          | Just s <- CG.optionalScalar t
                                    = optField env "box" s (NoQ cname) (genReceiver env self) n Nothing
          | B.isUnboxable t         = genBoxed env t (field n)
          | otherwise               = field n
        field n                     = genField env self n
        self                        = eVar (name "self")

nativeDecls env n b c               = zConstructor env (text "const") n b $+$
                                      vcat [ linked (methodname n serializeKW) (self <> comma <+> state) (text "void"),
                                             linked (methodname n deserializeKW) (self <> comma <+> state) self,
                                             linked (methodname n attr_finalizer) (text "?*anyopaque, ?*anyopaque") (text "void") ]
  where self                        = gen env (tCon c)
        state                       = gen env tSerialstate
        linked f params result      = text "const" <+> defName env f <+> equals <+>
                                      zExtern env f (text "*const fn" <+> parens params <+> text "callconv(.c)" <+> result) <> semi

-- The serialization of class n, whose instance struct the module's own Zig has
extSerialization env n c            = vcat [ text "fn" <+> defName env f <> text "(self: " <> self <> text ", state: " <> gen env tSerialstate <> text ") callconv(.c)" <+> result <+> char '{' $+$
                                             nest 4 (extCall env f result [text "self", text "state"]) $+$
                                             char '}' $+$ zExport env f
                                           | (i,result) <- [(serializeKW, text "void"), (deserializeKW, self)], let f = methodname n i ]
  where self                        = gen env (tCon c)

declCleanup env n sup_c
  | not (null sup_c)                = text "fn" <+> defName env f <> parens (text "obj: ?*anyopaque, _: ?*anyopaque") <+> text "callconv(.c) void" <+> char '{' $+$
                                      nest 4 (text "const" <+> genLocal env self <> colon <+> genTypeName env (NoQ n) <+> equals <+> text "@ptrCast" <> parens (text "@alignCast(obj)") <> semi $+$
                                              text "_ =" <+> genLocal env self <> arrow <> text "class." <> gen env cleanupKW <> text ".?" <> parens (genLocal env self) <> semi) $+$
                                      char '}' $+$
                                      zExport env f
  | otherwise                       = empty
  where self                        = name "self"
        f                           = methodname n attr_finalizer

-- The access of a member of a reference
arrow                               = text ".?."

declSerialize env n c props sup_c   = (text "fn" <+> defName env f <> parens (gen env pars) <+> text "callconv(.c) void" <+> char '{') $+$
                                      nest 4 (discards $+$ super_step $+$ vcat [ step i | i <- props, fst i `notElem` super_attrs ]) $+$
                                      char '}' $+$
                                      zExport env f
  where f                           = methodname n serializeKW
        pars                        = PosPar self (Just $ tCon c) Nothing $ PosPar st (Just tSerialstate) Nothing PosNIL
        st                          = name "state"
        self                        = name "self"
        discards | noBody           = discardPars env [self, st]
                 | otherwise        = empty
        noBody                      = null sup_c && null [ () | i <- props, fst i `notElem` super_attrs ]
        super_step | [c] <- sup_c   = serializeSup env (tcname c) <> text ".?" <> parens (zCast env (tCon0 (tcname c) []) (genLocal env self) <> comma <+> genLocal env st) <> semi
                   | otherwise      = empty
        super_attrs                 = [ i | c <- sup_c, i <- conAttrs env (tcname c) ]
        field i                     = genLocal env self <> arrow <> gen env i
        object d                    = text "rt.step_serialize" <> parens (d <> comma <+> genLocal env st) <> semi
        step (i,t)
          | Just s <- CG.optionalScalar t
                                    = object (optField env "box" s (NoQ n) (genLocal env self) i Nothing)
          | t == tFixed8            = object (fromVector env (field i))
          | B.isUnboxable t         = text "rt.serializeRaw" <> parens (boxType env t <> comma <+> char '&' <> field i <> comma <+> genLocal env st) <> semi
          | otherwise               = object (field i)

declDeserialize env n c props sup_c = (text "fn" <+> defName env f <> parens (gen env pars) <+> text "callconv(.c)" <+> gen env (tCon c) <+> char '{') $+$
                                      nest 4 (text "const" <+> genLocal env self <> colon <+> gen env (tCon c) <+> equals <+> genLocal env self0 <+> text "orelse create: {" $+$
                                              nest 4 (text "const" <+> genLocal env new <> colon <+> gen env (tCon c) <+> equals <+> act_new env n <> semi $+$
                                                      optMaskClear env n (genLocal env new) $+$
                                                      text "if" <+> parens (genLocal env st <+> text "== null") <+> text "return" <+> genLocal env new <> semi $+$
                                                      text "rt.dregister" <> parens (text "@ptrCast" <> parens (genLocal env new) <> comma <+> genLocal env st) <> semi $+$
                                                      text "break :create" <+> genLocal env new <> semi) $+$
                                              text "};" $+$
                                              super_step $+$ vcat [ step i | i <- props, fst i `notElem` super_attrs ] $+$
                                              text "return" <+> genLocal env self <> semi) $+$
                                      char '}' $+$
                                      zExport env f
  where f                           = methodname n deserializeKW
        pars                        = PosPar self0 (Just $ tCon c) Nothing $ PosPar st (Just tSerialstate) Nothing PosNIL
        st                          = name "state"
        self0                       = name "self0"
        self                        = name "self"
        new                         = name "new"
        super_step | [c] <- sup_c   = text "_ =" <+> deserializeSup env (tcname c) <> text ".?" <> parens (zCast env (tCon0 (tcname c) []) (genLocal env self) <> comma <+> genLocal env st) <> semi
                   | otherwise      = empty
        super_attrs                 = [ i | c <- sup_c, i <- conAttrs env (tcname c) ]
        field i                     = genLocal env self <> arrow <> gen env i
        object                      = text "rt.step_deserialize" <> parens (genLocal env st)
        step (i,t)
           | Just s <- CG.optionalScalar t
                                    = optField env "set" s (NoQ n) (genLocal env self) i (Just $ optHelper env s "fromBox" <> parens object) <> semi
           | t == tFixed8           = field i <+> equals <+> toVector env object <> semi
           | B.isUnboxable t        = field i <+> equals <+> text "rt.deserializeRaw" <> parens (boxType env t <> comma <+> genLocal env st) <> semi
           -- The --db restore fills objects that an earlier pass allocated
           | otherwise              = text "rt.store" <> parens (char '&' <> field i <> comma <+> text "@ptrCast(@alignCast" <> parens object <> text ")") <> semi

declCon env n q b
  | CG.hasConstructor env n b       = (text "fn" <+> defName env (Derived n suffixNew) <> parens (gen env pars) <+> text "callconv(.c)" <+> gen env tRes <+> char '{') $+$
                                      nest 4 (text "const" <+> gen env tmpV <> colon <+> gen env tObj <+> equals <+> text "@ptrCast" <> parens (text "rt.new" <> parens (objectStruct env1 n b <> comma <+> tableRef env1 (NoQ n))) <> semi $+$
                                              optMaskClear env n (gen env tmpV) $+$
                                              exceptionInit $+$
                                              altcall $+$
                                              initcall) $+$
                                      char '}' $+$
                                      zExport env (Derived n suffixNew) $+$
                                      optionalCon
  | otherwise                       = empty
  where TFun _ fx r _ t             = sctype $ fst $ schemaOf env (eVar n)
        tc                          = TC (NoQ n) (map tVar $ qbound q)
        tObj                        = tCon tc
        tRes                        = if t == tR then tR else tObj
        exceptionInit
          | CG.isExceptionClass env tc = gen env tmpV <> arrow <> text "_exception_show = null;"
          | otherwise               = empty
        pars                        = pPar paramNames r
        args                        = pArg pars
        altcall
          | Just (_,sc,_) <- alt    = let i = arity $ posrow $ sctype sc
                                          args' = pArg (chop i pars)
                                      in text "_ =" <+> methodtable env n <> dot <> gen env altInit <> text ".?" <> parens (gen env1 tmpV <> comma' (gen env1 args')) <> semi
          | otherwise               = empty
          where alt                 = findAttr env tc altInit
        initcall
          | t == tR                 = text "return" <+> methodtable env n <> dot <> gen env initKW <> text ".?" <> parens (gen env1 tmpV <> comma <+> gen env1 (retobj args)) <> semi
          | otherwise               = text "_ =" <+> methodtable env n <> dot <> gen env initKW <> text ".?" <> parens (gen env1 tmpV <> comma' (gen env1 args)) <> semi $+$
                                      text "return" <+> gen env tmpV <> semi
        retobj (PosArg e p)         = PosArg (eCall (tApp (eQVar primCONSTCONT) [tObj]) [eVar tmpV, e]) p
        env1                        = ldefine ((tmpV, NVar tObj) : envOf pars) env
        -- The raw entry that the header declares for an initializer with
        -- optional scalar parameters takes them tagged: box them for the
        -- constructor.
        optionalCon
          | not (inBuiltin env), CG.optionalConstructorRow r,
            Just _ <- CG.optionalInitializerDef b
                                    = text "export fn" <+> zident (symbol env (Derived n suffixNew) ++ "_optional") <>
                                      parens (commaSep id [ gen env pn <> colon <+> maybe (storageType env pt) (optType env) (CG.optionalScalar pt) | (pn,pt) <- pts ]) <+>
                                      text "callconv(.c)" <+> gen env tRes <+> char '{' $+$
                                      nest 4 (text "return" <+> newcon' env (NoQ n) <>
                                              parens (commaSep id [ maybe (gen env pn) (\s -> zCast env pt (gen env pn <> text ".box()")) (CG.optionalScalar pt)
                                                                  | (pn,pt) <- pts ]) <> semi) $+$
                                      char '}'
          | otherwise               = empty
        pts                         = zip paramNames (CG.rowTypes r)

tmpV                                = CG.tmpV
tSerialstate                        = CG.tSerialstate
primStepSerialize                   = CG.primStepSerialize
primStepDeserialize                 = CG.primStepDeserialize
primValSerialize                    = CG.primValSerialize
primValDeserialize                  = CG.primValDeserialize

-- The struct that the module's own Zig has for class n
extStruct env n                     = text "ext." <> declName (topName (fromJust $ thismod env) n)

-- The struct that the objects of class n of the module are made with
objectStruct env n b
  | definedInExt env n b            = extStruct env n
  | otherwise                       = zstructRef env (NoQ n)

-- An object of class n of the module, in the kind of the collector that its
-- struct gives (CG.acton_new)
act_new env n                       = text "rt.new" <> parens (zstructRef env (NoQ n) <> comma <+> tableRef env (NoQ n))

comma' x                            = if isEmpty x then empty else comma <+> x

-- Class method tables -------------------------------------------------------------------------------

initTables env []                   = empty
initTables env (Decl _ ds : ss)     = vcat [ initOne n q as b | Class _ n q as b _ ddoc <- ds ] $+$
                                      initTables env1 ss
  where env1                        = gdefine (envOf ds) env
        initOne n q as b
          | Just spec@(family,_) <- CG.sharedClosureSpec env1 (NoQ n)
                                    = rtn (render (CG.sharedHelper family "class_init")) <> parens (hsep $ punctuate comma $
                                        [ tableAddr env1 (NoQ n), text "@constCast" <> parens (doubleQuotes (text (symbol env1 n))) ] ++
                                        shapeArg family spec ++
                                        [ char '&' <> genTopName env1 (methodname n $ CG.sharedPrimary family),
                                          char '&' <> genTopName env1 (methodname n deserializeKW) ]) <> semi $+$
                                      -- Its objects have the layout of the family's payload
                                      text "if" <+> parens (descr <+> text "== 0") <+> descr <+> equals <+>
                                        text "rt.descriptor" <> parens (rtn (render (CG.sharedPayload spec))) <> semi
          | otherwise               = char '{' $+$ nest 4 (initClassBase env1 n q as cDefined $+$ describe $+$ initClass cDefined env1 n q b) $+$ char '}'
          where cDefined            = definedInC env n b
                -- C describes the objects of a class whose struct it has
                describe
                  | cDefined        = zExtern env1 (nativeDescribeName n) (text "*const fn () callconv(.c) void") <> text "();"
                  | otherwise       = text "if" <+> parens (descr <+> text "== 0") <+> descr <+> equals <+> text "rt.descriptor" <> parens (objectStruct env1 n b) <> semi
                descr               = tableVal env1 (NoQ n) <> text ".class.descriptor"
        shapeArg CG.SharedAction{} _ = []
        shapeArg _ spec             = [text "rt.shape" <> parens (doubleQuotes (CG.sharedPayload spec))]
initTables env (s : ss)             = initTables env ss

initGlobalChunks env stmts          = (vcat defs, vcat calls)
  where chunks                      = chunksOf CG.globalsPerChunk (initGlobalDocs env stmts)
        chunkName k                 = zident (topName (fromJust $ thismod env) initKW ++ "$g" ++ show k)
        defs                        = [ text "fn" <+> chunkName k <> text "() void {" $+$ nest 4 (vcat chunk) $+$ text "}"
                                      | (k,chunk) <- zip [0 :: Int ..] chunks ]
        calls                       = [ chunkName k <> text "();" | k <- [0 .. length chunks - 1] ]

initGlobalDocs env []               = []
initGlobalDocs env (Decl _ ds:ss)   = initGlobalDocs (gdefine (envOf ds) env) ss
initGlobalDocs env (Signature{}:ss) = initGlobalDocs env ss
initGlobalDocs env (s:ss)           = initGlobalDoc env s : initGlobalDocs (gdefine (excludeDefined env (envOf s)) env) ss

initGlobalDoc env (Assign _ [PVar _ n (Just t)] e)
  | not (n `HashSet.member` localDefined env)
                                    = genTopName env n <+> equals <+> witnessRhs env n t e (declRhs env t e) <> semi
initGlobalDoc env s                 = text "{" $+$ nest 4 (genStmt env s $+$
                                      vcat [ genTopName env n <+> equals <+> genLocal env n <> semi | (n,_) <- excludeDefined env (envOf s) ]) $+$ text "}"

initClassBase env c q as cDefined   = table <> text ".class.name =" <+> doubleQuotes (text (symbol env c)) <> semi $+$
                                      table <> text ".class.superclass =" <+> super <> semi $+$
                                      vcat [ inherit c' n | (c',n) <- inheritedAttrs env (NoQ c) ]
  where table                       = tableVal env (NoQ c)
        super                       = if null as then text "null" else char '&' <> tableVal env (tcname $ head as) <> text ".class"
        inherit c' n                = slot <+> equals <+> text "@ptrCast" <> parens implementation <> semi
          where implementation
                  | cDefined        = zExtern env (methodname c n) (text "@typeInfo(@TypeOf(" <> slot <> text ")).optional.child")
                  | otherwise       = tableVal env c' <> dot <> gen env n
                slot                = table <> dot <> gen env n

-- cDefined: C defines the serialization of the class, which nativeDecls links,
-- and registers it
initClass cDefined env c q []       = vcat [ methodtable env c <> dot <> gen env n <+> equals <+> text "@ptrCast" <> parens ((if cDefined then empty else char '&') <> genTopName env (methodname c n)) <> semi | n <- [serializeKW,deserializeKW] ] $+$
                                      if cDefined then empty else text "rt.register" <> parens (tableRef env (NoQ c)) <> semi
initClass cDefined env c q (Decl _ ds : ss)
                                    = vcat [ methodAssign env c q n | Def{dname=n} <- ds ] $+$
                                      initClass cDefined env1 c q ss
  where env1                        = gdefine (envOf ds) env
initClass cDefined env c q (Signature{} : ss)
                                    = initClass cDefined env c q ss
initClass cDefined env c q (s : ss)
  | isNotImpl s                     = initClass cDefined env c q ss
  | otherwise                       = genStmt env s $+$
                                      vcat [ methodtable env c <> dot <> gen env n <+> equals <+> genLocal env n <> semi | (n,_) <- te ] $+$
                                      initClass cDefined env1 c q ss
  where te                          = excludeDefined env (envOf s)
        env1                        = ldefine te env

methodAssign env c q n
  | CG.isClosureName c, n == initKW = methodtable env c <> dot <> gen env n <+> text "= null;"
  | Just helper <- Map.lookup (c,n) (CG.closureAdaptersX $ envX env)
                                    = methodtable env c <> dot <> gen env n <+> equals <+> text "@ptrCast" <> parens (char '&' <> genTopName env helper) <> semi
  | otherwise                       = methodtable env c <> dot <> gen env n <+> equals <+> text "@ptrCast" <> parens (char '&' <> genTopName env (methodname c n)) <> semi

-- Statements -----------------------------------------------------------------------------------------

-- Suites stop emitting after a statement that provably never falls through:
-- Zig rejects (comptime-known) unreachable code, which the C backend can
-- leave behind freely.
genSuite :: GenEnv -> Suite -> Doc
genSuite env []                     = empty
genSuite env (initIter : loop : ss)
  | Just plan <- CG.countedRangeLoop env initIter loop ss
                                    = genLoop env ss plan $+$ genSuite env ss
genSuite env (s:ss)
  | fallsThroughS s                 = genStmt env s $+$ genSuite (declare (excludeDefined env (envOf s)) $ CG.genEnvAfter env s) ss
  | otherwise                       = genStmt env s

-- Zig gives a variable one type, that of its first assignment. In Acton a
-- later assignment, such as another except clause, can give it another.
declare te env                      = declareAs [ (n, render (storageType env t)) | (n,NVar t) <- te ] env

declareAs vs env                    = modX env $ \x -> x{ CG.declaredX = foldl first (CG.declaredX x) vs }
  where first m (n,t)               = Map.insertWith (\_ old -> old) n t m

declaredType env n                  = Map.lookup n (CG.declaredX $ envX env)

-- Whether a Zig type is that of a reference
isRef t                             = take 2 t == "?*" || t == "rt.Word"

-- Does control continue after this statement, by Zig's reachability rules?
fallsThroughS Return{}              = False
fallsThroughS Break{}               = False
fallsThroughS Continue{}            = False
fallsThroughS (Expr _ e)            = not (isRAISE e)
-- a lifted sync-try call site always falls through structurally (tag 0)
fallsThroughS (If _ [Branch e _] _)
  | isPUSH (pushUnwrap e)           = True
fallsThroughS (If _ bs els)
  | null els                        = True
  | otherwise                       = any (\(Branch _ ss) -> fallsThrough ss) bs || fallsThrough els
fallsThroughS (While _ (Bool _ True) b [])
                                    = anyBreakTop b
fallsThroughS _                     = True

-- A suite falls through only when every statement does (rendering truncates
-- after the first diverting statement)
fallsThrough ss                     = all fallsThroughS ss

-- Top-level break within a loop body (descending into ifs and sync-try
-- bodies, whose relays re-emit the break, but not into nested loops)
anyBreakTop ss                      = any brk ss
  where brk Break{}                 = True
        brk (If _ bs els)           = any (\(Branch _ b) -> anyBreakTop b) bs || anyBreakTop els
        brk _                       = False

genStmt env (Decl _ ds)             = empty
genStmt env s
  | Just (n, it, ml) <- CG.nextMaybeLocal env s
                                    = genNextMaybeLocal env n it ml
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | Just spec <- lookup n (CG.stackIteratorsX $ envX env),
    Just (actual, _, src) <- CG.builtinIteratorSource env t e, actual == spec
                                    = genStackIterator env n t spec src
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | ret env /= tR,
    isNormalizedForIterator n,
    Just r <- CG.rangeIterSource env t e,
    Just args <- CG.rawRangeArgs env r
                                    = genStackRange env n t args
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | not (n `HashSet.member` localDefined env)
                                    = text "var" <+> genLocal env n <> colon <+> storageType env t <+> equals <+> rhs <> semi $+$
                                      text "_ = &" <> genLocal env n <> semi
  where rhs                         = witnessRhs env n t e (declRhs env t e)
genStmt env s                       = vcat [ text "var" <+> genLocal env n <> colon <+> storageType env t <+> equals <+> text "undefined" <> semi $+$
                                             text "_ = &" <> genLocal env n <> semi | (n,NVar t) <- te ] $+$
                                      genS env1 s
  where te                          = [ (n,i) | (n,i) <- excludeDefined env (envOf s), not (CG.isListIterator env (eVar n)) ]
        env1                        = declare te $ ldefine te env

-- C allows implicit pointer conversion at initialization; the static C type
-- of the rhs can legitimately differ from the declared type (e.g. optional
-- lowering types slots as B_NoneType).  Force the pointer cast for boxed
-- declarations.
declRhs env t (None _)              = text "null"
declRhs env t e                     = genValue env t (expAs env t e)

-- The value e where the context gives its type, that of t: a scalar, raw or
-- in a box as e is, or another reference
genValue env t e
  | not (B.isUnboxable t')          = genInto env t e
  | TUnboxed{} <- t                 = gen env e
  | rawExpr env e || t' == tFixed8  = gen env e
  | boxed e                         = intoType env (render (refTo (boxType env t'))) e
  | otherwise                       = gen env e
  where t'                          = boxedRepType t
        boxed (Paren _ x)           = boxed x
        boxed Box{}                 = True
        boxed x                     = boxedExpr env x

genS env s | isNotImpl s            = text "//" <+> text "NotImplemented"
genS env (Expr _ Strings{})         = empty
genS env (Expr _ e)
  | Var{} <- value e                = empty
  | isRAISE e                       = genExp' env e <> semi
  | isDROP e                        = genExp' env e <> semi
  where value e                     = case pushUnwrap e of
                                        Call _ (TApp _ (Var _ q) _) (PosArg x PosNil) KwdNil | q == primCAST -> value x
                                        x -> x
genS env (Expr _ e)
  | Just (slot, Just value) <- verifiedAccess env (pushUnwrap e)
                                    = slot <+> equals <+> value <> semi
genS env (Expr _ e)                 = text "_ =" <+> genExp' env e <> semi
genS env (Assign _ [p] e)
    | PVar _ n _ <- p, Just t' <- declaredType env n, isRef t'
                                    = gen env p <+> equals <+> intoType env t' (expAs env t e) <> semi
    | isUnboxedRep t                = gen env p <+> equals <+> gen env e <> semi
    | otherwise                     = gen env p <+> equals <+> zAssignRhs env t e <> semi
  where t                           = typeOf env p
genS env (AugAssign _ tg op e)      = genAug env tg op e
genS env (MutAssign _ (Dot _ r a) e)
  | Just (s,q) <- optFieldOf env r a = optField env "set" s q (genReceiver env r) a (Just $ genOptRaw env s e) <> semi
genS env (MutAssign _ tg e)
  | Dot _ r _ <- tg,
    CG.needsWriteBarrier env r t e  = if atom r then text "rt.store" <> parens (char '&' <> genTarget env tg <> comma <+> rhs) <> semi
                                      else genStore env (genTarget env tg) rhs
  | otherwise                       = genTarget env tg <+> equals <+> rhs <> semi
  where t                           = targetType env tg
        -- The value cannot change which object a local variable names
        atom (Paren _ e)            = atom e
        atom Var{}                  = True
        atom _                      = False
        -- Lifted witness initializers store super-witnesses in fields.
        rhs
          | isUnboxedRep t          = genExp env t e
          | otherwise               = case tg of
                                        Dot _ _ n     -> witnessRhs env n t e (zAssignRhs env t e)
                                        Var _ (NoQ n) -> witnessRhs env n t e (zAssignRhs env t e)
                                        _             -> zAssignRhs env t e

genS env (Pass _)                   = empty
genS env (Return _ Nothing)         = genReturn env (text "null")
genS env (Return _ (Just e))
  | Just valT <- CG.maybeOut env    = genMaybeReturn env valT e
  | ret env == tR                   = genReturn env (genExp env tR e)
  | otherwise                       = genReturn env (genValue env (ret env) (expAs env (ret env) e))
genS env (Break _)                  = genLoopExit env "break" ".broke"
genS env (Continue _)               = genLoopExit env "continue" ".continued"
genS env (If _ (Branch (Bool _ True) [Pass _] : _) _)
                                    = empty
genS env s@(If _ [Branch e body] els)
  | isPUSH (pushUnwrap e)           = zSyncTry env body els
genS env (If _ (b:bs) b2)           = genBranch env "if" b $+$ vcat (map (genBranch env "else if") bs) $+$ genElse env b2
genS env (While _ c [If _ [Branch entry [Pass _]] [Break _], next, If _ [Branch test consumer] [Break _]] [])
  | isTrue c, isTrue entry,
    Just (n, it, ml) <- CG.nextMaybeLocal env next,
    IsInstance _ (Var _ (NoQ n')) just <- pushUnwrap test, n' == n, unalias env just == qnJust
                                    = genIteration env n it ml (CG.genEnvAfter env next) consumer
  where isTrue e                    = case pushUnwrap e of
                                        Bool _ True -> True
                                        _           -> False
genS env (While _ e b [])           = genBranchW env (Branch e b)
genS env Signature{}                = empty
genS env s                          = error ("CodeGenZig.genS: " ++ show s)

-- lv = v with the write barrier, v evaluated first as in ACTON_STORE_ATTR
genStore env lv v                   = braces (text "const" <+> zident "$stored" <> colon <+> text "@TypeOf" <> parens lv <+> equals <+> v <> semi <+>
                                              text "rt.store" <> parens (char '&' <> lv <> comma <+> zident "$stored") <> semi)

isDROP (Call _ (Var _ x) _ _)       = x == primDROP
isDROP _                            = False

-- C allows implicit pointer conversion in assignments (the static C types of
-- lhs and rhs can differ, e.g. CPS $Box-ing a parameter).  @ptrCast with the
-- result type inferred from the assignment context restores that.
-- The value stored in witness 'n': the static object of a builtin witness
-- class constructed without arguments (CG.staticWitnessName), else 'other'.
witnessRhs env n t e other
  | isWitness n,
    (Just nm,as) <- staticWitnessName e
                                    = text "@ptrCast" <> parens (witnessPath env nm as)
  | otherwise                       = other

zAssignRhs env t (None _)           = text "null"
zAssignRhs env t e                  = genValue env t (expAs env t e)


nextOutPar                          = (zident "$next_out", text "*rt.Word")

nextOut env
  | inLiftedBody env                = zctxV env <> dot <> zident "$next_out"
  | otherwise                       = zident "$next_out"

-- Iterator methods expose the C boolean/out-parameter ABI, while ordinary
-- expressions retain the language's maybe value.
genMaybeReturn env valT e           = text "{" $+$
                                      nest 4 (text "const" <+> tmp <+> equals <+> genExp env (tMaybe valT) e <> semi $+$
                                              text "if" <+> parens (text "rt.isinstance" <> parens (tmp <> comma <+> tableRef env qnJust)) <+> text "{" $+$
                                              nest 4 (nextOut env <> text ".* = @ptrCast(" <> zCast env (tJust valT) tmp <> arrow <> text "val);" $+$ genReturn env (text "true")) $+$
                                              text "} else {" $+$ nest 4 (genReturn env (text "false")) $+$ text "}") $+$ text "}"
  where tmp                         = zident ("$next_result" ++ show (blkDepth env))

-- Return: inside a lifted try-body, store the value through the captured ret
-- slot and relay tag 1 to the caller.
genReturn env d
  | inLiftedBody env                = capRef env retSlot <+> equals <+> d <> semi $+$ text "return .returned;"
  | otherwise                       = text "return" <+> d <> semi

-- Break/continue: legal when a loop encloses us within the current (lifted)
-- context; otherwise relay the verdict out of the lifted body.
genLoopExit env kw tag
  | loopsHere env > 0               = text kw <> semi
  | inLiftedBody env                = text ("return " ++ tag) <> semi
  | otherwise                       = text kw <> semi

genBranch env kw (Branch e b)       = (text kw <+> parens (genBool env e) <+> char '{') $+$ nest 4 (genSuite env b) $+$ char '}'

genBranchW env (Branch e b)         = (text "while" <+> parens (genBool env e) <+> char '{') $+$ nest 4 (genSuite env1 b) $+$ char '}'
  where env1                        = pushV mLoop env

genElse env []                      = empty
genElse env b                       = (text "else" <+> char '{') $+$ nest 4 (genSuite env b) $+$ char '}'

-- A try whose body runs in one continuation. The runtime runs the body, a
-- function of its own, under a setjmp frame in C (rt.attempt), and tells how
-- it ended. The variables that the body uses are the fields of a struct: the
-- values of those that it only reads, the addresses of those that it
-- assigns. A return, break or continue that leaves the body stores its value
-- and tells the caller, which carries it out.
zSyncTry env body els               = text "{" $+$ nest 4 inner $+$ text "}"
  where d                           = show (blkDepth env)
        tryT                        = zident ("$Try" ++ d)
        exV                         = zident ("$raised" ++ d)
        self                        = zctxV envB
        state                       = zident ("$state" ++ d)
        caps                        = nub [ n | n <- free body ++ bound body, n `HashSet.member` localDefined env ]
        written                     = assigned body
        withRet                     = inFn env && any returns body
        envB                        = enterBody ([ if n `elem` written then n else byValue n | n <- caps ] ++ [retSlot | withRet]) env
        value n                     = n `notElem` written && n /= retSlot
        -- The variable of the frame that n is in: this body has an address
        -- itself of what the body around it assigns
        ref n | isCaptured env n, byValue n `notElem` capturedHere env
                                    = zctxV env <> dot <> genLocal env n
              | isCaptured env n    = char '&' <> capRef env n
              | otherwise           = char '&' <> genLocal env n
        variable n | isCaptured env n = capRef env n
                   | otherwise      = genLocal env n
        val n | isCaptured env n    = capRef env n
              | otherwise           = genLocal env n
        used                        = caps ++ [ retSlot | withRet ]
        field n | value n           = genLocal env n <> colon <+> typeOfVar n (val n) <> comma
                | otherwise         = genLocal env n <> colon <+> char '*' <> typeOfVar n (variable n) <> comma
        typeOfVar n d
          | isNothing (CG.maybeLocal env n),
            Just t <- declaredType env n
                                    = text t
          | otherwise               = text "@TypeOf" <> parens d
        init n  | value n           = dot <> genLocal env n <+> equals <+> val n
                | otherwise         = dot <> genLocal env n <+> equals <+> ref n
        outF                        = [ zident "$next_out" <> text ": *rt.Word," | isJust (CG.maybeOut env) ]
        outI                        = [ dot <> zident "$next_out" <+> equals <+> nextOut env | isJust (CG.maybeOut env) ]
        inits                       = map init used ++ outI
        inner                       = text "const" <+> tryT <+> equals <+> text "struct {" $+$
                                      nest 4 (vcat (map field used ++ outF) $+$
                                              text "pub fn __body__(" <> state <> text ": rt.Word) callconv(.c) rt.Exit {" $+$
                                              nest 4 (text "var" <+> self <> text ": *@This() = @ptrCast(@alignCast(" <> state <> text "));" $+$
                                                      text "_ = &" <> self <> semi $+$
                                                      genSuite envB body $+$
                                                      (if fallsThrough body then text "return .ended;" else empty)) $+$
                                              text "}") $+$
                                      text "};" $+$
                                      text "switch (rt.attempt(" <> tryT <> comma <+> (if null inits then text ".{}" else text ".{" <+> commaSep id inits <+> text "}") <> text ")) {" $+$
                                      nest 4 (text ".ended => {}," $+$
                                              (if withRet then text ".returned =>" <+> (if inLiftedBody env then text "return .returned" else text "return" <+> genLocal env retSlot) <> comma else empty) $+$
                                              (if any (escapes isBreak) body then text ".broke =>" <+> leave "break" ".broke" <> comma else empty) $+$
                                              (if any (escapes isContinue) body then text ".continued =>" <+> leave "continue" ".continued" <> comma else empty) $+$
                                              text ".raised => |" <> exV <> text "| {" $+$
                                              nest 4 (zSyncElse (pushBlk env) exV els) $+$
                                              text "}," $+$
                                              (if withRet && any (escapes isBreak) body && any (escapes isContinue) body then empty else text "else => unreachable,")) $+$
                                      text "}"
        leave kw tag
          | loopsHere env > 0       = text kw
          | otherwise               = text "return" <+> text tag
        isBreak Break{}             = True
        isBreak _                   = False
        isContinue Continue{}       = True
        isContinue _                = False

-- Whether statement s has a return, also in the body of a loop or a try
returns Return{}                    = True
returns (If _ bs els)               = or [ any returns b | Branch _ b <- bs ] || any returns els
returns (While _ _ b els)           = any returns b || any returns els
returns _                           = False

-- Whether statement s has a break or continue (p) that leaves it
escapes p (If _ bs els)             = or [ any (escapes p) b | Branch _ b <- bs ] || any (escapes p) els
escapes p s                         = p s

-- The handler side: rewrite the leading `x = $POP()` to consume the
-- exception returned by $sync_try (the helper already popped the frame).
zSyncElse env exV (Assign _ [PVar _ x (Just t)] rhs : ss)
  | isPOPcall (pushUnwrap rhs),
    x `HashSet.member` localDefined env
                                    = gen env (PVar NoLoc x (Just t)) <+> equals <+> raised <> semi $+$
                                      genSuite env ss
  | isPOPcall (pushUnwrap rhs)      = text "var" <+> gen env1 x <> colon <+> storageType env t <+> equals <+> raised <> semi $+$
                                      text "_ = &" <> gen env1 x <> semi $+$
                                      genSuite env1 ss
  where isPOPcall (Call _ (Var _ f) _ _) = f == primPOP
        isPOPcall _                 = False
        raised                      = text "@ptrCast(@alignCast" <> parens exV <> text ")"
        env1                        = ldefine [(x, NVar t)] env
zSyncElse env exV ss                = error ("CodeGenZig.zSyncElse: unexpected handler shape: " ++ show (take 1 ss))

-- Augmented assignment: expanded to tg = tg <op> e, with raw-op semantics
-- matching the C backend (u1 masking included).
genAug env tg op e
  | boxedRepType t == tU1,
    Just d <- genU1RawAugOp env op tg e
                                    = genTarget env tg <+> equals <+> d <> semi
  | otherwise                       = genTarget env tg <+> equals <+> genRawAugOp env op (genTarget env tg) t e <> semi
  where t                           = targetType env tg

genRawAugOp env op tgDoc t e
  | op == PowA                      = zRawPow env t' tgDoc (genRawExpr env e)
  | op == ModA, isIntType           = zCheckedArith env "mod" t' tgDoc (genRawExpr env e)
  | op == ModA                      = text "@mod" <> parens (tgDoc <> comma <+> genRawExpr env e)
  | op == EuDivA, isIntType         = zCheckedArith env "floordiv" t' tgDoc (genRawExpr env e)
  | op == EuDivA                    = text "@divFloor" <> parens (tgDoc <> comma <+> genRawExpr env e)
  | op == DivA                      = tgDoc <+> text "/" <+> genRawExpr env e
  | op == ShiftLA                   = text "std.math.shl" <> parens (text tzig <> comma <+> tgDoc <> comma <+> genRawExpr env e)
  | op == ShiftRA                   = text "std.math.shr" <> parens (text tzig <> comma <+> tgDoc <> comma <+> genRawExpr env e)
  | otherwise                       = tgDoc <+> augop op <+> genRawExpr env e
  where t'                          = boxedRepType t
        isIntType                   = t' `notElem` [tFloat, tFixed8]
        tzig                        = unboxed_zig_type t'
        augop PlusA                 = if isIntType then text "+%" else text "+"
        augop MinusA                = if isIntType then text "-%" else text "-"
        augop MultA                 = if isIntType then text "*%" else text "*"
        augop BAndA                 = text "&"
        augop BOrA                  = text "|"
        augop BXorA                 = text "^"
        augop o                     = error ("CodeGenZig.genAug: unexpected op " ++ show o)

genU1RawAugOp env PlusA tg e        = Just $ genU1Norm (genU1RawAug2 env "+%" tg e)
genU1RawAugOp env MinusA tg e       = Just $ genU1Norm (genU1RawAug2 env "-%" tg e)
genU1RawAugOp env MultA tg e        = Just $ genU1Norm (genU1RawAug2 env "*%" tg e)
genU1RawAugOp env PowA tg e         = Just $ zRawPow env tU1 (genTarget env tg) (genRawExpr env e)
genU1RawAugOp env ModA tg e         = Just $ genU1Norm (zCheckedArith env "mod" tU1 (genTarget env tg) (genRawExpr env e))
genU1RawAugOp env EuDivA tg e       = Just $ genU1Norm (zCheckedArith env "floordiv" tU1 (genTarget env tg) (genRawExpr env e))
genU1RawAugOp env BOrA tg e         = Just $ genU1Norm (genU1RawAug2 env "|" tg e)
genU1RawAugOp env BXorA tg e        = Just $ genU1Norm (genU1RawAug2 env "^" tg e)
genU1RawAugOp env BAndA tg e        = Just $ genU1Norm (genU1RawAug2 env "&" tg e)
genU1RawAugOp env ShiftLA tg e      = Just $ genU1Norm (text "std.math.shl" <> parens (text "u8" <> comma <+> genTarget env tg <> comma <+> genRawExpr env e))
genU1RawAugOp env ShiftRA tg e      = Just $ genU1Norm (text "std.math.shr" <> parens (text "u8" <> comma <+> genTarget env tg <> comma <+> genRawExpr env e))
genU1RawAugOp _ _ _ _               = Nothing

genU1RawAug2 env op tg e            = genTarget env tg <+> text op <+> genRawExpr env e

genU1Norm d                         = parens (parens d <+> text "& 1")

-- Calls ----------------------------------------------------------------------------------------------

-- The arguments of a method by row, the types of its parameters. The
-- environment puts the witness of a quantified method before self, and its
-- definition after it: the parameters then take their types from Zig.
genSlotArgs env row p
  | and (zipWith fits (rows row) (posargs p))
                                    = genCallPosArgs env row p
  | otherwise                       = commaSep id (zipWith arg (rows row) (posargs p))
  where rows (TRow _ _ _ t _ r)     = t : rows r
        rows _                      = []
        fits TUnboxed{} _           = True
        fits t e                    = case render (gen env t) of
                                        "rt.Word" -> not (witness e)
                                        t'        -> maybe True (== t') (refType env e)
        witness (Var _ (NoQ n))     = isWitness n
        witness _                   = False
        arg t@TUnboxed{} e          = genCallArg env t e
        arg _ e                     = zArgW env e

genCallPosArgs env (TRow _ _ _ t _ r) (PosArg e PosNil)
                                    = genCallArg env t e
genCallPosArgs env (TRow _ _ _ t _ r) (PosArg e p)
                                    = genCallArg env t e <> comma <+> genCallPosArgs env r p
genCallPosArgs env _ p              = gen env p

-- The arguments of a function of the runtime, which takes any reference
genPrimArgs env (TRow _ _ _ t _ r) (PosArg e p)
                                    = arg <> (if p == PosNil then empty else comma <+> genPrimArgs env r p)
  where arg                         = case t of
                                        TUnboxed{} -> genCallArg env t e
                                        _          -> genLoose env e
genPrimArgs env _ p                 = gen env p

genUCallPosArgs env (TRow _ _ _ t _ r) (PosArg e PosNil)
                                    = genUCallArg env t e
genUCallPosArgs env (TRow _ _ _ t _ r) (PosArg e p)
                                    = genUCallArg env t e <> comma <+> genUCallPosArgs env r p
genUCallPosArgs env _ p             = gen env p

genCallArg env TUnboxed{} e@UnBox{} = gen env e
genCallArg env (TUnboxed _ t) (Box _ e)
  | boxedExpr env e                 = gen env (UnBox t e)
  | otherwise                       = gen env e
genCallArg env (TUnboxed _ t) e
  | rawExpr env e                   = gen env e
  | otherwise                       = gen env (B.unbox t e)
genCallArg env t e                  = genInto env t e

genUCallArg env t e
  | B.isUnboxable t'                = genRawExpr env e
  | otherwise                       = genInto env t e
  where t'                          = boxedRepType t

-- Functions of rt that take an argument of any type, where @ptrCast has no
-- type to infer
anytypePrims                        = ["R_CONT", "R_DONE", "R_FAIL", "R_WAIT", "SKIPRES"]

-- An argument whose parameter has another type than e has in Acton
zArgW env (None _)                  = text "null"
zArgW env e                         = text "@ptrCast(@alignCast" <> parens (genLoose env e) <> text ")"

genRawExpr env e
  | Just n <- CG.maybeJustValueExpr env e
                                    = genMaybePayloadRaw env (typeOf env e) n
  | rawExpr env e                   = gen env e
  | B.isUnboxable t                 = gen env (B.unbox t e)
  | otherwise                       = gen env e
  where t                           = boxedRepType (typeOf env e)

genRawExprAs env t e
  | Just n <- CG.maybeJustValueExpr env e
                                    = genMaybePayloadRaw env t n
  | rawExpr env e                   = gen env e
genRawExprAs env t (Box _ e)
  | boxedExpr env e                 = gen env (B.unbox t' e)
  | otherwise                       = genRawExprAs env t' e
  where t'                          = boxedRepType t
genRawExprAs env t e                = gen env (B.unbox t' e)
  where t'                          = boxedRepType t

genCall env ts f p
  | Var _ q <- f, q == primFixed8Make,
    Just (a,i) <- CG.floatLoad8 p   = text "rt.loadFloats" <> parens (gen env a <> comma <+> genRawExprAs env tInt i)
  | Just (slot, Nothing) <- verifiedAccess env (Call NoLoc (tApp f ts) p KwdNil)
                                    = slot
genCall env [] (TApp _ e ts) p      = genCall env ts e p
genCall env [_,t@TUnboxed{}] (Var _ n) (PosArg e PosNil)
  | n == primCAST                   = gen env e    -- the raw value stays the same
genCall env [_,t] (Var _ n) (PosArg e@(None _) PosNil)
  | n == primCAST                   = text "null"
genCall env [_,t] (Var _ n) (PosArg e PosNil)
  | n == primCAST                   = castTo env t e
genCall env ts (Var _ n) (PosArg e PosNil)
  | n == primISNONE0                = zIsNone env True (PosArg e PosNil)
  | n == primISNOTNONE0             = zIsNone env False (PosArg e PosNil)
genCall env [row] (Var _ n) (PosArg s@Strings{} (PosArg tup PosNil))
  | n == primFORMAT                 = text "rt.FORMAT_len" <> parens (zigBytes fmt <> comma <+> pretty (length fmt) <> castLit env s (flatten tup))
  where fmt                         = CG.literalTokenBytes (sval (formatLit s))
        flatten (Tuple _ p KwdNil)  = p
        flatten e                   = foldr PosArg PosNil $ map (DotI l0 e) [0..]
genCall env [t] (Var _ n) PosNil
  | n == primNEWACTOR               = zNewActor env t
genCall env ts (Var _ n) (PosArg e (PosArg ix PosNil))
  | n == primUGetItem, [t] <- ts    = zCast env t (gen env n <> parens (zArgW env e <> comma <+> genRawExprAs env tInt ix))
  | n == primUGetItem               = gen env n <> parens (zArgW env e <> comma <+> genRawExprAs env tInt ix)
genCall env [TCon _ tc] (Var _ n) p@(PosArg e PosNil)
  | n == primInstallFinalizer       = text "rt.installFinalizer" <> parens (genLoose env e <> comma <+> genClass env e <> dot <> gen env cleanupKW <> comma <+>
                                                                            char '&' <> genTopName env (methodname (noq $ tcname tc) attr_finalizer))
genCall env ts e@(Var _ n@(GName m pn)) p
  | m == mPrim, nstr pn `elem` anytypePrims
                                    = gen env e <> parens (commaSep id (map (genLoose env) (posargs p)))
-- A builtin method that Boxing calls directly takes its witness first.
genCall env ts (Var _ n) (PosArg w p)
  | Just (tc, _) <- CG.generatedMethodClass env n ts,
    Just (TFun _ _ row _ _) <- CG.generatedMethodType env n ts
                                    = declRef env (CG.generatedMethodQName n) <> parens (zCast env (tCon tc) (staticWitnessValue env w) <> comma' (genCallPosArgs env row p))
genCall env ts (Var _ n) p
  | Just _ <- CG.generatedMethodClass env n ts
                                    = declRef env (CG.generatedMethodQName n) <> parens (gen env p)
genCall env ts e@(Var _ n) p
  | NClass{} <- info                = genNew env n p
  | n == primUFixedArrayGetFloat, PosArg fa (PosArg i PosNil) <- p
                                    = fixedArray env "getFloat" [asFixedArray env fa, gen env i]
  | NDef{} <- info, isPrim (unalias env n)
                                    = gen env e <> parens (genPrimArgs env r p)
  | NDef{} <- info                  = instCastCall env ts e r p
  where info                        = findQName n env
        TFun _ _ r _ _              = genCallableType env ts e
genCall env ts (Async _ e) p        = genCall env ts e p
genCall env ts e0@(Dot _ e n) p     = genDotCall env ts (snd $ schemaOf env e0) e n p
genCall env ts e p                  = gen env e <> parens (gen env p)

-- A call of a builtin worker (Acton.BuiltinCalls), with the type that Acton
-- gives the call if typed
genBuiltinCall _ env call w@BuiltinWorker{bwABI = OptionalShow ctype} (PosArg e PosNil)
                                    = parens (text lbl <> text ": {" <+> text "const" <+> v <> text ": ?*anyopaque =" <+> value e <> semi <+>
                                        text "break :" <> text lbl <+> text "if" <+> parens (v <+> text "!= null") <+> result <+> text "else rt.None_str.*; }")
  where lbl                         = blkLabel env
        env1                        = pushBlk env
        v                           = zident ("$show_value" ++ show (blkDepth env))
        value (None _)              = text "null"
        value e                     = text "@ptrCast" <> parens (gen env1 e)
        native                      = btn env (bwCName w) <> parens (zCastTo (refTo (btn env ctype)) v)
        -- str's own formatter returns its input, which can be a subclass.
        result                      = if bwType w == qnStr then text "rt.str_from_str" <> parens native else native
genBuiltinCall typed env0 call w p  = scope $ negateResult $ result $ worker <> parens (commaSep id args)
  where TFun _ _ r _ _              = sctype (bwSchema w)
        worker
          | take 1 (bwCName w) == "$" = rtn (bwCName w)
          | otherwise               = btn env0 (bwCName w)
        slices                      = [ (i,s) | (i,e) <- zip [0 :: Int ..] (posargs p), Just i == CG.builtinSliceArgument w,
                                                Just s <- [temporarySlice env0 e] ]
        -- the call is the value of a block that holds the slice
        env
          | null slices             = env0
          | otherwise               = pushBlk env0
        scope d
          | null slices             = d
          | otherwise               = parens (text lbl <> text ": {" <+> vcat (concat [ ds | (_,(ds,_)) <- slices ]) $+$
                                              text "break :" <> text lbl <+> d <> text "; }")
          where lbl                 = blkLabel env0
        converted                   = [ case lookup i slices of
                                          Just (_,d) -> d
                                          Nothing
                                            | i < bwContainerArgs w -> container t e
                                            | otherwise -> arg t e
                                      | (i,t,e) <- zip3 [0 :: Int ..] (rowTypes r) (posargs p) ]
        -- Boxing decides each argument's representation; the schema can
        -- name the boxed type of a raw argument.
        arg t e
          | rawExpr env e           = gen env e
          | otherwise               = genCallArg env t e
        ordered                     = if bwReverse w then reverse converted else converted
        args                        = ordered ++ map extraArg (bwExtraArgs w) ++ classArg
        extraArg "B_None"           = text "null"
        extraArg d                  = text d
        container t e               = case bwABI w of
                                        BoxedValue "B_tuple" -> intoType env "?*rt.tuple" e
                                        BoxedValue ty   -> intoType env (render (refTo (btn env ty))) e
                                        OptionalShow ty -> intoType env (render (refTo (btn env ty))) e
                                        _               -> arg t e
        classArg                    = case bwABI w of
                                        ListBuild q -> [resultClass q]
                                        _           -> []
        resultClass q               = char '&' <> tableVal env q <> text ".class"
        negateResult d              = if bwNegate w then char '!' <> parens d else d
        result d                    = case bwABI w of
                                        NativeCompare op -> parens (d <+> text op <+> char '0')
                                        ListBuild _ | bwMethod w /= reversedKW -> castResult d
                                        ListInplace -> castResult d
                                        _           -> d
        castResult d
          | typed                   = zCast env (boxedRepType $ typeOf env call) d
          | otherwise               = d
        rowTypes (TRow _ _ _ t _ r) = t : rowTypes r
        rowTypes _                  = []

-- Boxing can replace a witness constructor with a specialized static object
-- whose name is deliberately absent from the type environment.
staticWitnessValue env e           = case staticWitnessName e of
                                        (Just obj, path) -> witnessPath env obj path
                                        _                -> gen env e

-- The witness that the fields path of static witness n lead to, the last
-- field first
witnessPath env n path              = staticwitness env n <> hcat (zipWith field (dot : repeat arrow) (reverse path))
  where field sep f                 = sep <> gen env f

-- A new actor of the class of t
zNewActor env t                     = text "rt.newActor" <> parens (zstructRef env c <> comma <+> tableRef env c)
  where c                           = tcname (tcon t)

-- A call takes the callee as it is declared: an argument of a type variable
-- is an rt.Word, and so is the result.

-- The parameters and the result of function x as it is declared. A generic
-- function that the passes made up is called by the types of the call.
functionSig env ts x
  | null ts || not (madeUp (noq x)),
    Just (NDef sc _ _) <- nameInfo env x,
    TFun _ fx row _ result <- B.matchTypes (sctype sc) (sctype sc)
                                    = Just (row, exposeMsg fx result)
  | otherwise                       = Nothing

-- Those of the slot of method n in the methods table of class tc, without
-- self
slotSig env (TC c _) n
  | isJust (CG.sharedClosureSpec env c)
                                    = Nothing
slotSig env (TC c _) n              = case B.rtypeOf env1 c0 n of
                                        TFun _ fx row _ result -> Just (env1, c0, row, exposeMsg fx result)
                                        _                      -> Nothing
  where NClass q _ _ _ _            = findQName c env
        c0                          = TC c (map tVar $ qbound q)
        env1                        = defineTVars q env

-- The Zig type of a result, when it is a reference
resultRef env t
  | isUnboxedRep t || B.isUnboxable (boxedRepType t) && isRaw t || t == tR
                                    = Nothing
  | otherwise                       = Just (render (gen env t))
  where isRaw TUnboxed{}            = True
        isRaw _                     = False

-- The result of the call of f, when the callee tells its Zig type
callRef env f                       = case unwrap f of
                                        (Var _ x, ts)
                                          | isPrim (unalias env x) -> Nothing
                                          | Just (_, t) <- functionSig env ts x -> resultRef env t
                                        (Dot _ e n, _)
                                          | n /= nextKW, Just tc <- receiver e, not (isPrim (unalias env (tcname tc))),
                                            Just (env1, _, _, t) <- slotSig env tc n -> resultRef env1 t
                                        _ -> Nothing
  where unwrap (TApp _ f ts)        = let (g, ts') = unwrap f in (g, ts' ++ ts)
        unwrap (Paren _ f)          = unwrap f
        unwrap (Async _ f)          = unwrap f
        unwrap f                    = (f, [])
        receiver (Var _ x)
          | Just NClass{} <- nameInfo env x
                                    = Nothing
        receiver e                  = case boxedRepType (typeOf env e) of
                                        TCon _ tc -> Just tc
                                        TVar _ tv -> Just (findTVBound env tv)
                                        _         -> Nothing

instCastCall env ts e@(Var _ x) row p
  | Just (row', _) <- functionSig env ts x
                                    = gen env e <> parens (genCallPosArgs env row' p)
  | null ts                         = gen env e <> parens (genCallPosArgs env row p)
  | otherwise                       = zCastFn (zFunPtrTypeNN env t) (functionAddr env x) <> parens (genCallPosArgs env row p)
  where t                           = B.matchTypes (typeInstOf env ts e) (typeInstOf env (map (\_ -> tWild) ts) e)

-- Outside its module a function is known by its address
functionAddr env n                  = case unalias env n of
                                        GName m _ | not (isOwn env m) -> declRef env n
                                        _ -> char '&' <> gen env n

genNew env n p
  | Just spec <- CG.sharedClosureSpec env n
                                    = text "rt.closure" <> parens (zstructRef env n <> comma <+> tableRef env n <> comma <+>
                                                                   text ".{" <+> commaSep id (map (zWordArg env) (posargs p)) <+> text "}")
  | isPrim (unalias env n)          = newcon' env n <> parens (genPrimArgs env r p)
  | otherwise                       = newcon' env n <> parens (genUCallPosArgs env r p)
  where TFun _ _ r _ _              = sctype $ fst $ schemaOf env (Var NoLoc n)

-- Match the C backend's raw numeric constructor path, including checked
-- narrowing and its ValueError messages. Dynamic atom inputs still use the
-- ordinary C constructor.
genRawNumericConstructor env dst (PosArg e PosNil)
  | Just (src, e') <- CG.rawNumericSource env e,
    dst == tFloat,
    src == tFloat || src `elem` CG.fixedIntegralTypes
                                    = Just $ genRawNumericCast env src dst e'
genRawNumericConstructor env dst (PosArg e (PosArg (None _) PosNil))
  | Just (src, e') <- CG.rawNumericSource env e,
    dst `elem` CG.fixedIntegralTypes,
    src `elem` CG.fixedIntegralTypes = Just $ genRawNumericCast env src dst e'
genRawNumericConstructor _ _ _      = Nothing

genRawNumericCast env src dst e
  | src == dst                     = raw
  | dst == tFloat                  = text "@as(f64, @floatFromInt(" <> raw <> text "))"
  | Just (ss, sb) <- CG.fixedIntegralInfo src,
    Just (ds, db) <- CG.fixedIntegralInfo dst
                                   = text "@as" <> parens (text (unboxed_zig_type dst) <> comma <+>
                                       text "@intCast" <> parens (if CG.safeIntegralCast ss sb ds db then raw else checked ss ds db))
  where raw                        = genRawExprAs env src e
        checked ss ds db           = text "rt.convert" <> parens (boxType env dst <> comma <+> text "@as" <> parens (text (unboxed_zig_type src) <> comma <+> raw))

genDotCall env ts dec e@(Var _ x) n p
  | NClass q _ _ _ _ <- info,
    Just d <- dec,
    not (isPrim (unalias env x)),
    Just (env1, c0, row, _) <- slotSig env (TC x []) n
                                    = tableVal env x <> dot <> gen env n <> text ".?" <> parens (args (if d == NoDec then posRow (tCon c0) row else row) p)
  | NClass q _ _ _ _ <- info,
    Just _ <- dec                   = zCastFn (classCastTy env ts x q n) (methodtable' env x <> dot <> gen env n) <> parens (args (posrow $ CG.classCallableType env ts x q n) p)
  where info                        = findQName x env
        -- An __init__ or G_init method may store into its self without
        -- barriers, so an explicit call passes the object through
        -- rt.wbarObject, as the C backend does for an object other than
        -- the fresh self.
        args (TRow _ _ _ t _ r) (PosArg a p')
          | CG.isInitName n,
            Just NoDec <- dec,
            not (CG.isFreshSelf env a) = text "rt.wbarObject" <> parens (zstructRef env x <> comma <+> genLoose env a) <>
                                      comma' (genSlotArgs env r p')
        args r p'                   = genSlotArgs env r p'
genDotCall env ts dec e n p
  | Just NoDec <- dec               = genEnter env ts e n p
  | Just Static <- dec,
    not (isPrim (unalias env (tcname tc))),
    Just (_, _, row, _) <- slotSig env tc n
                                    = genClass env e <> dot <> gen env n <> text ".?" <> parens (genSlotArgs env row p)
  | Just Static <- dec              = zSlotCall env (dotCastTy env False ts e n) (genClass env e <> dot <> gen env n) (gen env p)
  where tc                          = receiverClass env e

-- Call through a class slot, with or without a cast type.
zSlotCall env (Just fnty) slot args = zCastFn fnty slot <> parens args
zSlotCall env Nothing slot args     = slot <> text ".?" <> parens args

genDot env ts e@(Var _ x) n
  | NClass q _ _ _ _ <- findQName x env = zCastVal (classCastTy env ts x q n) $ methodtable' env x <> dot <> gen env n
genDot env ts e n                   = case dotCastTy env False ts e n of
                                        Just fnty -> zCastVal fnty (genField env e n)
                                        Nothing   -> fieldRead
  where -- A field that a generic class declares with a type parameter holds
        -- a box, whatever type a subclass gives the parameter (B.fieldType)
        fieldRead
          | not (B.isUnboxable stored), not (raw t),
            render (storageType env stored) /= render (gen env t)
                                    = zCast env t (genField env e n)
          | otherwise               = genField env e n
        stored                      = targetType env (Dot NoLoc e n)
        t                           = typeOf env (Dot NoLoc e n)
        raw TUnboxed{}              = True
        raw _                       = False

genReceiver env e                   = castTo env (boxedRepType (typeOf env e)) e

receiverClass env e                 = case boxedRepType (typeOf env e) of
                                        TCon _ tc -> tc
                                        TVar _ tv -> findTVBound env tv
                                        TTuple{}  -> cValue
                                        t         -> error ("CodeGenZig.receiverClass: " ++ show t)

classQName env tc f                = case unalias env (tcname tc) of
                                        GName m n -> GName m (f n)
                                        NoQ n     -> gname env (f n)

-- Every object starts with its class
genClass env e
  | seesTable env (tcname tc),
    refType env e == Just (render (gen env (TCon NoLoc tc)))
                                   = gen env e <> arrow <> text "class"
  | otherwise                      = genClassFor env tc (gen env e)
  where tc                         = receiverClass env e
genClassFor env tc d
  | Just _ <- CG.sharedClosureSpec env (tcname tc)
                                   = parens d <> arrow <> text "class"     -- the runtime family's method table
  | otherwise                      = text "rt.classOf" <> parens (zstructRef env (classQName env tc (`Derived` suffixClass)) <> comma <+> d)

-- Whether the instance struct of class c shows the struct of its methods table
seesTable env c                    = case unalias env c of
                                        GName m n
                                          -> m /= mPrim
                                        _                 -> False

-- The builtin classes whose objects are not written in Acton
nativeClasses                      = [ "Actor","Msg","int","i32","i16","i8","u64","u32","u16","u8","u1","float","bool","cptr","bigint","complex",
                                       "str","bytes","bytearray","slice","range","hasher","list","ilist","dict","idict","flatdict","set","iset",
                                       "array","bitarray","bitset" ]

-- The attribute 'n' of the class of 'e', with its decoration.
fieldAttr                          :: GenEnv -> Expr -> Name -> Maybe (TSchema, Maybe Deco)
fieldAttr env e n                  = case typeOf env e of
                                        TCon _ tc -> Just $ findAttr' env (snd $ splitTC env tc) n
                                        TVar _ tv -> Just $ findAttr' env (snd $ splitTC env (findTVBound env tv)) n
                                        _         -> Nothing

-- The place of attribute n of e among the references of a closure of a
-- shared layout
sharedField env e n
  | TCon _ (TC c _) <- typeOf env e,
    Just props <- CG.sharedClosureProps env c
                                    = Data.List.elemIndex n (map fst props)
  | otherwise                       = Nothing

genField env e n
  | Just i <- sharedField env e n   = zCast env (typeOf env (Dot NoLoc e n)) (genReceiver env e <> arrow <> text "refs" <> brackets (pretty i))
  | otherwise                       = genReceiver env e <> arrow <> gen env n


-- A slice argument of a builtin worker, as CG.genTemporarySlice: the worker
-- only reads the slice during the call, so the descriptor and the cells of its
-- bounds are locals of the block around the call (genBuiltinCall). Gives those
-- declarations and the argument. Each bound must be left out or a raw int,
-- which the type checker ensures; anything else keeps the slice on the heap.
temporarySlice env (Call _ f p KwdNil)
  | Var _ q <- CG.stripTApp f, unalias env q == qnSlice,
    [_,_,_] <- posargs p,
    Just bounds <- mapM bound (zip fields (posargs p))
                                    = let (decls, values) = unzip bounds
                                      in Just (concat decls ++ [descriptor values], text "@ptrCast(&" <> slice <> char ')')
  where fields                      = ["start","stop","step"]
        slice                       = local "$slice"
        local v                     = zident (v ++ show (blkDepth env))
        descriptor values           = text "var" <+> slice <+> equals <+> text "rt.Slice{" <+>
                                      commaSep id [ text ('.':field) <+> equals <+> d | (field,d) <- zip fields values ] <+> text "};"
        bound (field, e)
          | CG.missingRangeArg e    = Just ([], text "null")
          | CG.rawIntArg env e      = Just ([text "var" <+> cell <> colon <+> text "i64 =" <+> genRawExprAs (pushBlk env) tInt e <> semi], char '&' <> cell)
          | otherwise               = Nothing
          where cell                = local ("$slice_" ++ field)
temporarySlice _ _                  = Nothing

-- Loop iterators and tagged maybe locals ------------------------------------------------------------

-- A for-loop range, as CG.genStackRange: the range lives in the frame, and
-- the iterator local, declared here or hoisted, points at it.
genStackRange env n t args          = text "var" <+> storage <> colon <+> text "rt.Range" <+> equals <+> text "undefined" <> semi $+$
                                      iteratorInit env n t (text "@ptrCast" <> parens (char '&' <> storage)) $+$
                                      storage <> text ".init" <> parens (genRawRangeArgs env args) <> semi
  where storage                     = genLocal env (CG.rangeStorageName n)

-- A for-loop over a range with a positive constant step, as C lowers the plan
-- of CG.countedRangeLoop: the bounds are evaluated once and no range is made.
-- A count in unsigned arithmetic covers a span over INT64_MAX, and only the
-- values visited are formed. For range(stop) the counter is the value, and its
-- last increment can reach INT64_MAX but never pass it. The payload local
-- holds each value as next on the range would.
-- The variable that a counted loop gives the numbers to, if it is one of the
-- loop alone and nothing else changes it: with the statement that sets it and
-- those after it
counterOf env (_, _, _, payload, consumerEnv, s@(Assign _ [PVar _ i (Just (TUnboxed _ t))] e) : body)
  | t == tInt,
    CG.maybeJustValueExpr consumerEnv e == Just payload,
    not (i `HashSet.member` localDefined env),
    i `notElem` assigned body, payload `notElem` free body
                                    = Just (s, i, body)
counterOf _ _                       = Nothing

genCountedRange env range@(bounds, stride, n, payload, consumerEnv, consumer)
  | stride == 1,
    Just (s,i,body) <- counterOf env range
                                    = let end = madeFrom i "_end"
                                          range' = madeFrom i "_range"
                                          raw = genRawExprAs env tInt
                                          bound stop | fixed body stop = ([], raw stop)
                                                     | otherwise = ([text "const" <+> end <> colon <+> text "i64 =" <+> raw stop <> semi], end)
                                          -- The start comes first if it is an expression
                                          (before, start, after, limit) = case bounds of
                                            RangeTo stop -> let (s,l) = bound stop in (s, text "0", [], l)
                                            RangeFromTo first stop -> let (s,l) = bound stop in ([], raw first, s, l)
                                            -- range(x, None) is range(0, x)
                                            RangeOptional first stop ->
                                              ([text "const" <+> range' <+> equals <+> text "rt.bounds" <> parens (raw first <> comma <+> genOptRaw env tInt stop) <> semi],
                                               range' <> text ".start", [], range' <> text ".end")
                                          bodyEnv = declare (excludeDefined consumerEnv (envOf s)) $ CG.genEnvAfter consumerEnv s
                                      in genCounter (genLocal env i) before start after limit (genSuite (pushV mLoop bodyEnv) body)
  | otherwise                       = char '{' $+$ nest 4 (header $+$ loop) $+$ char '}'
  where -- A number, or a variable that the loop leaves as it is
        fixed body e                = isJust (CG.rowInt e) || case CG.rowLocal e of
                                        Just v -> v `HashSet.member` localDefined env && v `notElem` assigned body && rawExpr env (CG.rowUnwrap e)
                                        Nothing -> False
        local s                     = genLocal env (Derived n (globalName s))
        counter                     = local "counter"
        first                       = local "first"
        limit                       = local "limit"
        distance                    = local "distance"
        trips                       = local "trips"
        step                        = text (show stride)
        decl kw v ty e              = text kw <+> v <> colon <+> text ty <+> equals <+> e <> semi
        limitDecl stop              = decl "const" limit "i64" (genRawExprAs env tInt stop)
        (header, end, item)
          | RangeTo stop <- bounds, stride == 1
                                    = case CG.rowInt stop of
                                        Just k | k >= 0, k <= toInteger (maxBound :: Int64)
                                          -> (decl "var" counter "i64" (text "0"), text (show k), counter)
                                        _ -> (limitDecl stop $+$ decl "var" counter "i64" (text "0"), limit, counter)
          | otherwise               = (arguments $+$ tripCount $+$ decl "var" counter "u64" (text "0"), trips,
                                       text "@as(i64, @bitCast(@as(u64, @bitCast(" <> first <> text ")) +%" <+> counter <+> text "*%" <+> step <> text "))")
        arguments                   = case bounds of
                                        RangeTo stop -> decl "const" first "i64" (text "0") $+$ limitDecl stop
                                        RangeFromTo start stop -> decl "const" first "i64" (genRawExprAs env tInt start) $+$ limitDecl stop
                                        -- range(x, None) is range(0, x)
                                        RangeOptional start stop ->
                                          let arg = local "start"
                                              opt = local "stop"
                                              choose yes no = text "if" <+> parens (opt <> text ".present != 0") <+> yes <+> text "else" <+> no
                                          in decl "const" arg "i64" (genRawExprAs env tInt start) $+$
                                             text "const" <+> opt <> colon <+> optType env tInt <+> equals <+> genOptRaw env tInt stop <> semi $+$
                                             decl "const" first "i64" (choose arg (text "0")) $+$
                                             decl "const" limit "i64" (choose (opt <> text ".value") arg)
        tripCount                   = decl "const" distance "u64" (text "if" <+> parens (first <+> text "<" <+> limit) <+>
                                                                   text "@as(u64, @bitCast(" <> limit <> text ")) -% @as(u64, @bitCast(" <> first <> text ")) else 0") $+$
                                      decl "const" trips "u64" (distance <+> text "/" <+> step <+> text "+ @intFromBool(" <> distance <+> text "%" <+> step <+> text "!= 0)")
        value                       = text "var" <+> genLocal env payload <> colon <+> text "rt.Maybe(i64)" <+> equals <+>
                                      text ".{ .just = true, .val =" <+> item <+> text "};" $+$
                                      text "_ = &" <> genLocal env payload <> semi
        loop                        = text "while" <+> parens (counter <+> text "<" <+> end) <+> colon <+> parens (counter <+> text "+= 1") <+> char '{' $+$
                                      nest 4 (value $+$ genSuite (pushV mLoop consumerEnv) consumer) $+$
                                      char '}'

-- Fast loops -----------------------------------------------------------------------------------------

-- A counted loop. One that LoopOpt has a plan for runs in the fast version, if
-- its arrays turn out to be long enough and apart, and else as it is written:
-- then a read outside an array raises IndexError where it should, after the
-- stores in front of it. A plan is for a loop directly in the body of a
-- function, so the loops within it have none.
genLoop env ss loop@(bounds, stride, n, payload, consumerEnv, consumer)
  | RangeTo stop <- bounds, stride == 1, CG.rowInt stop == Just 8,
    Just (arr,start,vec) <- CG.floatStore8 env payload consumerEnv consumer ss
                                    = text "rt.storeFloats" <> parens (commaSep id [gen env arr, genRawExprAs env tInt start, genRawExprAs env tFixed8 vec]) <> semi
  | Just nest0 <- Loop.nested plans n,
    Just limits <- CG.nestLimits env nest0,
    Just (nest1,matrices) <- Loop.lowerMatrices (unalias env) nest0 limits
                                    = genNest env nest1 limits matrices loop
  | RangeTo stop <- bounds, stride == 1,
    Just (Loop.DotPlan i acc p) <- Loop.dotPlan plans n stop, counts i
                                    = genDotProduct env acc p loop
  | RangeTo stop <- bounds, stride == 1,
    Just plan <- Loop.pointwise plans n stop, counts (Loop.indexName plan)
                                    = genPointwise env plan loop
  | otherwise                       = genCountedRange env loop
  where plans                       = CG.loopPlansX (envX env)
        counts i                    = case counterOf env loop of
                                        Just (_,i',_) -> i == i'
                                        Nothing       -> False

-- The fast version, unless one of the tests in front of it breaks out of it,
-- or else the loop as it is written
genFast guards fast written         = text "loop: {" $+$
                                      nest 4 (text "fast: {" $+$
                                              nest 4 (genGuards guards $+$ fast $+$ text "break :loop;") $+$
                                              char '}' $+$
                                              written) $+$
                                      char '}'

-- What comes in front of a fast version: a test that rules it out, or a
-- constant for the tests after it
data Guard                          = SlowIf Doc | Const Doc Doc

genGuards []                        = empty
genGuards (Const v e : gs)          = text "const" <+> v <+> equals <+> e <> semi $+$ genGuards gs
genGuards (SlowIf t : gs)           = go [t] gs
  where -- As many tests as fit on a line
        go ts (SlowIf t : gs)
          | sum (map ((+ 4) . length . render) (t:ts)) < 80
                                    = go (t:ts) gs
        go ts gs                    = text "if" <+> parens (sepWith " or " (reverse ts)) <+> text "break :fast;" $+$ genGuards gs

sepWith s                           = hcat . Data.List.intersperse (text s)

lengthOf a                          = text "rt.arrayD_U__len" <> parens a
floatsOf a                          = text "rt.floats" <> parens a

-- A name that the compiler makes up from that of a variable, which ZigTidy
-- gives a plain spelling
madeFrom n s                        = zident ("$" ++ cnameStr n ++ s)

-- dst[i] = value for every element of dst
genPointwise env plan loop          = genFast (Const n (lengthOf (array dst)) : SlowIf (n <+> text "== 0") : [ SlowIf (lengthOf (array a) <+> text "<" <+> n) | a <- inputs ]) fast (genCountedRange env loop)
  where n                           = zident "$count"
        dst                         = Loop.destination plan
        inputs                      = Loop.inputs plan
        array a                     = genQName env (NoQ a)
        items a                     = floatsOf (array a) <> text "[0..@intCast" <> parens n <> char ']'
        item a                      = madeFrom a "_item"
        fast                        = text "for" <+> parens (commaSep items (dst : inputs)) <+> char '|' <> commaSep id (char '*' <> item dst : map item inputs) <> char '|' <+>
                                      item dst <> text ".*" <+> equals <+> expr (Loop.value plan) <> semi
        expr (Loop.Load a)
          | a == dst                = item a <> text ".*"
          | otherwise               = item a
        expr (Loop.Coefficient a)   = genRawExprAs env tFloat (eVar a)
        expr (Loop.Arithmetic op a b) = parens (expr a <+> binPretty op <+> expr b)

-- acc += a[i] * x[i] for every element of a, in order
genDotProduct env acc p loop        = genFast [SlowIf (n <+> text "< 8"), SlowIf (lengthOf x <+> text "<" <+> n)] fast (genCountedRange env loop)
  where a                           = genQName env (NoQ (Loop.dotLeft p))
        x                           = genQName env (NoQ (Loop.dotRight p))
        n                           = lengthOf a
        sum                         = genQName env (NoQ acc)
        fast                        = sum <+> equals <+> text "rt.orderedDot" <>
                                      parens (commaSep id [zbool (Loop.dotFused p), text "@intCast" <> parens n, floatsOf a, floatsOf x, sum]) <> semi

zbool b                             = text (if b then "true" else "false")

-- A loop nest. After the tests of its plan every index is inside its array, so
-- it runs on the memory of the arrays, and in a faster order if the plan has
-- one and its own requirements hold.
genNest                             :: GenEnv -> Loop.Nest -> Loop.Limits -> [Loop.MatrixAccess] -> (RangeBounds, Integer, Name, Name, GenEnv, Suite) -> Doc
genNest env nest1@(Loop.Nest _ _ checks _) proof matrices loop@(bounds, stride, n, payload, consumerEnv, consumer)
                                    = genFast guards fast (genCountedRange env loop)
  where stops                       = Loop.scheduleBounds proof
        strict                      = Loop.strictColumn proof
        widths                      = Loop.differenceBounds proof
        limits                      = Map.mapWithKey limit stops
        limit i stop
          | Just i == strict        = parens (extent stop <+> text "- 1")
          | otherwise               = extent stop
        extent e
          | Just a <- Loop.arrayLength e = lengthOf (array a)
          | otherwise               = genRawExprAs env tInt e
        int k                       = text (show (k :: Integer))

        -- The array of a matrix has no name in the program
        owner a                     = Data.List.find (\(Loop.MatrixAccess _ slot _ _) -> slot == a) matrices
        array a
          | Just (Loop.MatrixAccess m _ _ _) <- owner a = matrix m <> text ".?._data"
          | otherwise               = genQName env (NoQ a)
        matrix m                    = castTo env (tCon (TC qnMatrix [tFloat])) (eVar m)
        memory a                    = madeFrom (maybe a (\(Loop.MatrixAccess m _ _ _) -> m) (owner a)) "_floats"
        arrays                      = Data.List.nub [ a | Loop.Fits _ a _ <- checks ]
        verified                    = Map.fromList [ (a, element (memory a)) | a <- arrays ]
        element a i                 = a <> text "[@intCast" <> parens i <> char ']'
        onMemory vs e               = modX (ldefine [ (slot, NVar (tArray tFloat)) | Loop.MatrixAccess _ slot _ _ <- matrices ] e) $ \x -> x{ CG.verifiedArraysX = vs }

        guards                      = positive ++ concatMap dense matrices ++ indexes ++
                                      [ Const (memory a) (floatsOf (array a)) | a <- arrays ] ++
                                      (if null matrices then [] else map (SlowIf . fails) required)
        -- Empty dimensions take the loop as it is written: an empty reduction
        -- can still store its first value
        positive
          | Just col <- strict      = [ SlowIf (extent (stops Map.! col) <+> text "<= 1") ]
          | otherwise               = [ SlowIf (extent e <+> text "<= 0") | e <- extents ]
        extents                     = Data.List.nubBy (\a b -> CG.rowUnwrap a == CG.rowUnwrap b) (Map.elems stops)
        dense (Loop.MatrixAccess m _ i j)
                                    = [ SlowIf (text "!rt.isDense" <> parens (commaSep id [matrix m, tableRef env qnMatrix, limits Map.! i, limits Map.! j])) ]
        indexes                     = reverse (snd (snd (runState (foldM check Map.empty checks) (0 :: Int, []))))
        -- Each test once
        require t                   = modify (\(i,gs) -> (i, if render t `elem` [ render t' | SlowIf t' <- gs ] then gs else SlowIf t : gs))
        check saved c               = case c of
                                        Loop.Representable b -> bound saved b >> return saved
                                        Loop.Remember v b -> do d <- bound saved b
                                                                return (Map.insert v d saved)
                                        Loop.Fits _ a (Loop.Counter i)
                                          | Loop.arrayLength (stops Map.! i) == Just a -> return saved
                                        Loop.Fits _ a b -> do top <- bound saved b
                                                              require (top <+> text ">=" <+> lengthOf (array a))
                                                              return saved
        bound                       :: Map.Map Name Doc -> Loop.Bound -> State (Int,[Guard]) Doc
        bound saved b               = case b of
                                        Loop.Fixed e
                                          | Just k <- CG.rowInt e -> return (int k)
                                          | isNothing strict, any ((== CG.rowUnwrap e) . CG.rowUnwrap) extents -> return (genRawExprAs env tInt e)
                                          | otherwise -> do let d = genRawExprAs env tInt e
                                                            require (d <+> text "< 0")
                                                            return d
                                        Loop.Counter i -> return (limits Map.! i <+> text "- 1")
                                        Loop.Count i -> return (limits Map.! i)
                                        Loop.Difference i k -> return (extent (widths Map.! (i,k)) <+> text "- 1")
                                        -- With positive clip sizes, both ends lie in [0, i+1]
                                        Loop.LowerClip i _ -> return (limits Map.! i)
                                        Loop.UpperClip i _ -> return (limits Map.! i)
                                        Loop.Saved v -> return (saved Map.! v)
                                        Loop.Sum x y -> checked saved "add" x y
                                        Loop.Scale x y -> checked saved "mul" x y
        checked saved op x y        = do a <- bound saved x
                                         b <- bound saved y
                                         (i,gs) <- get
                                         let v = zident ("$bound" ++ show i)
                                         put (i+1, Const v (text ("std.math." ++ op) <> parens (commaSep id [text "i64", a, b]) <+> text "catch break :fast") : gs)
                                         return v

        choice                      = Loop.scheduleFor stops nest1
        required                    = case choice of
                                        Just (Loop.Interchange requirements _ _) -> requirements
                                        Nothing -> []
        holds r                     = compareWith r "==" "!=" ">="
        fails r                     = compareWith r "!=" "==" "<"
        compareWith r eq ne ge      = case r of
                                        Loop.Separate a b -> memory a <+> text ne <+> memory b
                                        Loop.UnitStride e -> genRawExprAs env tInt e <+> text eq <+> text "1"
                                        Loop.AtLeast i k -> limits Map.! i <+> text ge <+> int k
                                        Loop.FullSpan i k j -> limits Map.! i <+> text "-" <+> limits Map.! k <+> text eq <+> limits Map.! j <+> text "- 1"
        -- For matrices the requirements are among the tests in front
        whenAll requirements body
          | null matrices           = text "if" <+> parens (sepWith " and " (map holds requirements)) <+> char '{' $+$ nest 4 body $+$ char '}'
          | otherwise               = body
        done                        = text "break :loop;"
        inOrder                     = genCountedRange env (bounds, stride, n, payload, onMemory verified consumerEnv, consumer)

        fast                        = case choice of
                                        Nothing
                                          | Just schedule <- Loop.fillSchedule nest1
                                                    -> genSchedule (onMemory verified env) limits schedule
                                          | Just (Loop.RowPlan i k y p, requirements) <- Loop.rowPlan nest1 proof
                                                    -> whenAll requirements (text "rt.orderedRows" <> parens (commaSep id
                                                          [ zbool (Loop.dotFused p), text "@intCast" <> parens (limits Map.! i), text "@intCast" <> parens (limits Map.! k),
                                                            memory (Loop.dotLeft p), memory (Loop.dotRight p), memory y ]) <> semi $+$ done) $+$ inOrder
                                          | otherwise -> inOrder
                                        Just plan@(Loop.Interchange requirements copy schedule)
                                                    -> whenAll requirements (reordered plan copy schedule) $+$ (if null matrices then inOrder else empty)
        reordered plan copy schedule
          | Just r <- Kernel.reduction (render . localName) madeUp nest1 proof plan
                                    = genReduction r
          | Just (Loop.Transpose a j k _) <- copy
                                    = let columns = madeFrom a "_columns"
                                          column _ = element columns (genLocal env k <+> text "*" <+> (limits Map.! j) <+> text "+" <+> genLocal env j)
                                      in text "if (rt.transposed" <> parens (commaSep id [memory a, limits Map.! j, limits Map.! k]) <> text ") |" <> columns <> text "| {" $+$
                                         nest 4 (genSchedule (onMemory (Map.insert a column verified) env) limits schedule $+$ done) $+$
                                         char '}'
          | otherwise               = genSchedule (onMemory verified env) limits schedule $+$ (if null matrices then done else empty)
        madeUp x                    = render (zident ("$" ++ x))
        localName a                 = genLocal env (maybe a (\(Loop.MatrixAccess m _ _ _) -> m) (owner a))

        -- The struct holds what a step of a sum reads, and rt has the loops
        genReduction r              = text "const" <+> sums <+> text "= struct {" $+$
                                      nest 4 (vcat [ text f <> colon <+> text (argType a) <> comma | (f,a) <- Kernel.fields r ] $+$
                                              text "pub fn step" <> parens (commaSep id parameters) <+> text "f64 {" $+$
                                              nest 4 (vcat (map text (Kernel.step r))) $+$ char '}') $+$
                                      text "};" $+$
                                      reduce
          where sums                = zident "$Sums"
                parameters          = [ text (if null (Kernel.fields r) then "_" else "self") <> text ": @This()" ] ++
                                      [ parameter (render (localName i)) <> text ": i64" | i <- [Kernel.rows r, Kernel.depth r, Kernel.columns r] ] ++
                                      [ text (madeUp "sum") <> text ": f64" ] ++
                                      [ text (madeUp (render (localName a) ++ "_item")) <> text ": f64" | Just a <- [Kernel.panel r] ]
                parameter x         = text (if x `Set.member` Kernel.unused r then "_" else x)
                value               = sums <> text "{" <+> commaSep id [ char '.' <> text f <+> equals <+> argument a | (f,a) <- Kernel.fields r ] <+> char '}'
                extents'            = map (limits Map.!) [Kernel.rows r, Kernel.depth r, Kernel.columns r]
                arguments           = [text "f64", text (show (Kernel.seed r))] ++ extents' ++ [memory (Kernel.output r), value]
                reduce
                  | Just a <- Kernel.panel r
                                    = text "if (rt.reducePanels" <> parens (commaSep id (arguments ++ [memory a])) <> text ")" <+> done
                  | otherwise       = product $+$ text "rt.reduceRows" <> parens (commaSep id arguments) <> semi $+$ (if null matrices then done else empty)
                product             = case Kernel.factors r of
                                        Just (a,b,strides) ->
                                          text "if" <+> parens (sepWith " and " ([ genRawExprAs env tInt e <+> text "==" <+> maybe (text "1") (limits Map.!) i | (e,i) <- strides ] ++
                                                                                 [ text "rt.tryProduct" <> parens (commaSep id (extents' ++ [memory a, memory b, memory (Kernel.output r)])) ])) <+> done
                                        Nothing -> empty
        argType Kernel.Buffer{}     = "[*]const f64"
        argType _                   = "i64"
        argument (Kernel.Limit i)   = limits Map.! i
        argument (Kernel.Invariant e) = genRawExprAs env tInt e
        argument (Kernel.Buffer a)  = memory a

-- A function that passes over the rows of a matrix, or the records of a flat
-- array, time after time (CG.versionedRows): one test in front of its loops
-- shows that every index in them is inside the array.
genVersionedRows env (CG.VersionedRows kind arr len opt stride width) (lengthStmt : body)
                                    = genSuite env [lengthStmt] $+$
                                      genFast guards (genSuite rowEnv loops) (genSuite env1 loops) $+$
                                      genSuite env1 end
  where (loops, end)                = splitAt 2 body
        env1                        = declare (excludeDefined env (envOf lengthStmt)) $ CG.genEnvAfter env lengthStmt
        array                       = genLocal env arr
        memory                      = madeFrom arr "_floats"
        rowEnv                      = modX env1 $ \x -> x{ CG.verifiedArraysX = Map.singleton arr (\i -> memory <> text "[@intCast" <> parens i <> char ']') }
        count                       = genRawExprAs env1 tInt (eVar len)
        count'                      = madeFrom len "_value"
        guards
          | kind == CG.FlatRows     = [ SlowIf (count <+> text "<= 0"), SlowIf (text "@rem" <> parens (count <> comma <+> text (show stride)) <+> text "!= 0"),
                                        Const memory (floatsOf array) ]
          | opt                     = [ Const count' (genOptRaw env1 tInt (eVar len)), SlowIf (count' <> text ".present == 0") ] ++ matrix (count' <> text ".value")
          | otherwise               = matrix count
        matrix rows                 = [ Const memory (text "rt.denseRows" <> parens (commaSep id [array, tableRef env qnMatrix, rows, text (show width)]) <+> text "orelse break :fast"),
                                        Const (rowWidth arr) (array <> text ".?._columns") ]

-- The number of elements from one row of a matrix to the next
rowWidth m                          = madeFrom m "_width"

-- The loops of a plan, whose bounds the tests in front of them have checked
genSchedule env limits (Loop.Then a b) = genSchedule env limits a $+$ genSchedule env limits b
genSchedule env limits (Loop.Run ss) = genSuite env ss
genSchedule env limits (Loop.Counted i body)
                                    = genCounter (genLocal env i) [] (text "0") [] (limits Map.! i) (steps (ldefine [(i, NVar (TUnboxed NoLoc tInt))] env) body)
  where steps _ []                  = empty
        steps e (Loop.Run ss : rest) = genSuite e ss $+$ steps (foldl after e ss) rest
        steps e (loop : rest)       = genSchedule e limits loop $+$ steps e rest
        after e s                   = declare (excludeDefined e (envOf s)) $ CG.genEnvAfter e s

-- The loop that runs body with i from start up to end, and what comes before
-- and after the declaration of i
genCounter i before start after end body
                                    = char '{' $+$
                                      nest 4 (vcat before $+$
                                              text "var" <+> i <> colon <+> text "i64 =" <+> start <> semi $+$
                                              vcat after $+$
                                              text "while" <+> parens (i <+> text "<" <+> end) <+> colon <+> parens (i <+> text "+= 1") <+> char '{' $+$
                                              nest 4 body $+$
                                              char '}') $+$
                                      char '}'

-- The element of an array or matrix that a call of its operations reads or
-- stores, where the fast version of a loop has checked the index, and the
-- value to store
verifiedAccess env (Call _ f (PosArg a (PosArg i rest)) KwdNil)
  | not (Map.null arrays),
    Var _ q <- CG.stripTApp f,
    Just n <- CG.rowLocal a,
    Just access <- Map.lookup n arrays
                                    = case rest of
                                        PosNil | q == primUArrayGetFloat -> Just (access index, Nothing)
                                        PosArg v PosNil | q == primUArraySetFloat -> Just (access index, value v)
                                        PosArg j PosNil | q == qnMatrixGetFloat -> Just (access (cell n j), Nothing)
                                        PosArg j (PosArg v PosNil) | q == qnMatrixSetFloat -> Just (access (cell n j), value v)
                                        _ -> Nothing
  where arrays                      = CG.verifiedArraysX (envX env)
        index                       = genRawExprAs env tInt i
        cell n j                    = parens (index <+> char '*' <+> rowWidth n) <+> char '+' <+> genRawExprAs env tInt j
        value v                     = Just (genRawExprAs env tFloat v)
verifiedAccess _ _                  = Nothing

-- A for-loop over a list has a rt.ListIterator, which only the loop sees.
-- One over another builtin collection is as CG.genStackIterator: the
-- iterator object lives in the frame. C declares it at function scope; here
-- it is declared with the iterator, as a range is, since the body of a try
-- becomes a function of its own (zSyncTry) that cannot reach the enclosing
-- frame's locals.
genStackIterator env n t spec@(ctype,init) src
  | spec == CG.listIteratorSpec     = text "var" <+> genLocal env n <> colon <+> text "rt.ListIterator" <+> equals <+> text ".init" <> parens (genLoose env src) <> semi
  | otherwise                       = text "var" <+> storage <> colon <+> rtn ctype <+> equals <+> text "undefined" <> semi $+$
                                      iteratorInit env n t (text "@ptrCast" <> parens (rtn init <> parens (char '&' <> storage <> comma <+> genLoose env src)))
  where storage                     = genLocal env (CG.stackIteratorStorage n)

-- The iterator local of a for-loop, declared here or hoisted
iteratorInit env n t value
  | n `HashSet.member` localDefined env
                                    = genQName env (NoQ n) <+> equals <+> value <> semi
  | otherwise                       = text "var" <+> genLocal env n <> colon <+> storageType env t <+> equals <+> value <> semi $+$
                                      text "_ = &" <> genLocal env n <> semi

genRawRangeArgs env (CG.RawRangeArgs start stop step)
                                    = commaSep id [ maybe (text "0") (genRawExprAs env tInt) start,
                                                    genRawExprAs env tInt stop,
                                                    maybe (text "1") (genRawExprAs env tInt) step ]

-- A loop over the values of iterator it, which next captures under the name
-- of the tagged local n
genIteration env n it ml env1 consumer
                                    = text "while" <+> parens (genNext env it ml) <+> char '|' <> genLocal env n <> char '|' <+> char '{' $+$
                                      nest 4 (genSuite (pushV (payloadMark n) $ pushV mLoop env1) consumer) $+$
                                      char '}'

payloadMark n                       = Derived n (name "$payload")

-- next on an iterator, as CG.genNextMaybeLocal: a value or null, and no just
-- object. A range or a numeric array gives its raw element, any other
-- iterator its boxed one.
genNext env it (CG.MaybeLocal _ rep)
                                    = case rep of
                                        CG.PayloadRaw t
                                          | boxedRepType t == tInt,
                                            Just r <- CG.rangeNextSource env it
                                            -> zCastTo (text "?*rt.Range") (gen env r) <> arrow <> text "next()"
                                          | otherwise
                                            -> text "rt.nextRaw" <> parens (text (unboxed_zig_type (boxedRepType t)) <> comma <+> gen env it)
                                        CG.PayloadWord
                                          | CG.isListIterator env it
                                            -> gen env it <> text ".next()"
                                          | otherwise
                                            -> text "rt.next" <> parens (gen env it)

genNextMaybeLocal env n it ml       = text "var" <+> genLocal env n <> colon <+> maybeLocalType ml <+> equals <+> text ".from" <> parens (genNext env it ml) <> semi $+$
                                      text "_ = &" <> genLocal env n <> semi

maybeLocalType (CG.MaybeLocal _ CG.PayloadWord)
                                    = text "rt.Maybe(rt.Word)"
maybeLocalType (CG.MaybeLocal _ (CG.PayloadRaw t))
  | boxedRepType t == tInt          = text "rt.Maybe(i64)"
  | otherwise                       = text "rt.Maybe(f64)"

-- The value that a loop captured, or the parts of a tagged local
maybeTag env n
  | payloadMark n `elem` vols env   = text "true"
  | otherwise                       = genQName env (NoQ n) <> text ".just"

maybePayload env n
  | payloadMark n `elem` vols env   = genQName env (NoQ n)
  | otherwise                       = genQName env (NoQ n) <> text ".val"

-- The value of tagged local n as the raw t that its context reads
genMaybePayloadRaw env t n          = case CG.maybeLocal env n of
                                        Just (CG.MaybeLocal _ CG.PayloadWord) -> zUnboxVal env (boxedRepType t) (maybePayload env n)
                                        Just (CG.MaybeLocal _ CG.PayloadRaw{}) -> maybePayload env n
                                        Nothing -> error ("CodeGenZig: missing maybe local " ++ prstr n)

-- The value of tagged local n as a box
genMaybePayloadBoxed env n          = case CG.maybeLocal env n of
                                        Just (CG.MaybeLocal _ CG.PayloadWord) -> maybePayload env n
                                        Just (CG.MaybeLocal t CG.PayloadRaw{}) -> genBoxed env t (maybePayload env n)
                                        Nothing -> error ("CodeGenZig: missing maybe local " ++ prstr n)

-- A maybe object for tagged local n, where its whole value is used
genMaterializedMaybe env n (CG.MaybeLocal t _)
                                    = parens (text "if" <+> parens (maybeTag env n) <+> just <+> text "else" <+> nothing)
  where just                        = zCast env (tMaybe t) (newcon' env qnJust <> parens (text "@ptrCast" <> parens (genMaybePayloadBoxed env n)))
        nothing                     = zCast env (tMaybe t) (newcon' env qnNothing <> parens empty)

-- isinstance of a tagged local: its tag
genMaybeInstance env e c
  | Just (n, _) <- CG.maybeLocalVar env e,
    unalias env c == qnJust         = Just (maybeTag env n)
  | Just (n, _) <- CG.maybeLocalVar env e,
    unalias env c == qnNothing      = Just (char '!' <> parens (maybeTag env n))
genMaybeInstance _ _ _              = Nothing

-- isinstance of a scalar, or of an optional scalar, without boxing it, as
-- CG.genScalarInstance: the scalar classes are final
genScalarInstance env (Paren _ e) c = genScalarInstance env e c
genScalarInstance env (Call _ f (PosArg e PosNil) KwdNil) c
  | Var _ q <- CG.stripTApp f, q == primCAST
                                    = genScalarInstance env e c
genScalarInstance env e c
  | Just s <- CG.optionalScalar t   = Just $ answer s (genOptRaw env1 s e) (\d -> parens (parens d <> text ".present != 0"))
  | t `elem` B.scalarTypes          = Just $ answer t (genRawExprAs env1 t e) (\d -> discard d (text "true"))
  | otherwise                       = Nothing
  where t                           = boxedRepType (typeOf env e)
        q                           = unalias env c
        answer s d yes
          | sc == q || hasAncestor' env sc q
                                    = yes d
          | otherwise               = discard d (text "false")
          where sc                  = tcname (tcon s)
        lbl                         = blkLabel env
        env1                        = pushBlk env
        -- Zig refuses a discard of a local variable
        discard d r
          | variable e              = r
          | otherwise               = parens (text lbl <> text ": { _ =" <+> d <> text "; break :" <> text lbl <+> r <> text "; }")
        variable (Box _ x)          = variable x
        variable (UnBox _ x)        = variable x
        variable (Paren _ x)        = variable x
        variable Var{}              = True
        variable _                  = False

-- Inline optional scalars ----------------------------------------------------------------------------

-- The scalar s of field n of e, an object of class q, when n holds an
-- optional scalar. The fields of closures and primitive cells hold boxes.
optFieldOf env e n                  = do s <- CG.optionalScalar (typeOf env (Dot NoLoc e n))
                                         q <- CG.optionalReceiverClass env e
                                         return (s,q)

-- Field i of recv, an object of class q: get gives the tagged value, box a
-- box, and set stores the tagged value v. The runtime finds the mask word of
-- the declaring class in the instance struct, if it has it.
optField env op s q recv i v
  | Just (o,p) <- CG.optionalFieldPosition env q i, packsOptionals env o, seesTable env q
                                    = let field = recv <> arrow <> gen env i
                                          bit   = recv <> arrow <> zident (optMask env o p) <> dot <> gen env i
                                      in case op of
                                        "set" -> field <> comma <+> bit <+> equals <+> fromJust v <> text ".parts()"
                                        "get" -> optType env s <> text ".of" <> parens (bit <> comma <+> field)
                                        _     -> optType env s <> text ".of" <> parens (bit <> comma <+> field) <> text ".box()"
optField env op s q recv i v        = case op of
                                        "set" -> text "rt.setOptional" <> args (maybe [] pure v)
                                        "get" -> text "rt.getOptional" <> args []
                                        _     -> text "rt.getOptional" <> args [] <> text ".box()"
  where args extra                  = parens (commaSep id ([ boxType env s, doubleQuotes (text (cnameStr i)),
                                                            doubleQuotes (text mask), pretty bit ] ++ extra ++ [recv]))
        (mask,bit)                  = case CG.optionalFieldPosition env q i of
                                        Just (o,p) -> (optMask env o p, p `mod` 64)
                                        Nothing    -> ("", 0)

-- Whether the instance struct of class c holds its optional scalars in place:
-- a class with a method written in C has them boxed, which its declaration
-- file alone tells other modules
packsOptionals env c                = case unalias env c of
                                        GName m n -> isOwn env m && m /= mBuiltin && not (n `HashSet.member` CG.nativeX (envX env))
                                        _         -> False

-- A call of function f of FixedArray in the Zig of its module, which has a
-- struct of its own for it
fixedArray env f args               = (if isOwn env m then empty else namespace m) <> text "ext." <> declName (topName m n) <> dot <> text f <> parens (commaSep id args)
  where TCon _ tc                   = tFixed8
        GName m n                   = unalias env (tcname tc)

-- Expression e as the pointer that they take
asFixedArray env e                  = text "@ptrCast(@as" <> parens (gen env tFixed8 <> comma <+> genInto env tFixed8 e) <> char ')'

fromVector env e                    = text "@as" <> parens (gen env tFixed8 <> comma <+> text "@ptrCast" <> parens (fixedArray env "fromVector" [e]))
toVector env e                      = fixedArray env "toVector" [text "@ptrCast(@alignCast" <> parens e <> char ')']

-- The native type of scalar t, whose objects are its boxes
boxType env t                       = case boxedRepType t of
                                        t' | t' `elem` B.pointerTypes -> declRef env (tcname (tcon tCptr))
                                           | otherwise                -> declRef env (tcname (tcon t'))

optType env s                       = text "rt.Optional" <> parens (boxType env s)

optHelper env s op                  = optType env s <> dot <> text op

-- The tagged value of e, an optional of scalar s
genOptRaw env s (None _)            = optHelper env s "none"
genOptRaw env s (Paren _ e)         = genOptRaw env s e
genOptRaw env s (Call _ f (PosArg e PosNil) KwdNil)
  | Var _ q <- CG.stripTApp f, q == primCAST
                                    = genOptRaw env s e
genOptRaw env s (Dot _ r a)
  | Just (s',q) <- optFieldOf env r a, s' == s
                                    = optField env "get" s q (genReceiver env r) a Nothing
genOptRaw env s e
  | boxedRepType (typeOf env e) == s = optHelper env s "some" <> parens (genRawExprAs env s e)
  | otherwise                       = optHelper env s "fromBox" <> parens (gen env e)

-- Clear the mask words of a fresh object of class n
optMaskClear env n recv             = vcat [ text "rt.clearOptionals" <> parens (doubleQuotes (text (optMask env o p)) <> comma <+> recv) <> semi
                                           | (i,t) <- CG.declaredProps env n, isJust (CG.optionalScalar t),
                                             Just (o,p) <- [CG.optionalFieldPosition env (NoQ n) i], p `mod` 64 == 0 ]

-- The mask word of class c that holds the presence bit of position p
optMask env c p                     = "optional_" ++ cqnameStr env (classQName env (TC c []) id) ++ "_" ++ show (p `div` 64)

genTarget env (Dot _ e n)           = genField env e n
genTarget env (DotI _ e i)          = genReceiver env e <> text ".?.components()" <> brackets (pretty i)
genTarget env e                     = gen env e

genEnter env ts e n p
  | costly e                        = parens (text lbl <> text ": {" <+>
                                              text "const" <+> gen env1 tv <> colon <+> gen env1 t <+> equals <+> genInto env1 t e <> semi <+>
                                              text "break :" <> text lbl <+> genEnter env2 ts (eVar tv) n p <> semi <+>
                                              char '}')
  where costly Var{}                = False
        costly (Dot _ e n)          = costly e
        costly (DotI _ e i)         = costly e
        costly e                    = True
        t                           = typeOf env e
        lbl                         = blkLabel env
        tv                          = tmpN env
        env1                        = pushBlk env
        env2                        = ldefine [(tv,NVar t)] env1
genEnter env ts e n PosNil
  | n == nextKW                     = genNextCallAsMaybe env e n
genEnter env ts e n p
  | not (isPrim (unalias env (tcname tc))),
    Just (env1, c0, row, _) <- slotSig env tc n
                                    = genClass env e <> dot <> gen env n <> text ".?" <> parens (intoType env (render (gen env1 (tCon c0))) e <> comma' (genSlotArgs env row p))
  where tc                          = receiverClass env e
genEnter env ts e n p               = zSlotCall env (dotCastTy env True ts e n) (genClass env e <> dot <> gen env n) (gen env e <> comma' (genCallPosArgs env r p))
  where TFun _ _ r _ _              = dotCallRType env ts e n

genNextCallAsMaybe env e n          = parens (text lbl <> text ": {" $+$
                                      nest 4 (text "var" <+> value <> text ": rt.Word = null;" $+$
                                              text "const" <+> iterator <+> equals <+> genReceiver env e <> semi $+$
                                              text "break :" <> text lbl <+> text "if" <+>
                                              parens (genClassFor env (receiverClass env e) iterator <> text ".__next__.?" <> parens (iterator <> comma <+> char '&' <> value)) <+>
                                              text "@as(" <> gen env (tMaybe tValue) <> text ", @ptrCast(" <> newcon' env qnJust <> parens value <> text ")) else @as(" <>
                                              gen env (tMaybe tValue) <> text ", @ptrCast(" <> newcon' env qnNothing <> text "()));") $+$ text "}")
  where lbl                         = blkLabel env
        value                       = zident ("$next_value" ++ show (blkDepth env))
        iterator                    = zident ("$next_iterator" ++ show (blkDepth env))

dotCallRType env [] e n             = B.rtypeOfFun env (Dot NoLoc e n)
dotCallRType env ts e n             = B.rtypeOfFun env (TApp NoLoc (Dot NoLoc e n) ts)

genInst env ts e@(Var _ n)
  | Just _ <- CG.generatedMethodClass env n ts = genQName env (CG.generatedMethodQName n)
genInst env ts e@Var{}              = instCastValue env ts e
genInst env ts (Dot _ e n)          = genDot env ts e n

instCastValue env ts e@(Var _ x)
  | GName m _ <- x, m == mPrim      = gen env e
  | null ts                         = gen env e
  | otherwise                       = zCastFn (zFunPtrTypeNN env t) (functionAddr env x)
  where t                           = B.matchTypes (typeInstOf env ts e) (typeInstOf env (map (\_ -> tWild) ts) e)

-- The C backend's dotCast, computing the function pointer type to cast a slot
-- to (Nothing == no cast needed).
dotCastTy env ent ts (Var _ x) n
  | GName m _ <- x, m == mPrim      = Nothing
dotCastTy env ent ts e n
  | gen_t == render (zFunPtrTypeNN env t1),
    not (CG.needsPrimCallableCast t0 n) = Nothing
  | otherwise                       = Just (text gen_t)
  where t0                          = typeOf env e
        (argsubst, c0, rtc)         = case t0 of
                                         TCon _ tc -> let (s,c) = splitTC env tc in (s, c, tc)
                                         TVar _ tv -> let tc = findTVBound env tv
                                                          (s,c) = splitTC env tc
                                                      in (s, c, tc)
                                         TTuple{}  -> ([], cValue, cValue)
        (sc, dec)                   = findAttr' env c0 n
        t1                          = exposeMsg' (sctype sc)
        gen_t                       = render $ zFunPtrTypeNN env $ vsubst (qbound (scbind sc) `zip` ts) $
                                                 if ent then addSelf rt dec else rt
        rt                          = exposeMsg' (B.rtypeOf env rtc n)

classCastTy env ts x q n            = zFunPtrTypeNN env (CG.classCallableType env ts x q n)

-- Expressions ------------------------------------------------------------------------------------------

genExp env t' e                     = gen env (expAs env t' e)

-- e with the casts that a context of type t' needs
expAs env t' e
  | CG.containsGeneratedMethodCall env e = e
  | Just dt <- CG.directMethodCallResult env e = adjust dt t' e
  | otherwise                       = adjust t t' e'
  where (t, fx, e')                 = qType env adjust e

genExp' env e
  | CG.containsGeneratedMethodCall env e = gen env e
  | Just _ <- CG.directMethodCallResult env e = gen env e
  | otherwise                       = gen env e'
  where (t, fx, e')                 = qType env adjust e

genBoxed env t e
  | boxedRepType t == tFixed8       = fromVector env e
  | otherwise                       = boxType env t <> text ".box" <> parens e

instance Gen Expr where
    gen env (Var _ (NoQ n))
      | Just ml <- CG.maybeLocal env n = genMaterializedMaybe env n ml
    gen env (Var _ n)
      | Just _ <- CG.generatedMethodClass env n [] = genQName env (CG.generatedMethodQName n)
    gen env (Var _ n)
      | NClass{} <- findQName n env = newcon' env n
      | otherwise                   = genQName env n
    gen env (Int _ i str)
        | i < 0                     = big
        | i <= 9223372036854775807  = text "rt.bigint" <> parens (text str)
        | i <= 18446744073709551615 = boxType env tU64 <> text ".box" <> parens (text str)
        | otherwise                 = big
        where big                   = text "rt.bigintText" <> parens (doubleQuotes (text str))
    gen env (Float _ _ str)         = boxType env tFloat <> text ".box" <> parens (text (zigFloatLit str))
    gen env (Bool _ True)           = boxType env tBool <> text ".box(true)"
    gen env (Bool _ False)          = boxType env tBool <> text ".box(false)"
    gen env (None _)                = text "null"
    gen env e@Strings{}
      | nchars == length bs         = text "rt.str" <> parens (zigBytes bs)
      | otherwise                   = text "rt.strn" <> parens (zigBytes bs <> comma <+> pretty nchars)
      where bs                      = CG.literalTokenBytes (sval e)
            nchars                  = fromMaybe (error "CodeGenZig: string literal is not valid UTF-8") (utf8Chars bs)
    gen env e@BStrings{}            = text "rt.bytes" <> parens (zigBytes (CG.literalTokenBytes (sval e)))
    -- The bytes value borrows the array of the module's data C file, which
    -- the module declares (zEmbedDecls).
    gen env (Embed _ p (Just (size,_)))
      | size == 0                   = text "rt.embedded(\"\")"
      | Just m <- thismod env       = text "rt.embedded" <> parens (zident (render (CG.embedName env m p)))
    gen env (Call l  (TApp _ e@(Var _ mk) _) p@(PosArg w (PosArg (Set _ es) PosNil)) KwdNil)
      | mk == primMkSet             = text "rt.newSet" <> parens (gen env w <> comma <+> zWords env [ e | Elem e <- es ])
    gen env (Call l  (TApp _ e@(Var _ mk) _) p@(PosArg w (PosArg (Dict _ es) PosNil)) KwdNil)
      | mk == primMkDict            = text "rt.newDict" <> parens (gen env w <> comma <+>
                                        text "&.{" <+> commaSep id [ text ".{" <+> zWordArg env k <> comma <+> zWordArg env v <+> text "}" | Assoc k v <- es ] <+> text "}")
    -- A chain of three or more + on str or bytes: see CG.concatWorker
    gen env c@(Call _ f _ KwdNil)
      | Var _ q <- CG.stripTApp f,
        Just (fn,ty) <- CG.concatWorker q,
        parts <- CG.plusChain q c,
        length parts >= 3           = rtn fn <> parens (pretty (length parts) <> comma <+>
                                        text "&.{" <+> commaSep id (map (zArgW env) parts) <+> text "}")
    gen env c@(Call _ f p KwdNil)
      | Var _ q <- CG.stripTApp f,
        Just w <- builtinCallPrimitive q
                                    = genBuiltinCall True env c w p
    gen env c@(Call _ f p KwdNil)
      | CG.callIsClass env f,
        Just d <- genRawNumericConstructor env (boxedRepType $ typeOf env c) p
                                    = d
    gen env c@(Call _ e p _)        = genCall env [] e p
    gen env (Async _ e)             = gen env e
    gen env (TApp _ e ts)           = genInst env ts e
    gen env (Let _ ss e)            = parens (text lbl <> text ": {" <+> genSuite env1 ss $+$ text "break :" <> text lbl <+> gen (CG.genEnvAfterSuite env1 ss) e <> text "; }")
      where lbl                     = blkLabel env
            env1                    = pushBlk env
    gen env (IsInstance _ e c)
      | Just d <- genMaybeInstance env e c = boxType env tBool <> text ".box" <> parens d
      | Just d <- genScalarInstance env e c = boxType env tBool <> text ".box" <> parens d
    gen env (IsInstance _ e c)      = boxType env tBool <> text ".box" <> parens (zIsInstance env e c)
    gen env e@Dot{}
      | Just n <- CG.maybeJustValueExpr env e = zCast env (typeOf env e) (genMaybePayloadBoxed env n)
    gen env (Dot _ e n)
      | Just (s,q) <- optFieldOf env e n = zCast env (typeOf env (Dot NoLoc e n)) (optField env "box" s q (genReceiver env e) n Nothing)
    gen env (Dot _ e n)             = genDot env [] e n
    gen env e0@(DotI _ e i)         = zCast env (typeOf env e0) (genReceiver env e <> text ".?.components()" <> brackets (pretty i))
    gen env (RestI _ e i)           = error "CodeGenZig: tuple tail must be lowered before code generation"
    gen env (Tuple _ p KwdNil)      = zTuple env p
    gen env (List _ es)             = text "rt.newList" <> parens (zWords env [ e | Elem e <- es ])
    gen env (BinOp _ e1 And e2)
      | boxedRepType t == tBool     = parens (genRawExprAs env tBool e1 <+> text "and" <+> genRawExprAs env tBool e2)
      | otherwise                   = error ("CodeGenZig: and of the type " ++ prstr t)
      where t                       = typeOf env e1
    gen env (BinOp _ e1 Or e2)
      | boxedRepType t == tBool     = parens (genRawExprAs env tBool e1 <+> text "or" <+> genRawExprAs env tBool e2)
      | otherwise                   = error ("CodeGenZig: or of the type " ++ prstr t)
      where t                       = typeOf env e1
    gen env (BinOp _ e1 op e2)
            | boxedRepType t == tU1,
              Just d <- genU1RawBinOp env op e1 e2
                                    = d
            | op == Div && boxedRepType t `notElem` [tFloat, tFixed8]
                                    = zCheckedArith env "div" (boxedRepType t) (genRawExpr env e1) (genRawExpr env e2)
            | op == Div             = parens (genRawExpr env e1 <+> text "/" <+> genRawExpr env e2)
            | op == Pow             = zPow env t e1 e2
            | op == Mod             = zMod env t e1 e2
            | op == EuDiv           = zFloorDiv env t e1 e2
            | B.isUnboxable (boxedRepType t)
                                    = parens (genRawBin env (boxedRepType t) op e1 e2)
            | otherwise             = gen env e1 <+> binPretty op <+> gen env e2
      where t                       = typeOf env e1
    gen env (CompOp _ e [OpArg op e2])
                                    = parens (gen env e <+> compPretty op <+> gen env e2)
    gen env (UnOp _ Not e)
      | boxedRepType (typeOf env e) == tBool = parens (text "!" <> genRawExprAs env tBool e)
    gen env (UnOp _ op e)
      | t == tU1                    = genU1RawUnOp env op e
      | B.isUnboxable t             = genRawUnOp env t op e
      where t                       = boxedRepType (typeOf env e)
    gen env (UnOp _ op e)           = parens (pretty op <+> gen env e)
    gen env e0@(Cond _ e1 e e2)     = parens (text "if" <+> parens (genBool env e) <+> zCondBranch env t e1 <+> text "else" <+> zCondBranch env t e2)
      where t                       = typeOf env e0
    gen env (Paren _ e)             = gen env e
    gen env (Box t e)
      | B.isUnboxable t', boxedExpr env e, typeOf env e == t'
                                    = gen env e
      | B.isUnboxable t'            = genBoxed env t' (genRawExprAs env t' e)
      where t'                      = boxedRepType t
    gen env (Box t e)
      | boxedExpr env e             = gen env e
      | otherwise                   = genBoxed env t (gen env e)
    gen env (UnBox _ (IsInstance _ e c))
      | Just d <- genMaybeInstance env e c = d
      | Just d <- genScalarInstance env e c = d
    gen env (UnBox t e)
      | Just n <- CG.maybeJustValueExpr env e = genMaybePayloadRaw env t n
    gen env (UnBox t (Call _ f p KwdNil))
      | CG.callIsClass env f,
        Just d <- genRawNumericConstructor env (boxedRepType t) p
                                    = d
    gen env (UnBox _ e@(Call _ (Var _ f) p KwdNil))
        | f == primISNOTNONE        = zIsNone env False p
        | f == primISNONE           = zIsNone env True p
        | f == primUNext            = genCall env [] e p
        | tCon (TC (gBuiltin (noq f)) []) `elem` B.integralTypes
                                    = genUnboxedInt env (posargs p) e
    gen env (UnBox t e@(Call _ (Dot _ (Var _ w) op) (PosArg x (PosArg y PosNil)) KwdNil))
                                    = zUnboxVal env t (gen env e)
    gen env (UnBox _ (IsInstance _ e c))
                                    = zIsInstance env e c
    gen env (UnBox t (Int _ n s))
      | boxedRepType t == tBool      = text (if n == 0 then "false" else "true")
      | n < 0, unsignedRaw          = text ("@as(" ++ uTy ++ ", @bitCast(@as(" ++ iTy ++ ", " ++ s ++ ")))")
      | otherwise                   = text s
      where unsignedRaw             = take 1 (unboxed_zig_type (boxedRepType t)) == "u"
            uTy                     = unboxed_zig_type (boxedRepType t)
            iTy                     = 'i' : drop 1 uTy
    gen env (UnBox _ (Float _ x s)) = text (zigFloatLit s)
    gen env (UnBox _ (Bool _ b))    = if b then text "true" else text "false"
    -- None as a raw ?cptr
    gen env (UnBox _ (None _))      = text "null"
    gen env (UnBox t (Cond _ e1 e e2))
                                    = text "@as" <> parens (rawType env t <> comma <+> text "if" <+> parens (genBool env e) <+>
                                        genRawExprAs env t e1 <+> text "else" <+> genRawExprAs env t e2)
    gen env (UnBox _ v@(Var _ n))
      | unboxedVar env n            = gen env v
    gen env (UnBox _ d@(Dot _ e n))
      | unboxedField env e n        = gen env d
    gen env (UnBox t e)
      | boxedRepType t /= tFixed8, boxedRepType t `notElem` B.pointerTypes,
        refType env e == Just (render (refTo (boxType env t)))
                                    = gen env e <> arrow <> text "val"
    gen env (UnBox t e)
      | boxedRepType t == tFixed8   = fixedArray env "toVector" [asFixedArray env e]
    gen env (UnBox t e)             = zUnboxVal env t (gen env e)
    gen env e                       = error ("CodeGenZig.gen for Expr: e = " ++ show e)

-- Unbox a value: cast to the boxed builtin type and read ->val.  For bool the
-- result is a Zig bool.
zUnboxVal env t d
  | boxedRepType t == tFixed8       = toVector env d
  | otherwise                       = text "rt.unbox" <> parens (boxType env t <> comma <+> d)

zIsInstance env e c                 = text "rt.isinstance" <> parens (gen env e <> comma <+> tableRef env c)

-- Cond branch in boxed position: harmonize the peer types like C's ternary.
-- Raw-rendering branches keep their scalar value. A cast of the whole
-- expression reaches each branch, so None has the expression's type.
zCondBranch env t (None _)
  | isUnboxedRep t                  = text "null"
  | otherwise                       = text "@as" <> parens (gen env t <> comma <+> text "null")
zCondBranch env t e
  | rawExpr env e, B.isUnboxable (boxedRepType t)
                                    = text "@as" <> parens (rawType env t <> comma <+> gen env e)
  | rawExpr env e                   = gen env e
  | isUnboxedRep t                  = gen env e
  | otherwise                       = text "@as" <> parens (gen env t <> comma <+> genInto env t e)

-- A new tuple of positional args, by tuple.zig
zTuple env p                        = text "rt.newTuple" <> parens (zWords env (posargs p))

-- An array of objects
zWords env []                       = text "&.{}"
zWords env es                       = text "&.{" <+> commaSep id (map (zWordArg env) es) <+> text "}"

zWordArg env (None _)               = text "null"
zWordArg env e                      = intoType env "rt.Word" e

zIsNone env wantNone (PosArg e PosNil)
  | wantNone                        = parens (ref <+> text "== null")
  | otherwise                       = parens (ref <+> text "!= null")
  where ref                         = case stripped e of
                                        b@(Box t _) -> text "@as" <> parens (gen env t <> comma <+> gen env b)
                                        _           -> gen env e
        stripped (Paren _ x)        = stripped x
        stripped x                  = x
zIsNone env _ p                     = error ("CodeGenZig.zIsNone: " ++ show p)

zPow env t e1 e2                   = zRawPow env (boxedRepType t) (genRawExpr env e1) (genRawExpr env e2)

zRawPow env t a b                  = text "rt.pow" <> parens (boxType env t <> comma <+> a <> comma <+> b)

zCheckedArith env op t a b         = text ("rt." ++ op) <> parens (boxType env t <> comma <+> a <> comma <+> b)

zMod env t e1 e2
  | t' == tFloat                    = text "@mod" <> parens (genRawExpr env e1 <> comma <+> genRawExpr env e2)
  | otherwise                       = zCheckedArith env "mod" t' (genRawExpr env e1) (genRawExpr env e2)
  where t'                          = boxedRepType t

zFloorDiv env t e1 e2
  | t' == tFloat                    = text "@divFloor" <> parens (genRawExpr env e1 <> comma <+> genRawExpr env e2)
  | otherwise                       = zCheckedArith env "floordiv" t' (genRawExpr env e1) (genRawExpr env e2)
  where t'                          = boxedRepType t

genRawBin env t op e1 e2
  | t `elem` [tFloat, tFixed8]      = genRawExpr env e1 <+> binPretty op <+> genRawExpr env e2
  | op == ShiftL                    = text "std.math.shl" <> parens (text (unboxed_zig_type t) <> comma <+> genRawExpr env e1 <> comma <+> genRawExpr env e2)
  | op == ShiftR                    = text "std.math.shr" <> parens (text (unboxed_zig_type t) <> comma <+> genRawExpr env e1 <> comma <+> genRawExpr env e2)
  | op == Plus                      = anchored e1 <+> text "+%" <+> genRawExpr env e2
  | op == Minus                     = anchored e1 <+> text "-%" <+> genRawExpr env e2
  | op == Mult                      = anchored e1 <+> text "*%" <+> genRawExpr env e2
  | otherwise                       = genRawExpr env e1 <+> binPretty op <+> genRawExpr env e2
  where
    -- Two literals would calculate without the width of the type
    anchored e
      | literal e1, literal e2      = text "@as" <> parens (text (unboxed_zig_type t) <> comma <+> genRawExpr env e)
      | otherwise                   = genRawExpr env e
    literal (Paren _ e)             = literal e
    literal (UnBox _ e)             = literal e
    literal (Box _ e)               = literal e
    literal Int{}                   = True
    literal (BinOp _ a _ b)         = literal a && literal b
    literal (UnOp _ _ a)            = literal a
    literal _                       = False

genU1RawBinOp env Plus e1 e2        = Just $ genU1Norm (genU1Raw2 env "+%" e1 e2)
genU1RawBinOp env Minus e1 e2       = Just $ genU1Norm (genU1Raw2 env "-%" e1 e2)
genU1RawBinOp env Mult e1 e2        = Just $ genU1Norm (genU1Raw2 env "*%" e1 e2)
genU1RawBinOp env BOr e1 e2         = Just $ genU1Norm (genU1Raw2 env "|" e1 e2)
genU1RawBinOp env BXor e1 e2        = Just $ genU1Norm (genU1Raw2 env "^" e1 e2)
genU1RawBinOp env BAnd e1 e2        = Just $ genU1Norm (genU1Raw2 env "&" e1 e2)
genU1RawBinOp env ShiftL e1 e2      = Just $ genU1Norm (text "std.math.shl" <> parens (text "u8" <> comma <+> genRawExpr env e1 <> comma <+> genRawExpr env e2))
genU1RawBinOp env ShiftR e1 e2      = Just $ genU1Norm (text "std.math.shr" <> parens (text "u8" <> comma <+> genRawExpr env e1 <> comma <+> genRawExpr env e2))
genU1RawBinOp _ _ _ _               = Nothing

genU1Raw2 env op e1 e2              = text "@as(u8," <+> genRawExpr env e1 <> text ")" <+> text op <+> genRawExpr env e2

genRawUnOp env t UPlus e            = genRawExpr env e
genRawUnOp env t UMinus e
  | t == tFloat                     = parens (text "-" <> parens (genRawExpr env e))
  | otherwise                       = parens (text "-%" <> text "@as" <> parens (text (unboxed_zig_type t) <> comma <+> genRawExpr env e))
genRawUnOp env t BNot e             = parens (text "~" <> parens (genRawExpr env e))
genRawUnOp env t op e               = parens (pretty op <+> genRawExpr env e)

genU1RawUnOp env UPlus e            = genRawExpr env e
genU1RawUnOp env UMinus e           = genU1Norm (text "-%" <> parens (genRawExpr env e))
genU1RawUnOp env BNot e             = genU1Norm (text "~" <> parens (genRawExpr env e))
genU1RawUnOp env op e               = parens (pretty op <+> gen env e)

genUnboxedInt env [Int _ n s, None _] _
                                    = text s
genUnboxedInt env _ c               = zUnboxVal env tInt (gen env c)

instance Gen OpArg where
    gen env (OpArg  op e)           = compPretty op <+> gen env e

compPretty Is                       = text "=="
compPretty IsNot                    = text "!="
compPretty op                       = pretty op

binPretty And                       = text "and"
binPretty Or                        = text "or"
binPretty EuDiv                     = text "/"
binPretty op                        = pretty op

-- Conditions: produce a Zig bool.  Mirrors the C backend's genBranch/genBool
-- chain: unbox at the expression's own type, then run the re-typing pass
-- (qType/adjust) which inserts implicit-upcast casts on call arguments.
genBool env (Paren _ e)             = genBool env e
genBool env e
  | CG.containsGeneratedMethodCall env e = genRawExprAs env tBool e
  | otherwise                       = genBoolish env e2
  where (_, _, e2)                  = qType env adjust (B.unbox (typeOf env e) e)

-- Render an expression that the C backend would use as a scalar condition,
-- as a Zig bool.
genBoolish env e                    = gen env e

instance Gen PosArg where
    gen env (PosArg e PosNil)       = gen env e
    gen env (PosArg e p)            = gen env e <> comma <+> gen env p
    gen env PosNil                  = empty

instance Gen Elem where
    gen env (Elem e)                = gen env e

instance Gen Assoc where
    gen env (Assoc e1 e2)           = zTuple env (PosArg e1 (PosArg e2 PosNil))

instance Gen Pattern where
    gen env (PVar _ n _)
      | isCaptured env n            = capRef env n
      | otherwise                   = genLocal env n

-- $FORMAT argument lowering (mirrors CodeGen.castLit)
castLit env (Strings l ss) p        = format (concat ss) p
  where format [] p                 = empty
        format ('%':s) p            = flags s p
        format (c:s) p              = format s p
        flags (f:s) p
          | f `elem` "#0- +"        = flags s p
        flags s p                   = width s p
        width ('*':s) (PosArg e p)  = comma <+> text "@as(c_int, @intCast(" <> expr <> text "))" <> dot2 s p
          where expr                = zUnboxVal env tInt (gen env e)
        width (n:s) p
          | n `elem` "123456789"    = let (n',s') = span (`elem` "0123456789") s in dot2 s' p
        width s p                   = dot2 s p
        dot2 ('.':s) p              = prec s p
        dot2 s p                    = len s p
        prec ('*':s) (PosArg e p)   = comma <+> text "@as(c_int, @intCast(" <> expr <> text "))" <> len s p
          where expr                = zUnboxVal env tInt (gen env e)
        prec (n:s) p
          | n `elem` "0123456789"   = let (n',s') = span (`elem` "0123456789") s in len s' p
        prec s p                    = len s p
        len (l:s) p
          | l `elem` "hlL"          = conv s p
        len s p                     = conv s p
        conv (t:s) (PosArg e p)
          | t `elem` "diouxXc"      = comma <+> expr <> format s p
          where expr                = zUnboxVal env tInt (gen env e)
        conv (t:s) (PosArg e p)
          | t `elem` "eEfFgG"       = comma <+> expr <> format s p
          where expr                = zUnboxVal env tFloat (gen env e)
        conv (t:s) (PosArg e p)
          | t `elem` "rsa"          = comma <+> expr <> format s p
          where expr                = castTo env tStr e
        conv ('%':s) p              = format s p

-- String literals -------------------------------------------------------------------------------------

-- The exact bytes of a literal, as a Zig string
zigBytes                            :: [Word8] -> Doc
zigBytes bs                         = doubleQuotes (text (concatMap esc bs))
  where esc b
          | b == 0x22               = "\\\""
          | b == 0x5c               = "\\\\"
          | b >= 0x20 && b < 0x7f   = [toEnum (fromIntegral b)]
          | otherwise               = "\\x" ++ pad (showHex b "")
        pad ds                      = replicate (2 - length ds) '0' ++ ds

-- Zig float literals require a digit on both sides of the dot
zigFloatLit s
  | take 1 s == "."                 = '0' : zigFloatLit' s
  | otherwise                       = zigFloatLit' s
  where zigFloatLit' s
          | takeLast s == "."       = s ++ "0"
          | otherwise               = s
        takeLast []                 = ""
        takeLast xs                 = [last xs]
