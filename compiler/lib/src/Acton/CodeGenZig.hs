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
-- the symbols that the Zig files of other modules use. Both are built as
-- syntax (ZigSyntax), which has the text.
--
-- A name of module m is a name in the Zig namespace of m: bare in the file
-- of m and B.x for x of __builtin__. Elsewhere it is x in a namespace with the
-- last name of m, as in Acton code that imports m. The runtime is the
-- namespace rt, base/rt.zig. The names that link the objects are those that
-- the C header of a module declares (symbol), and appear only where a
-- definition is exported and a declaration links to it. Layouts and calling
-- conventions are C's, for the C of base and of extensions.
module Acton.CodeGenZig where

import qualified Data.List
import qualified Data.HashSet as HashSet
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Maybe (fromJust, fromMaybe, isJust, isNothing)
import Data.Int (Int64)
import Data.Word (Word8)
import Data.Char (chr, isDigit)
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
import Acton.Transform (termsubst)
import Acton.Embed (embedExprs)
import Acton.ExtSource (ExtLang(..))
import qualified Acton.Boxing as B
import qualified Acton.CodeGen as CG
import qualified Acton.Specialise as Spec
import Acton.ZigSyntax (Ident, (.>), (.?.), (.$), (.?$), rt, at, asType, ptrCast, cast, refTo, binary, num, string, nil, void, set, ret, valueOf)
import qualified Acton.ZigSyntax as Z
import Acton.LoopOpt (isNormalizedForIterator, RangeBounds(..))
import qualified Acton.LoopOpt as Loop
import qualified Acton.ZigGen as Kernel
import Control.Monad (foldM, guard)
import Control.Monad.State.Strict (State, get, modify, put, runState)
import Acton.CodeGen ( GenEnv, genEnv, gdefine, ldefine, classdefine, setRet,
                       isGlobal, isDefined, excludeDefined, excludeLocalDefined, localDefined,
                       modNames, exposeMsg, exposeMsg', methodname, tableName, witName, conName,
                       qnSuperClass, classKW, classnameKW, superclassKW, componentsKW,
                       initFlag, mkCident, unCreserved, class_id,
                       boxedRepType, isUnboxedRep, unboxedVar, unboxedField,
                       rawExpr, boxedExpr,
                       genCallableType, targetType,
                       staticWitnessName, adjust,
                       gname )
import Prelude hiding ((<>))

-- Entry point --------------------------------------------------------------------------------------

-- | The Zig file of a module, given the module with the plans for its loops.
generate                            :: Acton.Env.Env0 -> Bool -> ExtLang -> Spec.Plans -> Loop.Optimized -> Z.File
generate env ext lang specialisations (Loop.Optimized m plans)
                                    = Z.moduleFile $ zModule env1 m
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

-- | The environment that the top-level declarations 'stmts' of module 'm'
-- are generated in, from its environment 'env' (moduleGenEnv): the
-- closures that share a field table and the witnesses of the module.
moduleDeclEnv                       :: GenEnv -> ModName -> [Stmt] -> GenEnv
moduleDeclEnv env m stmts           = modX (CG.shareClosureFields (declEnv env stmts) stmts) $ \x -> x
                                        { CG.moduleWitnessesX = Map.mapMaybe unique $ Map.fromListWith (++)
                                            [(GName m n,[e]) | Assign _ [PVar _ n _] e <- stmts, isWitness n],
                                          CG.unboxedModuleWitnessesX = Map.fromList
                                            [(GName m n,e) | Assign _ [PVar _ n _] e <- stmts, isWitness n,
                                                 Map.lookup n moduleWrites == Just 1] }
  where moduleWrites                = Map.fromListWith (+) [(n,1 :: Int) | n <- assigned stmts, isWitness n]
        unique [e]                  = Just e
        unique _                    = Nothing

-- The environment that a module's top-level names are declared in
declEnv env stmts                   = shareClosureAdapters (classdefine stmts env) stmts

-- | The text at the start of the first line of a generated Zig file, which
-- its tag follows.
zigHashTag                          :: String
zigHashTag                          = "// Acton impl hash:"

-- | The text of a generated Zig file: its tag line, then its body.
tagged                              :: String -> String -> String
tagged tag body                     = zigHashTag ++ " " ++ tag ++ "\n" ++ body

-- | The text of the line map of a generated Zig file, which Zig reads from the
-- file next to it: the path of the Acton source, then for each line of the Zig
-- file, of which the first is its tag, the line and column of the source that
-- it comes from. Lines that come from no place in particular, such as those of
-- the initialization of the module, have the start of the source.
lineMap                             :: FilePath -> String -> [SrcLoc] -> String
lineMap path source places          = unlines (path : map (position . start) (NoLoc : places))
  where start (Loc l _)             = l
        start NoLoc                 = 0
        position l                  = case IntMap.lookupLE l lineStarts of
                                        Just (begin, row) -> show row ++ ":" ++ show (l - begin + 1)
                                        Nothing -> "1:1"
        lineStarts                  = IntMap.fromDistinctAscList (zip (0 : [ i+1 | (i,'\n') <- zip [0..] source ]) [1 :: Int ..])

-- Whether the module's own Zig (ext, its .ext.zig) has its NotImplemented bodies
extZig env                          = CG.extZigX (envX env)

-- Whether base's C defines class n of __builtin__, whose body is b. The
-- layout of a class of another module comes from Acton or from the module's
-- own Zig, never from C.
definedInC env n b                  = inBuiltin env && CG.handwrittenStruct env n b

-- Whether the module's own Zig has the instance struct of class n
definedInExt env n b                = extZig env && CG.handwrittenStruct env n b

-- | The native C of a module with a C extension, which Zig calls: that
-- extension, and for __builtin__ the C files of base. Other modules have none.
generateNative                     :: Acton.Env.Env0 -> Bool -> ExtLang -> FilePath -> Module -> Maybe String
generateNative env0 ext lang srcbase (Module m _ _ stmts)
  | not (inBuiltin env || hasNotImpl stmts && lang == ExtC) = Nothing
  | otherwise                       = Just $ render $ (if inBuiltin env then text "#include \"builtin/builtin.c\"" else empty) $+$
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

-- Names --------------------------------------------------------------------------------------------

-- The names that a Zig file imports
zigImports                          = ["std", "rt", "B", "ext"]

-- The name of a local variable, before genLocal, or of a part of a module's
zident                              :: Name -> String
zident nm                           = unCreserved $ mkCident $ nstr nm

-- The name of a member of a class
cnameStr                            :: Name -> String
cnameStr nm                         = unZreserved $ zident nm

-- Every object and methods table has its class in the member class. As
-- unCreserved, this reserves the escaped spellings too.
unZreserved                         :: String -> String
unZreserved s
  | reserved s                      = "A_" ++ s
  | otherwise                       = s
  where reserved ('A':'_':s)        = reserved s
        reserved s                  = s == "class"

-- The symbol of a qualified name, the name that C gives it
cqnameStr                           :: GenEnv -> QName -> String
cqnameStr env (GName m n)
  | m == mPrim                      = '$' : nstr n
  | m == mBuiltin                   = "B_" ++ nstr n
  | otherwise                       = cmodStr m ++ "Q_" ++ mkCident (nstr n)
cqnameStr env (NoQ n)               = zident n
cqnameStr env n@QName{}             = cqnameStr env (unalias env n)

cmodStr (ModName ns)                = concat $ Data.List.intersperse "Q_" $ map zident ns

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
declRef                             :: GenEnv -> QName -> Z.Expr
declRef env qn
  | Just (c@(GName m n), s) <- memberOf env qn
                                    = if isOwn env m && inStructOf env n && s `elem` ["Class","methods"] && not (s `HashSet.member` CG.topNamesX (envX env))
                                      then Z.Id s else declRef env c .> s
declRef env qn                      = case unalias env qn of
                                        GName m n
                                          | isOwn env m, topName m n `HashSet.member` structNames env
                                                        -> Z.Own .> topName m n
                                          | isOwn env m -> Z.Id (topName m n)
                                          | otherwise   -> namespace m .> topName m n
                                        qn'             -> Z.Id (cqnameStr env qn')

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
  where s                           = unZreserved $ mkCident $ nstr x
        free s                      = head [ s' | s' <- iterate (++ "_") s, not (hasAttr env (TC c []) (name s')) ]

closureFields                       = primKW "fields"
closureLayout                       = primKW "layout"

-- Marks the struct of a class whose objects have the struct of an .ext.zig
ownLayout                           = name "own_layout"

-- The name that a definition of the module gets, in the struct of its class
-- if it has one
defName                             :: GenEnv -> Name -> Ident
defName env n                       = case memberOf env (gname env n) of
                                        Just (_, s) -> s
                                        Nothing     -> topIdent env n

-- The name of a definition of the file itself
topIdent env n                      = case unalias env (gname env n) of
                                        GName m n' -> topName m n'
                                        qn         -> cqnameStr env qn

-- Whether the struct of class n of the module holds what belongs to the class
nested env n                        = isJust (memberOf env (gname env (Derived n suffixMethods)))

-- Inside the struct of class n, whose names no local variable may take
inStruct env n ds                   = modX env $ \x -> x{ CG.structX = Just (n, HashSet.fromList (map (memberName env (gname env n)) members ++
                                                                                                   (if inBuiltin env then map fst (workersOf env n) else []))) }
  where members                     = [ suffixClass, suffixMethods, suffixNew, suffixNewact, suffixWitness, serializeKW, deserializeKW, attr_finalizer ] ++ map dname ds

inStructOf env n                    = fmap fst (CG.structX (envX env)) == Just n
structNames env                     = maybe HashSet.empty snd (CG.structX (envX env))

namespace                           :: ModName -> Z.Expr
namespace m
  | m == mPrim                      = Z.Id "rt"
  | otherwise                       = Z.Module (modNameToString m)

-- What the runtime calls s, a C name of the runtime or of the builtin module
rtn                                 :: String -> Z.Expr
rtn s                               = rt (case s of
                                              '$':s'     -> s'
                                              'B':'_':s' -> s'
                                              _          -> s)

-- What the builtin module calls s, its C name
btn                                 :: GenEnv -> String -> Z.Expr
btn env s
  | t : _ <- [ t | t <- nativeClasses, s == "B_" ++ t ++ "G_new" ]
                                    = declRef env (GName mBuiltin (Derived (name t) suffixNew))
  | Just (t, m) <- workerMember env s
                                    = declRef env (GName mBuiltin (name t)) .> m
  | otherwise                       = declRef env (GName mBuiltin (name (drop 2 s)))

-- A name that the passes made up, which the module's header leaves out, or
-- a name derived from one
madeUp (Derived n _)                = madeUp n
madeUp n                            = isInternal n

class Gen a where
    gen                             :: GenEnv -> a -> Z.Expr

instance Gen QName where
    gen env (NoQ n)                 = gen env n
    gen env qn                      = globalRef env qn

instance Gen Name where
    gen env nm                      = Z.Id (zident nm)

-- The value of a module-level name: outside its module, a variable is known
-- by its address
globalRef env qn
  | GName m _ <- unalias env qn, not (isOwn env m), isVar
                                    = Z.Deref (declRef env qn)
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

genQName                            :: GenEnv -> QName -> Z.Expr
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
tableVal env n                      = sharedMethods env n (declRef env (tableName $ unalias env n))

tableRef env n
  | tableIsPointer env n            = tableVal env n
  | otherwise                       = Z.Addr (tableVal env n)

sharedMethods env n table           = case CG.sharedClosureSpec env n of
                                        Just (family, _) | not (isEmpty (CG.sharedMethods family)) -> table .> "methods"
                                        _ -> table

tableAddr env n
  | tableIsPointer env n            = declRef env (tableName $ unalias env n)
  | otherwise                       = Z.Addr (declRef env (tableName $ unalias env n))

-- Outside its module a table is known by its address, and so are those of
-- the classes of the builtin module, which C defines
tableIsPointer env n                = case unalias env n of
                                        GName m c -> not (isOwn env m) || m == mBuiltin && not (CG.isClosureName c)
                                        _         -> False

methodtable env n                   = tableVal env (NoQ n)
methodtable' env n                  = tableVal env n

staticwitness env n                 = Z.Deref (declRef env (witName (unalias env n)))

newcon' env n                       = declRef env (conName (unalias env n))

serializeSup env c                  = tableVal env c .> cnameStr serializeKW
deserializeSup env c                = tableVal env c .> cnameStr deserializeKW

-- Where in a function the code is: marker names plus the names of variables
-- captured by the innermost lifted try-body:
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

marks env                           = CG.marksX (envX env)
setMarks ns env                     = modX env $ \x -> x{ CG.marksX = ns }
pushMark n env                      = setMarks (n : marks env) env

blkDepth env                        = length [ v | v <- marks env, v == mBlk ]
pushBlk env                         = pushMark mBlk env
blkLabel env                        = "blk" ++ show (blkDepth env)
tmpN env                            = name ("$tmp" ++ show (blkDepth env))

-- Enter a lifted try-body capturing the given names
enterBody ns env                    = setMarks (mBlk : ns ++ [mBody] ++ marks env) env

inLiftedBody env                    = mBody `elem` marks env
inFn env                            = mInFn `elem` marks env

-- markers/captures visible inside the innermost lifted body (or the whole
-- function when not inside one)
marksHere env                       = takeWhile (/= mBody) (marks env)
loopsHere env                       = length [ v | v <- marksHere env, v == mLoop ]
capturedHere env                    = [ v | v <- marksHere env, v `notElem` zmarkers ]
isCaptured env n                    = n `elem` capturedHere env || byValue n `elem` capturedHere env

-- Reference to a captured variable inside a lifted body.  Nested lifted
-- bodies need distinct context/parameter names (Zig forbids shadowing), so
-- they are suffixed with the body nesting level.
bodyLevel env                       = length [ v | v <- marks env, v == mBody ]
zctxV env                           = "$try" ++ show (bodyLevel env)
capRef env n
  | byValue n `elem` capturedHere env = Z.Id (zctxV env) .> local env n
  | otherwise                       = Z.Deref (Z.Id (zctxV env) .> local env n)

-- A local variable takes no name that a declaration of the file or Zig has:
-- Zig has no shadowing, and quoting does not avoid it.
local                               :: GenEnv -> Name -> Ident
local env n
  | s `HashSet.member` CG.topNamesX (envX env) || s `HashSet.member` structNames env || s `elem` zigImports || Z.primitive s
                                    = '$' : s
  | otherwise                       = s
  where s                           = zident n

genLocal                            :: GenEnv -> Name -> Z.Expr
genLocal env n                      = Z.Id (local env n)

retSlot                             = name "$return"

-- Types ---------------------------------------------------------------------------------------------

word, anyRef                        :: Z.Expr
word                                = rt "Word"
anyRef                              = refTo (Z.Lit "anyopaque")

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
                                          | m == mPrim, nstr n == "R"     -> rt "R"
                                          | m == mPrim, nstr n == "Lock"  -> rt "Lock"
                                          | m == mPrim, nstr n == "int64" -> Z.Lit "i64"
                                        _ -> refTo (zstructRef env qn)

instance Gen Type where
    gen env (TVar _ v)              = gen env v
    gen env (TCon  _ c)             = gen env c
    gen env t@TFun{}                = zFunPtrType env t
    gen env (TTuple _ pos _)        = refTo (rt "tuple")
    gen env (TOpt _ t)              = gen env t
    gen env (TNone _)               = refTo (rt "NoneType")
    gen env (TWild _)               = word
    gen env (TUnboxed _ t)          = scalar t
    gen env t                       = error ("Internal error: CodeGenZig.gen for Type: " ++ prstr t)

-- The Zig type of a raw t
scalar                              :: Type -> Z.Expr
scalar t
    | t == tBool                    = Z.Lit "bool"
    | t == tInt                     = Z.Lit "i64"
    | t == tU64                     = Z.Lit "u64"
    | t == tI32                     = Z.Lit "i32"
    | t == tU32                     = Z.Lit "u32"
    | t == tI16                     = Z.Lit "i16"
    | t == tU16                     = Z.Lit "u16"
    | t == tI8                      = Z.Lit "i8"
    | t == tU8                      = Z.Lit "u8"
    | t == tU1                      = Z.Lit "u8"
    | t == tFloat                   = Z.Lit "f64"
    | t == tFixed8                  = rt "vec8"
    | t `elem` B.pointerTypes       = anyRef                -- cptr and ?cptr, as $WORD
    | otherwise                     = error ("Internal error: CodeGenZig.scalar: " ++ show t)

-- Function pointer types
zFunPtrType env (TFun _ fx p _ t)   = pointerTo (repParams env p) (gen env (exposeMsg fx t))
zFunPtrType env t                   = gen env t

-- That of a function which can be null, and one for a slot that is known to
-- hold a function, to call it
pointerTo, pointerNN                :: [Z.Expr] -> Z.Expr -> Z.Expr
pointerTo params result             = Z.Prefix "?*const " (Z.FnType params result)
pointerNN params result             = Z.Prefix "*const " (Z.FnType params result)

zFunPtrTypeNN env (TFun _ fx p _ t) = pointerNN (repParams env p) (gen env (exposeMsg fx t))
zFunPtrTypeNN env t                 = gen env t

repType env t                       = gen env t

repParams                           :: GenEnv -> PosRow -> [Z.Expr]
repParams env (TNil _ _)            = []
repParams env (TRow _ _ _ t _ r@TRow{})
                                    = repType env t : repParams env r
repParams env (TRow _ _ _ t _ TNil{}) = [repType env t]
repParams env (TRow _ _ _ t _ TVar{}) = [repType env t]
repParams env t@TVar{}              = [gen env t]
repParams env t                     = error ("codegenzig unexpected row: " ++ prstr t)

rawType env t
  | B.isUnboxable t'                = scalar t'
  | otherwise                       = repType env t
  where t'                          = boxedRepType t

settype env True t                  = rawType env t
settype env _ t                     = repType env t

storageType env t                   = rawType env t

-- The type of an attribute or class variable in a struct: its storageType,
-- but an array for FixedArray[8, float], as an extern struct holds no
-- vector. The vector has the layout of the array.
memberType env t
  | boxedRepType t == tFixed8       = Z.Prefix "[8]" (Z.Lit "f64")
  | otherwise                       = storageType env t

-- Casts ----------------------------------------------------------------------------------------------

-- Every reference is a pointer to the struct of its class, and Zig converts
-- none of them to another by itself but to rt.Word. So a cast stands where
-- the class that an expression has in Zig is not the one that its context
-- takes.

-- The Zig type of the reference that gen gives for e, where it is certain
refType                             :: GenEnv -> Expr -> Maybe Z.Expr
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
  | mk == primMkSet                 = Just (refTo (declRef env qnSetT))
  | mk == primMkDict                = Just (refTo (declRef env qnDict))
refType env (Call _ f _ KwdNil)
  | Var _ q <- CG.stripTApp f, isPrim (unalias env q),
    Just t <- lookup (nstr (noq q)) results
                                    = Just t
  where msg                         = refTo (btn env "B_Msg")
        results                     = [ ("ASYNC",msg), ("AFTER",msg), ("AFTER_NOW",msg), ("COMPLETED",msg), ("CONSTCONT",refTo (rt "Cont")), ("FORMAT",gen env tStr),
                                        ("ConstructionBegin", refTo (btn env "B_Actor")) ]
refType env (Call _ (TApp _ (Var _ q) [t]) PosNil KwdNil)
  | q == primNEWACTOR               = knownRef env t
refType env e@(Call _ f p KwdNil)
  | Var _ q <- CG.stripTApp f, not (isPrim q),
    Just NClass{} <- nameInfo env q = knownRef env (typeOf env e)
  | Just w <- builtinWorker f p     = workerRef env w
  | CG.containsGeneratedMethodCall env e
                                    = Nothing
  | otherwise                       = callRef env f
refType env (Box t e)
  | B.isUnboxable t', boxedExpr env e, typeOf env e == t'
                                    = refType env e
  | B.isUnboxable t', t' /= tFixed8 = Just (refTo (boxType env t'))
  | t' == tFixed8                   = Just (gen env t')
  | boxedExpr env e                 = refType env e
  where t'                          = boxedRepType t
refType env Strings{}               = Just (gen env tStr)
refType env BStrings{}              = Just (gen env tBytes)
refType env List{}                  = Just (refTo (declRef env qnList))
refType env (Tuple _ _ KwdNil)      = Just (refTo (rt "tuple"))
refType _ _                         = Nothing

isPrim (GName m _)                  = m == mPrim
isPrim _                            = False

-- The type of the reference that builtin worker w returns, as zWorker declares
-- it. That of a container's element is known to the caller only.
workerRef env w
  | known (bwABI w), TCon{} <- t    = knownRef env t
  | otherwise                       = Nothing
  where TFun _ _ _ _ t              = sctype (bwSchema w)
        known OptionalShow{}        = False
        known ListBuild{}           = False
        known ListInplace           = False
        known _                     = take 2 (bwCName w) == "B_"

knownRef env t
  | B.isUnboxable (boxedRepType t)  = Nothing
  | otherwise                       = Just (gen env t)

-- The reference e, whatever its Zig type
genLoose                            :: GenEnv -> Expr -> Z.Expr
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
  | Just i <- sharedField env e n   = Z.Index (genReceiver env e .?. "refs") (num i)
genLoose env (DotI _ e i)           = component env e i
genLoose env (Call _ f (PosArg e (PosArg ix PosNil)) KwdNil)
  | Var _ n <- CG.stripTApp f, n == primUGetItem, isNothing (builtinCallPrimitive n)
                                    = gen env n .$ [zArgW env e, genRawExprAs env tInt ix]
genLoose env c@(Call _ f p KwdNil)
  | Var _ q <- CG.stripTApp f,
    Nothing <- CG.concatWorker q,
    Just w <- builtinWorker f p     = genBuiltinCall False env c w p
genLoose env e                      = gen env e

-- The reference e where the context gives its type, that of t
genInto                             :: GenEnv -> Type -> Expr -> Z.Expr
genInto env t e                     = intoType env (gen env t) e

intoType                            :: GenEnv -> Z.Expr -> Expr -> Z.Expr
intoType env t e
  | None{} <- e                     = nil
  | Call _ (TApp _ (Var _ q) [_,t']) (PosArg x PosNil) KwdNil <- e, q == primCAST, not (isUnboxedRep t'), not (rawExpr env x)
                                    = intoType env t x
  | Just t' <- refType env e, t' == t || t == word
                                    = gen env e
  | Paren _ e' <- e                 = intoType env t e'
  | t == word, TFun{} <- typeOf env e
                                    = ptrCast (genLoose env e)
  | t == word                       = genLoose env e
  | otherwise                       = cast (genLoose env e)

-- The reference e with the type of t
castTo                              :: GenEnv -> Type -> Expr -> Z.Expr
castTo env t e
  | refType env e == Just t'        = gen env e
  | otherwise                       = asType t' (intoType env t' e)
  where t'                          = gen env t

-- A cast of a reference that is Zig already
zCastTo                             :: Z.Expr -> Z.Expr -> Z.Expr
zCastTo t e                         = asType t (cast e)

zCast env t e                       = zCastTo (gen env t) e

-- Function pointer cast for calling: non-optional fn pointer, called directly.
zCastFn                             :: Z.Expr -> Z.Expr -> Z.Expr
zCastFn t e                         = asType t (ptrCast e)

-- Cast a value to a type that may be that of a raw scalar: where the C
-- backend relabels a raw value with a scalar cast, the Zig value already has
-- that type, so the cast is a no-op.
zCastVal t e
  | t `elem` rawScalarTypes         = e
  | otherwise                       = zCastTo t e

rawScalarTypes                      = map scalar [tBool,tInt,tU64,tI32,tU32,tI16,tU16,tI8,tU8,tFloat,tFixed8]

-- Initial value for a global of the given type
zZero                               :: GenEnv -> Type -> Z.Expr
zZero env t
  | t' == tBool                     = Z.Lit "false"
  | B.isUnboxable t'                = num 0
  | TUnboxed{} <- t                 = num 0
  | otherwise                       = nil
  where t'                          = boxedRepType t

-- Module ---------------------------------------------------------------------------------------------

zModule                             :: GenEnv -> Module -> [Z.Decl]
zModule env (Module m imps _ stmts) = Z.Const False "std" (at "import" [string "std"]) : zImports env ++
                                      zDecls False (declEnv env stmts) stmts ++
                                      (if inBuiltin env then zWorkers env stmts ++ zSpecialWitnesses env else []) ++
                                      zEmbedDecls env m stmts ++
                                      [ Z.Extern (symbol env extInit) [] void | hasNotImpl stmts, not (extZig env) ] ++
                                      adapters ++
                                      declModule env1 stmts ++
                                      globalDefs ++
                                      [ Z.Var (topIdent env initFlag) (Z.Lit "c_int") (num 0), zExport env initFlag,
                                        cFn (topIdent env initKW) [] void
                                          (Z.Guard (binary "!=" (genTopName env initFlag) (num 0)) (Z.Do (Z.Return Nothing)) :
                                           set (genTopName env initFlag) (num 1) :
                                           callExtInit ++
                                           [ Z.Do (declRef env (GName m initKW) .$ []) | m <- modNames imps ] ++
                                           initTables env1 stmts ++
                                           globalCalls),
                                        zExport env initKW ]
  where extInit                     = name "__ext_init__"
        callExtInit
          | extZig env              = [ Z.Guard (at "hasDecl" [ext, string "__ext_init__"]) (Z.Do (ext .> "__ext_init__" .$ [])) ]
          | hasNotImpl stmts        = [ Z.Do (Z.Id (symbol env extInit) .$ []) ]
          | otherwise               = []
        env1                        = moduleDeclEnv env m stmts
        (globalDefs, globalCalls)   = initGlobalChunks env1 stmts
        -- The methods of closures that share one implementation.
        adapters                    = concat [ declFunction (setInClass (defineTVars q env1)) helper adapter
                                             | (helper,q,adapter) <- CG.closureAdapterDefsX (envX env1) ]

-- The module's own Zig, its .ext.zig
ext                                 :: Z.Expr
ext                                 = Z.Id "ext"

-- The namespaces that a Zig file names (zigImports)
zImports env                        = [ Z.This, Z.Const False "rt" (at "import" [string "acton_zig"] .> "rt"), Z.Imports ] ++
                                      [ Z.Const True "ext" (at "import" [string "ext"]) | extZig env ]

-- A function that C can call
cFn                                 :: Ident -> [(Ident, Z.Expr)] -> Z.Expr -> [Z.Stmt] -> Z.Decl
cFn x params result body            = Z.Fn "" x params True result body

-- Gives definition n of the module its symbol
zExport env n                       = Z.Export (genTopName (modX env $ \x -> x{ CG.structX = Nothing }) n) (symbol env n)

-- A definition of another object, of type t, by its symbol
zExtern                             :: GenEnv -> Name -> Z.Expr -> Z.Expr
zExtern env n t                     = zLinked t (symbol env n)

zLinked t s                         = at "extern" [t, Z.Fields Nothing [("name", string s)]]

-- The arrays of the module's data C file that its embed expressions name
zEmbedDecls env m stmts             = [ Z.Const False symbol (zLinked (Z.Prefix ("*const [" ++ show size ++ "]") (Z.Lit "u8")) symbol)
                                      | (p,size) <- Data.List.nub [ (p,size) | Embed _ p (Just (size,_)) <- embedExprs stmts, size > 0 ], let symbol = embedIdent env m p ]

embedIdent env m p                  = render (CG.embedName env m p)

-- Declaration files -----------------------------------------------------------------------------------

-- | What the Zig files of other modules use of module m: its types, and the
-- functions, methods tables and variables of its source, by their symbols
generateDecls                       :: Acton.Env.Env0 -> Bool -> ExtLang -> Module -> String
generateDecls env ext lang m        = Z.text $ Z.declarationFile $ zDeclFile (zigGenEnv env ext lang m) m

zDeclFile                           :: GenEnv -> Module -> [Z.Decl]
zDeclFile env (Module m _ _ stmts)  = zImports env ++
                                      zDecls True (declEnv env stmts) stmts ++
                                      (if inBuiltin env then zWorkers env stmts ++ zSpecialWitnesses env else []) ++
                                      [ Z.Const True (topIdent env initKW) (zExtern env initKW (pointerNN [] void)) ]

-- The types of the classes of stmts and, in a declaration file (decl), the
-- functions, methods tables and variables of the names of the source. The Zig
-- file defines those, and its declaration file leaves out the names that the
-- passes made up.
zDecls                              :: Bool -> GenEnv -> Suite -> [Z.Decl]
zDecls decl env []                  = []
zDecls decl env (s : ss)            = zDeclStmt decl env s ++ zDecls decl (zDefine decl env (envOf s)) ss

-- The names te defined in env. A declaration file (decl) has the types that the
-- other modules know, those of the module's interface, where a signature or the
-- method of a parent class decides: the definition may take more, or return
-- something narrower. The classes of protocols and extensions are not in the
-- interface, and their methods have the types of the parents'.
zDefine                             :: Bool -> GenEnv -> TEnv -> GenEnv
zDefine False env te                = gdefine te env
zDefine True env te                 = gdefine [ (n, declared (interface n) i) | (n,i) <- te ] env
  where interface n                 = thismod env >>= (`lookupModuleInfo` env) >>= (`moduleLookupName` n)
        declared (Just i') (NDef sc d doc)
          | Just sc' <- schema i'   = NDef (sc `typedAs` sc') d doc
        declared i' (NClass q us te' fin doc)
                                    = NClass q us [ (m, method m i) | (m,i) <- te' ] fin doc
          where method m (NDef sc d doc)
                  | Just sc' <- lookup m known
                                    = NDef (sc `typedAs` sc') d doc
                method _ i          = i
                known               = [ (m,sc) | Just (NClass _ _ te _ _) <- [i'], (m,i) <- te, Just sc <- [schema i] ] ++
                                      [ (m,sc) | (m,i) <- reverse (parentTEnv (gdefine te env) us), m /= initKW, Just sc <- [schema i] ]
        declared _ i                = i
        schema (NDef sc _ _)        = Just sc
        schema (NSig sc _ _)        = Just sc
        schema _                    = Nothing

-- The type of a definition with the parameters and the result of its signature.
-- The definition takes the witnesses too, after the continuation.
typedAs                             :: TSchema -> TSchema -> TSchema
typedAs sc sc'
  | TFun l fx p k _ <- sctype sc, TFun _ _ p' _ t <- sctype sc'
                                    = let (cont, params) = span isCont (CG.rowTypes p')
                                          definition     = drop (length cont) (CG.rowTypes p)
                                          witnesses      = take (length definition - length params) definition
                                      in sc{ sctype = TFun l fx (foldr posRow posNil (cont ++ witnesses ++ params)) k t }
  | otherwise                       = sc
  where isCont (TCon _ c)           = tcname c == primCont
        isCont _                    = False

zDeclStmt decl env (Decl _ ds)      = concat [ zDecl decl (zDefine decl env (envOf ds)) d | d <- ds, not (decl && madeUp (dname' d)) ]
zDeclStmt True env s                = [ Z.Const True (topIdent env n) (zExtern env n (Z.Prefix "*" (storageType env t))) | (n,NVar t) <- envOf s, not (madeUp n) ]
zDeclStmt False _ _                 = []

zDecl decl env (Class _ n q as b _ _)
  | Just spec <- CG.sharedClosureSpec env (NoQ n)
                                    = [ Z.Const decl (topIdent env n) (rtn (render (CG.sharedPayload spec))) ]
  | nested env n, decl              = zStruct env True n q as b methods (\env -> zTableStruct env True n q ++ witness env ++ externs env ++
                                                                                 maybe [] (zFunction env) (newactOf env n))
  | otherwise                       = []
  where methods                     = [ d | Decl _ ds <- b, d@Def{} <- ds ]
        tc                          = TC (NoQ n) (map tVar $ qbound q)
        -- The one object of a builtin witness class whose constructor takes
        -- no arguments, which base defines
        witness env                 = [ zWitness env True (Derived n suffixWitness) n | inBuiltin env ]
        externs env                 = Z.Const True (defName env t) (zExtern env t (Z.Prefix "*" (genTopName env (Derived n suffixClass)))) :
                                      zConstructor env True n b ++
                                      [ Z.Const True (defName env m) (zExtern env m (uncurry pointerNN (fromJust (zMethodType (setInClass (defineTVars q env)) tc d (deco d')))))
                                      | d' <- methods, let { d = dname d'; m = methodname n d }, not (CG.isClosureName n) || emitClosureMethod env n d ]
          where t                   = Derived n suffixMethods
zDecl True env d@Def{}
  | Derived c _ <- dname d, nested env c
                                    = []
  | otherwise                       = zFunction env d
zDecl _ _ _                         = []

-- Witness w, an object of class c, which base defines
zWitness env public w c             = Z.Const public (defName env w) (zExtern env w (Z.Prefix "**" (genTopName env c)))

-- Function d of the module, which another object defines
zFunction env d                     = [ Z.Const True (defName env (dname d)) (zExtern env source (pointerNN (repParams env row) (repType env result))) ]
  where (row, result)               = fromMaybe (prowOf (pos d), exposeMsg (dfx d) (fromJust (ann d))) (functionSig env [] (NoQ (dname d)))
        source | extCopied env d    = CG.extCopyName (dname d)
               | otherwise          = dname d

-- The function that makes an actor of class n, if n is an actor's
newactOf env n                      = Map.lookup n (CG.newactsX (envX env))

-- The struct of the objects of class n, which holds what belongs to the class
-- after its fields: those of its attributes in Acton. The struct of a class
-- whose __init__ is in the .ext.zig of the module is there. It starts with the
-- same fields and may have more, which generated code does not know of.
zStruct                             :: GenEnv -> Bool -> Name -> QBinds -> [TCon] -> Suite -> [Decl] -> (GenEnv -> [Z.Decl]) -> [Z.Decl]
zStruct env public n q as b defs members
  | CG.handwrittenStruct env n b, not (inBuiltin env), not (extZig env)
                                    = [ Z.Const public (topIdent env n) (at "compileError" [string ("the layout of class " ++ nstr n ++
                                          " is written in C: it belongs in Zig, in the .ext.zig of its module")]) ]
  | not (definedInC env n b)        = struct ([ Z.Field f t | (f,t) <- zProps env1 n tc as b ] ++
                                              [ Z.Const True (defName env1 (Derived n ownLayout)) (Z.Lit "true") | definedInExt env n b ] ++
                                              members env1)
  | otherwise                       = struct (nativeFields env n ++ members env1 ++ [ zWorker env1 m w | (m,w) <- workersOf env n ])
  where struct ds                   = [ Z.Const public (topIdent env n) (Z.Struct "extern struct" (Z.Field "class" (Z.Prefix "*" (genTopName env1 (Derived n suffixClass))) : ds)) ]
        env1                        = inStruct env n defs
        tc                          = TC (NoQ n) (map tVar $ qbound q)

-- What generated code sees of the objects of a class of base after the class:
-- the value of a scalar, with what rt needs to box it. It reaches the rest
-- through rt and the functions of base, and never makes such an object itself.
nativeFields                        :: GenEnv -> Name -> [Z.Decl]
nativeFields env n
  | t : _ <- [ t | t <- [tInt,tI32,tI16,tI8,tU64,tU32,tU16,tU8,tU1,tFloat,tBool,tCptr], noq (tcname (tcon t)) == n ]
                                    = [ Z.Field "val" (scalar t),
                                        Z.Const True "Raw" (scalar t),
                                        Z.Const True "type_name" (string (nstr n)),
                                        Z.Const True "id" (rt (class_id t)),
                                        Z.Const True "box" (rt "Boxing" .$ [at "This" []] .> "box") ]
  | otherwise                       = []

-- The struct of the methods table of class n
zTableStruct env public n q         = [ Z.Const public (defName env (Derived n suffixClass)) (Z.Struct "extern struct" (Z.Field "class" (rt "Class") : map (uncurry Z.Field) (initdef : serial ++ meths))) ]
  where tc                          = TC (NoQ n) (map tVar $ qbound q)
        serial                      = [ (cnameStr serializeKW, pointerTo [gen env tc, gen env tSerialstate] void),
                                        (cnameStr deserializeKW, pointerTo [gen env tc, gen env tSerialstate] (gen env tc)) ]
        initdef : meths             = zFields (setInClass env) tc

-- The constructor of class n, which another object defines
zConstructor env public n b
  | CG.hasConstructor env n b,
    TFun _ _ r _ t <- sctype $ fst $ schemaOf env (eVar n)
                                    = [ Z.Const public (defName env c) (zExtern env c (pointerNN (zRawParams env r) (rawType env t))) ]
  | otherwise                       = []
  where c                           = Derived n suffixNew

-- The objects of builtin witness classes for the common types of an element
-- or key (CG.staticWitnessName, Boxing), which base defines
zSpecialWitnesses env               = [ zWitness env True (Derived (Derived c k) suffixWitness) c
                                      | (p,t,keys) <- [ (nMapping, nDict, [nInt,nU64,nStr,nBytes]),
                                                        (nMutIndexed, nArray, [nInt,nFloat]),
                                                        (nCollection, nArray, [nInt,nFloat]),
                                                        (nContainer, nArray, [nInt,nFloat]) ],
                                        let c = Derived p t, k <- keys ]

-- The functions of builtin types that the compiler calls without a witness
-- (Acton.BuiltinCalls). Those of a type are in its struct (workersOf), and the
-- others have their C names without the prefix.
zWorkers env stmts                  = [ zWorker env (drop 2 c) w | (c,w) <- Map.toList builtinWorkers, c `notElem` constructors, isNothing (workerMember env c) ]
  where constructors                = [ symbol env (Derived n suffixNew) | Decl _ ds <- stmts, Class{dname=n} <- ds ]

-- Worker w by its C name. rt.worker links to the function, or takes the one
-- that the runtime has inline.
zWorker                             :: GenEnv -> Ident -> BuiltinWorker -> Z.Decl
zWorker env n w                     = Z.Const True n (rt "worker" .$ [string (bwCName w), pointerNN params result])
  where (params,result)             = signature
        signature                   = (zipWith param [0..] (CG.rowTypes r) ++ map extra (bwExtraArgs w) ++ classArg, resultType t)
          where TFun _ _ r _ t      = sctype (bwSchema w)
        param i t                   = case bwABI w of
                                        BoxedValue c   -> cref c
                                        OptionalShow c -> cref c
                                        _              -> raw t
        cref "B_tuple"              = refTo (rt "tuple")
        cref c                      = refTo (btn env c)
        raw t                       = rawType env t
        extra "B_None"              = word
        extra _                     = Z.Lit "i64"
        classArg                    = case bwABI w of
                                        ListBuild _ -> [Z.Prefix "*const " (rt "Class")]
                                        _           -> []
        resultType t                = case bwABI w of
                                        NativeCompare _ -> Z.Lit "c_int"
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
zFields                             :: GenEnv -> TCon -> [(Ident, Z.Expr)]
zFields env c                       = concatMap field (vsubst [(tvSelf,tCon c)] (fullAttrEnv env c))
  where field (n, NDef sc dec _)    = [(cnameStr n, slot n dec sc)]
        field (n, NVar t)           = [(cnameStr n, memberType env t)]
        field (n, NSig _ Property _) = []
        field (n, NSig sc dec _)    = [(cnameStr n, slot n dec sc)]
        slot n dec sc               = maybe (memberType env (sctype sc)) (uncurry pointerTo) (zMethodType env c n dec)

-- The parameters and the result of method n of class c
zMethodType                         :: GenEnv -> TCon -> Name -> Deco -> Maybe ([Z.Expr], Z.Expr)
zMethodType env c n dec             = case B.rtypeOf env c n of
                                        ft@(TFun _ fx p _ t)
                                          | CG.isMaybeOutFunction n ft -> Just (params p ++ [Z.Prefix "*" word], Z.Lit "bool")
                                          | otherwise                 -> Just (params p, repType env (exposeMsg fx t))
                                        _                           -> Nothing
  where params p                    = repParams env (vsubst [(tvSelf,tCon c)] (if dec == Static then p else posRow (tCon c) p))

-- The fields of the instance struct of class n after its method table link,
-- as the C header lays them out (CG.optionalFieldDecls). An optional scalar
-- that n declares sits in place, with its presence bit in a mask word of n,
-- unless n has a native layout. An optional field of a parent class has the
-- layout of the class that declares it, which its instance struct shows.
zProps                              :: GenEnv -> Name -> TCon -> [TCon] -> Suite -> [(Ident, Z.Expr)]
zProps env n tc as b
  | CG.isClosureName n              = [ property i t | (i,t) <- props ]
  | otherwise                       = concat [ declaration i t | (i,t) <- props ]
  where props                       = CG.memberProps env n
        native                      = any hasNotImpl [ ss | Decl _ ds <- b, Def{dbody=ss} <- ds ]
        property i t
          | i == name "_exception_show", CG.isExceptionClass env tc
                                    = (cnameStr i, gen env tValue)
          | otherwise               = (cnameStr i, memberType env t)
        declaration i t
          | CG.optionalFieldCandidate t,
            c : _ <- [ c | c <- as, hasAttr env c i ]
                                    = inherited (CG.optionalFieldOwner env (tcname c) i) i t
          | not native,
            Just (o,p) <- CG.optionalFieldPosition env (NoQ n) i, o == NoQ n,
            Just s <- CG.optionalScalar t
                                    = [ (optMask env o p, presence o (p `div` 64)) | p `mod` 64 == 0 ] ++ [ (cnameStr i, rawType env s) ]
          | otherwise               = [ property i t ]
        -- The presence bits of the optional scalars of class o in mask word k
        presence o k                = Z.Bits [ cnameStr j | (j,_) <- CG.classProps env o, Just (o',p) <- [CG.optionalFieldPosition env o j], o' == o,
                                                            isJust (CG.optionalScalar (B.fieldType env (TC o (map tVar $ classTVars o)) j)), p `div` 64 == k ]
          where classTVars c        = case findQName c env of
                                        NClass q _ _ _ _ -> qbound q
                                        _                -> []
        inherited o i t             = [ (m, layout o m void) | Just (_,p) <- [CG.optionalFieldPosition env o i], p `mod` 64 == 0, let m = optMask env o p ] ++
                                      [ (cnameStr i, layout o (cnameStr i) (memberType env t)) ]
        layout o f absent           = rt "FieldOr" .$ [zstructRef env o, string f, absent]

-- The parameters of the C ABI of a constructor, raw
zRawParams                          :: GenEnv -> PosRow -> [Z.Expr]
zRawParams env (TNil _ _)           = []
zRawParams env (TRow _ _ _ t _ r@TRow{})
                                    = rawType env t : zRawParams env r
zRawParams env (TRow _ _ _ t _ _)   = [rawType env t]
zRawParams env t@TVar{}             = [gen env t]
zRawParams env t                    = error ("codegenzig unexpected row: " ++ prstr t)

-- Declarations ----------------------------------------------------------------------------------------

declModule                          :: GenEnv -> Suite -> [Z.Decl]
declModule env []                   = []
declModule env (Decl _ ds : ss)     = concat [ placed (dloc d) (declDecl env1 d) | d <- ds ] ++ declModule env1 ss
  where env1                        = gdefine (envOf ds) env
declModule env (Signature{} : ss)   = declModule env ss
declModule env (s : ss)             = concat [ [Z.Var (topIdent env n) (storageType env t) (zZero env t), zExport env n] | (n,NVar t) <- te ] ++
                                      declModule env1 ss
  where te                          = excludeDefined env (envOf s)
        env1                        = gdefine te env

-- | Declarations for what is at l in the source: a function among them that has
-- no place of its own, such as a constructor, has that one
placed                              :: SrcLoc -> [Z.Decl] -> [Z.Decl]
placed l ds                         = map put ds
  where put (Z.Fn before x ps c t b)
          | null [ () | Z.Line _ <- take 1 b ] = Z.Fn before x ps c t (place l ++ b)
        put (Z.Const pub x (Z.Struct w ms)) = Z.Const pub x (Z.Struct w (map put ms))
        put d                       = d

-- The place of the statements that follow, if it is known
place                               :: SrcLoc -> [Z.Stmt]
place l                             = [ Z.Line l | l /= NoLoc ]

-- The parameters p of function n of type t with their Zig types
parZigTypes                         :: GenEnv -> Name -> Deco -> Type -> PosPar -> [(Name, Z.Expr)]
parZigTypes env n d t p
  | not (contextIs env CtxClass) || d == Static
                                    = match p (posrow t)
  | isInit n                        = pars p
  | otherwise                       = take 1 (pars p) ++ match (rest p) (posrow t)
  where pars (PosPar x (Just a) _ p') = (x, storageType env a) : pars p'
        pars _                      = []
        rest (PosPar _ _ _ p')      = p'
        rest p'                     = p'
        match (PosPar x (Just a) _ p') (TRow _ _ _ _ _ r)
                                    = (x, settype env (raw a) a) : match p' r
        match PosNIL _              = []
        match p' TVar{}             = pars p'
        match p' t'                 = error ("Internal error CodeGenZig.parZigTypes: n = "++show n++", p = "++show p'++", t ="++show t')
        raw TUnboxed{}              = True
        raw _                       = False
        isInit (Derived _ x)        = x == initKW
        isInit x                    = x == initKW

-- Parameters with the types that Acton gives them
genPars                             :: GenEnv -> PosPar -> [(Ident, Z.Expr)]
genPars env (PosPar n (Just t) _ p) = (local env n, storageType env t) : genPars env p
genPars env _                       = []

parNames (PosPar n _ _ p)           = n : parNames p
parNames _                          = []

-- The parameters of function def with their types, as its C prototype has
-- them, its Acton type and the type of its result
defSignature                        :: GenEnv -> Decl -> ([(Ident, Z.Expr)], Type, Z.Expr)
defSignature env (Def _ n q p KwdNIL (Just t) _ d fx _)
                                    = ([ (local env x, a) | (x,a) <- parZigTypes env1 n d t1 p ] ++ [ nextOutPar | CG.isMaybeOutFunction n t1 ], t1, t3)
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
        t3 | CG.isMaybeOutFunction n t1 = Z.Lit "bool"
           | otherwise              = settype env (rawReturn (restype t1)) t2
        rawReturn TUnboxed{}        = True
        rawReturn _                 = False

-- Whether Zig calls top-level function def through its external copy in the
-- module's native C (see CG.extCopies)
extCopied env d                     = CG.extHeaderX (envX env) && not (contextIs env CtxClass) && hasNotImpl (dbody d)

-- Function def, which another object defines with the symbol of name s
zForeign env s def                  = [ Z.Extern (symbol env s) (map snd params) result, Z.Const False (defName env (dname def)) (Z.Id (symbol env s)) ]
  where (params, _, result)         = defSignature env def

-- The body of function f: a call of its implementation in the module's own
-- Zig, a function of the same name, in the struct of its class for a method
extCall env f result args           = [ ret (rt "call" .$ [result, implementation f, Z.Items args]) ]
  where implementation (Derived c n)
          | contextIs env CtxClass  = extStruct env c .> cnameStr n
        implementation n            = extStruct env n

-- The public function accepts arbitrary witnesses. Compare their addresses
-- before converting any argument, leaving the original body as the fallback.
workerDispatch                      :: GenEnv -> Name -> [Z.Stmt]
workerDispatch env n
  | not (contextIs env CtxClass),
    Just (Spec.Dispatch calls) <- Map.lookup n (CG.specialisationsX (envX env))
                                    = map dispatch calls
  | otherwise                       = []
  where dispatch plan               = Z.Guard (allOf guards) (ret result)
          where guards              = map same (Spec.checks plan) ++ concatMap sameClass (Spec.classChecks plan)
                call                = genTopName env (Spec.targetName plan) .$ map arg (Spec.arguments plan)
                result              = maybe call (\ty -> genBoxed env ty call) (Spec.boxResult plan)
        address p                   = at "intFromPtr" [p]
        same (v,sw)                 = binary "==" (address (genLocal env v)) (address (staticWitnessValue env (B.staticWitnessExpr sw)))
        sameClass (v,cls)           = [ binary "!=" (genLocal env v) nil,
                                        binary "==" (address (genLocal env v .?. "class")) (address (tableRef env (NoQ cls))) ]
        arg (v,Nothing)             = genLocal env v
        arg (v,Just ty)             = zUnboxVal env ty (genLocal env v)

-- Whether class c has its own method n: not if it shares one with others
emitClosureMethod env c n           = n /= initKW && Map.notMember (c,n) (CG.closureAdaptersX $ envX env)

-- These adapters never inspect captures. Give their receiver the instantiated
-- primitive base type and canonical parameter names. Boxed pointers use the
-- RTS's existing $WORD calling convention; raw values keep their exact types.
closureAdapter                     :: GenEnv -> Name -> QBinds -> Decl -> Maybe Decl
closureAdapter env c q d@Def{dname=n, pos=p@(PosPar receiver _ Nothing (PosPar cont _ Nothing _)),
                            dbody=[Return _ (Just (Call l f (PosArg (Var _ (NoQ k)) (PosArg result PosNil)) KwdNil))]}
  | n == attr_call_, k == cont, CG.adapterPars p,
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
        renamePars _ _              = error "Internal error CodeGenZig.closureAdapter: non-positional adapter"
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

adapterResult receiver target args (Box _ e) = adapterResult receiver target args e
adapterResult receiver target args (Call _ (Dot _ (Var _ (NoQ self)) method) p KwdNil)
                                    = self == receiver && method == target &&
                                      map adapterArgName (posargs p) == map Just args
adapterResult _ _ _ _               = False

adapterArgName (Var _ (NoQ n))       = Just n
adapterArgName (Box _ e)             = adapterArgName e
adapterArgName (UnBox _ e)           = adapterArgName e
adapterArgName _                    = Nothing

-- Closures whose adapters are the same function, in signature and body, share
-- one. This retains result conversions and effect families.
shareClosureAdapters env stmts      = modX env $ \x -> x{ CG.closureAdaptersX = methods, CG.closureAdapterDefsX = reverse defs }
  where (_,methods,defs)            = foldl' add ([],Map.empty,[])
                                        [ (n,q,d) | Decl _ ds <- stmts, Class _ n q _ b _ _ <- ds, CG.isClosureName n,
                                          isNothing (CG.sharedClosureSpec env (NoQ n)),
                                          Decl _ ms <- b, d@Def{} <- vsubst [(tvSelf,tCon (TC (NoQ n) (map tVar $ qbound q)))] ms ]
        add acc@(seen,methods,defs) (c,q,d)
          | Just adapter <- closureAdapter env c q d,
            let function = declFunction (setInClass (defineTVars q env)) (Internal Tempvar (packText "closure_adapter") 0) adapter
                helper = Internal Tempvar (packText "closure_adapter") (length seen + 1)
                                    = case lookup function seen of
                                        Just owner -> (seen, Map.insert (c,dname d) owner methods, defs)
                                        Nothing    -> ((function,helper) : seen, Map.insert (c,dname d) helper methods, (helper,q,adapter) : defs)
          | otherwise               = acc

declFunction                        :: GenEnv -> Name -> Decl -> [Z.Decl]
declFunction env f def@(Def dloc n q p KwdNIL (Just t) b d fx ddoc)
  | hasNotImpl b, not (extZig env)  = zForeign env f def
  | Just Spec.PrivateWorker <- Map.lookup f (CG.specialisationsX (envX env))
                                    = [ function ]
  | otherwise                       = [ function, zExport env f ]
  where (params, t1, t3)            = defSignature env def
        function                    = cFn (defName env f) params t3 (place dloc ++ workerDispatch env2 f ++ retslot ++ body ++ capstone)
        -- The front end guarantees that all paths return. Zig must be told.
        body
          | hasNotImpl b            = extCall env f t3 (map (genLocal env) (parNames p))
          | Derived c n0 <- n, n0 == getAttrKW = genGetAttr env2 c
          | Just rows <- CG.versionedRows env2 p b = genVersionedRows env2 rows b
          | otherwise               = genSuite env2 b
        capstone                    = [ unreachable | not (hasNotImpl b), fallsThrough b ]
        -- functions containing sync-try forms get a slot for relayed returns
        retslot                     = [ Z.Local (local env retSlot) (Just t3) (Z.Lit "undefined") | tryReturns b ]
        env1                        = CG.setFreshSelf freshSelfName $ CG.setMaybeOut mbMaybeOut $ setRet t2 $ declareAs parTypes $ ldefine (envOf p) $ defineTVars q env
        freshSelfName
          | CG.plainClassX (envX env),
            Derived _ n0 <- n,
            CG.isInitName n0,
            d == NoDec,
            PosPar x _ _ _ <- p     = Just x
          | otherwise               = Nothing
        env2                        = pushMark mInFn $ modX env3 $ \x -> x{ CG.stackIteratorsX = if t2 == tR then [] else loops, CG.dictKeysX = CG.keyLoops loops }
        loops                       = CG.stackIteratorLocals env3 b
        env3                        = modX env1 $ \x -> x{ CG.iteratorWitnessesX = [ (n,e) | Assign _ [PVar _ n _] e <- b, isWitness n ] }
        t2                          = exposeMsg fx t
        parTypes                    = parZigTypes (defineTVars q env) n d t1 p
        mbMaybeOut
          | CG.isMaybeOutFunction n t1 = CG.maybeValueType t2
          | otherwise               = Nothing

unreachable                         = Z.Do (Z.Lit "unreachable")

declDecl                            :: GenEnv -> Decl -> [Z.Decl]
declDecl env d@Def{}
  | Derived c s <- dname d, s == suffixNewact, nested env c
                                    = []          -- in the struct of the actor's class
  | extCopied env d                 = zForeign env (CG.extCopyName (dname d)) d
  | otherwise                       = declFunction env (dname d) d

declDecl env (Class _ n q as b _ ddoc)
  | Just (family,_) <- CG.sharedClosureSpec env (NoQ n)
                                    = declSharedClosure env1 n q b' family
  | CG.isClosureName n              = zStruct env False n q as b' [ d | Decl _ ds <- b', d@Def{} <- ds ]
                                        (\env -> zTableStruct env False n q ++ declClosure (setInClass (defineTVars q env)) n q b')
  where b'                          = vsubst [(tvSelf, tCon c)] b
        c                           = TC (NoQ n) (map tVar $ qbound q)
        env1                        = setInClass (defineTVars q env)

declDecl env (Class _ n q as b _ ddoc)
  | nested env n                    = checkLayout ++ checkParents ++
                                      zStruct env (definedInC env n b) n q as b defs
                                        (\env -> zTableStruct env False n q ++ members env ++ maybe [] (\d -> declFunction env (dname d) d) (newactOf env n))
  | otherwise                       = members env
  -- Builtin C owns storage so its bootstrap initializers survive until the
  -- registry is ready. Zig fills the same tables during module initialization.
  where -- The Zig of the module has a struct of its own for a class with methods there
        checkLayout                 = [ Z.Comptime [ Z.Do (rt (if definedInExt env n b then "startsLayout" else "sameLayout") .$ [genTopName env n, extStruct env n]) ]
                                      | extZig env, CG.nativeLayout b ]
        -- The fields that a subclass adds would have the place of those that
        -- only an .ext.zig knows of
        checkParents                = [ Z.Comptime [ Z.Guard (at "hasDecl" [zstructRef env p, string (memberName env p ownLayout)])
                                                             (Z.Do (at "compileError" [string ("class " ++ nstr n ++ " subclasses " ++ render (pretty p) ++
                                                               ", whose struct is in the .ext.zig of its module: such a class cannot be subclassed")])) ]
                                      | Name{} <- [n], a <- as, let p = unalias env (tcname a), GName m _ <- [p], m `notElem` [mBuiltin, mPrim],
                                        extZig env || not (isOwn env m) ]
        members env                 = let env1 = setInClass (defineTVars q env)
                                      in [ zWitness env False (Derived n suffixWitness) n | inBuiltin env, nested env n ] ++
                                         concat [ declDecl (CG.setPlainClass (null sup_c) env1) d{ dname = methodname n (dname d) } | d <- defs ] ++
                                         support env1 ++ table env
        defs                        = [ d | Decl _ ds <- b', d@Def{} <- ds ]
        table env
          | inBuiltin env           = [ Z.Const False (defName env t) (zExtern env t (Z.Prefix "*" (tableType env))) ]
          | otherwise               = zTable env n (tableType env)
        t                           = Derived n suffixMethods
        tableType env               = genTopName env (Derived n suffixClass)
        b'                          = vsubst [(tvSelf, tCon c)] b
        c                           = TC (NoQ n) (map tVar $ qbound q)
        props                       = CG.declaredProps env n
        sup_c                       = filter ((== qnActor) . tcname) as
        support env1
          | definedInC env n b      = nativeDecls env1 n b c
          | definedInExt env n b    = extSerialization env1 n c ++ declCleanup env1 n sup_c ++ declCon env1 n q b
          | otherwise               = declSerialize env1 n c props sup_c ++
                                      declDeserialize env1 n c props sup_c ++
                                      declCleanup env1 n sup_c ++ declCon env1 n q b

declDecl env Typedef{}              = []

-- The methods table of class n, which the module initialization fills in
zTable env n t                      = [ Z.Var (defName env (Derived n suffixMethods)) t (Z.Id "std" .> "mem" .> "zeroes" .$ [t]), zExport env (Derived n suffixMethods) ]

-- The parameters of a function that serializes or restores an object of type t
serialParams                        :: GenEnv -> Z.Expr -> [(Ident, Z.Expr)]
serialParams env t                  = [ (local env selfParam, t), (local env stateParam, gen env tSerialstate) ]

selfParam                           = name "self"
stateParam                          = name "state"

-- A closure of a runtime family: its typed body, a restore wrapper that
-- supplies its descriptor, and the descriptor, which the family's class_init
-- fills in (initTables).
declSharedClosure env n q b family  = [ cFn (topIdent env call) ((self', receiver) : [ (v,t) | (t,v) <- sharedArgs ]) resultType
                                          (start self selfT self' : [ start arg t value | (arg,t,(_,value)) <- zip3 (bound args) (parTypes args) sharedArgs ] ++
                                           genSuite env1 body ++
                                           [ unreachable | fallsThrough body ]),
                                        zExport env call,
                                        cFn (topIdent env restorer) (serialParams env (Z.Prefix "?" receiver)) receiver
                                          [ ret (rtn (render (CG.sharedHelper family "restore")) .$ [tableAddr env (NoQ n), genLocal env selfParam, genLocal env stateParam]) ],
                                        zExport env restorer,
                                        Z.Var (topIdent env table) (rtn (render (CG.sharedClass family))) (Z.Lit "undefined"),
                                        zExport env table ]
  where [Def{pos=p@(PosPar self (Just selfT) Nothing args),dbody=body,ann=Just result,dfx=fx}]
                                    = [d | Decl _ ds <- b, d@Def{dname=i} <- ds, i == CG.sharedPrimary family]
        env1                        = pushMark mInFn $ CG.setMaybeOut Nothing $ setRet (exposeMsg fx result) $ declare (envOf p) $ ldefine (envOf p) env
        table                       = Derived n suffixMethods
        receiver                    = Z.Prefix "*" (rtn (render (CG.sharedReceiver family)))
        self'                       = "$closure"
        sharedArgs                  = [ (if render t == "$WORD" then word else Z.Prefix "*" (rtn (render t)), render v) | (t,v) <- CG.sharedArgs family ]
        resultType
          | CG.sharedPrimary family == attr_asyn_ = refTo (btn env "B_Msg")
          | otherwise               = rt "R"
        call                        = methodname n $ CG.sharedPrimary family
        restorer                    = methodname n deserializeKW
        start v t value             = Z.Local (local env v) (Just (repType env t)) (cast (Z.Id value))
        parTypes (PosPar _ (Just t) Nothing rest) = t : parTypes rest
        parTypes _                  = []

-- Any other closure: its methods, except those it shares (adapters), the
-- table of its capture fields, which closures with the same field types
-- share, the layout that the runtime serializes it with, and its constructor.
declClosure env n q b               = concat [ declDecl env d{ dname = methodname n (dname d) }
                                             | Decl _ ds <- b, d@Def{} <- ds, emitClosureMethod env n (dname d) ] ++
                                      fields ++ layout ++ serializer ++ deserializer ++ constructor ++
                                      zTable env n tableType
  where tc                          = TC (NoQ n) (map tVar $ qbound q)
        tableType                   = zstructRef env (NoQ (Derived n suffixClass))
        props                       = CG.closureProps env n q
        (owner,ownerCaptures)       = Map.findWithDefault (n, map fst props) n (CG.closureFieldsX $ envX env)
        own c s                     = genTopName env (Derived c s)
        define s e                  = [ Z.Const False (defName env (Derived n s)) e ]
        struct c                    = zstructRef env (NoQ c)
        offset c i                  = at "offsetOf" [struct c, string (cnameStr i)]
        size c i                    = at "sizeOf" [at "FieldType" [struct c, string (cnameStr i)]]
        -- The compact closure codec uses word-sized temporaries. A closure
        -- with an eight-lane capture serializes field by field.
        hasVectorCapture            = any ((== tFixed8) . snd) props
        fields
          | null props || hasVectorCapture
                                    = []
          | owner == n              = define closureFields (Z.Rows (Z.Prefix "[_]" (rt "ClosureField"))
                                        [ Z.Fields Nothing [("offset", offset n i), ("size", size n i), ("class_id", rtn (CG.closureFieldId t))] | (i,t) <- props ])
          | otherwise               = [ Z.Comptime [ Z.Guard (Z.Op "or" [binary "!=" (offset n i) (offset owner j), binary "!=" (size n i) (size owner j)])
                                                             (Z.Do (at "compileError" [string "Closure capture layout mismatch"])) | ((i,_),j) <- zip props ownerCaptures ] ]
        layout
          | hasVectorCapture        = []
          | otherwise               = define closureLayout (rt "closureLayout" .$ [struct n, tableRef env (NoQ n), Z.Addr (if null props then Z.Items [] else own owner closureFields)])
        self                        = gen env (tCon tc)
        parameters                  = serialParams env self
        codec f                     = rt f .$ [genLocal env selfParam, Z.Addr (own n closureLayout), genLocal env stateParam]
        serializer
          | hasVectorCapture        = declSerialize env n tc props []
          | otherwise               = [ cFn (defName env (methodname n serializeKW)) parameters void [ Z.Do (codec "closure_serialize") ],
                                        zExport env (methodname n serializeKW) ]
        deserializer
          | hasVectorCapture        = declDeserialize env n tc props []
          | otherwise               = [ cFn (defName env (methodname n deserializeKW)) parameters self [ ret (codec "closure_deserialize") ],
                                        zExport env (methodname n deserializeKW) ]
        TFun _ _ r _ _              = sctype $ fst $ schemaOf env (eVar n)
        conPars                     = pPar paramNames r
        parTypes                    = zip (bound conPars) (map snd (genPars env conPars))
        captures                    = concat [ drop 1 (bound p) | Decl _ ds <- b, Def{dname=i,pos=p} <- ds, i == initKW ]
        assignments
          | Data.List.sort captures == Data.List.sort (map fst props), length captures == length (bound conPars)
                                    = [ set (gen env tmpV .?. cnameStr i) (capture i arg) | (i,arg) <- zip captures (bound conPars) ]
          | otherwise               = error "Internal error CodeGenZig.declClosure: capture/constructor mismatch"
        capture i arg
          | Just t <- lookup i props, lookup arg parTypes == Just (storageType env t)
                                    = genLocal env arg
          | otherwise               = cast (genLocal env arg)
        constructor                 = [ cFn (defName env (Derived n suffixNew)) (genPars env conPars) self
                                          (Z.Local (zident tmpV) (Just self) (act_new env n) : assignments ++ [ ret (gen env tmpV) ]),
                                        zExport env (Derived n suffixNew) ]

-- The body of __get_attr__(self, name): one branch per property, comparing the
-- bytes of name without allocating, then None
genGetAttr env cname                = [ Z.When [(rt "strIs" .$ [genLocal env nameKW, string (nstr n)], Nothing, [ ret (cast (value t n)) ])] []
                                      | (n,t) <- CG.declaredProps env cname, not (isWitness n) ] ++ [ ret nil ]
  where value t n
          | Just s <- CG.optionalScalar t
                                    = optBox env s (NoQ cname) (genReceiver env self) n
          | B.isUnboxable t         = genBoxed env t (field n)
          | otherwise               = field n
        field n                     = genField env self n
        self                        = eVar (name "self")

nativeDecls env n b c               = zConstructor env False n b ++
                                      [ linked (methodname n serializeKW) [self, state] void,
                                        linked (methodname n deserializeKW) [self, state] self,
                                        linked (methodname n attr_finalizer) [anyRef, anyRef] void ]
  where self                        = gen env (tCon c)
        state                       = gen env tSerialstate
        linked f params result      = Z.Const False (defName env f) (zExtern env f (pointerNN params result))

-- The serialization of class n, whose instance struct the module's own Zig has
extSerialization env n c            = concat [ [ cFn (defName env f) (serialParams env self) result (extCall env f result [genLocal env selfParam, genLocal env stateParam]),
                                                 zExport env f ]
                                             | (i,result) <- [(serializeKW, void), (deserializeKW, self)], let f = methodname n i ]
  where self                        = gen env (tCon c)

declCleanup env n sup_c
  | not (null sup_c)                = [ cFn (defName env f) [(local env obj, anyRef), ("$context", anyRef)] void
                                          [ Z.Local (local env self) (Just (genTypeName env (NoQ n))) (cast (genLocal env obj)),
                                            Z.Discard (genLocal env self .?. "class" .> cnameStr cleanupKW .?$ [genLocal env self]) ],
                                        zExport env f ]
  | otherwise                       = []
  where self                        = name "self"
        obj                         = name "obj"
        f                           = methodname n attr_finalizer

declSerialize env n c props sup_c   = [ cFn (defName env f) (genPars env pars) void (super_step ++ [ step i | i <- props, fst i `notElem` super_attrs ]),
                                        zExport env f ]
  where f                           = methodname n serializeKW
        pars                        = PosPar self (Just $ tCon c) Nothing $ PosPar st (Just tSerialstate) Nothing PosNIL
        st                          = name "state"
        self                        = name "self"
        super_step                  = [ Z.Do (serializeSup env (tcname c) .?$ [zCast env (tCon0 (tcname c) []) (genLocal env self), genLocal env st]) | [c] <- [sup_c] ]
        super_attrs                 = [ i | c <- sup_c, i <- conAttrs env (tcname c) ]
        field i                     = genLocal env self .?. cnameStr i
        object e                    = Z.Do (rt "step_serialize" .$ [e, genLocal env st])
        step (i,t)
          | Just s <- CG.optionalScalar t
                                    = object (optBox env s (NoQ n) (genLocal env self) i)
          | t == tFixed8            = object (fromVector env (field i))
          | B.isUnboxable t         = Z.Do (rt "serializeRaw" .$ [boxType env t, Z.Addr (field i), genLocal env st])
          | otherwise               = object (field i)

declDeserialize env n c props sup_c = [ cFn (defName env f) (genPars env pars) (gen env (tCon c))
                                          (Z.Local (local env self) (Just (gen env (tCon c))) (binary "orelse" (genLocal env self0) create) :
                                           super_step ++ [ step i | i <- props, fst i `notElem` super_attrs ] ++
                                           [ ret (genLocal env self) ]),
                                        zExport env f ]
  where create                      = valueOf "create" (Z.Local (local env new) (Just (gen env (tCon c))) (act_new env n) :
                                                        optMaskClear env n (genLocal env new) ++
                                                        [ Z.Guard (binary "==" (genLocal env st) nil) (ret (genLocal env new)),
                                                          Z.Do (rt "dregister" .$ [genLocal env new, genLocal env st]) ]) (genLocal env new)
        f                           = methodname n deserializeKW
        pars                        = PosPar self0 (Just $ tCon c) Nothing $ PosPar st (Just tSerialstate) Nothing PosNIL
        st                          = name "state"
        self0                       = name "self0"
        self                        = name "self"
        new                         = name "new"
        super_step                  = [ Z.Discard (deserializeSup env (tcname c) .?$ [zCast env (tCon0 (tcname c) []) (genLocal env self), genLocal env st]) | [c] <- [sup_c] ]
        super_attrs                 = [ i | c <- sup_c, i <- conAttrs env (tcname c) ]
        field i                     = genLocal env self .?. cnameStr i
        object                      = rt "step_deserialize" .$ [genLocal env st]
        step (i,t)
           | Just s <- CG.optionalScalar t
                                    = optSet env s (NoQ n) (genLocal env self) i (optHelper env s "fromBox" .$ [object])
           | t == tFixed8           = set (field i) (toVector env object)
           | B.isUnboxable t        = set (field i) (rt "deserializeRaw" .$ [boxType env t, genLocal env st])
           -- The --db restore fills objects that an earlier pass allocated
           | otherwise              = Z.Do (rt "deserialize" .$ [Z.Addr (field i), genLocal env st])

-- lv = v with the write barrier
store lv v                          = Z.Do (rt "store" .$ [Z.Addr lv, v])

declCon env n q b
  | CG.hasConstructor env n b       = [ cFn (defName env (Derived n suffixNew)) (genPars env pars) (gen env tRes)
                                          (Z.Local (zident tmpV) (Just (gen env tObj)) object :
                                           optMaskClear env n (gen env tmpV) ++
                                           [ set (gen env tmpV .?. "_exception_show") nil | CG.isExceptionClass env tc ] ++
                                           altcall ++
                                           initcall),
                                        zExport env (Derived n suffixNew) ] ++
                                      optionalCon
  | otherwise                       = []
  where TFun _ fx r _ t             = sctype $ fst $ schemaOf env (eVar n)
        tc                          = TC (NoQ n) (map tVar $ qbound q)
        tObj                        = tCon tc
        -- The struct of an .ext.zig is another type than the one that this
        -- module declares for the class
        object
          | struct == zstructRef env1 (NoQ n)
                                    = act_new env1 n
          | otherwise               = ptrCast (rt "new" .$ [struct, tableRef env1 (NoQ n)])
          where struct              = objectStruct env1 n b
        tRes                        = if t == tR then tR else tObj
        pars                        = pPar paramNames r
        args                        = pArg pars
        initMethod f args           = methodtable env n .> cnameStr f .?$ (gen env1 tmpV : genArgs env1 args)
        altcall
          | Just (_,sc,_) <- alt    = let i = arity $ posrow $ sctype sc
                                      in [ Z.Discard (initMethod altInit (pArg (chop i pars))) ]
          | otherwise               = []
          where alt                 = findAttr env tc altInit
        initcall
          | t == tR                 = [ ret (initMethod initKW (retobj args)) ]
          | otherwise               = [ Z.Discard (initMethod initKW args), ret (gen env tmpV) ]
        retobj (PosArg e p)         = PosArg (eCall (tApp (eQVar primCONSTCONT) [tObj]) [eVar tmpV, e]) p
        env1                        = ldefine ((tmpV, NVar tObj) : envOf pars) env
        -- The raw entry that the header declares for an initializer with
        -- optional scalar parameters takes them tagged: box them for the
        -- constructor.
        optionalCon
          | not (inBuiltin env), CG.optionalConstructorRow r,
            Just _ <- CG.optionalInitializerDef b
                                    = [ Z.Fn "export " (symbol env (Derived n suffixNew) ++ "_optional")
                                             [ (local env pn, maybe (storageType env pt) (optType env) (CG.optionalScalar pt)) | (pn,pt) <- pts ] True (gen env tRes)
                                             [ ret (newcon' env (NoQ n) .$ [ if isJust (CG.optionalScalar pt) then zCast env pt (genLocal env pn .> "box" .$ []) else genLocal env pn
                                                                           | (pn,pt) <- pts ]) ] ]
          | otherwise               = []
        pts                         = zip paramNames (CG.rowTypes r)

tmpV                                = CG.tmpV
tSerialstate                        = CG.tSerialstate

-- The struct that the module's own Zig has for class n, or its function n
extStruct env n                     = ext .> topIdent env n

-- The struct that the objects of class n of the module are made with
objectStruct env n b
  | definedInExt env n b            = extStruct env n
  | otherwise                       = zstructRef env (NoQ n)

-- An object of class n of the module, in the kind of the collector that its
-- struct gives
act_new env n                       = rt "new" .$ [zstructRef env (NoQ n), tableRef env (NoQ n)]

-- Class method tables -------------------------------------------------------------------------------

initTables                          :: GenEnv -> Suite -> [Z.Stmt]
initTables env []                   = []
initTables env (Decl _ ds : ss)     = concat [ initOne n q as b | Class _ n q as b _ ddoc <- ds ] ++ initTables env1 ss
  where env1                        = gdefine (envOf ds) env
        initOne n q as b
          | Just spec@(family,_) <- CG.sharedClosureSpec env1 (NoQ n)
                                    = [ Z.Do (rtn (render (CG.sharedHelper family "class_init")) .$
                                          ([ tableAddr env1 (NoQ n), at "constCast" [string (symbol env1 n)] ] ++
                                           shapeArg family spec ++
                                           [ Z.Addr (genTopName env1 (methodname n $ CG.sharedPrimary family)), Z.Addr (genTopName env1 (methodname n deserializeKW)) ])),
                                        -- Its objects have the layout of the family's payload
                                        describe (rtn (render (CG.sharedPayload spec))) ]
          | otherwise               = [ Z.Do (Z.Block Nothing (initClassBase env1 n q as cDefined ++ [described] ++ initClass cDefined env1 n q b)) ]
          where cDefined            = definedInC env n b
                -- C describes the objects of a class whose struct it has
                described
                  | cDefined        = Z.Do (zExtern env1 (nativeDescribeName n) (pointerNN [] void) .$ [])
                  | otherwise       = describe (objectStruct env1 n b)
                describe struct     = Z.Guard (binary "==" descr (num 0)) (set descr (rt "descriptor" .$ [struct]))
                descr               = tableVal env1 (NoQ n) .> "class" .> "descriptor"
        shapeArg CG.SharedAction{} _ = []
        shapeArg _ spec             = [rt "shape" .$ [string (render (CG.sharedPayload spec))]]
initTables env (s : ss)             = initTables env ss

initGlobalChunks                    :: GenEnv -> Suite -> ([Z.Decl], [Z.Stmt])
initGlobalChunks env stmts          = ([ Z.Fn "" (chunkName k) [] False void (concat chunk) | (k,chunk) <- chunks ], [ Z.Do (Z.Id (chunkName k) .$ []) | (k,_) <- chunks ])
  where chunks                      = zip [0 :: Int ..] (chunksOf CG.globalsPerChunk (initGlobals env stmts))
        chunkName k                 = topIdent env initKW ++ "$g" ++ show k

initGlobals                         :: GenEnv -> Suite -> [[Z.Stmt]]
initGlobals env []                  = []
initGlobals env (Decl _ ds:ss)      = initGlobals (gdefine (envOf ds) env) ss
initGlobals env (Signature{}:ss)    = initGlobals env ss
initGlobals env (s:ss)              = (place (sloc s) ++ initGlobal env s) : initGlobals (gdefine (excludeDefined env (envOf s)) env) ss

initGlobal env (Assign _ [PVar _ n (Just t)] e)
  | not (n `HashSet.member` localDefined env)
                                    = [ set (genTopName env n) (witnessRhs env n t e (declRhs env t e)) ]
initGlobal env s                    = [ Z.Do (Z.Block Nothing (genStmt env s ++ [ set (genTopName env n) (genLocal env n) | (n,_) <- excludeDefined env (envOf s) ])) ]

initClassBase env c q as cDefined   = [ set (table .> "class" .> "name") (string (symbol env c)),
                                        set (table .> "class" .> "superclass") (if null as then nil else Z.Addr (tableVal env (tcname $ head as) .> "class")) ] ++
                                      [ inherit c' n | (c',n) <- inheritedAttrs env (NoQ c) ]
  where table                       = tableVal env (NoQ c)
        inherit c' n                = set slot (ptrCast implementation)
          where implementation
                  | cDefined        = zExtern env (methodname c n) (at "typeInfo" [at "TypeOf" [slot]] .> "optional" .> "child")
                  | otherwise       = tableVal env c' .> cnameStr n
                slot                = table .> cnameStr n

-- cDefined: C defines the serialization of the class, which nativeDecls links,
-- and registers it
initClass cDefined env c q []       = [ set (methodtable env c .> cnameStr n) (ptrCast ((if cDefined then id else Z.Addr) (genTopName env (methodname c n)))) | n <- [serializeKW,deserializeKW] ] ++
                                      [ Z.Do (rt "register" .$ [tableRef env (NoQ c)]) | not cDefined ]
initClass cDefined env c q (Decl _ ds : ss)
                                    = [ methodAssign env c q n | Def{dname=n} <- ds ] ++
                                      initClass cDefined env1 c q ss
  where env1                        = gdefine (envOf ds) env
initClass cDefined env c q (Signature{} : ss)
                                    = initClass cDefined env c q ss
initClass cDefined env c q (s : ss)
  | isNotImpl s                     = initClass cDefined env c q ss
  | otherwise                       = genStmt env s ++
                                      [ set (methodtable env c .> cnameStr n) (genLocal env n) | (n,_) <- te ] ++
                                      initClass cDefined env1 c q ss
  where te                          = excludeDefined env (envOf s)
        env1                        = ldefine te env

methodAssign env c q n
  | CG.isClosureName c, n == initKW = set slot nil
  | Just helper <- Map.lookup (c,n) (CG.closureAdaptersX $ envX env)
                                    = set slot (ptrCast (Z.Addr (genTopName env helper)))
  | otherwise                       = set slot (ptrCast (Z.Addr (genTopName env (methodname c n))))
  where slot                        = methodtable env c .> cnameStr n

-- Statements -----------------------------------------------------------------------------------------

-- Suites stop emitting after a statement that provably never falls through:
-- Zig rejects (comptime-known) unreachable code.
genSuite                            :: GenEnv -> Suite -> [Z.Stmt]
genSuite env []                     = []
genSuite env (initIter : loop : ss)
  | Just plan <- CG.countedRangeLoop env initIter loop ss
                                    = place (sloc loop) ++ genLoop env ss plan ++ genSuite env ss
genSuite env (Assign _ [PVar _ n _] e : Return l (Just (Var _ (NoQ n'))) : _)
  | isJust (CG.maybeOut env), n == n' = place l ++ genStmt env (Return l (Just e))
genSuite env (s:ss)
  | fallsThroughS s                 = place (sloc s) ++ genStmt env s ++ genSuite (declare (excludeLocalDefined env (envOf s)) $ CG.genEnvAfter env s) ss
  | otherwise                       = place (sloc s) ++ genStmt env s

-- Zig gives a variable one type, that of its first assignment. In Acton a
-- later assignment, such as another except clause, can give it another.
declare te env                      = declareAs [ (n, storageType env t) | (n,NVar t) <- te ] env

declareAs                           :: [(Name, Z.Expr)] -> GenEnv -> GenEnv
declareAs vs env                    = modX env $ \x -> x{ CG.declaredX = foldl first (CG.declaredX x) vs }
  where first m (n,t)               = Map.insertWith (\_ old -> old) n t m

declaredType env n                  = Map.lookup n (CG.declaredX $ envX env)

-- Whether a Zig type is that of a reference
isRef                               :: Z.Expr -> Bool
isRef (Z.Prefix ('?':'*':_) _)      = True
isRef t                             = t == word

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

genStmt                             :: GenEnv -> Stmt -> [Z.Stmt]
genStmt env (Decl _ ds)             = []
genStmt env s
  | Just (n, it, ml) <- CG.nextMaybeLocal env s
                                    = genNextMaybeLocal env n it ml
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | Just spec <- lookup n (CG.stackIteratorsX $ envX env),
    Just (actual, _, src) <- CG.builtinIteratorSource env t e, actual == spec
                                    = genStackIterator env n t spec src
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | CG.ret env /= tR,
    isNormalizedForIterator n,
    Just r <- CG.rangeIterSource env t e,
    Just args <- CG.rawRangeArgs env r
                                    = genStackRange env n t args
genStmt env (Assign _ [PVar _ n (Just t)] e)
  | not (n `HashSet.member` localDefined env)
                                    = [ Z.Local (local env n) (Just (storageType env t)) (witnessRhs env n t e (declRhs env t e)) ]
genStmt env s                       = [ Z.Local (local env n) (Just (storageType env t)) (Z.Lit "undefined") | (n,NVar t) <- te ] ++ genS env1 s
  where te                          = [ (n,i) | (n,i) <- excludeLocalDefined env (envOf s), not (CG.isListIterator env (eVar n)) ]
        env1                        = declare te $ ldefine te env

-- C allows implicit pointer conversion at initialization; the static C type
-- of the rhs can legitimately differ from the declared type (e.g. optional
-- lowering types slots as B_NoneType).  Force the pointer cast for boxed
-- declarations.
declRhs env t (None _)              = nil
declRhs env t e                     = genValue env t (expAs env t e)

-- The value e where the context gives its type, that of t: a scalar, raw or
-- in a box as e is, or another reference
genValue                            :: GenEnv -> Type -> Expr -> Z.Expr
genValue env t e
  | Just el <- CG.numericListLiteral t e
                                    = rt "packList" .$ [scalar el,gen env e]
  | not (B.isUnboxable t')          = genInto env t e
  | TUnboxed{} <- t                 = gen env e
  | rawExpr env e || t' == tFixed8  = gen env e
  | boxed e                         = intoType env (refTo (boxType env t')) e
  | otherwise                       = gen env e
  where t'                          = boxedRepType t
        boxed (Paren _ x)           = boxed x
        boxed Box{}                 = True
        boxed x                     = boxedExpr env x

genS                                :: GenEnv -> Stmt -> [Z.Stmt]
genS env s | isNotImpl s            = []
genS env (Expr _ Strings{})         = []
genS env (Expr _ e)
  | Var{} <- value e                = []
  | isRAISE e                       = [ Z.Do (genExp' env e) ]
  | isDROP e                        = [ Z.Do (genExp' env e) ]
  where value e                     = case pushUnwrap e of
                                        Call _ (TApp _ (Var _ q) _) (PosArg x PosNil) KwdNil | q == primCAST -> value x
                                        x -> x
genS env (Expr _ e)
  | Just (slot, Just value) <- verifiedAccess env (pushUnwrap e)
                                    = [ set slot value ]
genS env (Expr _ e)                 = [ Z.Discard (genExp' env e) ]
genS env (Assign _ [p] e)
    | PVar _ n _ <- p, Just t' <- declaredType env n, isRef t'
                                    = [ set (gen env p) (intoType env t' (expAs env t e)) ]
    | isUnboxedRep t                = [ set (gen env p) (gen env e) ]
    | otherwise                     = [ set (gen env p) (zAssignRhs env t e) ]
  where t                           = typeOf env p
genS env (AugAssign _ tg op e)      = genAug env tg op e
genS env (MutAssign _ (Dot _ r a) e)
  | Just (s,q) <- optFieldOf env r a = [ optSet env s q (genReceiver env r) a (genOptRaw env s e) ]
genS env (MutAssign _ tg e)
  | Dot _ r _ <- tg,
    CG.needsWriteBarrier env r t e  = if atom r then [ store target rhs ]
                                      else -- v is evaluated first, as in ACTON_STORE_ATTR
                                           [ Z.Do (Z.Block Nothing [ Z.Local "$stored" (Just (at "TypeOf" [target])) rhs, store target (Z.Id "$stored") ]) ]
  | otherwise                       = [ set target rhs ]
  where t                           = targetType env tg
        target                      = genTarget env tg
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

genS env (Pass _)                   = []
genS env (Return _ Nothing)         = genReturn env nil
genS env (Return _ (Just e))
  | Just valT <- CG.maybeOut env    = genMaybeReturn env valT e
  | CG.ret env == tR                = genReturn env (genExp env tR e)
  | otherwise                       = genReturn env (genValue env (CG.ret env) (expAs env (CG.ret env) e))
genS env (Break _)                  = genLoopExit env (Z.Break Nothing Nothing) "broke"
genS env (Continue _)               = genLoopExit env Z.Continue "continued"
genS env (If _ (Branch (Bool _ True) [Pass _] : _) _)
                                    = []
genS env s@(If _ [Branch e body] els)
  | isPUSH (pushUnwrap e)           = zSyncTry env body els
  | [Pass _] <- body, any (not . isPass) els
                                    = [ Z.When [ (zNot (genBool env e), Nothing, genSuite env els) ] [] ]
  where isPass Pass{}               = True
        isPass _                    = False
genS env (If _ bs els)              = [ Z.When [ (genBool env e, Nothing, genSuite env b) | Branch e b <- bs ] (genSuite env els) ]
genS env (While _ c [If _ [Branch entry [Pass _]] [Break _], next, If _ [Branch test consumer] [Break _]] [])
  | isTrue c, isTrue entry,
    Just (n, it, ml) <- CG.nextMaybeLocal env next,
    IsInstance _ (Var _ (NoQ n')) just <- pushUnwrap test, n' == n, unalias env just == qnJust
                                    = [ genIteration env n it ml (CG.genEnvAfter env next) consumer ]
  where isTrue e                    = case pushUnwrap e of
                                        Bool _ True -> True
                                        _           -> False
-- The normalizer moves the condition of a loop into its body
genS env (While l c (If _ [Branch e [Pass _]] [Break _] : b) [])
  | Bool _ True <- pushUnwrap c, not (isPUSH (pushUnwrap e))
                                    = genS env (While l e b [])
genS env (While _ e b [])           = [ Z.While (genBool env e) Nothing Nothing (genSuite (pushMark mLoop env) b) ]
genS env Signature{}                = []
genS env s                          = error ("CodeGenZig.genS: " ++ show s)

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
                                    = ptrCast (witnessPath env nm as)
  | otherwise                       = other

zAssignRhs env t (None _)           = nil
zAssignRhs env t e                  = genValue env t (expAs env t e)

nextOutPar                          = ("$next_out", Z.Prefix "*" word)

nextOut env
  | inLiftedBody env                = Z.Id (zctxV env) .> "$next_out"
  | otherwise                       = Z.Id "$next_out"

-- The method __next__ stores its value through a pointer and returns whether
-- there is one, so what gives the value needs no just object
genMaybeReturn                      :: GenEnv -> Type -> Expr -> [Z.Stmt]
genMaybeReturn env valT e
  | Just it <- CG.nextIterator env e
                                    = Z.When [(rt "next" .$ [gen env it], Just "$next_value", found (Z.Id "$next_value"))] [] : end
  | Just (n,_) <- CG.maybeLocalVar env e
                                    = Z.When [(maybeTag env n, Nothing, found (genMaybePayloadBoxed env n))] [] : end
  | Just v <- justValue env e       = found (ptrCast (gen env v))
  | isNothingValue env e            = end
  | otherwise                       = [ Z.Do (Z.Block Nothing
                                          (Z.Local tmp Nothing (genExp env (tMaybe valT) e) :
                                           Z.When [(rt "isinstance" .$ [Z.Id tmp, tableRef env qnJust], Nothing,
                                                    found (ptrCast (zCast env (tJust valT) (Z.Id tmp) .?. "val")))] [] :
                                           end)) ]
  where found v                     = set (Z.Deref (nextOut env)) v : genReturn env (Z.Lit "true")
        end                         = genReturn env (Z.Lit "false")
        tmp                         = "$next_result" ++ show (blkDepth env)

-- What just(v) holds, and whether an expression is nothing()
justValue env (Call _ f (PosArg v PosNil) KwdNil)
  | isBuiltinCon env qnJust f       = Just v
justValue env (Box _ e)             = justValue env e
justValue env (Paren _ e)           = justValue env e
justValue _ _                       = Nothing

isNothingValue env (Call _ f PosNil KwdNil)
                                    = isBuiltinCon env qnNothing f
isNothingValue env (Box _ e)        = isNothingValue env e
isNothingValue env (Paren _ e)      = isNothingValue env e
isNothingValue _ _                  = False

isBuiltinCon env c (Var _ n)        = unalias env n == c
isBuiltinCon env c (TApp _ f _)     = isBuiltinCon env c f
isBuiltinCon _ _ _                  = False

-- Return: inside a lifted try-body, store the value through the captured ret
-- slot and relay tag 1 to the caller.
genReturn                           :: GenEnv -> Z.Expr -> [Z.Stmt]
genReturn env e
  | inLiftedBody env                = [ set (capRef env retSlot) e, ret (Z.Enum "returned") ]
  | otherwise                       = [ ret e ]

-- Break/continue: legal when a loop encloses us within the current (lifted)
-- context; otherwise relay the verdict out of the lifted body.
genLoopExit                         :: GenEnv -> Z.Expr -> Ident -> [Z.Stmt]
genLoopExit env leave tag
  | loopsHere env == 0, inLiftedBody env
                                    = [ ret (Z.Enum tag) ]
  | otherwise                       = [ Z.Do leave ]

-- A try whose body runs in one continuation. The runtime runs the body, a
-- function of its own, under a setjmp frame in C (rt.attempt), and tells how
-- it ended. The variables that the body uses are the fields of a struct: the
-- values of those that it only reads, the addresses of those that it
-- assigns. A return, break or continue that leaves the body stores its value
-- and tells the caller, which carries it out.
zSyncTry                            :: GenEnv -> Suite -> Suite -> [Z.Stmt]
zSyncTry env body els               = [ Z.Do (Z.Block Nothing [ Z.Local tryT Nothing (Z.Struct "struct" (map field used ++ [ uncurry Z.Field nextOutPar | next ] ++ [lifted])),
                                                                Z.Switch (rt "attempt" .$ [Z.Id tryT, Z.Fields Nothing (map start used ++ [ ("$next_out", nextOut env) | next ])]) ends ]) ]
  where d                           = show (blkDepth env)
        tryT                        = "$Try" ++ d
        exV                         = "$raised" ++ d
        state                       = "$state" ++ d
        next                        = isJust (CG.maybeOut env)
        lifted                      = Z.Fn "pub " "__body__" [(state, word)] True (rt "Exit")
                                        (Z.Local (zctxV envB) (Just (Z.Prefix "*" (at "This" []))) (cast (Z.Id state)) :
                                         genSuite envB body ++
                                         [ ret (Z.Enum "ended") | fallsThrough body ])
        caps                        = nub [ n | n <- free body ++ bound body, n `HashSet.member` localDefined env ]
        written                     = assigned body
        withRet                     = inFn env && any returns body
        envB                        = enterBody ([ if n `elem` written then n else byValue n | n <- caps ] ++ [retSlot | withRet]) env
        value n                     = n `notElem` written && n /= retSlot
        -- The variable of the frame that n is in: this body has an address
        -- itself of what the body around it assigns
        ref n | isCaptured env n, byValue n `notElem` capturedHere env
                                    = Z.Id (zctxV env) .> local env n
              | otherwise           = Z.Addr (variable n)
        variable n | isCaptured env n = capRef env n
                   | otherwise      = genLocal env n
        used                        = caps ++ [ retSlot | withRet ]
        field n                     = Z.Field (local env n) ((if value n then id else Z.Prefix "*") (typeOfVar n))
        typeOfVar n
          | isNothing (CG.maybeLocal env n),
            Just t <- declaredType env n
                                    = t
          | otherwise               = at "TypeOf" [variable n]
        start n                     = (local env n, if value n then variable n else ref n)
        ends                        = [ (Z.Enum "ended", Nothing, Z.Block Nothing []) ] ++
                                      [ (Z.Enum "returned", Nothing, Z.Return (Just (if inLiftedBody env then Z.Enum "returned" else genLocal env retSlot))) | withRet ] ++
                                      [ (Z.Enum "broke", Nothing, leave (Z.Break Nothing Nothing) "broke") | any (escapes isBreak) body ] ++
                                      [ (Z.Enum "continued", Nothing, leave Z.Continue "continued") | any (escapes isContinue) body ] ++
                                      [ (Z.Enum "raised", Just exV, Z.Block Nothing (zSyncElse (pushBlk env) (Z.Id exV) els)) ] ++
                                      [ (Z.Lit "else", Nothing, Z.Lit "unreachable") | not (withRet && any (escapes isBreak) body && any (escapes isContinue) body) ]
        leave jump tag
          | loopsHere env > 0       = jump
          | otherwise               = Z.Return (Just (Z.Enum tag))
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
zSyncElse                           :: GenEnv -> Z.Expr -> Suite -> [Z.Stmt]
zSyncElse env exV (Assign _ [PVar _ x (Just t)] rhs : ss)
  | isPOPcall (pushUnwrap rhs),
    x `HashSet.member` localDefined env
                                    = set (gen env (PVar NoLoc x (Just t))) (cast exV) : genSuite env ss
  | isPOPcall (pushUnwrap rhs)      = Z.Local (local env1 x) (Just (storageType env t)) (cast exV) : genSuite env1 ss
  where isPOPcall (Call _ (Var _ f) _ _) = f == primPOP
        isPOPcall _                 = False
        env1                        = ldefine [(x, NVar t)] env
zSyncElse env exV ss                = error ("CodeGenZig.zSyncElse: unexpected handler shape: " ++ show (take 1 ss))

-- Augmented assignment: expanded to tg = tg <op> e on raw values, where a u1
-- keeps its lowest bit.
genAug                              :: GenEnv -> Expr -> Aug -> Expr -> [Z.Stmt]
genAug env tg op e
  | boxedRepType t == tU1,
    Just v <- genU1RawAugOp env op tg e
                                    = [ set (genTarget env tg) v ]
  | otherwise                       = [ set (genTarget env tg) (genRawAugOp env op (genTarget env tg) t e) ]
  where t                           = targetType env tg

genRawAugOp                         :: GenEnv -> Aug -> Z.Expr -> Type -> Expr -> Z.Expr
genRawAugOp env op tg t e
  | op == PowA                      = zRawPow env t' tg b
  | op == ModA, isIntType           = zCheckedArith env "mod" t' tg b
  | op == ModA                      = at "mod" [tg, b]
  | op == EuDivA, isIntType         = zCheckedArith env "floordiv" t' tg b
  | op == EuDivA                    = at "divFloor" [tg, b]
  | op == DivA                      = binary "/" tg b
  | op == ShiftLA                   = zShift "shl" t' tg b
  | op == ShiftRA                   = zShift "shr" t' tg b
  | otherwise                       = binary (augop op) tg b
  where t'                          = boxedRepType t
        b                           = genRawExpr env e
        isIntType                   = t' `notElem` [tFloat, tFixed8]
        augop PlusA                 = if isIntType then "+%" else "+"
        augop MinusA                = if isIntType then "-%" else "-"
        augop MultA                 = if isIntType then "*%" else "*"
        augop BAndA                 = "&"
        augop BOrA                  = "|"
        augop BXorA                 = "^"
        augop o                     = error ("CodeGenZig.genAug: unexpected op " ++ show o)

zShift                              :: String -> Type -> Z.Expr -> Z.Expr -> Z.Expr
zShift f t a b                      = Z.Id "std" .> "math" .> f .$ [scalar t, a, b]

genU1RawAugOp                       :: GenEnv -> Aug -> Expr -> Expr -> Maybe Z.Expr
genU1RawAugOp env op tg e           = case op of
                                        PlusA   -> norm (binary "+%" a b)
                                        MinusA  -> norm (binary "-%" a b)
                                        MultA   -> norm (binary "*%" a b)
                                        PowA    -> Just (zRawPow env tU1 a b)
                                        ModA    -> norm (zCheckedArith env "mod" tU1 a b)
                                        EuDivA  -> norm (zCheckedArith env "floordiv" tU1 a b)
                                        BOrA    -> norm (binary "|" a b)
                                        BXorA   -> norm (binary "^" a b)
                                        BAndA   -> norm (binary "&" a b)
                                        ShiftLA -> norm (zShift "shl" tU8 a b)
                                        ShiftRA -> norm (zShift "shr" tU8 a b)
                                        _       -> Nothing
  where a                           = genTarget env tg
        b                           = genRawExpr env e
        norm                        = Just . genU1Norm

genU1Norm                           :: Z.Expr -> Z.Expr
genU1Norm e                         = binary "&" e (num 1)

-- Calls ----------------------------------------------------------------------------------------------

-- The arguments of a method by row, the types of its parameters. The
-- environment puts the witness of a quantified method before self, and its
-- definition after it: the parameters then take their types from Zig.
genSlotArgs                         :: GenEnv -> PosRow -> PosArg -> [Z.Expr]
genSlotArgs env row p
  | and (zipWith fits (CG.rowTypes row) (posargs p))
                                    = genCallPosArgs env row p
  | otherwise                       = zipWith arg (CG.rowTypes row) (posargs p)
  where fits TUnboxed{} _           = True
        fits t e
          | t' == word              = not (witness e)
          | otherwise               = maybe True (== t') (refType env e)
          where t'                  = gen env t
        witness (Var _ (NoQ n))     = isWitness n
        witness _                   = False
        arg t@TUnboxed{} e          = genCallArg env t e
        arg _ e                     = zArgW env e

-- The arguments p, as they are
genArgs                             :: GenEnv -> PosArg -> [Z.Expr]
genArgs env p                       = map (gen env) (posargs p)

genCallPosArgs                      :: GenEnv -> PosRow -> PosArg -> [Z.Expr]
genCallPosArgs env (TRow _ _ _ t _ r) (PosArg e p)
                                    = genCallArg env t e : genCallPosArgs env r p
genCallPosArgs env _ p              = genArgs env p

-- The arguments of a function of the runtime, which takes any reference
genPrimArgs                         :: GenEnv -> PosRow -> PosArg -> [Z.Expr]
genPrimArgs env (TRow _ _ _ t _ r) (PosArg e p)
                                    = arg : genPrimArgs env r p
  where arg                         = case t of
                                        TUnboxed{} -> genCallArg env t e
                                        _          -> genLoose env e
genPrimArgs env _ p                 = genArgs env p

genUCallPosArgs                     :: GenEnv -> PosRow -> PosArg -> [Z.Expr]
genUCallPosArgs env (TRow _ _ _ t _ r) (PosArg e p)
                                    = genUCallArg env t e : genUCallPosArgs env r p
genUCallPosArgs env _ p             = genArgs env p

genCallArg                          :: GenEnv -> Type -> Expr -> Z.Expr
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
zArgW                               :: GenEnv -> Expr -> Z.Expr
zArgW env (None _)                  = nil
zArgW env e                         = cast (genLoose env e)

genRawExpr                          :: GenEnv -> Expr -> Z.Expr
genRawExpr env e
  | Just n <- CG.maybeJustValueExpr env e
                                    = genMaybePayloadRaw env (typeOf env e) n
  | rawExpr env e                   = gen env e
  | B.isUnboxable t                 = gen env (B.unbox t e)
  | otherwise                       = gen env e
  where t                           = boxedRepType (typeOf env e)

genRawExprAs                        :: GenEnv -> Type -> Expr -> Z.Expr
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

genCall                             :: GenEnv -> [Type] -> Expr -> PosArg -> Z.Expr
genCall env ts f p
  | Var _ q <- f, q == primFixed8Make,
    Just (a,i) <- CG.floatLoad8 p   = rt "loadFloats" .$ [gen env a, genRawExprAs env tInt i]
  | Just (slot, Nothing) <- verifiedAccess env (Call NoLoc (tApp f ts) p KwdNil)
                                    = slot
genCall env [] (TApp _ e ts) p      = genCall env ts e p
genCall env [_,t@TUnboxed{}] (Var _ n) (PosArg e PosNil)
  | n == primCAST                   = gen env e    -- the raw value stays the same
genCall env [_,t] (Var _ n) (PosArg e@(None _) PosNil)
  | n == primCAST                   = nil
genCall env [_,t] (Var _ n) (PosArg e PosNil)
  | n == primCAST                   = castTo env t e
genCall env ts (Var _ n) (PosArg e PosNil)
  | n == primISNONE0                = zIsNone env True (PosArg e PosNil)
  | n == primISNOTNONE0             = zIsNone env False (PosArg e PosNil)
genCall env [row] (Var _ n) (PosArg s@Strings{} (PosArg tup PosNil))
  | n == primFORMAT                 = rt "format" .$ [zigBytes text, Z.Items (formatArgs env (map (chr . fromIntegral) text) (flatten tup))]
  where text                        = CG.literalTokenBytes (sval s)
        flatten (Tuple _ p KwdNil)  = p
        flatten e                   = foldr PosArg PosNil $ map (DotI l0 e) [0..]
genCall env [t] (Var _ n) PosNil
  | n == primNEWACTOR               = zNewActor env t
genCall env ts (Var _ n) (PosArg e (PosArg ix PosNil))
  | n == primUGetItem, [t] <- ts    = zCast env t item
  | n == primUGetItem               = item
  where item                        = gen env n .$ [zArgW env e, genRawExprAs env tInt ix]
genCall env [TCon _ tc] (Var _ n) p@(PosArg e PosNil)
  | n == primInstallFinalizer       = rt "installFinalizer" .$ [genLoose env e, genClass env e .> cnameStr cleanupKW, Z.Addr (genTopName env (methodname (noq $ tcname tc) attr_finalizer))]
genCall env ts e@(Var _ n@(GName m pn)) p
  | m == mPrim, nstr pn `elem` anytypePrims
                                    = gen env e .$ map (genLoose env) (posargs p)
-- A builtin method that Boxing calls directly takes its witness first.
genCall env ts (Var _ n) (PosArg w p)
  | Just (tc, _) <- CG.generatedMethodClass env n ts,
    Just (TFun _ _ row _ _) <- CG.generatedMethodType env n ts
                                    = declRef env (CG.generatedMethodQName n) .$ (zCast env (tCon tc) (staticWitnessValue env w) : genCallPosArgs env row p)
genCall env ts (Var _ n) p
  | Just _ <- CG.generatedMethodClass env n ts
                                    = declRef env (CG.generatedMethodQName n) .$ genArgs env p
genCall env ts e@(Var _ n) p
  | NClass{} <- info                = genNew env n p
  | n == primUFixedArrayGetFloat, PosArg fa (PosArg i PosNil) <- p
                                    = fixedArray env "getFloat" [asFixedArray env fa, gen env i]
  | NDef{} <- info, isPrim (unalias env n)
                                    = gen env e .$ genPrimArgs env r p
  | NDef{} <- info                  = instCastCall env ts e r p
  where info                        = findQName n env
        TFun _ _ r _ _              = genCallableType env ts e
genCall env ts (Async _ e) p        = genCall env ts e p
genCall env ts e0@(Dot _ e n) p     = genDotCall env ts (snd $ schemaOf env e0) e n p
genCall env ts e p                  = gen env e .$ genArgs env p

-- The builtin worker that a call of f with the arguments p is of, if any. That
-- of str checks for None, which the object of a number never is.
builtinWorker                       :: Expr -> PosArg -> Maybe BuiltinWorker
builtinWorker f p
  | Var _ q <- CG.stripTApp f       = unchecked <$> builtinCallPrimitive q
  | otherwise                       = Nothing
  where unchecked w@BuiltinWorker{bwABI = OptionalShow t}
          | PosArg e PosNil <- p, isNumber e
                                    = w{ bwABI = BoxedValue t }
        unchecked w                 = w
        isNumber (Paren _ e)        = isNumber e
        isNumber (Box t _)          = B.isUnboxable t
        isNumber _                  = False

-- A call of a builtin worker (Acton.BuiltinCalls), with the type that Acton
-- gives the call if typed
genBuiltinCall                      :: Bool -> GenEnv -> Expr -> BuiltinWorker -> PosArg -> Z.Expr
genBuiltinCall _ env call BuiltinWorker{bwABI = OptionalShow _} (PosArg None{} PosNil)
                                    = Z.Deref (rt "None_str")
genBuiltinCall _ env call w@BuiltinWorker{bwABI = OptionalShow ctype} (PosArg e PosNil)
                                    = valueOf (blkLabel env) [ Z.Local v (Just anyRef) (ptrCast (gen env1 e)) ]
                                        (Z.If (binary "!=" (Z.Id v) nil) result (Z.Deref (rt "None_str")))
  where env1                        = pushBlk env
        v                           = "$show_value" ++ show (blkDepth env)
        native                      = btn env (bwCName w) .$ [zCastTo (refTo (btn env ctype)) (Z.Id v)]
        -- str's own formatter returns its input, which can be a subclass.
        result                      = if bwType w == qnStr then rt "str_from_str" .$ [native] else native
genBuiltinCall _ env (Call _ (TApp _ _ [t]) _ _) w (PosArg a (PosArg val PosNil))
  | bwName w == primUListAppend, t `elem` [tInt,tFloat]
                                    = rt "appendListNumber" .$ [scalar t, gen env a, genRawExprAs env t val]
genBuiltinCall typed env0 call w p  = scope $ negateResult $ result $ worker .$ args
  where TFun _ _ r _ _              = sctype (bwSchema w)
        rawKey                      = CG.intDictWorker call w
        worker
          | Just symbol <- rawKey   = rt symbol
          | take 1 (bwCName w) == "$" = rtn (bwCName w)
          | otherwise               = btn env0 (bwCName w)
        slices                      = [ (i,s) | (i,e) <- zip [0 :: Int ..] (posargs p), Just i == CG.builtinSliceArgument w,
                                                Just s <- [temporarySlice env0 e] ]
        -- the call is the value of a block that holds the slice
        env
          | null slices             = env0
          | otherwise               = pushBlk env0
        scope e
          | null slices             = e
          | otherwise               = valueOf (blkLabel env0) (concat [ ds | (_,(ds,_)) <- slices ]) e
        converted                   = [ case lookup i slices of
                                          Just (_,e') -> e'
                                          Nothing
                                            | i == 1, Just _ <- rawKey -> genRawExprAs env tInt e
                                            | i < bwContainerArgs w -> container t e
                                            | otherwise -> arg t e
                                      | (i,t,e) <- zip3 [0 :: Int ..] (CG.rowTypes r) (posargs p) ]
        -- Boxing decides each argument's representation; the schema can
        -- name the boxed type of a raw argument.
        arg t e
          | rawExpr env e           = gen env e
          | otherwise               = genCallArg env t e
        ordered                     = if bwReverse w then reverse converted else converted
        args                        = ordered ++ map extraArg (bwExtraArgs w) ++ classArg
        extraArg "B_None"           = nil
        extraArg s                  = Z.Lit s
        container t e               = case bwABI w of
                                        BoxedValue "B_tuple" -> intoType env (refTo (rt "tuple")) e
                                        BoxedValue ty   -> intoType env (refTo (btn env ty)) e
                                        OptionalShow ty -> intoType env (refTo (btn env ty)) e
                                        _               -> arg t e
        classArg                    = case bwABI w of
                                        ListBuild q -> [Z.Addr (tableVal env q .> "class")]
                                        _           -> []
        negateResult e              = if bwNegate w then Z.Prefix "!" e else e
        result e                    = case bwABI w of
                                        NativeCompare op -> binary op e (num 0)
                                        ListBuild _ | bwMethod w /= reversedKW -> castResult e
                                        ListInplace -> castResult e
                                        _           -> e
        castResult e
          | typed                   = zCast env (boxedRepType $ typeOf env call) e
          | otherwise               = e

-- Boxing can replace a witness constructor with a specialized static object
-- whose name is deliberately absent from the type environment.
staticWitnessValue                  :: GenEnv -> Expr -> Z.Expr
staticWitnessValue env e           = case staticWitnessName e of
                                        (Just obj, path) -> witnessPath env obj path
                                        _                -> gen env e

-- The witness that the fields path of static witness n lead to, the last
-- field first
witnessPath env n path              = foldl (\e (sep,f) -> sep e (cnameStr (noq f))) (staticwitness env n) (zip ((.>) : repeat (.?.)) (reverse path))

-- A new actor of the class of t
zNewActor env t                     = rt "newActor" .$ [zstructRef env c, tableRef env c]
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
resultRef                           :: GenEnv -> Type -> Maybe Z.Expr
resultRef env t
  | isUnboxedRep t || B.isUnboxable (boxedRepType t) && isRaw t || t == tR
                                    = Nothing
  | otherwise                       = Just (gen env t)
  where isRaw TUnboxed{}            = True
        isRaw _                     = False

-- The result of the call of f, when the callee tells its Zig type
callRef env f                       = case unwrap f of
                                        (Var _ x, ts)
                                          | isPrim (unalias env x) -> Nothing
                                          | Just (_, t) <- functionSig env ts x -> resultRef env t
                                        (Dot _ e n, ts)
                                          | valued e, Just (_, t) <- functionCall env ts e n -> Just t
                                          | n /= nextKW, Just tc <- receiver e, not (isPrim (unalias env (tcname tc))),
                                            Just (env1, _, _, t) <- slotSig env tc n -> resultRef env1 t
                                        _ -> Nothing
  where unwrap (TApp _ f ts)        = let (g, ts') = unwrap f in (g, ts' ++ ts)
        unwrap (Paren _ f)          = unwrap f
        unwrap (Async _ f)          = unwrap f
        unwrap f                    = (f, [])
        -- e is no class
        valued e                    = isJust (receiver e)
        receiver (Var _ x)
          | Just NClass{} <- nameInfo env x
                                    = Nothing
        receiver e                  = case boxedRepType (typeOf env e) of
                                        TCon _ tc -> Just tc
                                        TVar _ tv -> Just (findTVBound env tv)
                                        _         -> Nothing

instCastCall env ts e@(Var _ x) row p
  | Just (row', _) <- functionSig env ts x
                                    = gen env e .$ genCallPosArgs env row' p
  | null ts                         = gen env e .$ genCallPosArgs env row p
  | otherwise                       = zCastFn (zFunPtrTypeNN env t) (functionAddr env x) .$ genCallPosArgs env row p
  where t                           = B.matchTypes (typeInstOf env ts e) (typeInstOf env (map (\_ -> tWild) ts) e)

-- Outside its module a function is known by its address
functionAddr env n                  = case unalias env n of
                                        GName m _ | not (isOwn env m) -> declRef env n
                                        _ -> Z.Addr (gen env n)

genNew env n p
  | Just spec <- CG.sharedClosureSpec env n
                                    = rt "closure" .$ [zstructRef env n, tableRef env n, Z.Items (map (zWordArg env) (posargs p))]
  | isPrim (unalias env n)          = newcon' env n .$ genPrimArgs env r p
  | otherwise                       = newcon' env n .$ genUCallPosArgs env r p
  where TFun _ _ r _ _              = sctype $ fst $ schemaOf env (Var NoLoc n)

-- A numeric constructor of a raw number, with checked narrowing. A dynamic
-- atom still goes to the ordinary constructor.
genRawNumericConstructor env dst (PosArg e PosNil)
  | Just (src, e') <- CG.rawNumericSource env e,
    dst == tFloat,
    src == tFloat || src `elem` fixedIntegralTypes
                                    = Just $ genRawNumericCast env src dst e'
genRawNumericConstructor env dst (PosArg e (PosArg (None _) PosNil))
  | Just (src, e') <- CG.rawNumericSource env e,
    dst `elem` fixedIntegralTypes,
    src `elem` fixedIntegralTypes = Just $ genRawNumericCast env src dst e'
genRawNumericConstructor _ _ _      = Nothing

genRawNumericCast                   :: GenEnv -> Type -> Type -> Expr -> Z.Expr
genRawNumericCast env src dst e
  | src == dst                     = raw
  | dst == tFloat                  = asType (scalar tFloat) (at "floatFromInt" [raw])
  | Just (ss, sb) <- CG.fixedIntegralInfo src,
    Just (ds, db) <- CG.fixedIntegralInfo dst
                                   = asType (scalar dst) (at "intCast" [if CG.safeIntegralCast ss sb ds db then raw else checked])
  where raw                        = genRawExprAs env src e
        checked                    = rt "convert" .$ [boxType env dst, asType (scalar src) raw]

genDotCall                          :: GenEnv -> [Type] -> Maybe Deco -> Expr -> Name -> PosArg -> Z.Expr
genDotCall env ts dec e@(Var _ x) n p
  | NClass q _ _ _ _ <- info,
    Just d <- dec,
    not (isPrim (unalias env x)),
    Just (env1, c0, row, _) <- slotSig env (TC x []) n
                                    = tableVal env x .> cnameStr n .?$ args (if d == NoDec then posRow (tCon c0) row else row) p
  | NClass q _ _ _ _ <- info,
    Just _ <- dec                   = zCastFn (classCastTy env ts x q n) (methodtable' env x .> cnameStr n) .$ args (posrow $ CG.classCallableType env ts x q n) p
  where info                        = findQName x env
        -- An __init__ or G_init method may store into its self without
        -- barriers, so an explicit call passes the object through
        -- rt.wbarObject, unless it is the fresh self.
        args (TRow _ _ _ t _ r) (PosArg a p')
          | CG.isInitName n,
            Just NoDec <- dec,
            not (CG.isFreshSelf env a) = rt "wbarObject" .$ [zstructRef env x, genLoose env a] : genSlotArgs env r p'
        args r p'                   = genSlotArgs env r p'
genDotCall env ts dec e n p
  | Just NoDec <- dec               = genEnter env ts e n p
  | Just Static <- dec,
    not (isPrim (unalias env (tcname tc))),
    Just (_, _, row, _) <- slotSig env tc n
                                    = genClass env e .> cnameStr n .?$ genSlotArgs env row p
  | Just Static <- dec              = zSlotCall (dotCastTy env False ts e n) (genClass env e .> cnameStr n) (genArgs env p)
  where tc                          = receiverClass env e

-- Call through a class slot, with or without a cast type.
zSlotCall                           :: Maybe Z.Expr -> Z.Expr -> [Z.Expr] -> Z.Expr
zSlotCall (Just fnty) slot args     = zCastFn fnty slot .$ args
zSlotCall Nothing slot args         = slot .?$ args

genDot                              :: GenEnv -> [Type] -> Expr -> Name -> Z.Expr
genDot env ts e@(Var _ x) n
  | NClass q _ _ _ _ <- findQName x env = zCastVal (classCastTy env ts x q n) $ methodtable' env x .> cnameStr n
genDot env ts e n                   = case dotCastTy env False ts e n of
                                        Just fnty -> zCastVal fnty (genField env e n)
                                        Nothing   -> fieldRead
  where -- A field that a generic class declares with a type parameter holds
        -- a box, whatever type a subclass gives the parameter (B.fieldType)
        fieldRead
          | not (B.isUnboxable stored), not (raw t),
            storageType env stored /= gen env t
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
genClass                            :: GenEnv -> Expr -> Z.Expr
genClass env e
  | seesTable env (tcname tc),
    refType env e == Just (gen env (TCon NoLoc tc))
                                   = gen env e .?. "class"
  | otherwise                      = genClassFor env tc (gen env e)
  where tc                         = receiverClass env e
genClassFor env tc e
  | Just _ <- CG.sharedClosureSpec env (tcname tc)
                                   = e .?. "class"     -- the runtime family's method table
  | otherwise                      = rt "classOf" .$ [zstructRef env (classQName env tc (`Derived` suffixClass)), e]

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

genField                           :: GenEnv -> Expr -> Name -> Z.Expr
genField env e n
  | Just i <- sharedField env e n   = zCast env (typeOf env (Dot NoLoc e n)) (Z.Index (genReceiver env e .?. "refs") (num i))
  | otherwise                       = genReceiver env e .?. cnameStr n

-- Component i of tuple e
component env e i                   = Z.Index (genReceiver env e .?. "components" .$ []) (num i)

-- A slice argument of a builtin worker (CG.builtinSliceArgument): the worker
-- only reads the slice during the call, so the descriptor and its bounds are
-- locals of the block around the call (genBuiltinCall). Gives those
-- declarations and the argument. A bound that can be None is read in its box.
temporarySlice                      :: GenEnv -> Expr -> Maybe ([Z.Stmt], Z.Expr)
temporarySlice env (Call _ f p KwdNil)
  | Var _ q <- CG.stripTApp f, unalias env q == qnSlice,
    [_,_,_] <- posargs p            = Just (concat [ ds | (ds,_) <- bounds ] ++ [ Z.Local slice Nothing (Z.Fields (Just (rt "Slice")) (map snd bounds)) ],
                                            ptrCast (Z.Addr (Z.Id slice)))
  where slice                       = "$slice" ++ show (blkDepth env)
        bounds                      = zipWith bound ["start","stop","step"] (posargs p)
        bound field e
          | CG.missingRangeArg e    = ([], (field, nil))
          | CG.rawIntArg env e      = ([ Z.Local cell (Just (scalar tInt)) (genRawExprAs (pushBlk env) tInt e) ], (field, Z.Addr (Z.Id cell)))
          | otherwise               = ([ Z.Local cell (Just box) (intoType (pushBlk env) box e) ],
                                       (field, Z.If (binary "!=" (Z.Id cell) nil) (Z.Addr (Z.Id cell .?. "val")) nil))
          where cell                = "$slice_" ++ field ++ show (blkDepth env)
                box                 = refTo (btn env "B_int")
temporarySlice _ _                  = Nothing

-- Loop iterators and tagged maybe locals ------------------------------------------------------------

-- A for-loop range: the range lives in the frame, and the iterator local,
-- declared here or hoisted, points at it.
genStackRange env n t args          = Z.Local storage (Just (rt "Range")) (Z.Lit "undefined") :
                                      iteratorInit env n t (ptrCast (Z.Addr (Z.Id storage))) ++
                                      [ Z.Do (Z.Id storage .> "init" .$ genRawRangeArgs env args) ]
  where storage                     = local env (CG.rangeStorageName n)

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

-- A for-loop over a range with a positive constant step, as C lowers the plan
-- of CG.countedRangeLoop: the bounds are evaluated once and no range is made.
-- A count in unsigned arithmetic covers a span over INT64_MAX, and only the
-- values visited are formed. For range(stop) the counter is the value, and its
-- last increment can reach INT64_MAX but never pass it. The payload local
-- holds each value as next on the range would.
genCountedRange env range@(bounds, stride, n, payload, consumerEnv, consumer)
  | stride == 1,
    Just (s,i,body) <- counterOf env range
                                    = let end = madeFrom i "_end"
                                          range' = madeFrom i "_range"
                                          raw = genRawExprAs env tInt
                                          bound stop | fixed body stop = ([], raw stop)
                                                     | otherwise = ([ int64 end (raw stop) ], Z.Id end)
                                          -- The start comes first if it is an expression
                                          (before, start, after, limit) = case bounds of
                                            RangeTo stop -> let (ss,l) = bound stop in (ss, num 0, [], l)
                                            RangeFromTo first stop -> let (ss,l) = bound stop in ([], raw first, ss, l)
                                            -- range(x, None) is range(0, x)
                                            RangeOptional first stop ->
                                              ([ Z.Local range' Nothing (rt "bounds" .$ [raw first, genOptRaw env tInt stop]) ],
                                               Z.Id range' .> "start", [], Z.Id range' .> "end")
                                          bodyEnv = declare (excludeLocalDefined consumerEnv (envOf s)) $ CG.genEnvAfter consumerEnv s
                                      in genCounter (local env i) before start after limit (genSuite (pushMark mLoop bodyEnv) body)
  | otherwise                       = [ Z.Do (Z.Block Nothing (header ++
                                          [ Z.While (binary "<" (Z.Id counter) end) Nothing (Just counter)
                                              (Z.Local (local env payload) (Just (rt "Maybe" .$ [scalar tInt])) (Z.Fields Nothing [("just", Z.Lit "true"), ("val", item)]) :
                                               genSuite (pushMark mLoop consumerEnv) consumer) ])) ]
  where -- A number, or a variable that the loop leaves as it is
        fixed body e                = isJust (CG.rowInt e) || case CG.rowLocal e of
                                        Just v -> v `HashSet.member` localDefined env && v `notElem` assigned body && rawExpr env (CG.rowUnwrap e)
                                        Nothing -> False
        name' s                     = local env (Derived n (globalName s))
        [counter,first,limit,distance,trips,arg,opt]
                                    = map name' ["counter","first","limit","distance","trips","start","stop"]
        step                        = num stride
        uint64 x                    = Z.Local x (Just (scalar tU64))
        bits e                      = asType (scalar tU64) (at "bitCast" [e])
        limitDecl stop              = int64 limit (genRawExprAs env tInt stop)
        (header, end, item)
          | RangeTo stop <- bounds, stride == 1
                                    = case CG.rowInt stop of
                                        Just k | k >= 0, k <= toInteger (maxBound :: Int64)
                                          -> ([ int64 counter (num 0) ], num k, Z.Id counter)
                                        _ -> ([ limitDecl stop, int64 counter (num 0) ], Z.Id limit, Z.Id counter)
          | otherwise               = (arguments ++ tripCount ++ [ uint64 counter (num 0) ], Z.Id trips,
                                       asType (scalar tInt) (at "bitCast" [binary "+%" (bits (Z.Id first)) (binary "*%" (Z.Id counter) step)]))
        arguments                   = case bounds of
                                        RangeTo stop -> [ int64 first (num 0), limitDecl stop ]
                                        RangeFromTo start stop -> [ int64 first (genRawExprAs env tInt start), limitDecl stop ]
                                        -- range(x, None) is range(0, x)
                                        RangeOptional start stop ->
                                          let choose = Z.If (binary "!=" (Z.Id opt .> "present") (num 0))
                                          in [ int64 arg (genRawExprAs env tInt start),
                                               Z.Local opt (Just (optType env tInt)) (genOptRaw env tInt stop),
                                               int64 first (choose (Z.Id arg) (num 0)),
                                               int64 limit (choose (Z.Id opt .> "value") (Z.Id arg)) ]
        tripCount                   = [ uint64 distance (Z.If (binary "<" (Z.Id first) (Z.Id limit)) (binary "-%" (bits (Z.Id limit)) (bits (Z.Id first))) (num 0)),
                                        uint64 trips (binary "+" (binary "/" (Z.Id distance) step) (at "intFromBool" [binary "!=" (binary "%" (Z.Id distance) step) (num 0)])) ]

-- The i64 variable x
int64                               :: Ident -> Z.Expr -> Z.Stmt
int64 x                             = Z.Local x (Just (scalar tInt))

-- Fast loops -----------------------------------------------------------------------------------------

-- A counted loop. One that LoopOpt has a plan for runs in the fast version, if
-- its arrays turn out to be long enough and apart, and else as it is written:
-- then a read outside an array raises IndexError where it should, after the
-- stores in front of it. A plan is for a loop directly in the body of a
-- function, so the loops within it have none.
genLoop                             :: GenEnv -> Suite -> (RangeBounds, Integer, Name, Name, GenEnv, Suite) -> [Z.Stmt]
genLoop env ss loop@(bounds, stride, n, payload, consumerEnv, consumer)
  | RangeTo stop <- bounds, stride == 1, CG.rowInt stop == Just 8,
    Just (arr,start,vec) <- CG.floatStore8 env payload consumerEnv consumer ss
                                    = [ Z.Do (rt "storeFloats" .$ [gen env arr, genRawExprAs env tInt start, genRawExprAs env tFixed8 vec]) ]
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
genFast                             :: [Guard] -> [Z.Stmt] -> [Z.Stmt] -> [Z.Stmt]
genFast guards fast written         = [ Z.Do (Z.Block (Just "loop") (Z.Do (Z.Block (Just "fast") (map genGuard guards ++ fast ++ [ done ])) : written)) ]

-- The way out of a fast version that has run, and out of one that must not
done                                :: Z.Stmt
done                                = Z.Do (Z.Break (Just "loop") Nothing)

slow                                :: Z.Expr
slow                                = Z.Break (Just "fast") Nothing

-- What comes in front of a fast version: a test that rules it out, or a
-- constant for the tests after it
data Guard                          = SlowIf Z.Expr | Const Ident Z.Expr

genGuard                            :: Guard -> Z.Stmt
genGuard (Const x e)                = Z.Local x Nothing e
genGuard (SlowIf e)                 = Z.Guard e (Z.Do slow)

allOf                               :: [Z.Expr] -> Z.Expr
allOf [e]                           = e
allOf es                            = Z.Op "and" es

lengthOf, floatsOf                  :: Z.Expr -> Z.Expr
lengthOf a                          = rt "arrayD_U__len" .$ [a]
floatsOf a                          = rt "floats" .$ [a]

-- Element i of memory a
element                             :: Z.Expr -> Z.Expr -> Z.Expr
element a i                         = Z.Index a (at "intCast" [i])

-- A name that the compiler makes up from that of a variable
madeFrom                            :: Name -> String -> Ident
madeFrom n s                        = "$" ++ zident n ++ s

-- dst[i] = value for every element of dst
genPointwise env plan loop          = genFast (Const "$count" (lengthOf (array dst)) : SlowIf (binary "==" n (num 0)) : [ SlowIf (binary "<" (lengthOf (array a)) n) | a <- inputs ])
                                              [ Z.For ((items dst, True, item dst) : [ (items a, False, item a) | a <- inputs ]) (set (Z.Deref (Z.Id (item dst))) (expr (Loop.value plan))) ]
                                              (genCountedRange env loop)
  where n                           = Z.Id "$count"
        dst                         = Loop.destination plan
        inputs                      = Loop.inputs plan
        array a                     = genQName env (NoQ a)
        items a                     = Z.Slice (floatsOf (array a)) (num 0) (at "intCast" [n])
        item a                      = madeFrom a "_item"
        expr (Loop.Load a)
          | a == dst                = Z.Deref (Z.Id (item a))
          | otherwise               = Z.Id (item a)
        expr (Loop.Coefficient a)   = genRawExprAs env tFloat (eVar a)
        expr (Loop.Arithmetic op a b) = binary (binPretty op) (expr a) (expr b)

-- acc += a[i] * x[i] for every element of a, in order
genDotProduct env acc p loop        = genFast [SlowIf (binary "<" n (num 8)), SlowIf (binary "<" (lengthOf x) n)] fast (genCountedRange env loop)
  where a                           = genQName env (NoQ (Loop.dotLeft p))
        x                           = genQName env (NoQ (Loop.dotRight p))
        n                           = lengthOf a
        sum                         = genQName env (NoQ acc)
        fast                        = [ set sum (rt "orderedDot" .$ [zbool (Loop.dotFused p), at "intCast" [n], floatsOf a, floatsOf x, sum]) ]

zbool b                             = Z.Lit (if b then "true" else "false")

-- A loop nest. After the tests of its plan every index is inside its array, so
-- it runs on the memory of the arrays, and in a faster order if the plan has
-- one and its own requirements hold.
genNest                             :: GenEnv -> Loop.Nest -> Loop.Limits -> [Loop.MatrixAccess] -> (RangeBounds, Integer, Name, Name, GenEnv, Suite) -> [Z.Stmt]
genNest env nest1@(Loop.Nest _ _ checks _) proof matrices loop@(bounds, stride, n, payload, consumerEnv, consumer)
                                    = genFast guards fast (genCountedRange env loop)
  where stops                       = Loop.scheduleBounds proof
        strict                      = Loop.strictColumn proof
        widths                      = Loop.differenceBounds proof
        limits                      = Map.mapWithKey limit stops
        limit i stop
          | Just i == strict        = less (extent stop)
          | otherwise               = extent stop
        extent e
          | Just a <- Loop.arrayLength e = lengthOf (array a)
          | otherwise               = genRawExprAs env tInt e
        less e                      = binary "-" e (num 1)

        -- The array of a matrix has no name in the program
        owner a                     = Data.List.find (\(Loop.MatrixAccess _ slot _ _) -> slot == a) matrices
        array a
          | Just (Loop.MatrixAccess m _ _ _) <- owner a = matrix m .?. "_data"
          | otherwise               = genQName env (NoQ a)
        matrix m                    = castTo env (tCon (TC qnMatrix [tFloat])) (eVar m)
        floats a                    = madeFrom (maybe a (\(Loop.MatrixAccess m _ _ _) -> m) (owner a)) "_floats"
        memory a                    = Z.Id (floats a)
        arrays                      = Data.List.nub [ a | Loop.Fits _ a _ <- checks ]
        verified                    = Map.fromList [ (a, element (memory a)) | a <- arrays ]
        onMemory vs e               = modX (ldefine [ (slot, NVar (tArray tFloat)) | Loop.MatrixAccess _ slot _ _ <- matrices ] e) $ \x -> x{ CG.verifiedArraysX = vs }

        guards                      = positive ++ concatMap dense matrices ++ indexes ++
                                      [ Const (floats a) (floatsOf (array a)) | a <- arrays ] ++
                                      (if null matrices then [] else map (SlowIf . holds False) required)
        -- Empty dimensions take the loop as it is written: an empty reduction
        -- can still store its first value
        positive
          | Just col <- strict      = [ SlowIf (binary "<=" (extent (stops Map.! col)) (num 1)) ]
          | otherwise               = [ SlowIf (binary "<=" (extent e) (num 0)) | e <- extents ]
        extents                     = Data.List.nubBy (\a b -> CG.rowUnwrap a == CG.rowUnwrap b) (Map.elems stops)
        dense (Loop.MatrixAccess m _ i j)
                                    = [ SlowIf (Z.Prefix "!" (rt "isDense" .$ [matrix m, tableRef env qnMatrix, limits Map.! i, limits Map.! j])) ]
        indexes                     = reverse (snd (snd (runState (foldM check Map.empty checks) (0 :: Int, []))))
        -- Each test once
        require t                   = modify (\(i,gs) -> (i, if t `elem` [ t' | SlowIf t' <- gs ] then gs else SlowIf t : gs))
        check saved c               = case c of
                                        Loop.Representable b -> bound saved b >> return saved
                                        Loop.Remember v b -> do d <- bound saved b
                                                                return (Map.insert v d saved)
                                        Loop.Fits _ a (Loop.Counter i)
                                          | Loop.arrayLength (stops Map.! i) == Just a -> return saved
                                        Loop.Fits _ a b -> do top <- bound saved b
                                                              require (binary ">=" top (lengthOf (array a)))
                                                              return saved
        bound                       :: Map.Map Name Z.Expr -> Loop.Bound -> State (Int,[Guard]) Z.Expr
        bound saved b               = case b of
                                        Loop.Fixed e
                                          | Just k <- CG.rowInt e -> return (num k)
                                          | isNothing strict, any ((== CG.rowUnwrap e) . CG.rowUnwrap) extents -> return (genRawExprAs env tInt e)
                                          | otherwise -> do let v = genRawExprAs env tInt e
                                                            require (binary "<" v (num 0))
                                                            return v
                                        Loop.Counter i -> return (less (limits Map.! i))
                                        Loop.Count i -> return (limits Map.! i)
                                        Loop.Difference i k -> return (less (extent (widths Map.! (i,k))))
                                        -- With positive clip sizes, both ends lie in [0, i+1]
                                        Loop.LowerClip i _ -> return (limits Map.! i)
                                        Loop.UpperClip i _ -> return (limits Map.! i)
                                        Loop.Saved v -> return (saved Map.! v)
                                        Loop.Sum x y -> checked saved "add" x y
                                        Loop.Scale x y -> checked saved "mul" x y
        checked saved op x y        = do a <- bound saved x
                                         b <- bound saved y
                                         (i,gs) <- get
                                         let v = "$bound" ++ show i
                                         put (i+1, Const v (binary "catch" (Z.Id "std" .> "math" .> op .$ [scalar tInt, a, b]) slow) : gs)
                                         return (Z.Id v)

        choice                      = Loop.scheduleFor stops nest1
        required                    = case choice of
                                        Just (Loop.Interchange requirements _ _) -> requirements
                                        Nothing -> []
        -- Requirement r, or that it does not hold
        holds yes r                 = case r of
                                        Loop.Separate a b -> compare "!=" "==" (memory a) (memory b)
                                        Loop.UnitStride e -> compare "==" "!=" (genRawExprAs env tInt e) (num 1)
                                        Loop.AtLeast i k -> compare ">=" "<" (limits Map.! i) (num k)
                                        Loop.FullSpan i k j -> compare "==" "!=" (binary "-" (limits Map.! i) (limits Map.! k)) (less (limits Map.! j))
          where compare o o'        = binary (if yes then o else o')
        -- For matrices the requirements are among the tests in front
        whenAll requirements body
          | null matrices           = [ Z.When [(allOf (map (holds True) requirements), Nothing, body)] [] ]
          | otherwise               = body
        inOrder                     = genCountedRange env (bounds, stride, n, payload, onMemory verified consumerEnv, consumer)
        fast                        = case choice of
                                        Nothing
                                          | Just schedule <- Loop.fillSchedule nest1
                                                    -> genSchedule (onMemory verified env) limits schedule
                                          | Just (Loop.RowPlan i k y p, requirements) <- Loop.rowPlan nest1 proof
                                                    -> whenAll requirements [ Z.Do (rt "orderedRows" .$
                                                          [ zbool (Loop.dotFused p), at "intCast" [limits Map.! i], at "intCast" [limits Map.! k],
                                                            memory (Loop.dotLeft p), memory (Loop.dotRight p), memory y ]), done ] ++ inOrder
                                          | otherwise -> inOrder
                                        Just plan@(Loop.Interchange requirements copy schedule)
                                                    -> whenAll requirements (reordered plan copy schedule) ++ (if null matrices then inOrder else [])
        reordered plan copy schedule
          | Just r <- Kernel.reduction localName ('$':) nest1 proof plan
                                    = genReduction r
          | Just (Loop.Transpose a j k _) <- copy
                                    = let columns = madeFrom a "_columns"
                                          column _ = element (Z.Id columns) (binary "+" (binary "*" (genLocal env k) (limits Map.! j)) (genLocal env j))
                                      in [ Z.When [(rt "transposed" .$ [memory a, limits Map.! j, limits Map.! k], Just columns,
                                                    genSchedule (onMemory (Map.insert a column verified) env) limits schedule ++ [ done ])] [] ]
          | otherwise               = genSchedule (onMemory verified env) limits schedule ++ [ done | null matrices ]
        localName a                 = local env (maybe a (\(Loop.MatrixAccess m _ _ _) -> m) (owner a))

        -- The struct holds what a step of a sum reads, and rt has the loops
        genReduction r              = Z.Local "$Sums" Nothing (Z.Struct "struct" ([ Z.Field f (argType a) | (f,a) <- Kernel.fields r ] ++
                                                                                  [ Z.Fn "pub " "step" parameters False (scalar tFloat) (Kernel.step r) ])) : reduce
          where parameters          = [ (localName selfParam, at "This" []) ] ++
                                      [ (localName i, scalar tInt) | i <- [Kernel.rows r, Kernel.depth r, Kernel.columns r] ] ++
                                      [ ("$sum", scalar tFloat) ] ++
                                      [ (madeFrom' a "_item", scalar tFloat) | Just a <- [Kernel.panel r] ]
                madeFrom' a s       = '$' : localName a ++ s
                value               = Z.Fields (Just (Z.Id "$Sums")) [ (f, argument a) | (f,a) <- Kernel.fields r ]
                extents'            = map (limits Map.!) [Kernel.rows r, Kernel.depth r, Kernel.columns r]
                arguments           = [scalar tFloat, num (Kernel.seed r)] ++ extents' ++ [memory (Kernel.output r), value]
                reduce
                  | Just a <- Kernel.panel r
                                    = [ Z.Guard (rt "reducePanels" .$ (arguments ++ [memory a])) done ]
                  | otherwise       = product ++ [ Z.Do (rt "reduceRows" .$ arguments) ] ++ [ done | null matrices ]
                product             = [ Z.Guard (allOf ([ binary "==" (genRawExprAs env tInt e) (maybe (num 1) (limits Map.!) i) | (e,i) <- strides ] ++
                                                              [ rt "tryProduct" .$ (extents' ++ [memory a, memory b, memory (Kernel.output r)]) ])) done
                                      | Just (a,b,strides) <- [Kernel.factors r] ]
        argType Kernel.Buffer{}     = Z.Prefix "[*]const " (scalar tFloat)
        argType _                   = scalar tInt
        argument (Kernel.Limit i)   = limits Map.! i
        argument (Kernel.Invariant e) = genRawExprAs env tInt e
        argument (Kernel.Buffer a)  = memory a

-- A function that passes over the rows of a matrix, or the records of a flat
-- array, time after time (CG.versionedRows): one test in front of its loops
-- shows that every index in them is inside the array.
genVersionedRows env (CG.VersionedRows kind arr len opt stride width) (lengthStmt : body)
                                    = genSuite env [lengthStmt] ++
                                      genFast guards (genSuite rowEnv loops) (genSuite env1 loops) ++
                                      genSuite env1 end
  where (loops, end)                = splitAt 2 body
        env1                        = declare (excludeLocalDefined env (envOf lengthStmt)) $ CG.genEnvAfter env lengthStmt
        array                       = genLocal env arr
        memory                      = madeFrom arr "_floats"
        rowEnv                      = modX env1 $ \x -> x{ CG.verifiedArraysX = Map.singleton arr (element (Z.Id memory)) }
        count                       = genRawExprAs env1 tInt (eVar len)
        count'                      = madeFrom len "_value"
        guards
          | kind == CG.FlatRows     = [ SlowIf (binary "<=" count (num 0)), SlowIf (binary "!=" (at "rem" [count, num stride]) (num 0)), Const memory (floatsOf array) ]
          | opt                     = [ Const count' (genOptRaw env1 tInt (eVar len)), SlowIf (binary "==" (Z.Id count' .> "present") (num 0)) ] ++ matrix (Z.Id count' .> "value")
          | otherwise               = matrix count
        matrix rows                 = [ Const memory (binary "orelse" (rt "denseRows" .$ [array, tableRef env qnMatrix, rows, num width]) slow),
                                        Const (rowWidth arr) (array .?. "_columns") ]

-- The number of elements from one row of a matrix to the next
rowWidth m                          = madeFrom m "_width"

-- The loops of a plan, whose bounds the tests in front of them have checked
genSchedule                         :: GenEnv -> Map.Map Name Z.Expr -> Loop.Schedule -> [Z.Stmt]
genSchedule env limits (Loop.Then a b) = genSchedule env limits a ++ genSchedule env limits b
genSchedule env limits (Loop.Run ss) = genSuite env ss
genSchedule env limits (Loop.Counted i body)
                                    = genCounter (local env i) [] (num 0) [] (limits Map.! i) (steps (ldefine [(i, NVar (TUnboxed NoLoc tInt))] env) body)
  where steps _ []                  = []
        steps e (Loop.Run ss : rest) = genSuite e ss ++ steps (foldl after e ss) rest
        steps e (loop : rest)       = genSchedule e limits loop ++ steps e rest
        after e s                   = declare (excludeLocalDefined e (envOf s)) $ CG.genEnvAfter e s

-- The loop that runs body with i from start up to end, and what comes before
-- and after the declaration of i
genCounter                          :: Ident -> [Z.Stmt] -> Z.Expr -> [Z.Stmt] -> Z.Expr -> [Z.Stmt] -> [Z.Stmt]
genCounter i before start after end body
                                    = [ Z.Do (Z.Block Nothing (before ++ [ int64 i start ] ++ after ++ [ Z.While (binary "<" (Z.Id i) end) Nothing (Just i) body ])) ]

-- The element of an array or matrix that a call of its operations reads or
-- stores, where the fast version of a loop has checked the index, and the
-- value to store
verifiedAccess                      :: GenEnv -> Expr -> Maybe (Z.Expr, Maybe Z.Expr)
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
        cell n j                    = binary "+" (binary "*" index (Z.Id (rowWidth n))) (genRawExprAs env tInt j)
        value v                     = Just (genRawExprAs env tFloat v)
verifiedAccess _ _                  = Nothing

-- A for-loop over a list has a rt.ListIterator, which only the loop sees.
-- For one over another builtin collection, the iterator object lives in the
-- frame. It is declared with the iterator, as a range is, and not at the top
-- of the function, since the body of a try becomes a function of its own
-- (zSyncTry) that cannot reach the enclosing frame's locals.
genStackIterator                    :: GenEnv -> Name -> Type -> CG.StackIteratorSpec -> Expr -> [Z.Stmt]
genStackIterator env n t spec@(ctype,init) src
  | spec == CG.listIteratorSpec     = [ Z.Local (local env n) (Just (rt "ListIterator")) (Z.Enum "init" .$ [genLoose env src]) ]
  | otherwise                       = Z.Local storage (Just (rtn ctype)) (Z.Lit "undefined") :
                                      iteratorInit env n t (ptrCast (rtn init .$ [Z.Addr (Z.Id storage), genLoose env src]))
  where storage                     = local env (CG.stackIteratorStorage n)

-- The iterator local of a for-loop, declared here or hoisted
iteratorInit                        :: GenEnv -> Name -> Type -> Z.Expr -> [Z.Stmt]
iteratorInit env n t value
  | n `HashSet.member` localDefined env
                                    = [ set (genQName env (NoQ n)) value ]
  | otherwise                       = [ Z.Local (local env n) (Just (storageType env t)) value ]

genRawRangeArgs                     :: GenEnv -> CG.RawRangeArgs -> [Z.Expr]
genRawRangeArgs env (CG.RawRangeArgs start stop step)
                                    = [ maybe (num 0) (genRawExprAs env tInt) start, genRawExprAs env tInt stop, maybe (num 1) (genRawExprAs env tInt) step ]

-- A loop over the values of iterator it, which next captures under the name
-- of the tagged local n
genIteration                        :: GenEnv -> Name -> Expr -> CG.LocalRep -> GenEnv -> Suite -> Z.Stmt
genIteration env n it ml env1 consumer
                                    = Z.While (genNext env it ml) (Just (local env n)) Nothing (genSuite (pushMark (payloadMark n) $ pushMark mLoop env1) consumer)

payloadMark n                       = Derived n (name "$payload")

-- next on an iterator: a value or null, and no just object. A range or a
-- numeric array gives its raw element, any other iterator its boxed one.
genNext                             :: GenEnv -> Expr -> CG.LocalRep -> Z.Expr
genNext env it (CG.MaybeLocal _ rep)
                                    = case rep of
                                        CG.PayloadRaw t
                                          | CG.isListIterator env it
                                            -> gen env it .> "nextNumber" .$ [scalar t]
                                          | CG.dictKeyLoop env it
                                            -> rt "dictIntNext" .$ [gen env it]
                                          | boxedRepType t == tInt,
                                            Just r <- CG.rangeNextSource env it
                                            -> zCastTo (refTo (rt "Range")) (gen env r) .?. "next" .$ []
                                          | otherwise
                                            -> rt "nextRaw" .$ [scalar (boxedRepType t), gen env it]
                                        CG.PayloadWord
                                          | CG.isListIterator env it
                                            -> gen env it .> "next" .$ []
                                          | otherwise
                                            -> rt "next" .$ [gen env it]

genNextMaybeLocal env n it ml       = [ Z.Local (local env n) (Just (maybeLocalType ml)) (Z.Enum "from" .$ [genNext env it ml]) ]

maybeLocalType                      :: CG.LocalRep -> Z.Expr
maybeLocalType (CG.MaybeLocal _ rep) = rt "Maybe" .$ [ case rep of
                                                         CG.PayloadWord -> word
                                                         CG.PayloadRaw t
                                                           | boxedRepType t == tInt -> scalar tInt
                                                           | otherwise -> scalar tFloat ]

-- The value that a loop captured, or the parts of a tagged local
maybeTag env n
  | payloadMark n `elem` marks env  = Z.Lit "true"
  | otherwise                       = genQName env (NoQ n) .> "just"

maybePayload env n
  | payloadMark n `elem` marks env  = genQName env (NoQ n)
  | otherwise                       = genQName env (NoQ n) .> "val"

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
                                    = Z.If (maybeTag env n) (zCast env (tMaybe t) (newcon' env qnJust .$ [ptrCast (genMaybePayloadBoxed env n)]))
                                                            (zCast env (tMaybe t) (newcon' env qnNothing .$ []))

-- isinstance of a tagged local: its tag
genMaybeInstance env e c
  | Just (n, _) <- CG.maybeLocalVar env e,
    unalias env c == qnJust         = Just (maybeTag env n)
  | Just (n, _) <- CG.maybeLocalVar env e,
    unalias env c == qnNothing      = Just (Z.Prefix "!" (maybeTag env n))
genMaybeInstance _ _ _              = Nothing

-- isinstance of a scalar, or of an optional scalar, without boxing it. The
-- scalar classes are final.
genScalarInstance                   :: GenEnv -> Expr -> QName -> Maybe Z.Expr
genScalarInstance env (Paren _ e) c = genScalarInstance env e c
genScalarInstance env (Call _ f (PosArg e PosNil) KwdNil) c
  | Var _ q <- CG.stripTApp f, q == primCAST
                                    = genScalarInstance env e c
genScalarInstance env e c
  | Just s <- CG.optionalScalar t   = Just $ answer s (genOptRaw env1 s e) (\v -> binary "!=" (v .> "present") (num 0))
  | t `elem` B.scalarTypes          = Just $ answer t (genRawExprAs env1 t e) (\v -> discard v (Z.Lit "true"))
  | otherwise                       = Nothing
  where t                           = boxedRepType (typeOf env e)
        q                           = unalias env c
        answer s v yes
          | sc == q || hasAncestor' env sc q
                                    = yes v
          | otherwise               = discard v (Z.Lit "false")
          where sc                  = tcname (tcon s)
        env1                        = pushBlk env
        -- Zig refuses a discard of a local variable
        discard v r
          | variable e              = r
          | otherwise               = valueOf (blkLabel env) [ Z.Discard v ] r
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

-- Field i of recv, an object of class q that has the optional scalar s
-- there: its tagged value, and that as a box
optGet, optBox                      :: GenEnv -> Type -> QName -> Z.Expr -> Name -> Z.Expr
optGet env s q recv i
  | Just (bit, field) <- optPlace env q recv i
                                    = optType env s .> "of" .$ [bit, field]
  | otherwise                       = rt "getOptional" .$ (optWhere env s q i ++ [recv])
optBox env s q recv i               = optGet env s q recv i .> "box" .$ []

-- Store the tagged value v there
optSet                              :: GenEnv -> Type -> QName -> Z.Expr -> Name -> Z.Expr -> Z.Stmt
optSet env s q recv i v
  | Just (bit, field) <- optPlace env q recv i
                                    = Z.Set [field, bit] (v .> "parts" .$ [])
  | otherwise                       = Z.Do (rt "setOptional" .$ (optWhere env s q i ++ [v, recv]))

-- Its presence bit and its value, where the instance struct shows them, and
-- else what the runtime finds them by: the mask word of the declaring class,
-- if the struct has it
optPlace env q recv i
  | Just (o,p) <- CG.optionalFieldPosition env q i, packsOptionals env o, seesTable env q
                                    = Just (recv .?. optMask env o p .> cnameStr i, recv .?. cnameStr i)
  | otherwise                       = Nothing
optWhere env s q i                  = [boxType env s, string (cnameStr i), string mask, num bit]
  where (mask,bit)                  = case CG.optionalFieldPosition env q i of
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
fixedArray                          :: GenEnv -> Ident -> [Z.Expr] -> Z.Expr
fixedArray env f args               = (if isOwn env m then ext else namespace m .> "ext") .> topName m n .> f .$ args
  where TCon _ tc                   = tFixed8
        GName m n                   = unalias env (tcname tc)

-- Expression e as the pointer that they take
asFixedArray env e                  = ptrCast (asType (gen env tFixed8) (genInto env tFixed8 e))

fromVector env e                    = asType (gen env tFixed8) (ptrCast (fixedArray env "fromVector" [e]))
toVector env e                      = fixedArray env "toVector" [cast e]

-- The native type of scalar t, whose objects are its boxes
boxType env t                       = case boxedRepType t of
                                        t' | t' `elem` B.pointerTypes -> declRef env (tcname (tcon tCptr))
                                           | otherwise                -> declRef env (tcname (tcon t'))

optType env s                       = rt "Optional" .$ [boxType env s]

optHelper env s f                   = optType env s .> f

-- The tagged value of e, an optional of scalar s
genOptRaw                           :: GenEnv -> Type -> Expr -> Z.Expr
genOptRaw env s (None _)            = optHelper env s "none"
genOptRaw env s (Paren _ e)         = genOptRaw env s e
genOptRaw env s (Call _ f (PosArg e PosNil) KwdNil)
  | Var _ q <- CG.stripTApp f, q == primCAST
                                    = genOptRaw env s e
genOptRaw env s (Dot _ r a)
  | Just (s',q) <- optFieldOf env r a, s' == s
                                    = optGet env s q (genReceiver env r) a
genOptRaw env s e
  | boxedRepType (typeOf env e) == s = optHelper env s "some" .$ [genRawExprAs env s e]
  | otherwise                       = optHelper env s "fromBox" .$ [gen env e]

-- Clear the mask words of a fresh object of class n
optMaskClear                        :: GenEnv -> Name -> Z.Expr -> [Z.Stmt]
optMaskClear env n recv             = [ Z.Do (rt "clearOptionals" .$ [string (optMask env o p), recv])
                                      | (i,t) <- CG.declaredProps env n, isJust (CG.optionalScalar t),
                                        Just (o,p) <- [CG.optionalFieldPosition env (NoQ n) i], p `mod` 64 == 0 ]

-- The mask word of class c that holds the presence bit of position p
optMask env c p                     = "optional_" ++ cqnameStr env (classQName env (TC c []) id) ++ "_" ++ show (p `div` 64)

genTarget                           :: GenEnv -> Expr -> Z.Expr
genTarget env (Dot _ e n)           = genField env e n
genTarget env (DotI _ e i)          = component env e i
genTarget env e                     = gen env e

genEnter                            :: GenEnv -> [Type] -> Expr -> Name -> PosArg -> Z.Expr
genEnter env ts e n p
  | Just (f,result) <- functionCall env ts e n, not (any (rawExpr env) (posargs p))
                                    = rt f .$ ([ result | n == attr_eval_ ] ++ [genReceiver env e, Z.Items (map (zWordArg env) (posargs p))])
genEnter env ts e n p
  | costly e                        = valueOf (blkLabel env) [ Z.Local (zident tv) (Just (gen env1 t)) (genInto env1 t e) ] (genEnter env2 ts (eVar tv) n p)
  where costly Var{}                = False
        costly (Dot _ e n)          = costly e
        costly (DotI _ e i)         = costly e
        costly e                    = True
        t                           = typeOf env e
        tv                          = tmpN env
        env1                        = pushBlk env
        env2                        = ldefine [(tv,NVar t)] env1
genEnter env ts e n PosNil
  | n == nextKW                     = genNextCallAsMaybe env e n
genEnter env ts e n p
  | not (isPrim (unalias env (tcname tc))),
    Just (env1, c0, row, _) <- slotSig env tc n
                                    = genClass env e .> cnameStr n .?$ (intoType env (gen env1 (tCon c0)) e : genSlotArgs env row p)
  where tc                          = receiverClass env e
genEnter env ts e n p               = zSlotCall (dotCastTy env True ts e n) (genClass env e .> cnameStr n) (gen env e : genCallPosArgs env r p)
  where TFun _ _ r _ _              = dotCallRType env ts e n

-- For method n of a function value e: the function of the runtime that calls
-- it, whose arguments are all references, and the type of its result
functionCall                        :: GenEnv -> [Type] -> Expr -> Name -> Maybe (Ident, Z.Expr)
functionCall env ts e n
  | isPrim (unalias env (tcname (receiverClass env e))), Just f <- lookup n functions
                                    = Just (f, gen env (exposeMsg fx t))
  | otherwise                       = Nothing
  where functions                   = [ (attr_asyn_,"callAction"), (attr_call_,"callProc"), (attr_eval_,"callFunction") ]
        TFun _ fx _ _ t             = dotCallRType env ts e n

genNextCallAsMaybe env e n          = valueOf (blkLabel env)
                                        [ Z.Local value (Just word) nil,
                                          Z.Local iterator Nothing (genReceiver env e) ]
                                        (Z.If (genClassFor env (receiverClass env e) (Z.Id iterator) .> "__next__" .?$ [Z.Id iterator, Z.Addr (Z.Id value)])
                                              (asType (gen env (tMaybe tValue)) (ptrCast (newcon' env qnJust .$ [Z.Id value])))
                                              (asType (gen env (tMaybe tValue)) (ptrCast (newcon' env qnNothing .$ []))))
  where value                       = "$next_value" ++ show (blkDepth env)
        iterator                    = "$next_iterator" ++ show (blkDepth env)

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

-- The function pointer type to cast a slot to (Nothing == no cast needed)
dotCastTy                           :: GenEnv -> Bool -> [Type] -> Expr -> Name -> Maybe Z.Expr
dotCastTy env ent ts (Var _ x) n
  | GName m _ <- x, m == mPrim      = Nothing
dotCastTy env ent ts e n
  | gen_t == zFunPtrTypeNN env t1,
    not (CG.needsPrimCallableCast t0 n) = Nothing
  | otherwise                       = Just gen_t
  where t0                          = typeOf env e
        (argsubst, c0, rtc)         = case t0 of
                                         TCon _ tc -> let (s,c) = splitTC env tc in (s, c, tc)
                                         TVar _ tv -> let tc = findTVBound env tv
                                                          (s,c) = splitTC env tc
                                                      in (s, c, tc)
                                         TTuple{}  -> ([], cValue, cValue)
        (sc, dec)                   = findAttr' env c0 n
        t1                          = exposeMsg' (sctype sc)
        gen_t                       = zFunPtrTypeNN env $ vsubst (qbound (scbind sc) `zip` ts) $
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
  | otherwise                       = boxType env t .> "box" .$ [e]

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
        | i <= 9223372036854775807  = rt "bigint" .$ [Z.Lit str]
        | i <= 18446744073709551615 = genBoxed env tU64 (Z.Lit str)
        | otherwise                 = big
        where big                   = rt "bigintText" .$ [string str]
    gen env (Float _ _ str)         = genBoxed env tFloat (Z.Lit (zigFloatLit str))
    gen env (Bool _ b)              = genBoxed env tBool (zbool b)
    gen env (None _)                = nil
    gen env e@Strings{}
      | nchars == length bs         = rt "str" .$ [zigBytes bs]
      | otherwise                   = rt "strn" .$ [zigBytes bs, num nchars]
      where bs                      = CG.literalTokenBytes (sval e)
            nchars                  = fromMaybe (error "CodeGenZig: string literal is not valid UTF-8") (utf8Chars bs)
    gen env e@BStrings{}            = rt "bytes" .$ [zigBytes (CG.literalTokenBytes (sval e))]
    -- The bytes value borrows the array of the module's data C file, which
    -- the module declares (zEmbedDecls).
    gen env (Embed _ p (Just (size,_)))
      | size == 0                   = rt "embedded" .$ [string ""]
      | Just m <- thismod env       = rt "embedded" .$ [Z.Id (embedIdent env m p)]
    gen env (Call l  (TApp _ e@(Var _ mk) _) p@(PosArg w (PosArg (Set _ es) PosNil)) KwdNil)
      | mk == primMkSet             = rt "newSet" .$ [gen env w, zWords env [ e | Elem e <- es ]]
    gen env (Call l  (TApp _ e@(Var _ mk) _) p@(PosArg w (PosArg (Dict _ es) PosNil)) KwdNil)
      | mk == primMkDict            = rt "newDict" .$ [gen env w, Z.Addr (Z.Items [ Z.Items [zWordArg env k, zWordArg env v] | Assoc k v <- es ])]
    -- A chain of three or more + on str or bytes: see CG.concatWorker
    gen env c@(Call _ f _ KwdNil)
      | Var _ q <- CG.stripTApp f,
        Just (fn,ty) <- CG.concatWorker q,
        parts <- CG.plusChain q c,
        length parts >= 3           = rtn fn .$ [num (length parts), Z.Addr (Z.Items (map (zArgW env) parts))]
    gen env c@(Call _ f p KwdNil)
      | Just w <- builtinWorker f p = genBuiltinCall True env c w p
    gen env c@(Call _ f p KwdNil)
      | CG.callIsClass env f,
        Just d <- genRawNumericConstructor env (boxedRepType $ typeOf env c) p
                                    = d
    gen env c@(Call _ e p _)        = genCall env [] e p
    gen env (Async _ e)             = gen env e
    gen env (TApp _ e ts)           = genInst env ts e
    gen env (Let _ ss e)            = valueOf (blkLabel env) (genSuite env1 ss) (gen (CG.genEnvAfterSuite env1 ss) e)
      where env1                    = pushBlk env
    gen env (UnBox _ (IsInstance _ e c))
                                    = genInstance env e c
    gen env (IsInstance _ e c)      = genBoxed env tBool (genInstance env e c)
    gen env e@Dot{}
      | Just n <- CG.maybeJustValueExpr env e = zCast env (typeOf env e) (genMaybePayloadBoxed env n)
    gen env (Dot _ e n)
      | Just (s,q) <- optFieldOf env e n = zCast env (typeOf env (Dot NoLoc e n)) (optBox env s q (genReceiver env e) n)
    gen env (Dot _ e n)             = genDot env [] e n
    gen env e0@(DotI _ e i)         = zCast env (typeOf env e0) (component env e i)
    gen env (RestI _ e i)           = error "CodeGenZig: tuple tail must be lowered before code generation"
    gen env (Tuple _ p KwdNil)      = rt "newTuple" .$ [zWords env (posargs p)]
    gen env (List _ es)             = rt "newList" .$ [zWords env [ e | Elem e <- es ]]
    gen env (BinOp _ e1 And e2)
      | boxedRepType t == tBool     = binary "and" (genRawExprAs env tBool e1) (genRawExprAs env tBool e2)
      | otherwise                   = error ("CodeGenZig: and of the type " ++ prstr t)
      where t                       = typeOf env e1
    gen env (BinOp _ e1 Or e2)
      | boxedRepType t == tBool     = binary "or" (genRawExprAs env tBool e1) (genRawExprAs env tBool e2)
      | otherwise                   = error ("CodeGenZig: or of the type " ++ prstr t)
      where t                       = typeOf env e1
    gen env (BinOp _ e1 op e2)
            | boxedRepType t == tU1,
              Just d <- genU1RawBinOp env op e1 e2
                                    = d
            | op == Div && boxedRepType t `notElem` [tFloat, tFixed8]
                                    = zCheckedArith env "div" (boxedRepType t) (genRawExpr env e1) (genRawExpr env e2)
            | op == Div             = binary "/" (genRawExpr env e1) (genRawExpr env e2)
            | op == Pow             = zPow env t e1 e2
            | op == Mod             = zMod env t e1 e2
            | op == EuDiv           = zFloorDiv env t e1 e2
            | B.isUnboxable (boxedRepType t)
                                    = genRawBin env (boxedRepType t) op e1 e2
            | otherwise             = binary (binPretty op) (gen env e1) (gen env e2)
      where t                       = typeOf env e1
    gen env (CompOp _ e [OpArg op e2])
                                    = binary (compPretty op) (gen env e) (gen env e2)
    gen env (UnOp _ Not e)
      | boxedRepType (typeOf env e) == tBool = Z.Prefix "!" (genRawExprAs env tBool e)
    gen env (UnOp _ op e)
      | t == tU1                    = genU1RawUnOp env op e
      | B.isUnboxable t             = genRawUnOp env t op e
      where t                       = boxedRepType (typeOf env e)
    gen env (UnOp _ op e)           = Z.Prefix (render (pretty op)) (gen env e)
    gen env e0@(Cond _ e1 e e2)     = Z.If (genBool env e) (zCondBranch env t e1) (zCondBranch env t e2)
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
    gen env (UnBox t e)
      | Just n <- CG.maybeJustValueExpr env e = genMaybePayloadRaw env t n
    gen env (UnBox t (Call _ f (PosArg a (PosArg ix PosNil)) KwdNil))
      | Var _ q <- CG.stripTApp f, q == primUGetItem, t `elem` [tInt,tFloat]
                                    = rt "readListNumber" .$ [scalar t, gen env a, genRawExprAs env tInt ix]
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
    gen env (UnBox t (Int _ n s))
      | boxedRepType t == tBool     = zbool (n /= 0)
      | n < 0, Z.Lit ('u':bits) <- raw = asType raw (at "bitCast" [asType (Z.Lit ('i':bits)) (Z.Lit s)])
      | otherwise                   = Z.Lit s
      where raw                     = scalar (boxedRepType t)
    gen env (UnBox _ (Float _ x s)) = Z.Lit (zigFloatLit s)
    gen env (UnBox _ (Bool _ b))    = zbool b
    -- None as a raw ?cptr
    gen env (UnBox _ (None _))      = nil
    gen env (UnBox t (Cond _ e1 e e2))
                                    = asType (rawType env t) (Z.If (genBool env e) (genRawExprAs env t e1) (genRawExprAs env t e2))
    gen env (UnBox _ v@(Var _ n))
      | unboxedVar env n            = gen env v
    gen env (UnBox _ d@(Dot _ e n))
      | unboxedField env e n        = gen env d
    gen env (UnBox t e)
      | boxedRepType t /= tFixed8, boxedRepType t `notElem` B.pointerTypes,
        refType env e == Just (refTo (boxType env t))
                                    = gen env e .?. "val"
    gen env (UnBox t e)
      | boxedRepType t == tFixed8   = fixedArray env "toVector" [asFixedArray env e]
    gen env (UnBox t e)             = zUnboxVal env t (gen env e)
    gen env e                       = error ("CodeGenZig.gen for Expr: e = " ++ show e)

-- Unbox a value: cast to the boxed builtin type and read ->val.  For bool the
-- result is a Zig bool.
zUnboxVal                           :: GenEnv -> Type -> Z.Expr -> Z.Expr
zUnboxVal env t e
  | boxedRepType t == tFixed8       = toVector env e
  | otherwise                       = rt "unbox" .$ [boxType env t, e]

-- isinstance, as a Zig bool
genInstance                         :: GenEnv -> Expr -> QName -> Z.Expr
genInstance env e c
  | Just i <- genMaybeInstance env e c = i
  | Just i <- genScalarInstance env e c = i
  | otherwise                       = rt "isinstance" .$ [gen env e, tableRef env c]

-- Cond branch in boxed position: harmonize the peer types like C's ternary.
-- Raw-rendering branches keep their scalar value. A cast of the whole
-- expression reaches each branch, so None has the expression's type.
zCondBranch                         :: GenEnv -> Type -> Expr -> Z.Expr
zCondBranch env t (None _)
  | isUnboxedRep t                  = nil
  | otherwise                       = asType (gen env t) nil
zCondBranch env t e
  | rawExpr env e, B.isUnboxable (boxedRepType t)
                                    = asType (rawType env t) (gen env e)
  | rawExpr env e                   = gen env e
  | isUnboxedRep t                  = gen env e
  | otherwise                       = asType (gen env t) (genInto env t e)

-- An array of objects
zWords                              :: GenEnv -> [Expr] -> Z.Expr
zWords env es                       = Z.Addr (Z.Items (map (zWordArg env) es))

zWordArg env (None _)               = nil
zWordArg env e                      = intoType env word e

zIsNone                             :: GenEnv -> Bool -> PosArg -> Z.Expr
zIsNone env wantNone (PosArg e PosNil)
                                    = binary (if wantNone then "==" else "!=") ref nil
  where ref                         = case stripped e of
                                        b@(Box t _) -> asType (gen env t) (gen env b)
                                        _           -> gen env e
        stripped (Paren _ x)        = stripped x
        stripped x                  = x
zIsNone env _ p                     = error ("CodeGenZig.zIsNone: " ++ show p)

zPow env t e1 e2                   = zRawPow env (boxedRepType t) (genRawExpr env e1) (genRawExpr env e2)

zRawPow                             :: GenEnv -> Type -> Z.Expr -> Z.Expr -> Z.Expr
zRawPow env t a b                   = rt "pow" .$ [boxType env t, a, b]

zCheckedArith                       :: GenEnv -> String -> Type -> Z.Expr -> Z.Expr -> Z.Expr
zCheckedArith env f t a b           = rt f .$ [boxType env t, a, b]

zMod env t e1 e2
  | t' == tFloat                    = at "mod" [genRawExpr env e1, genRawExpr env e2]
  | otherwise                       = zCheckedArith env "mod" t' (genRawExpr env e1) (genRawExpr env e2)
  where t'                          = boxedRepType t

zFloorDiv env t e1 e2
  | t' == tFloat                    = at "divFloor" [genRawExpr env e1, genRawExpr env e2]
  | otherwise                       = zCheckedArith env "floordiv" t' (genRawExpr env e1) (genRawExpr env e2)
  where t'                          = boxedRepType t

genRawBin                           :: GenEnv -> Type -> Binary -> Expr -> Expr -> Z.Expr
genRawBin env t op e1 e2
  | t `elem` [tFloat, tFixed8]      = binary (binPretty op) (genRawExpr env e1) b
  | op == ShiftL                    = zShift "shl" t (genRawExpr env e1) b
  | op == ShiftR                    = zShift "shr" t (genRawExpr env e1) b
  | op == Plus                      = binary "+%" (anchored e1) b
  | op == Minus                     = binary "-%" (anchored e1) b
  | op == Mult                      = binary "*%" (anchored e1) b
  | otherwise                       = binary (binPretty op) (genRawExpr env e1) b
  where b                           = genRawExpr env e2
        -- Two literals would calculate without the width of the type
        anchored e
          | literal e1, literal e2  = asType (scalar t) (genRawExpr env e)
          | otherwise               = genRawExpr env e
        literal (Paren _ e)         = literal e
        literal (UnBox _ e)         = literal e
        literal (Box _ e)           = literal e
        literal Int{}               = True
        literal (BinOp _ a _ b)     = literal a && literal b
        literal (UnOp _ _ a)        = literal a
        literal _                   = False

genU1RawBinOp                       :: GenEnv -> Binary -> Expr -> Expr -> Maybe Z.Expr
genU1RawBinOp env op e1 e2          = case op of
                                        Plus   -> norm (binary "+%" a' b)
                                        Minus  -> norm (binary "-%" a' b)
                                        Mult   -> norm (binary "*%" a' b)
                                        BOr    -> norm (binary "|" a' b)
                                        BXor   -> norm (binary "^" a' b)
                                        BAnd   -> norm (binary "&" a' b)
                                        ShiftL -> norm (zShift "shl" tU8 a b)
                                        ShiftR -> norm (zShift "shr" tU8 a b)
                                        _      -> Nothing
  where a                           = genRawExpr env e1
        a'                          = asType (scalar tU8) a
        b                           = genRawExpr env e2
        norm                        = Just . genU1Norm

genRawUnOp                          :: GenEnv -> Type -> Unary -> Expr -> Z.Expr
genRawUnOp env t op e               = case op of
                                        UPlus  -> a
                                        UMinus
                                          | t == tFloat -> Z.Prefix "-" a
                                          | otherwise -> Z.Prefix "-%" (asType (scalar t) a)
                                        BNot   -> Z.Prefix "~" a
                                        _      -> Z.Prefix (render (pretty op)) a
  where a                           = genRawExpr env e

genU1RawUnOp                        :: GenEnv -> Unary -> Expr -> Z.Expr
genU1RawUnOp env op e               = case op of
                                        UPlus  -> genRawExpr env e
                                        UMinus -> genU1Norm (Z.Prefix "-%" (genRawExpr env e))
                                        BNot   -> genU1Norm (Z.Prefix "~" (genRawExpr env e))
                                        _      -> Z.Prefix (render (pretty op)) (gen env e)

genUnboxedInt env [Int _ n s, None _] _
                                    = Z.Lit s
genUnboxedInt env _ c               = zUnboxVal env tInt (gen env c)

compPretty                          :: Comparison -> String
compPretty Is                       = "=="
compPretty IsNot                    = "!="
compPretty op                       = render (pretty op)

binPretty                           :: Binary -> String
binPretty And                       = "and"
binPretty Or                        = "or"
binPretty EuDiv                     = "/"
binPretty op                        = render (pretty op)

-- The condition that e does not hold
zNot                                :: Z.Expr -> Z.Expr
zNot (Z.Prefix "!" e)               = e
zNot e                              = Z.Prefix "!" e

-- Conditions: produce a Zig bool. Unbox at the expression's own type, then run
-- the re-typing pass (qType/adjust), which inserts implicit-upcast casts on
-- call arguments.
genBool                             :: GenEnv -> Expr -> Z.Expr
genBool env (Paren _ e)             = genBool env e
genBool env e
  | CG.containsGeneratedMethodCall env e = genRawExprAs env tBool e
  | otherwise                       = gen env e2
  where (_, _, e2)                  = qType env adjust (B.unbox (typeOf env e) e)

instance Gen Pattern where
    gen env (PVar _ n _)
      | isCaptured env n            = capRef env n
      | otherwise                   = genLocal env n
    gen env p                       = error ("Internal error: CodeGenZig.gen for Pattern: " ++ prstr p)

-- The arguments of a format of the % operator, each as the conversion that
-- takes it reads it: an integer, a float or a str. %s takes a number too, for
-- the str of it that {n} in an interpolated string asks for.
formatArgs                          :: GenEnv -> String -> PosArg -> [Z.Expr]
formatArgs env s p                  = text s p
  where text ('%':s) p              = width (dropWhile (`elem` "#0- +") s) p
        text (_:s) p                = text s p
        text [] p                   = []
        width ('*':s) (PosArg e p)  = int e : precision s p
        width s p                   = precision (dropWhile isDigit s) p
        precision ('.':'*':s) (PosArg e p)
                                    = int e : letter s p
        precision ('.':s) p         = letter (dropWhile isDigit s) p
        precision s p               = letter s p
        letter (c:s) p
          | c `elem` "hlL"          = letter s p
          | c == '%'                = text s p
        letter (c:s) (PosArg e p)
          | c `elem` "eEfFgG"       = genRawExprAs env tFloat e : text s p
          | c == 's'                = shown e : text s p
          | c `elem` "ra"           = zWordArg env e : text s p
          | otherwise               = int e : text s p
        letter s p                  = error ("CodeGenZig.formatArgs: " ++ show s)
        int                         = genRawExprAs env tInt
        shown e
          | Just (t,x) <- strOf e, t == tStr
                                    = zWordArg env x
          | Just (t,x) <- strOf e, t `elem` tFloat : fixedIntegralTypes
                                    = genRawExprAs env t x
          | otherwise               = zWordArg env e
        -- The type and the value that e is the str of
        strOf (Paren _ e)           = strOf e
        strOf (Call _ f p@(PosArg x PosNil) KwdNil)
          | Just w <- builtinWorker f p, bwMethod w == strKW, not (optional (bwABI w))
                                    = Just (tCon (TC (bwType w) []), x)
        strOf _                     = Nothing
        optional OptionalShow{}     = True
        optional _                  = False

-- String literals -------------------------------------------------------------------------------------

-- The exact bytes of a literal, as a Zig string
zigBytes                            :: [Word8] -> Z.Expr
zigBytes bs                         = string (concatMap esc bs)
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
