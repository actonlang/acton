{-# LANGUAGE FlexibleInstances #-}
module Acton.Boxing where

import Acton.Syntax
import Acton.Names
import Acton.NameInfo
import Acton.Env
import Acton.QuickType
import Acton.Prim
import Acton.BuiltinCalls
import Acton.Builtin
import Acton.Subst
import qualified Acton.WitnessSharing as WitnessSharing
import Pretty
import Utils
import Debug.Trace
import Data.Maybe (isJust)
import Data.Aeson (Value)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.HashSet as HashSet
import Control.Applicative ((<|>))
import Control.Monad.State.Strict
import Control.Monad.Except
import qualified Data.HashMap.Strict as M

doBoxing                           :: Acton.Env.Env0 -> Module -> IO Module
doBoxing env m                     = do
    let localEnv
          | modname m == mFixedArray = setMod mFixedArray env
          | otherwise                = env
    (_,ss) <- boxing (boxEnv localEnv) (mbody m)
    let (known, staticValue) = sharingInputs env m
        shared = WitnessSharing.shareWitnesses env known (isJust . staticValue) m{mbody = ss}
    return $ WitnessSharing.poolWitnesses env known staticValue shared

-- Witness constructions in the boxed module, for --witness-stats.
witnessStats                       :: Acton.Env.Env0 -> Module -> Module -> Value
witnessStats env m boxed           = WitnessSharing.sharingStats (`Map.lookup` constructors) (isJust . staticValue) boxed
  where (known, staticValue)       = sharingInputs env m
        constructors               = WitnessSharing.witnessConstructors env known boxed

-- Sharing trusts the constructors of the module's witness equations, taken
-- before boxing, and recognizes static witnesses, which can be the module's
-- own, as in __builtin__.
sharingInputs                      :: Acton.Env.Env0 -> Module -> (Set.Set QName, Expr -> Maybe Expr)
sharingInputs env m                = (WitnessSharing.constructorHeads (mbody m), static)
  where own                        = boxEnv (define (envOf (mbody m)) (setMod (modname m) env))
        static e                   = staticWitnessExpr <$> staticWitnessOf own e

type BoxEnv                        = EnvF BoxX


data StaticWitness                  = StaticWitness { swBaseClass :: TCon, swObjectName :: QName, swObjectPath :: [Name] }

data BoxX                          = BoxX { inClassX :: Maybe (TCon, TEnv)
                                          , inActionX :: Bool
                                          , returnTypeX :: Maybe Type
                                          , staticWitnessesX :: M.HashMap Name StaticWitness
                                          , hashWitnessesX :: M.HashMap Name QName
                                          , fixedArrayWitnessesX :: M.HashMap Name Name
                                          , keyShowWitnessesX :: M.HashMap Name Expr
                                          , showBoolWitnessesX :: M.HashMap Name QName
                                          , boxedParamsX :: HashSet.HashSet Name
                                          }


boxEnv                             :: Env0 -> BoxEnv
boxEnv env0                        = setX env0 BoxX{ inClassX = Nothing
                                                   , inActionX = False
                                                   , returnTypeX = Nothing
                                                   , staticWitnessesX = M.empty
                                                   , hashWitnessesX = M.empty
                                                   , fixedArrayWitnessesX = M.empty
                                                   , keyShowWitnessesX = M.empty
                                                   , showBoolWitnessesX = M.empty
                                                   , boxedParamsX = HashSet.empty
                                                   }


setInClass mtc env                  = modX env $ \x -> x{ inClassX = mtc }

getInClass env                      = inClassX $ envX env

-- A class method slot whose type is generic in the oldest superclass keeps its
-- boxed ABI even when instantiated at an unboxable type (see rtypeOf), so such
-- parameters hold boxed values, unlike every other unboxable-typed local.
setBoxedParams ns env               = modX env $ \x -> x{ boxedParamsX = HashSet.fromList ns }

isBoxedParam env n                  = n `HashSet.member` boxedParamsX (envX env)

boxedPars                           :: PosPar -> [(Name, Type)]
boxedPars (PosPar n (Just t) _ p)
  | isUnboxable t                   = (n, t) : boxedPars p
boxedPars (PosPar _ _ _ p)          = boxedPars p
boxedPars _                         = []

boxedPar n                          = Derived n (name "boxed")

renamePars ns (PosPar n a e p)
  | n `elem` ns                     = PosPar (boxedPar n) a e (renamePars ns p)
  | otherwise                       = PosPar n a e (renamePars ns p)
renamePars ns p                     = p

setInAction b env                   = modX env $ \x -> x{ inActionX = b }

getInAction env                     = inActionX $ envX env

setReturnType t env                 = modX env $ \x -> x{ returnTypeX = t }

getReturnType env                   = returnTypeX $ envX env

-- Static witness calls ---------------------------------------------------------------

setStaticWitness n mbw env          = modX env $ \x -> x{ staticWitnessesX = upd (staticWitnessesX x) }
  where upd                         = maybe (M.delete n) (M.insert n) mbw

lookupStaticWitness env n           = M.lookup n (staticWitnessesX $ envX env)

setHashWitness n q env              = modX env $ \x -> x{ hashWitnessesX =
                                        maybe (M.delete n) (M.insert n) q (hashWitnessesX x) }

setFixedArrayWitness n rhs env = modX env $ \x ->
    x{ fixedArrayWitnessesX = maybe (M.delete n) (M.insert n) (fixedArrayWitnessOf env rhs) (fixedArrayWitnessesX x) }

fixedArrayWitnessOf env (Var _ (NoQ n)) = M.lookup n (fixedArrayWitnessesX $ envX env)
fixedArrayWitnessOf env (Paren _ e) = fixedArrayWitnessOf env e
fixedArrayWitnessOf env (Call _ f p KwdNil)
  | Var _ q <- stripHashTApp f,
    q == primCAST, [e] <- posargs p = fixedArrayWitnessOf env e
  | Var _ q <- stripHashTApp f,
    matches q nIIndexed            = Just nIIndexed
  | Var _ q <- stripHashTApp f,
    p == PosNil,
    inFixedArray q (extensionName [pDiv tFixed8] fixedEight)
                                    = Just nDiv
  | Var _ q <- stripHashTApp f,
    Just protocol <- listToMaybe [p | p <- [nTimes,nMinus], matches q p],
    [element, arithmetic, _] <- posargs p,
    floatWitness (name "ArrayElement") element,
    floatWitness (name "RealFloat") arithmetic
                                    = Just protocol
  where matches q protocol         = inFixedArray q (Derived protocol (noq qnFixedArray))
        fixedEight                  = (tcon tFixed8){tcname = NoQ (noq qnFixedArray)}
        inFixedArray q ctor          = q == GName mFixedArray ctor || q == QName mFixedArray ctor ||
                                      (thismod env == Just mFixedArray && q == NoQ ctor)
        floatWitness protocol e     = case e of
            Var _ (NoQ n) -> matchesFloat protocol (lookupStaticWitness env n)
            _             -> matchesFloat protocol (staticWitnessOf env e)
        matchesFloat protocol w     = fmap (tcname . swBaseClass) w == Just (gBuiltin (Derived protocol nFloat))
fixedArrayWitnessOf _ _             = Nothing

-- The literal's length and the builtin witnesses make the generic
-- constructor's length check and element conversion unnecessary.
fixed8LiteralArgs env (Call _ (TApp _ (Var _ q) [TLength _ 8, element, iterable]) p KwdNil)
  | noq q == name "from_iterable",
    unalias env q == GName mFixedArray (name "from_iterable"),
    element == tFloat, iterable == tList tFloat,
    [elemW, iterW, Int _ 8 _, List _ elems] <- posargs p,
    length elems == 8,
    Just ew <- knownWitness elemW,
    tcname (swBaseClass ew) == gBuiltin (Derived nArrayElement nFloat),
    null (swObjectPath ew),
    Just iw <- knownWitness iterW,
    tcname (swBaseClass iw) == gBuiltin (Derived nSequence nList),
    [Internal Witness protocol _] <- swObjectPath iw,
    protocol == nameText nCollection
                                    = traverse ordinaryElem elems
  where knownWitness (Var _ (NoQ n)) = lookupStaticWitness env n
        knownWitness e               = staticWitnessOf env e
        ordinaryElem (Elem e)       = Just e
        ordinaryElem _              = Nothing
fixed8LiteralArgs _ _               = Nothing

setShowBoolWitness n q env          = modX env $ \x -> x{ showBoolWitnessesX =
                                        maybe (M.delete n) (M.insert n) q (showBoolWitnessesX x) }

setKeyShowWitness n e env           = modX env $ \x -> x{ keyShowWitnessesX =
                                        maybe (M.delete n) (M.insert n) e (keyShowWitnessesX x) }

-- Recover the key policy from the selected builtin witness, before discarding
-- its receiver. Follow constructors and aliases so a concrete lookup does not
-- allocate a Mapping merely to read its Show field. A retained witness can
-- supply the field directly; a genuinely generic implementation still dispatches.
keyShowOf env (Var _ (NoQ n))
  | Just e <- M.lookup n (keyShowWitnessesX $ envX env) = Just e
keyShowOf env (Paren _ e)           = keyShowOf env e
keyShowOf env (Dot _ e (Internal Witness _ _)) = keyShowOf env e
keyShowOf env (Call _ f p KwdNil)
  | Var _ q <- stripHashTApp f, q == primCAST,
    [e] <- posargs p               = keyShowOf env e
  | Var _ q <- stripHashTApp f,
    q `elem` [gBuiltin (Derived nMapping nDict),gBuiltin (Derived (name "IMapping") nIDict)],
    TFun _ _ row _ _ <- typeOf env f = listToMaybe [ e | (e,t) <- zip (posargs p) (fields row), isShow t ]
  where fields (TRow _ _ _ t _ r)  = t : fields r
        fields _                  = []
        isShow (TCon _ (TC q _))   = q == qnShow
        isShow _                  = False
keyShowOf env e
  | TCon _ tc <- typeOf env e      = listToMaybe [ eDot e n | (n,NSig sc Property _) <- snd (findCon env tc),
                                                           TCon _ (TC q _) <- [sctype sc], q == qnShow ]
keyShowOf _ _                      = Nothing

-- These constructors fix their implementation even when they take unused
-- class-constraint witnesses (for example Bool for dict). Never infer this
-- from the evidence's protocol type, or from a captured type-parameter field.
showBoolWitnessOf env (Var _ (NoQ n)) = M.lookup n (showBoolWitnessesX $ envX env)
showBoolWitnessOf env (Paren _ e)    = showBoolWitnessOf env e
showBoolWitnessOf env (Call _ f p KwdNil)
  | Var _ q <- stripHashTApp f,
    q == primCAST, [e] <- posargs p = showBoolWitnessOf env e
  | Var _ q <- stripHashTApp f,
    let q' = case q of NoQ n | thismod env == Just mBuiltin -> gBuiltin n; _ -> q,
    isShowBoolImplementation q' = Just q'
showBoolWitnessOf _ _              = Nothing

rawShowBoolCall env impl attr optional p@(PosArg recv PosNil)
  | Just w <- showBoolWorker impl attr,
    attr == boolKW, bwType w == qnBool = Just $ Box tBool $ forceUnbox env tBool recv
  | Just w <- showBoolWorker impl attr,
    let t = tCon (TC (bwType w) []),
    attr == boolKW, isUnboxable t = Just $ Box tBool $ CompOp NoLoc
                                        (forceUnbox env t recv) [OpArg NEq (UnBox t $ Int NoLoc 0 "0")]
  | Just w <- showBoolWorker impl attr =
      let w' = if optional then optionalShowWorker (impl,w) else w
          f = tApp (eQVar $ bwName w') [boxedRepType $ typeOf env recv]
          TFun _ _ pr _ rt = rtypeOfFun env f
      in Just $ tryBox rt $ eCallP f (fixargs env p pr)
rawShowBoolCall _ _ _ _ _          = Nothing

-- Track the primary builtin implementation, not just the protocol's type:
-- the latter alone does not identify a method-table implementation.
-- These constructors fix the method tables even with dynamic Hashable inputs;
-- their embedded protocol fields belong to the same implementation. Captured
-- type-parameter witnesses (Derived field names) deliberately do not qualify.
hashWitnessOf env (Var _ (NoQ n))   = M.lookup n (hashWitnessesX $ envX env)
hashWitnessOf env (Paren _ e)       = hashWitnessOf env e
hashWitnessOf env (Dot _ e (Internal Witness _ _)) = hashWitnessOf env e
hashWitnessOf env (Call _ f p KwdNil)
  | Var _ q <- stripHashTApp f,
    q == primCAST, [e] <- posargs p = hashWitnessOf env e
  | Var _ q <- stripHashTApp f,
    q `elem` map fst primary       = lookup q primary
  where primary = [ (gBuiltin (Derived nMapping nDict),qnDict),
                    (gBuiltin (Derived nMapping nFlatdict),qnFlatdict),
                    (gBuiltin (Derived (name "IMapping") nIDict),qnIDict),
                    (gBuiltin (Derived nSetP nSetT),qnSetT),
                    (gBuiltin (Derived (name "ISet") nISetT),qnISetT),
                    (gBuiltin (Derived nHashable nISetT),qnISetT) ]
hashWitnessOf _ _                  = Nothing

stripHashTApp (TApp _ f _)          = stripHashTApp f
stripHashTApp f                    = f

-- Recognize witness expressions whose runtime object has a static C name.  A
-- dot path records selection of embedded super-witness fields from that root.
staticWitnessOf                     :: BoxEnv -> Expr -> Maybe StaticWitness
staticWitnessOf env (Call _ f (PosArg e PosNil) KwdNil)
  | Var _ q <- stripHashTApp f, q == primCAST = staticWitnessOf env e
staticWitnessOf env (Dot _ e n)     = do w <- staticWitnessOf env e
                                         return w{ swObjectPath = swObjectPath w ++ [n] }
staticWitnessOf env (Call _ f p KwdNil)
                                    = staticWitnessRoot env f p
  where staticWitnessRoot env (TApp _ f ts) p
                                    = staticWitnessRoot' env f ts p
        staticWitnessRoot env f p   = staticWitnessRoot' env f [] p

        staticWitnessRoot' env (Var _ qn) ts p
                                    = do qn' <- builtinWitnessClass env qn
                                         obj <- staticWitnessObject env qn' ts p
                                         return StaticWitness{ swBaseClass = TC qn' ts, swObjectName = obj, swObjectPath = [] }
        staticWitnessRoot' _ _ _ _  = Nothing

        -- Placement also asks about ordinary/generated calls. A generated
        -- method symbol need not be exported as an interface item; it is not
        -- a class, and must not make unalias/tryQName throw NoItem here.
        builtinWitnessClass env qn
          | not (knownName qn)      = Nothing
          | otherwise              = case unalias env qn of
                                        qn'@(GName m n)
                                          | m == mBuiltin,
                                            not (isInternal n),
                                            isClass env qn'
                                              -> Just qn'
                                        _ -> Nothing
          where knownName (NoQ n) = isJust (lookupName n env)
                knownName (GName m n) | Just m == thismod env = isJust (lookupName n env)
                knownName q = isJust (lookupModuleInfo (mname q) env >>= (\mi -> moduleLookupName mi (noq q)))

        staticWitnessObject env qn@(GName m n) ts p
          | Just key <- specialStaticKey env n ts
                                    = Just (GName m (Derived n key))
          | p == PosNil             = Just qn
        staticWitnessObject _ _ _ _ = Nothing

        specialStaticKey env (Derived n1 n2) [TCon _ (TC qn []), _]
          | n1 == nMapping,
            n2 == nDict             = builtinStaticKey env qn
          | n1 == nSetP,
            n2 == nSetT             = builtinStaticKey env qn
        specialStaticKey env (Derived n1 n2) [TCon _ (TC qn [])]
          | n1 == nMutIndexed,
            n2 == nArray            = builtinArrayStaticKey env qn
          | n1 == nContainer,
            n2 == nArray            = builtinArrayStaticKey env qn
        specialStaticKey _ _ _      = Nothing

        builtinStaticKey env qn     = case unalias env qn of
                                        GName m key
                                          | m == mBuiltin,
                                            key `elem` [nInt, nU64, nStr, nBytes]
                                              -> Just key
                                        _ -> Nothing

        builtinArrayStaticKey env qn = case unalias env qn of
                                         GName m key
                                           | m == mBuiltin,
                                             key `elem` [nInt, nFloat]
                                               -> Just key
                                         _ -> Nothing
staticWitnessOf _ _                 = Nothing

-- Follow a super-witness path to the witness class whose method table is used.
staticWitnessMethodClass env w attr
                                    = do tc <- followWitnessPath env (swBaseClass w) (swObjectPath w)
                                         if hasAttr env tc attr then Just tc else Nothing
  where followWitnessPath _ tc []   = Just tc
        followWitnessPath env (TC qn ts) (w:ws)
                                    = do p <- witnessPathProtocol w
                                         qn' <- builtinWitnessPathClass env qn p
                                         followWitnessPath env (TC qn' ts) ws

        witnessPathProtocol (Internal Witness t _)
                                    = Just (Name NoLoc t)
        witnessPathProtocol _       = Nothing

        builtinWitnessPathClass env qn p
                                    = case unalias env qn of
                                        GName m n
                                          | m == mBuiltin ->
                                              let qn' = GName mBuiltin (Derived p n)
                                              in if isClass env qn' then Just qn' else Nothing
                                        _ -> Nothing

staticWitnessExpr w                 = foldl (Dot NoLoc) (eCallP root PosNil) (swObjectPath w)
  where root
          | swObjectName w == tcname (swBaseClass w)
                                    = tApp (eQVar (swObjectName w)) (tcargs (swBaseClass w))
          | otherwise               = eQVar (swObjectName w)

-- Keep static witness RHSs qualified, including inside the builtin module.
-- Local constructor names otherwise survive to C generation as allocator
-- calls. Restrict this to witness stores: ordinary class construction must
-- still create a fresh value. Field stores occur in witness initializers.
staticWitnessRHS env n e
  | isWitness n, Just w <- staticWitnessOf env e
                                    = staticWitnessExpr w
  | otherwise                       = e

staticWitnessTargetRHS env (Dot _ _ n) e = staticWitnessRHS env n e
staticWitnessTargetRHS env (Var _ (NoQ n)) e = staticWitnessRHS env n e
staticWitnessTargetRHS _ _ e         = e

methodQName (TC (GName m c) _) n    = GName m (Derived c n)
methodQName (TC (QName m c) _) n    = GName m (Derived c n)
methodQName (TC (NoQ c) _) n        = NoQ (Derived c n)

generatedMethodName (GName m (Derived c n))
  | m == mBuiltin                  = Just (GName m c, n)
generatedMethodName (QName m (Derived c n))
  | m == mBuiltin                  = Just (GName m c, n)
generatedMethodName _              = Nothing

generatedMethodType env qn ts       = do (tc, n) <- generatedMethodClass env qn ts
                                         return (rtypeOf env tc n)

generatedCallableType env (TApp _ (Var _ n) ts)
                                    = generatedMethodType env n ts
generatedCallableType env (TApp _ f _)
                                    = generatedCallableType env f
generatedCallableType env (Var _ n)
                                    = generatedMethodType env n []
generatedCallableType _ _           = Nothing

generatedMethodClass env qn ts      = do (c, n) <- generatedMethodName qn
                                         generatedClass env c n ts

generatedClass env qn n ts
  | isClass env qn,
    hasAttr env tc n                = Just (tc, n)
  | otherwise                       = Nothing
  where tc                          = TC qn ts

directMethodImpl env qn n           = case findQName qn env of
                                        NClass _ _ te _ _ -> direct te
                                        NProto _ _ te _ -> direct te
                                        _               -> False
  where direct te                   = case findAttrInfoIn n te of
                                        Just NDef{} -> True
                                        _           -> False

-- Statically resolved operations on selected builtin containers can use a
-- private raw worker.  The public protocol method and witness table keep their
-- boxed ABI; only the direct call selected above is replaced.  rtypeOfFun then
-- drives the usual argument/result boxing for the worker's representation.
rawBuiltinMethodCall                :: BoxEnv -> Name -> PosArg -> Maybe Expr
rawBuiltinMethodCall env attr p     = do f <- rawBuiltinMethod env attr (posargs p)
                                         case rtypeOfFun env f of
                                           TFun _ _ pr _ rest -> Just $ tryBox rest $ eCallP f (fixargs env p pr)
                                           _                  -> Nothing

rawBuiltinMethod                   :: BoxEnv -> Name -> [Expr] -> Maybe Expr
rawBuiltinMethod env attr es        = rawHashContainerMethod env attr es <|> rawOtherBuiltinMethod env attr es

-- The registered builtin implementations use the container's stored policy,
-- even when its key/element witness is a function parameter. Only the Iterable of
-- update survives; Hashable is already owned by the destination container.
rawHashContainerMethod env attr (recv:es)
  | attr /= getitemKW,
    attr `elem` map bwMethod hashContainerWorkers,
    TCon _ (TC q ts) <- unalias env (typeOf env recv),
    Just w <- hashContainerWorker q attr (1 + length es)
                                    = Just $ tApp (eQVar $ bwName w)
                                        (ts ++ [typeOf env (last es) | attr == name "update"])
rawHashContainerMethod _ _ _        = Nothing

hashWitnessMethod env (TApp _ f _)  = hashWitnessMethod env f
hashWitnessMethod env (Dot _ wit@(Var _ (NoQ w)) attr)
  | isWitness w,
    Just _ <- hashWitnessOf env wit = Just attr
hashWitnessMethod _ _              = Nothing

-- Reject unrelated methods before inspecting the receiver type.  Besides
-- avoiding needless QuickType work, this is important for chained calls such
-- as bytes.from_hex(...).hex(): a probe for hex must not try to instantiate
-- the polymorphic bytes constructor merely to discover that hex has no raw
-- worker.
rawOtherBuiltinMethod _ attr _
  | attr `notElem` [getitemKW, setitemKW, delitemKW, lenKW, appendKW, eqKW, neKW, addKW,
                    containsKW, containsnotKW, setAddKW, discardKW, insertKW, reverseKW,
                    getsliceKW, setsliceKW, delsliceKW, iterKW, reversedKW, mulKW, iaddKW, imulKW,
                    ltKW, leKW, gtKW, geKW, name "hash",
                    name "__abs__", name "__and__", name "__ceil__", name "__complex__", name "__divmod__", name "__float__", name "__floor__", name "__floordiv__", name "__index__", name "__int__", name "__invert__", name "__lshift__", name "__mod__", name "__neg__", name "__or__", name "__pos__", name "__pow__", name "__round__", name "__rshift__", name "__sub__", name "__truediv__", name "__trunc__", name "__xor__", name "conjugate", name "denominator", name "imag", name "numerator", name "real"]
                                    = Nothing
rawOtherBuiltinMethod env attr [recv, _]
  | attr == getitemKW,
    unalias env (boxedRepType (typeOf env recv)) == tFixed8
                                    = Just $ eQVar primFixed8Index
rawOtherBuiltinMethod env attr es@(recv:_)
                                    = case (unalias env (typeOf env recv), attr, es) of
                                        (TCon _ (TC q ts), n, [_])
                                          | n == lenKW
                                            -> do worker <- lookup q builtinLengthWorkers
                                                  return $ tApp (eQVar worker) ts
                                        (TCon _ (TC q []), n, _)
                                          | Just worker <- lookup (q, n, length es) builtinNumberWorkers
                                            -> Just $ eQVar worker
                                        (TCon _ (TC q []), n, [_, _, _, src])
                                          | q == qnBytearray, n == setsliceKW
                                            -> Just $ tApp (eQVar primUBytearraySetslice) [typeOf env src]
                                        (TCon _ (TC q []), n, _)
                                          | Just worker <- lookup (q, n, length es) builtinTextWorkers
                                            -> Just $ eQVar worker
                                        (TCon _ (TC q [t]), n, [_, _, _, src])
                                          | q == qnList, n == setsliceKW
                                            -> Just $ tApp (eQVar primUListSetSlice) [t, typeOf env src]
                                        (TCon _ (TC q [t]), n, _)
                                          | Just worker <- lookup (q, n, length es) builtinSequenceWorkers
                                            -> Just $ tApp (eQVar worker) [t]
                                        (TCon _ (TC q [t]), n, [_, _])
                                          | q == qnArray, t == tInt, n == getitemKW
                                            -> Just $ eQVar primUArrayGetInt
                                          | q == qnArray, t == tFloat, n == getitemKW
                                            -> Just $ eQVar primUArrayGetFloat
                                        (TCon _ (TC q [size,t]), n, [_, _])
                                          | q == qnFixedArray, t == tFloat, n == getitemKW
                                            -> Just $ tApp (eQVar primUFixedArrayGetFloat) [size]
                                        (TCon _ (TC q [t]), n, [_, _, _])
                                          | q == qnArray, t == tInt, n == setitemKW
                                            -> Just $ eQVar primUArraySetInt
                                          | q == qnArray, t == tFloat, n == setitemKW
                                            -> Just $ eQVar primUArraySetFloat
                                        (TCon _ (TC q []), n, [_, _])
                                          | q == qnStr, n == eqKW
                                            -> Just $ eQVar primUStrEq
                                          | q == qnStr, n == neKW
                                            -> Just $ eQVar primUStrNe
                                          | q == qnStr, n == addKW
                                            -> Just $ eQVar primUStrAdd
                                          | q == qnBitarray, n == getitemKW
                                            -> Just $ eQVar primUBitarrayGetItem
                                          | q == qnBitset, n == containsKW
                                            -> Just $ eQVar primUBitsetContains
                                          | q == qnBitset, n == containsnotKW
                                            -> Just $ eQVar primUBitsetContainsNot
                                          | q == qnBitset, n == setAddKW
                                            -> Just $ eQVar primUBitsetAdd
                                          | q == qnBitset, n == discardKW
                                            -> Just $ eQVar primUBitsetDiscard
                                          | q == qnStr, n == getitemKW
                                            -> Just $ eQVar primUStrGetItem
                                          | q == qnBytes, n == getitemKW
                                            -> Just $ eQVar primUBytesGetItem
                                          | q == qnBytearray, n == getitemKW
                                            -> Just $ eQVar primUBytearrayGetItem
                                          | q == qnBytearray, n == delitemKW
                                            -> Just $ eQVar primUBytearrayDelItem
                                        (TCon _ (TC q []), n, [_, _, _])
                                          | q == qnBitarray, n == setitemKW
                                            -> Just $ eQVar primUBitarraySetItem
                                          | q == qnBytearray, n == setitemKW
                                            -> Just $ eQVar primUBytearraySetItem
                                        _   -> Nothing
rawOtherBuiltinMethod _ _ _        = Nothing

-- Sequence workers discard only the receiver witness. Slice assignment and
-- construction from an iterable still pass that iterable's witness. The
-- generic element stays boxed, while indexes/repetition counts use native int.
builtinSequenceWorkers             =
    [ ((bwType w,bwMethod w,bwArity w),bwName w) | w <- listBaseWorkers ]

-- These native methods ignore the receiver witness, including the Eq/Ord
-- defaults inherited by the three builtin text/byte-container implementations.
builtinTextWorkers                 =
    [ ((qnStr, name "__lt__", 2), primUStrLt)
    , ((qnStr, name "__le__", 2), primUStrLe)
    , ((qnStr, name "__gt__", 2), primUStrGt)
    , ((qnStr, name "__ge__", 2), primUStrGe)
    , ((qnStr, name "hash", 2), primUStrHash)
    , ((qnStr, name "__mul__", 2), primUStrMul)
    , ((qnStr, name "__contains__", 2), primUStrContains)
    , ((qnStr, name "__containsnot__", 2), primUStrContainsnot)
    , ((qnStr, name "__iter__", 1), primUStrIter)
    , ((qnStr, name "__getslice__", 2), primUStrGetslice)
    , ((qnBytes, name "__eq__", 2), primUBytesEq)
    , ((qnBytes, name "__ne__", 2), primUBytesNe)
    , ((qnBytes, name "__lt__", 2), primUBytesLt)
    , ((qnBytes, name "__le__", 2), primUBytesLe)
    , ((qnBytes, name "__gt__", 2), primUBytesGt)
    , ((qnBytes, name "__ge__", 2), primUBytesGe)
    , ((qnBytes, name "__contains__", 2), primUBytesContains)
    , ((qnBytes, name "__containsnot__", 2), primUBytesContainsnot)
    , ((qnBytearray, name "__eq__", 2), primUBytearrayEq)
    , ((qnBytearray, name "__ne__", 2), primUBytearrayNe)
    , ((qnBytearray, name "__lt__", 2), primUBytearrayLt)
    , ((qnBytearray, name "__le__", 2), primUBytearrayLe)
    , ((qnBytearray, name "__gt__", 2), primUBytearrayGt)
    , ((qnBytearray, name "__ge__", 2), primUBytearrayGe)
    , ((qnBytearray, name "__contains__", 2), primUBytearrayContains)
    , ((qnBytearray, name "__containsnot__", 2), primUBytearrayContainsnot)
    , ((qnBytes, name "hash", 2), primUBytesHash)
    , ((qnBytes, name "__iter__", 1), primUBytesIter)
    , ((qnBytes, name "__getslice__", 2), primUBytesGetslice)
    , ((qnBytes, name "__add__", 2), primUBytesAdd)
    , ((qnBytes, name "__mul__", 2), primUBytesMul)
    , ((qnBytearray, name "insert", 3), primUBytearrayInsert)
    , ((qnBytearray, name "append", 2), primUBytearrayAppend)
    , ((qnBytearray, name "reverse", 1), primUBytearrayReverse)
    , ((qnBytearray, name "__reversed__", 1), primUBytearrayReversed)
    , ((qnBytearray, name "__getslice__", 2), primUBytearrayGetslice)
    , ((qnBytearray, name "__delslice__", 2), primUBytearrayDelslice)
    , ((qnBytearray, name "__iter__", 1), primUBytearrayIter)
    , ((qnBytearray, name "__add__", 2), primUBytearrayAdd)
    , ((qnBytearray, name "__mul__", 2), primUBytearrayMul)
    , ((qnBytearray, name "__iadd__", 2), primUBytearrayIadd)
    , ((qnBytearray, name "__imul__", 2), primUBytearrayImul)
    ]

-- Native number methods discard only their receiver witness. Conversion
-- methods below retain the caller-selected Real/Integral result witness.
builtinNumberWorkers               =
    [ ((qnBigint, name "__add__", 2), primUBigintAdd)
    , ((qnBigint, name "__complex__", 1), primUBigintComplex)
    , ((qnBigint, name "__mul__", 2), primUBigintMul)
    , ((qnBigint, name "__pow__", 2), primUBigintPow)
    , ((qnBigint, name "__neg__", 1), primUBigintNeg)
    , ((qnBigint, name "__pos__", 1), primUBigintPos)
    , ((qnBigint, name "conjugate", 1), primUBigintConjugate)
    , ((qnBigint, name "__float__", 1), primUBigintFloat)
    , ((qnBigint, name "__round__", 2), primUBigintRound)
    , ((qnBigint, name "__int__", 1), primUBigintInt)
    , ((qnBigint, name "__index__", 1), primUBigintIndex)
    , ((qnBigint, name "__divmod__", 2), primUBigintDivmod)
    , ((qnBigint, name "__floordiv__", 2), primUBigintFloordiv)
    , ((qnBigint, name "__mod__", 2), primUBigintMod)
    , ((qnBigint, name "__lshift__", 2), primUBigintLshift)
    , ((qnBigint, name "__rshift__", 2), primUBigintRshift)
    , ((qnBigint, name "__invert__", 1), primUBigintInvert)
    , ((qnBigint, name "__and__", 2), primUBigintAnd)
    , ((qnBigint, name "__or__", 2), primUBigintOr)
    , ((qnBigint, name "__xor__", 2), primUBigintXor)
    , ((qnBigint, name "__sub__", 2), primUBigintSub)
    , ((qnBigint, name "__truediv__", 2), primUBigintTruediv)
    , ((qnBigint, name "__eq__", 2), primUBigintEq)
    , ((qnBigint, name "__ne__", 2), primUBigintNe)
    , ((qnBigint, name "__lt__", 2), primUBigintLt)
    , ((qnBigint, name "__le__", 2), primUBigintLe)
    , ((qnBigint, name "__gt__", 2), primUBigintGt)
    , ((qnBigint, name "__ge__", 2), primUBigintGe)
    , ((qnBigint, name "hash", 2), primUBigintHash)
    , ((qnComplex, name "__add__", 2), primUComplexAdd)
    , ((qnComplex, name "__complex__", 1), primUComplexComplex)
    , ((qnComplex, name "__mul__", 2), primUComplexMul)
    , ((qnComplex, name "__pow__", 2), primUComplexPow)
    , ((qnComplex, name "__neg__", 1), primUComplexNeg)
    , ((qnComplex, name "__pos__", 1), primUComplexPos)
    , ((qnComplex, name "conjugate", 1), primUComplexConjugate)
    , ((qnComplex, name "__truediv__", 2), primUComplexTruediv)
    , ((qnComplex, name "__sub__", 2), primUComplexSub)
    , ((qnComplex, name "__eq__", 2), primUComplexEq)
    , ((qnComplex, name "__ne__", 2), primUComplexNe)
    , ((qnComplex, name "hash", 2), primUComplexHash)
    ]

builtinNumberConversions           =
    [ ((qnBigint, name "real"), primUBigintReal)
    , ((qnBigint, name "imag"), primUBigintImag)
    , ((qnBigint, name "__abs__"), primUBigintAbs)
    , ((qnBigint, name "__trunc__"), primUBigintTrunc)
    , ((qnBigint, name "__floor__"), primUBigintFloor)
    , ((qnBigint, name "__ceil__"), primUBigintCeil)
    , ((qnBigint, name "numerator"), primUBigintNumerator)
    , ((qnBigint, name "denominator"), primUBigintDenominator)
    , ((qnComplex, name "real"), primUComplexReal)
    , ((qnComplex, name "imag"), primUComplexImag)
    , ((qnComplex, name "__abs__"), primUComplexAbs)
    ]

rawBuiltinCall env attr rest p      = rawBuiltinMethodCall env attr p <|> conversion <|> factory
  where conversion
          | [recv, _] <- posargs p,
            TCon _ (TC q []) <- unalias env (typeOf env recv),
            Just worker <- lookup (q, attr) builtinNumberConversions
                                    = call worker [boxedRepType rest]
          | otherwise               = Nothing
        factory                     = case (attr, unalias env rest, posargs p) of
                                        (n, TCon _ (TC q [t]), [])
                                          | n == zeroKW,
                                            Just worker <- lookup q [(qnList, primUListZero), (qnIList, primUIListZero)]
                                            -> call worker [t]
                                        (n, TCon _ (TC q [t]), [_, src])
                                          | n == fromiterKW,
                                            Just worker <- lookup q [(qnList, primUListFromIter), (qnIList, primUIListFromIter)]
                                            -> call worker [t, typeOf env src]
                                        (n, TCon _ (TC q []), [])
                                          | n == name "__zero__",
                                            Just worker <- lookup q [(qnStr, primUStrZero), (qnBytes, primUBytesZero), (qnBytearray, primUBytearrayZero)]
                                            -> call worker []
                                        (n, TCon _ (TC q []), [_, src])
                                          | n == name "__fromiter__",
                                            Just worker <- lookup q [(qnStr, primUStrFromIter), (qnBytes, primUBytesFromIter), (qnBytearray, primUBytearrayFromIter)]
                                            -> call worker [typeOf env src]
                                        (n, TCon _ (TC q []), [])
                                          | n == name "__zero__",
                                            Just worker <- lookup q [(qnBigint, primUBigintZero), (qnComplex, primUComplexZero)]
                                            -> call worker []
                                        (n, TCon _ (TC q []), [_])
                                          | n == name "__fromatom__",
                                            Just worker <- lookup q [(qnBigint, primUBigintFromatom), (qnComplex, primUComplexFromatom)]
                                            -> call worker []
                                        _ -> Nothing
        call worker ts              = let f = tApp (eQVar worker) ts
                                          TFun _ _ pr _ rt = rtypeOfFun env f
                                      in Just $ tryBox rt $ eCallP f (fixargs env p pr)

-- Keep the result-conversion witness of abs; round/divmod need only values.
numericBuiltinArgs q es
  | q == gBuiltin (name "abs"), [resultWit, _, recv] <- es
                                    = Just (name "__abs__", [recv, resultWit])
  | q == gBuiltin (name "round"), [_, recv, places] <- es
                                    = Just (name "__round__", [recv, places])
  | q == gBuiltin (name "divmod"), [_, a, b] <- es
                                    = Just (name "__divmod__", [a,b])
  | otherwise                       = Nothing

-- Concrete builtin lengths need neither the Collection receiver witness nor
-- its element/key witnesses. Keep this lowering in boxing so its ordinary
-- dead-witness removal runs before witness sharing and module pooling.
builtinLengthWorkers               :: [(QName,QName)]
builtinLengthWorkers               =
    [ (qnList, primUListLen), (qnIList, primUIListLen)
    , (qnDict, primUDictLen), (qnIDict, primUIDictLen)
    , (qnFlatdict, primUFlatdictLen)
    , (qnSetT, primUSetLen), (qnISetT, primUISetLen)
    , (qnStr, primUStrLen), (qnBytes, primUBytesLen)
    , (qnBytearray, primUBytearrayLen), (qnBitset, primUBitsetLen)
    , (qnArray, primUArrayLen), (qnBitarray, primUBitarrayLen)
    ]

-- A comma-separated matrix index is represented by a tuple throughout the
-- language front end.  For a concrete numeric matrix, split that still
-- syntactic tuple before CodeGen so the matrix module's concrete accessors can
-- keep both coordinates and the element value unboxed.  An index already held
-- in a tuple variable deliberately remains on the generic protocol path.
matrixModule                       :: ModName
matrixModule                        = ModName [name "matrix"]
qnMatrix, qnMatrixGetInt, qnMatrixSetInt, qnMatrixGetFloat,
  qnMatrixSetFloat                 :: QName
qnMatrix                            = GName matrixModule (name "matrix")
qnMatrixGetInt                      = GName matrixModule (name "get_int")
qnMatrixSetInt                      = GName matrixModule (name "set_int")
qnMatrixGetFloat                    = GName matrixModule (name "get_float")
qnMatrixSetFloat                    = GName matrixModule (name "set_float")

matrixCoordinates                  :: Expr -> Maybe (Expr, Expr)
matrixCoordinates (Tuple _ (PosArg row (PosArg column PosNil)) KwdNil)
                                    = Just (row, column)
matrixCoordinates (Paren _ e)      = matrixCoordinates e
matrixCoordinates (Box _ e)        = matrixCoordinates e
matrixCoordinates (UnBox _ e)      = matrixCoordinates e
matrixCoordinates _                = Nothing

rawMatrixMethod                    :: BoxEnv -> Name -> [Expr]
                                   -> Maybe (Expr, [Expr])
rawMatrixMethod env attr es@(recv:_)
                                    = case (unalias env (typeOf env recv), attr, es) of
                                        (TCon _ (TC q [t]), n, [_, index])
                                          | q == qnMatrix,
                                            Just (row, column) <- matrixCoordinates index,
                                            n == getitemKW,
                                            Just f <- matrixGetAccessor t
                                              -> Just (eQVar f, [recv, row, column])
                                        (TCon _ (TC q [t]), n, [_, index, value])
                                          | q == qnMatrix,
                                            Just (row, column) <- matrixCoordinates index,
                                            n == setitemKW,
                                            Just f <- matrixSetAccessor t
                                              -> Just (eQVar f, [recv, row, column, value])
                                        _   -> Nothing
  where matrixGetAccessor t
          | t == tInt               = Just qnMatrixGetInt
          | t == tFloat             = Just qnMatrixGetFloat
          | otherwise               = Nothing
        matrixSetAccessor t
          | t == tInt               = Just qnMatrixSetInt
          | t == tFloat             = Just qnMatrixSetFloat
          | otherwise               = Nothing
rawMatrixMethod _ _ _              = Nothing

rawMatrixMethodCall                :: BoxEnv -> Name -> PosArg -> Maybe Expr
rawMatrixMethodCall env attr p      = do (f, args) <- rawMatrixMethod env attr (posargs p)
                                         case rtypeOfFun env f of
                                           TFun _ _ pr _ rest -> Just $ tryBox rest $ eCallP f (fixargs env (posarg args) pr)
                                           _                  -> Nothing

-- Unboxing helpers -------------------------------------

-- returns the uninstantiated type of method n in class c, i.e. the type of the corresponding method in oldest superclass.
-- n may be a method for which findAttrSchemas has no info, e.g. __init__, __str__, etc, in which case Nothing is returned.
generalTypeC                       :: EnvF x -> QName -> Name -> Maybe Type
generalTypeC env c n                =  case lookup n (findAttrSchemas env c) of
                                           Just (NDef sc _ _) -> Just (sctype sc)
                                           Just (NSig sc _ _) -> Just (sctype sc)
                                           Just  _ -> Nothing
                                           Nothing -> Nothing
                                           
-- generalType env n returns the same info as generalTypeC if n is a method of a class, but expects the TEnv of the class to be accessed via the env;
-- for use while traversing the class.
-- If n is a toplevel function it returns just the type in the NameInfo from the env.
-- n may be a method for which findAttrSchemas has no info, e.g. __init__, __str__, etc, in which case Nothing is returned.
generalType                        :: EnvF x -> Name -> Maybe Type
generalType env n                  = case getNI n of
                                           Just (NDef sc _ _) -> Just $ sctype sc
                                           Just (NSig sc _ _) -> Just $ sctype sc
                                           ni -> Nothing 
    where getNI n                  = case contextIs env CtxClass of
                                           True -> Nothing
                                           False -> Just (findQName (NoQ n) env)
 
-- matchTypes expects to be called with both arguments a function type; the specific one returned by typeOf for a name f and
-- the general one returned by findAttrSchemas (if applicable) for the same name.
-- matchTypes t t' tags as TUnboxed those type components in t which can be unboxed taking the uninstantiated type t'
-- (type of the oldest corresponding method in a superclass) into account. 
matchTypes t t'
   | isUnboxable t, t == t'         = TUnboxed NoLoc t
   -- A cptr and a ?cptr are the same raw void *, so an override that changes
   -- one into the other keeps the ABI of the oldest declaration
   | t `elem` pointerTypes,
     t' `elem` pointerTypes         = TUnboxed NoLoc t
matchTypes (TFun _ fx p _ r) (TFun _ fx' p' _ r')
                                    = tFun fx (matchTypes p p') kwdNil (matchTypes r r')
matchTypes (TRow _ _ _ t _ r) (TRow _ _ _ t' _ r')
                                    = posRow (matchTypes t t') (matchTypes r r')
matchTypes TNil{} TNil{}            = posNil                                    
matchTypes t (TUnboxed _ t')        = matchTypes t t'
matchTypes t _                      = t    -- ignore possibilities for unboxing 


-- returns the representation type of method f selected from tc.
-- If generalTypeC cannot find an uninstantiated type to match against, the instantiated type is matched against itself (so, unboxable types will be annotated with TUnboxed).
rtypeOf                             :: EnvF x -> TCon -> Name -> Type
rtypeOf env tc f
  | f == initKW                      = matchTypes (sctype sc) (sctype sc)
  | otherwise                        = case generalTypeC env (tcname tc) f of
                                           Just t -> matchTypes (sctype sc) t
                                           Nothing -> matchTypes (sctype sc) (sctype sc)
    where (sc,_)                     = findAttr' env tc f

-- A field keeps the representation selected by its original declaration,
-- even when an overriding initialization specializes a generic attribute.
fieldType :: EnvF x -> TCon -> Name -> Type
fieldType env tc n = fromMaybe (sctype $ fst $ findAttr' env (snd $ splitTC env tc) n)
                              (generalTypeC env (tcname tc) n)

rtypeOf' env w f                     = rtypeOf env tc f
    where NVar (TCon _ tc)           = findQName w env

-- Auxiliaries ---------------------------------------------------------------------------------------------------

-- unboxing

integralTypes                      = [tBigint, tInt, tI32, tI16, tI8, tU64, tU32, tU16, tU8, tU1]
numericTypes                       = integralTypes ++ [tFloat]
-- A scalar is a raw C value, and an optional scalar adds a presence bit
scalarTypes                        = tBool : tail numericTypes
-- A cptr and a ?cptr are a raw void *, with NULL for None
pointerTypes                       = [tCptr, tOpt tCptr]
unboxableTypes                     = pointerTypes ++ scalarTypes

isUnboxable t                      = t == tFixed8 || t `elem` unboxableTypes

isUnboxedRep TUnboxed{}            = True
isUnboxedRep t                     = isUnboxable t

asUnboxedRep t
  | isUnboxable t                  = TUnboxed NoLoc t
  | otherwise                      = t

boxedRepType (TUnboxed _ t)         = t
boxedRepType t                      = t

unboxedRepType (TUnboxed _ t)       = Just t
unboxedRepType t
  | isUnboxable t                   = Just t
  | otherwise                       = Nothing

rawRepType (TUnboxed _ t)           = Just t
rawRepType _                        = Nothing

forceUnbox env t (Box _ e)
  | boxedResultExpr env e            = UnBox t e
  | otherwise                        = e
forceUnbox env t e                   = UnBox t e

boxedResultExpr env (Paren _ e)      = boxedResultExpr env e
boxedResultExpr env DotI{}           = True
boxedResultExpr env c@(Call _ f _ KwdNil)
  | rawClassConstructor env c f       = False
  | callReturnsMsg env f              = False
  | otherwise                         = callReturnsBoxed env f
boxedResultExpr env _                = False

rawClassConstructor env c f           = callIsClass env f && t /= tFixed8 && isUnboxable t
  where t                              = boxedRepType (typeOf env c)

exposeMsg fx t
  | fx == fxAction                    = tMsg t
  | otherwise                         = t

callReturnsMsg env f                  = case rtypeOfFun env f of
                                          TFun _ fx _ _ _ -> fx == fxAction
                                          _               -> False

callReturnsBoxed env f@(TApp _ f0 _)
  | TApp _ (Var _ n) ts <- f,
    Just _ <- generatedMethodType env n ts
                                      = callableReturnsBoxed env f
callReturnsBoxed env f@(TApp _ f0 _)
  | callIsClass env f0               = True
  | otherwise                        = callableReturnsBoxed env f
callReturnsBoxed env f@(Var _ n)
  | Just _ <- generatedMethodType env n []
                                      = callableReturnsBoxed env f
callReturnsBoxed env f@(Var _ n)
  | NClass{} <- findQName n env      = True
  | otherwise                        = callableReturnsBoxed env f
callReturnsBoxed env f               = callableReturnsBoxed env f

callIsClass env (TApp _ (Var _ n) ts)
  | Just _ <- generatedMethodType env n ts
                                      = False
callIsClass env (TApp _ f _)         = callIsClass env f
callIsClass env (Var _ n)
  | Just _ <- generatedMethodType env n []
                                      = False
callIsClass env (Var _ n)            = case findQName n env of
                                         NClass{} -> True
                                         _        -> False
callIsClass env _                    = False

callableReturnsBoxed env f           = case rtypeOfFun env f of
                                         TFun _ _ _ _ t -> isUnboxable t
                                         _              -> False

callableRawRep env f                  = case rtypeOfFun env f of
                                         TFun _ _ _ _ (TUnboxed _ t) -> Just t
                                         _                          -> Nothing

generatedCallableRawRep env f         = case generatedCallableType env f of
                                         Just (TFun _ _ _ _ (TUnboxed _ t)) -> Just t
                                         _                                  -> Nothing

generatedExprType env (Paren _ e)     = generatedExprType env e
generatedExprType env (Let _ ss e)    = generatedExprType (define (envOf ss) env) e
generatedExprType env (TApp _ e _)    = generatedExprType env e
generatedExprType env (Async _ e)     = generatedExprType env e
generatedExprType env (Box t _)       = Just t
generatedExprType env (UnBox t _)     = Just t
generatedExprType env (Call _ f _ KwdNil)
                                      = case generatedCallableType env f of
                                          Just (TFun _ fx _ _ t) -> Just (exposeMsg fx t)
                                          _                     -> Nothing
generatedExprType env (Dot _ e n)     = do t <- generatedExprType env e
                                           generatedDotType env t n
generatedExprType _ _                 = Nothing

generatedDotType env (TCon _ tc) n     = Just $ fieldType env tc n
generatedDotType env (TVar _ tv) n     = Just $ fieldType env (findTVBound env tv) n
generatedDotType _ _ _                 = Nothing

unboxedFieldType env e@(Var _ n) attr
  | isTypeRef (findQName n env)     = Nothing
  | otherwise                       = unboxedFieldType' env e attr
unboxedFieldType env e n            = unboxedFieldType' env e n

unboxedFieldType' env e n           = case typeOf env e of
                                        TCon _ tc -> fieldRep tc
                                        TVar _ tv -> fieldRep (findTVBound env tv)
                                        _         -> Nothing
  where fieldRep tc                 = let t = fieldType env tc n
                                      in if isUnboxedRep t then Just (boxedType t) else Nothing
        boxedType (TUnboxed _ t)     = t
        boxedType t                  = t

-- True when an assignment target physically stores an unboxed (raw) value, so
-- an in-place raw augmented assignment ('+=' etc.) is sound.  A field of a
-- generic cell such as $Cell.cell keeps the boxed representation even when its
-- element type is unboxable (the field type stays a type variable), so a raw
-- in-place update there would corrupt the stored boxed pointer.  This reuses
-- unboxedFieldType, the same field-representation decision the read side relies
-- on, so reads and writes agree on whether a slot is raw or boxed.  Every target
-- that actually reaches the augmented-assignment rewrite is a Dot (a volatile
-- cell slot or a class/actor field); the catch-all keeps the prior raw behavior.
unboxedAugTarget env (Dot _ e n)    = case unboxedFieldType env e n of
                                        Just _  -> True
                                        Nothing -> False
unboxedAugTarget env _              = True

isTypeRef NAct{}                    = True
isTypeRef NClass{}                  = True
isTypeRef NProto{}                  = True
isTypeRef NType{}                   = True
isTypeRef NExt{}                    = True
isTypeRef _                         = False

varType (NVar t)                    = Just t
varType (NSVar t)                   = Just t
varType _                           = Nothing

qvarType env n                      = tryQName n env >>= varType

envVarType n te                     = case lookup n te of
                                        Just (NVar t)  -> Just t
                                        Just (NSVar t) -> Just t
                                        _              -> Nothing

assignTargetType env s n e          = maybe (maybe (typeOf env e) id (qvarType env (NoQ n))) id (envVarType n (envOf s))

targetType env (Dot _ e n)          = fieldType env tc n
  where tc                          = case typeOf env e of
                                         TCon _ tc -> tc
                                         TVar _ tv -> findTVBound env tv
targetType env (Var _ n)
  | Just t <- qvarType env n
                                    = t
targetType env e                    = typeOf env e


prims = [primISINSTANCE, primISNOTNONE, primISNONE]

unboxedPrim p
  | p == primISINSTANCE            = primISINSTANCE0
  | p == primISNOTNONE             = primISNOTNONE0
  | p == primISNONE                = primISNONE0

 
unbox _ (Box _ e)               = e
unbox t e                       = UnBox t e

tryUnbox, tryBox :: Type -> Expr -> Expr
tryUnbox (TUnboxed _ t) e       = unbox t e
tryUnbox _ e                    = e
tryBox (TUnboxed _ _) (UnBox _ e)= e
tryBox (TUnboxed _ t) e          = Box t e
tryBox _ e                      = e

literalUnboxedRep (Int _ val _)
  | val < (-9223372036854775808) = Nothing
  | val > 18446744073709551615   = Nothing
  | val > 9223372036854775807    = Just tU64
  | otherwise                    = Just tInt
literalUnboxedRep (Float _ _ _)  = Just tFloat
literalUnboxedRep _              = Nothing

exprUnboxedRep env e@Int{}       = literalUnboxedRep e
exprUnboxedRep env e@Float{}     = literalUnboxedRep e
exprUnboxedRep env e@DotI{}      = Nothing
-- After boxing, an And/Or expression has boxed operands and yields a boxed
-- value (its result IS one of the operands), so it must not be re-boxed by a
-- use-site fallback, even though its static type is unboxable.
exprUnboxedRep env (BinOp _ _ op _)           -- MZ
  | op `elem` [And, Or]           = Nothing   -- MZ
exprUnboxedRep env c@(Call _ f _ KwdNil)
  | Just t <- generatedCallableRawRep env f
                                  = Just t
  | Just _ <- generatedCallableType env f
                                  = Nothing
  | callReturnsMsg env f          = Nothing
  | rawClassConstructor env c f    = unboxedRepType (typeOf env c)
  | Just t <- callableRawRep env f = Just t
exprUnboxedRep env e
  | Just t <- generatedExprType env e
                                  = unboxedRepType t
exprUnboxedRep env e             = unboxedRepType (typeOf env e)

fixreturn env rt e e1
  | getInAction env                = e1
  | Just t <- rawRepType rt        = forceUnbox env t e1
  | Box{} <- e1                    = e1
  | Just t <- exprUnboxedRep env e = Box t e1
  | otherwise                      = e1

fixreturnUnknown env e e1
  | getInAction env                = e1
  | Just t <- exprUnboxedRep env e = forceUnbox env t e1
  | otherwise                      = e1

fixassign env t e
  | Just t' <- unboxedRepType t    = forceUnbox env t' e
fixassign env (TOpt _ t) e
  | Box{} <- e                     = e
  | isUnboxable t,
    exprUnboxedRep env e == Just t = Box t e
fixassign env t e
  | Box{} <- e                     = e          -- MZ
  | Just rt <- exprUnboxedRep env e = Box rt e  -- MZ
  | otherwise                      = e

fixarg env (TUnboxed _ t) e     = forceUnbox env t e
fixarg env (TOpt _ t) e@Box{}   = e
fixarg env (TOpt _ t) e
  | isUnboxable t && exprUnboxedRep env e == Just t
                                  = Box t e
fixarg env t e@Box{}             = e
fixarg env t e
  | isUnboxable t && isRawArg e   = Box t e
  where isRawArg UnBox{}          = True
        isRawArg e                = case typeOf env e of
                                      TUnboxed{} -> True
                                      _          -> False
fixarg env t e
  | Nothing <- unboxedRepType t,
    Just rt <- exprUnboxedRep env e
                                  = Box rt e
fixarg env _ e                   = e

fixargs                         :: BoxEnv -> PosArg -> Type -> PosArg
fixargs env (PosArg e p) r@TRow{}= PosArg (fixarg env (rtype r) e) (fixargs env p (rtail r))
-- fixargs(PosStar e) r       = PosStar (tryUnbox t e) 
--    where t                      = rtype r
fixargs env p@PosArg{} _          = p
fixargs env PosNil _               = PosNil

fixpars (PosPar n (Just t) mbe p) r
                                = PosPar n (Just t') mbe (fixpars p (rtail r))
     where t'                   = rtype r
fixpars PosNIL _            = PosNIL

rtypeOfFun env f@(TApp _ (Var _ n) _)
  | Just rt <- generatedMethodType env n (targs f)
                                    = rt
rtypeOfFun env f@(TApp _ (Var _ n) _)
  | boxedCPrim n                    = typeOf env f
-- A None test compares a word with None, and a raw ?cptr is one
rtypeOfFun env f@(TApp _ (Var _ n) _)
  | n `elem` [primISNONE, primISNOTNONE]
                                    = matchTypes (typeOf env f) (typeOf env f)
rtypeOfFun env (TApp _ f0 [])       = rtypeOfFun env f0
rtypeOfFun env f@(TApp _ f0 ts)     = matchTypes (typeOf env f) (typeInstOf env (map (const tWild) ts) f0)
rtypeOfFun env (Async _ f)          = rtypeOfFun env f
rtypeOfFun env f@(Dot _ (Var _ x) n)
  | NClass{} <- findQName x env      = case generalTypeC env x n of
                                         Just t  -> matchTypes (typeOf env f) t
                                         Nothing -> matchTypes (typeOf env f) (typeOf env f)
rtypeOfFun env f@(Dot _ e n)        = case typeOf env e of
                                        TCon _ tc -> rtypeOf env tc n
                                        TVar _ tv -> rtypeOf env (findTVBound env tv) n
                                        _         -> typeOf env f
rtypeOfFun env f@(Var _ n)
  | Just rt <- generatedMethodType env n []
                                    = rt
rtypeOfFun env f@(Var _ n)
  | boxedCPrim n                    = typeOf env f
  | otherwise                       = case findQName n env of
                                        NDef sc _ _
                                          | isInternalQName n -> matchTypes (typeOf env f) (typeOf env f)
                                          | otherwise         -> matchTypes (typeOf env f) (sctype sc)
                                        NSig sc _ _  -> matchTypes (typeOf env f) (sctype sc)
                                        NClass q _ _ _ _
                                          | null q      -> matchTypes (typeOf env f) (typeOf env f)
                                        _            -> typeOf env f
rtypeOfFun env f                    = typeOf env f

boxedCPrim n                        = n `elem` [primAFTER, primAFTERc, primAFTERf, primAFTER_NOW, primAFTER_NOWc, primAFTER_NOWf]

isInternalQName (NoQ n)             = isInternal n
isInternalQName (GName _ n)         = isInternal n
isInternalQName (QName _ n)         = isInternal n

-- Walking the syntax tree to place Box/UnBox annotations and sometimes restructure code to mimic C code on unboxed values ---------------
-- Return list of used witnesses and restructured code

class Boxing a where
    boxing :: BoxEnv -> a -> IO (HashSet.HashSet Name,a)

boxingTarget env (Dot l e n)       = do (ws1,e1) <- boxing env e
                                        return (ws1, Dot l e1 n)
boxingTarget env (DotI l e i)      = do (ws1,e1) <- boxing env e
                                        return (ws1, DotI l e1 i)
boxingTarget env (Rest l e n)      = do (ws1,e1) <- boxing env e
                                        return (ws1, Rest l e1 n)
boxingTarget env (RestI l e i)     = do (ws1,e1) <- boxing env e
                                        return (ws1, RestI l e1 i)
boxingTarget env e                 = return (HashSet.empty, e)

instance Boxing a => Boxing (Maybe a) where
    boxing env (Just x)           = do (ws1, x1) <- boxing env x
                                       return (ws1, Just x1)
    boxing env Nothing            = return (HashSet.empty, Nothing)

instance (Boxing a) => Boxing ([a]) where
    boxing env []                   = return (HashSet.empty,[])
    boxing env (x : xs)             = do (ws1,x1)  <- boxing env x
                                         (ws2,xs2) <- boxing env xs
                                         return (HashSet.union ws1 ws2, x1:xs2)

instance {-# OVERLAPS #-} Boxing ([Stmt]) where
    boxing env []                     = return (HashSet.empty,[])
    boxing env (x@(Assign _ [PVar _ w _] rhs) : xs)
    --  if witness n is not used in xs, delete statement x defining n
       | isWitness w                  = do (ws1,x') <- boxing env x      
                                           (ws2,xs') <- boxing env1 xs
                                           return $ if HashSet.member w  ws2 then (HashSet.union ws1 (HashSet.delete w ws2),x':xs') else (ws2,xs')
      where te                        = envOf x
            env1                      = setKeyShowWitness w (keyShowOf env rhs) $
                                        setShowBoolWitness w (showBoolWitnessOf env rhs) $
                                        setHashWitness w (hashWitnessOf env rhs) $
                                        setFixedArrayWitness w rhs $
                                        setStaticWitness w (staticWitnessOf env rhs) (define te env)

    boxing env (x : xs)              = do (ws1,x') <- boxing env x
                                          let env1 = define (envOf x') env
                                          (ws2,xs') <- boxing env1 xs
                                          return (HashSet.union ws1 ws2, x' : xs')

 
-- After boxing, each Expr of unboxable type is boxed. Operands in BinOp/CompOp/UnOp expressions
-- are first boxed as part of their own boxing, then unboxed when used to form the BinOp/CompOp/UnOp term
instance Boxing Expr where
    boxing env e@(Var _ (NoQ n))
       | isWitness n                = return (HashSet.singleton n, e)
       | isBoxedParam env n         = return (HashSet.empty, e)
       | isUnboxable t              = return (HashSet.empty, Box t e)
       where t                      = typeOf env e
    -- Qualified imported constants such as math.pi need the same boxed read
    -- as local unboxable variables, but typeOf is not safe for all Vars here.
    boxing env v@(Var _ n)
       | Just t <- varType (findQName n env), isUnboxable t
                                    = return (HashSet.empty, Box t v)
    -- A recognized builtin dict/set implementation does not require a static
    -- receiver witness. Do this before the dynamic protocol path so
    -- generic keys work too, and ordinary dead-witness cleanup sees the use
    -- disappear. Receiver-less factories and dict value comparisons do not
    -- match: their independent witnesses are still necessary.
    boxing env (Call _ f p KwdNil)
      | Just attr <- hashWitnessMethod env f, attr == getitemKW,
        Just wit <- methodWitness f,
        Just showKey <- keyShowOf env wit,
        [recv,key] <- posargs p,
        TCon _ (TC q ts) <- unalias env (typeOf env recv),
        Just w <- hashContainerWorker q attr 2
                                    = do (ws,args) <- boxing env [recv,key,showKey]
                                         let target = tApp (eQVar $ bwName w) ts
                                             TFun _ _ row _ result = rtypeOfFun env target
                                         return (ws, tryBox result $ eCallP target (fixargs env (foldr PosArg PosNil args) row))
      where methodWitness (TApp _ f _) = methodWitness f
            methodWitness (Dot _ w _) = Just w
            methodWitness _           = Nothing
    boxing env (Call _ f p KwdNil)
      | Just attr <- hashWitnessMethod env f,
        Just _ <- rawHashContainerMethod env attr (posargs p)
                                    = do (ws,p1) <- boxing env p
                                         case rawBuiltinMethodCall env attr p1 of
                                           Just c -> return (ws,c)
                                           Nothing -> error "Internal error: hash container method lost during boxing"
    -- Polymorphic Sequence methods (slice assignment and __fromiter__) have
    -- an explicit type application. Retain its source witness in the worker
    -- arguments; omitting the receiver from the used-witness set lets the
    -- ordinary statement cleanup remove its now-dead binding.
    boxing env (Call _ f@(TApp _ (Dot _ (Var _ (NoQ n)) attr) _) p KwdNil)
      | isWitness n,
        Just sw <- lookupStaticWitness env n,
        Just tc <- staticWitnessMethodClass env sw attr,
        directMethodImpl env (tcname tc) attr,
        TFun _ _ _ _ rest <- rtypeOfFun env f,
        Just _ <- rawBuiltinCall env attr rest p
                                    = do (ws,p1) <- boxing env p
                                         case rawBuiltinCall env attr rest p1 of
                                           Just c -> return (ws,c)
                                           Nothing -> error "Internal error: raw builtin generic method lost during boxing"
    boxing env e@Call{}
      | Just args <- fixed8LiteralArgs env e
                                    = do (ws,p') <- boxing env (posarg args)
                                         let worker = eQVar primFixed8Make
                                             TFun _ _ row _ result = rtypeOfFun env worker
                                         return (ws, tryBox result $ eCallP worker (fixargs env p' row))
    boxing env (Call _ (Dot _ e@(Var _ w@(NoQ n)) attr) p KwdNil)
      | isWitness n                 = do (ws1,p1) <- boxing env p
                                         (ws2,e1) <- boxingWitness env w attr p1 pr rest
                                         return (HashSet.union ws1 ws2,e1)
     where
      rt@(TFun _ _ pr _ rest)       = rtypeOf' env w attr
      boxingWitness                 :: BoxEnv -> QName -> Name -> PosArg -> Type -> Type -> IO (HashSet.HashSet Name,Expr)
      boxingWitness env w attr p pr rest = case findQName w env of
                                        NVar (TCon _ (TC _ ts))
                                  --         | any (not . vFree) ts    -> return ([n], eCallP (eDot (eQVar w) attr) p)
                                           | attr == fromatomKW      -> boxingFromAtom w es ts rt pr rest
                                           | attr `elem` augopKWs    -> boxingAugop w attr es ts rt pr rest
                                           | attr `elem` binopKWs    -> boxingBinop w attr es ts rt pr rest  -- rest indicates "result type", not any form of remainder
                                           | attr `elem` unopKWs     -> boxingUnop w attr es ts rt pr rest
                                           | attr `elem` eqordKWs    -> boxingCompop w attr es ts rt pr rest
                                        _                            -> boxingDirectOrDynamic w attr p rt pr rest
       where es                     = posargs p
--             vFree (TCon _ (TC _ _))= True
--             vFree _                = False

      boxingDirectOrDynamic w attr p rt pr rest
        | Just impl <- M.lookup n (showBoolWitnessesX $ envX env),
          Just c <- rawShowBoolCall env impl attr False p
                                    = return (HashSet.empty,c)
        | attr == getitemKW,
          fixedArrayWitnessOf env (eQVar w) == Just nIIndexed,
          Just c <- rawBuiltinMethodCall env attr p
                                    = return (HashSet.empty,c)
        | Just _ <- rawMatrixMethod env attr (posargs p)
                                    = do (ws,p1) <- boxing env p
                                         case rawMatrixMethodCall env attr p1 of
                                           Just c  -> return (ws,c)
                                           Nothing -> error "Internal error: raw matrix method lost during boxing"
        | otherwise                 = case lookupStaticWitness env n >>= \sw -> staticWitnessMethodClass env sw attr >>= \tc -> return (sw, tc) of
                                        Just (sw, tc)
                                          | directMethodImpl env (tcname tc) attr,
                                            Just c <- rawBuiltinCall env attr rest p
                                            -> return (HashSet.empty, c)
                                          | directMethodImpl env (tcname tc) attr
                                            -> return (HashSet.empty, tryBox rest $ staticWitnessCall sw tc attr (fixargs env p pr))
                                        Just _        -> do let c = eCallP (eDot (eQVar w) attr) (fixargs env p pr)
                                                            return (HashSet.singleton n, tryBox rest c)
                                        Nothing       -> do let c = eCallP (eDot (eQVar w) attr) (fixargs env p pr)
                                                            return (HashSet.singleton n, tryBox rest c)

      staticWitnessCall sw tc attr p= eCallP (tApp (eQVar (methodQName tc attr)) (tcargs tc)) (PosArg (staticWitnessExpr sw) p)

      boxingFromAtom w [i@Int{}] ts _ _ _
        | t `elem` numericTypes,
          t /= tBigint              = return (HashSet.empty, Box (last ts) (unbox t i))
        where t                     = head ts
      boxingFromAtom w [x@Float{}] ts _ _ _
                                    = return (HashSet.empty, Box (last ts) (unbox (head ts) x))
      boxingFromAtom w es ts rt pr rest
                                    = boxingDirectOrDynamic w fromatomKW (posarg es) rt pr rest
      -- The protocol default of an augmented operator method applies the binary
      -- operator.  Call the binary operator when the type is unboxable or a static
      -- builtin witness uses this default.  Otherwise call the augmented method,
      -- which can be an override.
      boxingAugop w attr es ts rt pr rest
        | usesDefault               = boxingBinop w (incr2bin attr) es ts rt pr rest
        | otherwise                 = boxingDirectOrDynamic w attr (posarg es) rt pr rest
        where usesDefault           = case lookupStaticWitness env n >>= \sw -> staticWitnessMethodClass env sw attr of
                                        Just tc -> not (directMethodImpl env (tcname tc) attr)
                                        Nothing -> any (\t -> t /= tFixed8 && isUnboxable t) (take 1 ts)
                                                   || fixedArrayWitnessOf env (eQVar w) `elem` [Just nTimes, Just nMinus]
      boxingBinop w attr es@[x1, x2] ts _ _ _
        | t == tFixed8,
          Just protocol <- lookup attr [(addKW,nTimes),(mulKW,nTimes),(subKW,nMinus),(truedivKW,nDiv)],
          fixedArrayWitnessOf env (eQVar w) == Just protocol
                                    = return (HashSet.empty, rawBinop)
        | t /= tFixed8, isUnboxable t
                                    = return (HashSet.empty, rawBinop)
        where t                     = head ts
              op                    = bin2Binary attr
              rawBinop              = Box (last ts) $ Paren NoLoc $ BinOp NoLoc (unbox t x1) op (unbox t x2)
      boxingBinop w attr es _ rt pr rest
                                    = boxingDirectOrDynamic w attr (posarg es) rt pr rest
      boxingUnop w attr es@[x1] ts _ _ _
        | isUnboxable t             =  return (HashSet.empty, Box (last ts) $ Paren NoLoc $ UnOp NoLoc op (unbox t x1))
        where t                     = head ts
              op                    = un2Unary attr
      boxingUnop w attr es _ rt pr rest
                                    = boxingDirectOrDynamic w attr (posarg es) rt pr rest
      boxingCompop w attr es@[x1, x2] ts _ _ _
        | t /= tFixed8, isUnboxable t
                                    = return (HashSet.empty, Box tBool $ Paren NoLoc $ CompOp NoLoc (unbox t x1) [OpArg op (unbox t x2)])
        where t = head ts
              op = cmp2Comparison attr
      -- Known builtin witnesses inherit some Eq/Ord defaults. Their
      -- native workers implement those same comparisons directly; generic
      -- witnesses and user-defined overrides retain normal dispatch.
      boxingCompop w attr es _ rt pr rest
        | attr `elem` [neKW, leKW, gtKW, geKW],
          Just sw <- lookupStaticWitness env n,
          Just tc <- staticWitnessMethodClass env sw attr,
          not (directMethodImpl env (tcname tc) attr),
          Just c <- rawBuiltinMethodCall env attr (posarg es)
                                    = return (HashSet.empty, c)
      boxingCompop w attr es _ rt pr rest
                                    = boxingDirectOrDynamic w attr (posarg es) rt pr rest
    boxing env (Call l e@(TApp _ (Var _ f) ts) p KwdNil)
      | Just (attr,optional) <- lookup (unalias env f)
            [(qnBool,(boolKW,False)), (qnStr,(strKW,True)), (gBuiltin nRepr,(reprKW,False))],
        [wit,recv] <- posargs p,
        Just impl <- showBoolWitnessOf env wit,
        Just _ <- rawShowBoolCall env impl attr optional (PosArg recv PosNil)
                                    = do (ws,recv') <- boxing env recv
                                         case rawShowBoolCall env impl attr optional (PosArg recv' PosNil) of
                                           Just c -> return (ws,c)
                                           Nothing -> error "Internal error: native Show/Bool conversion lost during boxing"
      -- These unary builtin functions pass a protocol witness and a value.
      -- Their concrete workers drop the former, preserving generic dispatch
      -- when no worker is available for the value's type.
      | Just attr <- lookup (unalias env f) [(qnLen, lenKW), (gBuiltin (name "iter"), iterKW),
                                             (gBuiltin (name "reversed"), reversedKW)],
        [_, recv] <- posargs p,
        (not (isJust $ rawHashContainerMethod env attr [recv]) ||
          isJust (hashWitnessOf env (head $ posargs p))),
        Just _ <- rawBuiltinMethod env attr [recv]
                                    = do (ws1,recv1) <- boxing env recv
                                         case rawBuiltinMethodCall env attr (PosArg recv1 PosNil) of
                                           Just c  -> return (ws1,c)
                                           Nothing -> error "Internal error: raw builtin unary call lost during boxing"
      | Just (attr, args) <- numericBuiltinArgs (unalias env f) (posargs p),
        Just _ <- rawBuiltinCall env attr t (posarg args)
                                    = do (ws1,p1) <- boxing env (posarg args)
                                         case rawBuiltinCall env attr t p1 of
                                           Just c -> return (ws1,c)
                                           Nothing -> error "Internal error: raw builtin numeric call lost during boxing"
      -- A cast between t and ?t changes no bits when both are raw
      | f == primCAST, [s,s'] <- ts, isUnboxable s, isUnboxable s', tOpt s == tOpt s',
        [x] <- posargs p            = do (ws1,x1) <- boxing env x
                                         return (ws1, Box s' (forceUnbox env s x1))
      | f `elem` prims              = do (ws1,p1) <- boxing env p
                                         return (ws1, Box tBool $ eCallP e' (fixargs env p1 r))
      | otherwise                   = do (ws1,p1) <- boxing env p
                                         return (ws1, tryBox (exposeMsg fx t) $ eCallP e (fixargs env p1 r))
       where e'                     = tApp (eQVar (unboxedPrim f)) ts
             TFun _ fx r _ t        = rtypeOfFun env e
    boxing env (Call l f@Async{} p KwdNil)
                                    = do (ws1,f1) <- boxing env f
                                         (ws2,p1) <- boxing env p
                                         return (HashSet.union ws1 ws2, eCallP f1 (fixargs env p1 r))
        where  TFun _ _ r _ _       = rtypeOfFun env f
    -- Preserve the two separate coordinates while lowering a concrete matrix
    -- comma index.  A tuple-valued index does not match this path.
    boxing env (Call _ (Dot _ recv attr) p KwdNil)
      | not (callIsClass env recv),
        Just _ <- rawMatrixMethod env attr (recv : posargs p)
                                    = do (ws,p1) <- boxing env (PosArg recv p)
                                         case rawMatrixMethodCall env attr p1 of
                                           Just c  -> return (ws,c)
                                           Nothing -> error "Internal error: raw matrix method lost during boxing"
    -- Concrete builtin containers resolve selected operations directly to raw
    -- workers so they retain the raw element ABI. Their protocol witnesses
    -- continue to serve polymorphic code.
    boxing env (Call _ (Dot _ recv attr) p KwdNil)
      -- A class receiver denotes a static/class method, not a container value.
      -- In particular, asking QuickType for the value type of polymorphic
      -- constructors such as bytes while considering bytes.from_hex fails.
      | not (callIsClass env recv),
        Just _ <- rawBuiltinMethod env attr (recv : posargs p)
                                    = do (ws,p1) <- boxing env (PosArg recv p)
                                         case rawBuiltinMethodCall env attr p1 of
                                           Just c  -> return (ws,c)
                                           Nothing -> error "Internal error: raw builtin method lost during boxing"
    boxing env (Call l (Dot _ e n) PosNil KwdNil)
      | n == boolKW,
        Just rt <- unboxedRepType (typeOf env e), rt /= tFixed8
                                    = do (ws1,e1) <- boxing env e
                                         let z = UnBox rt (Int l 0 "0")
                                         return (ws1, Box tBool $ CompOp l (forceUnbox env rt e1) [OpArg NEq z])
    boxing env (Call l f p KwdNil)  = do (ws1,f1) <- boxing env f
                                         (ws2,p1) <- boxing env p
                                         -- Resolve imported fma here, while local shadows and
                                         -- import aliases are still in scope. LoopOpt only sees
                                         -- the global std.math binding as an intrinsic.
                                         let canonical = case (f1,p1) of
                                                 (Var loc q, PosArg _ (PosArg _ (PosArg _ PosNil)))
                                                   | imported q, unalias env q == mathFma -> Var loc mathFma
                                                 _ -> f1
                                             imported (QName _ n) = n == name "fma"
                                             imported (NoQ n) = case lookupName n env of
                                                 Just (NAlias _) -> True
                                                 _ -> False
                                             imported _ = False
                                             c = eCallP canonical (fixargs env p1 r)
                                         return (HashSet.union ws1 ws2, tryBox (exposeMsg fx t) c)
        where  TFun _ fx r _ t      = rtypeOfFun env f
    boxing env (TApp l f ts)        = do (ws1,f1) <- boxing env f
                                         return (ws1, TApp l f1 ts)
    boxing env (Let l ss e)         = do (ws1, ss') <- boxing env ss
                                         (ws2, e') <- boxing env e
                                         return (HashSet.union ws1 ws2, Let l ss' e')
    boxing env (Async l e)          = do (ws1,e1) <- boxing env e
                                         return (ws1, Async l e1)
    boxing env (Await l e)          = do (ws1,e1) <- boxing env e
                                         return (ws1, Await l e1)
    boxing env e@(Cond l e1 e2 e3)  = do (ws1,e1') <- boxing env e1
                                         (ws2,e2') <- boxing env e2
                                         (ws3,e3') <- boxing env e3
                                         case unboxedRepType (typeOf env e) of
                                             Just t -> return (HashSet.unions [ws1, ws2, ws3], Box t $ Cond l (forceUnbox env t e1') e2' (forceUnbox env t e3'))
                                    --         Nothing -> return (HashSet.unions [ws1, ws2, ws3], Cond l e1' e2' e3')
                                             Nothing -> return (HashSet.unions [ws1, ws2, ws3], Cond l (boxValueExpr env e1 e1') e2' (boxValueExpr env e3 e3'))  -- MZ
    boxing env (IsInstance l e qn)  = do (ws1,e1) <- boxing env e
                                    --     return (ws1, IsInstance l e1 qn)
                                         return (ws1, IsInstance l (boxValueExpr env e e1) qn) -- MZ
--    boxing env e@(BinOp l e1 op e2)
--      | op `notElem` [And, Or],
--        Just rt <- unboxedRepType t
--                                    = do (ws1,e1') <- boxing env e1
--                                         (ws2,e2') <- boxing env e2
--                                         return (HashSet.union ws1 ws2, Box rt $ Paren NoLoc $ BinOp l (unboxArg e1 e1') op (unboxArg e2 e2'))
--      where t                       = typeOf env e
--            unboxArg e0 e'          = maybe e' (\t -> forceUnbox env t e') (unboxedRepType (typeOf env e0))
    boxing env e@(BinOp l e1 op e2)                                         -- MZ
      | op `elem` [And, Or]         = do (ws1,e1') <- boxing env e1         -- MZ
                                         (ws2,e2') <- boxing env e2         -- MZ
                                         return (HashSet.union ws1 ws2, if boxedRepType t == tBool then Box tBool (BinOp l (forceUnbox env tBool e1') op (forceUnbox env tBool e2')) else BinOp l (boxValueExpr env e1 e1') op (boxValueExpr env e2 e2'))  -- MZ
        where t                       = typeOf env e1
--    boxing env e@(BinOp l e1 op e2) = do (ws1,e1') <- boxing env e1
--                                         (ws2,e2') <- boxing env e2
--                                         return (HashSet.union ws1 ws2, BinOp l e1' op e2')
    boxing env (CompOp l e os)      = do (ws1,e1) <- boxing env e
                                         (ws2,e2) <- boxing env os
                                         return (HashSet.union ws1 ws2, CompOp l e1 e2)
    boxing env (UnOp l Not e)       = do (ws1,e1) <- boxing env e
                                         return (ws1, if boxedRepType t == tBool then Box tBool (UnOp l Not (forceUnbox env tBool e1)) else UnOp l Not (boxValueExpr env e e1))
       where t                      = typeOf env e
    boxing env (UnOp l uop e)
      | Just rt <- unboxedRepType (typeOf env e)
                                    = do (ws1,e') <- boxing env e
                                         return (ws1, Box rt $ Paren NoLoc $ UnOp l uop (unbox rt e'))
    boxing env (UnOp l uop e)       = do (ws1,e') <- boxing env e
                                         return (ws1, UnOp l uop e')
    boxing env d@(Dot _ (Var _ n) _)
      | isTypeRef (findQName n env) = return (HashSet.empty, d)
    boxing env d@(Dot l e n)        = do (ws1,e1) <- boxing env e
                                         let d' = Dot l e1 n
                                         return (ws1, maybe d' (\t -> Box t d') (unboxedFieldType env e n))
    boxing env (DotI l e i)         = do (ws1,e1) <- boxing env e
                                         return (ws1, DotI l e1 i)
    boxing env (Rest l e n)         = do (ws1,e1) <- boxing env e
                                         return (ws1, Rest l e1 n)
    boxing env (RestI l e i)        = do (ws1,e1) <- boxing env e
                                         return (ws1, RestI l e1 i)
    boxing env (Tuple l p k)        = do (ws1,p1) <- boxingTupleArgs env p
                                         return (ws1,Tuple l p1 k)
    boxing env (List l es)          = do (ws1,es1) <- boxing env es
                                         return (ws1, List l es1)
    boxing env (Set l es)           = do (ws1,es1) <- boxing env es
                                         return (ws1, Set l es1)
    boxing env (Dict l es)          = do (ws1,es1) <- boxing env es
                                         return (ws1, Dict l es1)
    boxing env e                    = return (HashSet.empty,e)

boxingTupleArgs env (PosArg e p)    = do (ws1,e1) <- boxing env e
                                         (ws2,p1) <- boxingTupleArgs env p
                                         return (HashSet.union ws1 ws2, PosArg (boxValueExpr env e e1) p1)
boxingTupleArgs env (PosStar e)     = do (ws1,e1) <- boxing env e
                                         return (ws1, PosStar e1)
boxingTupleArgs _ PosNil            = return (HashSet.empty, PosNil)

boxValueExpr env e e1
  | Box{} <- e1                      = e1
  | boxedResultExpr env e            = e1
boxValueExpr env (Call _ f _ KwdNil) e1
  | callReturnsMsg env f              = e1
boxValueExpr env (Paren _ e) e1       = boxValueExpr env e e1
boxValueExpr env e e1
  | Just rt <- exprUnboxedRep env e
                                      = Box rt e1
  | otherwise                        = e1

instance Boxing OpArg where
    boxing env (OpArg op e)         = do (ws1,e1) <- boxing env e
                                         return (ws1, OpArg op e1)

instance Boxing Stmt where
    boxing env (Expr l e)           = do (ws1,e1) <- boxing env e
                                         return (ws1, Expr l e1)
    boxing env (Assign l [pt@(PVar _ _ Nothing)] e@(Call _ (Dot _ (Var _ (NoQ w)) attr) p KwdNil))  -- (re)introduce augmented arithmetic operator for unboxable types; Assign case
      | isWitness w && attr `elem` augopKWs && t /= tFixed8 && isUnboxable t
                                    = do (ws, p') <- boxing env p
                                         let [x1,x2] = posargs p'
                                         return (ws, AugAssign l (unbox t x1) op (unbox t x2))
          where t                      = typeOf env e
                op                     = bin2Aug attr

    boxing env (Assign l [p@(PVar _ n (Just t))] e)
                                    = do (ws1,p') <- boxing env p
                                         (ws2, e') <- boxing env e
                                         return (HashSet.union ws1 ws2, Assign l [pvar p'] (staticWitnessRHS env n (fixassign env (asUnboxedRep t) e')))
      where pvar (PVar l n _)       = PVar l n (Just (asUnboxedRep t))
            pvar p                  = p
    boxing env s@(Assign l [pt@(PVar _ n Nothing)] e)
                                   = do (ws1,pt1) <- boxing env pt
                                        (ws2,e2) <- boxing env e
                                        return (HashSet.union ws1 ws2,Assign l [pt1] (staticWitnessRHS env n (fixassign env t e2)))
             where t               = assignTargetType env s n e


    boxing env (MutAssign l tg e@(Call _ (Dot _ (Var _ (NoQ w)) attr) p KwdNil))  -- (re)introduce augmented arithmetic operator for unboxable types; MutAssign case
      | isWitness w && attr `elem` augopKWs && t /= tFixed8 && isUnboxable t
                                    = do let [x1,x2] = posargs p
                                         (ws, x2') <- boxing env x2
                                         if unboxedAugTarget env tg
                                           -- target physically stores an unboxed value: do a raw
                                           -- in-place augmented assignment.
                                           then return (ws, AugAssign l x1 op (unbox t x2'))
                                           -- target physically stores a boxed value (e.g. a generic
                                           -- $Cell cell holding an unboxable element): keep the
                                           -- arithmetic unboxed but box the result for the store,
                                           -- rather than doing raw arithmetic on the boxed slot.
                                           else return (ws, MutAssign l tg (Box t (Paren NoLoc (BinOp NoLoc (unbox t x1) binop (unbox t x2')))))
          where t                   = typeOf env e
                op                  = bin2Aug attr
                binop               = bin2Binary (incr2bin attr)
    boxing env (MutAssign l tg e)   = do (ws0,tg1) <- boxingTarget env tg
                                         (ws1,e1) <- boxing env e
                                         return (HashSet.union ws0 ws1, MutAssign l tg1 (staticWitnessTargetRHS env tg (fixassign env t e1)))
          where t                   = targetType env tg
    boxing env (Pass l)             = return (HashSet.empty, Pass l)
    boxing env (Delete l t)         = return (HashSet.empty, Delete l t)
    boxing env (Return l (Just e))  = do (ws1,e1) <- boxing env e
                                         case getReturnType env of
                                           Just rt -> return (ws1, Return l (Just (fixreturn env rt e e1)))
                                           Nothing -> return (ws1, Return l (Just (fixreturnUnknown env e e1)))
    boxing env (Return l Nothing)   = return (HashSet.empty, Return l Nothing)
    boxing env (Break l)            = return (HashSet.empty, Break l)
    boxing env (Continue l)         = return (HashSet.empty, Continue l)
    boxing env (If l bs ss)         = do (ws1,bs1) <- boxing env bs
                                         (ws2,ss1) <- boxing env ss
                                         return (HashSet.union ws1 ws2,If l bs1 ss1)
    boxing env (While l e ss els)   = do (ws1,e1) <- boxing env e
                                         (ws2,ss1) <- boxing env ss
                                         (ws3,els1) <- boxing env els
                                         return (HashSet.unions [ws1, ws2, ws3], While l e1 ss1 els1)
    boxing env s@(Signature l ns sc d) = return (HashSet.empty, s)
    boxing env g@(Decl l ds)        = do (ws1, ds1) <- boxing env1 ds
                                         return (ws1, Decl l ds1)
      where te                      = envOf g
            env1                    = define te env
    boxing env s                    = error ("Unhandled boxing " ++show s)
 
instance Boxing Decl where
    boxing env (Class l n q cs ss fin ddoc)
                                    = do (ws1, ss1) <- boxing env2 ss'
                                         return (ws1, Class l n q cs ss1 fin ddoc)
        where ss'                   = vsubst [(tvSelf, tCon c)] ss
              c                     = TC (NoQ n) (map tVar $ qbound q)
              env1                  = defineTVars q env
              env2                  = Acton.Boxing.setInClass (Just(c,findAttrSchemas env1 (NoQ n))) env1
    boxing env f@(Def l n q p KwdNIL t ss dec fx ddoc)
                                    = do (ws2,ss') <- boxing env1 (copies ++ ss)
                                         return (ws2, Def l n q pDone KwdNIL (Just t') ss' dec fx ddoc)
      where ft                      = tFun fx (prowOf p) kwdNil (fromJust t)
            (pFinal, t0@(TFun _ _ _ _ t'))
                                    = case getInClass env of
                                          Just(tc,_)
                                            | dec == Static -> (fixpars p r, mt)
                                            | otherwise     -> (keepSelf p r, mt)
                                             where mt@(TFun _ _ r _ _) = rtypeOf env tc n
                                          Nothing -> (fixpars p r, mt)
                                             where mt@(TFun _ _ r _ _) = maybe (matchTypes ft ft) (matchTypes ft) (generalType env n)
            keepSelf (PosPar a b c p') r
                                    = PosPar a b c (fixpars p' r)
            keepSelf p r            = fixpars p r
            bps                     = if isJust (getInClass env) then boxedPars pFinal else []
            -- A boxed parameter the body assigns is renamed aside and copied
            -- into an ordinary raw local up front, so stores follow the
            -- standard raw convention and the caller's box is never written.
            rebound                 = [ pn | (pn, _) <- bps, pn `elem` assigned ss ]
            pDone                   = renamePars rebound pFinal
            copies                  = [ sAssign (pVar pn pt) (eVar (boxedPar pn)) | (pn, pt) <- bps, pn `elem` rebound ]
            te                      = envOf pDone
            env1                    = setBoxedParams (map fst (boxedPars pDone)) $ setReturnType (Just t') $ setInAction (fx == fxAction) $ define te env
    boxing env d@Typedef{}          = return (HashSet.empty, d)
  
instance Boxing Branch where
    boxing env (Branch e ss)       = do (ws1,e') <- boxing env e
                                        (ws2,ss') <- boxing env ss
                                        return (HashSet.union ws1 ws2, Branch e' ss')

instance Boxing PosPar where
    boxing env (PosPar n (Just t) e p)
                                   = do (ws1, e1) <- boxing env e
                                        (ws2, p2) <- boxing env p
                                        return (HashSet.union ws1 ws2, PosPar n (Just t) e1 p2) -- keep boxed if has default value (if isUnboxable t then maybe Nothing (Just . unbox t) e1 else e1)  p2)
    boxing env (PosSTAR n t)       = return (HashSet.empty, PosSTAR n t)
    boxing env PosNIL              = return (HashSet.empty,PosNIL)


instance Boxing PosArg where
    boxing env (PosArg e p)        = do (ws1,e1) <- boxing env e
                                        (ws2,p1) <- boxing env p
                                        return (HashSet.union ws1 ws2, PosArg e1 p1)
      where t                      = typeOf env e
    boxing env (PosStar e)         = do (ws1,e1) <- boxing env e
                                        return (ws1, PosStar e1)
    boxing env PosNil              = return (HashSet.empty,PosNil)

instance Boxing Elem where
    boxing env (Elem e)            = do (ws1,e1) <- boxing env e
                                        return (ws1, Elem (boxValueExpr env e e1))
    boxing env (Star e)            = do (ws1,e1) <- boxing env e
                                        return (ws1, Star e1)

instance Boxing Assoc where
    boxing env (Assoc k v)         = do (ws1,k1) <- boxing env k
                                        (ws2,v1) <- boxing env v
                                        return (HashSet.union ws1 ws2, Assoc (boxValueExpr env k k1) (boxValueExpr env v v1))
    boxing env (StarStar e)        = do (ws1,e1) <- boxing env e
                                        return (ws1, StarStar e1)

instance Boxing Pattern where
    boxing env v@(PVar l n mbt)    = return (HashSet.empty,v)
    
bin2Binary kw
   | kw == addKW                   = Plus
   | kw == subKW                   = Minus
   | kw == mulKW                   = Mult
   | kw == powKW                   = Pow
   | kw == truedivKW               = Div
   | kw == modKW                   = Mod
   | kw == floordivKW              = EuDiv
   | kw == lshiftKW                = ShiftL
   | kw == rshiftKW                = ShiftR
   | kw == orKW                    = BOr
   | kw == xorKW                   = BXor
   | kw == andKW                   = BAnd

un2Unary kw
   | kw == posKW                   = UPlus
   | kw == negKW                   = UMinus
   | kw == invertKW                = BNot

cmp2Comparison kw
   | kw == eqKW                    = Eq
   | kw == neKW                    = NEq
   | kw == ltKW                    = Lt
   | kw == leKW                    = LE
   | kw == gtKW                    = Gt
   | kw == geKW                    = GE
   | kw == isKW                    = Is
   | kw == isnotKW                 = IsNot


bin2Aug kw
   | kw == iaddKW                  = PlusA
   | kw == isubKW                  = MinusA
   | kw == imulKW                  = MultA
   | kw == ipowKW                  = PowA
   | kw == itruedivKW              = DivA
   | kw == imodKW                  = ModA
   | kw == ifloordivKW             = EuDivA
   | kw == ilshiftKW               = ShiftLA
   | kw == irshiftKW               = ShiftRA
   | kw == iorKW                   = BOrA
   | kw == ixorKW                  = BXorA
   | kw == iandKW                  = BAndA

-- Map an augmented-assignment witness keyword to its plain binary counterpart.
incr2bin kw
   | kw == iaddKW                  = addKW
   | kw == isubKW                  = subKW
   | kw == imulKW                  = mulKW
   | kw == ipowKW                  = powKW
   | kw == itruedivKW              = truedivKW
   | kw == imodKW                  = modKW
   | kw == ifloordivKW             = floordivKW
   | kw == ilshiftKW               = lshiftKW
   | kw == irshiftKW               = rshiftKW
   | kw == iorKW                   = orKW
   | kw == ixorKW                  = xorKW
   | kw == iandKW                  = andKW
