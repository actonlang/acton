-- Numeric specialisation of lifted definitions. Only the generic entry point
-- is visible to callers. Its witnesses select a private worker, or the
-- original body if any of the witnesses differs.
module Acton.Specialise (specialise, Plans, Entry(..), WorkerCall(..)) where

import Acton.Builtin
import qualified Acton.Boxing as Boxing
import Acton.Env (Env0)
import Acton.LoopOpt (isNormalizedForIterator)
import Acton.Names (assigned, isWitness)
import Acton.Subst (vsubst)
import Acton.Syntax
import Acton.Transform (termsubst)
import Control.Monad (guard)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)

-- Construct the calling convention at the same time as the worker. CodeGen
-- never infers it from a name or from the already boxed parameter types.
type Plans = Map.Map Name Entry
data Entry = PrivateWorker | Dispatch [WorkerCall]
data WorkerCall = WorkerCall
    { targetName :: Name
    , checks :: [(Name, QName)]
    , arguments :: [(Name, Maybe Type)] -- unbox only element arguments
    , boxResult :: Maybe Type
    }

specialise :: Env0 -> Module -> (Module, Plans)
specialise env m = (m{mbody = concatMap fst expanded}, Map.fromList (concatMap snd expanded))
  where
    expanded = map expand (mbody m)
    expand (Decl l ds) = ([Decl l (concatMap fst defs)], concatMap snd defs)
      where defs = map workers ds
    expand s = ([s], [])

    workers f = case candidate f of
        Nothing -> ([f], [])
        Just (a,ps,result) ->
            let variants = mapMaybe (worker env f a ps result) [(tFloat, stride), (tInt, 2 * stride)]
            in case unzip variants of
                ([],_) -> ([f], [])
                (ds,calls) -> (ds ++ [f], (dname f, Dispatch calls) : [(dname d, PrivateWorker) | d <- ds])

    -- Other locals are scoped to a definition. LoopOpt and ZigGen key their
    -- plans by iterator across the entire module, including class methods.
    -- Reserve a disjoint range for each copy of the original namespace.
    stride = 1 + maximum (0 : iterIds (mbody m))
    iterIds ss = concat [ids d | Decl _ ds <- ss, d <- ds]
    ids Class{dbody=b} = iterIds b
    ids Def{dbody=b} = [i | n@(Internal _ _ i) <- assigned b, isNormalizedForIterator n]
    ids _ = []

-- One element type, any number of length variables. Leave methods, lifted
-- closures, actions and non-standard parameter lists alone.
candidate :: Decl -> Maybe (TVar, [(Name, Type)], Type)
candidate Def{dname=Name{}, qbinds=qs, pos=p, kwd=KwdNIL, ann=Just result,
              dbody=b, deco=NoDec, dfx=fx} = do
    guard (fx == fxPure || fx == fxMut)
    [a] <- pure [v | QBind v _ <- qs, tvkind v /= KLength]
    guard (tvkind a == KType && any loop b && any (indexes (tVar a)) b)
    ps <- params p
    let writes = assigned b
    guard (all (\(n,_) -> not (isWitness n) || n `notElem` writes) ps)
    return (a,ps,result)
  where
    params PosNIL = Just []
    params (PosPar n (Just t) Nothing rest) = ((n,t):) <$> params rest
    params _ = Nothing
    loop While{} = True
    loop _ = False
    indexes a (Assign _ [PVar _ w (Just (TCon _ (TC q [_,_,item])))] _) =
        isWitness w && q `elem` [qnIIndexed, qnMutIndexed] && item == a
    indexes _ _ = False
candidate _ = Nothing

worker :: Env0 -> Decl -> TVar -> [(Name,Type)] -> Type -> (Type,Int) -> Maybe (Decl,WorkerCall)
worker env f a ps result (ty,offset) = do
    let ws = [(n,t) | (n,t) <- ps, protocolParam n t]
        args = [(n,t) | (n,t) <- ps, not (protocolParam n t)]
        arithmetic = [n | (n,t) <- ws, t == plus || t == times]
    guard (element `elem` map snd ws && not (null arithmetic))
    guard (all supported (result : map snd args))
    bindings <- mapM resolve ws
    let target = Internal BoxPass (packText (nstr scalar ++ "_worker_" ++ nstr (dname f))) 0
        plan = WorkerCall target [(n,q) | (n,_,q) <- bindings]
                        [(n,convert t) | (n,t) <- args] (convert result)
        bind (n,t,q) = sAssign (pVar n (vsubst sub t)) (eCallV q [])
        body = cloneBody ty arithmetic offset (vsubst sub (dbody f))
        def = f{dname=target, qbinds=[q | q@(QBind v _) <- qbinds f, v /= a],
                pos=pospar (vsubst sub args), ann=Just (vsubst sub result),
                dbody=map bind bindings ++ body, ddoc=Nothing}
    return (def,plan)
  where
    av = tVar a
    sub = [(a,ty)]
    -- Length witnesses are ordinary integer arguments after lifting.
    protocolParam n t = isWitness n && t /= tInt
    convert t | t == av = Just ty
              | otherwise = Nothing
    -- Other parameters must retain their representation after substitution.
    -- In particular FixedArray[8,A] can change its calling convention.
    supported t | t == av || t == tNone || t == tInt = True
    supported t@TCon{} = not (Boxing.isUnboxable t || Boxing.isUnboxable (vsubst sub t))
    supported _ = False

    (scalar,number) = if ty == tFloat then (nFloat,nRealFloat) else (nInt,nIntegral)
    element = tCon (TC qnArrayElement [av])
    plus = tCon (TC qnPlus [av])
    times = tCon (TC qnTimes [av,av])
    -- These are the canonical builtin implementations. Check the same
    -- static object we bind in the worker, including inherited operations.
    resolve (n,t) = do
        cls <- lookup t [(element,nArrayElement), (plus,number), (times,number),
                         (tCon (TC qnEq [av]),nOrd)]
        let q = gBuiltin (Derived cls scalar)
        sw <- Boxing.staticWitnessOf (Boxing.boxEnv env) (eCallV q [])
        guard (Boxing.swObjectName sw == q && null (Boxing.swObjectPath sw))
        return (n,t,q)

-- After lifting, for loops are assignments and while/if suites. Rename
-- iterator uses and bindings together. A guarded builtin arithmetic witness
-- also gives us the literal zero needed by the ordinary reduction analysis.
cloneBody :: Type -> [Name] -> Int -> Suite -> Suite
cloneBody ty arithmetic offset body = map rewrite (termsubst aliases body)
  where
    aliases = [(v,eVar (fresh v)) | v <- assigned body, isNormalizedForIterator v]
    fresh n@(Internal pass tag i) | isNormalizedForIterator n = Internal pass tag (i + offset)
    fresh n = n
    patternName (PVar l n t) = PVar l (fresh n) t
    patternName p = p
    rewrite (Assign l ps e) = Assign l (map patternName ps) (literal e)
    rewrite (While l test b els) = While l test (map rewrite b) (map rewrite els)
    rewrite (If l bs els) = If l [Branch test (map rewrite b) | Branch test b <- bs] (map rewrite els)
    rewrite s = s
    literal (Call l (Dot _ (Var _ (NoQ w)) attr) PosNil KwdNil)
        | w `elem` arithmetic && attr == zeroKW =
            if ty == tFloat then Float l 0.0 "0.0" else Int l 0 "0"
    literal e = e
