-- Numeric specialisation of lifted definitions. Only the generic entry point
-- is visible to callers. Its witnesses select a private worker, or the
-- original body if any of the witnesses differs.
module Acton.Specialise (specialise, Plans, Entry(..), WorkerCall(..)) where

import Acton.Builtin
import qualified Acton.Boxing as Boxing
import Acton.Env (Env0, unalias)
import Acton.LoopOpt (isNormalizedForIterator)
import Acton.Names (assigned, isWitness, witAttr)
import Acton.Subst (vsubst)
import Acton.Syntax
import Acton.Transform (termsubst)
import Acton.WitnessSharing (walkExpr, walkStmt)
import Control.Monad (foldM, guard, void)
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)

-- Construct the calling convention at the same time as the worker. CodeGen
-- never infers it from a name or from the already boxed parameter types.
type Plans = Map.Map Name Entry
data Entry = PrivateWorker | Dispatch [WorkerCall]
data WorkerCall = WorkerCall
    { targetName :: Name
    , checks :: [(Name, Boxing.StaticWitness)]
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
    guard (tvkind a == KType)
    ps <- params p
    -- Reject unrelated polymorphic functions before walking their bodies.
    guard (any (\(n,t) -> isWitness n && t == tCon (TC qnArrayElement [tVar a])) ps)
    let writes = assigned b
    guard (all (\(n,_) -> not (isWitness n) || n `notElem` writes) ps)
    return (a,ps,result)
  where
    params PosNIL = Just []
    params (PosPar n (Just t) Nothing rest) = ((n,t):) <$> params rest
    params _ = Nothing
candidate _ = Nothing

-- Look for an operation that becomes unboxed in this particular worker.
-- Witness construction alone is not evidence of use. Keep the lifted
-- bindings in scope at each call and stop at the first qualifying use.
usefulLoop :: Env0 -> TVar -> Type -> [(Name,Type)] -> Suite -> Bool
usefulLoop env a ty ws = isLeft . suite False (Map.fromList ws)
  where
    suite repeated scope ss = ss <$ foldM (statement repeated) scope ss
    statement repeated scope s = do
        let once = suite repeated scope
            loop = suite True scope
            test = visit scope
        case s of
            -- Normalizer moves a while's condition and its one-time else
            -- suite into a leading guard. The condition repeats, the exit
            -- suite only repeats if this loop is itself inside another loop.
            While _ (Bool _ True) (If _ [Branch c [Pass _]] exit : body) [] ->
                void (test c) >> void (once exit) >> void (loop body)
            While _ c body exit ->
                void (test c) >> void (loop body) >> void (once exit)
            _ -> void (walkStmt (if repeated then test else pure) once s)
        return $ case s of
            Assign _ [PVar _ w (Just t)] _ | isWitness w -> Map.insert w t scope
            _ -> scope

    visit scope (Call _ (Dot _ (Var _ (NoQ w)) attr) args KwdNil)
        | Just (TCon _ (TC q ts)) <- Map.lookup w scope,
          useful q ts attr (posargs args) = Left ()
    visit scope e = walkExpr (visit scope) e

    av = tVar a
    useful q [t] attr [_,_]
        | t == av, q == qnPlus = attr == addKW || attr == iaddKW
        | t == av, q == qnMinus = attr == subKW || attr == isubKW
        | t == av, q == qnEq = attr == eqKW || attr == neKW
        | t == av, q == qnOrd = attr `elem` [eqKW,neKW,ltKW,leKW,gtKW,geKW]
    useful q [t,u] attr [_,_]
        | q == qnTimes, t == av, u == av = attr `elem` [addKW,iaddKW,mulKW,imulKW]
        | q == qnDiv, t == av, vsubst [(a,ty)] u == tFloat = attr == truedivKW || attr == itruedivKW
    useful q [receiver,_,item] attr args
        | q `elem` [qnIIndexed,qnMutIndexed], item == av =
            let concrete = unalias env (vsubst [(a,ty)] receiver)
            in isJust (Boxing.rawArrayAccessor concrete attr args) ||
               isJust (Boxing.rawMatrixAccessor concrete attr args)
    useful _ _ _ _ = False

worker :: Env0 -> Decl -> TVar -> [(Name,Type)] -> Type -> (Type,Int) -> Maybe (Decl,WorkerCall)
worker env f a ps result (ty,offset) = do
    let ws = [(n,t) | (n,t) <- ps, protocolParam n t]
        args = [(n,t) | (n,t) <- ps, not (protocolParam n t)]
        arithmetic = [n | (n,t) <- ws, t == plus || t == times]
    guard (all supported (result : map snd args))
    guard (usefulLoop env a ty ws (dbody f))
    bindings <- mapM resolve ws
    let target = Internal BoxPass (packText (nstr scalar ++ "_worker_" ++ nstr (dname f))) 0
        plan = WorkerCall target [(n,sw) | (n,_,sw) <- bindings]
                        [(n,convert t) | (n,t) <- args] (convert result)
        bind (n,t,sw) = sAssign (pVar n (vsubst sub t)) (Boxing.staticWitnessExpr sw)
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
    supported t | t `elem` [av,tNone,tInt,tBool,tFloat] = True
    supported t@TCon{} = not (Boxing.isUnboxable t || Boxing.isUnboxable (vsubst sub t))
    supported _ = False

    (scalar,number) = if ty == tFloat then (nFloat,nRealFloat) else (nInt,nIntegral)
    plus = tCon (TC qnPlus [av])
    times = tCon (TC qnTimes [av,av])
    -- Match the complete constraint after substitution, including the
    -- result of division. Both int and float implement Div[float], so
    -- Div[A] admits only the float worker even if indexing alone qualifies.
    concrete q args = tCon (TC q (ty:args))
    minus = concrete qnMinus []
    -- Plus and Times share the numeric witness, as Eq shares Ord. Minus
    -- is a separate witness reached through a field of the numeric one.
    -- Keep that path for both the entry guard and the worker binding.
    witness cls = eCallV (gBuiltin (Derived cls scalar)) []
    box = Boxing.boxEnv env
    resolve (n,t) = do
        let constraint = vsubst sub t
        expr <- lookup constraint
            [ (concrete qnArrayElement [], witness nArrayElement)
            , (concrete qnPlus [], witness number)
            , (concrete qnTimes [ty], witness number)
            , (minus, eDot (witness number) (witAttr qnMinus))
            , (concrete qnDiv [tFloat], witness nDiv)
            , (concrete qnEq [], witness nOrd)
            , (concrete qnOrd [], witness nOrd) ]
        sw <- Boxing.staticWitnessOf box expr
        guard (constraint /= minus || isJust (Boxing.staticWitnessMethodClass box sw subKW))
        return (n,t,sw)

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
