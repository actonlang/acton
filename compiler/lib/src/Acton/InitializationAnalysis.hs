{-# LANGUAGE FlexibleInstances, TypeFamilies #-}
-- Copyright (C) 2026 Data Ductus AB
module Acton.InitializationAnalysis (Safety(..), analyzeModule, analyzeModules) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, forM_, unless, void, when)
import Control.Monad.State.Strict (StateT, evalStateT, gets, modify')
import Control.Monad.Writer.Strict (Writer, execWriter, tell)
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Acton.Syntax hiding (body)
import Utils (SrcLoc(..))
import Acton.Names (assigned, bound, free, isInternal, isWitness)
import qualified Acton.Names as Names
import Acton.Prim (primCAST, primWRAP)
import Acton.Builtin (cActor, initKW, selfKW)

-- Collect constructors, traverse their initialization code to generate safety
-- dependencies, then propagate unsafety to a fixpoint. A cycle-safe parameter
-- may be stored or forwarded to another cycle-safe parameter, but not inspected
-- during construction. Method bodies are deferred and are not traversed.
data Safety = Safety
    { parameterSafety :: M.Map QName [(Name, Bool)]
    , selfSafety :: M.Map QName Bool
    } deriving (Eq, Show)

-- The first QName identifies the constructor being checked. Local also records
-- the declaring constructor, keeping inherited parameters private. Fields share
-- the receiver across all its ancestor initializers. Temporary identifies a
-- lexical let binding, whose generated name may be reused elsewhere.
data Variable = Local QName QName Name | Temporary QName Int Name | Field QName Name | Self QName deriving (Eq, Ord)

-- State tracks initialized fields and parameter shadowing in statement order;
-- the writer accumulates dependencies for the separate fixpoint calculation.
data AnalysisState = AnalysisState { initialized :: S.Set Variable, nextScope :: Int }
type Analysis = StateT AnalysisState (Writer [Rule])

-- Needs v w means v is safe only if w is safe. Bad v makes v unsafe directly.
data Rule = Bad Variable | Needs Variable Variable

data Parameter = Parameter { pname :: Name, positional :: Bool, variadic :: Bool }

data Constructor = Constructor
    { cname :: QName, actor :: Bool, parameters :: [Parameter], receiver :: Name
    , body :: Suite, methods :: S.Set Name, resolve :: QName -> QName
    , qualifiers :: S.Set ModName, unavailable :: Bool, sourceInitializer :: Bool
    , parent :: Maybe TCon, initializer :: Maybe Expr
    }

analyzeModule :: Module -> Safety
analyzeModule m = analyzeModules [(m,id)]

analyzeModules :: [(Module, QName -> QName)] -> Safety
analyzeModules inputs = Safety (M.map result cs)
    (M.map (\c -> S.notMember (Self $ cname c) unsafe) $ M.filter (\c -> (actor c || sourceInitializer c) && not (unavailable c)) cs)
  where
    cs = M.map unique $ M.fromListWith (++)
        [(cname c,[c]) | (m,r) <- inputs, c <- collect m r (mbody m)]
    unique [c] = c
    unique (c:_) = c { unavailable = True }
    unique [] = error "empty constructor group"
    rules = concatMap (constraints cs) (M.elems cs)
    -- Propagate each unsafe use back through aliases and argument forwarding.
    unsafe = fix (S.fromList [v | Bad v <- rules])
    fix bad = let next = S.union bad $ S.fromList [v | Needs v w <- rules, S.member w bad]
              in if next == bad then bad else fix next
    result c = [(pname p, S.notMember (variable c $ pname p) unsafe)
               | p <- parameters c, not (isWitness $ pname p)]

variable c n = Local (cname c) (cname c) n

require :: S.Set Variable -> Variable -> Analysis ()
require vs target = tell [Needs v target | v <- S.toList vs]

reject :: S.Set Variable -> Analysis ()
reject vs = tell [Bad v | v <- S.toList vs]

collect m r = concatMap declaration . concatMap flatten
  where
    flatten (Decl _ ds) = ds
    flatten s = concat [concatMap flatten b | b <- suites s]
    declaration d@Actor{actorParams=ActorParams _ p k} = [make True d (params p k) selfKW (dbody d) False True]
    declaration d@Class{} = case [f | Decl _ ds <- dbody d, f@Def{} <- ds, nstr (dname f) == nstr initKW] of
      [f] -> let ps = params (pos f) (kwd f)
                 self = case filter (not . isWitness . pname) ps of p:_ -> pname p; _ -> selfKW
             in [make False d (filter ((/=self) . pname) ps) self (dbody f) False (dloc f /= NoLoc)]
      _ -> [make False d [] selfKW [] True False]
    declaration _ = []
    make a d ps self b missing source = Constructor (GName (modname m) (dname d)) a ps self b
        (S.fromList $ declared (dbody d) ++ declared b) r
        (S.fromList [fromMaybe mn alias | Import _ ms <- imps m, ModuleItem mn alias <- ms])
        (missing || any native b) source
        (if a then case bounds d of c:_ -> Just c; _ -> Just cActor else Nothing)
        (if a then actorInit d else Nothing)
    -- Unlike isNotImpl, this excludes nested methods and parenthesized values.
    native (Expr _ NotImplemented{}) = True
    native (Assign _ _ NotImplemented{}) = True
    native _ = False

params ps ks = pp ps ++ kp ks
  where
    pp (PosPar n _ _ rest) = Parameter n True False : pp rest
    pp (PosSTAR n _) = [Parameter n True True]
    pp PosNIL = []
    kp (KwdPar n _ _ rest) = Parameter n False False : kp rest
    kp (KwdSTAR n _) = [Parameter n False True]
    kp KwdNIL = []

declared = concatMap names
  where
    names s@Decl{} = Names.methods [s]
    names (Signature _ ns sc dec) | dec /= Property, TFun{} <- sctype sc = ns
    names s = concatMap declared (suites s)
suites s = case s of
    If _ bs es -> [b | Branch _ b <- bs] ++ [es]
    While _ _ b es -> [b,es]
    For _ _ _ b es -> [b,es]
    Try _ b hs es fin -> b : [x | Handler _ x <- hs] ++ [es,fin]
    With _ _ b -> [b]
    Data _ _ b -> [b]
    _ -> []

canonical c q = case resolve c q of
    NoQ n -> GName (mname $ cname c) n
    QName m n -> GName m n
    q' -> q'

base cs c = parent c >>= (\p -> M.lookup (canonical c $ tcname p) cs)
lineage cs = go S.empty
  where go seen c
          | S.member (cname c) seen = []
          | otherwise = c : maybe [] (go $ S.insert (cname c) seen) (base cs c)

constraints :: M.Map QName Constructor -> Constructor -> [Rule]
constraints cs c = execWriter $ evalStateT (analyze (analysisEnv cs (cname c) S.empty c) c) (AnalysisState S.empty 0)

-- context stays fixed for the whole construction; current changes as we enter
-- ancestors. This separates a child's safety results from its parent's results.
data Env = Env
    { constructors :: M.Map QName Constructor, context :: QName, seen :: S.Set QName, current :: Constructor
    , methodNames :: S.Set Name, fieldNames :: S.Set Name, parameterNames :: S.Set Name, localNames :: S.Set Name
    , temporaries :: M.Map Name Variable, superTarget :: Maybe Name
    }

analysisEnv cs context seen c = Env cs context seen c methodNames fieldNames parameterNames localNames M.empty target
  where
    family = lineage cs c
    methodNames = S.unions (map methods family)
    fieldNames = S.filter (not . isInternal) (S.unions [S.fromList $ assigned $ body a | a <- family]) `S.difference` methodNames
    parameterNames = S.fromList (map pname $ parameters c)
    localNames = S.union parameterNames (S.fromList $ assigned $ body c)
    (target,_) = superclassInitializer c

-- Keep the selected superclass target distinct from constructor calls in
-- its arguments, including nested calls to the very same constructor.
superclassInitializer c = case initializer c of
    Just (Let _ [Assign _ [PVar _ n _] _] e) -> (Just n,Just e)
    Just (Call l _ ps ks) -> (Just marker,Just $ Call l (Var l $ NoQ marker) ps ks)
    e -> (Nothing,e)
  where marker = Derived (noq $ cname c) (name "base_initializer")

-- Expressions return the variables whose values may flow into their result.
-- Other constructs only record dependencies and update initialization state.
class Analyze a where
    type Result a
    analyze :: Env -> a -> Analysis (Result a)

instance Analyze Constructor where
    type Result Constructor = ()
    analyze env c = do
        forM_ (parameters c) $ \p -> require (S.singleton $ local env $ pname p) (self env)
        if unavailable c || S.member (cname c) (seen env) then reject (S.singleton $ self env) else do
            -- Arguments are evaluated before any inherited fields are initialized.
            mapM_ (void . analyze env) initialization
            forM_ (parent c) $ \p ->
                unless (canonical c (tcname p) == tcname cActor) $
                    case base cs c of
                        Just ancestor -> analyze (analysisEnv cs (context env) (S.insert (cname c) $ seen env) ancestor) ancestor
                        Nothing -> reject (S.singleton $ self env)
            analyze env (body c)
      where cs = constructors env
            (_,initialization) = superclassInitializer c

instance Analyze Suite where
    type Result Suite = ()
    analyze env = mapM_ (analyze env)

instance Analyze Stmt where
    type Result Stmt = ()
    analyze env s = case s of
      Assign _ ps e -> analyze env e >>= \vs -> mapM_ (bind env vs) ps
      VarAssign _ ps e -> analyze env e >>= \vs -> mapM_ (bind env vs) ps
      MutAssign _ (Dot _ target n) e | own env target -> do
        vs <- analyze env e
        require vs (Field (context env) n)
        initialize (S.singleton $ Field (context env) n)
      MutAssign _ t e -> inspect env [t,e]
      AugAssign _ t _ e -> inspect env [t,e]
      Expr _ e -> void $ analyze env e
      If _ bs es -> mapM_ (analyze env) bs >> analyze env es
      While _ e b es -> inspect env [e] >> analyze env (b++es)
      For _ p e b es -> do vs <- analyze env e; reject vs; bind env vs p; analyze env (b++es)
      With _ ws b -> mapM_ (analyze env) ws >> analyze env b
      Try _ b hs es fin -> analyze env b >> mapM_ (analyze env) hs >> analyze env (es++fin)
      Assert _ e me -> inspect env (e:maybe [] (:[]) me)
      Return _ me -> inspect env (maybe [] (:[]) me)
      Delete _ e -> inspect env [e]
      After _ _ delay e -> inspect env [delay,e]
      Data _ p b -> mapM_ (bind env S.empty) p >> analyze env b
      _ -> return ()

instance Analyze Branch where
    type Result Branch = ()
    analyze env (Branch e b) = inspect env [e] >> analyze env b

instance Analyze Handler where
    type Result Handler = ()
    analyze env (Handler _ b) = analyze env b

instance Analyze WithItem where
    type Result WithItem = ()
    analyze env (WithItem e p) = do vs <- analyze env e; reject vs; mapM_ (bind env vs) p

instance Analyze Expr where
    type Result Expr = S.Set Variable
    analyze env original = case transparent original of
      Var _ (NoQ n) -> do
        initialized <- gets initialized
        let vs = refs env initialized n
        when (S.member (Field (context env) n) vs) (available env n)
        return vs
      Dot _ target n | own env target -> do
        unless (S.member n $ methodNames env) (available env n)
        return $ S.singleton $ if S.member n (methodNames env) then self env else Field (context env) n
      Dot _ target n | Just (ancestor,False) <- lookupCtor env target,
                       actor ancestor, S.member n (S.unions $ map methods $ lineage (constructors env) ancestor) ->
        return $ S.singleton $ self env
      Call _ (TApp _ f _) ps ks -> analyze env (Call (eloc original) f ps ks)
      Call _ f ps ks
        | Var _ q <- transparent f, q `elem` [primCAST,primWRAP] -> gather env (arguments ps ks)
        | Just (target,super) <- lookupCtor env f -> do
            let star = [p | p <- parameters target, positional p, variadic p]
                fixed = [p | p <- parameters target, not (variadic p), null star || positional p]
                kwstar = [p | p <- parameters target, not (positional p), variadic p]
                at i = if i < length fixed then Just (fixed !! i) else listToMaybe star
                named n = listToMaybe [p | p <- parameters target, pname p == n, not (variadic p)] <|> listToMaybe kwstar
                forward (arg,mp) = do
                    vs <- analyze env arg
                    let parameter p = if super then Local (context env) (cname target) (pname p) else variable target (pname p)
                    maybe (reject vs) (require vs . parameter) mp
                    return vs
            vs <- mapM forward (zipWith (\i e -> (e,at i)) [0..] (fst $ splitPosArgs ps) ++ [(e,named n) | (n,e) <- kwdargs ks])
            inspect env (expanded ps ks)
            return $ S.unions vs
      Lambda _ ps ks e _ -> do
        initialized <- gets initialized
        let ns = S.fromList (free e) `S.difference` S.fromList (bound (ps,ks))
            captured = S.unions [refs env initialized n | n <- S.toList ns]
            capturesSelf = actor (current env) && not (S.null $ ns `S.intersection` (S.unions [localNames env,fieldNames env,methodNames env] `S.difference` M.keysSet (temporaries env)))
        defaults <- gather env (map snd $ parameterDefaults ps ks)
        return $ S.union defaults (if capturesSelf then S.insert (self env) captured else captured)
      Tuple _ ps ks -> inspect env (expanded ps ks) >> gather env (arguments ps ks)
      Cond _ x test y -> do
        inspect env [test]
        vs <- mapM (\e -> do v <- analyze env e; if alias env e then reject v else return (); return v) [x,y]
        return $ S.unions vs
      Let _ ss e -> do
        -- Type inference reuses temporary names in separate let expressions.
        -- Keep their binding identities distinct, including in deferred rules.
        scope <- gets nextScope
        modify' (\s -> s { nextScope = scope + 1 })
        let statement env s = do
                let bindings = M.fromList [(n, Temporary (context env) scope n) | n <- bound s]
                    scoped = env { temporaries = M.union bindings (temporaries env) }
                    assign ps rhs = analyze env rhs >>= \vs -> mapM_ (bind scoped vs) ps
                -- An initializer still sees any outer binding of its name.
                case s of
                    Assign _ ps rhs -> assign ps rhs
                    VarAssign _ ps rhs -> assign ps rhs
                    _ -> analyze scoped s
                return scoped
        scoped <- foldM statement env ss
        analyze scoped e
      e -> do vs <- gather env (children e); reject vs; return vs

local env = Local (context env) (cname $ current env)

self env = Self (context env)

refs env initialized n
  | Just v <- M.lookup n (temporaries env) = S.singleton v
  | n == receiver (current env) = S.singleton (self env)
  | isInternal n = S.singleton (local env n)
  | not (actor $ current env) = if S.member n (localNames env) then S.singleton (local env n) else S.empty
  | S.member n (parameterNames env) && S.notMember (local env n) initialized = S.singleton (local env n)
  | S.member n (methodNames env) = S.singleton (self env)
  | S.member n (fieldNames env) = S.singleton (Field (context env) n)
  | otherwise = S.empty

available env n = when (actor (current env) && not (isInternal n)) $ do
    initialized <- gets initialized
    unless (S.member (Field (context env) n) initialized) (reject $ S.singleton $ self env)

own env e = isVar (transparent e) == Just (receiver $ current env)

lookupCtor env e = case transparent e of
    Var _ (NoQ n) | M.member n (temporaries env) -> Nothing
    Var _ (NoQ n) | Just n == superTarget env -> (\a -> (a,True)) <$> base cs c
    Var _ (NoQ n) | n == receiver c || S.member n (S.unions [localNames env,fieldNames env,methodNames env]) -> Nothing
    Var _ q -> (\a -> (a,False)) <$> M.lookup (canonical c q) cs
    Dot _ base n | Just ns@(first:_) <- dotChain base, S.member (ModName ns) (qualifiers c),
                   S.notMember first (localNames env), M.notMember first (temporaries env) ->
                     (\a -> (a,False)) <$> M.lookup (canonical c $ QName (ModName ns) n) cs
    _ -> Nothing
  where cs = constructors env
        c = current env

inspect env es = gather env es >>= reject

gather env es = S.unions <$> mapM (analyze env) es

binding env n = fromMaybe fallback (M.lookup n $ temporaries env)
  where fallback = if actor (current env) && not (isInternal n) then Field (context env) n else local env n
-- A binding also shadows any same-named parameter in the current constructor.

declare :: Env -> Name -> Analysis ()
declare env n = initialize $ S.fromList $
    binding env n : [local env n | M.notMember n (temporaries env)]

initialize :: S.Set Variable -> Analysis ()
initialize vs = modify' (\s -> s { initialized = S.union vs (initialized s) })

bind env vs (PVar _ n _) = require vs (binding env n) >> declare env n
bind env vs (PParen _ p) = bind env vs p
bind env vs p = reject vs >> forM_ (bound p) (\n -> require vs (binding env n) >> declare env n)

alias env e = case transparent e of Var{} -> True; Dot _ target _ -> own env target; _ -> False

transparent (TApp _ e _) = transparent e
transparent (Paren _ e) = transparent e
transparent (Box _ e) = transparent e
transparent (UnBox _ e) = transparent e
transparent e = e

expanded ps ks = catMaybes [snd $ splitPosArgs ps, snd $ splitKwdArgs ks]

arguments ps ks = fst (splitPosArgs ps) ++ map snd (kwdargs ks) ++ expanded ps ks

children e = case e of
    Raise _ x _ -> [x]
    Call _ f ps ks -> f : arguments ps ks
    Async _ x -> [x]
    Await _ x -> [x]
    Index _ x i -> [x,i]
    Slice _ x (Sliz _ a b c) -> x : mapMaybe id [a,b,c]
    IsInstance _ x _ -> [x]
    BinOp _ x _ y -> [x,y]
    CompOp _ x ops -> x : [y | OpArg _ y <- ops]
    UnOp _ _ x -> [x]
    Dot _ x _ -> [x]
    Rest _ x _ -> [x]
    DotI _ x _ -> [x]
    RestI _ x _ -> [x]
    Opt _ x _ -> [x]
    OptChain _ x -> [x]
    Yield _ me -> maybe [] (:[]) me
    YieldFrom _ x -> [x]
    List _ es -> concatMap elemExprs es
    Set _ es -> concatMap elemExprs es
    Dict _ as -> concatMap assocExprs as
    ListComp _ el comp -> elemExprs el ++ compExprs comp
    SetComp _ el comp -> elemExprs el ++ compExprs comp
    DictComp _ a comp -> assocExprs a ++ compExprs comp
    GeneratorExpr _ el comp -> elemExprs el ++ compExprs comp
    _ -> []
  where
    elemExprs (Elem x) = [x]
    elemExprs (Star x) = [x]
    assocExprs (Assoc k v) = [k,v]
    assocExprs (StarStar x) = [x]
    compExprs NoComp = []
    compExprs (CompFor _ _ x rest) = x : compExprs rest
    compExprs (CompIf _ x rest) = x : compExprs rest
