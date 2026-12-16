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
module Acton.Solver where

import Control.Monad
import Control.Monad.Except
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.IntSet as IntSet
import qualified Data.Set as Set
import qualified Data.IntMap.Strict as IntMap
import qualified Control.Exception
import Control.DeepSeq

import Utils
import Pretty
import Acton.Syntax
import Acton.Printer
import Acton.Builtin
import Acton.Names
import Acton.Prim
import Acton.NameInfo
import Acton.Env
import Acton.Subst
import Acton.TypeEnv
import {-# SOURCE #-} Acton.Types (inferDefault)


-- Candidates for effects of functions exposed through an actor interface.
sealedEffects = [fxAction, fxCom, fxPure]

run_new_solver = False

newSimplify env te cs                       = simplifyNew env cs

oldSimplify env te cs                       = simplify env te cs

noSimplify env te cs                        = return (cs, [])


-- Reduce conservatively and remove entailed constraints
simplifyNew                                 :: Env -> Constraints -> TypeM (Constraints,Equations)
simplifyNew env cs                          = do css <- groupCs env cs
                                                 --traceM ("#### SIMPLIFY NEW " ++ prstr (length cs))
                                                 --sequence [ traceM ("## long:\n" ++ render (nest 4 $ vcat $ map pretty cs)) | cs <- css, length cs > 500 ]
                                                 simplifyGroupsNew env css

simplifyGroupsNew env []                    = return ([], [])
simplifyGroupsNew env (cs:css)              = do --traceM ("\n\n######### simplifyNewGroup\n" ++ render (nest 4 $ vcat $ map pretty cs))
                                                 eq1 <- reduce [] cs `catchError` \err -> Control.Exception.throw err
                                                 cs1 <- usubst =<< collectDeferred
                                                 (cs2,eq2) <- simplifyGroupsNew env css
                                                 return (cs1++cs2, eq1++eq2)

-- Reduce conservatively and remove entailed constraints
simplify                                    :: Env -> TEnv -> Constraints -> TypeM (Constraints,Equations)
simplify env te cs                          = do css <- groupCs env cs
                                                 te <- usubst te
                                                 --traceM ("#### SIMPLIFY " ++ prstr (length cs))
                                                 --sequence [ traceM ("## long:\n" ++ render (nest 4 $ vcat $ map pretty cs)) | cs <- css, length cs > 500 ]
                                                 simplifyGroups env te css

simplifyGroups env te []                    = return ([], [])
simplifyGroups env te (cs:css)              = do --traceM ("\n\n######### simplifyGroup\n" ++ render (nest 4 $ vcat $ map pretty cs))
                                                 (cs1,eq1) <- simplify' env te [] cs `catchError` \err -> Control.Exception.throw err
                                                 (cs2,eq2) <- simplifyGroups env te css
                                                 return (cs1++cs2, eq1++eq2)

simplify'                                   :: Env -> TEnv -> Equations -> Constraints -> TypeM (Constraints,Equations)
simplify' env te eq []                      = return ([], eq)
simplify' env te eq cs                      = do eq <- reduce eq cs
                                                 cs <- usubst =<< collectDeferred
                                                 let len = length cs
                                                 --when (len > 0) $ traceM ("## Improving " ++ show len)
                                                 --when (len > 0) $ traceM ("## Improving:\n" ++ render (nest 8 $ vcat $ map pretty cs))
                                                 env <- usubst env      -- Remove....
                                                 te <- usubst te
                                                 improve env te eq cs

quicksimp env eq []                         = return ([], eq)
quicksimp env eq cs                         = do eq1 <- reduce eq cs
                                                 cs1 <- usubst =<< collectDeferred
                                                 return (cs1, eq1)

groupCs env cs                              = do st <- currentState
                                                 mark 1 cs
                                                 m <- foldM group Map.empty cs
                                                 rollbackState st
                                                 let css = Map.elems m
                                                     n = length (concat css)
                                                 --traceM ("#### Grouped " ++ show n ++ " constraints into " ++ show (map length css) ++ " groups")
                                                 return css
  where mark n []                           = return n
        mark n (c : cs)                     = do tvs <- ufree <$> usubst c
                                                 tvs' <- ufree <$> usubst (map tUni $ attrfree c)
                                                 sequence [ unify env (noinfo 1) (newUnivarToken n) (tUni tv) | tv <- nub (tvs++tvs') ]
                                                 mark (n+1) cs
        group m c                           = do tvs <- ufree <$> usubst c
                                                 let tv = case tvs of [] -> tv0; tv:_ -> tv
                                                 return $ Map.insertWith (++) tv [c] m
        attrfree c@(Sel _ _ _ _ n _)        = allConAttrUFree env n
        attrfree c@(Mut _ _ _ n _)          = allConAttrUFree env n
        attrfree _                          = []
        TUni _ tv0                          = newUnivarToken 0


----------------------------------------------------------------------------------------------------------------------
-- solve
----------------------------------------------------------------------------------------------------------------------
-- ###################################################################################################################

data Newrank                                = R_red
                                            | R_pos TUni [Type]
                                            | R_low TUni [Type]
                                            | R_neg TUni [Type]
                                            | R_amb TUni [Type]
                                            | R_var TUni TUni
                                            | R_ret
                                            deriving (Show)

weight R_red{}                              = 0
weight R_pos{}                              = 1
weight R_low{}                              = 2
weight R_neg{}                              = 3
weight R_amb{}                              = 4
weight R_var{}                              = 5
weight R_ret{}                              = 6

instance Eq Newrank where
    a == b                                  = weight a == weight b

instance Ord Newrank where
    a <= b                                  = weight a <= weight b


info0 = noinfo 0


newrank pol (Sub info env _ t1 t2)          = newrank pol (Cast info env t1 t2)
newrank pol (Cast _ env (TUni _ v) (TUni _ v'))
                                            = R_var v v'
newrank pol (Cast _ env t (TUni _ v))
  | pos && not neg                          = R_pos v alts
  | otherwise                               = R_low v alts
  where (pos, neg)                          = (v `elem` fst pol, v `elem` snd pol)
        alts                                = reverse $ allAbove (limitQuant v env) (expanded env t)
newrank pol (Cast _ env (TUni _ v) t)
  | TOpt _ (TUni _ v') <- t                 = R_var v v'
  | neg && pos                              = R_ret
  | neg                                     = R_neg v alts
  | otherwise                               = R_amb v alts
  where (pos, neg)                          = (v `elem` fst pol, v `elem` snd pol)
        alts                                = allBelow (limitQuant v env) (expanded env t)
newrank pol (Proto _ env _ (TUni _ v) p)                                                        -- Proto behaves as an upper type bound
  | isShowRow (tUni v) p                    = R_ret
  | neg && pos                              = R_ret
--  | neg                                     = R_neg v alts                                    -- Later, when protos have become proper types
  | neg || pos                              = R_ret
  | otherwise                               = R_amb v alts
  where (pos, neg)                          = (v `elem` fst pol, v `elem` snd pol)
        alts                                = allBelowProto (limitQuant v env) p
newrank pol (Sel _ env _ (TUni _ v) n _)                                                        -- Sel behaves as an upper type/proto bound
  | neg && pos                              = R_amb v alts
  | neg                                     = R_neg v alts
  | otherwise                               = R_amb v alts
  where (pos, neg)                          = (v `elem` fst pol, v `elem` snd pol)
        alts                                = allClassAttr env_ n ++ allProtoAttr env_ n ++ [wildTuple]
        env_                                = limitQuant v env
newrank pol (Mut _ env (TUni _ v) n _)      = R_amb v alts                                      -- Mut behaves as an upper type bound
  where alts                                = allClassAttr (limitQuant v env) n
newrank pol (Seal _ env (TUni _ v))
  | uvkind v == KFX                         = R_amb v sealedEffects
newrank pol c                               = R_red


newsolve                                    :: Env -> TEnv -> Equations -> Constraints -> TypeM (Equations, Constraints)
newsolve env te eq cs                       = do te <- usubst te
                                                 cs <- usubst cs
                                                 newsolve' env te eq cs

newsolve' env te eq []                      = return (eq, [])                                   -- done
newsolve' env te eq cs                      = do let pol = closePolVars (polvars te) cs
                                                 st <- currentState
                                                 case head $ sort $ map (newrank pol) cs of
                                                    R_red -> do                                 -- reducible
                                                        eq <- reduce eq cs
                                                        cs <- collectDeferred
                                                        newsolve env te eq cs
                                                    R_pos v ts ->                               -- positive lower con
                                                        newtry env st te eq cs v ts
                                                    R_low v ts ->                               -- must-solve lower con
                                                        newtry env st te eq cs v ts
                                                    R_neg v ts ->                               -- negative upper con
                                                        newtry env st te eq cs v ts
                                                    R_amb v ts ->                               -- must-solve upper con
                                                        newtry env st te eq cs v ts
                                                    R_var v v' -> do                            -- var-var
                                                        unify env info0 (tUni v) (tUni v')
                                                        newsolve env te eq cs
                                                    R_ret -> do                                 -- acceptable upper con 
                                                        (eq,cs) <- validate env eq cs
                                                        coalesce env eq cs

newtry env st te eq cs v []                 = noSolve0 env (Just $ tUni v) [] cs
newtry env st te eq cs v (t:ts)             = (unify env info0 (tUni v) t >> newsolve env te eq cs)
                                              `catchError`
                                              const (rollbackState st >> newtry env st te eq cs v ts)

validate env eq cs                          = do st <- currentState
                                                 _ <- newsolve env [] eq cs                      -- check that a solution exists
                                                 cs' <- usubst cs
                                                 let us = nub $ concat [ ufree c | (c,c') <- cs `zip` cs', not $ null $ vfree c' ]
                                                 ts <- usubst (map tUni us)                      -- collect scope dependent substitution
                                                 let s = [ (u,t) | (u,t) <- us `zip` ts, t /= tUni u ]
                                                 rollbackState st
                                                 uextend s                                      -- apply to old state
                                                 eq <- reduce eq cs
                                                 cs <- collectDeferred
                                                 return (eq, cs)

coalesce env eq cs                          = red env eq [] cs
  where red env eq cs []                    = return (eq, cs)
        red env eq cs (Cast _ _ (TUni _ v) t : cs')
          | t' : _ <- hits                  = do eq' <- reduce eq [Cast info0 env t' t]
                                                 red env eq' cs cs'
          where hits                        = [ t' | Cast _ env' (TUni _ v') t' <- cs++cs', v'==v, headcast env t' t ]
        red env eq cs (Sub _ _ w (TUni _ v) t : cs')
          | (w',t') : _ <- hits             = do w2 <- newWitness
                                                 let eq' = mkEqn env w (wFun (tUni v) t) (compWit (tUni v) w2 w')
                                                 eq <- reduce (eq':eq) [Sub info0 env w2 t' t]
                                                 red env eq cs cs'
          where hits                        = [ (w',t') | Sub _ _ w' (TUni _ v') t' <- cs++cs', v'==v, headcast env t' t ]
        red env eq cs (Proto _ _ w (TUni _ v) p : cs')
          | (w',p') : _ <- hits             = do w2 <- newWitness
                                                 let eq' = mkEqn env w (proto2type (tUni v) p) (compWit (tUni v) w2 w')
                                                 eq <- reduce (eq':eq) [Sub info0 env w2 (tCon p') (tCon p)]
                                                 red env eq cs cs'
          where hits                        = [ (w',p') | Proto _ _ w' (TUni _ v') p' <- cs++cs', v'==v, headcast env (tCon p') (tCon p) ]
        red env eq cs (c : cs')             = red env eq (c:cs) cs'


-- ###################################################################################################################

data Rank                                   = RRed { cstr :: Constraint }
                                            | RSealed { tgt :: TUni }
                                            | RTry { tgt :: TUni, alts :: [Type], rev :: Bool }
                                            | RVar { tgt :: TUni, alts :: [Type] }
                                            | RSkip
                                            deriving (Show)

instance Eq Rank where
    RRed _      == RRed _                   = True
    RSealed v1  == RSealed v2               = v1 == v2
    RTry v1 _ _ == RTry v2 _ _              = v1 == v2
    RVar v1 _   == RVar v2 _                = v1 == v2
    RSkip       == RSkip                    = True
    _           == _                        = False

instance Pretty Rank where
    pretty (RRed c)                         = text "<reduce>" <+> pretty c
    pretty (RSealed v)                      = pretty v <+> text "sealed"
    pretty (RTry v ts rev)                  = pretty v <+> braces (commaSep pretty ts) Pretty.<> (if rev then char '\'' else empty)
    pretty (RVar v ts)                      = pretty v <+> char '~' <+> commaSep pretty ts
    pretty RSkip                            = text "<skip>"

solve                                       :: Env -> (Constraint -> Bool) ->
                                               TEnv -> Equations -> Constraints -> TypeM (Constraints,Equations)
solve env select te eq cs                   = do css <- groupCs env cs
                                                 te <- usubst te
                                                 solveGroups env select te eq css

solveGroups env select te eq []             = return ([], eq)
solveGroups env select te eq (cs:css)       = do --traceM ("\n\n######### solveGroup\n" ++ render (nest 4 $ vcat $ map pretty cs))
                                                 --traceM ("  ### te:\n" ++ render (nest 4 $ vcat $ map pretty te))
                                                 (cs1,eq1) <- solve' env select [] te eq cs `catchError` \err -> Control.Exception.throw err
                                                 (cs2,eq2) <- solveGroups env select te eq1 css
                                                 return (cs1++cs2, eq2)

solve' env select hist te eq cs
  | not $ null vargoals                     = do --traceM (unlines [ "### var goal " ++ prstr t ++ " ~ " ++ prstrs alts | RVar t alts <- vargoals ])
                                                 --traceM ("### var goals: " ++ show (sum [ length alts | RVar t alts <- vargoals ]))
                                                 sequence [ unify env (noinfo 2) (tUni v) t | RVar v alts <- vargoals, t <- alts ]
                                                 proceed hist eq cs
  | any not keep_evidence                   = noSolve0 env Nothing [] keep_cs
  | null solve_cs || null goals             = return (keep_cs, eq)
  | otherwise                               = do st <- currentState
                                                 --traceM ("## keep:\n" ++ render (nest 8 $ vcat $ map pretty keep_cs))
                                                 --traceM ("## solve:\n" ++ render (nest 8 $ vcat $ map pretty solve_cs))
                                                 --traceM ("## ranks:\n" ++ render (nest 8 $ vcat $ map pretty rnks))
                                                 --traceM ("## optvs: " ++ prstrs optvs)
                                                 --traceM ("## posvs: " ++ prstrs posvs)
                                                 --traceM ("## negvs: " ++ prstrs negvs)
                                                 case head goals of
                                                    RRed c -> do
                                                        --traceM ("### reduce " ++ prstr c)
                                                        proceed hist eq cs
                                                    RSealed v -> do
                                                        --traceM ("### try goal " ++ prstr v ++ ", candidates: " ++ prstrs sealedEffects)
                                                        tryAlts st v sealedEffects
                                                    RTry v alts r -> do
                                                        --traceM ("### try goal " ++ prstr v ++ ", candidates: " ++ prstrs alts ++ if r then " (rev)" else "")
                                                        tryAlts st v alts
                                                    RVar v alts -> do
                                                        --traceM ("### var goal " ++ prstr v ++ ", unifying with " ++ prstrs alts)
                                                        unifyM env (noinfo 3) alts (repeat $ tUni v) >> proceed hist eq cs
                                                    RSkip ->
                                                        return (keep_cs, eq)

  where (solve_cs, keep_cs)                 = partition select cs
        keep_evidence                       = [ hasWitness env t p | Proto _ env _ t p <- keep_cs ]

        (vargoals, goals)                   = span isVar $ sortOn deco $ condense env rnks

        rnks                                = map (rank env) solve_cs

        tryAlts st tv []                    = do --traceM ("### FAIL " ++ prstr tv ++ ":\n" ++ render (nest 4 $ vcat $ map pretty cs))
                                                 let ts = map (\n -> tCon (TC (noQ ('t':show n)) [])) [0..]
                                                     vs = filter (\v -> length (filter (\c -> v `elem` ufree c) cs) > 1) (nub (ufree cs))
                                                     cs' = if length cs == 1 then cs else filter (not . useless vs) cs
                                                     vs' = filter (\v -> length (filter (\c -> v `elem` ufree c) cs') > 1) (nub (ufree cs'))
                                                 sequence [ usubstitute uv t | (uv,t) <- vs' `zip` ts ]
                                                 cs' <- usubst cs'
                                                 noSolve0 env (Just $ tUni tv) (take (length vs') ts) cs'
        tryAlts st tv (t:ts)                = tryAlt tv t `catchError` const (
                                                    do --traceM ("=== ROLLBACK " ++ prstr tv)
                                                       rollbackState st >> tryAlts st tv ts)
        tryAlt v (TCon _ c)
          | isProto env (tcname c)          = do p <- instwildcon env c
                                                 w <- newWitness
                                                 --traceM ("  # trying " ++ prstr v ++ " (" ++ prstr p ++ ")")
                                                 proceed hist eq (Proto (noinfo 4) env w (tUni v) p : cs)
        tryAlt v (TTuple _ _ _)
          | not $ null attrs                = do t <- instwild env KType (tTupleK $ foldr (\n -> kwdRow n tWild) tWild attrs)
                                                 --traceM ("  # trying tuple " ++ prstr v ++ " = " ++ prstr t)
                                                 unify env (noinfo 5) (tUni v) t
                                                 proceed (t:hist) eq cs
          where selsOf cs                   = sortBy (\a b -> compare (nameText a) (nameText b)) $ nub [ n | Sel _ _ _ (TUni _ v') n _ <- cs, v' == v ]
                attrs                       = nub $ selsOf solve_cs \\ valueKWs
        tryAlt v t
          | uvkind v == KFX                 = do t <- instwild env (uvkind v) t
                                                 --traceM ("  # TRYING " ++ prstr v ++ " = " ++ prstr t)
                                                 unify env (noinfo 5) (tUni v) t
                                                 (cs,eq) <- quicksimp env eq cs
                                                 hist <- usubst hist
                                                 te <- usubst te
                                                 solve' env select hist te eq cs
        tryAlt v t                          = do t <- instwild env (uvkind v) t
                                                 --traceM ("  # trying " ++ prstr v ++ " = " ++ prstr t)
                                                 unify env (noinfo 5) (tUni v) t
                                                 proceed (t:hist) eq cs
        proceed hist eq cs                  = do te <- usubst te
                                                 (cs,eq) <- simplify' env te eq cs
                                                 te <- usubst te
                                                 hist <- usubst hist
                                                 solve' env select hist te eq cs

        condense env rs                     = map cond (group rs)
          where cond (RRed c : rs)          = RRed c
                cond (RSealed v : rs)       = RSealed v
                cond (RTry v as r : rs)     = RTry v (if rev' then subrev ts' else ts') rev'
                  where ts                  = foldr (typeIntersect env) as $ map alts rs
                        ts'                 = if v `elem` optvs then typeDiff env ts [tOpt tWild] else ts
                        -- Prefer smaller candidates whenever a lower bound exists,
                        -- or the variable occurs positively.
                        rev'                = (or $ r : map rev rs) || v `elem` posvs ||
                                                v `Set.member` protocolReceivers
                cond (RVar v as : rs)       = RVar v (foldr (typeUnion env) as $ map alts rs)
                cond (RSkip : rs)           = RSkip
                cond rs                     = error ("### condense " ++ show rs)

                subrev []                   = []
                subrev (t:ts)               = subrev ts1 ++ t : subrev ts2
                  where (ts1,ts2)           = partition (\t' -> castable' t' t) ts

                -- Interim: the env above is a simplification, it won't necessarily contain all TVars
                castable' (TFX _ fx1) (TFX _ fx2) = subeffect fx1 fx2
                castable' t'@TVar{} t       = True      -- But a TVar is less than any of its bounds anyway
                castable' t' t@TVar{}       = False     -- And vice versa
                castable' t' t              = castable env t' t

                group []                    = []
                group (r:rs)                = (r : rs1) : group rs2
                  where (rs1,rs2)           = partition (==r) rs

        optvs                               = optvars hist
        embvs                               = embvars cs
        univs                               = univars cs
        (posvs, negvs)                      = closePolVars (polvars te) cs

        -- A protocol call introduces a fresh Self variable above the actual
        -- argument. Prefer its most specific admissible type: trying witnesses
        -- in declaration order could otherwise upcast a Child to Parent before
        -- selecting an implementation. A rigid type variable likewise keeps its
        -- supplied witness instead of falling back to its class bound's witness.
        -- Follow variable-to-variable lower bounds too: constructor results
        -- and call arguments can introduce several steps before Self. Keep
        -- the existing None/optional ordering without a nominal lower bound.
        -- Build the reachability index once per solve, not per candidate.
        protocolReceivers = Set.intersection
            (Set.fromList [ v | Proto _ _ _ (TUni _ v) _ <- solve_cs ])
            (reachable Set.empty nominalBounds)
          where lower (Sub _ scope _ t u) = [(scope,t,u)]
                lower (Cast _ scope t u) = [(scope,t,u)]
                lower _                  = []
                bounds                   = [ (scope,t,v) | c <- solve_cs, (scope,t,TUni _ v) <- lower c ]
                nominalBounds            = [ v | (scope,t,v) <- bounds, nominal (expanded scope t) ]
                successors               = Map.fromListWith (++) [ (u,[v]) | (_,TUni _ u,v) <- bounds ]
                reachable seen []        = seen
                reachable seen (v:vs)
                  | v `Set.member` seen = reachable seen vs
                  | otherwise            = reachable (Set.insert v seen) (Map.findWithDefault [] v successors ++ vs)
                nominal TCon{}           = True
                nominal TVar{}           = True
                nominal _                = False

        isVar RVar{}                        = True
        isVar _                             = False


        deco (RRed cs)                      = (0, 0, 0, 0)
        deco (RSealed v)                    = (2, 0, 0, 0)
        deco (RTry v as r)                  = (w, boundedLength 256 as, length $ filter (==v) embvs, length $ filter (==v) univs)
          where w | uvkind v == KFX         =  5    -- effect search, last to be explored
                  | [TTuple{}] <- as        =  4    -- default selection solution, deferred search
                  | otherwise               =  3    -- types and rows, normal search
        deco (RVar v as)                    = (6, boundedLength 256 as, 0, 0)
        deco (RSkip)                        = (7, 0, 0, 0)

        boundedLength n _ | n <= 0          = n
        boundedLength _ []                  = 0
        boundedLength n (_:xs)              = 1 + boundedLength (n-1) xs


-- subrev [int,Pt,float,CPt,C3Pt]           = [] ++ int : subrev [Pt,float,CPt,C3Pt]
--                                          = int : subrev [CPt,C3Pt] ++ Pt : subrev [float]
--                                          = int : [C3Pt] ++ CPt ++ subrev [] ++ Pt : [] ++ float : subrev []
--                                          = int : C3Pt : CPt : Pt : float

rank                                        :: Env -> Constraint -> Rank
rank _ (Sub info env _ t1 t2)               = rank env (Cast info env t1 t2)

rank _ (Cast _ env (TUni _ v) t2@TUni{})    = RVar v [t2]
rank _ (Cast _ env (TUni _ v) t2)
  | TOpt _ t2@TUni{} <- t2                  = RVar v [t2]
  | otherwise                               = RTry v (allBelow (limitQuant v env) (expanded env t2)) False
rank _ (Cast _ env t1 (TUni _ v))           = RTry v (allAbove (limitQuant v env) (expanded env t1)) True

rank _ (Proto _ env _ (TUni _ v) p)
  | isShowRow (tUni v) p                    = RSkip
  | otherwise                               = RTry v ts False
  where ts                                  = allBelowProto (limitQuant v env) p

rank _ (Sel _ env _ (TUni _ v) n _)         = RTry v (allClassAttr env_ n ++ allProtoAttr env_ n ++ [wildTuple]) False
  where env_                                = limitQuant v env
rank _ (Mut _ env (TUni _ v) n _)           = RTry v (allClassAttr (limitQuant v env) n) False

rank _ (Seal _ env (TUni _ v))
  | uvkind v == KFX                         = RSealed v
  | otherwise                               = RSkip

rank _ c                                    = RRed c

wildTuple                                   = tTuple tWild tWild

-- The id-keyed paths below pay one QName hash per element, which beats list
-- scans only once the lists grow. The overwhelmingly common case in condense
-- is tiny lists, where structural equality (which bails out on the first
-- differing character) is much cheaper than hashing whole generated names,
-- so short inputs take the plain Data.List route. Both routes implement the
-- same (order- and duplicate-preserving) semantics.
shortList :: [a] -> Bool
shortList xs                                = null (drop 8 xs)

typeIntersect :: Env -> [Type] -> [Type] -> [Type]
typeIntersect env xs ys
  | shortList xs && shortList ys            = xs `intersect` ys
  | otherwise                               = filter keep xs
  where (ykeys, yother)                     = typeKeySet env ys
        keep t
          | Just k <- typeKey env t         = k `IntSet.member` ykeys
          | otherwise                       = t `elem` yother

typeUnion :: Env -> [Type] -> [Type] -> [Type]
typeUnion env xs ys
  | shortList xs && shortList ys            = xs `union` ys
  | otherwise                               = xs ++ go IntSet.empty [] ys
  where (xkeys, xother)                     = typeKeySet env xs
        go _ _ []                           = []
        go seenKeys seenOther (y:ys)
          | Just k <- typeKey env y,
            k `IntSet.member` xkeys || k `IntSet.member` seenKeys
                                                = go seenKeys seenOther ys
          | Just k <- typeKey env y         = y : go (IntSet.insert k seenKeys) seenOther ys
          | y `elem` xother || y `elem` seenOther
                                                = go seenKeys seenOther ys
          | otherwise                       = y : go seenKeys (y:seenOther) ys

-- Unlike intersection and union, a keyed set difference cannot reproduce the
-- per-element multiplicity of Data.List.(\\): it would drop every occurrence
-- whose key appears in ys rather than one occurrence per element of ys, which
-- in condense could remove all copies of a duplicated alternative (e.g.
-- tOpt tWild for a nested optional) and thus a solver alternative the old code
-- kept. The only caller subtracts a single element, so plain list difference
-- is already linear here; keep the exact list semantics.
typeDiff :: Env -> [Type] -> [Type] -> [Type]
typeDiff _ xs ys                            = xs \\ ys

typeKeySet :: Env -> [Type] -> (IntSet.IntSet, [Type])
typeKeySet env                              = foldr add (IntSet.empty, [])
  where add t (ks, ts)
          | Just k <- typeKey env t         = (IntSet.insert k ks, ts)
          | otherwise                       = (ks, t:ts)

typeKey :: Env -> Type -> Maybe Int
typeKey env (TCon _ c)
  | all isWild (tcargs c)                   = lookupTypeId (envX env) (tcname c)
typeKey env (TVar _ tv)                     = lookupTypeId (envX env) (NoQ $ tvname tv)
typeKey _ TNone{}                           = Just (-1)
typeKey _ (TOpt _ TWild{})                  = Just (-2)
typeKey _ (TFun _ TWild{} TWild{} TWild{} TWild{})
                                                = Just (-3)
typeKey _ (TTuple _ TWild{} TWild{})        = Just (-4)
typeKey _ (TFX _ fx)                        = Just $ case fx of
                                                    FXProc -> -5
                                                    FXMut -> -6
                                                    FXPure -> -7
                                                    FXAction -> -8
                                                    FXCom -> -11
typeKey _ _                                 = Nothing

isWild :: Type -> Bool
isWild TWild{}                              = True
isWild _                                    = False


-------------------------------------------------------------------------------------------------------------------------

class OptVars a where
    optvars                             :: a -> [TUni]

instance (OptVars a) => OptVars [a] where
    optvars                             = concat . map optvars

instance OptVars Constraint where
    optvars (Cast _ _ t1 t2)            = optvars [t1, t2]
    optvars (Sub _ w _ t1 t2)           = optvars [t1, t2]
    optvars (Proto _ w _ t p)           = optvars t ++ optvars p
    optvars (Sel _ w _ t1 n t2)         = optvars [t1, t2]
    optvars (Mut _ _ t1 n t2)           = optvars [t1, t2]
    optvars (Seal _ _ t)                = optvars t

instance OptVars Type where
    optvars (TOpt _ (TUni _ v))         = [v]
    optvars (TOpt _ t)                  = optvars t
    optvars (TCon _ c)                  = optvars c
    optvars (TFun _ fx p k t)           = optvars [p, k, t]
    optvars (TTuple _ p k)              = optvars [p, k]
    optvars (TRow _ _ _ t _ r)          = optvars [t, r]
    optvars (TStar _ _ r)               = optvars r
    optvars _                           = []

instance OptVars TCon where
    optvars (TC n ts)                   = optvars ts

embvars cs                              = concat $ map emb cs
  where emb (Cast _ _ (TUni _ v) (TUni _ v'))
                                        = []
        emb (Cast _ _ (TUni _ v) t)     = ufree t
        emb (Cast _ _ t (TUni _ v))     = ufree t
        emb (Sub _ _ _ (TUni _ v) (TUni _ v'))
                                        = []
        emb (Sub _ _ _ (TUni _ v) t)    = ufree t
        emb (Sub _ _ _ t (TUni _ v))    = ufree t
        emb (Proto _ _ _ (TUni _ v) p)  = ufree p
        emb (Proto _ _ _ (TCon _ c) p)  = ufree c ++ ufree p
        emb (Sel _ _ _ (TUni _ v) n t)  = ufree t
        emb (Mut _ _ (TUni _ v) n t)    = ufree t
        emb _                           = []

univars cs                              = concat $ map uni cs
  where uni (Cast _ _ (TUni _ v) (TUni _ v'))
                                        = [v,v']
        uni (Sub _ _ _ (TUni _ v) (TUni _ v'))
                                        = [v,v']
        uni _                           = []

allAbove env (TCon _ tc)            = tOpt tWild : map tCon tcons
  where n                           = tcname tc
        tcons                       = allAncestors env tc ++ [schematic' tc]
allAbove env (TVar _ tv)            = allAbove env (tCon tc) ++ [tVar tv]
  where tc                          = findTVBound env tv
allAbove env (TOpt _ t)             = [tOpt tWild]
allAbove env (TNone _)              = [tOpt tWild, tNone]
allAbove env (TFun _ _ _ _ _)       = [tOpt tWild, tFun tWild tWild tWild tWild]
allAbove env (TTuple _ _ _)         = [tOpt tWild, tTuple tWild tWild]
allAbove env (TFX _ fx)             = [tTFX candidate | candidate <- effectsInProgramOrder, subeffect fx candidate]

allBelow env (TCon _ tc)
  | Just tids <- tyconBelowTids env tc
                                    = map tCon (schematic' tc : tyconDescendants env tc) ++
                                      map tVar (tvarsInTids env tids)
  | otherwise                       = map tCon tcons ++ map tVar tvars
  where tcons                       = schematic' tc : tyconDescendants env tc
        tvars                       = tvarDescendants env tcons
allBelow env (TVar _ tv)            = [tVar tv]
allBelow env (TOpt _ t)             = tOpt tWild : allBelow env t ++ [tNone]
allBelow env (TNone _)              = [tNone]
allBelow env (TFun _ _ _ _ _)       = [tFun tWild tWild tWild tWild]
allBelow env (TTuple _ _ _)         = [tTuple tWild tWild]
allBelow env (TFX _ fx)             = [tTFX candidate | candidate <- effectsInProgramOrder, subeffect candidate fx]

allBelowProto env (TC n [t@TFX{}])
  | n `elem` callProtocols               = [ schematic (wtype w) | w <- witsByPName env n, t == (head $ tcargs $ proto w) ]
allBelowProto env p
  | p == pIdentity                  = ts ++ [ schematic $ tCon tc | tc <- tyactorsAll env ++ importedActors env ]
  -- Explicit witnesses are not the complete candidate set for these two
  -- protocols: nominal subclasses inherit their root implementations. Include
  -- those classes before intersecting with callback/attribute candidates.
  | tcname p `elem` [qnShow,qnBoolProtocol]
                                    = typeUnion env ts (filter valueType (allBelow env tValue) ++ actors) ++
                                      [tTuple tWild tWild,tOpt tWild,tFun tWild tWild tWild tWild,tNone]
  | tcname p `elem` map fst optionalWits
                                    = ts ++ [tTuple tWild tWild, tOpt tWild]
  | p `elem` tupleProtos            = ts ++ [tTuple tWild tWild]
  | otherwise                       = ts
  where ts                          = [ schematic (wtype w) | w <- witsByPName env (tcname p), not (isShowRow (wtype w) p) ] -- includes tvars; oldest first, lazy
        actors                      = [ schematic $ tCon tc | tc <- tyactorsAll env ++ importedActors env ]
        valueType (TVar _ v)         = tvkind v == KType
        valueType _                 = True

-- Local candidate classes come from the in-memory type-id lattice (lazy, O(1)
-- attribute lookup, preserving the speedup on large local modules); imported
-- candidate classes come from the per-module indexes.
allClassAttr env n                  = map tCon (tyconsByAttr env n ++ importedConAttr env n) ++
                                      map tVar (tvarsInTids env (tyconAttrTids env n))

allProtoAttr env n                  = map tCon pcons ++ concatMap (allBelowProto env) pcons
  where pcons                       = typrotosByAttr env n ++ importedProtoAttr env n


----------------------------------------------------------------------------------------------------------------------
-- reduce
----------------------------------------------------------------------------------------------------------------------

reduce                                      :: Equations -> Constraints -> TypeM Equations
reduce eq []                              = return eq
reduce eq (c:cs)                            = do c <- usubst c
                                                 --traceM ("   reduce " ++ prstr c)
                                                 eq1 <- reduce' eq c
                                                 reduce eq1 cs

reduce'                                     :: Equations -> Constraint -> TypeM Equations
reduce' eq c@(Cast i env t1 t2)             = do cast' env i t1 t2
                                                 return eq

reduce' eq c@(Sub i env w t1 t2)            = sub' env i eq w t1 t2

reduce' eq c@(Proto _ env w TUni{} p)       = do defer [c]; return eq

reduce' eq c@(Proto _ env w t@(TVar _ tv) p)
  | isShowRow t p                          = case witSearch of
                                                [wit] -> do (eq',cs) <- solveProto env wit w t p
                                                            reduce (eq'++eq) cs
                                                _ -> noRed0 env c
  | [wit] <- witSearch                      = do (eq',cs) <- solveProto env wit w t p
                                                 reduce (eq'++eq) cs
  | null witSearch,
    Just (parent,[wit]) <- inheritedShowBoolWitness env t p
                                            = do (eq',cs) <- solveInheritedShowBool env parent wit w t p
                                                 reduce (eq'++eq) cs
  | [wit] <- witSearch'                     = do (eq',cs) <- solveProto env wit w (tCon tc) p
                                                 reduce (eq'++eq) cs
  where witSearch                           = findWitness env t p
        tc                                  = findTVBound env tv
        witSearch'                          = findWitness env (tCon tc) p

reduce' eq c@(Proto _ env w t@(TCon _ tc) p)
  | tcname p == qnIdentity,
    isActor env (tcname tc)                 = do let e = eCall (eQVar primIdentityActor) []
                                                 return (mkEqn env w (proto2type t p) e : eq)
  | [wit] <- witSearch                      = do (eq',cs) <- solveProto env wit w t p
                                                 reduce (eq'++eq) cs
  | null witSearch,
    Just (parent,[wit]) <- inheritedShowBoolWitness env t p
                                            = do (eq',cs) <- solveInheritedShowBool env parent wit w t p
                                                 reduce (eq'++eq) cs
--  | w1:w2:_ <- witSearch                    = error ("###### AMBIGUOUS: " ++ prstr c ++ " (" ++ prstrs [w1,w2] ++ ")") c w1
  | Just t' <- tExpand env tc               = reduce' eq c{ type1 = t' }
  where witSearch                           = findWitness env t p

reduce' eq c@(Proto _ env w t@TFun{} p)
  | Just (parent,[wit]) <- inheritedShowBoolWitness env t p
                                            = do (eq',cs) <- solveInheritedShowBool env parent wit w t p
                                                 reduce (eq'++eq) cs

reduce' eq c@(Proto _ env w t@(TFX _ tc) p)
  | [wit] <- witSearch                      = do (eq',cs) <- solveProto env wit w t p
                                                 reduce (eq'++eq) cs
  where witSearch                           = findWitness env t p

reduce' eq c@(Proto info env w t@(TOpt _ t') p)
  | Just wit <- lookup (tcname p) optionalWits
                                            = do w' <- newWitness
                                                 let e = eCall (tApp (eQVar wit) [t']) [eVar w']
                                                 reduce (mkEqn env w (proto2type t p) e : eq) [Proto info env w' t' p]

reduce' eq c@(Proto _ env w t@(TNone _) p)
  | Just wit <- lookup (tcname p) noneWits   = return (mkEqn env w (proto2type t p) (eQVar wit) : eq)

reduce' eq c@(Proto info env w row p)
  | isShowRow row p                        = do
      let (ts,tailRow) = showRowParts row
      ws <- mapM (const newWitness) ts
      let Just resultType = showRowTuple row
          prefixType = tTupleP $ foldr posRow posNil ts
          prefix = tupleShow prefixType ts ws
          components = [ Proto info env w' t' p | (w',t') <- zip ws ts ]
      case tailRow of
          Nothing -> reduce (mkEqn env w (proto2type row p) (tupleShow resultType ts ws) : eq) components
          Just rest -> do
              wr <- newWitness
              let Just restType = showRowTuple rest
                  e = if null ts then eVar wr else
                          eCall (tApp (eQVar primShowTupleJoin) [prefixType,restType,resultType]) [prefix,eVar wr]
              reduce (mkEqn env w (proto2type row p) e : eq) (components ++ [Proto info env wr rest p])

reduce' eq c@(Proto info env w t@(TTuple _ prow krow) p)
  | tcname p == qnBoolProtocol              = let e = eCall (tApp (eQVar primBoolTuple) [prow, krow]) []
                                              in return (mkEqn env w (proto2type t p) e : eq)
  | Just wit <- witSearch                   = case tupleComponents prow krow of
                                                Just ts -> do
                                                    ws <- mapM (const newWitness) ts
                                                    let wrow = foldr posRow posNil [ proto2type t' p | t' <- ts ]
                                                        e = eCall (tApp (eQVar wit) [wrow, prow, krow]) [eTuple (map eVar ws)]
                                                    reduce (mkEqn env w (proto2type t p) e : eq) [ Proto info env w' t' p | (w',t') <- ws `zip` ts ]
                                                Nothing | tcname p == qnShow -> do
                                                    wp <- newWitness
                                                    wk <- newWitness
                                                    let e = eCall (tApp (eQVar primShowTupleJoin) [tTupleP prow,tTupleK krow,t]) [eVar wp,eVar wk]
                                                    reduce (mkEqn env w (proto2type t p) e : eq)
                                                        [Proto info env wp prow p,Proto info env wk krow p]
                                                Nothing -> do defer [c]; return eq
  where witSearch                           = lookup (tcname p) tupleWits

reduce' eq c@(Sel _ env w TUni{} n _)       = do defer [c]; return eq

reduce' eq c@(Sel _ env w (TVar _ tv) n _)
  | Just wsc <- attrSearch                  = do (eq',cs) <- solveSelAttr wsc c
                                                 reduce (eq'++eq) cs
  | Just p <- protoSearch                   = do (eq',cs) <- solveSelProto p c
                                                 reduce (eq'++eq) cs
  | otherwise                               = tyerr n "Attribute not found"
  where attrSearch                          = findTVAttr env tv n
        protoSearch                         = findProtoByAttr env (NoQ $ tvname tv) n `mplus` showBoolAttr n

reduce' eq c@(Sel _ env w (TCon _ tc) n _)
  | Just wsc <- attrSearch                  = do (eq',cs) <- solveSelAttr wsc c
                                                 reduce (eq'++eq) cs
  | Just p <- protoSearch                   = do (eq',cs) <- solveSelProto p c
                                                 reduce (eq'++eq) cs
  | Just t <- tExpand env tc                = reduce' eq c{ type1 = t }
  | otherwise                               = tyerr n "Attribute not found"
  where attrSearch                          = findAttr env tc n
        protoSearch                         = findProtoByTypeAttr env tc n `mplus` showBoolAttr n


reduce' eq c@(Sel info env w t1@(TTuple _ _ TUni{}) n t2)
                                            = do defer [c]; return eq

reduce' eq c@(Sel info env w t1@(TTuple _ _ r) n t2)
  | Just p <- showBoolAttr n                = do (eq',cs) <- solveSelProto p c
                                                 reduce (eq'++eq) cs
  | otherwise                               = do --traceM ("### Sel " ++ prstr c)
                                                 select r
  where select (TRow _ _ n' t _ r)
          | n == n'                         = do w' <- newWitness
                                                 let e = eLambda [(px0,t1)] (eCallVar w' [eDot (eVar px0) n])
                                                 reduce (mkEqn env w (wFun t1 t2) e : eq) [Sub info env w' t t2]
          | otherwise                       = select r
        select (TStar _ _ r)                = do w' <- newWitness
                                                 let e = eLambda [(px0,t1)] (eCallVar w' [eDot (eVar px0) attrKW])
                                                 reduce (mkEqn env w (wFun t1 t2) e : eq) [Sel info env w' (tTupleK r) n t2]
        select (TNil _ _)                   = kwdNotFound0 env info n

reduce' eq c@(Sel _ _ _ t n _)
  | isStructural t, Just p <- showBoolAttr n = do (eq',cs) <- solveSelProto p c
                                                  reduce (eq'++eq) cs
  where isStructural TOpt{} = True
        isStructural TNone{} = True
        isStructural TFun{} = True
        isStructural _ = False

--  lambda (x:(a:int,b:int,**(c:int))): x.b  ==>  lambda x: (b=x.b, a=x.a, KW=x.KW).b            ==>  lambda x: x.b
--  lambda (x:(a:int,b:int,**(c:int))): x.c  ==>  lambda x: (c=x.KW.x, a=x.a, b=x.b, KW=x.KW).c  ==>  lambda x: x.KW.c

reduce' eq c@(Mut _ env TUni{} n _)         = do defer [c]; return eq

reduce' eq c@(Mut _ env (TVar _ tv) n _)
  | Just wsc <- attrSearch                  = do solveMutAttr wsc c
                                                 return eq
  | otherwise                               = tyerr n "Attribute not found:"
  where attrSearch                          = findTVAttr env tv n

reduce' eq c@(Mut _ env (TCon _ tc) n _)
  | Just wsc <- attrSearch                  = do solveMutAttr wsc c
                                                 return eq
  | Just t <- tExpand env tc                = reduce' eq c{ type1 = t }
  | otherwise                               = tyerr n "Attribute not found:"
  where attrSearch                          = findAttr env tc n

reduce' eq c@(Seal _ env TUni{})            = do defer [c]; return eq

reduce' eq c@(Seal _ env t@(TVar _ tv))     = return eq
reduce' eq (Seal info env t@(TCon _ tc))
--  | castable env t tObject                  = tyerr t "Leaking actor seal:"                       -- when we start prohibit sharing of mutable data
  | otherwise                               = reduce eq (map (Seal info env) $ tcargs tc)
reduce' eq (Seal _ env t@(TFX _ fx))
  | fx `elem` [FXMut,FXProc]                = tyerr t "Leaking actor seal:"
  | otherwise                               = return eq
reduce' eq (Seal info env t)                = reduce eq (map (Seal info env) ts)
  where ts                                  = leaves t

reduce' eq c                                = noRed0 (scope c) c


-- Row evidence follows Normalizer's tuple representation: a starred tail is
-- one nested tuple component; a bare row tail extends the same tuple. Only
-- the latter needs composition with a supplied row witness.
showRowParts (TRow _ _ _ t _ rest)          = let (ts,tailRow) = showRowParts rest
                                              in (t:ts,tailRow)
showRowParts (TStar _ PRow rest)            = ([tTupleP rest],Nothing)
showRowParts (TStar _ KRow rest)            = ([tTupleK rest],Nothing)
showRowParts TNil{}                        = ([],Nothing)
showRowParts rest                          = ([],Just rest)

tupleShow (TTuple _ prow krow) ts ws        = eCall (tApp (eQVar primShowTuple) [wrow,prow,krow]) [eTuple $ map eVar ws]
  where wrow                               = foldr posRow posNil [proto2type t pShow | t <- ts]

solveProto env wit w t p                    = do (cs,t',we) <- instWitness env p wit
                                                 unify env (noinfo 7) t t'
                                                 return ([mkEqn env w (proto2type t p) we], cs)

-- Show/Bool only consume Self, so a parent's witness also accepts a subclass.
-- Preserve the subclass in the evidence type (and hence in generic results),
-- reusing the parent's witness through a representation-preserving cast. This
-- is not sound for arbitrary protocols, whose methods may return Self.
solveInheritedShowBool env parent wit w t p = do (cs,t',we) <- instWitness env p wit
                                                 unify env (noinfo 7) parent t'
                                                 let target = proto2type t p
                                                     source = proto2type parent p
                                                 return ([mkEqn env w target (eCAST source target we)], cs)

solveSelAttr (wf,sc,d) (Sel info env w t1 n t2)
  | d == Just Static                        = tyerr n "A static method cannot be selected by instance:"
  | otherwise                               = do (cs,tvs,t) <- instantiate env sc
                                                 when (negself t) (tyerr n "A contravariant Self attribute cannot be selected by instance:")
                                                 w' <- newWitness
                                                 let e = eLambda [(px0,t1)] (eCallVar w' [app t (tApp (eDot (wf $ eVar px0) n) tvs) $ protoWitsOf cs])
                                                     c = Sub (locinfo info 8) env w' (vsubst [(tvSelf,t1)] t) t2
                                                 return ([mkEqn env w (wFun t1 t2) e], c:cs)

--  e1.__setslice__(sl, e2)
--  e1.__setslice__(w_Iterable, sl, e2)
--  w_Sliceable.__setslice__(e1, w_Iterable, sl, e2)

--  w(e1)(sl,e2)                                                        w = lambda x0: lambda p1,p2: w_Sliceable.__setslice__(x0, w1, p1, p2)
--  (lambda p1,p2: w_Sliceable.__setslice__(x0, w1, p1, p2))(sl,e2)
--  w_Sliceable.__setslice__(x0, w1, sl, e2)                            w1 = w_Iterable
--  w_Sliceable.__setslice__(e1, w_Iterable, sl, e2)

solveSelProto pn c@(Sel info env w t1 n t2) = do p <- instwildcon env pn
                                                 w' <- newWitness
                                                 (eq,cs) <- solveSelWit (p, eVar w') c
                                                 return (eq, Proto info env w' t1 p : cs)

solveSelWit (p,we) c0@(Sel info env w t1 n t2)
                                            = do let Just (wf,sc,d) = findAttr env p n
                                                 (cs,tvs,t) <- instantiate env sc
                                                 when (negself t) (tyerr n "A contravariant Self attribute cannot be selected by instance:")
                                                 w' <- newWitness
                                                 let e = eLambda [(px0,t1)] (eCallVar w' [app t (tApp (eDot (wf we) n) tvs) $ eVar px0 : protoWitsOf cs])
                                                     c = Sub (noinfo 9) env w' (vsubst [(tvSelf,t1)] t) t2
                                                 return ([mkEqn env w (wFun t1 t2) e], c:cs)

solveMutAttr (wf,sc,dec) c@(Mut info env t1 n t2)
                                            = do when (dec /= Just Property) (noMut n)
                                                 let TSchema _ [] t = sc
                                                 cast env (locinfo c 10) t2 (vsubst [(tvSelf,t1)] t)

----------------------------------------------------------------------------------------------------------------------
-- witness lookup
----------------------------------------------------------------------------------------------------------------------

-- Search the type-keyed bucket (witsByTName) for concrete goals: those buckets
-- are small and enumerated lazily, so we never force the whole, ever-growing
-- proto-keyed list. Only the rare TFX goal falls back to the proto-keyed bucket.
-- Imported witnesses are merged in lazily by witsByTName/witsByPName.
witnessCandidates           :: Env -> Type -> PCon -> [Witness]
witnessCandidates env t p   = filter ((== tcname p) . tcname . proto) $ candidates t
  where candidates (TCon _ c)           = witsByTName env (tcname c)
        candidates (TVar _ v)           = witsByTName env (NoQ $ tvname v)
        candidates _                    = witsByPName env (tcname p)

findWitness                 :: Env -> Type -> PCon -> [Witness]
findWitness env t p         = filter (matchesReceiver env t) $ witnessCandidates env t p

-- Declaration overlap is symmetric. Instantiate both heads with fresh
-- variables and try ordinary unification without changing the caller's state.
overlappingWitnesses        :: Env -> QBinds -> Type -> PCon -> [Witness]
overlappingWitnesses env q t p = filter overlaps $ witnessCandidates env t p
  where overlaps w          = case runTypeMState mempty (check w) of
                                Right _ -> True
                                Left _  -> False
        check w             = do lhs <- freshHead q t
                                 rhs <- freshHead (binds w) (wtype w)
                                 unify env (noinfo 7) lhs rhs
        freshHead qs ty     = do let vs = qbound qs
                                 ts <- newUnivars env (map tvkind vs)
                                 return $ vsubst (vs `zip` ts) ty

-- Follow the class MRO only for these two builtin protocols. Exact witnesses
-- (including an explicit type-variable bound) are checked by the caller first.
-- Stop at the first ancestor with witnesses, retaining any ambiguity there.
inheritedShowBoolWitness :: Env -> Type -> PCon -> Maybe (Type,[Witness])
inheritedShowBoolWitness env t p
  | tcname p `elem` [qnShow,qnBoolProtocol]
                            = listToMaybe [ (tCon c,ws) | (_,c) <- parents t,
                                            let ws = findWitness env (tCon c) p, not (null ws) ]
  | otherwise               = Nothing
  -- Actors acquire their value superclass in Deactorizer, after type checking.
  -- Their root defaults are already valid for the runtime object layout.
  where parents (TCon _ c) | isActor env (tcname c) = [([],cValue)]
        parents (TCon _ c) = drop 1 $ findAncestry env c
        parents (TVar _ v) | tvkind v == KType = findAncestry env (findTVBound env v)
        parents TFun{}     = [([],cValue)]
        parents _          = []

showBoolAttr n
  | n `elem` [strKW,reprKW] = Just pShow
  | n == boolKW            = Just pBoolProtocol
  | otherwise              = Nothing

findProtoByAttr env cn      = protoByAttr env (witsByTName env cn)

findProtoByTypeAttr env c   = protoByAttr env $
                                filter (matchesReceiver env (tCon c)) (witsByTName env (tcname c))

protoByAttr env wits n      = case filter hasAttr wits of
                                [] -> Nothing
                                ws -> Just $ schematic' $ proto (last ws)   -- newest matching witness
  where hasAttr w           = n `elem` conAttrs env (tcname $ proto w)

-- Only the extension's variables can be instantiated. Rename them apart
-- from the receiver's variables before matching the whole receiver type.
matchesReceiver             :: Env -> Type -> Witness -> Bool
matchesReceiver env t w     = isJust $ match (vsubst ren vs) (canonical t) (vsubst ren $ canonical pat)
  where pat                 = wtype w
        vs                  = qbound (binds w)
        ren                 = tvarSupplyMap vs (vfree t ++ vfree pat)
        canonical x         = case expanded env x of
                                TCon l tc -> TCon l tc{ tcargs = map canonical (tcargs tc) }
                                y         -> y

hasWitness                  :: Env -> Type -> PCon -> Bool
hasWitness env TUni{} p     = True
hasWitness env (TCon _ c) p
  | isActor env (tcname c),
    tcname p == qnIdentity  = True
hasWitness env (TTuple _ prow krow) p
  | tcname p == qnBoolProtocol
                            = True
  | Just _ <- tupleComponents prow krow
                            = tcname p `elem` map fst tupleWits
  | tcname p == qnShow       = hasWitness env prow p && hasWitness env krow p
hasWitness env TOpt{} p     = tcname p `elem` map fst optionalWits
hasWitness env TNone{} p    = tcname p `elem` map fst noneWits
hasWitness env row p
  | isShowRow row p         = case row of
                                TVar{} -> not $ null $ findWitness env row p
                                _ -> let (ts,rest) = showRowParts row in
                                     all (\t -> hasWitness env t p) ts && maybe True (\r -> hasWitness env r p) rest
hasWitness env t p          =  not (null $ findWitness env t p) || isJust (inheritedShowBoolWitness env t p)


----------------------------------------------------------------------------------------------------------------------
-- cast
----------------------------------------------------------------------------------------------------------------------

cast                                        :: Env -> ErrInfo -> Type -> Type -> TypeM ()
cast env info t1 t2                         = do t1' <- usubst t1
                                                 t2' <- usubst t2
                                                 info' <- usubst info
                                                 --traceM ("   cast " ++ prstr t1' ++ " < " ++ prstr t2')
                                                 cast' env info' t1' t2'

castM env info ts1 ts2                      = mapM_ (uncurry $ cast env info) (ts1 `zip` ts2)

cast' env _ (TWild _) t2                    = return ()
cast' env _ t1 (TWild _)                    = return ()

cast' env info (TCon _ c1) (TCon _ c2)
  | Just (wf,c') <- search                  = if tcname c1 == tcname c2 && tcname c1 `elem` covariant then
                                                  castM env info (tcargs c') (tcargs c2)
                                              else                                              -- TODO: infer polarities in general!
                                                  unifyM env info (tcargs c') (tcargs c2)
  where search                              = findAncestor env c1 (tcname c2)

cast' env info (TCon _ c1) t2
  | Just t1 <- tExpand env c1               = cast' env info t1 t2

cast' env info t1 (TCon _ c2)
  | Just t2 <- tExpand env c2               = cast' env info t1 t2

--                 as declared               as called
--                 existing                  expected
cast' env info t1@(TFun _ fx1 p1 k1 t1') t2@(TFun _ fx2 p2 k2 t2')
  | varTails [p1,p2] || varTails [k1,k2]    = do --traceM ("## Unifying funs: " ++ prstr t1 ++ " ~ " ++ prstr t2)
                                                 unify env info t1 t2
                                                 return ()
  | otherwise                               = do --traceM ("### Aligning fun " ++ prstr t1 ++ " < " ++ prstr t2)
                                                 (cs1,ts) <- castpos env info p2 p1
                                                 cs2 <- castkwd0 env info ts k2 k1
                                                 t1 <- usubst t1
                                                 t2 <- usubst t2
                                                 let (TFun _ fx1 p1 k1 t1', TFun _ fx2 p2 k2 t2') = (t1, t2)
                                                 reduce [] (Cast info env fx1 fx2 : Cast info env t1' t2' : cs1 ++ cs2)
                                                 return ()

cast' env info t1@(TTuple _ p1 k1) t2@(TTuple _ p2 k2)
  | p1 == p2 && k1 == k2                    = return ()
  | varTails [p1,p2] || varTails [k1,k2]    = do --traceM ("### Unifying tuples: " ++ prstr t1 ++ " ~ " ++ prstr t2)
                                                 unify env info t1 t2
                                                 return ()
  | otherwise                               = do --traceM ("### Aligning tuple " ++ prstr t1 ++ " < " ++ prstr t2)
                                                 (cs1,ts) <- castpos env info p1 p2
                                                 cs2 <- castkwd0 env info ts k1 k2
                                                 t1 <- usubst t1
                                                 t2 <- usubst t2
                                                 let (TTuple _ p1 k1, TTuple _ p2 k2) = (t1, t2)
                                                 reduce [] (cs1 ++ cs2)
                                                 return ()

cast' env info (TOpt _ t1@TOpt{}) t2        = cast env info t1 t2
cast' env info t1 (TOpt _ t2@TOpt{})        = cast env info t1 t2
cast' env info (TOpt _ t1) (TOpt _ t2)      = cast env info t1 t2
cast' env info (TUni _ tv) t2@TNone{}       = do usubstitute tv tNone
                                                 cast env info tNone t2
cast' env info t1@TOpt{} (TUni _ tv)        = do t2 <- instwild env KType $ tOpt tWild      -- What if tv is in t1???
                                                 usubstitute tv t2
                                                 cast env info t1 t2
cast' env info t1 (TOpt _ t2)
  | t1 == t2                                = return ()
cast' env _ (TNone _) (TOpt _ t)            = return ()
cast' env _ (TNone _) (TNone _)             = return ()

cast' env info (TFX _ fx1) (TFX _ fx2)
  | castEffect fx1 fx2                      = return ()

cast' env info (TUni _ tv) t2@TFun{}
  | uvkind tv == KType                      = do t1 <- instwild env KType $ tFun tWild tWild tWild tWild
                                                 usubstitute tv t1
                                                 cast env info t1 t2
cast' env info t1@TFun{} (TUni _ tv)                                                                             -- Should remove this, rejects tv = TOpt...
  | KType == uvkind tv                      = do t2 <- instwild env KType $ tFun tWild tWild tWild tWild
                                                 usubstitute tv t2
                                                 cast env info t1 t2
cast' env info (TUni _ tv) t2@TTuple{}
  | uvkind tv == KType                      = do t1 <- instwild env KType $ tTuple tWild tWild
                                                 usubstitute tv t1
                                                 cast env info t1 t2

cast' env info (TVar _ tv1) (TVar _ tv2)
  | tv1 == tv2                              = return ()

cast' env info (TUni _ tv1) (TUni _ tv2)
  | tv1 == tv2                              = return ()

cast' env info t1@(TUni _ tv) t2            = defer [Cast info env t1 t2]
cast' env info t1 t2@(TUni _ tv)            = defer [Cast info env t1 t2]

-- Promote A to ?A before consulting A's nominal bound. Widening A to value
-- first loses both the rigid type and any supplied protocol evidence when
-- inferring an optional argument (notably str's defaultable argument).
cast' env info t1 (TOpt _ t2)               = cast env info t1 t2                -- Only matches when t1 is NOT a univar

cast' env info t1@(TVar _ tv) t2            = cast' env info (tCon tc) t2
  where tc                                  = findTVBound env tv

cast' env info t1 t2                        = noRed0 env (Cast info env t1 t2)


castpos                                     :: Env -> ErrInfo -> PosRow -> PosRow -> TypeM (Constraints, [Type])
castpos env _ r1@TVar{} r2
  | r1 == r2                                = return ([], [])
castpos env info TUni{}         TUni{}      = error "INTERNAL ERROR: castpos"
castpos env info (TUni _ tv)     r2
  | tv `elem` ufree r2                      = conflictingRow tv                     -- use rowTail?
  | otherwise                               = do r1 <- rowShape env r2
                                                 --traceM (" ## castpos L " ++ prstr tv ++ " ~ " ++ prstr r1)
                                                 usubstitute tv r1
                                                 castpos env info r1 r2
castpos env info r1             (TUni _ tv)
  | tv `elem` ufree r1                      = conflictingRow tv                     -- use rowTail?
  | otherwise                               = do r2 <- rowShape env r1
                                                 --traceM (" ## castpos R " ++ prstr r2 ++ " ~ " ++ prstr tv)
                                                 usubstitute tv r2
                                                 castpos env info r1 r2

castpos env info (TRow _ _ _ t1 _ r1) (TRow _ _ _ t2 _ r2)
                                            = do (cs,ts) <- castpos env info r1 r2
                                                 return (Cast info env t1 t2 : cs, ts)
castpos env info (TStar _ _ r1)     (TStar _ _ r2)
                                            = do --traceM (" ## castpos B " ++ prstr (tTupleP r1) ++ " < " ++ prstr (tTupleP r2))
                                                 return ([Cast info env (tTupleP r1) (tTupleP r2)], [])
castpos env info TNil{}             TNil{}
                                            = do --traceM (" ## castpos C ")
                                                 return ([], [])

castpos env info (TStar _ _ r1)     r2      = do --traceM (" ## castpos D " ++ prstr r1 ++ " ~ " ++ prstr r2)
                                                 castpos env info r1 r2
castpos env info r1                 (TStar _ _ r2)
                                            = do --traceM (" ## castpos E " ++ prstr r1 ++ " ~ " ++ prstr r2)
                                                 castpos env info r1 r2

castpos env info r1@TNil{}          r@(TRow _ _ _ _ Nothing _)
                                            = do --traceM (" ## castpos G Nil ~ " ++ prstr r)
                                                 posElemNotFound0 env True (Cast info env r1 r) nWild
castpos env info r1@TNil{}          (TRow _ _ _ _ (Just _) r2)
                                            = castpos env info r1 r2
castpos env info (TRow _ _ _ t1 _ r1) r2@TNil{}
                                            = do --traceM (" ## castpos H " ++ prstr t1)
                                                 (cs,ts) <- castpos env info r1 r2
                                                 return (cs, t1 : ts)

castpos env info r1 r2                      = noRed0 env (Cast info env r1 r2)

castkwd0                                    :: Env -> ErrInfo -> [Type] -> KwdRow -> KwdRow -> TypeM Constraints
castkwd0 env info [] r1 r2                  = castkwd env info r1 r2
castkwd0 env info (t1:ts) r1 row
  | Just (n,t2,_,r2) <- rowEntryView row
                                            = do --traceM (" ## castkwd0 extra pos for " ++ prstr n ++ ": " ++ prstr t1 ++ " < " ++ prstr t2)
                                                 cs <- castkwd0 env info ts r1 r2
                                                 return (Cast info env t1 t2 : cs)
castkwd0 env info ts r1 r2                  = posElemNotFound0 env False (Cast info env r1 r2) nWild

castkwd                                     :: Env -> ErrInfo -> KwdRow -> KwdRow -> TypeM Constraints
castkwd env _ r1@TVar{} r2
  | r1 == r2                                = return []
castkwd env info r1 (TUni _ tv)             = do unif r1
                                                 r2 <- usubst (tUni tv)
                                                 castkwd env info r1 r2
  where unif TUni{}                         = error "INTERNAL ERROR: castkwd"
        unif row
          | Just (n,t,md,r) <- rowEntryView row
                                            = if tv `elem` ufree r
                                                then conflictingRow tv
                                                else do t2 <- newUnivar env
                                                        tail <- newUnivarOfKind KRow env
                                                        let r2 = maybe (tRow KRow n t2 tail)
                                                                       (\d -> tDefRow KRow n t2 d tail) md
                                                        unify env info (tUni tv) r2
        unif (TStar _ _ r)
          | tv `elem` ufree r               = conflictingRow tv                     -- use rowTail?
          | otherwise                       = do --traceM (" ## castkwd Star - Var: " ++ prstr (tStar KRow r) ++ " = " ++ prstr tv)
                                                 r2 <- tStar KRow <$> newUnivarOfKind KRow env
                                                 unify env info (tUni tv) r2
        unif TNil{}                         = do --traceM (" ## castkwd Nil - Var: " ++ prstr (tNil KRow) ++ " = " ++ prstr tv)
                                                 r2 <- pure $ tNil KRow
                                                 unify env info (tUni tv) r2

castkwd env info r1 (TRow _ _ n2 t2 d r2)   = castkwdRow env info r1 n2 t2 d r2

castkwd env info r1 (TStar _ _ r2)          = match r1
  where match (TUni _ tv)
          | tv `elem` ufree r2              = conflictingRow tv                     -- use rowTail?
          | otherwise                       = do --traceM (" ## castkwd Var - Star: " ++ prstr (tUni tv) ++ " = " ++ prstr (tStar KRow r2))
                                                 r1 <- tStar KRow <$> newUnivarOfKind KRow env
                                                 unify env info (tUni tv) r1
                                                 match r1
        match row
          | Just (n,_,_,_) <- rowEntryView row
                                            = kwdUnexpected info n
        match r1@(TStar _ _ r)
          | rowVariable r && rowVariable r2 = do -- Both row variables are opaque, including rigid ones.
                                                 unify env info r r2
                                                 return []
          | TUni _ v <- r                   = do --traceM (" ## castkwd StarVar - Star: " ++ prstr (tStar KRow r) ++ " = " ++ prstr (tStar KRow r2))
                                                 castkwd env info r1 r2
          | otherwise                       = do --traceM (" ## castkwd Star - Star: " ++ prstr (tStar KRow r) ++ " = " ++ prstr (tStar KRow r2))
                                                 castkwd env info r r2
        match r1@TNil{}                     = do --traceM (" ## castkwd Nil - Star: " ++ prstr (tNil KRow) ++ " ≠ " ++ prstr (tStar KRow r2))
                                                 noRed0 env (Cast info env r1 r2)

castkwd env info r1 r2@TNil{}               = term r1
  where term (TUni _ tv)                    = do --traceM (" ## castkwd Var - Nil: " ++ prstr (tUni tv) ++ " = " ++ prstr (tNil KRow))
                                                 r1 <- pure $ tNil KRow
                                                 unify env info (tUni tv) r1
                                                 term (tNil KRow)
        term (TNil _ _)                     = do --traceM (" ## castkwd Nil - Nil: " ++ prstr (tNil KRow) ++ " = " ++ prstr (tNil KRow))
                                                 return []
        term row
          | Just (n,_,_,_) <- rowEntryView row
                                            = kwdUnexpected info n
        term (TStar _ _ r)                  = do --traceM (" ## castkwd Star - Nil: " ++ prstr (tStar KRow r) ++ " ≠ " ++ prstr (tNil KRow))
                                                 noRed0 env (Cast info env r1 r2)

castkwd env info r1 r2                      = noRed0 env (Cast info env r1 r2)

castkwdRow env info r1 n2 t2 md r2
                                            = do (t1,r1') <- pick r1
                                                 r1' <- usubst r1'
                                                 r2 <- usubst r2
                                                 cs <- castkwd env info r1' r2
                                                 return (Cast info env t1 t2 : cs)
  where pick (TUni _ tv)
          | tv `elem` ufree r2              = conflictingRow tv
          | otherwise                       = do tail <- newUnivarOfKind KRow env
                                                 let r1 = maybe (tRow KRow n2 t2 tail)
                                                                (\d -> tDefRow KRow n2 t2 d tail) md
                                                 unify env info (tUni tv) r1
                                                 pick r1
        pick row
          | Just (n,t,_,r) <- rowEntryView row
                                            = if n == n2 then return (t,r) else kwdNotFound0 env info n2
        pick (TStar _ _ _)                  = kwdNotFound0 env info n2
        pick TNil{}
          | Just _ <- md                    = return (t2, r2)
          | otherwise                      = kwdNotFound0 env info n2



simpInfo env info                           = case info of
                                                 DeclInfo l1 l2 n sc msg -> DeclInfo l1 l2 n (simp env sc) msg
                                              --   SelInfo l1 l2 n t msg -> SelInfo l1 l2 n (simp env t) msg
                                                 _ -> info

noRed0 env c                                = do c <- uwild <$> usubst c
                                                 noRed (c{info = simpInfo env (info c)})

noSolve0 env mbt vs cs                      = do mbt <- uwild <$> usubst mbt
                                                 cs <- uwild <$> usubst cs
                                                 noSolve mbt vs $ map (\c -> c{info = simpInfo env (info c)}) cs

posElemNotFound0 env b c n                  = do c <- uwild <$> usubst c
                                                 posElemNotFound b (c{info = simpInfo env (info c)}) n

kwdNotFound0 env info n                     = do i <- uwild <$> usubst info
                                                 kwdNotFound (simpInfo env i) n


----------------------------------------------------------------------------------------------------------------------
-- sub
----------------------------------------------------------------------------------------------------------------------

sub                                         :: Env -> ErrInfo -> Equations -> Name -> Type -> Type ->TypeM Equations
sub env info eq w t1 t2                     = do t1' <- usubst t1
                                                 t2' <- usubst t2
                                                 info' <- usubst info
                                                 sub' env info' eq w t1' t2'

sub'                                        :: Env -> ErrInfo -> Equations -> Name -> Type -> Type ->TypeM Equations

sub' env info eq w t1 t2
  | t1 == fxPure, t2 == fxAction           = do let sc = effectWitnessSchema t1 t2
                                                    e = tApp (eQVar primPureToAction) (map tVar $ qbound $ scbind sc)
                                                return (mkPolyEqn env w sc e : eq)
  | effectType t1 && effectType t2,
    t1 /= t2 && (isUnivar t1 || isUnivar t2)
                                            = do defer [Sub info env w t1 t2]; return eq
  | effectType t1 && effectType t2          = do cast env info t1 t2
                                                 let sc = effectWitnessSchema t1 t2
                                                     source = rtype $ posrow $ sctype sc
                                                 return (mkPolyEqn env w sc (eLambda [(px0,source)] (eVar px0)) : eq)

sub' env _ eq w t1@TWild{} t2               = return (idwit env w t1 t2 : eq)
sub' env _ eq w t1 t2@TWild{}               = return (idwit env w t1 t2 : eq)

--                     as declared               as called
--                     existing                  expected
sub' env info eq w t1@(TFun _ fx1 p1 k1 t1') t2@(TFun _ fx2 p2 k2 t2')
  | varTails [p1,p2] || varTails [k1,k2]    = do --traceM ("## Unifying funs: " ++ prstr w ++ ": " ++ prstr t1 ++ " ~ " ++ prstr t2)
                                                 unify env info t1 t2
                                                 return (idwit env w t1 t2 : eq)
  | otherwise                               = do --traceM ("### Aligning fun " ++ prstr w ++ ": " ++ prstr t1 ++ " < " ++ prstr t2)
                                                 (cs1,ap,es) <- subpos fx1 env info ((map eVar pNames)!!) 0 p2 p1
                                                 (cs2,ak) <- subkwd0 fx1 env info eVar es k2 k1
                                                 t1 <- usubst t1
                                                 t2 <- usubst t2
                                                 w' <- newWitness
                                                 wfx <- newWitness
                                                 let (TFun _ fx1 p1 k1 t1', TFun _ fx2 p2 k2 t2') = (t1, t2)
                                                     (pp,pk) = (pPar pNames p2, kPar attrKW k2)
                                                     captured = head $ xNames \\ (px0 : free ap ++ free ak)
                                                     adapter = Lambda l0 pp pk (eCallVar w' [Call l0 (eVar captured) ap ak]) fx1
                                                     conversion = tApp (eVar wfx) [p2,k2,t2']
                                                     lambda = eLambda [(px0,t1)] $ Let l0 [sAssign (pVar captured t1) (eVar px0)] (eCall conversion [adapter])
                                                 reduce (mkEqn env w (wFun t1 t2) lambda : eq) (Sub info env wfx fx1 fx2 : Sub info env w' t1' t2':cs1++cs2)

--                     existing            expected
sub' env info eq w t1@(TTuple _ p1 k1) t2@(TTuple _ p2 k2)
  | p1 == p2 && k1 == k2                    = return (idwit env w t1 t2 : eq)
  | varTails [p1,p2] || varTails [k1,k2]    = do --traceM ("### Unifying tuples: " ++ prstr w ++ ": " ++ prstr t1 ++ " ~ " ++ prstr t2)
                                                 unify env info t1 t2
                                                 return (idwit env w t1 t2 : eq)
  | otherwise                               = do --traceM ("### Aligning tuple " ++ prstr w ++ ": " ++ prstr t1 ++ " < " ++ prstr t2)
                                                 (cs1,ap,es) <- subpos fxPure env info (eDotI (eVar px0) . toInteger) 0 p1 p2
                                                 (cs2,ak) <- subkwd0 fxPure env info (eDot (eVar px0)) es k1 k2
                                                 t1 <- usubst t1
                                                 t2 <- usubst t2
                                                 let (TTuple _ p1 k1, TTuple _ p2 k2) = (t1, t2)
                                                     lambda = eLambda [(px0,t1)] (Paren l0 $ Tuple l0 ap ak)
                                                 reduce (mkEqn env w (wFun t1 t2) lambda : eq) (cs1++cs2)

sub' env info eq w (TUni _ tv) t2@TFun{}    = do t1 <- instwild env KType $ tFun tWild tWild tWild tWild
                                                 usubstitute tv t1
                                                 sub env info eq w t1 t2
sub' env info eq w t1@TFun{} (TUni _ tv)    = do t2 <- instwild env KType $ tFun tWild tWild tWild tWild
                                                 usubstitute tv t2
                                                 sub env info eq w t1 t2

sub' env info eq w (TUni _ tv) t2@TTuple{}  = do t1 <- instwild env KType $ tTuple tWild tWild
                                                 usubstitute tv t1
                                                 sub env info eq w t1 t2

sub' env info eq w t1@TTuple{} t2@(TUni _ tv)
                                            = do defer [Sub info env w t1 t2]; return eq        -- Don't let cast solve this by idwit!

sub' env info eq w t1@(TVar _ tv1) t2@(TVar _ tv2)
  | tv1 == tv2                              = return (idwit env w t1 t2 : eq)

sub' env info eq w t1@(TUni _ tv1) t2@(TUni _ tv2)
  | tv1 == tv2                              = return (idwit env w t1 t2 : eq)
  | otherwise                               = do defer [Sub info env w t1 t2]; return eq

sub' env info eq w t1@TUni{} t2@TCon{}      = do defer [Sub info env w t1 t2]; return eq
sub' env info eq w t1@TCon{} t2@TUni{}      = do defer [Sub info env w t1 t2]; return eq


sub' env info eq w t1 t2                    = do cast env info t1 t2
                                                 return (idwit env w t1 t2 : eq)


rowTail (TRow _ _ _ _ _ r)                  = rowTail r
rowTail r                                   = r

-- A rigid row is opaque too: unify it as a whole, rather than trying to
-- enumerate its unknown fields while matching a polymorphic signature.
varTails                                    = all (rowVariable . rowTail)
rowVariable TVar{}                          = True
rowVariable t                               = isUnivar t

rowShape env (TRow _ k n t d r)             = do t' <- newUnivar env
                                                 r' <- rowShape env r
                                                 return $ maybe (tRow k n t' r') (\x -> tDefRow k n t' x r') d
rowShape env (TStar _ k r)                  = do r' <- rowShape env r
                                                 return (tStar k r')
rowShape env r                              = return r

subpos                                      :: TFX -> Env -> ErrInfo -> (Int -> Expr) -> Int -> PosRow -> PosRow -> TypeM (Constraints, PosArg, [(Expr,Type)])
subpos fx env info f i TUni{}         TUni{}   = error "INTERNAL ERROR: subpos"
subpos fx env info f i (TUni _ tv)     r2
  | tv `elem` ufree r2                      = conflictingRow tv                     -- use rowTail?
  | otherwise                               = do r1 <- rowShape env r2
                                                 --traceM (" ## subpos L " ++ prstr tv ++ " ~ " ++ prstr r1)
                                                 usubstitute tv r1
                                                 subpos fx env info f i r1 r2
subpos fx env info f i r1             (TUni _ tv)
  | tv `elem` ufree r1                      = conflictingRow tv                     -- use rowTail?
  | otherwise                               = do r2 <- rowShape env r1
                                                 --traceM (" ## subpos R " ++ prstr r2 ++ " ~ " ++ prstr tv)
                                                 usubstitute tv r2
                                                 subpos fx env info f i r1 r2

subpos fx env info f i (TRow _ _ _ t1 _ r1) (TRow _ _ _ t2 _ r2)
                                            = do (cs,as,es) <- subpos fx env info f (i+1) r1 r2
                                                 w <- newWitness
                                                 return (Sub info env w t1 t2 : cs, PosArg (eCallVar w [f i]) as, es)
subpos fx env info f i (TStar _ _ r1)     (TStar _ _ r2)
                                            = do --traceM (" ## subpos B " ++ prstr (tTupleP r1) ++ " < " ++ prstr (tTupleP r2))
                                                 w <- newWitness
                                                 return ([Sub info env w (tTupleP r1) (tTupleP r2)], PosStar (eCallVar w [f i]), [])
subpos fx env info f i TNil{}             TNil{}
                                            = do --traceM (" ## subpos C ")
                                                 return ([], PosNil, [])

subpos fx env info f i (TStar _ _ r1)     r2
                                            = do --traceM (" ## subpos D " ++ prstr r1 ++ " ~ " ++ prstr r2)
                                                 subpos fx env info (eDotI (f i) . toInteger) 0 r1 r2
subpos fx env info f i r1                (TStar _ _ r2)
                                            = do --traceM (" ## subpos E " ++ prstr r1 ++ " ~ " ++ prstr r2)
                                                 (cs,as,es) <- subpos fx env info f i r1 r2
                                                 return (cs, PosStar (eTupleP as), es)

subpos fx env info f i r1@TNil{}          r@(TRow _ _ _ _ Nothing _)
                                            = do --traceM (" ## subpos G Nil ~ " ++ prstr r)
                                                 posElemNotFound0 env True (Cast info env r1 r) nWild
subpos fx env info f i r1@TNil{}          r@(TRow _ _ _ t (Just d) r2)
                                            = do (cs0,e) <- inferDefault env fx t (defaultExpr d)
                                                 (cs,as,es) <- subpos fx env info f i r1 r2
                                                 return (cs0++cs, PosArg e as, es)
subpos fx env info f i (TRow _ _ _ t1 _ r1) r2@TNil{}
                                            = do --traceM (" ## subpos H " ++ prstr t1 ++ " = " ++ prstr (f i))
                                                 (cs,as,es) <- subpos fx env info f (i+1) r1 r2
                                                 return (cs, as, (f i, t1) : es)

-----------------------

subkwd0                                     :: TFX -> Env -> ErrInfo -> (Name -> Expr) -> [(Expr,Type)] -> KwdRow -> KwdRow -> TypeM (Constraints, KwdArg)
subkwd0 fx env info f [] r1 r2                 = subkwd fx env info f [] r1 r2
subkwd0 fx env info f ((e,t1):es) r1 row
  | Just (n,t2,_,r2) <- rowEntryView row
                                            = do --traceM (" ## subkwd0 extra pos for " ++ prstr n ++ ": " ++ prstr t1 ++ " < " ++ prstr t2)
                                                 (cs,as) <- subkwd0 fx env info f es r1 r2
                                                 w <- newWitness
                                                 return (Sub info env w t1 t2 : cs, KwdArg n (eCallVar w [e]) as)
subkwd0 fx env info f ((e,t1):es) r1 r2        = posElemNotFound0 env False (Cast info env r1 r2) nWild

subkwd                                      :: TFX -> Env -> ErrInfo -> (Name -> Expr) -> [Name] -> KwdRow -> KwdRow -> TypeM (Constraints, KwdArg)
subkwd fx env info f seen r1 (TUni _ tv)
                                            = do unif f seen r1
                                                 r2 <- usubst (tUni tv)
                                                 subkwd fx env info f seen r1 r2
  where unif f seen TUni{}                  = error "INTERNAL ERROR: subkwd"
        unif f seen row
          | Just (n,t,md,r) <- rowEntryView row
                                            = if n `elem` seen
                                                then unif f (seen\\[n]) r
                                                else if tv `elem` ufree r
                                                  then conflictingRow tv
                                                  else do t2 <- newUnivar env
                                                          tail <- newUnivarOfKind KRow env
                                                          let r2 = maybe (tRow KRow n t2 tail)
                                                                         (\d -> tDefRow KRow n t2 d tail) md
                                                          unify env info (tUni tv) r2
        unif f seen (TStar _ _ r)
          | tv `elem` ufree r               = conflictingRow tv                     -- use rowTail?
          | otherwise                       = do --traceM (" ## subkwd Star - Var: " ++ prstr (tStar KRow r) ++ " [" ++ prstrs seen ++ "] ≈ " ++ prstr tv)
                                                 r2 <- tStar KRow <$> newUnivarOfKind KRow env
                                                 unify env info (tUni tv) r2
        unif f seen TNil{}                  = do --traceM (" ## subkwd Nil - Var: " ++ prstr (tNil KRow) ++ " [" ++ prstrs seen ++ "] ≈ " ++ prstr tv)
                                                 r2 <- pure $ tNil KRow
                                                 unify env info (tUni tv) r2

subkwd fx env info f seen r1 (TRow _ _ n2 t2 d r2)
                                            = subkwdRow fx env info f seen r1 n2 t2 d r2

subkwd fx env info f seen r1 (TStar _ _ r2)
                                            = do (cs,e) <- match f seen r1
                                                 return (cs, KwdStar e)
  where match f seen (TUni _ tv)
          | tv `elem` ufree r2              = conflictingRow tv                     -- use rowTail?
          | otherwise                       = do --traceM (" ## subkwd Var - Star: " ++ prstr (tVar tv) ++ " [" ++ prstrs seen ++ "] ≈ " ++ prstr (tStar KRow r2))
                                                 r1 <- tStar KRow <$> newUnivarOfKind KRow env
                                                 unify env info (tUni tv) r1
                                                 match f seen r1
        match f seen r1
          | Just (n,t,_,r) <- rowEntryView r1
                                            = if n `elem` seen
                                                then match f (seen\\[n]) r
                                                else do (cs,as) <- subkwd fx env info f seen r1 r2
                                                        return (cs, eTupleK as)
        match f seen r1@(TStar _ _ r)
          | rowVariable r && rowVariable r2 = do -- Forward an opaque keyword row without unpacking it.
                                                 unify env info r r2
                                                 return ([], f attrKW)
          | TUni _ v <- r                   = do --traceM (" ## subkwd StarVar - Star: " ++ prstr (tStar KRow r) ++ " [" ++ prstrs seen ++ "] ≈ " ++ prstr (tStar KRow r2))
                                                 (cs,as) <- subkwd fx env info f seen r1 r2
                                                 return (cs, eTupleK as)
          | otherwise                       = do --traceM (" ## subkwd Star - Star: " ++ prstr (tStar KRow r) ++ " [" ++ prstrs seen ++ "] ≈ " ++ prstr (tStar KRow r2))
                                                 match (eDot (f attrKW)) seen r
        match f seen r1@TNil{}              = do --traceM (" ## subkwd Nil - Star: " ++ prstr (tNil KRow) ++ " [" ++ prstrs seen ++ "] ≈ " ++ prstr (tStar KRow r2))
                                                 (cs,as) <- subkwd fx env info f seen r1 r2
                                                 return (cs, eTupleK as)

subkwd fx env info f seen r1 TNil{}            = term f seen r1
  where term f seen (TUni _ tv)             = do --traceM (" ## subkwd Var - Nil: " ++ prstr (tVar tv) ++ " [" ++ prstrs seen ++ "] ≈ " ++ prstr (tNil KRow))
                                                 r1 <- pure $ tNil KRow
                                                 unify env info (tUni tv) r1
                                                 term f seen (tNil KRow)
        term f seen row
          | Just (n,t,_,r) <- rowEntryView row
                                            = if n `elem` seen
                                                then term f (seen\\[n]) r
                                                else kwdUnexpected info n
        term f seen (TStar _ _ r)           = do --traceM (" ## subkwd Star - Nil: " ++ prstr (tStar KRow r) ++ " [" ++ prstrs seen ++ "] ≈ " ++ prstr (tNil KRow))
                                                 term f seen r
        term f seen (TNil _ _)              = do --traceM (" ## subkwd Nil - Nil: " ++ prstr (tNil KRow) ++ " [" ++ prstrs seen ++ "] ≈ " ++ prstr (tNil KRow))
                                                 return ([], KwdNil)

subkwdRow fx env info f seen r1 n2 t2 mbd r2
                                            = do (cs1,e) <- pick f seen r1
                                                 r1 <- usubst r1
                                                 r2 <- usubst r2
                                                 (cs2,as) <- subkwd fx env info f (n2:seen) r1 r2
                                                 return (cs1++cs2, KwdArg n2 e as)
  where pick f seen (TUni _ tv)
          | tv `elem` ufree r2              = conflictingRow tv
          | otherwise                       = do tail <- newUnivarOfKind KRow env
                                                 let r1 = maybe (tRow KRow n2 t2 tail)
                                                                (\d -> tDefRow KRow n2 t2 d tail) mbd
                                                 unify env info (tUni tv) r1
                                                 pick f seen r1
        pick f seen row
          | Just (n,t,_,r) <- rowEntryView row
                                            = if n `elem` seen
                                                then pick f (seen\\[n]) r
                                                else if n /= n2
                                                  then pick f seen r
                                                  else do w <- newWitness
                                                          return ([Sub info env w t t2], eCallVar w [f n])
        pick f seen (TStar _ _ r)           = pick (eDot (f attrKW)) seen r
        pick f seen (TNil _ _)
          | Just d <- mbd                   = inferDefault env fx t2 (defaultExpr d)
          | otherwise                       = kwdNotFound0 env info n2

rowEntryView (TRow _ _ n t d r)        = Just (n,t,d,r)
rowEntryView _                         = Nothing


{-

---- OK:

x.          c,a             a,c                     a = x.a                                 Row!            Row
x.          c,a             c           a           c = x.a                                 Row!            Row
x.          c,a             .           ac                                                  (Row)           Nil
x.          .               .                       .                                       Nil             Nil

---- OK:

x.          c,a*(b*A)       a,b,c,e                 a = (x.)a, ...                          Row!            Row
x.          c,a*(b*A)       b,c,e       a                                                   Star            Row
x.KW.           b*A         b,c,e       a           b = (x.KW.)b                                Row!        Row
x.          c,a*(b*A)       c,e         ab          c = (x.)c, ...                          Row!            Row
x.          c,a*(b*A)       e           abc                                                 Star            Row
x.KW.           b*A         e           abc                                                     StarVar     Row
x.KW.KW.            A       e           abc                             A ~ e,B                 Var         Row
x.KW.KW.            e,B     e           abc         e = (x.KW.KW.)e, ...                        Row!        Row
x.          c,a*(b*(e,B))   .           abce                                                (Row)           Nil
x.          *(b*(e,B))      .           be                                                  Star            Nil
x.KW.           b*(e,B)     .           be                                                      (Row)       Nil
x.KW.           *(e,B)      .           e                                                       Star        Nil
x.KW.KW             e,B     .           e                                                       (Row)       Nil
x.KW.KW             B       .                                           B ~ .                   Var         Nil
                    .       .                                                                   Nil         Nil

x = (c = 1, a = 2, KW = (b = 4, KW = (e = 5)))                          (a = x.a, b = x.KW.b, c = x.c, e = x.KW.KW.e)

---- OK:

x.          c*(b*A)         c*X                     c = x.c                                 Row!            Row
x.          c*(b*A)         *X          c                                                   (Row)           Star
x.          *(b*A)          *X                                                              Star            Star
x.KW.           b*A         *X                      KW = (...)                                  Row         Star
x.KW.           b*A             X                                       X ~ b,Y                 Row             Var
x.KW.           b*A             b,Y                     b = x.KW.b                              Row!            Row
x.KW.           b*A             Y       b                                                       (Row)           Var
x.KW.           *A              Y                                       Y ~ *Z                  StarVar         Var
x.KW.           *A              *Z                      KW = x.KW.KW    A ~ Z                   StarVar         StarVar

x = (c = 1, KW = (b = 4, KW = y))                                       (c = x.c, KW = (b = x.KW.b, KW = x.KW.KW))

---- OK:

x.          c,a*(b*A)       a,b,c*X                 a = (x.)a, ...                          Row!            Row
x.          c,a*(b*A)       b,c*X       a                                                   Star            Row
x.KW.           b*A         b,c*X       a           b = (x.KW.)b, ...                           Row!        Row
x.          c,a*(b*A)       c*X         ab          c = (x.)c, ...                          Row!            Row
x.          c,a*(b*A)       *X          abc                                                 (Row)           Star
x.          *(b*A)          *X          b                                                   Star            Star
x.KW.           b*A         *X          b                                                       (Row)       Star
x.KW.           *A          *X                      KW = (x.KW.)KW      A ~ X                   StarVar     StarVar

x = (c = 1, a = 2, KW = (b = 4, KW = y))                                (a = x.a, b = x.KW.b, c = x.c, KW = x.KW.KW)

---- OK:

x.          c,a*(b*A)       a,b,c,e*X               a = (x.)a, ...                          Row!            Row
x.          c,a*(b*A)       b,c,e*X     a                                                   Star            Row
x.KW.           b*A         b,c,e*X                 b = (x.KW.)b, ...                           Row!        Row
x.          c,a*(b*A)       c,e*X       ab          c = (x.)c, ...                          Row!            Row
x.          c,a*(b*A)       e*X         abc                                                 Star            Row
x.KW.           b*A         e*X         b                                                       Star        Row
x.KW.KW.            A       e*X         b                               A ~ e,B                     Var     Row
x.KW.KW.            e,B     e*X         b           e = (x.KW.KW.)e                                 Row!    Row
x.          c,a*(b*(e,B))   *X          abce                                                (Row)           Star
x.          *(b*(e,B))      *X          be                                                  Star            Star
x.KW.           b*(e,B)     *X          be                                                      (Row)       Star
x.KW.           *(e,B)      *X          e                                                       Star        Star
x.KW.KW.            e,B     *X          e                                                           (Row)   Star
x.KW.KW.            B       *X                                          B ~ *X                      Var     Star
x.KW.KW.            *X      *X                      KW = (x.KW.KW.)KW                               StarVar StarVar

x = (c = 1, a = 2, KW = (b = 4, KW = (e = 5, KW = y)))                  (a = x.a, b = x.KW.b, c = x.c, e = x.KW.KW.e, KW = x.KW.KW.KW)

---- OK:

x.          c,a*A           a,b,c,e*X               a = (x.)a, ...                          Row!        Row
x.          c,a*A           b,c,e*X     a                                                   StarVar     Row
x.KW.           A           b,c,e*X                                     A ~ b,B                 Var     Row
x.KW.           b,B         b,c,e*X                 b = (x.KW.)b, ...                           Row!    Row
x.          c,a*(b,B)       c,e*X       ab          c = (x.)c, ...                          Row!        Row
x.          c,a*(b,B)       e*X         abc                                                 Star        Row
x.KW.           b,B         e*X         b                               B ~ e,C                 Var     Row
x.KW.           b,e,C       e*X         b           e = (x.KW.)e, ...                           Row!    Row
x.          c,a*(b,e,C)     *X          abce                                                (Row)       Star
x.          *(b,e,C)        *X          be                                                  Star        Star
x.KW.           b,e,C       *X          be                                                      (Row)   Star
x.KW.           C           *X                                          C ~ *X                  Var     Star
x.KW.           *X          *X                      KW = (x.KW.)KW                              StarVar StarVar

x = (c = 1, a = 2, KW = (b = 4, e = 5, KW = y))                         (a = x.a, b = x.KW.b, c = x.c, e = x.KW.e, KW = x.KW.KW)

---- OK:

x.          c,a,d*A         a,b,c,e*X               a = (x.)a, ...                          Row!        Row
x.          c,a,d*A         b,c,e*X     a                                                   StarVar     Row
x.KW.           A           b,c,e*X     a                               A ~ b,B                 Var     Row
x.KW.           b,B         b,c,e*X     a           b = (x.KW.)b, ...                           Row!    Row
x.          c,a,d*(b,B)     c,e*X       ab          c = x.c, ...                            Row!        Row
x.          c,a,d*(b,B)     e*X         abc                                                 Star        Row
x.KW.           b,B         e*X         b                               B ~ e,C                 Var     Row
x.KW.           b,e,C       e*X         b           e = x.KW.e, ...                             Row!    Row
x.          c,a,d*(b,e,C)   *X          abce                                                (Row)       Star
x.          d*(b,e,C)       *X          be          KW = (...)                              Row         Star
x.          d*(b,e,C)           X       be                              X ~ d,Y             Row             Var
x.          d*(b,e,C)           d,Y     be              d = (x.)d, ...                      Row!            Row
x.          d*(b,e,C)           Y       bed                                                 (Row)           Var
x.          *(b,e,C)            Y       be                              Y ~ *Z              Star            Var
x.          *(b,e,C)            *Z      be                                                  Star            Star
x.KW.           b,e,C           *Z      be                                                      (Row)       Star
x.KW.           C               *Z                                      C ~ *Z                  Var         Star
x.KW.           *Z              *Z                      KW = (x.KW.)KW                          StarVar     StarVar

x = (c = 1, a = 2, d = 3, KW = (b = 4, e = 5, KW = y))                  (a = x.a, b = x.KW.b, c = x.c, e = x.KW.e, KW = (d = x.d, KW = x.KW.KW))


---- OK:

x.          c,a*A           a,c*X                   a = (x.)a, ...                          Row!        Row
x.          c,a*A           c*X         a           c = (x.)c, ...                          Row!        Row
x.          c,a*A           *X          ac                                                  (Row)       Star
x.          *A              *X                      KW = (x.)KW         A ~ X               StarVar     StarVar

x = (c = 1, a = 2, KW = y)                                              (a = x.a, c = x.c, KW = x.KW)

---- OK:

x.          c,a,d*A         a,c*X                   a = (x.)a, ...                          Row!        Row
x.          c,a,d*A         c*X         a           c = (x.)c, ...                          Row!        Row
x.          c,a,d*A         *X          ac                                                  (Row)       Star
x.          d*A             *X                      KW = (...)                              Row         Star
x.          d*A                 X                                       X ~ d,Y             Row             Var
x.          d*A                 d,Y                     d = (x.)d, ...                      Row!            Row
x.          d*A                 Y       d                                                   (Row)           Var
x.          *A                  Y                                       Y ~ *A              Star            Var
x.          *A                  *A                      KW = (x.)KW                         StarVar         StarVar

x = (c = 1, a = 2, d = 3, KW = y)                                       (a = x.a, c = x.c, KW = (d = x.d, KW = x.KW))

---- OK:

x.          c,a,d*A         a,c*(d*X)               a = (x.)a, ...                          Row!        Row
x.          c,a,d*A         c*(d*X)     a           c = (x.)c, ...                          Row!        Row
x.          c,a,d*A         *(d*X)      ac                                                  (Row)       Star
x.          d*A             *(d*X)                  KW = (...)                              Row         Star
x.          d*A                 d*X                     d = x.d, ...                        Row!            Row
x.          d*A                 *X      d                                                   (Row)           Star
x.          *A                  *X                      KW = (x.)KW     A ~ X               StarVar         StarVar

x = (c = 1, a = 2, d = 3, KW = y)                                       (a = x.a, c = x.c, KW = (d = x.d, KW = x.KW))

---- OK:

x.          c,a*A           a,c*(d*X)               a = (x.)a                               Row!        Row
x.          c,a*A           c*(d*X)     a           c = (x.)c                               Row!        Row
x.          c,a*A           *(d*X)      ac                                                  (Row)       Star
x.          *A              *(d*X)                  KW = (...)                              StarVar     Star
x.          *A                  d*X                                                         Star            Row
x.KW.           A               d*X                                     A ~ d,B             Var             Row
x.KW.           d,B             d*X                     d = x.KW.d                          Row!            Row
x.          *(d,B)              d*X     d                                                   Star            Star
x.KW.           d,B             *X      d                                                   (Row)           Star
x.KW.           B               *X                                      B ~ *X              Var             Star
x.KW.           *X              *X                      KW = x.KW.KW                        StarVar         StarVar

x = (c = 1, a = 2, KW = (d = 3, KW = y))                                (a = x.a, c = x.c, KW = (d = x.KW.d, KW = x.KW.KW))

---- OK:

x.          c,a,d           a*X                     a = x.a                                 Row!        Row
x.          c,a,d           *X          a                                                   (Row)       Star
x.          c,d             *X                      KW = (...)                              Row         Star
x.          c,d                 X                                       X ~ c,Y             Row             Var
x.          c,d                 c,Y                     c = x.c                             Row!            Row
x.          c,d                 Y       c                               Y ~ d,Z             Row             Var
x.          c,d                 d,Z     c               d = x.d                             Row!            Row
x.          c,d                 Z       cd                                                  (Row)           Var
x.          .                   Z                                       Z ~ .               Nil             Var

x = (c = 1, a = 2, d = 3)                                               (a = x.a, KW = (c = x.c, d = x.d))

---- OK:

x.          c,a,d*A         a*X                     a = x.a                                 Row!        Row
x.          c,a,d*A         *X          a                                                   (Row)       Star
x.          c,d*A           *X                      KW = (...)                              Row         Star
x.          c,d*A               X                                       X ~ c,Y             (Row)           Var
x.          c,d*A               c,Y                     c = x.c                             Row!            Row
x.          c,d*A               Y       c                               Y ~ d,Z             (Row)           Var
x.          c,d*A               d,Z     c               d = x.d                             Row!            Row
x.          c,d*A               Z       cd                                                  (Row)           Var
x.          *A                  Z                                       Z ~ *A              Star            Var
x.          *A                  *A                      KW = x.KW                           StarVar         StarVar

x = c = 1, a = 2, d = 3, KW = y)                                        (a = x.a, KW = (c = x.c, d = x.d, KW = x.KW))

-}



{-
subpos 0 (A,B,*R) (A,B,C,D)                     = Arg x.0 $ subpos 1 (B,*R) (B,C,D)                                     f = x.
                                                = Arg x.0 $ Arg x.1 $ subpos 2 (*R) (C,D)
                                                = Arg x.0 $ Arg x.1 $ subpos 0 R (C,D)                                  f = x.2.   R ~ (C,D)
                                                = Arg x.0 $ Arg x.1 $ subpos 0 (C,D) (C,D)
                                                = Arg x.0 $ Arg x.1 $ Arg x.2.0 $ subpos 1 (D) (D)
                                                = Arg x.0 $ Arg x.1 $ Arg x.2.0 $ Arg x.2.1 $ subpos 2 () ()
                                                = Arg x.0 $ Arg x.1 $ Arg x.2.0 $ Arg x.2.1 $ Nil

subpos 0 (A,B,C,D) (A,B,*S)                     = Arg x.0 $ subpos 1 (B,C,D) (B,*S)                                     f = x.
                                                = Arg x.0 $ Arg x.1 $ subpos 2 (C,D) (*S)
                                                = Arg x.0 $ Arg x.1 $ Arg (subpos 2 (C,D) S) Nil
                                                = Arg x.0 $ Arg x.1 $ Arg (subpos 2 (C,D) (C,D)) Nil
                                                = Arg x.0 $ Arg x.1 $ Arg (Arg x.2 $ subpos 3 (D) (D)) Nil
                                                = Arg x.0 $ Arg x.1 $ Arg (Arg x.2 $ Arg x.3 $ subpos 4 () ()) Nil
                                                = Arg x.0 $ Arg x.1 $ Arg (Arg x.2 $ Arg x.3 $ Nil) Nil

subpos 0 (A,*R) (A,B,*S)                        = Arg x.0 $ subpos 1 (*R) (B,*S)                                        f = x.
                                                = Arg x.0 $ subpos 0 R (B,*S)                                           f = x.1.    R ~ (B,*S)
                                                = Arg x.0 $ subpos 0 (B,*S) (B,*S)
                                                = Arg x.0 $ Arg x.1.0 $ subpos 1 (*S) (*S)
                                                = Arg x.0 $ Arg x.1.0 $ Arg w(x.1.1) Nil

-}


----------------------------------------------------------------------------------------------------------------------
-- Variable info
----------------------------------------------------------------------------------------------------------------------

data VInfo                                  = VInfo {
                                                varvars     :: [(TUni,TUni)],
                                                embedded    :: [TUni],
                                                sealed      :: [TUni],
                                                ubounds     :: Map TUni [Type],
                                                lbounds     :: Map TUni [Type],
                                                pbounds     :: Map TUni [(Name,PCon)],
                                                mutattrs    :: Map TUni [Name],
                                                selattrs    :: Map TUni [Name] }

varvar v1 v2 vi                             = vi{ varvars = (v1,v2) : varvars vi }
embed vs vi                                 = vi{ embedded = vs ++ embedded vi }
seal v vi                                   = vi{ sealed = v : sealed vi }
ubound v t vi                               = vi{ ubounds = Map.insertWith (++) v [t] (ubounds vi) }
lbound v t vi                               = vi{ lbounds = Map.insertWith (++) v [t] (lbounds vi) }
pbound v w p vi                             = vi{ pbounds = Map.insertWith (++) v [(w,p)] (pbounds vi) }
mutattr v n vi                              = vi{ mutattrs = Map.insertWith (++) v [n] (mutattrs vi) }
selattr v n vi                              = vi{ selattrs = Map.insertWith (++) v [n] (selattrs vi) }

lookup' v m                                 = maybe [] id $ Map.lookup v m

varinfo cs                                  = f cs (VInfo [] [] [] Map.empty Map.empty Map.empty Map.empty Map.empty)
  where
    f (Cast _ _ (TUni _ v1) (TUni _ v2) : cs)
      | v1 == v2                            = f cs
      | otherwise                           = f cs . varvar v1 v2
    f (Cast _ _ (TUni _ v) t : cs)          = f cs . ubound v t . embed (ufree t)
    f (Cast _ _ t (TUni _ v) : cs)          = f cs . lbound v t . embed (ufree t)
    f (Sub _ _ _ (TUni _ v1) (TUni _ v2) : cs)
      | v1 == v2                            = f cs
      | otherwise                           = f cs . varvar v1 v2
    f (Sub _ _ _ (TUni _ v) t : cs)         = f cs . ubound v t . embed (ufree t)
    f (Sub _ _ _ t (TUni _ v) : cs)         = f cs . lbound v t . embed (ufree t)
    f (Proto _ _ w (TUni _ v) p : cs)       = f cs . pbound v w p . embed (ufree p)
    f (Proto _ _ w t p : cs)
      | not $ null vs                       = f cs . embed (vs ++ ufree p)
      where vs                              = nub $ ufree t
    f (Mut _ _ (TUni _ v) n t : cs)         = f cs . mutattr v n . embed (ufree t)
    f (Sel _ _ _ (TUni _ v) n t : cs)       = f cs . selattr v n . embed (ufree t)
    f (Sel _ _ _ (TTuple _ _ TUni{}) _ _ : cs)
                                            = f cs
    f (Seal _ _ (TUni _ v) : cs)            = f cs . seal v
    f []                                    = Just
    f (_ : cs)                              = \_ -> Nothing

-- Keep adjacency lists in closure insertion order. The indexes avoid repeated
-- scans without changing the first cycle found or the returned edge order.
varclose xys                                = clos [] IntMap.empty IntMap.empty IntMap.empty xys
  where clos cl _ _ _ []                    = Right cl
        clos cl seen down up ((x,y):xys)
          | uvid y `IntSet.member` outgoing = clos cl seen down up xys
          | not $ null common               = Left (x,y:common)
          | otherwise                       = clos ((x,y):cl) seen' down' up' (new_below++new_above++xys)
          where outgoing                    = IntMap.findWithDefault IntSet.empty (uvid x) seen
                below_x                     = IntMap.findWithDefault [] (uvid x) down
                above_y                     = IntMap.findWithDefault [] (uvid y) up
                above_y_set                 = IntMap.findWithDefault IntSet.empty (uvid y) seen
                common                      = filter (\v -> uvid v `IntSet.member` above_y_set) below_x
                new_below                   = [ (w,y) | w <- below_x ]
                new_above                   = [ (x,v) | v <- above_y ]
                seen'                       = IntMap.insert (uvid x) (IntSet.insert (uvid y) outgoing) seen
                down'                       = IntMap.insertWith (++) (uvid y) [x] down
                up'                         = IntMap.insertWith (++) (uvid x) [y] up

below x cl                                  = [ v | (v,w) <- cl, w==x ]
above y cl                                  = [ w | (v,w) <- cl, v==y ]

-- Reuse ordered adjacency lists throughout this simplification pass.
gsimp vi cl obs xys                         = go (IntSet.fromList $ map uvid obs) xys
  where ups                                 = foldr (\(x,y) -> IntMap.insertWith (++) (uvid x) [y]) IntMap.empty cl
        downs                               = foldr (\(x,y) -> IntMap.insertWith (++) (uvid y) [x]) IntMap.empty cl
        above' x                            = IntMap.findWithDefault [] (uvid x) ups
        below' x                            = IntMap.findWithDefault [] (uvid x) downs
        go obs []                           = []
        go obs ((x,y):xys)
          | not subsumed                    = go obs xys
          | x_obs && y_obs                  = go obs xys
          | x_obs                           = (x,y) : go (IntSet.insert (uvid y) obs) xys
          | y_obs                           = (x,y) : go (IntSet.insert (uvid x) obs) xys
          | otherwise                       = (x,y) : go (IntSet.insert (uvid x) obs) xys
          where subsumed                    = (above' x \\ [y]) `eq` above' y && (below' y \\ [x]) `eq` below' x &&
                                              lookup' x (ubounds vi) `subset` lookup' y (ubounds vi) && lookup' y (lbounds vi) `subset` lookup' x (lbounds vi) &&
                                              rng (lookup' x (pbounds vi)) `eq` rng (lookup' y (pbounds vi))
                x_obs                       = uvid x `IntSet.member` obs
                y_obs                       = uvid y `IntSet.member` obs
        a `eq` b                            = a `subset` b && b `subset` a
        a `subset` b                        = all (`elem` b) a

instwild env k (TWild _)                = newUnivarOfKind k env
instwild env _ (TFun l e p k t)         = TFun l <$> instwild env KFX e <*> instwild env PRow p <*> instwild env KRow k <*> instwild env KType t
instwild env _ (TTuple l p k)           = TTuple l <$> instwild env PRow p <*> instwild env KRow k
instwild env _ (TOpt l t)               = TOpt l <$> instwild env KType t
instwild env _ (TCon l c)               = TCon l <$> instwildcon env c
instwild env _ (TRow l k n t d r)       = TRow l k n <$> instwild env KType t <*> pure d <*> instwild env k r
instwild env _ (TStar l k r)            = TStar l k <$> instwild env k r
instwild env k t                        = return t

instwildcon env c                       = case tconKind (tcname c) env of
                                            KFun ks _ -> TC (tcname c) <$> sequence [ instwild env k t | (k,t) <- ks `zip` tcargs c ]
                                            _ -> return $ TC (tcname c) []


mkGLB env (v,ts)
  | Just t <- glbfold env ts'           = do t <- instwild env KType t
                                             --traceM ("   glb " ++ prstrs ts ++ " = " ++ prstr t)
                                             return (v, t)
  | otherwise                           = tyerrs ts ("No common subtype:")
  where ts'                             = map schematic ts


mkLUB env (v,ts)
  | Just t <- lubfold env ts'           = do t <- instwild env KType t
                                             --traceM ("   lub " ++ prstrs ts ++ " = " ++ prstr t)
                                             return (v, t)
  | otherwise                           = tyerrs ts ("No common supertype:")
  where ts'                             = map schematic ts


----------------------------------------------------------------------------------------------------------------------
-- Improvement
----------------------------------------------------------------------------------------------------------------------

-- Check if the deferred constraint set should be resubmitted
-- Unify all var cycles
-- Perform G-simplification on internal variables
-- Check that there's at least one non-embedded variable
-- For all non-embedded variables: replace multiple lower/upper con bounds with a LUB/GLB
-- For non-embedded variables with a single lower/upper bound: replace with bound if not negative/positive
-- For non-embedded variables with multiple protocol constraints: identify equal and subtype-related protocols

-- After improvement:
--  headvar is defined
--  Cast/Sub bound is either TUni (upper), TCon, TNone (lower), TOpt (upper) or TFX
--  acyclic
--  G-minimal (constrained vars are observable)
--  S-minimal (constrained vars are invariant)
--  just single upper/lower bounds
--  no closed upper/lower bounds
--  no redundant Proto
--  no Sel/Mut covered by Cast/Sub/Proto bounds


instance Pretty (TUni, [Type]) where
    pretty (uv, ts)                     = pretty uv <+> text "<" <+> pretty ts

instance Pretty [Type] where
    pretty ts                           = brackets (commaSep pretty ts)

instance Pretty (TUni, Type) where
    pretty (uv, t)                      = pretty uv <+> text "~" <+> pretty t

improve                                 :: Env -> TEnv -> Equations -> Constraints -> TypeM (Constraints,Equations)
improve env te eq []                    = return ([], eq)
improve env te eq cs
  | Nothing <- info                     = do --traceM ("  *Resubmit " ++ show (length cs))
                                             simplify' env te eq cs
  | Left (v,vs) <- closure              = do --traceM ("  *Unify cycle " ++ prstr v ++ " = " ++ prstrs vs)
                                             sequence [ unify env (noinfo 12) (tUni v) (tUni v') | v' <- vs ]
                                             simplify' env te eq cs
  | not $ null gsimple                  = do --traceM ("  *G-simplify " ++ prstrs [ (v,tUni v') | (v,v') <- gsimple ])
                                             --traceM ("  *obsvars: " ++ prstrs obsvars)
                                             --traceM ("  *varvars: " ++ prstrs (varvars vi))
                                             sequence [ unify env (noinfo 13) (tUni v) (tUni v') | (v,v') <- gsimple ]
                                             simplify' env te eq cs
  | not $ null cyclic                   = tyerrs cyclic ("Cyclic subtyping:")
  | not $ null (multiUBnd++multiLBnd)   = do ub <- mapM (mkGLB env) multiUBnd   -- GLB of the upper bounds
                                             lb <- mapM (mkLUB env) multiLBnd   -- LUB of the lower bounds
                                             --traceM ("  *GLB " ++ prstrs ub)
                                             --traceM ("  *LUB " ++ prstrs lb)
                                             simplify' env te eq (replace ub lb cs)
  | not $ null posLBnd                  = do --traceM ("  *S-simplify (dn) " ++ prstrs posLBnd)
                                             --traceM ("   posnames "  ++ prstrs (posnames $ envX env))
                                             sequence [ unify env (noinfo 15) (tUni v) t | (v,t) <- posLBnd ]
                                             simplify' env te eq cs
  | not $ null negUBnd                  = do --traceM ("  *S-simplify (up) " ++ prstrs negUBnd)
                                             --traceM ("   posnames "  ++ prstrs (posnames $ envX env))
                                             sequence [ unify env (noinfo 16) (tUni v) t | (v,t) <- negUBnd ]
                                             simplify' env te eq cs
  | not $ null closUBnd                 = do --traceM ("  *Simplify upper closed bound " ++ prstrs closUBnd)
                                             sequence [ unify env (noinfo 17) (tUni v) t | (v,t) <- closUBnd ]
                                             simplify' env te eq cs
  | not $ null closLBnd                 = do --traceM ("  *Simplify lower closed bound " ++ prstrs closLBnd)
                                             sequence [ unify env (noinfo 18) (tUni v) t | (v,t) <- closLBnd ]
                                             simplify' env te eq cs
  | not $ null redEq                    = do --traceM ("  *(Context red) " ++ prstrs (bound redEq))
                                             sequence [ unify env (noinfo 19) t1 t2 | (t1,t2) <- redUni ]
                                             simplify' env te (redEq++eq) (remove (bound redEq) cs)
  | not $ null dots                     = do --traceM ("  *Implied mutation/selection solutions " ++ prstrs dots)
                                             (eq',cs') <- solveDots mutC selC selP cs
                                             simplify' env te (eq'++eq) cs'
  | not $ null redSeal                  = do --traceM ("  *removing redundant Seal constraints on: " ++ prstrs redSeal)
                                             return (filterOut redSeal cs, eq)
  | otherwise                           = do --traceM ("  *improvement done " ++ show (length cs))
                                             return (cs, eq)
  where info                            = varinfo cs
        Just vi                         = info
        closure                         = varclose (varvars vi)
        Right vclosed                   = closure
        (vvsL,vvsU)                     = unzip vclosed
        gsimple                         = gsimp vi vclosed obsvars (varvars vi)
        multiUBnd                       = [ (v,ts) | (v,ts) <- multiUBounds cs, noEmbed v, noLOpt v ]
        multiLBnd                       = [ (v,ts) | (v,ts) <- multiLBounds cs, noEmbed v ]
        lowerBnd                        = [ (v,t) | (v,t) <- lowerBounds, noEmbed v ]
        upperBnd                        = [ (v,t) | (v,t) <- upperBounds, noEmbed v ]
        lowerBounds                     = mapMaybe (effectBound lubfold) $ Map.assocs (lbounds vi)
        upperBounds                     = mapMaybe (effectBound glbfold) $ Map.assocs (ubounds vi)
        -- Summarize semantic effect bounds for solution preferences, without
        -- changing their relations or the types of their conversion witnesses.
        effectBound combine (v,ts)
          | uvkind v == KFX             = (\t -> (v,t)) <$> combine env (nub ts)
          | [t] <- ts                   = Just (v,t)
          | otherwise                   = Nothing
        posLBnd                         = [ (v,t) | (v,t) <- lowerBnd, v `notElem` negvars, implAll env (lookup' v $ pbounds vi) t ]
        negUBnd                         = [ (v,t) | (v,t) <- upperBnd, v `notElem` posvars, implAll env (lookup' v $ pbounds vi) t, noDots vi v, castUpper v t ]
        -- Effect Sub bounds can require adapters, whereas Cast preserves the
        -- representation. Do not commit to an upper bound before its incoming
        -- casts are known to permit it.
        castUpper v t                   = uvkind v /= KFX || and
                                             [castable env' source t | (env',source) <- lookup' v castSources]
        castSources                     = Map.fromListWith (++)
                                             [(v,[(env',source)]) | Cast _ env' source (TUni _ v) <- cs, uvkind v == KFX]
        closLBnd                        = [ (v,t) | (v,t) <- lowerBounds, upClosed env t, implAll env (lookup' v $ pbounds vi) t ]
        closUBnd                        = [ (v,t) | (v,t) <- upperBounds, dnClosed env t, implAll env (lookup' v $ pbounds vi) t, noDots vi v ]
        (redEq,redUni)                  = ctxtReduce env cs
        mutC                            = findBoundAttrs env (mutattrs vi) (ubounds vi)
        selC                            = findBoundAttrs env (selattrs vi) (ubounds vi)
        selP                            = findWitAttrs env (selattrs vi) (pbounds vi)
        dots                            = dom mutC ++ dom selC ++ dom selP
        pvars                           = Map.keys (pbounds vi) ++ ufree (Map.elems (pbounds vi))
        dotvars                         = Map.keys (selattrs vi) ++ Map.keys (mutattrs vi)
        (posvars0,negvars0)             = polvars te `polcat` polvars env
        (posvars,negvars)               = (posvars0++vvsL, negvars0++vvsU)
        obsvars                         = posvars0 ++ negvars0 ++ pvars ++ dotvars ++ embedded vi ++ sealed vi
        boundvars                       = Map.keys (ubounds vi) ++ Map.keys (lbounds vi)
        boundprot                       = ufree (Map.elems $ ubounds vi) ++ ufree (Map.elems $ lbounds vi)
        cyclic                          = if null (boundvars\\boundprot) then [ c | c <- cs, headvar c `elem` boundvars ] else []
        redSeal                         = sealed vi \\ (posvars ++ negvars ++ embedded vi ++ Map.keys (ubounds vi) ++ Map.keys (lbounds vi)
                                          ++ Map.keys (pbounds vi) ++ Map.keys (mutattrs vi) ++ Map.keys (selattrs vi))
        noEmbed v                       = v `notElem` embedded vi
        noLOpt v                        = not $ any optCon $ lookup' v (lbounds vi)
          where optCon TNone{}                  = True
                optCon TOpt{}                   = True
                optCon _                        = False

-- This improvement produces Cast bounds; witnessed effect conversions must
-- stay separate. For ordinary types, retain the existing bound aggregation.
multiUBounds cs                         = Map.assocs $ Map.map deOpt $ Map.filter ((>1) . length) $ bnds cs
  where
    bnds []                             = Map.empty
    bnds (Cast _ _ TUni{} TUni{} : cs)  = bnds cs
    bnds (Cast _ _ TUni{} (TOpt _ TUni{}) : cs) = bnds cs
    bnds (Cast _ env (TUni _ v) t : cs) = Map.insertWith (++) v [t] $ bnds cs
    bnds (Sub _ _ _ TUni{} TUni{} : cs) = bnds cs
    bnds (Sub _ _ env TUni{} (TOpt _ TUni{}) : cs) = bnds cs
    bnds (Sub _ _ _ (TUni _ v) t : cs)
      | uvkind v /= KFX                = Map.insertWith (++) v [t] $ bnds cs
    bnds (_ : cs)                       = bnds cs

    deOpt ts                            = if all isOpt ts then ts else map unOpt ts
      where isOpt TOpt{}                = True
            isOpt _                     = False
            unOpt (TOpt _ t)            = t
            unOpt t                     = t


multiLBounds cs                         = Map.assocs $ Map.map deEnv $ Map.filter ((>1) . length) $ bnds cs
  where
    bnds []                             = Map.empty
    bnds (Cast _ _ TUni{} TUni{} : cs)  = bnds cs
    bnds (Cast _ env t (TUni _ v) : cs) = Map.insertWith (++) v [(env,t)] $ bnds cs
    bnds (Sub _ _ _ TUni{} TUni{} : cs) = bnds cs
    bnds (Sub _ env _ t (TUni _ v) : cs)
      | uvkind v /= KFX                = Map.insertWith (++) v [(env,t)] $ bnds cs
    bnds (_ : cs)                       = bnds cs

    deEnv envts
      | length ts == 1                  = ts
      | otherwise                       = map deVar envts
      where ts                          = nub [ t | (env,t) <- envts ]
            deVar (env,TVar _ v)        = tCon (findTVBound env v)
            deVar (env,t)               = t


dnClosed env (TCon _ c)                 = isActor env (tcname c)
dnClosed env (TFX _ FXPure)             = True
dnClosed env (TNone _)                  = True
dnClosed env (TNil _ _)                 = True
dnClosed env _                          = False

upClosed env (TFX _ FXProc)             = True
upClosed env (TOpt _ _)                 = True
upClosed env (TNil _ _)                 = True
upClosed env _                          = False

findBoundAttrs env attrs bounds         = [ ((v,n),wsc) | (v,ns) <- Map.assocs attrs, n <- ns, wsc <- bounds' v n ]
  where bounds' v n                     = [ wsc | TCon _ c <- lookup' v bounds, Just wsc <- [findAttr env c n] ]
findWitAttrs env attrs bounds           = [ ((v,n), (p, wexpr ws $ eVar w)) | (v,ns) <- Map.assocs attrs, n <- ns, (w,p,ws) <- bounds' v n ]
  where bounds' v n                     = [ (w,p,ws) | (w,p0) <- lookup' v bounds, (ws,p) <- findAncestry env p0, n `elem` conAttrs env (tcname p) ]


implAll env [] t                        = True
implAll env ps t@TCon{}                 = and [ hasWitness env t p | (w,p) <- ps ]
implAll env ps t@TFX{}                  = and [ hasWitness env t p | (w,p) <- ps ]
implAll env ps t@TOpt{}                 = all ((`elem` (qnIdentity : map fst optionalWits)) . tcname . snd) ps
implAll env ps (TTuple _ p k)
  | all ((== qnBoolProtocol) . tcname . snd) ps = True
  | Just _ <- tupleComponents p k       = all ((`elem` map tcname tupleProtos) . tcname . snd) ps
implAll env ps t                        = False

noDots vi v                             = null (lookup' v $ selattrs vi) && null (lookup' v $ mutattrs vi)

-- Aggregated bounds use Cast. Effect Sub constraints can require conversions,
-- so retain their original endpoints and witnesses throughout this improvement.
replace ub lb cs                        = ubs ++ lbs ++ cs'
  where
    (vss,cs')                           = unzip $ map repl cs
    vs                                  = nubBy (\a b -> fst a == fst b) (concat vss)
    ubs                                 = [ Cast info env (tUni v) t | (v,env) <- vs, Just t <- [lookup v ub] ]
    lbs                                 = [ Cast info env t (tUni v) | (v,env) <- vs, Just t <- [lookup v lb] ]
    info                                = noinfo 14

    repl c@(Cast _ _ TUni{} TUni{})           = ([], c)
    repl c@(Cast _ _ TUni{} (TOpt _ TUni{}))  = ([], c)
    repl (Cast info env (TUni _ v) t)
      | Just t' <- lookup v ub                = ([(v,env)], Cast info env t' t)
    repl (Cast info env t (TUni _ v))
      | Just t' <- lookup v lb                = ([(v,env)], Cast info env t t')
    repl c@(Sub _ _ _ TUni{} TUni{})          = ([], c)
    repl c@(Sub _ _ _ TUni{} (TOpt _ TUni{})) = ([], c)
    repl (Sub info env w (TUni _ v) t)
      | uvkind v /= KFX, Just t' <- lookup v ub = ([(v,env)], Sub info env w t' t)
    repl (Sub info env w t (TUni _ v))
      | uvkind v /= KFX, Just t' <- lookup v lb = ([(v,env)], Sub info env w t t')
    repl c                                    = ([], c)


solveDots mutC selC selP cs             = do (eqs,css) <- unzip <$> mapM solveDot cs
                                             return (concat eqs, concat css)
  where solveDot c@(Mut _ env (TUni _ v) n _)
          | Just w <- lookup (v,n) mutC = solveMutAttr w c >> return ([], [])
        solveDot c@(Sel _ _ env (TUni _ v) n _)
          | Just w <- lookup (v,n) selC = solveSelAttr w c
          | Just w <- lookup (v,n) selP = solveSelWit w c
        solveDot c                      = return ([], [c])

instance Pretty (TUni,Name) where
    pretty (v,n)                        = pretty v Pretty.<> text "." Pretty.<> pretty n

ctxtReduce                              :: Env -> Constraints -> (Equations, [(Type,Type)])
ctxtReduce env cs                       = ctxtRed env (multiPBounds cs)

multiPBounds cs                         = Map.assocs $ f cs Map.empty
  where
    f []                                = Map.filter ((>1) . length)
    f (Proto _ env w (TUni _ v) p : cs) = f cs . Map.insertWith (++) v [(w, p, qlevel env)]
    f (_ : cs)                          = f cs

ctxtRed                                 :: Env -> [(TUni, [(Name, PCon, Int)])] -> (Equations, [(Type,Type)])
ctxtRed env multiPBnds                  = (concat eqs, concat unis)
  where (eqs,unis)                      = unzip $ map red multiPBnds
        red (v,wps)                     = imp v [] [] [] wps
        imp v eq uni wps ((w,p,i):wps')
          | (e,p',j):_ <- hits          = --trace ("  *" ++ prstr w ++ " (level " ++ show i ++ ") covered by " ++ prstr e ++ " (level " ++ show j ++ ")") $
                                          imp v (Eqn (min i j) w (monotype $ proto2type (tUni v) p) e : eq) ((tcargs p `zip` tcargs p') ++ uni) wps wps'
          | otherwise                   = --trace ("   (Not covered: " ++ prstr p ++ " in context " ++ prstrs [ w | (w,_,_) <- wps++wps' ] ++ ")") $
                                          imp v eq uni ((w,p,i):wps) wps'
          where hits                    = [ (wf $ eVar w', vsubst s p', j) | (w',p0,j) <- wps++wps', j <= i, Just (wf,p') <- [findAncestor env p0 (tcname p)] ]
                s                       = [(tvSelf,tUni v)]
        imp v eq uni wps []             = (reverse eq, uni)

remove ws []                            = []
remove ws (Proto _ _ w t p : cs)
  | w `elem` ws                         = remove ws cs
remove ws (c : cs)                      = c : remove ws cs


filterOut vs cs                         = filter preserve cs
  where preserve (Seal _ _ (TUni _ v))  = v `notElem` vs
        preserve _                      = True


----------------------------------------------------------------------------------------------------------------------
-- Misc.
----------------------------------------------------------------------------------------------------------------------

px0:px1:px2:_                           = xNames

app tx e []                             = e
app (TFun _ fx p k _) e es              = Lambda NoLoc p' k' (Call NoLoc e (exp2arg es (pArg p')) (kArg k')) fx
  where (p',k')                         = (pPar pNames p, kPar attrKW k)
app tx e es                             = Call NoLoc e (exp2arg es PosNil) KwdNil

app2nd (Just Static) tx e es            = app tx e es
app2nd (Just Property) tx e es          = app tx e es
app2nd Nothing tx e es                  = app tx e es
app2nd _ tx e []                        = e
app2nd _ tx e es                        = Lambda NoLoc p' k' (Call NoLoc e (PosArg pSelf (exp2arg es pArgs)) (kArg k')) fx
  where TFun _ fx p k _                 = tx                    -- If it already takes a first argument, it must be a function!
        (p',k')                         = (pPar pNames p, kPar attrKW k)
        PosArg pSelf pArgs              = pArg p'

-- An effect witness transforms functions and is generic in both argument
-- rows and the result. Effects themselves are never passed as runtime values.
effectType TFX{} = True
effectType (TVar _ v) = tvkind v == KFX
effectType (TUni _ v) = uvkind v == KFX
effectType _ = False

effectWitnessSchema fx1 fx2 = tSchema (map qbind [a,b,c]) $ wFun (fun fx1) (fun fx2)
  where fun fx = tFun fx (tVar a) (tVar b) (tVar c)
        a0:b0:c0:_ = tvarSupply \\ vfree [fx1,fx2]
        a = a0{ tvkind = PRow }
        b = b0{ tvkind = KRow }
        c = c0{ tvkind = KType }

idwit env w t1 t2                       = mkEqn env w (wFun t1 t2) (eLambda [(px0,t1)] (eVar px0))

rowFun PRow r1 r2                       = tFun fxPure (posRow (tTupleP r1) posNil) kwdNil (tTupleP r2)
rowFun KRow r1 r2                       = tFun fxPure (posRow (tTupleK r1) posNil) kwdNil (tTupleK r2)

compWit t w1 w2                         = eLambda [(px0,t)] (eCallVar w1 [eCallVar w2 [eVar px0]])

rowWit PRow n t r wt wr                 = eLambda [(px0,tTupleP $ posRow t r)] eTup
  where eTup                            = Paren l0 $ Tuple l0 (PosArg e1 (PosStar e2)) KwdNil
        e1                              = eCall (eVar wt) [DotI l0 (eVar px0) 0]
        e2                              = eCall (eVar wr) [RestI l0 (eVar px0) 0]
rowWit KRow n t r wt wr                 = eLambda [(px0,tTupleK $ kwdRow n t r)] eTup
  where eTup                            = Paren l0 $ Tuple l0 PosNil (KwdArg n e1 (KwdStar e2))
        e1                              = eCall (eVar wt) [Dot l0 (eVar px0) n]
        e2                              = eCall (eVar wr) [Rest l0 (eVar px0) n]

wFun t1 t2                              = tFun fxPure (posRow t1 posNil) kwdNil t2
