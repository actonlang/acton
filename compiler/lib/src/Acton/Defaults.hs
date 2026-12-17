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

module Acton.Defaults (
    declareDefaults, qualifyInterfaceDefaults, qualifyDefaultExprExcept,
    checkIndependentDefaults, noDefaultsP, noDefaultsK
) where

-- Parameter-default metadata, visibility, and definition-site name handling.
-- Expression inference and constraint solving remain in Acton.Types.

import Control.DeepSeq (deepseq)
import Data.List (nub, nubBy, intersect)
import qualified Data.Set as Set
import Utils
import Acton.Syntax
import Acton.Names
import Acton.NameInfo
import Acton.Env
import Acton.TypeEnv (qualWits)
import Acton.Transform (termsubst)
import Acton.Embed (embedExprs)

qualifyInterfaceDefaults                :: EnvF x -> TEnv -> TEnv
qualifyInterfaceDefaults env          = qualifyBindings isPublicName
  where qualifyBindings visible        = map (\(n,i) -> (n, qualifyInfo (visible n) i))
        qualifyInfo exported           = info
          where
            members                        = qualifyBindings (\n -> exported && not (isHidden n))
            inherited us te result
              | exported                   = members inheritedMembers `deepseq` result
              | otherwise                  = result
              where inheritedMembers       = nubBy (\(n,_) (n',_) -> n == n') $
                                               [(n,i) | (n,i) <- reverse (parentTEnv env us), n `notElem` dom te]
            info (NVar t)           = NVar (qualifyType t)
            info (NSVar t)          = NSVar (qualifyType t)
            info (NDef sc d doc)    = NDef (qualifySchema sc) d doc
            info (NSig sc d doc)    = NSig (qualifySchema sc) d doc
            info (NAct q ps us te f doc)= inherited us te $ NAct (map qualifyQBind q) (mapActorParams (qualifyTypeIn q) (qualifyTypeIn q) ps) (map qualifyWTCon us)
                                                   (members te) f doc
            info (NClass q cs te f doc)
                                            = inherited cs te $ NClass (map qualifyQBind q) (map qualifyWTCon cs)
                                                     (members te) f doc
            info (NProto q ps te doc)
                                            = inherited ps te $ NProto (map qualifyQBind q) (map qualifyWTCon ps)
                                                     (members te) doc
            info (NType q t doc)     = NType (map qualifyQBind q) (qualifyTypeIn q t) doc
            info (NExt q c ps te os doc)
                                            = NExt (map qualifyQBind q) (qualifyTCon c) (map qualifyWTCon ps)
                                                   (members te) os doc
            info (NTVar k c ps)      = NTVar k (qualifyTCon c) (map qualifyTCon ps)
            info i                   = i

            qualifySchema (TSchema l q t)   = TSchema l (map qualifyQBind q) (qualifyTypeIn q t)
            qualifyQBind (QBind v cs)       = QBind v (map qualifyTCon cs)
            qualifyTCon (TC q ts)           = TC q (map qualifyType ts)
            qualifyWTCon (path,c)           = (path, qualifyTCon c)

            qualifyType                     = qualifyTypeWith []
            qualifyTypeIn q                 = qualifyTypeWith [ w | (w,_) <- qualWits env q ]
            qualifyTypeWith ws         = qualify Set.empty
              where
                -- Inspect alias defaults without changing the exported type's spelling.
                qualify seen (TCon l tc@(TC q ts))
                      | exported, key `Set.notMember` seen, Just t <- tExpand env tc
                                                    = qualify (Set.insert key seen) t `deepseq` result
                      | otherwise                   = result
                      where key                     = unalias env q
                            result                  = TCon l (TC q (map (qualify seen) ts))
                qualify seen (TFun l fx p k r)
                                                = TFun l (qualify seen fx) (qualify seen p)
                                                         (qualify seen k) (qualify seen r)
                qualify seen (TTuple l p k)
                                                = TTuple l (qualify seen p) (qualify seen k)
                qualify seen (TOpt l t)   = TOpt l (qualify seen t)
                qualify seen (TRow l rk n t d r)
                                                = TRow l rk n (qualify seen t) (fmap (qualifyDefault ws) d)
                                                                (qualify seen r)
                qualify seen (TStar l rk r)
                                                = TStar l rk (qualify seen r)
                qualify seen (TUnboxed l t)
                                                = TUnboxed l (qualify seen t)
                qualify _ t             = t

            -- Keep the presentation expression exactly as written.  Only the
            -- expansion template needs definition-site qualification.
            qualifyDefault ws (DfltExpr e v)
              | exported, q:_ <- filter (isPrivateName . noq) (freeQ value)
                                            = err (loc e) ("Default in exported signature refers to private name " ++ prstr q)
              | otherwise                   = DfltExpr e value
              where value                   = qualifyDefaultExprExcept env ws v

-- Explicit defaults replace the inherited specification; omitted defaults keep it.
declareDefaults                         :: Monad m => PosPar -> KwdPar -> TSchema -> m TSchema
declareDefaults p k sc                  = return sc{sctype=t{posrow=positional slots (posrow t), kwdrow=keywords named (kwdrow t)}}
  where own                             = tFun fxPure (prowOf p) (krowOf k) tNone
        defaults                        = entries (posrow own) ++ entries (kwdrow own)
        t                               = sctype sc
        count                           = length (entries $ posrow t) + length (entries $ kwdrow t)
        slots                           = drop (max 0 (length defaults - count)) defaults
        named                           = [(n,d) | (n,Just d) <- defaults]
        entries (TRow _ _ n _ d r)      = (n,d) : entries r
        entries _                      = []
        positional ((_,d):ds) (TRow l k n t old r)
                                        = TRow l k n t (maybe old Just d) (positional ds r)
        positional _ r                 = r
        keywords ds (TRow l k n t old r) = TRow l k n t (maybe old Just $ lookup n ds) (keywords ds r)
        keywords _ r                   = r

qualifyDefaultExprExcept                :: EnvF x -> [Name] -> Expr -> Expr
qualifyDefaultExprExcept env excluded e
                                        = qexpr $ termsubst subst e
  where subst                           = [ (n, eQVar $ unalias env (NoQ n))
                                          | NoQ n <- nub (freeQ e), n `notElem` excluded,
                                            not (temporaryDefaultRef n), not (qualifierRoot n) ]

        qualifierRoot n                 = any (\(ModName ns) -> take 1 ns == [n]) (qualifiers env)
        temporaryDefaultRef (Internal Tempvar _ _) = True
        temporaryDefaultRef _                      = False

        qexpr (Raise l e t)             = Raise l (qexpr e) t
        qexpr (Var l q@QName{})         = Var l (unalias env q)
        qexpr (Call l f p k)            = Call l (qexpr f) (qposarg p) (qkwdarg k)
        qexpr (Let l ss x)              = Let l (map qstmt ss) (qexpr x)
        qexpr (TApp l f ts)             = TApp l (qexpr f) (unalias env ts)
        qexpr (Async l x)               = Async l (qexpr x)
        qexpr (Await l x)               = Await l (qexpr x)
        qexpr (Index l x i)             = Index l (qexpr x) (qexpr i)
        qexpr (Slice l x s)             = Slice l (qexpr x) (qsliz s)
        qexpr (Cond l x c y)            = Cond l (qexpr x) (qexpr c) (qexpr y)
        qexpr (IsInstance l x c)        = IsInstance l (qexpr x) (unalias env c)
        qexpr (BinOp l x op y)          = BinOp l (qexpr x) op (qexpr y)
        qexpr (CompOp l x ops)          = CompOp l (qexpr x) (map qoparg ops)
        qexpr (UnOp l op x)             = UnOp l op (qexpr x)
        qexpr (Dot l x n)
          | Just m <- isModName env x    = Var l (unalias env $ QName m n)
          | otherwise                   = Dot l (qexpr x) n
        qexpr (Rest l x n)              = Rest l (qexpr x) n
        qexpr (DotI l x i)              = DotI l (qexpr x) i
        qexpr (RestI l x i)             = RestI l (qexpr x) i
        qexpr (Opt l x b)               = Opt l (qexpr x) b
        qexpr (OptChain l x)            = OptChain l (qexpr x)
        qexpr (Lambda l p k x fx)       = Lambda l (qpospar p) (qkwdpar k) (qexpr x) (unalias env fx)
        qexpr (Yield l x)                = Yield l (fmap qexpr x)
        qexpr (YieldFrom l x)            = YieldFrom l (qexpr x)
        qexpr (Tuple l p k)              = Tuple l (qposarg p) (qkwdarg k)
        qexpr (List l xs)                = List l (map qelem xs)
        qexpr (ListComp l x c)           = ListComp l (qelem x) (qcomp c)
        qexpr (Dict l xs)                = Dict l (map qassoc xs)
        qexpr (DictComp l x c)           = DictComp l (qassoc x) (qcomp c)
        qexpr (Set l xs)                 = Set l (map qelem xs)
        qexpr (SetComp l x c)            = SetComp l (qelem x) (qcomp c)
        qexpr (Paren l x)                = Paren l (qexpr x)
        qexpr (Box t x)                  = Box (unalias env t) (qexpr x)
        qexpr (UnBox t x)                = UnBox (unalias env t) (qexpr x)
        qexpr x                          = x

        qposarg (PosArg x p)             = PosArg (qexpr x) (qposarg p)
        qposarg (PosStar x)              = PosStar (qexpr x)
        qposarg PosNil                   = PosNil
        qkwdarg (KwdArg n x k)           = KwdArg n (qexpr x) (qkwdarg k)
        qkwdarg (KwdStar x)              = KwdStar (qexpr x)
        qkwdarg KwdNil                   = KwdNil
        qelem (Elem x)                   = Elem (qexpr x)
        qelem (Star x)                   = Star (qexpr x)
        qassoc (Assoc k v)               = Assoc (qexpr k) (qexpr v)
        qassoc (StarStar x)              = StarStar (qexpr x)
        qcomp (CompFor l p x c)          = CompFor l (qpat p) (qexpr x) (qcomp c)
        qcomp (CompIf l x c)             = CompIf l (qexpr x) (qcomp c)
        qcomp NoComp                     = NoComp
        qsliz (Sliz l x y z)             = Sliz l (fmap qexpr x) (fmap qexpr y) (fmap qexpr z)
        qoparg (OpArg op x)              = OpArg op (qexpr x)

        qpospar (PosPar n t d p)         = PosPar n (unalias env t) (fmap qexpr d) (qpospar p)
        qpospar (PosSTAR n t)            = PosSTAR n (unalias env t)
        qpospar PosNIL                   = PosNIL
        qkwdpar (KwdPar n t d k)         = KwdPar n (unalias env t) (fmap qexpr d) (qkwdpar k)
        qkwdpar (KwdSTAR n t)            = KwdSTAR n (unalias env t)
        qkwdpar KwdNIL                   = KwdNIL

        qstmt (Expr l x)                 = Expr l (qexpr x)
        qstmt (Assign l ps x)            = Assign l (map qpat ps) (qexpr x)
        qstmt (MutAssign l x y)          = MutAssign l (qexpr x) (qexpr y)
        qstmt (AugAssign l x op y)       = AugAssign l (qexpr x) op (qexpr y)
        qstmt (Assert l x msg)           = Assert l (qexpr x) (fmap qexpr msg)
        qstmt (Delete l x)               = Delete l (qexpr x)
        qstmt (Return l x)               = Return l (fmap qexpr x)
        qstmt (If l bs els)              = If l (map qbranch bs) (map qstmt els)
        qstmt (While l x ss els)         = While l (qexpr x) (map qstmt ss) (map qstmt els)
        qstmt (For l p x ss els)         = For l (qpat p) (qexpr x) (map qstmt ss) (map qstmt els)
        qstmt (Try l ss hs els fin)      = Try l (map qstmt ss) (map qhandler hs)
                                                (map qstmt els) (map qstmt fin)
        qstmt (With l items ss)          = With l (map qitem items) (map qstmt ss)
        qstmt (Data l p ss)              = Data l (fmap qpat p) (map qstmt ss)
        qstmt (VarAssign l ps x)         = VarAssign l (map qpat ps) (qexpr x)
        qstmt (After l now x y)          = After l now (qexpr x) (qexpr y)
        qstmt (Signature l ns sc d)      = Signature l ns (unalias env sc) d
        qstmt (Decl l ds)                = Decl l (map qdecl ds)
        qstmt s                          = s

        qbranch (Branch x ss)            = Branch (qexpr x) (map qstmt ss)
        qhandler (Handler ex ss)         = Handler ex (map qstmt ss)
        qitem (WithItem x p)             = WithItem (qexpr x) (fmap qpat p)
        qpat (PWild l t)                  = PWild l (unalias env t)
        qpat (PVar l n t)                 = PVar l n (unalias env t)
        qpat (PParen l p)                 = PParen l (qpat p)
        qpat (PTuple l p k)               = PTuple l (qpospat p) (qkwdpat k)
        qpat (PList l ps p)               = PList l (map qpat ps) (fmap qpat p)
        qpat (PData l n is)               = PData l n (map qexpr is)
        qpospat (PosPat p ps)             = PosPat (qpat p) (qpospat ps)
        qpospat (PosPatStar p)            = PosPatStar (qpat p)
        qpospat PosPatNil                 = PosPatNil
        qkwdpat (KwdPat n p ps)           = KwdPat n (qpat p) (qkwdpat ps)
        qkwdpat (KwdPatStar p)            = KwdPatStar (qpat p)
        qkwdpat KwdPatNil                 = KwdPatNil
        qdecl d@Def{}                    = d{ pos = qpospar (pos d), kwd = qkwdpar (kwd d),
                                               ann = unalias env (ann d), dbody = map qstmt (dbody d) }
        qdecl d@Actor{}                  = d{ bounds = unalias env (bounds d), actorInit = fmap qexpr (actorInit d),
                                               actorParams = mapActorParams qpospar qkwdpar (actorParams d),
                                               dbody = map qstmt (dbody d) }
        qdecl d@Class{}                  = d{ bounds = unalias env (bounds d), dbody = map qstmt (dbody d) }
        qdecl d@Protocol{}               = d{ bounds = unalias env (bounds d), dbody = map qstmt (dbody d) }
        qdecl d@Typedef{}                = d{ texp = unalias env (texp d) }
        qdecl d@Extension{}              = d{ tycon = unalias env (tycon d), bounds = unalias env (bounds d),
                                               dbody = map qstmt (dbody d) }

-- Defaults are expanded at call sites, where parameters and enclosing lexical
-- bindings of the callee are not in scope.  Supporting either kind of
-- dependency requires a provider/closure design; reject them for this first
-- stage instead of allowing a later pass to resolve them in the wrong scope.
checkIndependentDefaults                :: Monad m => EnvF x -> PosPar -> KwdPar -> m ()
checkIndependentDefaults env p k        = checkP [] p
  where checkP seen (PosPar n _ d rest) = check seen d >> checkP (n:seen) rest
        checkP seen (PosSTAR n _)        = checkK (n:seen) k
        checkP seen PosNIL               = checkK seen k

        checkK seen (KwdPar n _ d rest) = check seen d >> checkK (n:seen) rest
        checkK seen (KwdSTAR _ _)        = return ()
        checkK seen KwdNIL               = return ()

        check _ Nothing                  = return ()
        check seen (Just e)
          | n:_ <- free e `intersect` seen
                                            = err (loc e) ("Default value may not depend on parameter " ++ prstr n)
          | n:_ <- free e `intersect` defaultLocalNames env
                                            = err (loc e) ("Default value may not capture enclosing name " ++ prstr n)
          | e':_ <- embedExprs e            = err (loc e') "embed cannot be the default value of a parameter. Give the content a name at the top level of the module and use the name"
          | not (liftableDefault env e)     = err (loc e) "Default value must be a literal, constructor expression, or module-level name"
          | otherwise                       = return ()

-- A default is copied, verbatim in source terms, from its definition into
-- each call that omits the parameter.  Keep that operation easy to explain:
-- permit literals (including recursively literal containers), references to
-- stable module-level values, and constructor applications whose arguments
-- are themselves liftable.  In particular, an arbitrary function or method
-- call is not made into an implicit call-site computation.
liftableDefault                         :: EnvF x -> Expr -> Bool
liftableDefault env                       = lift
  where lift Int{}                        = True
        lift Float{}                      = True
        lift Bool{}                       = True
        lift None{}                       = True
        lift Strings{}                    = True
        lift BStrings{}                   = True
        lift e@Var{}                      = moduleValue e
        lift (Paren _ e)                  = lift e
        lift (UnOp _ op e)                = op `elem` [UPlus, UMinus, BNot] && lift e
        lift (Tuple _ p k)                = liftPos p && liftKwd k
        lift (List _ es)                  = all liftElem es
        lift (Dict _ as)                  = all liftAssoc as
        lift (Set _ es)                   = all liftElem es
        lift (Call _ f p k)               = constructor f && liftPos p && liftKwd k
        lift _                             = False

        liftPos (PosArg e p)              = lift e && liftPos p
        liftPos (PosStar e)               = lift e
        liftPos PosNil                    = True
        liftKwd (KwdArg _ e k)            = lift e && liftKwd k
        liftKwd (KwdStar e)               = lift e
        liftKwd KwdNil                    = True
        liftElem (Elem e)                 = lift e
        liftElem (Star e)                 = lift e
        liftAssoc (Assoc k v)             = lift k && lift v
        liftAssoc (StarStar e)            = lift e

        constructor (TApp _ f _)          = constructor f
        constructor e                     = maybe False (\q -> isClass env q || isActor env q) (exprQName e)

        moduleValue e                     = case exprQName e >>= (`tryQName` env) of
                                                 Just NVar{} -> True
                                                 Just NDef{} -> True
                                                 _           -> False

        exprQName (Var _ q)               = Just q
        exprQName (Dot _ prefix n)         = do m <- isModName env prefix
                                                return (QName m n)
        exprQName _                       = Nothing

noDefaultsP                             :: PosPar -> PosPar
noDefaultsP (PosPar n t _ p)            = PosPar n t Nothing (noDefaultsP p)
noDefaultsP k                           = k

noDefaultsK                             :: KwdPar -> KwdPar
noDefaultsK (KwdPar n t _ k)            = KwdPar n t Nothing (noDefaultsK k)
noDefaultsK k                           = k
