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

{-# LANGUAGE FlexibleInstances #-}
module Acton.Deactorizer where

import Acton.Syntax
import Acton.Names
import Acton.Subst
import Acton.Prim
import Acton.Builtin
import Acton.NameInfo
import Acton.QuickType
import Acton.Env
import Acton.Transform
import Acton.Converter (fromTEnv)
import Utils
import Pretty
import Control.Monad.State.Strict

deactorize                          :: Env0 -> Module -> IO (Module, Env0)
deactorize env0 (Module m imps mdoc b)
                                    = return (Module m imps mdoc (runDeactM $ deactSuite env b), convertModules deactSources (conv env0) env0)
  where env                         = deactEnv m (unkeptFields m env0 b) env0
        deactSources (Derived n s)
          | s == suffixNewact       = [n]
        deactSources _              = []


-- Deactorizing monad
type DeactM a                       = State DeactState a

type DeactState                     = [Int]

runDeactM                           :: DeactM a -> a
runDeactM m                         = evalState m [1..]

type DeactEnv                       = EnvF DeactX

data DeactX                         = DeactX { captureModuleX :: ModName, unkeptX :: [(Name,[Name])], wrappedX :: [Name], stvarsX :: [Name], localsX :: [Name], capturesX :: [(Name,Name)], sampledX :: [Name] }

deactEnv                            :: ModName -> [(Name,[Name])] -> Env0 -> DeactEnv
deactEnv m unkept env0              = setX env0 DeactX{ captureModuleX = m, unkeptX = unkept, wrappedX = [], stvarsX = [], localsX = [], capturesX = [], sampledX = [] }

-- The names that each actor of a module binds without keeping a field for
-- them. The type checker decides which names get a field and lists them in
-- the actor's interface, the witnesses by position. The struct keeps the
-- same names. The module that the deactorizer gets may lack a subclass whose
-- reads made the actor keep a name, and the normalizer adds names of its own.
-- The builtin module has no interface here. Its actors have no parent but
-- Actor, which binds no fields, so the rule applies to the body alone.
unkeptFields                        :: ModName -> Env0 -> Suite -> [(Name,[Name])]
unkeptFields m env b                = [ (n, [ x | x <- dom (envOf inits), not (keeps x) ])
                                      | Decl _ ds <- b, Actor _ n _ _ _ _ body _ _ <- ds,
                                        let inits = [ s | s <- body, not (isDecl s), not (isSig s) ]
                                            keeps = case lookupModuleInfo m env >>= (`moduleLookupName` n) of
                                                Just (NAct _ _ _ te _ _) -> \x -> isWitness x || x `elem` dom te
                                                _ -> keepsField [] body ]

defineAndShadow                     :: TEnv -> DeactEnv -> DeactEnv
defineAndShadow te env              = shadowNames (dom te) $ define te env

shadowNames                         :: [Name] -> DeactEnv -> DeactEnv
shadowNames ns env                  = modX env $ \x -> x{ wrappedX = wrapped env \\ ns, localsX = locals env \\ ns, capturesX = capturesX x `exclude` ns }


wrapped env                         = wrappedX $ envX env

stvars env                          = stvarsX $ envX env

locals env                          = localsX $ envX env

sampled env                         = sampledX $ envX env

setActor wrapped stvars locals captures env = modX env $ \x -> x{ wrappedX = wrapped, stvarsX = stvars, localsX = locals, capturesX = captures, sampledX = [] }

setSampled ns env                   = modX env $ \x -> x{ sampledX = ns ++ sampled env }

clearSampled env                    = modX env $ \x -> x{ sampledX = [] }


-- Deactorize actor declarations -----------------------------------------------------------------------

class Deact a where
    deact                           :: DeactEnv -> a -> DeactM a

instance Deact a => Deact (Maybe a) where
    deact env                       = traverse (deact env)

instance Deact a => Deact [a] where
    deact env                       = traverse (deact env)


deactSuite env []                   = return []
deactSuite env (s : ss)             = do s' <- deact (setSampled ns env) s
                                         ss' <- deactSuite env1 ss
                                         return (samples ++ s' : ss')
  where env1                        = define (envOf s) env
        ns                          = nub $ stvars env `intersect` lamfree s
        samples                     = [ sAssign (pVar n $ typeOf env (eVar n)) (eDot (eVar selfKW) n) | n <- ns ]


instance Deact Stmt where
    deact env s@(Expr _ (NotImplemented _))
                                    = return s
    deact env (Expr l e)            = Expr l <$> deact env e
    deact env (Assign l [p@(PVar _ n _)] e)
      | n `elem` locals env         = MutAssign l (selfRef n) <$> deact env e
      | otherwise                   = Assign l [p] <$> deact env e
      where t                       = typeOf env p
    deact env (MutAssign l tg e)    = MutAssign l <$> deact env tg <*> deact env e
      where t                       = typeOf env tg
    deact env (Pass l)              = return $ Pass l
    deact env (Return l Nothing)    = return $ Return l Nothing
    deact env (Return l (Just e))   = Return l . Just <$> deact env e
    deact env (Break l)             = return $ Break l
    deact env (Continue l)          = return $ Continue l
    deact env (If l bs els)         = If l <$> deact env bs <*> deactSuite env1 els
      where env1                    = clearSampled env
    deact env (While l e b els)     = While l <$> deact env e <*> deactSuite env1 b <*> deactSuite env1 els
      where env1                    = clearSampled env
    deact env (VarAssign l [p@(PVar _ n _)] e)
                                    = MutAssign l (selfRef n) <$> deact env e
      where t                       = typeOf env p
    deact env (After l now e1 e2)   = do delta <- deact env e1
                                         lambda <- deact env $ Lambda l0 PosNIL KwdNIL e2 fxProc
                                         return $ Expr l $ Call l0 (tApp (eQVar prim) [t2]) (PosArg delta $ PosArg lambda PosNil) KwdNil
      where t2                      = typeOf env e2
            t                       = tFun fxProc posNil kwdNil t2
            prim                    = if now then primAFTER_NOWf else primAFTERf
    deact env (Decl l ds)           = do ds1 <- deact env1 ds
                                         return $ Decl l $ ds1 ++ [ newact env1 n q p Nothing | Actor _ n q (ActorParams _ p _) _ _ _ _ _ <- ds,
                                                                                              not (abstractActor env1 $ NoQ n) ]
      where env1                    = define (envOf ds) env
    deact env (Signature l ns t d)  = return $ Signature l ns t d
    deact env s                     = error ("deact unexpected stmt: " ++ prstr s)

instance Deact Decl where
    deact env (Actor l n q (ActorParams _ params KwdNIL) us ini body fin ddoc)
      | inBuiltin env, n == nActor,
        notImplBody body            = return $ Class l n q bases (fromTEnv actorRuntimeEnv ++ [sNotImpl]) NoDec ddoc
      | otherwise                   = do prelude1 <- deactSuite (define (envOf decls) constructorEnv) prelude
                                         super <- traverse (deactActorInitializer initializerEnv (head us)) ini
                                         inits1 <- initialize initializerEnv initializers
                                         decls1 <- deactSuite (define (envOf inits) env1) decls
                                         let _init_ = Def l0 initKW [] (addSelfPar params) KwdNIL (Just tNone) (copies++prelude1++map sExpr (maybe [] (:[]) super)++inits1++[sReturn eNone]) NoDec fxCom Nothing
                                             decls2 = [ Decl l $ map deactMeth ds | Decl l ds <- decls1 ]
                                         return $ Class l n q bases (propsigs ++ requirements ++ [Decl l0 [_init_]] ++ decls2 ++ wraps) fin ddoc
      where env1                    = setActor wrapped stvars locals captures $ define (envOf params ++ abstractScope) $ define (unSig inherited) $ define [(selfKW, NVar t0)] $ defineTVars q env
            constructorEnv          = defineAndShadow (envOf params) env1
            initializerEnv          = define (envOf prelude ++ envOf decls) constructorEnv
            t0                      = tCon $ TC (NoQ n) (map tVar $ qbound q)

            bases                   = us

            (decls,ss)              = partition isDecl body
            inits                   = filter (not . isSig) ss
            -- Shared witnesses must be available to the parent initializer too.
            (prelude,initializers)   = span witnessBinding inits
            witnessBinding (Assign _ [PVar _ n _] _) = isWitness n
            witnessBinding _        = False
            -- The entry of a parent in this module lists every name its body
            -- binds. Leave out those it keeps no field for.
            inherited               = actorInternalEnv [ i | c <- reverse us, i@(x,_) <- actorMembers env c, x `notElem` unkept (tcname c) ]
            unkept (NoQ x)          = fromMaybe [] $ lookup x $ unkeptX $ envX env
            unkept _                = []
            signatures              = [(x,i) | (x,i@NSig{}) <- envOf body, x `notElem` dom (nTerms $ envOf body)]
            abstractScope           = unSig $ actorInternalEnv signatures
            stvars                  = statevars body ++ [n | (n,NSVar _) <- inherited]
            -- Native methods may access any parameter under its existing C field name.
            captures                = [(x,if hasNotImpl body then x else captureField (GName (captureModuleX $ envX env) n) x)
                                      | x <- bound params, capturesParam body x]
            live_vars               = [ x | x <- dom $ envOf inits, x `notElem` unkept (NoQ n) ]
            locals                  = nub $ live_vars ++ bound decls ++ dom inherited ++ dom abstractScope
            wrapped                 = nub $ bound wrapdefs ++ [n | (n,NDef (TSchema _ _ TFun{effect=TFX _ FXProc}) _ _) <- unSig inherited ++ abstractScope]
            wrapdefs                = [ d | Decl _ ds <- decls, d@Def{dname=n, dfx=fx} <- ds, fx == fxProc || fx == fxAction ]

            requirements            = [Signature l0 [x] sc Property | (x,NSig sc _ _) <- signatures, not (isFun $ sctype sc)] ++
                                      fromTEnv internalRequirements
            -- Keep the same slot order as convActorMembers for imported actors.
            (internalRequirements,externalRequirements) = partition internalRequirement $
                                      convActorMembers [(x,public i) | (x,i) <- signatures]
            internalRequirement (_,NSig sc _ _) = effect (sctype sc) /= fxAction

            public (NSig sc dec doc) = NSig (sc{sctype=external $ sctype sc}) dec doc
            external t@TFun{effect=TFX _ FXProc} = t{effect=fxAction}
            external t = t
            isFun TFun{} = True
            isFun _ = False

            propsigs                = [Signature l0 [field] (monotype t) Property | (x,field) <- captures, Just (NVar t) <- [lookup x (envOf params)]] ++
                                      [ Signature l0 [n] (monotype t) Property | (n,t) <- concatMap props inits ]

            props (VarAssign _ p _) = [ (n, t) | PVar _ n (Just t) <- p ]
            props (Assign _ p _)    = [ (n, t) | PVar _ n (Just t) <- p, n `elem` locals ]
            props (If _ bs els)     = restrict (concat $ map props els) (foldr1 intersect [ assigned b | Branch _ b <- bs ])
            props _                 = []

            copies                  = [MutAssign l0 (selfRef field) (eVar x) | (x,field) <- captures]

            -- Field writes and parameter reads use different namespaces until
            -- the field has been initialized, when it shadows the parameter.
            initialize env []       = return []
            initialize env (s:ss)   = do first <- deactSuite visible [target]
                                         rest <- initialize env' ss
                                         return (first ++ rest)
              where visible         = modX env $ \x -> x{ stvarsX = stvarsX x `intersect` localsX x }
                    target          = case s of
                        Assign l [PVar _ n _] e | n `elem` locals -> MutAssign l (selfRef n) e
                        _ -> s
                    fields          = bound s `intersect` locals
                    env'            = modX (define (envOf s) env) $ \x -> x{ localsX = nub (fields ++ localsX x) }

            deactMeth (Def l n q p KwdNIL t b d fx ddoc)
                                    = Def l n' q (addSelfPar p) KwdNIL t b d fx ddoc
              where n'              = if n `elem` wrapped then localName n else n

            wraps                   = fromTEnv externalRequirements ++ [ wrap n q p t | Def _ n q p KwdNIL (Just t) _ _ _ _ <- wrapdefs ]

            wrap n q p t            = Decl l0 [Def l0 n q (addSelfPar p) KwdNIL (Just t) [ret] NoDec fxAction Nothing]
              where ret             = sReturn $ eCall (tApp (eQVar primASYNCf) [t]) [self,lam]
                    lam             = Lambda l0 PosNIL KwdNIL (eCallP (tApp (eDot self $ localName n) (map tVar $ qbound q)) (pArg p)) fxProc
                    self            = eVar selfKW

    deact env (Def l n q p KwdNIL (Just t) b d fx ddoc)
                                    = do b <- deactSuite env1 b
                                         return $ Def l n q p KwdNIL (Just t) b d fx ddoc
      -- envOf omits bindings inside normalized loops. They still shadow actor
      -- constants, whereas assignments to mutable state must retain self.
      where env1                    = shadowNames (assigned b \\ stvars env) $
                                      defineAndShadow (envOf p ++ (envOf b `exclude` stvars env)) $ defineTVars q env

    deact env (Class l n q u b fin ddoc)
                                    = Class l n q u <$> deactSuite env1 b <*> pure fin <*> pure ddoc
      where env1                    = defineTVars (selfQuant (NoQ n) q) env

    deact env d@Typedef{}           = return d

    deact env d                     = error ("deact unexpected decl: " ++ prstr d)

-- Bind the selected superclass constructor to the existing receiver. Keeping
-- the constructor's result type allows its checked argument adapter to survive
-- unchanged; other constructor calls in the arguments still allocate normally.
deactActorInitializer :: DeactEnv -> TCon -> Expr -> DeactM Expr
deactActorInitializer env parent = lower . trans Acton.Transform.env0
  where
    target e = case e of
        Var _ q -> unalias env q == unalias env (tcname parent)
        TApp _ f _ -> target f
        _ -> False
    TFun _ fx pr kr _ = typeInstOf env (tcargs parent) (eQVar $ tcname parent)
    ps = pPar paramNames pr
    ks = kPar attrKW kr
    receiver = eCAST (typeOf env $ eVar selfKW) (tCon parent) (eVar selfKW)
    initialize = Call NoLoc (tApp (eDot (eQVar $ tcname parent) initKW) (tcargs parent))
                     (PosArg receiver $ pArg ps) (kArg ks)
    bound = Lambda NoLoc ps ks (eLet [sExpr initialize] receiver) fx
    lower (Call l f p k) | target f = deact env $ Call l bound p k
    lower (Let l [Assign _ [PVar _ n _] f] e) | target f =
        deact env $ termsubst [(n,bound)] e
    lower _ = error "actor initializer no longer targets its first ancestor"

-- Every constructor is a direct call. The outermost call owns the shared
-- construction context; a nested failure invalidates that entire context.
newact env n q p ddoc               = Def l0 (newactName n) q p KwdNIL (Just t) body NoDec fxCom ddoc
  where t                           = tCon $ TC (NoQ n) (map tVar $ qbound q)
        x                           = eVar g_act
        parent                      = Internal NormPass (packText "construction_parent") 0
        exception                   = Internal NormPass (packText "construction_exception") 0
        body                        = [ sAssign (pVar parent tActor) (call primConstructionBegin []),
                                        sIf [Branch (call primPUSH []) initialize] failed,
                                        sExpr $ call primConstructionEnd [eVar parent],
                                        sReturn x ]
        initialize                  = [ sAssign (pVar g_act t) (eCall (tApp (eQVar primNEWACTOR) [t]) []),
                                        sExpr $ call primConstructionEnter [x] ] ++
                                      [ sExpr $ eCall (tApp (eQVar primInstallFinalizer) [t]) [x] | not (inBuiltin env && n == nActor) ] ++
                                      [ sExpr $ Call l0 (eDot x initKW) (pArg p) KwdNil,
                                        sExpr $ call primConstructionStartup [x] ] ++
                                      [ sExpr $ call primDROP [] ]
        failed                      = [ sAssign (pVar exception tBaseException) (call primPOP []),
                                        sExpr $ call primConstructionAbort [eVar parent, eVar exception],
                                        sExpr $ eCall (tApp (eQVar primRAISE) [tNone]) [eVar exception] ]
        call n es                   = eCall (eQVar n) es

newactQName (QName m n)             = QName m (newactName n)
newactQName (NoQ n)                 = NoQ (newactName n)
newactQName (GName m n)             = GName m (newactName n)

qnName :: QName -> Name
qnName (NoQ n) = n
qnName (QName _ n) = n
qnName (GName _ n) = n

addSelfPar p                        = PosPar selfKW (Just tSelf) Nothing p

selfRef n                           = Dot l0 (Var l0 (NoQ selfKW)) n


-- $ASYNCf : [A] => action(B_Actor, proc()->A) -> Msg[A]
-- $AFTERf : [A] => proc(int,      proc()->A) -> Msg[A]
-- $AWAITf : [A] => proc(Msg[A])              -> A


instance Deact Branch where
    deact env (Branch e ss)         = Branch <$> deact env e <*> deactSuite env1 ss
      where env1                    = clearSampled env

isProcMeth env e
  | Just n <- isQVar e,
    NDef sc _ _ <- findQName n env,
    TFun{effect=fx} <- sctype sc    = fx == fxProc
isProcMeth env _                    = False

sealedMeth env (TApp l e ts)         = (\e' -> TApp l e' ts) <$> sealedMeth env e
sealedMeth env e
  | Just n <- isVar e,
    n `elem` wrapped env            = Just $ eDot (eVar selfKW) n
sealedMeth env _                    = Nothing

instance Deact Expr where
    deact env (Var l (NoQ n))
      | n `elem` sampled env        = return $ Var l (NoQ n)
      | Just field <- lookup n (capturesX $ envX env) = return $ selfRef field
      | n `elem` locals env         = return $ Dot l (Var l (NoQ selfKW)) n'
      where n'                      = if n `elem` wrapped env then localName n else n
    deact env (Var l n)
      | isActor env n               = return $ Var l $ newactQName (unalias env n)
      | otherwise                   = return $ Var l n
    deact env (Async l e)           = Async l <$> deact env e
    deact env (Await l e)           = do e' <- deact env e
                                         return $ Call l (tApp (eQVar primAWAITf) ts) (PosArg e' PosNil) KwdNil
      where TCon _ msg              = typeOf env e
            ts                      = tcargs msg
    deact env (Int l i s)           = return $ Int l i s
    deact env (Float l f s)         = return $ Float l f s
    deact env (Imaginary l i s)     = return $ Imaginary l i s
    deact env (Bool l b)            = return $ Bool l b
    deact env (None l)              = return $ None l
    deact env (NotImplemented l)    = return $ NotImplemented l
    deact env (Ellipsis l)          = return $ Ellipsis l
    deact env (Strings l s)         = return $ Strings l s
    deact env (BStrings l s)        = return $ BStrings l s
    deact env e@Embed{}             = return e
    deact env (Call l e as KwdNil)  = deactCall env l e as
    deact env (TApp l (Dot _ (Var _ c) n) ts)
      | NAct{} <- findQName c env,
        Just (owner,_,_) <- qualifiedActorMethod env c n
                                    = deactActorMethod env l owner n ts
    deact env (TApp l e ts)         = TApp l <$> deact env e <*> pure ts
    deact env (Let l ss e)          = Let l <$> deact env1 ss <*> deact env1 e
       where env1                   = define (envOf ss) env
    deact env (Cond l e1 e e2)      = Cond l <$> deact env e1 <*> deact env e <*> deact env e2
    deact env (IsInstance l e c)    = IsInstance l <$> deact env e <*> return c
    deact env (BinOp l e1 Or e2)    = BinOp l <$> deact env e1 <*> pure Or <*> deact env e2
    deact env (BinOp l e1 And e2)   = BinOp l <$> deact env e1 <*> pure And <*> deact env e2
    deact env (UnOp l Not e)        = UnOp l Not <$> deact env e
    deact env e@(Dot _ (Var _ c) n)
      | n == initKW, NAct{} <- findQName c env = return e
    deact env (Dot l (Var _ c) n)
      | NAct{} <- findQName c env,
        Just (owner,_,_) <- qualifiedActorMethod env c n
                                    = deactActorMethod env l owner n []
    deact env (Dot l e nm)          = Dot l <$> deact env e <*> return nm
    deact env (DotI l e i)          = DotI l <$> deact env e <*> return i
    deact env (RestI l e i)         = RestI l <$> deact env e <*> return i
    deact env (Lambda l p KwdNIL e fx)
                                    = Lambda l p KwdNIL <$> deact env1 e <*> return fx
      where env1                    = defineAndShadow (envOf p) env
    deact env (Yield l e)           = Yield l <$> deact env e
    deact env (YieldFrom l e)       = YieldFrom l <$> deact env e
    deact env (Tuple l es KwdNil)   = Tuple l <$> deact env es <*> pure KwdNil
    deact env (List l es)           = List l <$> deact env es
    deact env (Dict l as)           = Dict l <$> deact env as
    deact env (Set l es)            = Set l <$> deact env es
    deact env e                     = error ("deact unexpected expr: " ++ prstr e)

-- Bind the receiver now, but select the named ancestor's implementation.
deactActorMethod :: DeactEnv -> SrcLoc -> TCon -> Name -> [Type] -> DeactM Expr
deactActorMethod env l owner n ts = do
    let Just (NDef sc _ _) = lookup n (actorInternalEnv $ actorMembers env owner)
        TFun _ fx p _ _ = vsubst (qbound (scbind sc) `zip` ts) (sctype sc)
        ps = pPar paramNames p
        implementation = if fx == fxProc then localName n else n
        f = tApp (eDot (eQVar $ tcname owner) implementation) (tcargs owner ++ ts)
    return $ Lambda l ps KwdNIL (Call l f (PosArg (eVar selfKW) (pArg ps)) KwdNil) fx

deactCall env l (TApp _ (Var _ n) ts) (PosArg self (PosArg e PosNil))
  | n == primWRAP,
    Just e' <- sealedMeth env e     = return e'
  | n == primWRAP                   = do e <- deact env e
                                         self <- deact env self
                                         let lam = Lambda l0 PosNIL KwdNIL (eCallP e (pArg ps)) fxProc
                                         return $ Lambda l0 ps KwdNIL (eCall (tApp (eQVar primASYNCf) [t]) [self,lam]) fxAction
  where TFun _ fx p _ t             = typeOf env e
        ps                          = pPar paramNames p
deactCall env l e as = do
    e <- deact env e
    as <- deact env as
    case e of
        Lambda _ ps KwdNIL e' _ | Just s <- pzip ps as -> return $ termsubst s e'
        _ -> return $ Call l e as KwdNil

instance Deact PosArg where
    deact env (PosArg e p)          = PosArg <$> deact env e <*> deact env p
    deact env PosNil                = return PosNil

instance Deact Elem where
    deact env (Elem e)              = Elem <$> deact env e
    deact env (Star e)              = Star <$> deact env e

instance Deact Assoc where
    deact env (Assoc k v)           = Assoc <$> deact env k <*> deact env v
    deact env (StarStar e)          = StarStar <$> deact env e


-- Variables free in a lambda -----------------------------------------------------------------------------------

class LambdaFree a where
    lamfree                         :: a -> [Name]

instance (LambdaFree a) => LambdaFree [a] where
    lamfree                         = concat . map lamfree

instance (LambdaFree a) => LambdaFree (Maybe a) where
    lamfree                         = maybe [] lamfree

instance LambdaFree Stmt where
    lamfree (Expr _ e)              = lamfree e
    lamfree (Assign _ p e)          = lamfree e
    lamfree (MutAssign _ t e)       = lamfree t ++ lamfree e
    lamfree (Return _ e)            = maybe [] lamfree e
    lamfree (If _ bs els)           = concat [ lamfree e | Branch e ss <- bs ]
    lamfree (While _ e b els)       = lamfree e
    lamfree (VarAssign _ p e)       = lamfree e
    lamfree (After l _ e1 e2)       = lamfree e1 ++ free e2         -- deact will turn e2 into a lambda
    lamfree _                       = []

instance LambdaFree Expr where
    lamfree (Await _ e)             = lamfree e
    lamfree (Call _ e ps KwdNil)    = lamfree e ++ lamfree ps
    lamfree (TApp _ e ts)           = lamfree e
    lamfree (Cond _ e1 e e2)        = lamfree e1 ++ lamfree e ++ lamfree e2
    lamfree (IsInstance _ e c)      = lamfree e
    lamfree (BinOp _ e1 Or e2)      = lamfree e1 ++ lamfree e2
    lamfree (BinOp _ e1 And e2)     = lamfree e1 ++ lamfree e2
    lamfree (UnOp _ Not e)          = lamfree e
    lamfree (Dot _ e n)             = lamfree e
    lamfree (DotI _ e i)            = lamfree e
    lamfree (RestI _ e i)           = lamfree e
    lamfree (Yield _ e)             = lamfree e
    lamfree (YieldFrom _ e)         = lamfree e
    lamfree (Tuple _ p k)           = lamfree p ++ lamfree k
    lamfree (List _ es)             = lamfree es
    lamfree e@Lambda{}              = free e                        -- Free in lambda!
    lamfree _                       = []

instance LambdaFree PosArg where
    lamfree (PosArg e p)            = lamfree e ++ lamfree p
    lamfree PosNil                  = []

instance LambdaFree KwdArg where
    lamfree (KwdArg n e k)          = lamfree e ++ lamfree k
    lamfree KwdNil                  = []

instance LambdaFree Elem where
    lamfree (Elem e)                = lamfree e


-- Runtime fields and native methods, added only after source type checking.
actorClass                         = NClass [] (leftpath [cValue]) actorRuntimeEnv NoDec Nothing

actorRuntimeEnv                    = [ (initKW,              NDef (monotype $ tFun fxPure posNil kwdNil tNone) NoDec Nothing),
                                      (primKW "next",       NSig (monotype tActor) Property Nothing),
                                      (primKW "msg",        NSig (monotype (tMsg tWild)) Property Nothing),
                                      (primKW "msg_tail",   NSig (monotype (tMsg tWild)) Property Nothing),
                                      (primKW "msg_lock",   NSig (monotype $ tCon $ TC (gPrim "Lock") []) Property Nothing),
                                      (primKW "affinity",   NSig (monotype $ tCon $ TC (gPrim "int64") []) Property Nothing),
                                      (primKW "outgoing",   NSig (monotype (tMsg tWild)) Property Nothing),
                                      (primKW "newborns",   NSig (monotype (tList tActor)) Property Nothing),
                                      (primKW "waitsfor",   NSig (monotype (tMsg tWild)) Property Nothing),
                                      (primKW "consume_hd", NSig (monotype $ tCon $ TC (gPrim "int64") []) Property Nothing),
                                      (primKW "catcher",    NSig (monotype $ tCon $ TC (gPrim "Catcher") []) Property Nothing),
                                      (primKW "globkey",    NSig (monotype $ tCon $ TC (gPrim "int64") []) Property Nothing),
                                      (resumeKW,            NDef (monotype $ tFun fxMut posNil kwdNil tNone) NoDec Nothing),
                                      (cleanupKW,           NDef (monotype $ tFun fxMut posNil kwdNil tNone) NoDec Nothing),
                                      (name "__startup__",   NDef (monotype $ tFun fxAction posNil kwdNil tNone) NoDec Nothing),
                                      (localName (name "__startup__"), NDef (monotype $ tFun fxProc posNil kwdNil tNone) NoDec Nothing)
                                      ]

-- Convert types and environments -----------------------------------------------------------------------

conv env m (n, NAct q (ActorParams a p k) us te' fin doc) = (n, representation) :
                                      [(newactName n, NDef (tSchema q (tFun fxCom p k t)) NoDec Nothing) | not (abstractActor env $ GName m n)]
  where representation
          | m == mBuiltin && n == nActor = actorClass
          | otherwise = NClass q us (convActorEnv p k te') fin doc
        convActorEnv p k te'         = (initKW,NDef t0 NoDec Nothing) : fields ++ convActorMembers te'
          where t0                  = monotype (tFun fxCom p k tNone)
                fields              = [(storage n,NSig (monotype t) Property Nothing) | (n,i) <- te',
                                         t <- case i of NVar t -> [t]; NSVar t -> [t]; NSig sc _ _ | not (isFun $ sctype sc) -> [sctype sc]; _ -> []]
                isFun TFun{} = True
                isFun _ = False
                storage (Derived p suffix) | suffix == suffixCapture = captureField (GName m n) p
                storage (Derived p suffix) | suffix == suffixNativeCapture = p
                storage w@(Derived _ suffix) | suffix == suffixWitnessField = Derived (deriveQ (GName m n)) w
                storage p = p
        t                           = tCon $ TC (GName m n) (map tVar $ qbound q)
conv _ _ ni                         = [ni]

convActorMembers :: TEnv -> TEnv
convActorMembers te = implementations ++ wrappers
  where implementations = [(if effect (sctype sc) == fxProc then localName n else n, entry i (actorInternalType $ sctype sc))
                          | (n,i) <- actorInternalEnv te, sc <- schema i]
        -- Interfaces loaded from .tydb retain private proc effects. Their
        -- generated classes still have action wrappers, so reconstruct those
        -- slots as well, in the same order as wrappers emitted for definitions.
        wrappers = [(n,entry i ((sctype sc){effect=fxAction}))
                   | (n,i) <- te, not (internal n), sc <- schema i,
                     effect (sctype sc) `elem` [fxAction,fxProc]]
        schema (NDef sc _ _) = [sc]
        schema (NSig sc _ _) | TFun{} <- sctype sc = [sc]
        schema _ = []
        entry (NDef sc dec doc) t = NDef (sc{sctype=t}) dec doc
        entry (NSig sc dec doc) t = NSig (sc{sctype=t}) dec doc
        internal (Derived _ suffix) = suffix == suffixLocal
        internal _ = False
