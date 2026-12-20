-- Scalar emission of the already verified LoopOpt schedule.
-- Keep arithmetic trees as written, in particular the order of reductions.
module Acton.ZigGen (Argument(..), Kernel(..), panelColumns, symbols, schedule, pointwise, dotKernel, rowKernel) where

import qualified Acton.LoopOpt as L
import Acton.Syntax
import Acton.Builtin (tFloat, tInt)
import Acton.BuiltinCalls (primUArrayGetFloat, primUArraySetFloat)
import Data.Char (ord)
import Data.List (intercalate, find)
import Control.Applicative ((<|>))
import Control.Monad (foldM, guard)
import Control.Monad.State.Strict (StateT, get, put, runStateT)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

-- Arguments come from the validated ranges, invariant offsets/strides and
-- verified storage. A panel kernel takes the original input and a separate
-- workspace. Its pitch must agree with the allocation guard in CodeGen.
data Argument = Limit Name | Invariant Expr | Buffer Name | Workspace deriving Eq
panelColumns :: Integer
panelColumns = 64

data Kernel = Kernel { symbol :: String, arguments :: [Argument],
                       declaration :: String, source :: String }

symbols :: String -> L.Plans -> M.Map Name String
symbols modName plans =
    M.fromList [(n,"acton_" ++ kind ++ "_" ++ stem ++ "k" ++ show i)
               | (i,(n,kind)) <- zip [0::Int ..] names]
  where
    stem = concatMap ((++ "_") . show . ord) modName
    names = [(n,"pw") | (n,_) <- L.pointwisePlans plans] ++
            [(n,"loop") | (n,_) <- L.nestPlans plans] ++
            [(n,"dot") | n <- L.dotIters plans]

-- Small single-assignment representation. Track uses so that the original
-- address calculations replaced by a transpose can be discarded. Zig
-- rejects unused local constants and unused function parameters.
data Value = V String [String]
data Line = Line (Maybe String) String [String]
type Locals = M.Map Name Value
type Gen = StateT (Int,[(Argument,String)]) Maybe

lit :: String -> Value
lit s = V s []
ref :: String -> Value
ref s = V s [s]
bin :: String -> Value -> Value -> Value
bin op (V x xs) (V y ys) = V ("(" ++ x ++ " " ++ op ++ " " ++ y ++ ")") (xs ++ ys)

fresh :: String -> Gen String
fresh prefix = do
    (n,args) <- get
    put (n+1,args)
    return (prefix ++ show n)

argument :: Argument -> Gen Value
argument a = do
    (n,args) <- get
    case lookup a args of
        Just s -> return (ref s)
        Nothing -> do
            let s = "p" ++ show (length args)
            put (n,(a,s):args)
            return (ref s)

schedule :: String -> L.Nest -> L.Limits -> L.Interchange -> Maybe Kernel
schedule sym (L.Nest scope domains checks _) proof (L.Interchange requirements layout tree) = do
    -- The scheduled loops need invariant bounds. A clipped domain is
    -- eligible only when LoopOpt has made it rectangular and the caller
    -- checks that its full span fits the destination before any write.
    let fullSpan (L.FullSpan i k j) = M.member (i,k) (L.differenceBounds proof)
                                  && M.member j limits
        fullSpan _ = False
    guard ((length domains == 3 && M.null (L.differenceBounds proof)) ||
           (length domains == 2 && any fullSpan requirements))
    [dst] <- pure [n | L.Fits L.WriteAt n _ <- checks]
    let sources = [n | L.Fits L.ReadAt n _ <- checks]
        disjoint n = any (\r -> case r of L.Separate a b -> a == dst && b == n; _ -> False) requirements
    guard (not (null sources) && all disjoint sources)
    ((used,render),(_,params)) <- runStateT (rowReduction dst <|> direct) (0,[])
    let active = [(arg,name) | (arg,name) <- reverse params, S.member name used]
        types (Buffer n) | n == dst = ("double *","noalias ","[*]f64")
                         | otherwise = ("const double *","","[*]const f64")
        types Workspace = ("double *","noalias ","[*]f64")
        types _ = ("int64_t","","i64")
        cpp = [ct | (arg,_) <- active, let (ct,_,_) = types arg]
        zig = [attr ++ name ++ ": " ++ zt | (arg,name) <- active, let (_,attr,zt) = types arg]
        decl = "extern void " ++ sym ++ "(" ++ intercalate ", " cpp ++ ");"
        headZ = "export fn " ++ sym ++ "(" ++ intercalate ", " zig ++ ") callconv(.c) void {"
    return (Kernel sym (map fst active) decl (render headZ))
  where
    live (Line lhs code deps) state@(used,kept)
      | maybe False (`S.notMember` used) lhs = state
      | otherwise = (foldr S.insert used deps,code:kept)
    direct = do
        (_,body) <- walk 1 M.empty tree
        let (used,code) = foldr live (S.empty,[]) body
        return (used,\header -> unlines ([header,"    @setFloatMode(.strict);"] ++ code ++ ["}",""]))

    -- The shared traversal owns the seed and the update of dst[i*cols+j].
    -- Check all three addresses before extracting the accumulator update.
    -- Other layouts and convolution use the direct schedule emitter above.
    rowReduction dst = do
        L.Counted i [L.Run row, L.Counted j [L.Run [Expr _ initial]],
                     L.Counted k [L.Counted j' [L.Run inner]]] <- pure tree
        guard (j == j' && M.member i limits && M.member k limits)
        Just end <- pure (M.lookup j limits)
        let dense a sub = do
                BinOp _ base Plus col <- pure (L.unwrap sub)
                BinOp _ first Mult width <- pure (L.unwrap base)
                guard (L.local a == Just dst && L.local first == Just i && L.local col == Just j &&
                       L.unwrap end == L.unwrap width)
            store e = do
                Call _ f (PosArg a (PosArg pos (PosArg x PosNil))) KwdNil <- pure (L.unwrap e)
                guard (L.primitive f == Just primUArraySetFloat)
                dense a pos
                return (L.unwrap x)
        Float _ seed _ <- store initial
        guard (not (isNaN seed || isInfinite seed))
        Expr _ write : revStmts <- pure (reverse inner)
        rhs <- store write
        Just (old,step) <- pure (L.splitUpdate rhs)
        Call _ f (PosArg src (PosArg ix PosNil)) KwdNil <- pure (L.unwrap old)
        guard (L.primitive f == Just primUArrayGetFloat)
        dense src ix
        -- LoopOpt proved that every read of this input is at j*depth+k.
        -- Substitute just that read, keeping j global in every other use.
        packed <- case layout of
            Nothing -> pure Nothing
            Just (L.Transpose input col depth _) -> do
                guard (col == j && depth == k)
                pure (Just input)

        -- Visit the arguments in schedule order. Only live inputs, strides
        -- and bounds used in the term belong in its anonymous context.
        V rows _ <- argument (Limit i)
        (env,rowCode) <- block (statement packed 1) (M.singleton i (ref "i")) row
        V cols _ <- argument (Limit j)
        V out _ <- argument (Buffer dst)
        V depth _ <- argument (Limit k)
        let indices = M.insert k (ref "k") (M.insert j (ref "j") env)
        (env',innerCode) <- block (statement packed 1) indices (reverse revStmts)
        V x ds <- case step of
            L.AddTerm term -> bin "+" (ref "acc") <$> value packed env' term
            L.Fused u v -> mulAdd <$> value packed env' u <*> value packed env' v <*> pure (ref "acc")
        (_,params) <- get
        (helper,extra,required) <- case packed of
            Nothing -> pure ("reduceRows",[],[])
            Just input -> do
                V original _ <- argument (Buffer input)
                V work _ <- argument Workspace
                pure ("reducePanels",[show panelColumns,original,work],[original,work])
        let result = Line Nothing ("    return " ++ x ++ ";") ds
            (used,body) = foldr live (S.empty,[]) (rowCode ++ innerCode ++ [result])
            fields = [name | (_,name) <- reverse params, S.member name used]
            label n = if S.member n used then n else "_"
            ctx = if null fields then "_" else "ctx"
            signature = intercalate ", " $ [label n ++ ": i64" | n <- ["i","k","j"]] ++
                        ["acc: f64"] ++ [label "panel_value" ++ ": f64" | Just _ <- [packed]]
            fn = sym ++ "_update"
            context = ".{ " ++ intercalate ", " ["." ++ n ++ " = " ++ n | n <- fields] ++ " }"
            bindings = ["    const " ++ n ++ " = ctx." ++ n ++ ";" | n <- fields]
            args = ["f64",show seed,fn,rows,depth,cols,out,context] ++ extra
            -- Only a dense, untransposed product with a +0 seed can
            -- bypass the general update. Use existing live arguments so
            -- declining this optimisation never changes the kernel ABI.
            productCall = do
                guard (packed == Nothing && seed == 0 && not (isNegativeZero seed))
                ((a,ar,ak),(b,bk,bc)) <- L.productLayout i k j (row ++ reverse revStmts) step
                left <- lookup (Buffer a) params
                right <- lookup (Buffer b) params
                let stride Nothing = pure "1"
                    stride (Just e) = do
                        (V val deps,(_,ps)) <- runStateT (value Nothing M.empty e) (0,params)
                        guard (length ps == length params && all (`elem` fields) deps)
                        return val
                ss <- mapM stride [ar,ak,bk,bc]
                let guards = [v ++ " == " ++ want | (v,want) <- zip ss [depth,"1",cols,"1"], v /= want]
                    operands = intercalate ", " [rows,depth,cols,left,right,out]
                    invoke = "@import(\"acton_reduce\").tryProduct(" ++ operands ++ ")"
                return ("    if (" ++ intercalate " and " (guards ++ [invoke]) ++ ") return;")
            render header = unlines $
                ["fn " ++ fn ++ "(" ++ ctx ++ ": anytype, " ++ signature ++ ") f64 {",
                 "    @setFloatMode(.strict);"] ++ bindings ++ body ++
                ["}",header] ++ maybe [] (:[]) productCall ++
                ["    @import(\"acton_reduce\")." ++ helper ++ "(" ++ intercalate ", " args ++ ");","}",""]
        guard (S.notMember out used)
        return (foldr S.insert used ([rows,depth,cols,out] ++ required),render)

    limits = L.scheduleBounds proof
    unit e = any (\r -> case r of L.UnitStride x -> L.unwrap x == e; _ -> False) requirements
    invariant e | unit e = pure (lit "1")
                | Just (i,_) <- find ((== e) . L.unwrap . snd) (M.toList limits) = argument (Limit i)
                | otherwise = argument (Invariant e)
    addr env n sub = do
        V p ps <- argument (Buffer n)
        V ix deps <- case layout of
            Just (L.Transpose src j k _) | src == n -> do
                x <- bound env k
                width <- argument (Limit j)
                y <- bound env j
                return (bin "+" (bin "*" x width) y)
            _ -> value Nothing env sub
        return (V (p ++ "[@intCast(" ++ ix ++ ")]") (ps ++ deps))
    bound env n = maybe (fail "missing scheduled index") return (M.lookup n env)
    mulAdd (V x xs) (V y ys) (V z zs) =
        V ("@mulAdd(f64, " ++ x ++ ", " ++ y ++ ", " ++ z ++ ")") (xs ++ ys ++ zs)
    value packed env e = case L.unwrap e of
        call | Just (x,y,z) <- L.fmaArgs call ->
            mulAdd <$> value packed env x <*> value packed env y <*> value packed env z
        Var _ (NoQ n) | Just x <- M.lookup n env -> pure x
                      | M.member n scope -> invariant (L.unwrap e)
        dot@Dot{} -> invariant dot
        Int _ k _ | k >= 0 -> pure (lit (show k))
        Float _ f _ | not (isNaN f || isInfinite f) -> pure (lit ("@as(f64, " ++ show f ++ ")"))
        BinOp _ x op y -> do
            tok <- case op of Plus -> pure "+"; Minus -> pure "-"; Mult -> pure "*"; _ -> fail "operator"
            bin tok <$> value packed env x <*> value packed env y
        Call _ f (PosArg a (PosArg ix PosNil)) KwdNil | L.primitive f == Just primUArrayGetFloat -> do
            Just n <- pure (L.local a)
            if packed == Just n then pure (ref "panel_value") else addr env n ix
        _ -> fail "unsupported expression"
    indent d = replicate (4*d) ' '
    statement packed d env stmt = case stmt of
        Assign _ [PVar _ n (Just (TUnboxed _ t))] rhs | t == tInt || t == tFloat ->
            value packed env rhs >>= bind n (if t == tInt then "i64" else "f64")
        -- LoopOpt reconstructs induction variables from the reduction index.
        AugAssign _ target PlusA rhs -> do
            Just n <- pure (L.local target)
            v <- bin "+" <$> bound env n <*> value packed env rhs
            bind n "i64" v
        Expr _ store -> do
            Call _ f (PosArg a (PosArg ix (PosArg rhs PosNil))) KwdNil <- pure (L.unwrap store)
            guard (L.primitive f == Just primUArraySetFloat)
            Just n <- pure (L.local a)
            V dst ds <- addr env n ix
            V x xs <- value packed env rhs
            return (env,[Line Nothing (indent d ++ dst ++ " = " ++ x ++ ";") (ds ++ xs)])
        _ -> fail "unsupported statement"
      where
        bind n ty (V x xs) = do
            name <- fresh "v"
            let decl = indent d ++ "const " ++ name ++ ": " ++ ty ++ " = " ++ x ++ ";"
            return (M.insert n (ref name) env,[Line (Just name) decl xs])
    block step env ss = do
        (env',pieces) <- foldM (\(e,acc) s -> do (e',chunk) <- step e s; return (e',chunk:acc)) (env,[]) ss
        return (env',concat (reverse pieces))
    walk :: Int -> Locals -> L.Schedule -> Gen (Locals,[Line])
    walk d env (L.Run ss) = block (statement Nothing d) env ss
    walk d env (L.Then first second) = block (walk d) env [first,second]
    walk d env (L.Counted i body) = do
        guard (M.member i limits)
        V end deps <- argument (Limit i)
        it <- fresh "idx"
        (_,inner) <- block (walk (d+1)) (M.insert i (ref it) env) body
        let line s = Line Nothing (indent d ++ s) []
            loop = indent d ++ "while (" ++ it ++ " < " ++ end ++ ") : (" ++ it ++ " += 1) {"
        return (env,[line ("var " ++ it ++ ": i64 = 0;"),Line Nothing loop deps] ++ inner ++ [line "}"])

pointwise :: String -> L.Pointwise -> Kernel
pointwise sym plan = Kernel sym [] decl body
  where
    decl = "extern void " ++ sym ++ "(int64_t, double *" ++
           concatMap (const ", const double *") (L.inputs plan) ++
           concatMap (const ", double") (L.coefficients plan) ++ ");"
    body = unlines $
        ["export fn " ++ sym ++ "(" ++ intercalate ", " args ++ ") callconv(.c) void {",
         "    @setFloatMode(.strict);",
         "    const n: usize = @intCast(count);",
         "    var i: usize = 0;",
         "    while (i < n) : (i += 1) {",
         "        dst[i] = " ++ expr (L.value plan) ++ ";",
         "    }", "}", ""]
    params = zip (L.inputs plan) ["a" ++ show j | j <- [0::Int ..]]
    coeffs = zip (L.coefficients plan) ["s" ++ show j | j <- [0::Int ..]]
    args = ["count: i64", "dst: [*]f64"] ++ [p ++ ": [*]const f64" | (_,p) <- params] ++
           [p ++ ": f64" | (_,p) <- coeffs]
    names = M.fromList ((L.destination plan, "dst") : params ++ coeffs)
    expr (L.Load n) = names M.! n ++ "[i]"
    expr (L.Coefficient n) = names M.! n
    expr (L.Arithmetic op l r) = "(" ++ expr l ++ operator op ++ expr r ++ ")"
    operator Plus = " + "
    operator Minus = " - "
    operator Mult = " * "
    operator _ = error "non-pointwise operator in ZigGen"

-- A dot returns its accumulator directly. Row products use the ordinary
-- nested-kernel ABI, with disjoint output guaranteed by the caller.
fusedFlag :: L.DotProduct -> String
fusedFlag p = if L.dotFused p then "true" else "false"

dotKernel :: String -> L.DotProduct -> Kernel
dotKernel sym p = Kernel sym [] decl body
  where
    decl = "extern double " ++ sym ++ "(int64_t, const double *, const double *, double);"
    body = unlines
        [ "export fn " ++ sym ++ "(n: i64, a: [*]const f64, x: [*]const f64, acc: f64) callconv(.c) f64 {"
        , "    return @import(\"acton_reduce\").orderedDot(" ++ fusedFlag p ++ ", @intCast(n), a, x, acc);"
        , "}", "" ]

rowKernel :: String -> L.RowPlan -> Kernel
rowKernel sym (L.RowPlan i k y p) = Kernel sym args decl body
  where
    args = [Limit i, Limit k, Buffer (L.dotLeft p), Buffer (L.dotRight p), Buffer y]
    decl = "extern void " ++ sym ++ "(int64_t, int64_t, const double *, const double *, double *);"
    body = unlines
        [ "export fn " ++ sym ++ "(m: i64, n: i64, a: [*]const f64, x: [*]const f64, noalias y: [*]f64) callconv(.c) void {"
        , "    @import(\"acton_reduce\").orderedRows(" ++ fusedFlag p ++ ", @intCast(m), @intCast(n), a, x, y);"
        , "}", "" ]
