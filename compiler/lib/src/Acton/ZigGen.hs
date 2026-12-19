-- Scalar emission of the already verified LoopOpt schedule.
-- Keep arithmetic trees as written, in particular the order of reductions.
module Acton.ZigGen (Argument(..), Kernel(..), symbols, schedule, pointwise) where

import qualified Acton.LoopOpt as L
import Acton.Syntax
import Acton.Builtin (tFloat, tInt)
import Acton.BuiltinCalls (primUArrayGetFloat, primUArraySetFloat)
import Data.Char (ord)
import Data.List (intercalate, find)
import Control.Monad (foldM, guard)
import Control.Monad.State.Strict (StateT, get, put, runStateT)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

-- Arguments come from the validated ranges, invariant offsets/strides and
-- verified storage. A transposed source gets the private copy from CodeGen.
data Argument = Limit Name | Invariant Expr | Buffer Name deriving Eq
data Kernel = Kernel { symbol :: String, arguments :: [Argument],
                       declaration :: String, source :: String }

symbols :: String -> L.Plans -> M.Map Name String
symbols modName plans =
    M.fromList [(n,"acton_" ++ kind ++ "_" ++ stem ++ "k" ++ show i)
               | (i,(n,kind)) <- zip [0::Int ..] names]
  where
    stem = concatMap ((++ "_") . show . ord) modName
    names = [(n,"pw") | (n,_) <- L.pointwisePlans plans] ++
            [(n,"loop") | (n,_) <- L.nestPlans plans]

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
    ((_,body),(_,params)) <- runStateT (walk 1 M.empty tree) (0,[])
    let live (Line lhs code deps) state@(used,kept)
          | maybe False (`S.notMember` used) lhs = state
          | otherwise = (foldr S.insert used deps,code:kept)
        (used,block) = foldr live (S.empty,[]) body
        active = [(arg,name) | (arg,name) <- reverse params, S.member name used]
        types (Buffer n) | n == dst = ("double *","noalias ","[*]f64")
                         | otherwise = ("const double *","","[*]const f64")
        types _ = ("int64_t","","i64")
        cpp = [ct | (arg,_) <- active, let (ct,_,_) = types arg]
        zig = [attr ++ name ++ ": " ++ zt | (arg,name) <- active, let (_,attr,zt) = types arg]
        decl = "extern void " ++ sym ++ "(" ++ intercalate ", " cpp ++ ");"
        headZ = "export fn " ++ sym ++ "(" ++ intercalate ", " zig ++ ") callconv(.c) void {"
    return (Kernel sym (map fst active) decl (unlines ([headZ,"    @setFloatMode(.strict);"] ++ block ++ ["}",""])))
  where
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
            _ -> value env sub
        return (V (p ++ "[@intCast(" ++ ix ++ ")]") (ps ++ deps))
    bound env n = maybe (fail "missing scheduled index") return (M.lookup n env)
    value env e = case L.unwrap e of
        Var _ (NoQ n) | Just x <- M.lookup n env -> pure x
                      | M.member n scope -> invariant (L.unwrap e)
        dot@Dot{} -> invariant dot
        Int _ k _ | k >= 0 -> pure (lit (show k))
        Float _ f _ | not (isNaN f || isInfinite f) -> pure (lit ("@as(f64, " ++ show f ++ ")"))
        BinOp _ x op y -> do
            tok <- case op of Plus -> pure "+"; Minus -> pure "-"; Mult -> pure "*"; _ -> fail "operator"
            bin tok <$> value env x <*> value env y
        Call _ f (PosArg a (PosArg ix PosNil)) KwdNil | L.primitive f == Just primUArrayGetFloat -> do
            Just n <- pure (L.local a)
            addr env n ix
        _ -> fail "unsupported expression"
    indent d = replicate (4*d) ' '
    statement d env stmt = case stmt of
        Assign _ [PVar _ n (Just (TUnboxed _ t))] rhs | t == tInt || t == tFloat ->
            value env rhs >>= bind n (if t == tInt then "i64" else "f64")
        -- LoopOpt reconstructs induction variables from the reduction index.
        AugAssign _ target PlusA rhs -> do
            Just n <- pure (L.local target)
            v <- bin "+" <$> bound env n <*> value env rhs
            bind n "i64" v
        Expr _ store -> do
            Call _ f (PosArg a (PosArg ix (PosArg rhs PosNil))) KwdNil <- pure (L.unwrap store)
            guard (L.primitive f == Just primUArraySetFloat)
            Just n <- pure (L.local a)
            V dst ds <- addr env n ix
            V x xs <- value env rhs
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
    walk d env (L.Run ss) = block (statement d) env ss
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
