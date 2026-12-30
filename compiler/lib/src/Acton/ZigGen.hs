-- | A loop nest that stores sums in a dense matrix, in the order that LoopOpt
-- planned for it: all columns of a row advance together. The loops over the
-- blocks of columns are written once, in base/builtin/reduce.zig. What they
-- need of a nest is a struct with the function step, which adds one term to a
-- sum, and fields for the values that step reads. This module finds both in
-- the plan, once CodeGenZig has checked the arrays. Arithmetic trees stay as
-- written, in particular the order of the terms.
module Acton.ZigGen (Reduction(..), Argument(..), reduction) where

import qualified Acton.LoopOpt as L
import Acton.Syntax
import Acton.Builtin (tFloat, tInt)
import Acton.BuiltinCalls (primUArrayGetFloat, primUArraySetFloat)
import Data.List (find)
import Control.Monad (foldM, guard)
import Control.Monad.State.Strict (StateT, get, put, runStateT)
import qualified Data.Map.Strict as M
import qualified Data.Set as S

data Reduction = Reduction
    { rows, depth, columns :: Name              -- the loops over the rows, the terms of a sum and the columns
    , output   :: Name                          -- the array that takes the sums
    , seed     :: Double                        -- what each sum starts with
    , panel    :: Maybe Name                    -- the array that is read by columns, which step gets the element of
    , fields   :: [(String,Argument)]
    , step     :: [String]
    , unused   :: S.Set String                  -- the parameters that step does not read
    , factors  :: Maybe (Name,Name,[(Expr,Maybe Name)])
                                                -- set for a product of two dense matrices, if each stride has the
                                                -- extent of its loop, or without a loop is 1
    }

-- Values from outside the nest
data Argument = Limit Name | Invariant Expr | Buffer Name deriving Eq

-- An expression of Zig and the names that it reads
data Value = V String [String]
data Line = Line String String [String]
type Locals = M.Map Name Value
type Gen = StateT (S.Set String,[(Argument,String)]) Maybe

lit, ref :: String -> Value
lit s = V s []
ref s = V s [s]

bin :: String -> Value -> Value -> Value
bin "*" x (V "1" []) = x
bin op (V x xs) (V y ys) = V ("(" ++ x ++ " " ++ op ++ " " ++ y ++ ")") (xs ++ ys)

-- A name that no other one of the struct has
fresh :: String -> Gen String
fresh s = do
    (used,args) <- get
    let n = head [x | x <- iterate (++ "_") s, S.notMember x used]
    put (S.insert n used,args)
    return n

-- | The reduction that a plan holds, if it has one. local gives the name of a
-- local variable in Zig, and made a name that the compiler makes up.
reduction :: (Name -> String) -> (String -> String) -> L.Nest -> L.Limits -> L.Interchange -> Maybe Reduction
reduction local made (L.Nest scope domains checks _) proof (L.Interchange requirements layout tree) = do
    guard (length domains == 3 && M.null (L.differenceBounds proof))
    [dst] <- pure [n | L.Fits L.WriteAt n _ <- checks]
    let sources = [n | L.Fits L.ReadAt n _ <- checks]
        disjoint n = any (\r -> case r of L.Separate a b -> a == dst && b == n; _ -> False) requirements
    guard (not (null sources) && all disjoint sources)
    L.Counted i [L.Run row, L.Counted j [L.Run [Expr _ initial]],
                 L.Counted k [L.Counted j' [L.Run inner]]] <- pure tree
    guard (j == j' && M.member i limits && M.member k limits)
    end <- M.lookup j limits
    -- The first store writes the seed to dst[i*columns+j], and the last one
    -- adds a term to it. All three addresses have to be that one.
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
    Float _ start _ <- store initial
    guard (not (isNaN start || isInfinite start))
    Expr _ write : revStmts <- pure (reverse inner)
    rhs <- store write
    (old,term) <- L.splitUpdate rhs
    Call _ f (PosArg src (PosArg ix PosNil)) KwdNil <- pure (L.unwrap old)
    guard (L.primitive f == Just primUArrayGetFloat)
    dense src ix
    -- LoopOpt proved that every read of this input is at j*depth+k
    packed <- case layout of
        Nothing -> pure Nothing
        Just (L.Transpose input col depth _) -> do
            guard (col == j && depth == k)
            pure (Just input)

    let statements = row ++ reverse revStmts
        indexes = M.fromList [(n,ref (local n)) | n <- [i,k,j]]
        nest = do
            (env,code) <- foldM (statement packed) (indexes,[]) statements
            V x xs <- case term of
                L.AddTerm t -> bin "+" sum' <$> value packed env t
                L.Fused u v -> mulAdd <$> value packed env u <*> value packed env v <*> pure sum'
            return (code,x,xs)
    ((code,x,xs),(_,args)) <- runStateT nest (S.empty,[])
    -- Code that is only for an address that the panel takes the place of
    -- goes: Zig takes no constant and no parameter that nothing uses
    let (used,body) = foldl live (S.fromList xs,["return " ++ x ++ ";"]) code
        live (seen,kept) (Line n s deps)
          | S.member n seen = (foldr S.insert seen deps,s:kept)
          | otherwise = (seen,kept)
    guard (S.notMember (field (local dst)) used)
    return Reduction{ rows = i, depth = k, columns = j, output = dst, seed = start, panel = packed
                    , fields = [(name,arg) | (arg,name) <- reverse args, S.member (field name) used]
                    , step = body
                    , unused = S.fromList [n | n <- map local [i,k,j], S.notMember n used]
                    , factors = if packed == Nothing && start == 0 && not (isNegativeZero start)
                                then dotted i k j statements term else Nothing }
  where
    limits = L.scheduleBounds proof
    unit e = any (\r -> case r of L.UnitStride x -> L.unwrap x == e; _ -> False) requirements
    sum' = ref (made "sum")
    item n = made (local n ++ "_item")
    field n = "self." ++ n

    dotted i k j statements term = do
        ((a,ar,ak),(b,bk,bc)) <- L.productLayout i k j statements term
        strides <- mapM stride [(ar,Just k),(ak,Nothing),(bk,Just j),(bc,Nothing)]
        return (a,b,concat strides)
    -- No stride is 1, which only a loop that runs once has as its extent
    stride (Nothing,want) = guard (want == Nothing) >> return []
    stride (Just e,want)
        | maybe (unit (L.unwrap e)) (\n -> fmap L.unwrap (M.lookup n limits) == Just (L.unwrap e)) want = return []
        | otherwise = do
            _ <- runStateT (value Nothing M.empty e) (S.empty,[])
            return [(e,want)]

    argument :: String -> Argument -> Gen Value
    argument s a = do
        (used,args) <- get
        case lookup a args of
            Just n -> return (ref (field n))
            Nothing -> do
                let n = head [x | x <- iterate (++ "_") s, x `notElem` map snd args]
                put (used,(a,n):args)
                return (ref (field n))
    invariant :: Expr -> Gen Value
    invariant e
        | unit e = pure (lit "1")
        | Just (i,_) <- find ((== e) . L.unwrap . snd) (M.toList limits) = argument (named e (local i ++ "_end")) (Limit i)
        | otherwise = argument (named e "stride") (Invariant e)
    named e other = case e of
        Var _ (NoQ n) -> local n
        Dot _ _ n -> local n
        _ -> other

    mulAdd (V x xs) (V y ys) (V z zs) = V ("@mulAdd(f64, " ++ x ++ ", " ++ y ++ ", " ++ z ++ ")") (xs ++ ys ++ zs)
    value :: Maybe Name -> Locals -> Expr -> Gen Value
    value packed env e = case L.unwrap e of
        call | Just (x,y,z) <- L.fmaArgs call ->
            mulAdd <$> value packed env x <*> value packed env y <*> value packed env z
        Var _ (NoQ n) | Just x <- M.lookup n env -> pure x
                      | M.member n scope -> invariant (L.unwrap e)
        dot@Dot{} -> invariant dot
        Int _ n _ | n >= 0 -> pure (lit (show n))
        Float _ f _ | not (isNaN f || isInfinite f) -> pure (lit ("@as(f64, " ++ show f ++ ")"))
        BinOp _ x op y -> do
            tok <- case op of Plus -> pure "+"; Minus -> pure "-"; Mult -> pure "*"; _ -> fail "operator"
            bin tok <$> value packed env x <*> value packed env y
        Call _ f (PosArg a (PosArg ix PosNil)) KwdNil | L.primitive f == Just primUArrayGetFloat -> do
            Just n <- pure (L.local a)
            if packed == Just n then pure (ref (item n)) else do
                V p ps <- argument (local n) (Buffer n)
                V x xs <- value packed env ix
                return (V (p ++ "[@intCast(" ++ x ++ ")]") (ps ++ xs))
        _ -> fail "unsupported expression"

    -- The lines come out with the last one first
    statement :: Maybe Name -> (Locals,[Line]) -> Stmt -> Gen (Locals,[Line])
    statement packed (env,code) stmt = case stmt of
        Assign _ [PVar _ n (Just (TUnboxed _ t))] rhs | t == tInt || t == tFloat ->
            value packed env rhs >>= bind n (local n) (if t == tInt then "i64" else "f64")
        -- LoopOpt reconstructs induction variables from the reduction index
        AugAssign _ target PlusA rhs -> do
            Just n <- pure (L.local target)
            Just old <- pure (M.lookup n env)
            v <- bin "+" old <$> value packed env rhs
            bind n (made (local n)) "i64" v
        _ -> fail "unsupported statement"
      where
        bind n s ty (V x xs) = do
            name <- fresh s
            return (M.insert n (ref name) env,Line name ("const " ++ name ++ ": " ++ ty ++ " = " ++ x ++ ";") xs : code)
