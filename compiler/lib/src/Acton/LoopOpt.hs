-- Numerical loops after Boxing. Keep the original module for the checked
-- path and describe the proven fast paths separately, without C expressions.
module Acton.LoopOpt
    ( Optimized(..), Plans, optimize, NormalizedFor(..), normalizedFor, isNormalizedForIterator
    , Pointwise(..), Scalar(..), pointwise
    ) where

import Acton.Syntax
import Acton.Names (free)
import Acton.Builtin (tArray, tFloat)
import Acton.BuiltinCalls (primUArrayGetFloat, primUArraySetFloat, primUArrayLen)
import Control.Monad (guard)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map

-- Normalizer allocates a fresh iterator name for each for-loop in a module.
-- Leave iterator representation, range argument evaluation and the checked
-- consumer to the existing counted-loop lowering.
data Optimized = Optimized Module Plans
type Plans = Map.Map Name Pointwise

-- The original assignment is the only store. All leaves read the current
-- index, so even identical input and output buffers are legal.
data Scalar = Load Name | Arithmetic Binary Scalar Scalar
data Pointwise = Pointwise
    { indexName :: Name
    , destination :: Name
    , inputs :: [Name]   -- distinct inputs other than the destination
    , value :: Scalar
    }

-- Shared structural match for a normalized for-loop with no else clause.
-- The backend must still establish that the iterator is a builtin range
-- and the tested value is the result of its next operation.
data NormalizedFor = NormalizedFor Name Type Expr Stmt Name QName Suite

isNormalizedForIterator :: Name -> Bool
isNormalizedForIterator (Internal NormPass tag _) = tag == packText "iter"
isNormalizedForIterator _ = False

normalizedFor :: Stmt -> Stmt -> Maybe NormalizedFor
normalizedFor (Assign _ [PVar _ iter (Just t)] source)
              (While _ cond [If _ [Branch entry [Pass _]] [Break _],
                             next, If _ [Branch test consumer] [Break _]] []) = do
    guard (isNormalizedForIterator iter)
    Bool _ True <- pure (unwrap cond)
    Bool _ True <- pure (unwrap entry)
    IsInstance _ (Var _ (NoQ tested)) ctor <- pure (unwrap test)
    return (NormalizedFor iter t source next tested ctor consumer)
normalizedFor _ _ = Nothing

optimize :: Module -> Optimized
optimize m = Optimized m (Map.fromList (declarations (mbody m)))
  where
    declarations ss = concat [function d | Decl _ ds <- ss, d <- ds]
    function Def{pos=p, dbody=b} = loops (arrays p) b
    function Class{dbody=b} = declarations b
    function _ = []
    arrays (PosPar n (Just t) _ ps) | t == tArray tFloat = n : arrays ps
    arrays (PosPar _ _ _ ps) = arrays ps
    arrays _ = []

    -- Initially consider only loops directly in the function body.
    loops [] _ = []
    loops params (initIter : rest@(loop : following))
      | Just (NormalizedFor iter _ _ _ _ _ consumer) <- normalizedFor initIter loop
      , Just plan <- analyze params consumer following =
          (iter, plan) : loops params following
      | otherwise = loops params rest
    loops _ _ = []

-- Recognize the boxed array primitives, never a user-defined indexing
-- method. The index binding must be private to the loop. Its initializer
-- is checked against the actual range payload by the counted-loop lowering.
analyze :: [Name] -> Suite -> Suite -> Maybe Pointwise
analyze params [Assign _ [PVar _ i (Just _)] _, Expr _ store] following = do
    Call _ f (PosArg a (PosArg k (PosArg rhs PosNil))) KwdNil <- pure (unwrap store)
    guard (primitive f == Just primUArraySetFloat)
    dst <- indexed a k
    tree <- scalar rhs
    guard (i `notElem` free following)
    let sources = filter (/= dst) (nubOrd (loads tree))
    return (Pointwise i dst sources tree)
  where
    indexed a k = do
        x <- local a
        guard (x `elem` params && local k == Just i)
        return x
    scalar e = case unwrap e of
        Call _ g (PosArg x (PosArg j PosNil)) KwdNil
          | primitive g == Just primUArrayGetFloat -> Load <$> indexed x j
        BinOp _ x op y | op `elem` [Plus, Minus, Mult] ->
            Arithmetic op <$> scalar x <*> scalar y
        _ -> Nothing
    loads (Load a) = [a]
    loads (Arithmetic _ x y) = loads x ++ loads y
analyze _ _ _ = Nothing

-- Complete the bounds proof once the counted range is known to be
-- [0, stop) with unit stride. Every other input needs one length guard.
pointwise :: Plans -> Name -> Expr -> Maybe Pointwise
pointwise plans iter stop = do
    plan <- Map.lookup iter plans
    Call _ f (PosArg a PosNil) KwdNil <- pure (unwrap stop)
    guard (primitive f == Just primUArrayLen && local a == Just (destination plan))
    return plan

unwrap :: Expr -> Expr
unwrap (Paren _ e) = unwrap e
unwrap (Box _ e) = unwrap e
unwrap (UnBox _ e) = unwrap e
unwrap e = e

local :: Expr -> Maybe Name
local e | Var _ (NoQ n) <- unwrap e = Just n
local _ = Nothing

primitive :: Expr -> Maybe QName
primitive (TApp _ f _) = primitive f
primitive (Var _ q) = Just q
primitive _ = Nothing
