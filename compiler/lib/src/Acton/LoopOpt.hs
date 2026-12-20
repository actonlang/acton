-- Numerical loops after Boxing. Keep the original module for the checked
-- path and describe the proven fast paths separately, without C expressions.
module Acton.LoopOpt
    ( LoopBackend(..), Optimized(..), Plans, optimize, NormalizedFor(..), normalizedFor, isNormalizedForIterator
    , MatrixAccess(..), lowerMatrices, fillSchedule
    , DotProduct(..), DotPlan(..), RowPlan(..), dotIters, dotPlan, rowPlan
    , Pointwise(..), Scalar(..), pointwise, pointwisePlans
    , nestPlans, unwrap, local, primitive, Nest(..), Domain(..), Bound(..), Check(..), Access(..), nested
    , RangeBounds(..), Limits(..), proveRanges, arrayLength
    , ReductionStep(..), productLayout, splitUpdate, fmaArgs
    , Interchange(..), Transpose(..), Requirement(..), Schedule(..), scheduleFor, scheduleBounds
    ) where

import Acton.Syntax
import Acton.Names (assigned, free)
import Acton.Builtin (tArray, tFloat, tInt, qnFloat)
import Utils (SrcLoc)
import Acton.BuiltinCalls (qnMatrix, qnMatrixGetFloat, qnMatrixSetFloat, mathFma,
                          primUArrayGetFloat, primUArraySetFloat, primUArrayLen)
import Control.Monad (foldM, guard)
import Control.Applicative ((<|>))
import Data.Int (Int64)
import Data.Containers.ListUtils (nubOrd)
import Data.List (nubBy, unsnoc)
import qualified Data.Map.Strict as Map

-- Backend choice affects emission only. Both backends use the same proofs.
data LoopBackend = CLoops | ZigLoops deriving (Eq, Show)

-- Normalizer allocates a fresh iterator name for each for-loop in a module.
-- Leave iterator representation, range argument evaluation and the checked
-- consumer to the existing counted-loop lowering.
data Optimized = Optimized Module Plans
type Plans = Map.Map Name Plan
data Plan = Simple Pointwise | DotLoop DotPlan | Nested Nest

pointwisePlans :: Plans -> [(Name, Pointwise)]
pointwisePlans plans = [(n,p) | (n, Simple p) <- Map.toAscList plans]

nestPlans :: Plans -> [(Name, Nest)]
nestPlans plans = [(n,p) | (n, Nested p) <- Map.toAscList plans]

-- The original assignment is the only store. Each array read uses the
-- current index, so inputs may alias the destination. An unboxed float
-- bound before the loop cannot change in the accepted loop body.
data Scalar = Load Name | Coefficient Name | Arithmetic Binary Scalar Scalar
data Pointwise = Pointwise
    { indexName :: Name
    , destination :: Name
    , inputs :: [Name]   -- distinct inputs other than the destination
    , coefficients :: [Name]  -- distinct scalars, in order of first use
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
    function Def{pos=p, dbody=b} = loops (parameters p) b
    function Class{dbody=b} = declarations b
    function _ = []
    parameters (PosPar n (Just t) _ ps) = Map.insert n t (parameters ps)
    parameters (PosPar _ _ _ ps) = parameters ps
    parameters _ = Map.empty

    -- Include locals such as a matrix's backing array, bound before entry.
    loops scope (initIter : rest@(loop : following))
      | Just (NormalizedFor iter _ _ _ _ _ consumer) <- normalizedFor initIter loop =
          let simple = Simple <$> analyze scope consumer following
              dot = DotLoop <$> analyzeDot scope consumer following
              nest = Nested <$> (analyzeNest scope initIter loop following <|>
                                 matrixNest scope initIter loop following)
              more = loops scope following
          in maybe more (\plan -> (iter, plan) : more) (simple <|> dot <|> nest)
    loops scope (Assign _ [PVar _ n (Just t)] _ : rest) = loops (Map.insert n t scope) rest
    loops scope (_:rest) = loops scope rest
    loops _ _ = []

-- Recognize the boxed array primitives, never a user-defined indexing
-- method. The index binding must be private to the loop. Its initializer
-- is checked against the actual range payload by the counted-loop lowering.
analyze :: Scope -> Suite -> Suite -> Maybe Pointwise
analyze scope [Assign _ [PVar _ i (Just _)] _, Expr _ store] following = do
    Call _ f (PosArg a (PosArg k (PosArg rhs PosNil))) KwdNil <- pure (unwrap store)
    guard (primitive f == Just primUArraySetFloat)
    dst <- indexed a k
    tree <- scalar rhs
    guard (i `notElem` free following)
    let leaves = operands tree
        sources = filter (/= dst) (nubOrd [x | Load x <- leaves])
        scalars = nubOrd [x | Coefficient x <- leaves]
    return (Pointwise i dst sources scalars tree)
  where
    indexed a k = do
        x <- local a
        guard (Map.lookup x scope == Just (tArray tFloat) && local k == Just i)
        return x
    scalar e = case unwrap e of
        Var _ (NoQ n) | n /= i, Just (TUnboxed _ t) <- Map.lookup n scope, t == tFloat ->
            Just (Coefficient n)
        Call _ g (PosArg x (PosArg j PosNil)) KwdNil
          | primitive g == Just primUArrayGetFloat -> Load <$> indexed x j
        BinOp _ x op y | op `elem` [Plus, Minus, Mult] ->
            Arithmetic op <$> scalar x <*> scalar y
        _ -> Nothing
    operands (Arithmetic _ x y) = operands x ++ operands y
    operands leaf = [leaf]
analyze _ _ _ = Nothing

-- Complete the bounds proof once the counted range is known to be
-- [0, stop) with unit stride. Every other input needs one length guard.
pointwise :: Plans -> Name -> Expr -> Maybe Pointwise
pointwise plans iter stop = do
    Simple plan <- Map.lookup iter plans
    guard (arrayLength stop == Just (destination plan))
    return plan

arrayLength :: Expr -> Maybe Name
arrayLength e = do
    Call _ f (PosArg a PosNil) KwdNil <- pure (unwrap e)
    guard (primitive f == Just primUArrayLen)
    local a

-- A nest has one chain of counted loops. Keep the statements
-- leading into each child so the backend can validate each range and its
-- payload in the same lexical environment as ordinary counted-loop lowering.
type Scope = Map.Map Name Type
data Nest = Nest Scope [Domain] [Check] (Maybe NestPlan)
data NestPlan = Reordered Schedule | DenseRows Expr RowPlan
              | Matrix Name SrcLoc MatrixLoop | InOrder Schedule
data Domain = Domain Name Suite Stmt Stmt Suite

-- A missing optional end changes range(start, None) into range(0, start).
-- Only a definitely present endpoint can be used as an upper bound.
data RangeBounds = RangeTo Expr | RangeFromTo Expr Expr | RangeOptional Expr Expr

-- Keep the affine expression for each subscript. For a bounds check,
-- evaluate each Counter at its last value. Count covers the stride update
-- after the final access. For interchange, track the column coefficient.
data Bound = Fixed Expr | Counter Name | Count Name | Saved Name
           | Sum Bound Bound | Scale Bound Bound | Difference Name Name
           | LowerClip Name Expr | UpperClip Name Expr
data Access = ReadAt | WriteAt
data Check = Fits Access Name Bound | Remember Name Bound | Representable Bound

nested :: Plans -> Name -> Maybe Nest
nested plans iter = do
    Nested nest <- Map.lookup iter plans
    return nest

invariantStop :: Scope -> Expr -> Bool
invariantStop scope e = case unwrap e of
    Int _ n _ -> n > 0 && n <= toInteger (maxBound :: Int64)
    Var _ (NoQ n) -> Map.member n scope
    _ | Just a <- arrayLength e -> Map.lookup a scope == Just (tArray tFloat)
    _ -> False

-- Upper bounds for guards only. The original loop headers still compute
-- the actual range on every row. A strict triangle has one fewer column
-- than rows. The difference bound applies only to the proved pair i - k.
data Limits = Limits
    { upperBounds :: Map.Map Name Expr
    , strictColumn :: Maybe Name
    , differenceBounds :: Map.Map (Name, Name) Expr
    }

proveRanges :: Nest -> [RangeBounds] -> Maybe Limits
proveRanges (Nest scope domains checks _) ranges = rectangular <|> varying
  where
    names = [i | Domain i _ _ _ _ <- domains]
    clips = [(n,b) | Remember n b <- checks, isClip b]
    gaps = concatMap differences checks

    rectangular = do
        guard (null clips && null gaps)
        stops <- mapM regular ranges
        return (Limits (Map.fromList (zip names stops)) Nothing Map.empty)
    regular (RangeTo e) | invariantStop scope e = Just e
    regular _ = Nothing

    varying = do
        ([i,k], [RangeTo rows, inner]) <- pure (names, ranges)
        guard (invariantStop scope rows && all (== (i,k)) gaps)
        let limits cols strict width =
                Limits (Map.fromList [(i,rows), (k,cols)]) strict (Map.singleton (i,k) width)
            -- max(0,i-n+1) <= k < min(i+1,m) implies both
            -- 0 <= k < m and 0 <= i-k < n, even for partial outputs.
            window lo hi = do
                guard (length clips == 2)
                LowerClip x n <- local lo >>= (`lookup` clips)
                UpperClip y m <- local hi >>= (`lookup` clips)
                guard (x == i && y == i)
                return (limits m Nothing n)
        case inner of
            -- 0 <= k < i (or i+1) implies 0 <= i-k < rows.
            RangeTo stop | null clips, local stop == Just i -> Just (limits rows (Just k) rows)
                         | null clips, successorOf i stop -> Just (limits rows Nothing rows)
            RangeFromTo lo hi -> window lo hi
            RangeOptional lo hi -> window lo hi
            _ -> Nothing

    isClip LowerClip{} = True
    isClip UpperClip{} = True
    isClip _ = False
    differences (Remember _ b) = pairs b
    differences (Fits _ _ b) = pairs b
    differences (Representable b) = pairs b
    pairs (Difference i k) = [(i,k)]
    pairs (Sum x y) = pairs x ++ pairs y
    pairs (Scale x y) = pairs x ++ pairs y
    pairs _ = []

successorOf :: Name -> Expr -> Bool
successorOf i e
  | BinOp _ x Plus y <- unwrap e, Int _ 1 _ <- unwrap y = local x == Just i
  | otherwise = False

-- Only integer comparisons and these precise two arms establish a clip.
-- In particular, both arms of an optional upper bound supply an integer.
clippedBound :: Scope -> Indices -> Expr -> Maybe Bound
clippedBound scope ix e = do
    Cond _ yes test no <- pure (unwrap e)
    CompOp _ lhs [OpArg Lt rhs] <- pure (unwrap test)
    i <- local lhs
    Counter _ <- Map.lookup i ix
    n <- local rhs
    TUnboxed _ t <- Map.lookup n scope
    guard (t == tInt)
    case (unwrap yes, unwrap no) of
        (Int _ 0 _, BinOp _ sub Plus one)
          | Int _ 1 _ <- unwrap one, BinOp _ x Minus y <- unwrap sub,
            local x == Just i, local y == Just n -> Just (LowerClip i rhs)
        _ | successorOf i yes && local no == Just n -> Just (UpperClip i rhs)
        _ -> Nothing

-- Match the resolved two-coordinate accessors from Boxing. Retain the
-- original range statements until CodeGen proves that all induction
-- variables are zero-based, unit-stride counters with invariant limits.
data MatrixLoop = Fill Expr | Multiply Expr DotProduct

matrixNest :: Scope -> Stmt -> Stmt -> Suite -> Maybe Nest
matrixNest scope start outer following = do
    (i,bindI,[next,inner]) <- counter start outer
    (j,bindJ,body) <- counter next inner
    guard (i /= j)
    (prefix, Expr loc store) <- unsnoc body
    Call _ f (PosArg a (PosArg r (PosArg c (PosArg value PosNil)))) KwdNil <- pure (unwrap store)
    guard (primitive f == Just qnMatrixSetFloat && local r == Just i && local c == Just j)
    dst <- matrix a
    guard (all (`notElem` free following) (assigned [outer]))
    let rows = Domain i [] start outer []
        cols = Domain j [bindI] next inner []
        plan ds op = Nest scope (rows:cols:ds) [] (Just (Matrix dst loc op))
    case prefix of
        [] -> return (plan [] (Fill value))
        [initial@(Assign _ [PVar _ acc (Just (TUnboxed _ t))] seed),initK,loopK] -> do
            guard (t == tFloat && local value == Just acc && Map.notMember acc scope)
            Float{} <- pure (unwrap seed)
            (k,_,[step]) <- counter initK loopK
            guard (k /= i && k /= j && acc `notElem` [i,j,k])
            (x,y,fused) <- productOperands acc step
            left <- readAt i k x
            right <- readAt k j y
            let depth = Domain k [bindJ,initial] initK loopK [Expr loc store]
            return (plan [depth] (Multiply seed (DotProduct left right fused)))
        _ -> Nothing
  where
    counter first loop = do
        NormalizedFor _ _ _ _ _ _ (bind@(Assign _ [PVar _ i (Just _)] _) : rest) <-
            normalizedFor first loop
        guard (Map.notMember i scope)
        return (i,bind,rest)
    matrix e = do
        n <- local e
        TCon _ (TC q [t]) <- Map.lookup n scope
        guard (q == qnMatrix && t == tFloat)
        return n
    readAt i j e = do
        Call _ f (PosArg a (PosArg r (PosArg c PosNil))) KwdNil <- pure (unwrap e)
        guard (primitive f == Just qnMatrixGetFloat && local r == Just i && local c == Just j)
        matrix a

-- A matrix can occur in two roles (e.g. a*a). Check the shape for each
-- role, but give each receiver just one synthetic array binding.
data MatrixAccess = MatrixAccess Name Name Name Name  -- receiver, array, row, column

-- Use the same dimensions for the row-major address, the proof of its
-- largest index, and the runtime layout checks. The original matrix
-- operations are still available if any of the checks fail.
lowerMatrices :: (QName -> QName) -> Nest -> Limits -> Maybe (Nest,[MatrixAccess])
lowerMatrices resolve (Nest scope ds _ (Just (Matrix dst loc op))) proof = do
    guard (Map.null (differenceBounds proof))
    let limits = upperBounds proof
        raw n = UnBox tInt (eVar n)
        access mode m i j = do
            width <- Map.lookup j limits
            let slot = Derived m (globalName "matrix_buffer")
                ix = eBinOp (eBinOp (raw i) Mult width) Plus (raw j)
                bound = Sum (Scale (Counter i) (Fixed width)) (Counter j)
            return ((eVar slot,ix),(MatrixAccess m slot i j,Fits mode slot bound))
        finish accesses plan =
            let (matrices,checks) = unzip accesses
                arrays = Map.fromList [(slot,tArray tFloat) | MatrixAccess _ slot _ _ <- matrices]
            in (Nest (arrays `Map.union` scope) ds checks (Just plan),matrices)
    (Domain i _ _ _ _:Domain j _ _ _ _:rest) <- pure ds
    ((out,pos),output) <- access WriteAt dst i j
    case (rest,op) of
        ([],Fill value) -> do
            guard (fillValue resolve scope i j value)
            let store = Expr loc (eCallV primUArraySetFloat [out,pos,value])
            return (finish [output] (InOrder (Counted i [Counted j [Run [store]]])))
        ([Domain k _ _ _ _],Multiply seed (DotProduct a b fused)) -> do
            ((x,p),left) <- access ReadAt a i k
            ((y,q),right) <- access ReadAt b k j
            let u = eCallV primUArrayGetFloat [x,p]
                v = eCallV primUArrayGetFloat [y,q]
                step = if fused then Fused u v else AddTerm (eBinOp u Mult v)
                schedule = reductionSchedule i j k [] [] [] loc out pos seed step
                result = finish [left,right,output] (Reordered schedule)
            -- Reuse the ordinary dependence, size and separation checks.
            _ <- scheduleFor limits (fst result)
            return result
        _ -> Nothing
lowerMatrices _ nest _ = Just (nest,[])

-- A fill may compute negative values from counters. These arithmetic
-- expressions do not form part of the proof for the store address.
fillValue :: (QName -> QName) -> Scope -> Name -> Name -> Expr -> Bool
fillValue resolve scope i j = scalar
  where
    invariant t n = case Map.lookup n scope of
        Just (TUnboxed _ u) -> t == u
        _ -> False
    scalar e = case unwrap e of
        Float{} -> True
        Var _ (NoQ n) -> invariant tFloat n
        BinOp _ x op y | op `elem` [Plus,Minus,Mult] -> scalar x && scalar y
        Call _ f (PosArg arg PosNil) KwdNil
          | Just q <- primitive f, resolve q == qnFloat -> integerValue arg
        _ -> False
    integerValue e = case unwrap e of
        Int{} -> True
        Var _ (NoQ n) -> n == i || n == j || invariant tInt n
        BinOp _ x op y | op `elem` [Plus,Minus,Mult] -> integerValue x && integerValue y
        _ -> False

fillSchedule :: Nest -> Maybe Schedule
fillSchedule (Nest _ _ _ (Just (InOrder s))) = Just s
fillSchedule _ = Nothing


-- Integer locals describe offsets. Float locals can carry reductions, but
-- cannot influence an address or a trip count. No opaque calls, control transfers,
-- outer-variable assignments or changes of array identity are permitted.
type Indices = Map.Map Name Bound

analyzeNest :: Scope -> Stmt -> Stmt -> Suite -> Maybe Nest
analyzeNest scope first loop following = do
    (domains, checks) <- descend Map.empty [] [] [] first loop []
    guard (length domains >= 2 && any isAccess checks)
    let plan = (Reordered <$> interchange domains following) <|> analyzeRows scope domains following
    return (Nest scope domains checks plan)
  where
    isAccess Fits{} = True
    isAccess _ = False
    fresh ix floats n = Map.notMember n scope && Map.notMember n ix && n `notElem` floats
    arrayName a = do
        n <- local a
        guard (Map.lookup n scope == Just (tArray tFloat))
        return n

    -- A running index must be initialized for each entry to this loop,
    -- incremented once at its end, and dead in the parent's suffix.
    descend ix floats initial prefix start stmt suffix = do
        NormalizedFor _ _ _ _ _ _ (bind@(Assign _ [PVar _ i (Just _)] _) : body) <- normalizedFor start stmt
        guard (fresh ix floats i)
        let domain = Domain i prefix start stmt suffix
            (updates, revBody) = span (isUpdate initial) (reverse body)
            (before, child) = break iteratorBinding (reverse revBody)
        guard (length (nubOrd (map (local . target) updates)) == length updates)
        (ix1, endChecks) <- foldM (advance i initial suffix) (Map.insert i (Counter i) ix, []) updates
        (ix2, fs, locals, checks) <- foldM statement (ix1, floats, [], []) before
        case child of
            [] -> return ([domain], reverse checks ++ endChecks)
            inner : innerLoop : rest -> do
                guard (null updates)
                (ds, cs) <- descend ix2 fs locals (bind:before) inner innerLoop rest
                after <- concat <$> mapM (floatStmt ix2 fs) rest
                return (domain : ds, reverse checks ++ cs ++ after)
            _ -> Nothing
    iteratorBinding (Assign _ [PVar _ n _] _) = isNormalizedForIterator n
    iteratorBinding _ = False
    isUpdate initial (AugAssign _ target PlusA _) = maybe False (`elem` initial) (local target)
    isUpdate _ _ = False
    advance i initial suffix (ix, cs) (AugAssign _ target PlusA step) = do
        n <- local target
        guard (n `elem` initial && n `notElem` free suffix)
        base <- Map.lookup n ix
        stride <- invariant step
        let at k = Sum base (Scale k stride)
        return (Map.insert n (at (Counter i)) ix, Representable (at (Count i)) : cs)
    advance _ _ _ _ _ = Nothing

    statement (ix, fs, locals, cs) (Assign _ [PVar l n (Just ty)] rhs)
      | ty == TUnboxed l tInt || ty == tOpt tInt,
        Just b <- clippedBound scope ix rhs = do
        guard (fresh ix fs n)
        return (Map.insert n (Saved n) ix, fs, locals, Remember n b : cs)
    statement (ix, fs, locals, cs) (Assign _ [PVar _ n (Just (TUnboxed _ t))] rhs) = do
        guard (fresh ix fs n)
        if t == tInt then do
            b <- indexBound ix rhs
            -- Share the proven value. Substituting b at every use would
            -- expand a sequence of offsets like x+x, y+y exponentially.
            return (Map.insert n (Saved n) ix, fs, n:locals, Remember n b : cs)
        else do
            guard (t == tFloat)
            reads <- scalar ix fs rhs
            return (ix, n:fs, locals, reads ++ cs)
    statement (ix, fs, locals, cs) s = do
        more <- floatStmt ix fs s
        return (ix, fs, locals, more ++ cs)

    floatStmt ix fs (Assign _ [PVar _ n Nothing] rhs) | n `elem` fs = scalar ix fs rhs
    floatStmt ix fs (AugAssign _ target PlusA rhs)
      | Just n <- local target, n `elem` fs = scalar ix fs rhs
    floatStmt ix fs (Expr _ store) = do
        Call _ f (PosArg a (PosArg k (PosArg rhs PosNil))) KwdNil <- pure (unwrap store)
        guard (primitive f == Just primUArraySetFloat)
        dst <- arrayName a
        b <- indexBound ix k
        (Fits WriteAt dst b :) <$> scalar ix fs rhs
    floatStmt _ _ _ = Nothing

    scalar ix fs e = case unwrap e of
        Float{} -> Just []
        call | Just (x,y,z) <- fmaArgs call ->
            concat <$> mapM (scalar ix fs) [x,y,z]
        Var _ (NoQ n) | n `elem` fs -> Just []
        BinOp _ x op y | op `elem` [Plus, Minus, Mult] ->
            (++) <$> scalar ix fs x <*> scalar ix fs y
        Call _ f (PosArg a (PosArg k PosNil)) KwdNil
          | primitive f == Just primUArrayGetFloat -> do
            src <- arrayName a
            b <- indexBound ix k
            return [Fits ReadAt src b]
        _ -> Nothing

    -- Only a constant or an invariant can scale an index. Evaluate the
    -- guard with checked arithmetic before trusting any of these bounds.
    indexBound :: Indices -> Expr -> Maybe Bound
    indexBound ix e = case unwrap e of
        Var _ (NoQ n) | Just b <- Map.lookup n ix -> Just b
        BinOp _ x Minus y -> do
            Counter i <- local x >>= (`Map.lookup` ix)
            Counter k <- local y >>= (`Map.lookup` ix)
            return (Difference i k)
        BinOp _ x Plus y -> Sum <$> indexBound ix x <*> indexBound ix y
        BinOp _ x Mult y -> (Scale <$> indexBound ix x <*> invariant y)
                        <|> (Scale <$> indexBound ix y <*> invariant x)
        _ -> invariant e
    invariant e = case unwrap e of
        Int _ k _ | k >= 0 && k <= toInteger (maxBound :: Int64) -> Just (Fixed e)
        Var _ (NoQ n) | Map.member n scope -> Just (Fixed e)
        Dot _ obj _ | Just n <- local obj, Map.member n scope -> Just (Fixed e)
        _ -> Nothing

-- A schedule uses the already validated loop limits and ordinary boxed
-- statements. The backend checks storage identity and any dynamic strides
-- inside the bounds guard, before the first write.
data Interchange = Interchange [Requirement] (Maybe Transpose) Schedule
-- Transpose src[j * nk + k] to a private buffer indexed by k * nc + j.
-- The two index names identify the extents in the validated loop domains.
data Transpose = Transpose Name Name Name Integer  -- source, j, k, maximum elements
data Requirement = Separate Name Name | UnitStride Expr | AtLeast Name Integer
                 | FullSpan Name Name Name
data Schedule = Counted Name [Schedule] | Run Suite | Then Schedule Schedule

-- A change of variables can introduce a counter for j = i - k. Its
-- extent is precisely the difference bound proved for that pair.
differenceIndex :: Name -> Name -> Name
differenceIndex i k = Derived (Derived i k) (globalName "offset")

scheduleBounds :: Limits -> Map.Map Name Expr
scheduleBounds proof = upperBounds proof `Map.union` Map.fromList
    [(differenceIndex i k, width) | ((i,k),width) <- Map.toList (differenceBounds proof)]

-- Prefer interchange without copying. For b[j * nk + k], unit column
-- stride would require nk == 1, contradicting the minimum reduction size.
-- Once the limits are known we can instead prove a dense layout and
-- amortise one transpose over the outer iterations.
scheduleFor :: Map.Map Name Expr -> Nest -> Maybe Interchange
scheduleFor limits (Nest _ domains checks (Just (Reordered schedule))) = do
    [dst] <- pure [n | Fits WriteAt n _ <- checks]
    let sources = nubOrd [src | Fits ReadAt src _ <- checks]
    guard (not (null sources) && dst `notElem` sources)
    let separate = map (Separate dst) sources
        plan j copy sizes accesses = do
            strides <- columnStrides j accesses
            let possible (ix, minimumSize) = case unwrap (limits Map.! ix) of
                    Int _ n _ -> n >= minimumSize
                    e -> e `notElem` map unwrap strides
            guard (all possible sizes)
            let tests = map (uncurry AtLeast) sizes ++ map UnitStride strides ++ separate
            return (Interchange tests copy schedule)
    case [n | Domain n _ _ _ _ <- domains] of
        [i,k] -> do
            -- Only a clipped window covers the full product of the two
            -- input ranges. A triangle also has a difference bound.
            guard (any isWindow checks)
            let j = differenceIndex i k
            guard (Map.member j limits)
            -- Short filters benefit from the original in-register sum.
            return (Interchange (AtLeast j 64 : FullSpan i k j : separate) Nothing schedule)
        [i,j,k] -> plan j Nothing [(j,16), (k,2)] checks <|> do
            src <- denseInput j k (limits Map.! k) checks
            -- Only this input now has a different layout. All other reads and
            -- the output still have to pass the ordinary column-stride proof.
            let copied (Fits ReadAt n _) = n == src
                copied _ = False
                -- Bound the temporary to 8 MiB of doubles. Require enough
                -- reuse, consecutive columns and terms to pay for the copy.
                copy = Transpose src j k (1024 * 1024)
            plan j (Just copy) [(i,16), (j,64), (k,64)] (filter (not . copied) checks)
        _ -> Nothing
  where
    isWindow (Remember _ LowerClip{}) = True
    isWindow _ = False
scheduleFor _ _ = Nothing

-- Every read of the chosen array must use the same zero-offset subscript.
-- A matching column coefficient alone would also admit padding, a row
-- offset or a non-unit k stride. Keep those on the original path.
denseInput :: Name -> Name -> Expr -> [Check] -> Maybe Name
denseInput j k nk checks = do
    let reads = [(src, dense b) | Fits ReadAt src b <- checks]
    [src] <- pure (nubOrd [n | (n, True) <- reads])
    guard ((src, False) `notElem` reads)
    return src
  where
    saved = Map.fromList [(n,b) | Remember n b <- checks]
    resolve (Saved n) | Just b <- Map.lookup n saved = resolve b
    resolve b = b
    dense b = case resolve b of
        Sum x y -> row x && offset y || row y && offset x
        _ -> False
    row x = case resolve x of
        Scale (Counter n) (Fixed width) -> n == j && unwrap width == unwrap nk
        _ -> False
    offset x = case resolve x of
        Counter n -> n == k
        Scale (Counter n) (Fixed step) | Int _ 1 _ <- unwrap step -> n == k
        _ -> False

-- With full support, the change of variables j = i-k visits every pair
-- (k,j) once. For fixed k the stores to output[k+j] are independent.
-- Every output still sees its contributions in order of increasing k.
interchange :: [Domain] -> Suite -> Maybe Schedule
interchange [ Domain i [] _ outer []
            , Domain k [_,_,_,initial] start inner [Expr loc store] ] following = do
    guard (all (`notElem` free following) (assigned [outer]))
    (acc, seed, a, pos) <- reduction initial store
    guard (local pos == Just i)
    NormalizedFor _ _ _ _ _ _ [_, add] <- normalizedFor start inner
    step <- contribution acc add
    (lhs,rhs) <- case step of
        AddTerm term -> do
            BinOp _ x Mult y <- pure (unwrap term)
            return (x,y)
        Fused x y -> return (x,y)
    let j = differenceIndex i k
        raw n = UnBox tInt (eVar n)
        -- Keep operand order, including for a reversed product.
        load e = do
            Call _ f (PosArg src (PosArg index PosNil)) KwdNil <- pure (unwrap e)
            guard (primitive f == Just primUArrayGetFloat)
            case unwrap index of
                BinOp _ x Minus y | local x == Just i, local y == Just k ->
                    Just (True, eCallV primUArrayGetFloat [src, raw j])
                _ | local index == Just k -> Just (False, e)
                _ -> Nothing
    (left, x) <- load lhs
    (right, y) <- load rhs
    guard (left /= right)
    let dest = eBinOp (raw k) Plus (raw j)
        write p value = Expr loc (eCallV primUArraySetFloat [a, p, value])
        partial = eCallV primUArrayGetFloat [a, dest]
        mapped = case step of
            AddTerm _ -> AddTerm (eBinOp x Mult y)
            Fused _ _ -> Fused x y
        update = write dest (applyStep partial mapped)
    return (Then (Counted i [Run [write pos seed]]) (Counted k [Counted j [Run [update]]]))
-- For one outer iteration, j must select a different output slot for
-- every column. Reads may overlap one another but never the output.
-- The k recurrence stays in order, with one accumulator per column.
interchange [ Domain i [] _ outer []
            , Domain j (_:row) _ _ []
            , Domain k (_:column) start inner [Expr loc store] ] following = do
    guard (all (`notElem` free following) (assigned [outer]))
    guard (all (binding tInt) row)
    let (offsets, rest) = span (binding tInt) column
    [bindingSum] <- pure rest
    (acc, initial, a, pos) <- reduction bindingSum store
    NormalizedFor _ _ _ _ _ _ (_:body) <- normalizedFor start inner
    let (temps, step) = span (binding tFloat) body
    add : updates <- pure step
    stepOp <- contribution acc add
    guard (acc `notElem` free temps)
    -- Stage 2 has verified the trailing increments, including the final
    -- update. Reconstruct each running index from its initial value at k.
    advances <- mapM (advanceAt k (assigned offsets)) updates
    -- Avoid repeating input-only offsets in the initialisation loop.
    let initOffsets = if any (`elem` free pos) (assigned offsets) then offsets else []
    return (reductionSchedule i j k row initOffsets (offsets ++ advances ++ temps)
                              loc a pos initial stepOp)
  where
    binding ty (Assign _ [PVar _ _ (Just (TUnboxed _ t))] _) = ty == t
    binding _ _ = False
    advanceAt k locals (AugAssign l target PlusA stride)
      | Just n <- local target, n `elem` locals =
        Just (AugAssign l target PlusA (eBinOp (UnBox tInt (eVar k)) Mult stride))
    advanceAt _ _ _ = Nothing
interchange _ _ = Nothing

-- Both flat arrays and dense matrices use the same increasing-k traversal.
reductionSchedule :: Name -> Name -> Name -> Suite -> Suite -> Suite ->
                     SrcLoc -> Expr -> Expr -> Expr -> ReductionStep -> Schedule
reductionSchedule i j k row initializers steps loc a pos initial step =
    Counted i [Run row, initCols, Counted k [stepCols]]
  where
    write e = Expr loc (eCallV primUArraySetFloat [a,pos,e])
    partial = eCallV primUArrayGetFloat [a,pos]
    initCols = Counted j [Run (initializers ++ [write initial])]
    stepCols = Counted j [Run (steps ++ [write (applyStep partial step)])]

-- A private float accumulator with a literal seed and one final store.
reduction :: Stmt -> Expr -> Maybe (Name, Expr, Expr, Expr)
reduction (Assign _ [PVar _ acc (Just (TUnboxed _ t))] initial) store = do
    guard (t == tFloat)
    Float{} <- pure (unwrap initial)
    Call _ f (PosArg a (PosArg pos (PosArg value PosNil))) KwdNil <- pure (unwrap store)
    guard (primitive f == Just primUArraySetFloat && local value == Just acc)
    return (acc, initial, a, pos)
reduction _ _ = Nothing

-- Keep the operands of an explicit FMA independent until combined with
-- the partial sum. Building a multiplication node here would round too early.
data ReductionStep = AddTerm Expr | Fused Expr Expr

fmaArgs :: Expr -> Maybe (Expr,Expr,Expr)
fmaArgs e = do
    Call _ f (PosArg x (PosArg y (PosArg z PosNil))) KwdNil <- pure (unwrap e)
    guard (primitive f == Just mathFma)
    return (x,y,z)

splitUpdate :: Expr -> Maybe (Expr,ReductionStep)
splitUpdate e
  | BinOp _ old Plus t <- unwrap e = Just (old, AddTerm t)
  | Just (x,y,old) <- fmaArgs e = Just (old, Fused x y)
  | otherwise = Nothing

applyStep :: Expr -> ReductionStep -> Expr
applyStep old (AddTerm term) = eBinOp old Plus term
applyStep old (Fused x y) = eCallV mathFma [x,y,old]

contribution :: Name -> Stmt -> Maybe ReductionStep
contribution acc stmt = do
    step <- case stmt of
        AugAssign _ target PlusA rhs | local target == Just acc -> Just (AddTerm rhs)
        Assign _ [PVar _ n Nothing] rhs | n == acc -> do
            (old,op) <- splitUpdate rhs
            guard (local old == Just acc)
            return op
        _ -> Nothing
    -- A second read of acc through either operand would change the recurrence.
    let operands = case step of AddTerm x -> [x]; Fused x y -> [x,y]
    guard (acc `notElem` free operands)
    return step

-- Both kernels accept exactly one product per update. Keep the operand
-- order and remember whether the source explicitly requested one rounding.
data DotProduct = DotProduct { dotLeft :: Name, dotRight :: Name, dotFused :: Bool }
data DotPlan = DotPlan Name Name DotProduct  -- index, incoming accumulator, inputs
data RowPlan = RowPlan Name Name Name DotProduct  -- row, depth, output, inputs

productOperands :: Name -> Stmt -> Maybe (Expr,Expr,Bool)
productOperands acc stmt = do
    step <- contribution acc stmt
    case step of
        Fused u v -> return (u,v,True)
        AddTerm term -> do
            BinOp _ u Mult v <- pure (unwrap term)
            return (u,v,False)

productReads :: Scope -> Name -> Stmt -> Maybe (DotProduct, Expr, Expr)
productReads scope acc stmt = do
    (left,right,fused) <- productOperands acc stmt
    let readAt e = do
            Call _ f (PosArg arr (PosArg ix PosNil)) KwdNil <- pure (unwrap e)
            guard (primitive f == Just primUArrayGetFloat)
            x <- local arr
            guard (Map.lookup x scope == Just (tArray tFloat))
            return (x,unwrap ix)
    (a,i) <- readAt left
    (x,j) <- readAt right
    return (DotProduct a x fused,i,j)

analyzeDot :: Scope -> Suite -> Suite -> Maybe DotPlan
analyzeDot scope [Assign _ [PVar _ k (Just _)] _, step] following = do
    guard (Map.notMember k scope && k `notElem` free following)
    acc <- case step of
        AugAssign _ v PlusA _ -> local v
        Assign _ [PVar _ n Nothing] _ -> Just n
        _ -> Nothing
    Just (TUnboxed _ t) <- pure (Map.lookup acc scope)
    guard (t == tFloat)
    (p,i,j) <- productReads scope acc step
    guard (local i == Just k && local j == Just k)
    return (DotPlan k acc p)
analyzeDot _ _ _ = Nothing

dotIters :: Plans -> [Name]
dotIters plans = [n | (n, DotLoop _) <- Map.toAscList plans]

dotPlan :: Plans -> Name -> Expr -> Maybe DotPlan
dotPlan plans iter stop = do
    DotLoop plan@(DotPlan _ _ p) <- Map.lookup iter plans
    guard (arrayLength stop == Just (dotLeft p))
    return plan

-- For a[i*n+k] * x[k], save n until counted-loop validation supplies
-- the inner limit. Blocking rows requires private sums and disjoint output.
analyzeRows :: Scope -> [Domain] -> Suite -> Maybe NestPlan
analyzeRows scope [Domain i [] _ outer [],
                   Domain k [_,initial] start inner [Expr _ store]] following = do
    guard (all (`notElem` free following) (assigned [outer]))
    (acc,seed,out,pos) <- reduction initial store
    Float _ z _ <- pure (unwrap seed)
    guard (z == 0 && not (isNegativeZero z) && local pos == Just i)
    y <- local out
    NormalizedFor _ _ _ _ _ _ [_,step] <- normalizedFor start inner
    (p,ix,j) <- productReads scope acc step
    BinOp _ base Plus col <- pure ix
    BinOp _ row Mult stride <- pure (unwrap base)
    guard (local row == Just i && local col == Just k && local j == Just k)
    guard (y /= dotLeft p && y /= dotRight p)
    return (DenseRows stride (RowPlan i k y p))
analyzeRows _ _ _ = Nothing

rowPlan :: Nest -> Limits -> Maybe (RowPlan,[Requirement])
rowPlan (Nest _ _ _ (Just (DenseRows stride plan@(RowPlan i k y p)))) proof = do
    guard (Map.null (differenceBounds proof))
    depth <- Map.lookup k (upperBounds proof)
    guard (unwrap stride == unwrap depth)
    -- Only enter the blocked traversal for at least one full group of
    -- eight rows and one pair of consecutive columns.
    return (plan,[AtLeast i 8, AtLeast k 2, Separate y (dotLeft p), Separate y (dotRight p)])
rowPlan _ _ = Nothing

-- Recover the two zero-offset, two-axis reads of an explicit FMA product
-- after interchange. Running offsets have already been rewritten as
-- initial + k * stride. A missing coefficient denotes one. The caller
-- must still check the four strides against depth, 1, columns and 1.
type MatrixInput = (Name, Maybe Expr, Maybe Expr)

productLayout :: Name -> Name -> Name -> Suite -> ReductionStep
              -> Maybe (MatrixInput, MatrixInput)
productLayout i k j prefix (Fused lhs rhs) = do
    offsets <- foldM bind (Map.fromList [(n,[(n,Nothing)]) | n <- [i,k,j]]) prefix
    (,) <$> matrixRead offsets i k lhs <*> matrixRead offsets k j rhs
  where
    matrixRead env r c e = do
        Call _ f (PosArg src (PosArg ix PosNil)) KwdNil <- pure (unwrap e)
        guard (primitive f == Just primUArrayGetFloat)
        a <- local src
        terms <- index env ix
        guard (length terms == 2)
        (,,) a <$> lookup r terms <*> lookup c terms
    bind env (Assign _ [PVar _ n (Just (TUnboxed _ t))] e) | t == tInt = do
        terms <- index env e
        return (Map.insert n terms env)
    bind env (AugAssign _ target PlusA rhs) = do
        n <- local target
        old <- Map.lookup n env
        terms <- combine old =<< index env rhs
        return (Map.insert n terms env)
    bind _ _ = Nothing
    combine xs ys = do
        guard (length xs + length ys <= 2)
        return (xs ++ ys)
    index env e = case unwrap e of
        Var _ (NoQ n) -> Map.lookup n env
        BinOp _ x Mult y -> do
            n <- local x
            guard (n `elem` [i,k,j])
            -- The bounds proof has already established y is invariant.
            return [(n,Just y)]
        BinOp _ x Plus y -> do
            xs <- index env x
            combine xs =<< index env y
        _ -> Nothing
productLayout _ _ _ _ _ = Nothing

data Stride = Invariant | Unit | Dynamic Expr | Other

-- A unit output stride proves distinct writes for different j. For
-- profitability, also require invariant or consecutive input accesses.
-- Unknown single coefficients can be tested once outside the entire nest.
columnStrides :: Name -> [Check] -> Maybe [Expr]
columnStrides j checks = nubBy (\x y -> unwrap x == unwrap y) . snd <$> foldM inspect (Map.empty, []) checks
  where
    inspect (saved, tests) (Remember n b) =
        Just (Map.insert n (stride saved b) saved, tests)
    inspect state (Representable _) = Just state
    inspect state@(saved, tests) (Fits access _ b) = case (access, stride saved b) of
        (_, Unit) -> Just state
        (ReadAt, Invariant) -> Just state
        (ReadAt, Dynamic e) -> Just (saved, e:tests)
        _ -> Nothing
    stride _ (Counter n) | n == j = Unit
    stride saved (Saved n) = Map.findWithDefault Other n saved
    stride saved (Sum a b) = case (stride saved a, stride saved b) of
        (Invariant, s) -> s
        (s, Invariant) -> s
        _ -> Other
    stride saved (Scale a (Fixed e)) = case (stride saved a, unwrap e) of
        (Invariant, _) -> Invariant
        (_, Int _ 0 _) -> Invariant
        (s, Int _ 1 _) -> s
        (_, Int{}) -> Other
        (Unit, _) -> Dynamic e
        _ -> Other
    stride _ Scale{} = Other
    stride _ _ = Invariant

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
