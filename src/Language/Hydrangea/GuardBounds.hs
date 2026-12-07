{-# LANGUAGE OverloadedStrings #-}

-- | Guard-derived loop bounds.
--
-- A loop whose body is a run of pure assignments followed by a one-armed
-- @if c then ...@ does nothing in an iteration where @c@ is false.  When a
-- conjunct of @c@ bounds an iterator, those iterations can be skipped
-- instead of tested.  The body, and every strategy the parallelizer chose
-- for it, is left alone; this module only says over which iterations the
-- loop may run, and 'Language.Hydrangea.CodegenC' emits the tighter loop.
--
-- Two shapes are recognised.
--
-- * A 1-D loop @for i < B@ with a conjunct @i < e@, @e@ loop-invariant:
--   the loop runs @i < min(B, e)@.
--
-- * A flat loop over a 2-D rectangle, @for i < N*M@ with
--   @nd = flat_to_nd(i, (N, M))@, @j = nd.0@, @k = nd.1@ -- the shape every
--   2-D scatter lowers to.  A conjunct @k < e(j)@, where @e@ depends only on
--   @j@ and invariants, makes the loop a ragged nest
--
--   > for j < N:                      (outer; dynamically scheduled)
--   >   lim = min(M, e(j))
--   >   for k < lim: i = j*M + k; body
--
--   and a conjunct @j < e@, @e@ invariant, clamps the outer trip count.
--
-- Soundness.  The guard stays in the body, so every iteration that still
-- runs does exactly what it did before; the dropped iterations are exactly
-- ones whose guard is false, whose only effect was computing pure
-- temporaries.  The bound's slice is copied out of the body (under fresh
-- names) and evaluated where the original evaluated it -- once per row, or
-- once per loop -- and only when the original would have run at least one
-- iteration, so it introduces no load or division the original did not
-- perform.  It may not read an array the loop writes (directly or through a
-- copy), since a scatter could change the bound mid-row.
module Language.Hydrangea.GuardBounds
  ( Limit (..)
  , InnerNest (..)
  , RaggedLoop (..)
  , raggedLoops
  ) where

import Control.Monad (guard)
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as S

import Language.Hydrangea.CFG
import Language.Hydrangea.CFGCore (Atom (..), BinOp (..), CType (..), RHS (..))

-- | An upper bound on an iterator: @prelude; iter < atom (+1)@.
data Limit = Limit
  { limPrelude :: [Stmt]  -- ^ Pure assignments (fresh names) computing 'limAtom'.
  , limAtom    :: Atom
  , limPlusOne :: Bool    -- ^ The guard was @<=@, so the trip count is @atom + 1@.
  }
  deriving (Eq, Show)

-- | The column loop of a ragged nest.
data InnerNest = InnerNest
  { inRowIter :: CVar         -- ^ Fresh outer (row) iterator.
  , inColIter :: CVar         -- ^ Fresh inner (column) iterator.
  , inRows    :: Atom         -- ^ N, the rectangle's row count.
  , inCols    :: Atom         -- ^ M, the rectangle's column count.
  , inLimit   :: Maybe Limit  -- ^ Per-row column bound; its prelude reads 'inRowIter'.
  }
  deriving (Eq, Show)

-- | How to run a loop over fewer iterations than its bound.
data RaggedLoop = RaggedLoop
  { rlOuterLimit :: Maybe Limit      -- ^ Loop-invariant bound on the outer iterator.
  , rlInner      :: Maybe InnerNest  -- ^ 'Nothing' for a 1-D loop.
  }
  deriving (Eq, Show)

-- | Find every loop in a procedure body that can run over fewer iterations,
-- keyed by its (unique) iterator.  Also returns the C types of the fresh
-- variables the preludes define.
raggedLoops :: Map CVar CType -> [Stmt] -> (Map CVar RaggedLoop, Map CVar CType)
raggedLoops typeEnv procStmts =
  foldl' add (M.empty, M.empty) (allLoops procStmts)
  where
    procDefs = collectDefs procStmts
    aliasOf = aliasClosure procStmts

    add acc@(loops, tys) (encl, spec, body) =
      case analyseLoop typeEnv procDefs aliasOf encl spec body of
        Just (iter, rl, newTys) -> (M.insert iter rl loops, M.union newTys tys)
        Nothing -> acc

-- ---------------------------------------------------------------------------
-- Per-loop analysis
-- ---------------------------------------------------------------------------

-- | What an atom in the loop body ultimately depends on.
data Root = RIter | RRow | RCol
  deriving (Eq, Ord, Show)

analyseLoop
  :: Map CVar CType
  -> Map CVar [RHS]
  -> (CVar -> Set CVar)
  -> Set CVar
  -> LoopSpec
  -> [Stmt]
  -> Maybe (CVar, RaggedLoop, Map CVar CType)
analyseLoop typeEnv procDefs aliasOf encl spec body = do
  [iter] <- Just (lsIters spec)
  [bound] <- Just (lsBounds spec)
  guard (all (== IConst 0) (lsOrigins spec))
  (cond, thn, revPrefix, isRed) <- guardedForm typeEnv (reverse body)
  if isRed
    then guard (serialOrVector (lsExec spec) && lsRole spec `notElem` [LoopFold, LoopIterate, LoopCopy])
    else do
      guard (lsRed spec == Nothing)
      guard (lsRole spec `notElem` [LoopFold, LoopIterate, LoopCopy, LoopReductionWrapper, LoopReduction])
  let prefix = reverse revPrefix
  guard (not (any hasBreakOrReturn thn))
  -- The prefix must be pure: straight-line assignments, each defined once,
  -- and conditionals whose arms are themselves pure (a clamp such as
  -- @if e < n then e else n - 1@ lowers to one).  A variable a conditional
  -- assigns has no single definition, so no bound may depend on it.
  prefixItems <- traverse prefixItem prefix
  let prefixDefs = concat [ds | Left ds <- prefixItems]
      condDefined = S.unions [vs | Right vs <- prefixItems]
      defs = M.fromListWith (++) [(v, [r]) | (v, r) <- prefixDefs]
  guard (all ((== 1) . length) defs)
  guard (S.null (condDefined `S.intersection` M.keysSet defs))
  let def v = case M.lookup v defs of
        Just [r] -> Just r
        _ -> Nothing
      written = S.unions (map aliasOf (S.toList (writtenArrays body)))
      -- Variables the body assigns outside the prefix's single definitions
      -- (the guarded arm, an accumulator): never loop-invariant.
      bodyAssigned = M.keysSet (collectDefs body) `S.difference` M.keysSet defs
      -- Component @i@ of a tuple the prefix builds, @ix = (a0, ..., an)@.
      -- Only in a 1-D loop: its slice is copied with the iterator at 0.
      tupleComponent ix i = do
        guard (null ndInfo)
        RTuple as <- def ix
        guard (i >= 0 && fromIntegral i < length as)
        Just (as !! fromIntegral i)
      -- A row-major view of the iterator: @idx = flat_to_nd(base + iter, shp)@
      -- with @base = J * W@, @W@ the last extent of @shp@ and the loop's
      -- bound, and @J@ an enclosing loop's iterator (so @J >= 0@).  For
      -- @0 <= iter < W@ the last coordinate is @iter@ and the others are those
      -- of @flat_to_nd(base, shp)@, independent of @iter@.  Returns the rank.
      rowMajor idxV = do
        RFlatToNd (AVar flat) (AVar shp) <- def idxV
        RBinOp CAdd a b <- def flat
        baseV <- case (a, b) of
          (AVar x, AVar y) | y == iter, x /= iter -> Just x
                           | x == iter, y /= iter -> Just y
          _ -> Nothing
        Nothing <- Just (def baseV)
        guard (not (baseV `S.member` bodyAssigned))
        Just [RBinOp CMul p q] <- Just (M.lookup baseV procDefs)
        Just [RTuple comps] <- Just (M.lookup shp procDefs)
        guard (length comps >= 2)
        let w = last comps
            sameW x = x == w || case x of
              AVar v -> M.lookup v procDefs == Just [RShapeLast (AVar shp)]
              _ -> False
            jOk x = case x of
              AVar jv -> jv `S.member` encl
              _ -> False
            boundOk = case bound of
              IVar bv -> sameW (AVar bv)
              IConst c -> w == AInt c
              _ -> False
        guard ((jOk p && sameW q) || (jOk q && sameW p))
        guard boundOk
        Just (length comps)
      -- The 2-D view, if the body recovers (row, col) from the flat index.
      ndInfo = listToMaybe
        [ (nd, n, m)
        | (nd, RFlatToNd (AVar i') (AVar shp)) <- prefixDefs
        , i' == iter
        , Just [RTuple [n, m]] <- [M.lookup shp procDefs]
        , coversRectangle shp n m
        ]
      -- The loop runs over exactly the rectangle's cells.
      coversRectangle shp n m = case bound of
        IVar sz -> M.lookup sz procDefs == Just [RShapeSize (AVar shp)]
        IConst c | AInt a <- n, AInt b <- m -> a * b == c
        _ -> False
      -- Resolve a variable through copies to the iterator coordinate it is.
      coord v
        | v == iter = Just RIter
        | otherwise = case def v of
            Just (RAtom (AVar w)) -> coord w
            Just (RProj i (AVar ix))
              | Just rank <- rowMajor ix, i == fromIntegral rank - 1 -> Just RIter
              | Just (AVar w) <- tupleComponent ix i -> coord w
            Just (RProj 0 (AVar nd)) | Just (nd', _, _) <- ndInfo, nd == nd' -> Just RRow
            Just (RProj 1 (AVar nd)) | Just (nd', _, _) <- ndInfo, nd == nd' -> Just RCol
            _ -> Nothing
      -- Roots of an atom, or Nothing if its slice uses anything we can't copy.
      roots :: Atom -> Maybe (Set Root)
      roots (AVar v) = rootsVar S.empty v
      roots (AVecVar _) = Nothing
      roots _ = Just S.empty
      rootsVar seen v
        | v `S.member` seen = Nothing
        | Just c <- coord v = Just (S.singleton c)
        | v `S.member` condDefined = Nothing
        | Just (RProj i (AVar ix)) <- def v
        , Just rank <- rowMajor ix, i < fromIntegral rank - 1 = Just S.empty
        -- A component of a tuple the body builds is that component.
        | Just (RProj i (AVar ix)) <- def v
        , Just c <- tupleComponent ix i = roots' c
        | otherwise = case def v of
            Nothing
              | v `S.member` bodyAssigned -> Nothing
              | otherwise -> Just S.empty        -- defined outside the loop
            Just rhs -> do
              guard (typeKnown v)
              atoms <- sliceableAtoms rhs
              S.unions <$> traverse (rootsAtom (S.insert v seen)) atoms
      roots' a = case a of
        AVar w -> rootsVar S.empty w
        AVecVar _ -> Nothing
        _ -> Just S.empty
      rootsAtom seen (AVar w) = rootsVar seen w
      rootsAtom _ (AVecVar _) = Nothing
      rootsAtom _ _ = Just S.empty
      typeKnown v = case M.lookup v typeEnv of
        Just CTInt64 -> True
        Just CTBool -> True
        Just CTDouble -> True
        _ -> False
      -- RHS forms a bound's slice may contain.
      sliceableAtoms rhs = case rhs of
        RAtom a -> Just [a]
        RBinOp _ a b -> Just [a, b]
        RUnOp _ a -> Just [a]
        RArrayLoad (AVar arr) ix
          | Nothing <- def arr
          , S.null (aliasOf arr `S.intersection` written) -> Just [ix]
        _ -> Nothing
      -- Conjuncts of the guard, as upper bounds @x < y@ / @x <= y@.
      conjuncts a = case a of
        AVar v | Just (RBinOp CAnd x y) <- def v -> conjuncts x ++ conjuncts y
        AVar v | Just r <- def v -> [r]
        _ -> []
      upper r = case r of
        RBinOp CLt (AVar x) y -> Just (x, y, False)
        RBinOp CLe (AVar x) y -> Just (x, y, True)
        RBinOp CGt y (AVar x) -> Just (x, y, False)
        RBinOp CGe y (AVar x) -> Just (x, y, True)
        _ -> Nothing
      bounds =
        [ (c, y, le, rs)
        | (x, y, le) <- mapMaybe upper (conjuncts cond)
        , Just c <- [coord x]
        , Just rs <- [roots y]
        ]
      rowIter = iter <> "_row"
      colIter = iter <> "_col"
      mkLimit sub y le =
        let (pre, y', renamed) = sliceOut def sub ("_gb_" <> iter) y
         in Just ( Limit pre y' le
                 , M.fromList [(v', t) | (v, v') <- renamed, Just t <- [M.lookup v typeEnv]] )
      firstJust = listToMaybe . mapMaybe id
  case ndInfo of
    Nothing -> do
      -- 1-D: an invariant bound on the iterator itself.
      -- A row-major coordinate other than the last is computed at iter = 0.
      let iterZero v = if v == iter then Just (AInt 0) else Nothing
      (lim, tys) <- firstJust
        [ mkLimit iterZero y le
        | (RIter, y, le, rs) <- bounds, S.null rs ]
      Just (iter, RaggedLoop (Just lim) Nothing, tys)
    Just (nd, n, m) -> do
      let rowSub v = case def v of
            Just (RProj 0 (AVar nd')) | nd' == nd -> Just (AVar rowIter)
            _ -> Nothing
          outer = firstJust
            [ mkLimit (const Nothing) y le
            | (RRow, y, le, rs) <- bounds, S.null rs ]
          inner = firstJust
            [ mkLimit rowSub y le
            | (RCol, y, le, rs) <- bounds, rs `S.isSubsetOf` S.singleton RRow ]
      guard (maybe False (const True) outer || maybe False (const True) inner)
      let nest = InnerNest rowIter colIter n m (fst <$> inner)
          tys = M.union (maybe M.empty snd outer) (maybe M.empty snd inner)
      Just (iter, RaggedLoop (fst <$> outer) (Just nest), tys)

-- | Copy the backward slice of an atom out of the body, renaming every
-- variable it defines with @suffix@.  @sub@ replaces a variable by an atom
-- outright (the row coordinate becomes the row iterator).  Only called on
-- atoms whose slice 'roots' accepted.
sliceOut
  :: (CVar -> Maybe RHS) -> (CVar -> Maybe Atom) -> CVar -> Atom
  -> ([Stmt], Atom, [(CVar, CVar)])
sliceOut def sub suffix a0 =
  let (ren, acc) = goAtom (M.empty, []) a0
   in (reverse acc, renameAtom ren a0, [(v, v') | (v, AVar v') <- M.toList ren])
  where
    goAtom st (AVar v) = goVar st v
    goAtom st _ = st
    goVar st@(ren, _) v
      | v `M.member` ren = st
      | Just _ <- sub v = st
      | otherwise = case def v of
          Nothing -> st
          Just rhs ->
            let (ren', acc') = foldl' goAtom st (renamedAtoms rhs)
                v' = v <> suffix
             in (M.insert v (AVar v') ren', SAssign v' (renameRHS ren' rhs) : acc')
    renameAtom ren (AVar v) = case sub v of
      Just a -> a
      Nothing -> M.findWithDefault (AVar v) v ren
    renameAtom _ a = a
    renameRHS ren rhs = case rhs of
      RAtom a -> RAtom (renameAtom ren a)
      RBinOp op a b -> RBinOp op (renameAtom ren a) (renameAtom ren b)
      RUnOp op a -> RUnOp op (renameAtom ren a)
      RArrayLoad arr ix -> RArrayLoad arr (renameAtom ren ix)
      RProj i a -> RProj i (renameAtom ren a)
      RFlatToNd a b -> RFlatToNd (renameAtom ren a) (renameAtom ren b)
      RTuple as -> RTuple (map (renameAtom ren) as)
      other -> other

-- | The atoms 'sliceOut' renames: the scalar operands of a slice's RHS.  An
-- array load's array is a buffer, not a value to copy out.
renamedAtoms :: RHS -> [Atom]
renamedAtoms rhs = case rhs of
  RAtom a -> [a]
  RBinOp _ a b -> [a, b]
  RUnOp _ a -> [a]
  RArrayLoad _ ix -> [ix]
  RProj _ a -> [a]
  RFlatToNd a b -> [a, b]
  RTuple as -> as
  _ -> []

-- ---------------------------------------------------------------------------
-- Procedure-level helpers
-- ---------------------------------------------------------------------------

assignOf :: Stmt -> Maybe (CVar, RHS)
assignOf (SAssign v rhs) | pureRHS rhs = Just (v, rhs)
assignOf _ = Nothing

-- | One statement of the prefix before the guard: a pure assignment, or a
-- conditional of pure statements (returning the variables it assigns).
prefixItem :: Stmt -> Maybe (Either [(CVar, RHS)] (Set CVar))
prefixItem stmt = case stmt of
  SAssign {} -> Left . pure <$> assignOf stmt
  SIf _ t e -> Right <$> pureArms (t ++ e)
  _ -> Nothing
  where
    pureArms = fmap S.unions . traverse pureStmt
    pureStmt st = case st of
      SAssign v _ -> S.singleton v <$ assignOf st
      SIf _ t e -> pureArms (t ++ e)
      _ -> Nothing

-- | RHS forms that may be skipped in a dropped iteration.  Everything but
-- allocation, stores and frees; calls are to pure procedures.
pureRHS :: RHS -> Bool
pureRHS rhs = case rhs of
  RArrayAlloc _ -> False
  RVecStore {} -> False
  RArrayFree _ -> False
  _ -> True

hasBreakOrReturn :: Stmt -> Bool
hasBreakOrReturn stmt = case stmt of
  SBreak -> True
  SReturn _ -> True
  SIf _ t e -> any hasBreakOrReturn t || any hasBreakOrReturn e
  SParallelRegion b -> any hasBreakOrReturn b
  _ -> False  -- a break inside a nested loop exits that loop

-- | Every loop in a statement list, outermost first, with the iterators of
-- the loops around it that start at 0 (so are never negative).
allLoops :: [Stmt] -> [(Set CVar, LoopSpec, [Stmt])]
allLoops = goList S.empty
  where
    goList encl = concatMap (go encl)
    go encl stmt = case stmt of
      SLoop spec body ->
        let encl' = if all (== IConst 0) (lsOrigins spec)
                      then encl `S.union` S.fromList (lsIters spec) else encl
         in (encl, spec, body) : goList encl' body
      SIf _ t e -> goList encl t ++ goList encl e
      SParallelRegion b -> goList encl b
      _ -> []

-- | A loop with no OpenMP worksharing: dropping iterations from a serial or
-- SIMD reduction only drops identity contributions.
serialOrVector :: ExecPolicy -> Bool
serialOrVector ex = case ex of
  Serial -> True
  Vector _ -> True
  _ -> False

-- | The guarded shape of a loop body, given reversed: a run of statements
-- followed by @if c then ...@ with no else arm, or by an accumulation whose
-- contribution is an exact identity when @c@ is false,
--
-- > if c then r = ... else r = id
-- > acc = acc op r          -- int + with id 0, int * with id 1
--
-- Either way an iteration with @c@ false changes nothing.  Returns the
-- condition, the guarded arm, the reversed prefix, and whether it is the
-- accumulation form.
guardedForm :: Map CVar CType -> [Stmt] -> Maybe (Atom, [Stmt], [Stmt], Bool)
guardedForm typeEnv revBody = case revBody of
  SIf cond thn [] : revPrefix -> Just (cond, thn, revPrefix, False)
  SAssign acc (RBinOp op x y) : SIf cond thn [SAssign r (RAtom ident)] : revPrefix
    | Just rv <- other acc x y, rv == r, r /= acc
    -- The contribution is an int (accumulators are not always typed).
    , M.lookup r typeEnv == Just CTInt64
    , M.lookup acc typeEnv `elem` [Nothing, Just CTInt64]
    , identityOf op == Just ident
    , not (acc `S.member` M.keysSet (collectDefs (thn ++ revPrefix)))
    , r `S.member` M.keysSet (collectDefs thn) ->
        Just (cond, thn, revPrefix, True)
  _ -> Nothing
  where
    other acc a b = case (a, b) of
      (AVar u, AVar v) | u == acc -> Just v
                       | v == acc -> Just u
      _ -> Nothing
    identityOf op = case op of
      CAdd -> Just (AInt 0)
      CMul -> Just (AInt 1)
      _ -> Nothing

-- | Every assignment in a statement list, including nested ones.
collectDefs :: [Stmt] -> Map CVar [RHS]
collectDefs = M.fromListWith (++) . concatMap go
  where
    go stmt = case stmt of
      SAssign v rhs -> [(v, [rhs])]
      SLoop _ body -> concatMap go body
      SIf _ t e -> concatMap go t ++ concatMap go e
      SParallelRegion b -> concatMap go b
      _ -> []

-- | Arrays a statement list writes, including nested statements.
writtenArrays :: [Stmt] -> Set CVar
writtenArrays = S.unions . map go
  where
    go stmt = case stmt of
      SArrayWrite (AVar a) _ _ -> S.singleton a
      SAssign _ (RVecStore (AVar a) _ _) -> S.singleton a
      SLoop _ body -> writtenArrays body
      SIf _ t e -> writtenArrays t `S.union` writtenArrays e
      SParallelRegion b -> writtenArrays b
      _ -> S.empty

-- | The set of variables an array variable may share a buffer with, via
-- copies in either direction (reflexive).
aliasClosure :: [Stmt] -> CVar -> Set CVar
aliasClosure stmts = \v -> reach (S.singleton v) [v]
  where
    edges = M.fromListWith S.union $
      concat [ [(x, S.singleton y), (y, S.singleton x)]
             | (x, rhss) <- M.toList (collectDefs stmts)
             , RAtom (AVar y) <- rhss ]
    reach seen [] = seen
    reach seen (x : xs) =
      let next = S.toList (M.findWithDefault S.empty x edges `S.difference` seen)
       in reach (foldr S.insert seen next) (next ++ xs)
