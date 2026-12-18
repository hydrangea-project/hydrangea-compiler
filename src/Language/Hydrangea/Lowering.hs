{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module: Language.Hydrangea.Lowering
--
-- Translation from the high-level surface AST to the imperative CFG IR.
--
-- Key responsibilities:
--
-- * Inline small user-defined functions to expose array structure for
--   later passes.
-- * Introduce fresh temporaries (e.g. @t0@, @t1@, ...) and rename
--   formals when inlining to prevent name collisions.
-- * Lower array operations (map, generate, zipWith, reduce, scatter, …)
--   into explicit 'SLoop' and 'RHS' forms.
-- * Populate per-procedure type and access facts that downstream
--   code generation, vectorization, and parallelization use.
module Language.Hydrangea.Lowering
  ( lowerDecs
  , lowerDecsWithTypeEnv
  , lowerDecsWithTypeEnvAndRanks
  , lowerDecsWithEnvs
  ) where

import Control.Applicative ((<|>))
import Control.Monad (foldM, forM, when, zipWithM)
import Control.Monad.State
import Data.ByteString.Lazy.Char8 (ByteString)
import Data.ByteString.Lazy.Char8 qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.List (partition)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as S
import Language.Hydrangea.CFGCore
import Language.Hydrangea.CFG hiding (CVar)
import Language.Hydrangea.CFGAnalysis (definedVarsStmt, hasArrayLeaves, usedVarsStmt, usedVarsStmts)
import Language.Hydrangea.CFGTyping (inferBinOpResultType, recoverProcTypeEnv)
import Language.Hydrangea.Lexer (Range, noRange)
import Language.Hydrangea.Syntax
import Language.Hydrangea.Uniquify (freshenFunction)
import Language.Hydrangea.Util (stripStringQuotes, unsnoc)

data LowerState = LowerState
  { lsFresh :: !Int
  , lsFnEnv :: Map Var ([Pat Range], Exp Range)
  , lsValueProcs :: Set Var
  , lsTypeEnv :: Map CVar CType
    -- ^ Concrete type for every CFG variable, populated during lowering.
  , lsArrayFacts :: Map CVar ArrayFact
    -- ^ Buffer-level facts for the procedure being lowered; reset per proc.
  , lsVectorAccessFacts :: Map CVar VectorAccessFact
    -- ^ Access and layout facts for the vectorizer; reset per proc.
  , lsStencilFacts :: Map CVar StencilFact
    -- ^ Stencil footprint facts keyed by interior-loop iterator; reset per proc.
  , lsTopTypeEnv :: Map Var CType
    -- ^ Top-level declaration types from inference (@Var → CType@).
  , lsArrayRankEnv :: Map Var Int
    -- ^ Array rank (number of dimensions) for each top-level declaration.
  , lsRegroupFns :: Set Var
    -- ^ Functions declared @let regroup@: their accumulations may be grouped
    --   in any way.
  , lsBinderTypeEnv :: Map Var CType
    -- ^ Concrete type for every source-level value binder (function/lambda
    --   parameters, pattern bindings, monomorphic let bindings), recovered by
    --   inference after the monomorphization pass.  Used as an authoritative
    --   fallback so element types of polymorphic combine functions and array
    --   parameters are known and never reach codegen as @CTUnknown@.
  }

type LowerM = State LowerState

freshCVar :: ByteString -> LowerM CVar
freshCVar prefix = do
  n <- gets lsFresh
  modify' $ \s -> s { lsFresh = n + 1 }
  pure $ BS.append prefix (BS.pack (show n))

-- | Allocate a fresh loop-iterator variable and register it as @CTInt64@.
freshIterVar :: ByteString -> LowerM CVar
freshIterVar prefix = do
  v <- freshCVar prefix
  registerCType v CTInt64
  pure v

-- | Register a function declaration, noting whether it is declared regroupable.
registerFnDec :: Dec Range -> LowerM ()
registerFnDec (Dec _ name pats _ ann body) = do
  registerFn name pats body
  when (decAnnRegroup ann) $
    modify' $ \s -> s { lsRegroupFns = S.insert name (lsRegroupFns s) }

registerFn :: Var -> [Pat Range] -> Exp Range -> LowerM ()
registerFn name pats body =
  modify' $ \s -> s { lsFnEnv = M.insert name (pats, body) (lsFnEnv s) }

lookupFn :: Var -> LowerM (Maybe ([Pat Range], Exp Range))
lookupFn name = gets (M.lookup name . lsFnEnv)

-- | Look up a function in order to inline one call of it.  Its parameters and
-- local binders get names of their own for this call: otherwise a nested call
-- (@f a b (f c d e)@), or a second call made while the result of the first is
-- still in use (@pick a b -. pick c d@), would overwrite the first call's
-- variables.  What is known about the old names carries over to the new ones.
lookupFnForCall :: Var -> LowerM (Maybe ([Pat Range], Exp Range))
lookupFnForCall name = do
  mFn <- lookupFn name
  case mFn of
    Just (pats@(_ : _), body) -> do
      n <- gets lsFresh
      let (fn', renames, n') = freshenFunction n pats body
          carry m = foldr (\(old, new) -> maybe id (M.insert new) (M.lookup old m)) m renames
      modify' $ \s -> s
        { lsFresh = n'
        , lsTypeEnv = carry (lsTypeEnv s)
        , lsBinderTypeEnv = carry (lsBinderTypeEnv s)
        , lsArrayRankEnv = carry (lsArrayRankEnv s)
        }
      pure (Just fn')
    _ -> pure mFn

initState :: LowerState
initState = LowerState
  { lsFresh = 0
  , lsFnEnv = M.empty
  , lsValueProcs = S.empty
  , lsTypeEnv = M.empty
  , lsArrayFacts = M.empty
  , lsVectorAccessFacts = M.empty
  , lsStencilFacts = M.empty
  , lsTopTypeEnv = M.empty
  , lsArrayRankEnv = M.empty
  , lsRegroupFns = S.empty
  , lsBinderTypeEnv = M.empty
  }

initStateWithTypeEnv :: Map Var CType -> LowerState
initStateWithTypeEnv topEnv = initState { lsTopTypeEnv = topEnv }

initStateWithTypeEnvAndRanks :: Map Var CType -> Map Var Int -> LowerState
initStateWithTypeEnvAndRanks topEnv rankEnv =
  initState { lsTopTypeEnv = topEnv, lsArrayRankEnv = rankEnv }

initStateWithEnvs :: Map Var CType -> Map Var Int -> Map Var CType -> LowerState
initStateWithEnvs topEnv rankEnv binderEnv =
  initState { lsTopTypeEnv = topEnv
            , lsArrayRankEnv = rankEnv
            , lsBinderTypeEnv = binderEnv
            }

preRegisterTopLevelFns :: [Dec Range] -> LowerM ()
preRegisterTopLevelFns = mapM_ preRegister
  where
    preRegister dec@(Dec _ _ pats _ _ _)
      | not (null pats) = registerFnDec dec
      | otherwise       = pure ()

-- | Normalize @let f = (let g x… = body in g)@ — the desugaring of
-- @let f = fn x… => body@ — into @let f x… = body@.  Without this a
-- function-valued dec lowers as a zero-arg value proc whose body returns
-- the (nonexistent) lambda symbol, while call sites pass arguments.
etaNormalizeDec :: Dec Range -> Dec Range
etaNormalizeDec (Dec a name [] mw poly (ELetIn _ (Dec _ g gPats _ _ gBody) (EVar _ g')))
  | g == g', not (null gPats) = Dec a name gPats mw poly gBody
etaNormalizeDec d = d

lowerProgramWithState :: LowerState -> [Dec Range] -> Program
lowerProgramWithState initialState decs0 =
  evalState go initialState
  where
    decs = map etaNormalizeDec decs0
    go = do
      preRegisterTopLevelFns decs
      Program <$> mapM lowerDec decs

-- | Lower a list of top-level declarations into a 'Program'.
--
-- Multi-argument function declarations are pre-registered so they can be
-- inlined at call sites; each remaining declaration becomes a 'Proc'.
lowerDecs :: [Dec Range] -> Program
lowerDecs = lowerProgramWithState initState

-- | Lower declarations with a top-level type environment from inference,
-- enabling more accurate 'CType' annotations for generated variables.
lowerDecsWithTypeEnv :: Map Var CType -> [Dec Range] -> Program
lowerDecsWithTypeEnv topEnv =
  lowerProgramWithState (initStateWithTypeEnv topEnv)

-- | Lower declarations with both inferred top-level types and array ranks.
--
-- The extra rank information enables rank-aware lowering decisions, such as
-- emitting a scalar accumulator instead of a 0-D output array for a 1-D reduction.
lowerDecsWithTypeEnvAndRanks :: Map Var CType -> Map Var Int -> [Dec Range] -> Program
lowerDecsWithTypeEnvAndRanks topEnv rankEnv =
  lowerProgramWithState (initStateWithTypeEnvAndRanks topEnv rankEnv)

-- | Lower declarations with inferred top-level types, array ranks, and a
-- per-binder concrete-type environment produced by the monomorphization pass.
--
-- The binder-type environment supplies concrete types for source-level value
-- binders, which guarantees that polymorphic-but-instantiated code (e.g. a
-- generic combine function specialized to a float array) never leaves an
-- array element type undetermined at code generation time.
lowerDecsWithEnvs :: Map Var CType -> Map Var Int -> Map Var CType -> [Dec Range] -> Program
lowerDecsWithEnvs topEnv rankEnv binderEnv =
  lowerProgramWithState (initStateWithEnvs topEnv rankEnv binderEnv)

lowerDec :: Dec Range -> LowerM Proc
lowerDec (Dec _ name pats _ _ body) = do
  let params = concatMap patVarNames pats
  when (null pats) $
    modify' $ \s -> s { lsValueProcs = S.insert name (lsValueProcs s) }
  -- Seed each parameter's concrete type from the per-binder environment so the
  -- procedure body (in particular when emitting all top-level procs) can lower
  -- with known element types even before any call-site inlining.
  binderEnv <- gets lsBinderTypeEnv
  mapM_ (\p -> maybe (pure ()) (registerCType p) (M.lookup p binderEnv)) params
  savedFacts <- gets lsArrayFacts
  savedVectorFacts <- gets lsVectorAccessFacts
  savedStencilFacts <- gets lsStencilFacts
  modify' $ \s -> s { lsArrayFacts = M.empty
                    , lsVectorAccessFacts = M.empty
                    , lsStencilFacts = M.empty
                    }
  (stmts, result) <- lowerExp body
  typeEnv0 <- gets lsTypeEnv
  body' <- flattenTupleIndices typeEnv0 (sinkScatterOwns (stmts ++ [SReturn result]))
  typeEnv <- gets lsTypeEnv
  arrayFacts <- gets lsArrayFacts
  vectorAccessFacts <- gets lsVectorAccessFacts
  stencilFacts <- gets lsStencilFacts
  modify' $ \s -> s { lsArrayFacts = savedFacts
                    , lsVectorAccessFacts = savedVectorFacts
                    , lsStencilFacts = savedStencilFacts
                    }
  pure Proc
    { procName    = name
    , procParams  = params
    , procBody    = body'
    , procTypeEnv = typeEnv
    , procArrayFacts = arrayFacts
    , procVectorAccessFacts = vectorAccessFacts
    , procStencilFacts = stencilFacts
    }

patVarNames :: Pat a -> [CVar]
patVarNames (PVar _ v) = [v]
patVarNames (PBound _ v _) = [v]
patVarNames (PVec _ ps) = concatMap patVarNames ps
patVarNames (PPair _ p1 p2) = patVarNames p1 ++ patVarNames p2

shapeRankExp :: Exp a -> Maybe Int
shapeRankExp expr = case expr of
  EVec _ es -> Just (length es)
  _ -> Nothing

shapeLength1DExp :: Exp a -> Maybe (Exp a)
shapeLength1DExp expr = case expr of
  EVec _ [lenExp] -> Just lenExp
  _ -> Nothing

-- | Determine the rank of a shape expression.  For 'EVec' the rank is the
-- number of elements; for @'EShapeOf' (EVar v)@ the rank is looked up from
-- the array-rank environment populated by type inference.
shapeRankM :: Exp a -> LowerM (Maybe Int)
shapeRankM expr = case expr of
  EVec _ es         -> pure (Just (length es))
  EShapeOf _ (EVar _ v) -> gets (M.lookup v . lsArrayRankEnv)
  _                 -> pure Nothing

-- | Record the rank of a local array binding in 'lsArrayRankEnv', which type
-- inference fills only for top-level bindings.  Names are unique by now, so the
-- entry cannot capture another binding.
noteLocalArrayRank :: Var -> Exp a -> LowerM ()
noteLocalArrayRank v rhs = do
  mRank <- arrayRankM rhs
  mapM_ (\r -> modify $ \st -> st { lsArrayRankEnv = M.insert v r (lsArrayRankEnv st) }) mRank

-- | Rank of an array-valued expression, where it is evident from the syntax or
-- recorded by type inference.
arrayRankM :: Exp a -> LowerM (Maybe Int)
arrayRankM expr = case expr of
  EVar _ v          -> gets (M.lookup v . lsArrayRankEnv)
  EReify _ e        -> arrayRankM e
  EOpenDyn _ _      -> pure (Just 1)
  EFilter {}        -> pure (Just 1)
  EGenerate _ shp _ -> shapeRankM shp
  _                 -> pure Nothing

-- | Peel the let spine off an expression, returning its bindings by name and
-- the expression underneath.
collectLetEnv :: Exp a -> (Map Var (Dec a), Exp a)
collectLetEnv = go M.empty
  where
    go env (ELetIn _ dec body) = go (M.insert (decName dec) dec env) body
    go env (EBoundLetIn a v _ rhs body) =
      go (M.insert v (Dec a v [] Nothing noDecAnn rhs) env) body
    go env core = (env, core)

-- | Resolve a variable bound in the let environment: a value binding is
-- expanded in place, a function binding becomes its local definition.
resolveValueExp :: Map Var (Dec a) -> Exp a -> Exp a
resolveValueExp env exp0 = case exp0 of
  EVar a v
    | Just dec@(Dec _ _ pats _ _ rhs) <- M.lookup v env ->
        if null pats
          then expandZeroArgLet env rhs
          else ELetIn a dec (EVar a v)
  _ -> exp0

-- | Substitute every zero-argument binding of the environment into an
-- expression.
expandZeroArgLet :: Map Var (Dec a) -> Exp a -> Exp a
expandZeroArgLet env = go
  where
    go expr = case expr of
      EVar _ v
        | Just (Dec _ _ pats _ _ rhs) <- M.lookup v env
        , null pats ->
            go rhs
      _ -> mapSubExps go expr

------------------------------------------------------------------------
-- Guarded scatter fusion
------------------------------------------------------------------------

-- | State for fusing the producers of a guarded scatter into its loop: setup
-- statements emitted before the loop, statements run per element, and caches
-- so each source array is materialized, and each producer element computed,
-- only once.
data GuardedScatterFusionState = GuardedScatterFusionState
  { gsfsSetupStmts :: [Stmt]
  , gsfsBodyStmts  :: [Stmt]
  , gsfsArrayCache :: Map (Exp ()) (Atom, Atom)
  , gsfsElemCache  :: Map (CVar, Exp ()) CVar
    -- ^ Keyed by the index variable as well: one producer read at two
    -- different indices (@p[srcs[i]]@ and @p[dsts[i]]@) is two values.
  }

type GuardedScatterFusionM = StateT GuardedScatterFusionState LowerM

initGuardedScatterFusionState :: GuardedScatterFusionState
initGuardedScatterFusionState = GuardedScatterFusionState [] [] M.empty M.empty

appendFusionSetup :: [Stmt] -> GuardedScatterFusionM ()
appendFusionSetup stmts =
  modify' $ \s -> s { gsfsSetupStmts = gsfsSetupStmts s ++ stmts }

appendFusionBody :: [Stmt] -> GuardedScatterFusionM ()
appendFusionBody stmts =
  modify' $ \s -> s { gsfsBodyStmts = gsfsBodyStmts s ++ stmts }

-- | Expand an expression's zero-argument bindings and register its local
-- functions, returning the extended environment and the expression proper.
resolveProducerExp
  :: Map Var (Dec Range)
  -> Exp Range
  -> GuardedScatterFusionM (Map Var (Dec Range), Exp Range)
resolveProducerExp env0 expr0 = go env0 expr0
  where
    go env expr =
      case expandZeroArgLet env expr of
        ELetIn _ dec@(Dec _ name pats _ _ body) rest -> do
          when (not (null pats)) $ lift $ registerFn name pats body
          go (M.insert name dec env) rest
        expr' ->
          pure (env, expr')

-- | Give @dst@ the element type of array @arr@, when known.
registerArrayElemType :: CVar -> Atom -> GuardedScatterFusionM ()
registerArrayElemType dst arr = do
  arrTy <- lift $ ctypeOfAtom arr
  case arrTy of
    CTArray elemTy -> lift $ registerCType dst elemTy
    _              -> pure ()

-- | Emit the per-element statements computing a scalar index-function body,
-- with @idxParam@ bound to the loop's @idxVar@.  'Nothing' when the body
-- has a form this fusion does not handle, or reads the scatter @target@.
emitScalarExprAt
  :: CVar
  -> Map Var (Dec Range)
  -> CVar
  -> CVar
  -> Exp Range
  -> GuardedScatterFusionM (Maybe CVar)
emitScalarExprAt target env0 idxParam idxVar expr0 = do
  (env, expr) <- resolveProducerExp env0 expr0
  case expr of
    EVar _ v
      | v == idxParam ->
          pure (Just idxVar)
    EInt _ n -> do
      result <- lift $ freshCVar "fuse_scalar"
      lift $ registerCType result CTInt64
      appendFusionBody [SAssign result (RAtom (AInt n))]
      pure (Just result)
    EBool _ b -> do
      result <- lift $ freshCVar "fuse_scalar"
      lift $ registerCType result CTBool
      appendFusionBody [SAssign result (RAtom (ABool b))]
      pure (Just result)
    EVec _ [elemExp] ->
      emitScalarExprAt target env idxParam idxVar elemExp
    EVec _ elemExps -> do
      mElems <- mapM (emitScalarExprAt target env idxParam idxVar) elemExps
      case sequence mElems of
        Just elemVars -> do
          result <- lift $ freshCVar "fuse_scalar"
          lift $ registerCType result CTTuple
          appendFusionBody [SAssign result (RTuple (map (AVar) elemVars))]
          pure (Just result)
        Nothing ->
          pure Nothing
    EBinOp _ lhs op rhs -> do
      mL <- emitScalarExprAt target env idxParam idxVar lhs
      mR <- emitScalarExprAt target env idxParam idxVar rhs
      case (mL, mR) of
        (Just lVar, Just rVar) -> do
          result <- lift $ freshCVar "fuse_scalar"
          let bop = lowerBinOp op
          -- A consumer such as the gather case reads this type to choose
          -- between a scalar and a tuple index.
          lift $ mapM_ (registerCType result) (inferBinOpResultType bop)
          appendFusionBody [SAssign result (RBinOp bop (AVar lVar) (AVar rVar))]
          pure (Just result)
        _ ->
          pure Nothing
    EIndex _ idxExp arrExp -> do
      mIdx <- emitScalarExprAt target env idxParam idxVar idxExp
      case mIdx of
        Just indexVar -> emitProducerElem1D target env indexVar arrExp
        Nothing       -> pure Nothing
    EApp _ (EOp _ op) argExp -> do
      mArg <- emitScalarExprAt target env idxParam idxVar argExp
      case mArg of
        Just argVar -> do
          result <- lift $ freshCVar "fuse_scalar"
          let uop = case op of
                Plus _    -> Nothing
                Minus _   -> Just CNeg
                PlusF _   -> Nothing
                MinusF _  -> Just CNeg
                _         -> Nothing
          case uop of
            Just op' -> do
              appendFusionBody [SAssign result (RUnOp op' (AVar argVar))]
              pure (Just result)
            Nothing ->
              pure Nothing
        Nothing ->
          pure Nothing
    EApp _ fnExp argExp -> do
      mArg <- emitScalarExprAt target env idxParam idxVar argExp
      case (fnExp, mArg) of
        (EVar _ name, Just argVar) -> do
          mFn <- lift $ lookupFn name
          case mFn of
            Just ([_], _) -> do
              result <- lift $ freshCVar "fuse_scalar"
              stmts <- lift $ inlineScalarFn (EVar noRange name) argVar result
              appendFusionBody stmts
              pure (Just result)
            _ ->
              pure Nothing
        (EApp _ (EOp _ op) lhsExp, Just rhsVar) -> do
          mLhs <- emitScalarExprAt target env idxParam idxVar lhsExp
          case mLhs of
            Just lhsVar -> do
              result <- lift $ freshCVar "fuse_scalar"
              let bop = lowerBinOp op
              appendFusionBody [SAssign result (RBinOp bop (AVar lhsVar) (AVar rhsVar))]
              pure (Just result)
            Nothing ->
              pure Nothing
        (EApp _ (EVar _ name) lhsExp, Just rhsVar) -> do
          mLhs <- emitScalarExprAt target env idxParam idxVar lhsExp
          case mLhs of
            Just lhsVar -> do
              mFn <- lift $ lookupFn name
              case mFn of
                Just (_ : _ : _, _) -> do
                  result <- lift $ freshCVar "fuse_scalar"
                  stmts <- lift $ inlineBinaryFn (EVar noRange name) lhsVar rhsVar result
                  appendFusionBody stmts
                  pure (Just result)
                _ ->
                  pure Nothing
            Nothing ->
              pure Nothing
        _ ->
          pure Nothing
    _ -> do
      if expMentionsVar idxParam expr
        then pure Nothing
        else do
          (stmts, atom) <- lift $ lowerExpDefault expr
          case atom of
            AVar v -> do
              appendFusionBody stmts
              pure (Just v)
            AInt n -> do
              result <- lift $ freshCVar "fuse_scalar"
              lift $ registerCType result CTInt64
              appendFusionBody (stmts ++ [SAssign result (RAtom (AInt n))])
              pure (Just result)
            ABool b -> do
              result <- lift $ freshCVar "fuse_scalar"
              lift $ registerCType result CTBool
              appendFusionBody (stmts ++ [SAssign result (RAtom (ABool b))])
              pure (Just result)
            _ ->
              pure Nothing

-- | 'emitScalarExprAt' for the index function of a 1-D @generate@.
emitGeneratedScalarFn1D
  :: CVar
  -> Map Var (Dec Range)
  -> CVar
  -> Exp Range
  -> GuardedScatterFusionM (Maybe CVar)
emitGeneratedScalarFn1D target env0 loopVar fnExp0 = do
  (env, fnExp) <- resolveProducerExp env0 fnExp0
  case fnExp of
    ELetIn _ (Dec _ name pats _ _ body) rest -> do
      when (not (null pats)) $ lift $ registerFn name pats body
      emitGeneratedScalarFn1D target env loopVar rest
    EVar _ name -> do
      mFn <- lift $ lookupFn name
      case mFn of
        Just ([PVar _ idxParam], body) ->
          emitScalarExprAt target env idxParam loopVar body
        Just ([PBound _ idxParam _], body) ->
          emitScalarExprAt target env idxParam loopVar body
        Just ([PVec _ [PVar _ idxParam]], body) ->
          emitScalarExprAt target env idxParam loopVar body
        Just ([PVec _ [PBound _ idxParam _]], body) ->
          emitScalarExprAt target env idxParam loopVar body
        _ ->
          pure Nothing
    _ ->
      pure Nothing

-- | Materialize an array the fused loop reads at computed indices, once, in
-- the setup.  Returns the array and its shape.
ensureProducerArraySource
  :: CVar
  -> Map Var (Dec Range)
  -> Exp Range
  -> GuardedScatterFusionM (Maybe (Atom, Atom))
ensureProducerArraySource target env0 expr0 = do
  (env, expr) <- resolveProducerExp env0 expr0
  let key = fmap (const ()) expr
  cache <- gets gsfsArrayCache
  case M.lookup key cache of
    Just cached ->
      pure (Just cached)
    Nothing ->
      case expr of
        EVar _ _ -> materialize env expr key
        _
          | expMentionsVar target expr -> pure Nothing
          | otherwise                  -> materialize env expr key
  where
    materialize _ expr key = do
      (setup, arr) <- lift $ lowerExpDefault expr
      shp <- lift $ freshCVar "fuse_shp"
      lift $ registerCType shp CTTuple
      lift $ noteReadOnlyAtom arr
      appendFusionSetup (setup ++ [SAssign shp (RArrayShape arr)])
      let cached = (arr, AVar shp)
      modify' $ \s -> s { gsfsArrayCache = M.insert key cached (gsfsArrayCache s) }
      pure (Just cached)

-- | The iteration shape of a 1-D producer, if it can be fused.
producerShape1D
  :: CVar
  -> Map Var (Dec Range)
  -> Exp Range
  -> GuardedScatterFusionM (Maybe Atom)
producerShape1D target env0 expr0 = do
  (env, expr) <- resolveProducerExp env0 expr0
  case expr of
    EGenerate _ shpExp _ -> do
      rank <- lift $ shapeRankM shpExp
      if rank == Just 1
        then do
          (sshp, ashp) <- lift $ lowerExpDefault shpExp
          appendFusionSetup sshp
          pure (Just ashp)
        else pure Nothing
    EMap _ _ srcExp ->
      producerShape1D target env srcExp
    EZipWith _ _ srcExp _ ->
      producerShape1D target env srcExp
    EGather _ idxExp _ ->
      producerShape1D target env idxExp
    EVar _ _
      | expMentionsVar target expr -> pure Nothing
      | otherwise -> fmap snd <$> ensureProducerArraySource target env expr
    _
      | expMentionsVar target expr -> pure Nothing
      | otherwise -> fmap snd <$> ensureProducerArraySource target env expr

-- | Emit the statements computing one element of a 1-D producer (generate,
-- map, zipwith, gather, or a materialized array) at the loop variable.
emitProducerElem1D
  :: CVar
  -> Map Var (Dec Range)
  -> CVar
  -> Exp Range
  -> GuardedScatterFusionM (Maybe CVar)
emitProducerElem1D target env0 loopVar expr0 = do
  (env, expr) <- resolveProducerExp env0 expr0
  let key = (loopVar, fmap (const ()) expr)
  elemCache <- gets gsfsElemCache
  case M.lookup key elemCache of
    Just cached ->
      pure (Just cached)
    Nothing ->
      case expr of
        EGenerate _ shpExp fnExp -> do
          rank <- lift $ shapeRankM shpExp
          if rank == Just 1
            then do
              mResult <- emitGeneratedScalarFn1D target env loopVar fnExp
              case mResult of
                Just result -> do
                  modify' $ \s -> s { gsfsElemCache = M.insert key result (gsfsElemCache s) }
                  pure (Just result)
                Nothing -> do
                  result <- lift $ freshCVar "fuse_val"
                  stmts <- lift $ inlineArrayFn1D fnExp loopVar result
                  appendFusionBody stmts
                  modify' $ \s -> s { gsfsElemCache = M.insert key result (gsfsElemCache s) }
                  pure (Just result)
            else pure Nothing
        EMap _ fnExp srcExp -> do
          mSrc <- emitProducerElem1D target env loopVar srcExp
          case mSrc of
            Nothing -> pure Nothing
            Just srcV -> do
              result <- lift $ freshCVar "fuse_val"
              stmts <- lift $ inlineScalarFn fnExp srcV result
              appendFusionBody stmts
              modify' $ \s -> s { gsfsElemCache = M.insert key result (gsfsElemCache s) }
              pure (Just result)
        EZipWith _ fnExp arr1Exp arr2Exp -> do
          mV1 <- emitProducerElem1D target env loopVar arr1Exp
          mV2 <- emitProducerElem1D target env loopVar arr2Exp
          case (mV1, mV2) of
            (Just v1, Just v2) -> do
              result <- lift $ freshCVar "fuse_val"
              stmts <- lift $ inlineBinaryFn fnExp v1 v2 result
              appendFusionBody stmts
              modify' $ \s -> s { gsfsElemCache = M.insert key result (gsfsElemCache s) }
              pure (Just result)
            _ ->
              pure Nothing
        EGather _ idxExp srcExp -> do
          mIdx <- emitProducerElem1D target env loopVar idxExp
          mSrc <- ensureProducerArraySource target env srcExp
          case (mIdx, mSrc) of
            (Just idxV, Just (srcArr, srcShp)) -> do
              idxTy <- lift $ ctypeOfAtom (AVar idxV)
              result <- lift $ freshCVar "fuse_val"
              registerArrayElemType result srcArr
              lift $ noteIndirectReadAtom srcArr
              bodyStmts <-
                if idxTy == CTInt64
                  then pure [SAssign result (RArrayLoad srcArr (AVar idxV))]
                  else do
                    flat <- lift $ freshCVar "fuse_flat"
                    pure
                      [ SAssign flat (RNdToFlat (AVar idxV) srcShp)
                      , SAssign result (RArrayLoad srcArr (AVar flat))
                      ]
              appendFusionBody bodyStmts
              modify' $ \s -> s { gsfsElemCache = M.insert key result (gsfsElemCache s) }
              pure (Just result)
            _ ->
              pure Nothing
        EVar _ _ -> do
          mSrc <- ensureProducerArraySource target env expr
          case mSrc of
            Just (srcArr, _) -> do
              result <- lift $ freshCVar "fuse_val"
              registerArrayElemType result srcArr
              lift $ noteDenseReadAtom srcArr
              appendFusionBody [SAssign result (RArrayLoad srcArr (AVar loopVar))]
              modify' $ \s -> s { gsfsElemCache = M.insert key result (gsfsElemCache s) }
              pure (Just result)
            Nothing ->
              pure Nothing
        _
          | expMentionsVar target expr -> pure Nothing
          | otherwise -> do
              mSrc <- ensureProducerArraySource target env expr
              case mSrc of
                Just (srcArr, _) -> do
                  result <- lift $ freshCVar "fuse_val"
                  registerArrayElemType result srcArr
                  lift $ noteDenseReadAtom srcArr
                  appendFusionBody [SAssign result (RArrayLoad srcArr (AVar loopVar))]
                  modify' $ \s -> s { gsfsElemCache = M.insert key result (gsfsElemCache s) }
                  pure (Just result)
                Nothing ->
                  pure Nothing

-- | Lower a guarded scatter whose index, value and guard are 1-D producers as
-- a single loop that computes each stream element in place, with no
-- intermediate arrays.  Streams that read the target read a snapshot.
-- 'Nothing' when the expression is not such a scatter.
lowerFusedGuardedScatter :: Exp Range -> LowerM (Maybe ([Stmt], Atom))
lowerFusedGuardedScatter expr = do
  let (env, core0) = collectLetEnv expr
  mapM_ registerOuterFn (M.elems env)
  let
      core = expandZeroArgLet env core0
  case core of
    EScatterGuarded _ combExp0 defaultsExp0 idxExp0 valsExp0 guardExp0 -> do
      let combExp = resolveValueExp env combExp0
          defaultsExp = expandZeroArgLet env defaultsExp0
          idxExp = expandZeroArgLet env idxExp0
          valsExp = expandZeroArgLet env valsExp0
          guardExp = expandZeroArgLet env guardExp0
      (sd, ad) <- lowerScatterTarget lowerExpDefault defaultsExp
      case ad of
        AVar target -> do
          oldVal <- freshCVar "old"
          newVal <- freshCVar "new"
          combStmtsTemplate <- inlineScatterCombine ad combExp "__fuse_val" oldVal newVal
          i <- freshIterVar "i"
          n <- freshCVar "n"
          fused <- flip runStateT initGuardedScatterFusionState $ do
            mShp <- producerShape1D target env idxExp
            case mShp of
              Nothing -> pure Nothing
              Just ashp -> do
                mIdx <- emitProducerElem1D target env i idxExp
                mVal <- emitProducerElem1D target env i valsExp
                mGuard <- emitProducerElem1D target env i guardExp
                pure $ do
                  idxV <- mIdx
                  valV <- mVal
                  guardV <- mGuard
                  pure (ashp, idxV, valV, guardV)
          case fused of
            (Nothing, _) ->
              pure Nothing
            (Just (ashp, idxV, valV, guardV), st) -> do
              let combStmts = renameVarInStmts "__fuse_val" valV combStmtsTemplate
              (kernelGroups, snapSetup) <-
                privatizeScatterStreams ad (sd ++ gsfsSetupStmts st) [gsfsBodyStmts st]
              let kernelStmts = concat kernelGroups
              pure $ Just
                ( sd
                    ++ gsfsSetupStmts st
                    ++ snapSetup
                    ++ [ SAssign n (RShapeSize ashp)
                       , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                           ( kernelStmts
                             ++ [ SIf (AVar guardV)
                                    ( [ SAssign oldVal (RArrayLoad ad (AVar idxV)) ]
                                        ++ combStmts
                                        ++ [ SArrayWrite ad (AVar idxV) (AVar newVal) ]
                                    )
                                    []
                                ]
                           )
                       ]
                , ad
                )
        _ ->
          pure Nothing
    _ ->
      pure Nothing
  where
    registerOuterFn (Dec _ name pats _ _ body)
      | not (null pats) = registerFn name pats body
      | otherwise       = pure ()

-- | Lower an expression, returning the emitted statements and the atom
-- that holds the result.
lowerExp :: Exp Range -> LowerM ([Stmt], Atom)
lowerExp expr = do
  mbSpecial <- lowerFusedGuardedScatter expr
  case mbSpecial of
    Just lowered -> pure lowered
    Nothing -> lowerExpDefault expr

lowerExpDefault :: Exp Range -> LowerM ([Stmt], Atom)
lowerExpDefault expr = case expr of
  EInt _ n -> pure ([], AInt n)
  EFloat _ f -> pure ([], AFloat f)
  EBool _ b -> pure ([], ABool b)
  EString _ s -> pure ([], AString (stripStringQuotes s))
  EUnit _ -> pure ([], AUnit)

  EVar _ v -> do
    isValueProc <- gets (S.member v . lsValueProcs)
    if isValueProc
      then do
        t <- freshCVar "t"
        mTopTy <- gets (M.lookup v . lsTopTypeEnv)
        maybe (pure ()) (registerCType t) mTopTy
        pure ([SAssign t (RCall v [])], AVar t)
      else pure ([], AVar v)

  EVec _ es -> do
    (stmtss, atoms) <- unzip <$> mapM lowerExp es
    t <- freshCVar "t"
    registerCType t CTTuple
    propagateTupleDenseLinearIndex t atoms
    pure (concat stmtss ++ [SAssign t (RTuple atoms)], AVar t)

  ENeg _ e -> do
    (s, a) <- lowerExp e
    t <- freshCVar "t"
    pure (s ++ [SAssign t (RUnOp CNeg a)], AVar t)

  EBinOp _ e1 op e2 -> do
    (s1, a1) <- lowerExp e1
    (s2, a2) <- lowerExp e2
    t <- freshCVar "t"
    let bop = lowerBinOp op
    mapM_ (registerCType t) (binopResultCType bop)
    propagateDenseLinearIndexBinOp t bop a1 a2
    pure (s1 ++ s2 ++ [SAssign t (RBinOp bop a1 a2)], AVar t)

  EUnOp _ (Not _) e -> do
    (s, a) <- lowerExp e
    t <- freshCVar "t"
    registerCType t CTBool
    pure (s ++ [SAssign t (RUnOp CNot a)], AVar t)

  EUnOp _ (Fst _) e -> do
    (s, a) <- lowerExp e
    t <- freshCVar "t"
    mPairTys <- pairElemTypes a
    case mPairTys of
      Just (ct1, _ct2) -> do
        maybe (pure ()) (registerCType t) (elemTypeToCTypeMaybe ct1)
        pure (s ++ [SAssign t (RPairFst ct1 a)], AVar t)
      Nothing -> pure (s ++ [SAssign t (RProj 0 a)], AVar t)

  EUnOp _ (Snd _) e -> do
    (s, a) <- lowerExp e
    t <- freshCVar "t"
    mPairTys <- pairElemTypes a
    case mPairTys of
      Just (_ct1, ct2) -> do
        maybe (pure ()) (registerCType t) (elemTypeToCTypeMaybe ct2)
        pure (s ++ [SAssign t (RPairSnd ct2 a)], AVar t)
      Nothing -> pure (s ++ [SAssign t (RProj 1 a)], AVar t)

  EUnOp _ (Sqrt  _) e -> lowerMathUnOp CSqrt  e
  EUnOp _ (ExpF  _) e -> lowerMathUnOp CExpF  e
  EUnOp _ (Log   _) e -> lowerMathUnOp CLog   e
  EUnOp _ (Sin   _) e -> lowerMathUnOp CSin   e
  EUnOp _ (Cos   _) e -> lowerMathUnOp CCos   e
  EUnOp _ (AbsF  _) e -> lowerMathUnOp CAbsF  e
  EUnOp _ (FloorF _) e -> lowerMathUnOp CFloorF e
  EUnOp _ (CeilF  _) e -> lowerMathUnOp CCeilF  e
  EUnOp _ (Erf   _) e -> lowerMathUnOp CErf   e
  EUnOp _ (Tan   _) e -> lowerMathUnOp CTan   e
  EUnOp _ (Asin  _) e -> lowerMathUnOp CAsin  e
  EUnOp _ (Acos  _) e -> lowerMathUnOp CAcos  e
  EUnOp _ (Atan  _) e -> lowerMathUnOp CAtan  e
  EUnOp _ (Tanh  _) e -> lowerMathUnOp CTanh  e
  EUnOp _ (FloatOf _) e -> lowerMathUnOp CFloatOf e
  EUnOp _ (IntOf _) e -> do
    (s, a) <- lowerExp e
    t <- freshCVar "t"
    registerCType t CTInt64
    pure (s ++ [SAssign t (RUnOp CIntOf a)], AVar t)

  EOp _ op -> do
    t <- freshCVar "op"
    let name = case op of
          Plus _ -> "__prim_add"
          Minus _ -> "__prim_sub"
          Times _ -> "__prim_mul"
          Divide _ -> "__prim_div"
          Mod _    -> "__prim_mod"
          Eq _ -> "__prim_eq"
          Neq _ -> "__prim_neq"
          Lt _ -> "__prim_lt"
          Le _ -> "__prim_le"
          Gt _ -> "__prim_gt"
          Ge _ -> "__prim_ge"
          And _ -> "__prim_and"
          Or _ -> "__prim_or"
          PlusF _ -> "__prim_addf"
          MinusF _ -> "__prim_subf"
          TimesF _ -> "__prim_mulf"
          DivideF _ -> "__prim_divf"
          EqF _ -> "__prim_eqf"
          NeqF _ -> "__prim_neqf"
          LtF _ -> "__prim_ltf"
          LeF _ -> "__prim_lef"
          GtF _ -> "__prim_gtf"
          GeF _ -> "__prim_gef"
          Atan2 _ -> "__prim_atan2"
          PowF _ -> "__prim_powf"
          MinF _ -> "__prim_minf"
          MaxF _ -> "__prim_maxf"
    pure ([SAssign t (RAtom (AVar name))], AVar t)

  EProj _ i e -> do
    (s, a) <- lowerExp e
    t <- freshCVar "t"
    aTy <- ctypeOfAtom a
    when (i == 0) $ propagateDenseLinearIndex t a
    -- Check if the atom is *positively confirmed* to be a scalar int.
    -- We must not skip the projection for variables whose type is unknown
    -- (defaulting to CTInt64) since they may actually be tuples (e.g.
    -- fused generate index parameters).
    isConfirmedScalar <- isAtomConfirmedScalar s a
    let singletonProjAtom =
          case reverse s of
            (SAssign v (RTuple [inner]) : _) | a == AVar v -> Just inner
            _ -> Nothing
    let rhs
          | i == 0, Just inner <- singletonProjAtom = RAtom inner
          | i == 0 && isConfirmedScalar = RAtom a
          | otherwise = RProj i a
    pure (s ++ [SAssign t rhs], AVar t)

  ERecord _ fields -> do
    loweredFields <- mapM (\(field, expr') -> do
      (stmts, atom) <- lowerExp expr'
      cty <- ctypeOfAtom atom
      pure (stmts, (field, atom), (field, cty))) fields
    t <- freshCVar "record"
    let stmts = concatMap (\(ss, _, _) -> ss) loweredFields
        fieldAtoms = normalizeRecordFields (map (\(_, fieldAtom, _) -> fieldAtom) loweredFields)
        fieldTypes = map (\(_, _, fieldTy) -> fieldTy) loweredFields
        recordTy = CTRecord (normalizeRecordFields fieldTypes)
    registerCType t recordTy
    pure (stmts ++ [SAssign t (RRecord fieldAtoms)], AVar t)

  ERecordProj _ e field -> do
    (s, a) <- lowerExp e
    t <- freshCVar "record_field"
    mFieldTy <- recordFieldType a field
    maybe (pure ()) (registerCType t) mFieldTy
    pure (s ++ [SAssign t (RRecordProj field a)], AVar t)

  EPair _ e1 e2 -> do
    (s1, a1) <- lowerExp e1
    (s2, a2) <- lowerExp e2
    met1 <- elemTypeOfAtom a1
    met2 <- elemTypeOfAtom a2
    t <- freshCVar "pair"
    -- Use CEInt as a placeholder only when the real type is unknown; CFGTyping
    -- will recover the correct type via its fixpoint.  A pair type whose
    -- components default to CTInt64 is not registered: it would enter
    -- procTypeEnv and keep CFGTyping from converging to the correct type.
    let et1 = fromMaybe CEInt met1
        et2 = fromMaybe CEInt met2
    case (met1, met2) of
      (Just _, Just _) -> registerCType t (CTPair (elemTypeToCType et1) (elemTypeToCType et2))
      _                -> pure ()  -- leave unregistered; CFGTyping recovers
    pure (s1 ++ s2 ++ [SAssign t (RPairMake et1 et2 a1 a2)], AVar t)

  EIfThen _ cond thn -> do
    (sc, ac) <- lowerExp cond
    (st, at') <- lowerExp thn
    r <- freshCVar "r"
    thnTy <- ctypeOfAtom at'
    when (thnTy /= CTUnknown) $ registerCType r thnTy
    pure (sc ++ [SIf ac (st ++ [SAssign r (RAtom at')]) [SAssign r (RAtom AUnit)]], AVar r)

  EIfThenElse _ cond thn els -> do
    (sc, ac) <- lowerExp cond
    (st, at') <- lowerExp thn
    (se, ae) <- lowerExp els
    r <- freshCVar "r"
    -- Propagate the result type from either branch so downstream code does not
    -- see CTUnknown when this if-else is used as a record field or array body.
    thnTy <- ctypeOfAtom at'
    elsTy <- ctypeOfAtom ae
    let rTy = case (thnTy, elsTy) of
                (CTUnknown, t) -> t
                (t, _)        -> t
    when (rTy /= CTUnknown) $ registerCType r rTy
    pure (sc ++ [SIf ac (st ++ [SAssign r (RAtom at')]) (se ++ [SAssign r (RAtom ae)])], AVar r)

  ELetIn _ dec@(Dec _ name pats _ _ body) rest
    | not (null pats) -> do
        registerFnDec dec
        lowerExp rest
    | otherwise -> do
        noteLocalArrayRank name body
        (sb, ab) <- lowerExp body
        isFn <- aliasFnBinding name ab
        if isFn
          then do
            -- @name@ is bound to a function value; alias it (no value
            -- assignment) so later applications can inline it.
            (sr, ar) <- lowerExp rest
            pure (sb ++ sr, ar)
          else do
            boundTy <- ctypeOfAtom ab
            when (boundTy /= CTUnknown) $ registerCType name boundTy
            let bindStmt = SAssign name (RAtom ab)
            propagatePairInfo name ab
            (sr, ar) <- lowerExp rest
            pure (sb ++ [bindStmt] ++ sr, ar)

  EBoundLetIn _ x _ rhs body -> do
    noteLocalArrayRank x rhs
    (sr, ar) <- lowerExp rhs
    rhsTy <- ctypeOfAtom ar
    when (rhsTy /= CTUnknown) $ registerCType x rhsTy
    let bindStmt = SAssign x (RAtom ar)
    propagatePairInfo x ar
    (sb, ab) <- lowerExp body
    pure (sr ++ [bindStmt] ++ sb, ab)

  EReify _ e -> lowerExp e

  -- A @Dyn a@ is represented as the array itself.
  EOpenDyn _ e -> lowerExp e

  EApp _ fn arg -> handleApp fn arg

  -- === Array operations ===

  EGenerate _ shape fnExp -> do
    (ss, as') <- lowerExp shape
    arr  <- freshCVar "arr"
    idx  <- freshCVar "idx"
    _val <- freshCVar "val"
    -- The rank inference recorded also covers shapes like @shape_of xs@.
    genRank <- shapeRankM shape
    (setupStmts, loopStmt) <- case genRank of
      -- 1D: flat loop, pass flat index directly to the body function.
      Just 1 -> do
        i <- freshIterVar "i"
        n <- freshCVar "n"
        bodyStmts <- inlineArrayFn1D fnExp i _val
        valTy <- ctypeOfAtom (AVar _val)
        registerArrayOf arr valTy
        markArrayFreshWriteOnce arr
        markContiguousWriteArray arr
        pure ( [ SAssign arr (RArrayAlloc as')
               , SAssign n   (RShapeSize as')
               ]
             , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopMap [])
                 (bodyStmts ++ [SArrayWrite (AVar arr) (AVar i) (AVar _val)])
             )
      -- 2D: nested (i, j) loops; avoids the flat→ND→flat roundtrip.
      Just 2 -> do
        i    <- freshIterVar "i"
        j    <- freshIterVar "j"
        dim0 <- freshCVar "dim0"
        dim1 <- freshCVar "dim1"
        mul  <- freshCVar "mul"
        flat <- freshCVar "flat"
        registerCType dim0 CTInt64
        registerCType dim1 CTInt64
        registerCType mul  CTInt64
        registerCType flat CTInt64
        registerCType idx  CTTuple
        bodyStmts <- inlineArrayFn fnExp idx _val
        valTy <- ctypeOfAtom (AVar _val)
        registerArrayOf arr valTy
        markArrayFreshWriteOnce arr
        markContiguousWriteArray arr
        pure ( [ SAssign arr  (RArrayAlloc as')
               , SAssign dim0 (RProj 0 as')
               , SAssign dim1 (RProj 1 as')
               ]
             , SLoop (LoopSpec [i, j]
                               [atomToIndexExpr (AVar dim0), atomToIndexExpr (AVar dim1)]
                               Serial Nothing LoopMap [])
                 ( SAssign idx (RTuple [AVar i, AVar j])
                   : bodyStmts
                   ++ [ SAssign mul  (RBinOp CMul (AVar i) (AVar dim1))
                      , SAssign flat (RBinOp CAdd (AVar mul) (AVar j))
                      , SArrayWrite (AVar arr) (AVar flat) (AVar _val)
                      ]
                 )
             )
      -- N-D (n>2 or unknown rank): flat loop with flat→ND decomposition.
      _ -> do
        i <- freshIterVar "i"
        n <- freshCVar "n"
        registerCType idx CTTuple
        noteDenseLinearIndex idx i
        bodyStmts <- inlineArrayFn fnExp idx _val
        valTy <- ctypeOfAtom (AVar _val)
        registerArrayOf arr valTy
        markArrayFreshWriteOnce arr
        markContiguousWriteArray arr
        pure ( [ SAssign arr (RArrayAlloc as')
               , SAssign n   (RShapeSize as')
               ]
             , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopMap [])
                 ( SAssign idx (RFlatToNd (AVar i) as')
                   : bodyStmts
                   ++ [SArrayWrite (AVar arr) (AVar i) (AVar _val)]
                 )
             )
    pure (ss ++ setupStmts ++ [loopStmt], AVar arr)

  EFill _ shape valExp -> do
    (sv, av) <- lowerExp valExp
    arr <- freshCVar "arr"
    i <- freshIterVar "i"
    valTy <- ctypeOfAtom av
    registerArrayOf arr valTy
    markArrayFreshWriteOnce arr
    markContiguousWriteArray arr
    case shapeLength1DExp shape of
      Just lenExp -> do
        (sl, alen) <- lowerExp lenExp
        shp <- freshCVar "fill_shp"
        registerCType shp CTTuple
        pure ( sl ++ sv
             ++ [ SAssign shp (RTuple [alen])
                , SAssign arr (RArrayAlloc (AVar shp))
                , SLoop (LoopSpec [i] [atomToIndexExpr alen] Serial Nothing LoopMap [])
                    [SArrayWrite (AVar arr) (AVar i) av]
                 ]
              , AVar arr
              )
      Nothing -> do
        (ss, as') <- lowerExp shape
        n <- freshCVar "n"
        pure ( ss ++ sv
             ++ [ SAssign arr (RArrayAlloc as')
                , SAssign n (RShapeSize as')
                , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopMap [])
                    [SArrayWrite (AVar arr) (AVar i) av]
                 ]
              , AVar arr
              )

  EMap _ fnExp arrExp -> do
    (sa, aa) <- lowerExp arrExp
    shp <- freshCVar "shp"
    arr <- freshCVar "arr"
    n <- freshCVar "n"
    i <- freshIterVar "i"
    elem' <- freshCVar "elem"
    val <- freshCVar "val"
    -- Register the element type of elem' from the source array so that
    -- inlineScalarFn can correctly handle index-pattern functions applied
    -- to scalar-element arrays (e.g. map over sort_indices output).
    arrTy <- ctypeOfAtom aa
    case arrTy of
      CTArray et -> registerCType elem' et
      _          -> pure ()
    bodyStmts <- inlineScalarFn fnExp elem' val
    valTy <- ctypeOfAtom (AVar val)
    registerArrayOf arr valTy
    noteReadOnlyAtom aa
    markArrayFreshWriteOnce arr
    noteDenseReadAtom aa
    markContiguousWriteArray arr
    pure ( sa
         ++ [ SAssign shp (RArrayShape aa)
            , SAssign arr (RArrayAlloc (AVar shp))
            , SAssign n (RShapeSize (AVar shp))
            , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopMap [])
                ( [SAssign elem' (RArrayLoad aa (AVar i))]
                   ++ bodyStmts
                   ++ [SArrayWrite (AVar arr) (AVar i) (AVar val)]
                )
            ]
         , AVar arr
         )

  EZipWith _ fnExp arr1Exp arr2Exp -> do
    (s1, a1) <- lowerExp arr1Exp
    (s2, a2) <- lowerExp arr2Exp
    shp <- freshCVar "shp"
    arr <- freshCVar "arr"
    n <- freshCVar "n"
    i <- freshIterVar "i"
    e1 <- freshCVar "e"
    e2 <- freshCVar "e"
    val <- freshCVar "val"
    bodyStmts <- inlineBinaryFn fnExp e1 e2 val
    valTy <- ctypeOfAtom (AVar val)
    registerArrayOf arr valTy
    noteReadOnlyAtom a1
    noteReadOnlyAtom a2
    markArrayFreshWriteOnce arr
    noteDenseReadAtom a1
    noteDenseReadAtom a2
    markContiguousWriteArray arr
    pure ( s1 ++ s2
         ++ [ SAssign shp (RArrayShape a1)
            , SAssign arr (RArrayAlloc (AVar shp))
            , SAssign n (RShapeSize (AVar shp))
            , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopMap [])
                ( [ SAssign e1 (RArrayLoad a1 (AVar i))
                  , SAssign e2 (RArrayLoad a2 (AVar i))
                  ]
                  ++ bodyStmts
                  ++ [SArrayWrite (AVar arr) (AVar i) (AVar val)]
                )
            ]
         , AVar arr
         )

  EAppend {} -> do
    -- A materialised append: one write loop per part into one buffer, each
    -- at its offset.  A generate part is inlined into its loop; any other
    -- part is lowered to an array first.
    parts <- forM (appendParts expr) $ \e -> do
      i  <- freshIterVar "i"
      el <- freshCVar "e"
      (setup, n, perIter) <- lowerAppendPart e i el
      pure (setup, n, i, el, perIter)
    outN   <- freshCVar "out_n"
    outShp <- freshCVar "out_shp"
    outArr <- freshCVar "out_arr"
    elemTys <- forM parts $ \(_, _, _, el, _) -> ctypeOfAtom (AVar el)
    registerArrayOf outArr (fromMaybe CTUnknown (listToMaybe (filter (/= CTUnknown) elemTys)))
    markArrayFreshWriteOnce outArr
    markContiguousWriteArray outArr
    offs <- forM parts $ \_ -> freshCVar "off"
    let ends = drop 1 offs ++ [outN]
        -- Each part starts where the previous one ends.
        offStmts =
          [SAssign o (RAtom (AInt 0)) | o <- take 1 offs]
            ++ [ SAssign end (RBinOp CAdd (AVar o) n)
               | (end, o, (_, n, _, _, _)) <- zip3 ends offs parts ]
    loops <- forM (zip offs parts) $ \(o, (_, n, i, el, perIter)) -> do
      dst <- freshCVar "dst"
      pure $ SLoop (LoopSpec [i] [atomToIndexExpr n] Serial Nothing LoopMap [])
        ( perIter
          ++ [ SAssign dst (RBinOp CAdd (AVar o) (AVar i))
             , SArrayWrite (AVar outArr) (AVar dst) (AVar el) ] )
    pure ( concat [setup | (setup, _, _, _, _) <- parts]
         ++ offStmts
         ++ [ SAssign outShp (RTuple [AVar outN])
            , SAssign outArr (RArrayAlloc (AVar outShp))
            ]
         ++ loops
         , AVar outArr
         )

  -- reduce f init (append a b ...) folds f over each part in turn, with one
  -- scalar accumulator threaded through: one loop per part, and the appended
  -- array is never built.
  EReduce _ fnExp initExp arrExp@(EAppend {}) -> do
    (si, ai) <- lowerExp initExp
    outShp <- freshCVar "out_shp"
    outArr <- freshCVar "out_arr"
    acc    <- freshCVar "acc"
    parts  <- forM (appendParts arrExp) $ \e -> do
      i  <- freshIterVar "i"
      el <- freshCVar "e"
      (setup, n, perIter) <- lowerAppendPart e i el
      (body, mRedop) <- lowerReductionStep fnExp acc el
      pure (setup, n, i, perIter ++ body, mRedop)
    let mReductionSpec = reductionSpecFor acc ai (listToMaybe parts >>= \(_, _, _, _, r) -> r)
    pure ( si
         ++ concat [setup | (setup, _, _, _, _) <- parts]
         ++ [ SAssign outShp (RTuple [])
            , SAssign outArr (RArrayAlloc (AVar outShp))
            , SAssign acc (RAtom ai)
            ]
         ++ [ SLoop (LoopSpec [i] [atomToIndexExpr n] Serial mReductionSpec LoopReduction []) body
            | (_, n, i, body, _) <- parts ]
         ++ [ SArrayWrite (AVar outArr) (AInt 0) (AVar acc) ]
         , AVar outArr
         )

  EReduce _ fnExp initExp arrExp -> do
    mRank <- arrayRankM arrExp
    case mRank of
      Just 1 -> do
        -- 1-D input: accumulate directly in a scalar over the flat index, as the
        -- rank-1 'EReduceGenerate' case does, so a reduction over a materialized
        -- array gets the same parallel schedule as the fused one.  The general
        -- case below wraps it in a one-trip LoopMapReduction whose trip count is
        -- only known at runtime, which keeps the reduction serial.
        (si, ai) <- lowerExp initExp
        (sa, aa) <- lowerExp arrExp
        shp <- freshCVar "shp"
        outShp <- freshCVar "out_shp"
        redDim <- freshCVar "red_dim"
        outArr <- freshCVar "out_arr"
        acc <- freshCVar "acc"
        k <- freshIterVar "k"
        elem' <- freshCVar "elem"
        (bodyStmts, mRedop) <- lowerReductionStep fnExp acc elem'
        let mReductionSpec = reductionSpecFor acc ai mRedop
            loadAt i v = pure [SAssign v (RArrayLoad aa (AVar i))]
        mBlocked <- case mRedop of
          Nothing -> lowerBlockReduce1D fnExp ai (AVar redDim) loadAt acc
          Just _ -> pure Nothing
        let reduceStmts = case mBlocked of
              Just blocked -> blocked
              Nothing ->
                [ SAssign acc (RAtom ai)
                , SLoop (LoopSpec [k] [atomToIndexExpr (AVar redDim)] Serial mReductionSpec LoopReduction [])
                    ( SAssign elem' (RArrayLoad aa (AVar k)) : bodyStmts )
                ]
        pure ( si ++ sa
             ++ [ SAssign shp (RArrayShape aa)
                , SAssign outShp (RShapeInit (AVar shp))
                , SAssign redDim (RShapeLast (AVar shp))
                , SAssign outArr (RArrayAlloc (AVar outShp))
                ]
             ++ reduceStmts
             ++ [ SArrayWrite (AVar outArr) (AInt 0) (AVar acc) ]
             , AVar outArr
             )
      _ -> do
        (si, ai) <- lowerExp initExp
        (sa, aa) <- lowerExp arrExp
        shp <- freshCVar "shp"
        outShp <- freshCVar "out_shp"
        redDim <- freshCVar "red_dim"
        outN <- freshCVar "out_n"
        outArr <- freshCVar "out_arr"
        j <- freshIterVar "j"
        acc <- freshCVar "acc"
        k <- freshCVar "k"
        base <- freshCVar "base"
        flatIn <- freshCVar "flat_in"
        elem' <- freshCVar "elem"
        (bodyStmts, mRedop) <- lowerReductionStep fnExp acc elem'
        let mReductionSpec = reductionSpecFor acc ai mRedop
        pure ( si ++ sa
             ++ [ SAssign shp (RArrayShape aa)
                , SAssign outShp (RShapeInit (AVar shp))
                , SAssign redDim (RShapeLast (AVar shp))
                , SAssign outN (RShapeSize (AVar outShp))
                 , SAssign outArr (RArrayAlloc (AVar outShp))
                 , SLoop (LoopSpec [j] [atomToIndexExpr (AVar outN)] Serial Nothing LoopMapReduction [])
                      ( [ SAssign base (RBinOp CMul (AVar j) (AVar redDim))
                          , SAssign acc (RAtom ai)
                          , SLoop (LoopSpec [k] [atomToIndexExpr (AVar redDim)] Serial mReductionSpec LoopReduction [])
                              ( [ SAssign flatIn (RBinOp CAdd (AVar base) (AVar k))
                               , SAssign elem' (RArrayLoad aa (AVar flatIn))
                               ]
                               ++ bodyStmts
                             )
                        , SArrayWrite (AVar outArr) (AVar j) (AVar acc)
                        ]
                     )
                ]
             , AVar outArr
             )

  EReduceGenerate _ fnExp initExp shapeExp genExp -> do
    (si, ai) <- lowerExp initExp
    (ss, as') <- lowerExp shapeExp
    mRank <- shapeRankM shapeExp
    case mRank of
      Just 1 -> do
        -- 1-D input: skip the outer LoopMapReduction (which iterates exactly
        -- once) and accumulate directly in a scalar.  Store the result into a
        -- freshly allocated 0-D array so the proc return type is unchanged.
        -- Use inlineArrayFn1D with the raw loop counter k (CTInt64) so that
        -- array element accesses inside the body use k directly as a flat
        -- index, avoiding the flat_to_nd / nd_to_flat round-trip entirely.
        outShp <- freshCVar "out_shp"
        redDim <- freshCVar "red_dim"
        outArr <- freshCVar "out_arr"
        acc    <- freshCVar "acc"
        k      <- freshIterVar "k"
        elem'  <- freshCVar "elem"
        genStmts <- inlineArrayFn1D genExp k elem'
        (bodyStmts, mRedop) <- lowerReductionStep fnExp acc elem'
        let mReductionSpec = reductionSpecFor acc ai mRedop
        mBlocked <- case mRedop of
          Nothing -> lowerBlockReduce1D fnExp ai (AVar redDim) (inlineArrayFn1D genExp) acc
          Just _ -> pure Nothing
        let reduceStmts = case mBlocked of
              Just blocked -> blocked
              Nothing ->
                [ SAssign acc (RAtom ai)
                , SLoop (LoopSpec [k] [atomToIndexExpr (AVar redDim)] Serial mReductionSpec LoopReduction [])
                    (genStmts ++ bodyStmts)
                ]
        pure ( si ++ ss
             ++ [ SAssign outShp (RShapeInit as')
                , SAssign redDim (RShapeLast as')
                , SAssign outArr (RArrayAlloc (AVar outShp))
                ]
             ++ reduceStmts
             ++ [ SArrayWrite (AVar outArr) (AInt 0) (AVar acc) ]
             , AVar outArr
             )
      _ -> do
        -- General case: output is a multi-element array.
        outShp <- freshCVar "out_shp"
        redDim <- freshCVar "red_dim"
        outN <- freshCVar "out_n"
        outArr <- freshCVar "out_arr"
        j <- freshIterVar "j"
        acc <- freshCVar "acc"
        k <- freshCVar "k"
        base <- freshCVar "base"
        flatIn <- freshCVar "flat_in"
        idx <- freshCVar "idx"
        elem' <- freshCVar "elem"
        _val <- freshCVar "val"
        registerCType idx CTTuple
        noteDenseLinearIndex idx k
        genStmts <- inlineArrayFn genExp idx elem'
        (bodyStmts, mRedop) <- lowerReductionStep fnExp acc elem'
        let mReductionSpec = reductionSpecFor acc ai mRedop
        pure ( si ++ ss
             ++ [ SAssign outShp (RShapeInit as')
                , SAssign redDim (RShapeLast as')
                , SAssign outN (RShapeSize (AVar outShp))
                , SAssign outArr (RArrayAlloc (AVar outShp))
                , SLoop (LoopSpec [j] [atomToIndexExpr (AVar outN)] Serial Nothing LoopMapReduction [])
                    ( [ SAssign base (RBinOp CMul (AVar j) (AVar redDim))
                      -- Initialize the accumulator for this output element.
                      , SAssign acc (RAtom ai)
                      , SLoop (LoopSpec [k] [atomToIndexExpr (AVar redDim)] Serial mReductionSpec LoopReduction [])
                          ( [ SAssign flatIn (RBinOp CAdd (AVar base) (AVar k))
                            -- At rank 2 the index is (j, k) itself: no division.
                            , SAssign idx (if mRank == Just 2
                                             then RTuple [AVar j, AVar k]
                                             else RFlatToNd (AVar flatIn) as')
                            ]
                            ++ genStmts
                            ++ bodyStmts
                          )
                      , SArrayWrite (AVar outArr) (AVar j) (AVar acc)
                      ]
                    )
                ]
             , AVar outArr
             )

  -- Optimized: foldl over fill avoids allocating a temporary array.
  -- The fill element is loop-invariant; assign it once before the loop.
  EIterate _ numExp initExp stepFnExp -> do
    (sn, an)  <- lowerExp numExp
    (si, ai)  <- lowerExp initExp
    arr_cur   <- freshCVar "iter_cur"
    arr_next  <- freshCVar "iter_next"
    t         <- freshIterVar "iter_t"
    curTy     <- ctypeOfAtom ai
    when (curTy /= CTUnknown) $ registerCType arr_cur curTy
    stepMaybeFn <- resolveUnaryFn stepFnExp
    loopBody <- case stepMaybeFn of
      -- A step @\s -> if stop s then s else step s@ (what @iterate_until@
      -- desugars to) leaves the state unchanged once @stop@ holds, and so
      -- does every later step: the loop can exit there.
      Just (a, x, EIfThenElse _ stopE (EVar _ x') stepE) | x == x' -> do
        let unary name body = ELetIn a (Dec a name [PVar a x] Nothing noDecAnn body) (EVar a name)
        stopV     <- freshCVar "iter_stop"
        stopFn    <- (\n -> unary n stopE) <$> freshCVar "__iter_stop_fn"
        stepFn    <- (\n -> unary n stepE) <$> freshCVar "__iter_step_fn"
        stopStmts <- inlineScalarFn stopFn arr_cur stopV
        stepStmts <- inlineScalarFn stepFn arr_cur arr_next
        pure (stopStmts ++ [SIf (AVar stopV) [SBreak] []] ++ stepStmts)
      _ -> inlineScalarFn stepFnExp arr_cur arr_next
    pure ( sn ++ si
         ++ [ SAssign arr_cur (RAtom ai)
            , SLoop (LoopSpec [t] [atomToIndexExpr an] Serial Nothing LoopIterate [])
                ( loopBody
                  ++ [SAssign arr_cur (RAtom (AVar arr_next))]
                )
            ]
         , AVar arr_cur
         )

  EFoldl _ fnExp initExp arrExp ->
    lowerFold Nothing fnExp initExp arrExp
  -- foldl_while: early-exit fold. Emits a break when the predicate on the
  -- accumulator is false before processing the next element.
  EFoldlWhile _ predExp fnExp initExp arrExp ->
    lowerFold (Just predExp) fnExp initExp arrExp

  EScan _ fnExp initExp arrExp ->
    lowerScanFamily "scan" False False fnExp initExp arrExp
  EScanInclusive _ fnExp initExp arrExp ->
    lowerScanFamily "scan_incl" False True fnExp initExp arrExp
  EScanR _ fnExp initExp arrExp ->
    lowerScanFamily "scanr" True False fnExp initExp arrExp
  EScanRInclusive _ fnExp initExp arrExp ->
    lowerScanFamily "scanr_incl" True True fnExp initExp arrExp
  ESegmentedReduce _ fnExp initExp offsetsExp valsExp -> do
    (si, ai) <- lowerExp initExp
    (so, ao) <- lowerExp offsetsExp
    offsetsShp <- freshCVar "segred_offsets_shp"
    offsetsN <- freshCVar "segred_offsets_n"
    outN <- freshCVar "segred_out_n"
    outShp <- freshCVar "segred_out_shp"
    outArr <- freshCVar "segred_out"
    seg <- freshCVar "segred_seg"
    start <- freshCVar "segred_start"
    nextSeg <- freshCVar "segred_next_seg"
    stop <- freshCVar "segred_stop"
    segLen <- freshCVar "segred_len"
    acc <- freshCVar "segred_acc"
    k <- freshCVar "segred_k"
    elemIx <- freshCVar "segred_elem_ix"
    elem' <- freshCVar "segred_elem"
    accTy <- ctypeOfAtom ai
    -- Only register concrete types; CTUnknown must not enter procTypeEnv.
    when (accTy /= CTUnknown) $ do
      registerCType acc accTy
      registerArrayOf outArr accTy
    propagatePairInfo acc ai
    -- lowerReductionStep gives the inner LoopReduction a ReductionSpec, which
    -- enables the SIMD reduction clause.
    (bodyStmts, mRedop) <- lowerReductionStep fnExp acc elem'
    let mReductionSpec = reductionSpecFor acc ai mRedop
    -- A 1-D generate is fused into the inner loop, so the values array is
    -- never allocated.
    -- Register elemIx as CTInt64 so inlineArrayFn1D sees the correct type
    -- when deciding how to bind the PVec parameter.
    registerCType elemIx CTInt64
    mGenFn <- peelToGenerate1D valsExp
    (sv, elemStmts) <- case mGenFn of
      Just genFnExp -> do
        genStmts <- inlineArrayFn1D genFnExp elemIx elem'
        pure ([], genStmts)
      Nothing -> do
        (sv', av) <- lowerExp valsExp
        pure (sv', [SAssign elem' (RArrayLoad av (AVar elemIx))])
    pure
      ( si ++ so ++ sv
          ++ [ SAssign offsetsShp (RArrayShape ao)
             , SAssign offsetsN (RShapeLast (AVar offsetsShp))
             , SAssign outN (RBinOp CSub (AVar offsetsN) (AInt 1))
             , SAssign outShp (RTuple [AVar outN])
             , SAssign outArr (RArrayAlloc (AVar outShp))
             -- LoopSegRedOuter: CodegenC emits schedule(dynamic) to balance
             -- segments of irregular length.
             , SLoop (LoopSpec [seg] [atomToIndexExpr (AVar outN)] Serial Nothing LoopSegRedOuter [])
                 [ SAssign start (RArrayLoad ao (AVar seg))
                 , SAssign nextSeg (RBinOp CAdd (AVar seg) (AInt 1))
                 , SAssign stop (RArrayLoad ao (AVar nextSeg))
                 , SAssign segLen (RBinOp CSub (AVar stop) (AVar start))
                 , SAssign acc (RAtom ai)
                 , SLoop (LoopSpec [k] [atomToIndexExpr (AVar segLen)] Serial mReductionSpec LoopReduction [])
                     ( [ SAssign elemIx (RBinOp CAdd (AVar start) (AVar k)) ]
                       ++ elemStmts
                       ++ bodyStmts
                     )
                 , SArrayWrite (AVar outArr) (AVar seg) (AVar acc)
                 ]
             ]
      , AVar outArr
      )
  EIota _ nExp -> do
    -- Lower iota n as: allocate [n] int array, fill with loop index i
    (sn, an) <- lowerExp nExp
    shp <- freshCVar "iota_shp"
    arr <- freshCVar "iota_arr"
    n   <- freshCVar "iota_n"
    i   <- freshCVar "iota_i"
    registerCType arr (CTArray CTInt64)
    markArrayFreshWriteOnce arr
    markContiguousWriteArray arr
    pure ( sn
         ++ [ SAssign shp (RTuple [an])
            , SAssign arr (RArrayAlloc (AVar shp))
            , SAssign n   (RShapeSize  (AVar shp))
            , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopMap [])
                [SArrayWrite (AVar arr) (AVar i) (AVar i)]
            ]
         , AVar arr
         )
  EMakeIndex _ _ arrExp ->
    -- make_index is a type-level annotation; lower to the inner array unchanged
    lowerExp arrExp
  ESortIndices _ arrExp -> do
    (sa, aa) <- lowerExp arrExp
    outArr <- freshCVar "sort_idx"
    registerCType outArr (CTArray CTInt64)
    pure (sa ++ [SAssign outArr (RCall "hyd_sort_indices" [aa])], AVar outArr)
  ECOOSumDuplicates _ nrowsExp ncolsExp nnzExp rowsExp colsExp valsExp -> do
    (srNRows, arNRows) <- lowerExp nrowsExp
    (srNCols, arNCols) <- lowerExp ncolsExp
    (srNnz, arNnz) <- lowerExp nnzExp
    -- Create loop variables first so they can be passed to lowerForSeqConsume,
    -- which may use them inside the inline per-iteration statements it builds.
    shp <- freshCVar "coo_shp"
    outRows <- freshCVar "coo_rows"
    outCols <- freshCVar "coo_cols"
    outVals <- freshCVar "coo_vals"
    outNnz <- freshCVar "coo_nnz"
    i <- freshCVar "coo_i"
    row <- freshCVar "coo_row"
    col <- freshCVar "coo_col"
    val <- freshCVar "coo_val"
    -- Inline EMap inputs directly into the dedup loop; avoids materialising
    -- sorted_rows / sorted_cols / sorted_vals as separate intermediate arrays.
    (srRows, rowSrcAtom, rowIterStmts) <- lowerForSeqConsume rowsExp i row
    (srCols, _,          colIterStmts) <- lowerForSeqConsume colsExp i col
    (srVals, _,          valIterStmts) <- lowerForSeqConsume valsExp i val
    lastIdx <- freshCVar "coo_last"
    prevRow <- freshCVar "coo_prev_row"
    prevCol <- freshCVar "coo_prev_col"
    prevVal <- freshCVar "coo_prev_val"
    mergedVal <- freshCVar "coo_merged_val"
    hasPrev <- freshCVar "coo_has_prev"
    sameRow <- freshCVar "coo_same_row"
    sameCol <- freshCVar "coo_same_col"
    sameEntry <- freshCVar "coo_same_entry"
    result <- freshCVar "coo_result"
    let cooTy = CTRecord
          [ ("cols", CTArray CTInt64)
          , ("ncols", CTInt64)
          , ("nnz", CTInt64)
          , ("nrows", CTInt64)
          , ("rows", CTArray CTInt64)
          , ("vals", CTArray CTInt64)
          ]
    registerCType outRows (CTArray CTInt64)
    registerCType outCols (CTArray CTInt64)
    registerCType outVals (CTArray CTInt64)
    registerCType outNnz CTInt64
    registerCType prevRow CTInt64
    registerCType prevCol CTInt64
    registerCType prevVal CTInt64
    registerCType result cooTy
    pure
      ( srNRows ++ srNCols ++ srNnz ++ srRows ++ srCols ++ srVals
          ++ [ SAssign shp (RArrayShape rowSrcAtom)
             , SAssign outRows (RArrayAlloc (AVar shp))
             , SAssign outCols (RArrayAlloc (AVar shp))
             , SAssign outVals (RArrayAlloc (AVar shp))
             , SAssign outNnz (RAtom (AInt 0))
             -- Loop-carried scalars cache the last written row/col/val, eliminating
             -- array reads per iteration from the dedup loop.
             , SAssign prevRow (RAtom (AInt 0))
             , SAssign prevCol (RAtom (AInt 0))
             , SAssign prevVal (RAtom (AInt 0))
             , SLoop (LoopSpec [i] [atomToIndexExpr arNnz] Serial Nothing LoopPlain [])
                 ( rowIterStmts ++ colIterStmts ++ valIterStmts ++
                 [ SAssign hasPrev (RBinOp CGt (AVar outNnz) (AInt 0))
                 , SIf (AVar hasPrev)
                     [ SAssign sameRow (RBinOp CEq (AVar row) (AVar prevRow))
                     , SAssign sameCol (RBinOp CEq (AVar col) (AVar prevCol))
                     , SAssign sameEntry (RBinOp CAnd (AVar sameRow) (AVar sameCol))
                     , SIf (AVar sameEntry)
                         -- Merge: update prevVal in-register, write back once
                         [ SAssign mergedVal (RBinOp CAdd (AVar prevVal) (AVar val))
                         , SAssign prevVal (RAtom (AVar mergedVal))
                         , SAssign lastIdx (RBinOp CSub (AVar outNnz) (AInt 1))
                         , SArrayWrite (AVar outVals) (AVar lastIdx) (AVar mergedVal)
                         ]
                         [ SArrayWrite (AVar outRows) (AVar outNnz) (AVar row)
                         , SArrayWrite (AVar outCols) (AVar outNnz) (AVar col)
                         , SArrayWrite (AVar outVals) (AVar outNnz) (AVar val)
                         , SAssign prevRow (RAtom (AVar row))
                         , SAssign prevCol (RAtom (AVar col))
                         , SAssign prevVal (RAtom (AVar val))
                         , SAssign outNnz (RBinOp CAdd (AVar outNnz) (AInt 1))
                         ]
                     ]
                     [ SArrayWrite (AVar outRows) (AVar outNnz) (AVar row)
                     , SArrayWrite (AVar outCols) (AVar outNnz) (AVar col)
                     , SArrayWrite (AVar outVals) (AVar outNnz) (AVar val)
                     , SAssign prevRow (RAtom (AVar row))
                     , SAssign prevCol (RAtom (AVar col))
                     , SAssign prevVal (RAtom (AVar val))
                     , SAssign outNnz (RBinOp CAdd (AVar outNnz) (AInt 1))
                     ]
                 ])
             , SAssign result
                 (RRecord
                   [ ("cols", AVar outCols)
                   , ("ncols", arNCols)
                   , ("nnz", AVar outNnz)
                   , ("nrows", arNRows)
                   , ("rows", AVar outRows)
                   , ("vals", AVar outVals)
                   ])
             ]
      , AVar result
      )
  ECSRFromSortedCOO _ nrowsExp ncolsExp nnzExp rowsExp colsExp valsExp -> do
    (srNRows, arNRows) <- lowerExp nrowsExp
    (srNCols, arNCols) <- lowerExp ncolsExp
    (srNnz, arNnz) <- lowerExp nnzExp
    (srRows, arRows) <- lowerExp rowsExp
    (srCols, arCols) <- lowerExp colsExp
    (srVals, arVals) <- lowerExp valsExp
    shp <- freshCVar "csr_shp"
    countsShp <- freshCVar "csr_counts_shp"
    rowPtrShp <- freshCVar "csr_rowptr_shp"
    counts <- freshCVar "csr_counts"
    rowPtr <- freshCVar "csr_row_ptr"
    outCols <- freshCVar "csr_col_idx"
    outVals <- freshCVar "csr_vals"
    nrowsPlus1 <- freshCVar "csr_nrows1"
    i <- freshCVar "csr_i"
    row <- freshCVar "csr_row"
    oldCount <- freshCVar "csr_old_count"
    newCount <- freshCVar "csr_new_count"
    acc <- freshCVar "csr_acc"
    cnt <- freshCVar "csr_cnt"
    col <- freshCVar "csr_col"
    val <- freshCVar "csr_val"
    result <- freshCVar "csr_result"
    let csrTy = CTRecord
          [ ("col_idx", CTArray CTInt64)
          , ("ncols", CTInt64)
          , ("nnz", CTInt64)
          , ("nrows", CTInt64)
          , ("row_ptr", CTArray CTInt64)
          , ("vals", CTArray CTInt64)
          ]
    registerCType counts (CTArray CTInt64)
    registerCType rowPtr (CTArray CTInt64)
    registerCType outCols (CTArray CTInt64)
    registerCType outVals (CTArray CTInt64)
    registerCType acc CTInt64
    registerCType result csrTy
    pure
      ( srNRows ++ srNCols ++ srNnz ++ srRows ++ srCols ++ srVals
          ++ [ SAssign shp (RArrayShape arCols)
             , SAssign countsShp (RTuple [arNRows])
             , SAssign counts (RArrayAlloc (AVar countsShp))
             , SAssign nrowsPlus1 (RBinOp CAdd arNRows (AInt 1))
             , SAssign rowPtrShp (RTuple [AVar nrowsPlus1])
             , SAssign rowPtr (RArrayAlloc (AVar rowPtrShp))
             , SAssign outCols (RArrayAlloc (AVar shp))
             , SAssign outVals (RArrayAlloc (AVar shp))
             , SLoop (LoopSpec [i] [atomToIndexExpr arNRows] Serial Nothing LoopPlain [])
                 [ SArrayWrite (AVar counts) (AVar i) (AInt 0)
                 ]
             , SLoop (LoopSpec [i] [atomToIndexExpr arNnz] Serial Nothing LoopPlain [])
                 [ SAssign row (RArrayLoad arRows (AVar i))
                 , SAssign oldCount (RArrayLoad (AVar counts) (AVar row))
                 , SAssign newCount (RBinOp CAdd (AVar oldCount) (AInt 1))
                 , SArrayWrite (AVar counts) (AVar row) (AVar newCount)
                 , SAssign col (RArrayLoad arCols (AVar i))
                 , SAssign val (RArrayLoad arVals (AVar i))
                 , SArrayWrite (AVar outCols) (AVar i) (AVar col)
                 , SArrayWrite (AVar outVals) (AVar i) (AVar val)
                 ]
             , SAssign acc (RAtom (AInt 0))
             , SLoop (LoopSpec [i] [atomToIndexExpr arNRows] Serial Nothing LoopPlain [])
                 [ SArrayWrite (AVar rowPtr) (AVar i) (AVar acc)
                 , SAssign cnt (RArrayLoad (AVar counts) (AVar i))
                 , SAssign acc (RBinOp CAdd (AVar acc) (AVar cnt))
                 ]
             , SArrayWrite (AVar rowPtr) arNRows (AVar acc)
             , SAssign result
                 (RRecord
                   [ ("col_idx", AVar outCols)
                   , ("ncols", arNCols)
                   , ("nnz", arNnz)
                   , ("nrows", arNRows)
                   , ("row_ptr", AVar rowPtr)
                   , ("vals", AVar outVals)
                   ])
             ]
      , AVar result
      )
  -- Index into a scalar (0-D) reduce_generate: keeps the reduction scalar
  -- in the CFG rather than materialising a temporary 0-D array.
  EIndex _ idxExp arrExp@(EReduceGenerate _ fnExp initExp shapeExp genExp) -> do
    case idxExp of
      EUnit{} -> do
        (si, ai) <- lowerExp initExp
        (ss, as') <- lowerExp shapeExp
        mRank <- shapeRankM shapeExp
        case mRank of
          Just 1 -> do
            -- 1-D reduction into a scalar: preserve the LoopReductionWrapper (so
            -- downstream polyhedral analysis keeps finding the standard structure)
            -- but use the loop counter k directly as the array index, skipping
            -- the flat_to_nd / base / flat_in overhead that would otherwise live
            -- inside the hot inner loop.
            redDim <- freshCVar "red_dim"
            j      <- freshIterVar "j"
            acc    <- freshCVar "acc"
            k      <- freshIterVar "k"
            elem'  <- freshCVar "elem"
            val    <- freshCVar "val"
            genStmts <- inlineArrayFn1D genExp k elem'
            (bodyStmts, mRedop) <- lowerReductionStep fnExp acc elem'
            let mReductionSpec = reductionSpecFor acc ai mRedop
            pure ( si ++ ss
                 ++ [ SAssign redDim (RShapeLast as')
                    , SAssign acc (RAtom ai)
                    , SLoop (LoopSpec [j] [IConst 1] Serial Nothing LoopReductionWrapper [])
                        [ SLoop (LoopSpec [k] [atomToIndexExpr (AVar redDim)] Serial mReductionSpec LoopReduction [])
                            ( genStmts ++ bodyStmts )
                        ]
                    , SAssign val (RAtom (AVar acc))
                    ]
                 , AVar val
                 )
          _ -> do
            -- General N-D case: materialise the shape, iterate over the outer
            -- dimension with j, compute flat index, convert to nd index.
            redDim <- freshCVar "red_dim"
            outN <- freshCVar "out_n"
            j <- freshIterVar "j"
            acc <- freshCVar "acc"
            k <- freshCVar "k"
            base <- freshCVar "base"
            flatIn <- freshCVar "flat_in"
            idx <- freshCVar "idx"
            elem' <- freshCVar "elem"
            val <- freshCVar "val"
            registerCType idx CTTuple
            noteDenseLinearIndex idx k
            genStmts <- inlineArrayFn genExp idx elem'
            (bodyStmts, mRedop) <- lowerReductionStep fnExp acc elem'
            let mReductionSpec = reductionSpecFor acc ai mRedop
            outShp <- freshCVar "out_shp"
            pure ( si ++ ss
                 ++ [ SAssign outShp (RShapeInit as')
                    , SAssign redDim (RShapeLast as')
                    , SAssign outN (RShapeSize (AVar outShp))
                    , SAssign acc (RAtom ai)
                    , SLoop (LoopSpec [j] [atomToIndexExpr (AVar outN)] Serial Nothing LoopReductionWrapper [])
                        ( [ SAssign base (RBinOp CMul (AVar j) (AVar redDim))
                          , SLoop (LoopSpec [k] [atomToIndexExpr (AVar redDim)] Serial mReductionSpec LoopReduction [])
                              ( [ SAssign flatIn (RBinOp CAdd (AVar base) (AVar k))
                                , SAssign idx (RFlatToNd (AVar flatIn) as')
                                ]
                                ++ genStmts
                                ++ bodyStmts
                              )
                          ]
                        )
                    , SAssign val (RAtom (AVar acc))
                    ]
                 , AVar val
                 )
      _ -> do
        (si, ai) <- lowerExp idxExp
        (sa, aa) <- lowerExp arrExp
        shp <- freshCVar "shp"
        off <- freshCVar "off"
        val <- freshCVar "val"
        pure ( si ++ sa
             ++ [ SAssign shp (RArrayShape aa)
                , SAssign off (RNdToFlat ai (AVar shp))
                , SAssign val (RArrayLoad aa (AVar off))
                ]
             , AVar val
             )

  EIndex _ idxExp arrExp -> do
    val <- freshCVar "val"
    case idxExp of
      EVec _ [idx1Exp] -> do
        (si, ai) <- lowerExp idx1Exp
        (sa, aa) <- lowerExp arrExp
        whenM (atomHasDenseLinearOrigin ai) (noteDenseReadAtom aa)
        pure (si ++ sa ++ [SAssign val (RArrayLoad aa ai)], AVar val)
      _ -> do
        (si, ai) <- lowerExp idxExp
        (sa, aa) <- lowerExp arrExp
        aiTy <- ctypeOfAtom ai
        -- Fast path: if the index is already a flat int64 (e.g. because we
        -- are inside the rank-1 reduction loop and the parameter was bound as
        -- the loop iteration variable), skip the nd_to_flat round-trip.  A
        -- scalar index whose type is not recorded (an element loaded from an
        -- index array, say) can only index a rank-1 array, so it is flat too.
        aiScalar <- isAtomConfirmedScalar si ai
        if aiTy == CTInt64 || aiScalar
          then do
            whenM (atomHasDenseLinearOrigin ai) (noteDenseReadAtom aa)
            pure (si ++ sa ++ [SAssign val (RArrayLoad aa ai)], AVar val)
          else do
            shp <- freshCVar "shp"
            off <- freshCVar "off"
            propagateDenseLinearIndex off ai
            whenM (atomHasDenseLinearOrigin ai) (noteDenseReadAtom aa)
            pure ( si ++ sa
                 ++ [ SAssign shp (RArrayShape aa)
                    , SAssign off (RNdToFlat ai (AVar shp))
                    , SAssign val (RArrayLoad aa (AVar off))
                    ]
                 , AVar val
                 )

  ECheckIndex _ idxExp defExp arrExp -> do
    (si, ai) <- lowerExp idxExp
    (sd, ad) <- lowerExp defExp
    (sa, aa) <- lowerExp arrExp
    shp <- freshCVar "shp"
    off <- freshCVar "off"
    n <- freshCVar "n"
    inBounds <- freshCVar "ib"
    val <- freshCVar "val"
    loaded <- freshCVar "ld"
    propagateDenseLinearIndex off ai
    whenM (atomHasDenseLinearOrigin ai) (noteDenseReadAtom aa)
    pure ( si ++ sd ++ sa
         ++ [ SAssign shp (RArrayShape aa)
            , SAssign off (RNdToFlat ai (AVar shp))
            , SAssign n (RShapeSize (AVar shp))
            , SAssign inBounds (RBinOp CLt (AVar off) (AVar n))
            , SIf (AVar inBounds)
                [SAssign loaded (RArrayLoad aa (AVar off)), SAssign val (RAtom (AVar loaded))]
                [SAssign val (RAtom ad)]
            ]
         , AVar val
         )

  -- Bindings around an operand scope over the whole filter instead (names are
  -- unique), so that a generate under them is still recognised.
  EFilter a m (ELetIn la dec g) xsExp -> lowerExp (ELetIn la dec (EFilter a m g xsExp))
  EFilter a m gExp (ELetIn la dec xs) -> lowerExp (ELetIn la dec (EFilter a m gExp xs))
  EFilter _ _ gExp xsExp -> case filterRowsOf gExp of
    Just (gShp, gFn) -> lowerFilterRows gShp gFn xsExp
    Nothing -> lowerFilterFlat gExp xsExp

  EShapeOf _ arrExp -> do
    (sa, aa) <- lowerExp arrExp
    t <- freshCVar "t"
    pure (sa ++ [SAssign t (RArrayShape aa)], AVar t)

  ESlice _ dims arrExp -> do
    -- slice [d0, d1, ...] a: each dimension is All or [start, len]; the
    -- result has the lens as its shape and reads a at start + its index.
    (sa, aa) <- lowerExp arrExp
    arrTy <- ctypeOfAtom aa
    srcShp <- freshCVar "sshp"
    registerCType srcShp CTTuple
    bounds <- forM (zip [0 :: Integer ..] dims) $ \(k, d) -> case d of
      SliceAll _ -> do
        len <- freshCVar "slen"
        registerCType len CTInt64
        pure ([SAssign len (RProj k (AVar srcShp))], AInt 0, AVar len)
      SliceRange _ startExp lenExp -> do
        (ss, as') <- lowerExp startExp
        (sl, al) <- lowerExp lenExp
        pure (ss ++ sl, as', al)
    outArr <- freshCVar "outArr"
    outShp <- freshCVar "outShp"
    outN <- freshCVar "outN"
    i <- freshIterVar "i"
    nd <- freshCVar "nd"
    srcTuple <- freshCVar "srcTuple"
    flatSrc <- freshCVar "flatSrc"
    val <- freshCVar "val"
    registerCType outArr arrTy
    mapM_ (`registerCType` CTTuple) [outShp, nd, srcTuple]
    mapM_ (`registerCType` CTInt64) [outN, flatSrc]
    markArrayFreshWriteOnce outArr
    noteReadOnlyAtom aa
    noteIndirectReadAtom aa
    coords <- forM (zip [0 :: Integer ..] bounds) $ \(k, (_, start, _)) -> do
      p <- freshCVar "sp"
      c <- freshCVar "sc"
      registerCType p CTInt64
      registerCType c CTInt64
      pure ([SAssign p (RProj k (AVar nd)), SAssign c (RBinOp CAdd (AVar p) start)], AVar c)
    pure ( sa
         ++ [SAssign srcShp (RArrayShape aa)]
         ++ concat [st | (st, _, _) <- bounds]
         ++ [ SAssign outShp (RTuple [len | (_, _, len) <- bounds])
            , SAssign outArr (RArrayAlloc (AVar outShp))
            , SAssign outN (RShapeSize (AVar outShp))
            , SLoop (LoopSpec [i] [atomToIndexExpr (AVar outN)] Serial Nothing LoopPlain [])
                ( [SAssign nd (RFlatToNd (AVar i) (AVar outShp))]
                  ++ concatMap fst coords
                  ++ [ SAssign srcTuple (RTuple (map snd coords))
                     , SAssign flatSrc (RNdToFlat (AVar srcTuple) (AVar srcShp))
                     , SAssign val (RArrayLoad aa (AVar flatSrc))
                     , SArrayWrite (AVar outArr) (AVar i) (AVar val)
                     ]
                )
            ]
         , AVar outArr
         )

  EReshape _ newShapeExp arrExp -> do
    (ss, as') <- lowerExp newShapeExp
    (sa, aa) <- lowerExp arrExp
    arr <- freshCVar "arr"
    arrTy <- ctypeOfAtom aa
    registerCType arr arrTy
    noteReadOnlyAtom aa
    pure ( ss ++ sa
         ++ [SAssign arr (RCall "hyd_array_reshape_view" [aa, as'])]
         , AVar arr
         )

  EReplicate _ dims arrExp -> do
    -- replicate [d0, d1, ...] a: each All keeps the next dimension of a, and
    -- each other entry adds a dimension of the given size; an element reads
    -- a at its coordinates in the All positions.
    (sa, aa) <- lowerExp arrExp
    arrTy <- ctypeOfAtom aa
    srcShp <- freshCVar "sshp"
    registerCType srcShp CTTuple
    let srcDimOf = snd (foldl (\(k, acc) d -> case d of
                                 ShapeAll _ -> (k + 1, acc ++ [Just k])
                                 _ -> (k, acc ++ [Nothing]))
                              (0 :: Integer, []) dims)
    lens <- forM (zip dims srcDimOf) $ \(d, mk) -> case (d, mk) of
      (_, Just k) -> do
        len <- freshCVar "rlen"
        registerCType len CTInt64
        pure ([SAssign len (RProj k (AVar srcShp))], AVar len)
      (ShapeAny _ e, _) -> lowerExp e
      (ShapeDim _ e, _) -> lowerExp e
      (ShapeAll _, Nothing) -> error "replicate: All without a source dimension"
    arr <- freshCVar "arr"
    outShp <- freshCVar "oshp"
    n <- freshCVar "n"
    i <- freshIterVar "i"
    nd <- freshCVar "nd"
    srcTuple <- freshCVar "st"
    flatSrc <- freshCVar "fs"
    val <- freshCVar "val"
    registerCType arr arrTy
    mapM_ (`registerCType` CTTuple) [outShp, nd, srcTuple]
    mapM_ (`registerCType` CTInt64) [n, flatSrc]
    markArrayFreshWriteOnce arr
    noteReadOnlyAtom aa
    noteIndirectReadAtom aa
    coords <- forM [p | (p, Just _) <- zip [0 :: Integer ..] srcDimOf] $ \p -> do
      c <- freshCVar "rc"
      registerCType c CTInt64
      pure (SAssign c (RProj p (AVar nd)), AVar c)
    pure ( sa
         ++ [SAssign srcShp (RArrayShape aa)]
         ++ concatMap fst lens
         ++ [ SAssign outShp (RTuple (map snd lens))
            , SAssign arr (RArrayAlloc (AVar outShp))
            , SAssign n (RShapeSize (AVar outShp))
            , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                ( [SAssign nd (RFlatToNd (AVar i) (AVar outShp))]
                  ++ map fst coords
                  ++ [ SAssign srcTuple (RTuple (map snd coords))
                     , SAssign flatSrc (RNdToFlat (AVar srcTuple) (AVar srcShp))
                     , SAssign val (RArrayLoad aa (AVar flatSrc))
                     , SArrayWrite (AVar arr) (AVar i) (AVar val)
                     ]
                )
            ]
         , AVar arr
         )

  -- Each source element goes to the destination index that the permutation
  -- function gives it, combined with the default there.  Targets outside the
  -- destination are dropped, and when several sources reach one cell any of
  -- them may win (here the last one in row-major order).
  EPermute _ combExp defaultsExp permFnExp srcExp -> do
    (sd, ad) <- lowerExp defaultsExp
    (ss, as') <- lowerExp srcExp
    let rankOf e = case e of
          EFill _ shp _ -> shapeRankM shp
          _ -> arrayRankM e
    mRank <- (<|>) <$> rankOf defaultsExp <*> rankOf srcExp
    shpSrc <- freshCVar "shp"
    shpDst <- freshCVar "shp"
    out <- freshCVar "out"
    nDst <- freshCVar "n"
    nSrc <- freshCVar "n"
    j <- freshIterVar "j"
    i <- freshIterVar "i"
    elemD <- freshCVar "elem"
    idx <- freshCVar "idx"
    permIdx <- freshCVar "pidx"
    flat <- freshCVar "fp"
    srcElem <- freshCVar "se"
    old <- freshCVar "old"
    new <- freshCVar "new"
    registerCType idx CTTuple
    registerCType permIdx CTTuple
    noteDenseLinearIndex idx i
    permStmts <- inlineArrayFn permFnExp idx permIdx
    -- The core has no tree-mode permute: collisions combine in order.
    case ad of
      AVar v -> recordArrayFact v $ \fact -> fact { afOrderedAccum = True }
      _ -> pure ()
    combStmts <- inlineBinaryFn combExp srcElem old new
    -- The target is in bounds when every component is, or, when the rank is
    -- not known statically, when its row-major offset is.
    (checkStmts, inBounds) <- case mRank of
      Just rank -> do
        parts <- forM [0 .. rank - 1] $ \k -> do
          c <- freshCVar "pc"
          d <- freshCVar "pd"
          lo <- freshCVar "plo"
          hi <- freshCVar "phi"
          ok <- freshCVar "pok"
          pure ( [ SAssign c (RProj (fromIntegral k) (AVar permIdx))
                 , SAssign d (RProj (fromIntegral k) (AVar shpDst))
                 , SAssign lo (RBinOp CLe (AInt 0) (AVar c))
                 , SAssign hi (RBinOp CLt (AVar c) (AVar d))
                 , SAssign ok (RBinOp CAnd (AVar lo) (AVar hi))
                 ]
               , ok )
        acc <- freshCVar "pin"
        let conj = foldl (\(stmts, a) (_, ok) -> (stmts ++ [SAssign acc (RBinOp CAnd (AVar a) (AVar ok))], acc))
                         ([SAssign acc (RAtom (ABool True))], acc) parts
        pure (concatMap fst parts ++ fst conj, AVar acc)
      Nothing -> do
        lo <- freshCVar "plo"
        hi <- freshCVar "phi"
        ok <- freshCVar "pin"
        pure ( [ SAssign flat (RNdToFlat (AVar permIdx) (AVar shpDst))
               , SAssign lo (RBinOp CLe (AInt 0) (AVar flat))
               , SAssign hi (RBinOp CLt (AVar flat) (AVar nDst))
               , SAssign ok (RBinOp CAnd (AVar lo) (AVar hi))
               ]
             , AVar ok )
    pure ( sd ++ ss
         ++ [ SAssign shpDst (RArrayShape ad)
            , SAssign out (RArrayAlloc (AVar shpDst))
            , SAssign nDst (RShapeSize (AVar shpDst))
            , SLoop (LoopSpec [j] [atomToIndexExpr (AVar nDst)] Serial Nothing LoopPlain [])
                [SAssign elemD (RArrayLoad ad (AVar j)), SArrayWrite (AVar out) (AVar j) (AVar elemD)]
            , SAssign shpSrc (RArrayShape as')
            , SAssign nSrc (RShapeSize (AVar shpSrc))
            , SLoop (LoopSpec [i] [atomToIndexExpr (AVar nSrc)] Serial Nothing LoopPlain [])
                ( [ SAssign srcElem (RArrayLoad as' (AVar i))
                  , SAssign idx (RFlatToNd (AVar i) (AVar shpSrc))
                  ]
                  ++ permStmts
                  ++ checkStmts
                  ++ [ SIf inBounds
                         ( [ SAssign flat (RNdToFlat (AVar permIdx) (AVar shpDst))
                           , SAssign old (RArrayLoad ad (AVar flat))
                           ]
                           ++ combStmts
                           ++ [SArrayWrite (AVar out) (AVar flat) (AVar new)]
                         )
                         []
                     ]
                )
            ]
         , AVar out
         )

  EScatter _ combExp defaultsExp idxArrExp valsExp -> do
    (sd, ad) <- lowerScatterTarget lowerExp defaultsExp
    (si, ai) <- lowerExp idxArrExp
    (sv, av) <- lowerExp valsExp
    shp <- freshCVar "shp"
    n <- freshCVar "n"
    i <- freshIterVar "i"
    val <- freshCVar "val"
    oldVal <- freshCVar "old"
    newVal <- freshCVar "new"
    idx <- freshCVar "idx"
    combStmts <- inlineScatterCombine ad combExp val oldVal newVal
    (opnds, snapSetup) <- privatizeScatterOperands ad (sd ++ si ++ sv) [ai, av]
    let (aiP, avP) = case opnds of
          [x, y] -> (x, y)
          _      -> (ai, av)
    pure ( sd ++ si ++ sv ++ snapSetup
         ++ [ SAssign shp (RArrayShape aiP)
            , SAssign n (RShapeSize (AVar shp))
            , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                ( [ SAssign idx (RArrayLoad aiP (AVar i))
                  , SAssign val (RArrayLoad avP (AVar i))
                  ] ++ scatterCombineWrite ad (AVar idx) oldVal newVal combStmts
                )
            ]
         , ad
         )

  EScatterGuarded _ combExp defaultsExp idxArrExp valsExp guardExp -> do
    case (idxArrExp, valsExp, guardExp) of
      (EGenerate _ shpExp routeFn, EGenerate _ _ valFnExp, EGenerate _ _ guardFnExp) -> do
        (sd, ad) <- lowerScatterTarget lowerExp defaultsExp
        (sshp, ashp) <- lowerExp shpExp
        shp1D <- is1DShapeM shpExp
        n <- freshCVar "n"
        i <- freshIterVar "i"
        guardVal <- freshCVar "guard"
        val <- freshCVar "val"
        oldVal <- freshCVar "old"
        newVal <- freshCVar "new"
        idx <- freshCVar "idx"
        combStmts <- inlineScatterCombine ad combExp val oldVal newVal
        if shp1D
          then do
            routeStmts <- inlineArrayFn1D routeFn i idx
            valStmts <- inlineArrayFn1D valFnExp i val
            guardStmts <- inlineArrayFn1D guardFnExp i guardVal
            (hoistedCalls, kernelStmts0) <-
              hoistZeroArgValueProcCallsWith sd (routeStmts ++ valStmts ++ guardStmts)
            (kernelGroups, snapSetup) <- privatizeScatterStreams ad (sd ++ hoistedCalls) [kernelStmts0]
            let kernelStmts = concat kernelGroups
            pure ( sd ++ sshp
                 ++ hoistedCalls
                 ++ snapSetup
                 ++ [ SAssign n (RShapeSize ashp)
                    , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                        ( kernelStmts ++
                          [ SIf (AVar guardVal)
                              (scatterCombineWrite ad (AVar idx) oldVal newVal combStmts)
                              []
                          ]
                        )
                    ]
                 , ad
                 )
          else do
            ndIdx <- freshCVar "nd"
            registerCType ndIdx CTTuple
            noteDenseLinearIndex ndIdx i
            routeStmts <- inlineArrayFn routeFn ndIdx idx
            valStmts <- inlineArrayFn valFnExp ndIdx val
            guardStmts <- inlineArrayFn guardFnExp ndIdx guardVal
            (hoistedCalls, kernelStmts0) <-
              hoistZeroArgValueProcCallsWith sd (routeStmts ++ valStmts ++ guardStmts)
            (kernelGroups, snapSetup) <- privatizeScatterStreams ad (sd ++ hoistedCalls) [kernelStmts0]
            let kernelStmts = concat kernelGroups
            pure ( sd ++ sshp
                 ++ hoistedCalls
                 ++ snapSetup
                 ++ [ SAssign n (RShapeSize ashp)
                    , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                        ( [ SAssign ndIdx (RFlatToNd (AVar i) ashp)
                          ] ++ kernelStmts ++
                          [ SIf (AVar guardVal)
                              (scatterCombineWrite ad (AVar idx) oldVal newVal combStmts)
                              []
                          ]
                        )
                    ]
                 , ad
                 )
      _ -> do
        (sd, ad) <- lowerScatterTarget lowerExp defaultsExp
        (si, ai) <- lowerExp idxArrExp
        (sv, av) <- lowerExp valsExp
        (sg, ag) <- lowerExp guardExp
        shp <- freshCVar "shp"
        n <- freshCVar "n"
        i <- freshIterVar "i"
        guardVal <- freshCVar "guard"
        val <- freshCVar "val"
        oldVal <- freshCVar "old"
        newVal <- freshCVar "new"
        idx <- freshCVar "idx"
        combStmts <- inlineScatterCombine ad combExp val oldVal newVal
        (opnds, snapSetup) <- privatizeScatterOperands ad (sd ++ si ++ sv ++ sg) [ai, av, ag]
        let (aiP, avP, agP) = case opnds of
              [x, y, z] -> (x, y, z)
              _         -> (ai, av, ag)
        pure ( sd ++ si ++ sv ++ sg ++ snapSetup
             ++ [ SAssign shp (RArrayShape aiP)
                , SAssign n (RShapeSize (AVar shp))
                , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                    ( [ SAssign guardVal (RArrayLoad agP (AVar i)) ]
                   ++ [ SIf (AVar guardVal)
                        ( [ SAssign idx (RArrayLoad aiP (AVar i))
                          , SAssign val (RArrayLoad avP (AVar i))
                          ] ++ scatterCombineWrite ad (AVar idx) oldVal newVal combStmts
                        )
                        []
                      ]
                    )
                ]
             , ad
             )

  EScatterGenerate _ combExp defaultsExp idxArrExp valFnExp -> do
    case idxArrExp of
      EGenerate _ shpExp routeFn -> do
        (sd, ad) <- lowerScatterTarget lowerExp defaultsExp
        (sshp, ashp) <- lowerExp shpExp
        shp1D <- is1DShapeM shpExp
        n <- freshCVar "n"
        i <- freshIterVar "i"
        val <- freshCVar "val"
        oldVal <- freshCVar "old"
        newVal <- freshCVar "new"
        idx <- freshCVar "idx"
        combStmts <- inlineScatterCombine ad combExp val oldVal newVal
        if shp1D
          then do
            routeStmts <- inlineArrayFn1D routeFn i idx
            valStmts <- inlineArrayFn1D valFnExp i val
            (hoistedCalls, kernelStmts0) <- hoistZeroArgValueProcCallsWith sd (routeStmts ++ valStmts)
            (kernelGroups, snapSetup) <- privatizeScatterStreams ad (sd ++ hoistedCalls) [kernelStmts0]
            let kernelStmts = concat kernelGroups
            pure ( sd ++ sshp
                 ++ hoistedCalls
                 ++ snapSetup
                 ++ [ SAssign n (RShapeSize ashp)
                    , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                        ( kernelStmts ++ scatterCombineWrite ad (AVar idx) oldVal newVal combStmts )
                    ]
                 , ad
                 )
          else do
            ndIdx <- freshCVar "nd"
            registerCType ndIdx CTTuple
            noteDenseLinearIndex ndIdx i
            routeStmts <- inlineArrayFn routeFn ndIdx idx
            valStmts <- inlineArrayFn valFnExp ndIdx val
            (hoistedCalls, kernelStmts0) <- hoistZeroArgValueProcCallsWith sd (routeStmts ++ valStmts)
            (kernelGroups, snapSetup) <- privatizeScatterStreams ad (sd ++ hoistedCalls) [kernelStmts0]
            let kernelStmts = concat kernelGroups
            pure ( sd ++ sshp
                 ++ hoistedCalls
                 ++ snapSetup
                 ++ [ SAssign n (RShapeSize ashp)
                    , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                        ( [ SAssign ndIdx (RFlatToNd (AVar i) ashp)
                          ] ++ kernelStmts ++ scatterCombineWrite ad (AVar idx) oldVal newVal combStmts
                        )
                    ]
                 , ad
                 )
      EMap _ routeFn srcArrExp -> do
        (sd, ad) <- lowerScatterTarget lowerExp defaultsExp
        (ssrc, asrc) <- lowerExp srcArrExp
        shp <- freshCVar "shp"
        n <- freshCVar "n"
        i <- freshIterVar "i"
        ndIdx <- freshCVar "nd"
        registerCType ndIdx CTTuple
        noteDenseLinearIndex ndIdx i
        elem' <- freshCVar "elem"
        val <- freshCVar "val"
        oldVal <- freshCVar "old"
        newVal <- freshCVar "new"
        idx <- freshCVar "idx"
        routeStmts <- inlineScalarFn routeFn elem' idx
        valStmts <- inlineArrayFn valFnExp ndIdx val
        (hoistedCalls, kernelStmts0) <- hoistZeroArgValueProcCallsWith sd (routeStmts ++ valStmts)
        (kernelGroups, snapSetup) <- privatizeScatterStreams ad (sd ++ hoistedCalls) [kernelStmts0]
        let kernelStmts = concat kernelGroups
        combStmts <- inlineScatterCombine ad combExp val oldVal newVal
        noteReadOnlyAtom asrc
        noteDenseReadAtom asrc
        pure ( sd ++ ssrc
             ++ hoistedCalls
             ++ snapSetup
             ++ [ SAssign shp (RArrayShape asrc)
                , SAssign n (RShapeSize (AVar shp))
                , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                    ( [ SAssign ndIdx (RFlatToNd (AVar i) (AVar shp))
                      , SAssign elem' (RArrayLoad asrc (AVar i))
                      ] ++ kernelStmts ++ scatterCombineWrite ad (AVar idx) oldVal newVal combStmts
                    )
                ]
             , ad
             )
      _ -> do
        (sd, ad) <- lowerScatterTarget lowerExp defaultsExp
        (si, ai) <- lowerExp idxArrExp
        shp <- freshCVar "shp"
        n <- freshCVar "n"
        i <- freshIterVar "i"
        ndIdx <- freshCVar "nd"
        registerCType ndIdx CTTuple
        noteDenseLinearIndex ndIdx i
        val <- freshCVar "val"
        oldVal <- freshCVar "old"
        newVal <- freshCVar "new"
        idx <- freshCVar "idx"
        valStmts <- inlineArrayFn valFnExp ndIdx val
        (hoistedCalls, kernelStmts0) <- hoistZeroArgValueProcCallsWith sd valStmts
        (kernelGroups, snapSetup) <- privatizeScatterStreams ad (sd ++ hoistedCalls) [kernelStmts0]
        let kernelStmts = concat kernelGroups
        combStmts <- inlineScatterCombine ad combExp val oldVal newVal
        pure ( sd ++ si
             ++ hoistedCalls
             ++ snapSetup
             ++ [ SAssign shp (RArrayShape ai)
                , SAssign n (RShapeSize (AVar shp))
                , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                    ( [ SAssign ndIdx (RFlatToNd (AVar i) (AVar shp))
                      , SAssign idx (RArrayLoad ai (AVar i))
                      ] ++ kernelStmts ++ scatterCombineWrite ad (AVar idx) oldVal newVal combStmts
                    )
                ]
             , ad
             )

  EScatterChain _ combExp defaultsExp phases -> do
    -- Lower the initial buffer once; all phases write into the same
    -- allocation.  Unless the defaults allocate a fresh buffer,
    -- 'lowerScatterTarget' gives the chain a copy, so every phase's streams
    -- keep reading the pre-chain array and need no snapshot.
    (sd, ad) <- lowerScatterTarget lowerExp defaultsExp
    phaseStmts <- forM phases $ \(ScatterPhase idxArrExp valsExp mGuardExp) -> do
      n <- freshCVar "n"
      i <- freshIterVar "i"
      val <- freshCVar "val"
      oldVal <- freshCVar "old"
      newVal <- freshCVar "new"
      idx <- freshCVar "idx"
      combStmts <- inlineScatterCombine ad combExp val oldVal newVal
      case (idxArrExp, valsExp) of
        -- Fast path: idx and vals are both generates — inline their bodies
        -- directly into the scatter loop, avoiding intermediate array allocation.
        (EGenerate _ shpExp routeFn, EGenerate _ _ valFnExp) -> do
          (sshp, ashp) <- lowerExp shpExp
          shp1D <- is1DShapeM shpExp
          case mGuardExp of
            -- Unguarded: inline route + val only.
            Nothing ->
              if shp1D
                then do
                  routeStmts <- inlineArrayFn1D routeFn i idx
                  valStmts   <- inlineArrayFn1D valFnExp i val
                  (hoistedCalls, kernelStmts) <-
                    hoistZeroArgValueProcCalls (routeStmts ++ valStmts)
                  pure ( sshp ++ hoistedCalls
                       ++ [ SAssign n (RShapeSize ashp)
                          , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                              ( kernelStmts ++
                                scatterCombineWrite ad (AVar idx) oldVal newVal combStmts
                              )
                          ]
                       )
                else do
                  ndIdx <- freshCVar "nd"
                  registerCType ndIdx CTTuple
                  noteDenseLinearIndex ndIdx i
                  routeStmts <- inlineArrayFn routeFn ndIdx idx
                  valStmts   <- inlineArrayFn valFnExp ndIdx val
                  (hoistedCalls, kernelStmts) <-
                    hoistZeroArgValueProcCalls (routeStmts ++ valStmts)
                  pure ( sshp ++ hoistedCalls
                       ++ [ SAssign n (RShapeSize ashp)
                          , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                              ( [ SAssign ndIdx (RFlatToNd (AVar i) ashp)
                                ] ++ kernelStmts ++
                                scatterCombineWrite ad (AVar idx) oldVal newVal combStmts
                              )
                          ]
                       )
            -- Guarded where guard is also a generate: inline all three.
            Just (EGenerate _ _ guardFnExp) -> do
              guardVal <- freshCVar "guard"
              if shp1D
                then do
                  routeStmts  <- inlineArrayFn1D routeFn i idx
                  valStmts    <- inlineArrayFn1D valFnExp i val
                  guardStmts  <- inlineArrayFn1D guardFnExp i guardVal
                  (hoistedCalls, kernelStmts) <-
                    hoistZeroArgValueProcCalls (routeStmts ++ valStmts ++ guardStmts)
                  pure ( sshp ++ hoistedCalls
                       ++ [ SAssign n (RShapeSize ashp)
                          , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                              ( kernelStmts ++
                                [ SIf (AVar guardVal)
                                    (scatterCombineWrite ad (AVar idx) oldVal newVal combStmts)
                                    []
                                ]
                              )
                          ]
                       )
                else do
                  ndIdx <- freshCVar "nd"
                  registerCType ndIdx CTTuple
                  noteDenseLinearIndex ndIdx i
                  routeStmts  <- inlineArrayFn routeFn ndIdx idx
                  valStmts    <- inlineArrayFn valFnExp ndIdx val
                  guardStmts  <- inlineArrayFn guardFnExp ndIdx guardVal
                  (hoistedCalls, kernelStmts) <-
                    hoistZeroArgValueProcCalls (routeStmts ++ valStmts ++ guardStmts)
                  pure ( sshp ++ hoistedCalls
                       ++ [ SAssign n (RShapeSize ashp)
                          , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                              ( [ SAssign ndIdx (RFlatToNd (AVar i) ashp)
                                ] ++ kernelStmts ++
                                [ SIf (AVar guardVal)
                                    (scatterCombineWrite ad (AVar idx) oldVal newVal combStmts)
                                    []
                                ]
                              )
                          ]
                       )
            -- Guarded but guard is not a generate: inline route+val, materialize guard.
            Just guardArrExp -> do
              (sg, ag) <- lowerExp guardArrExp
              guardVal <- freshCVar "guard"
              if shp1D
                then do
                  routeStmts <- inlineArrayFn1D routeFn i idx
                  valStmts   <- inlineArrayFn1D valFnExp i val
                  (hoistedCalls, kernelStmts) <-
                    hoistZeroArgValueProcCalls (routeStmts ++ valStmts)
                  pure ( sshp ++ sg ++ hoistedCalls
                       ++ [ SAssign n (RShapeSize ashp)
                          , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                              ( kernelStmts ++
                                [ SAssign guardVal (RArrayLoad ag (AVar i))
                                , SIf (AVar guardVal)
                                    (scatterCombineWrite ad (AVar idx) oldVal newVal combStmts)
                                    []
                                ]
                              )
                          ]
                       )
                else do
                  ndIdx <- freshCVar "nd"
                  registerCType ndIdx CTTuple
                  noteDenseLinearIndex ndIdx i
                  routeStmts <- inlineArrayFn routeFn ndIdx idx
                  valStmts   <- inlineArrayFn valFnExp ndIdx val
                  (hoistedCalls, kernelStmts) <-
                    hoistZeroArgValueProcCalls (routeStmts ++ valStmts)
                  pure ( sshp ++ sg ++ hoistedCalls
                       ++ [ SAssign n (RShapeSize ashp)
                          , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                              ( [ SAssign ndIdx (RFlatToNd (AVar i) ashp)
                                ] ++ kernelStmts ++
                                [ SAssign guardVal (RArrayLoad ag (AVar i))
                                , SIf (AVar guardVal)
                                    (scatterCombineWrite ad (AVar idx) oldVal newVal combStmts)
                                    []
                                ]
                              )
                          ]
                       )
        -- Slow path: materialize index and value arrays, then read from them.
        _ -> do
          (si, ai) <- lowerExp idxArrExp
          (sv, av) <- lowerExp valsExp
          shp <- freshCVar "shp"
          case mGuardExp of
            Nothing ->
              pure ( si ++ sv
                   ++ [ SAssign shp (RArrayShape ai)
                      , SAssign n (RShapeSize (AVar shp))
                      , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                          ( [ SAssign idx (RArrayLoad ai (AVar i))
                            , SAssign val (RArrayLoad av (AVar i))
                            ] ++ scatterCombineWrite ad (AVar idx) oldVal newVal combStmts
                          )
                      ]
                   )
            Just guardArrExp -> do
              (sg, ag) <- lowerExp guardArrExp
              guardVal <- freshCVar "guard"
              pure ( si ++ sv ++ sg
                   ++ [ SAssign shp (RArrayShape ai)
                      , SAssign n (RShapeSize (AVar shp))
                      , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                          ( [ SAssign guardVal (RArrayLoad ag (AVar i))
                            , SIf (AVar guardVal)
                                ( [ SAssign idx (RArrayLoad ai (AVar i))
                                  , SAssign val (RArrayLoad av (AVar i))
                                  ] ++ scatterCombineWrite ad (AVar idx) oldVal newVal combStmts
                                )
                                []
                            ]
                          )
                      ]
                   )
    pure (sd ++ concat phaseStmts, ad)

  -- Unordered phases.  When the combine is an addition, phases over the same
  -- shape share one loop whose body runs every phase's update for its index;
  -- the parallelizer handles a loop of several additive updates.  Any other
  -- combine gets one loop per phase.
  EScatterPar _ combExp defaultsExp phases -> do
    mOp <- combineOperator combExp
    let additive = maybe False ((`elem` [CAdd, CAddF]) . lowerBinOp) mOp
        groups = if additive then groupPhasesByShape phases else map pure phases
    (sd, ad) <- lowerScatterTarget lowerExp defaultsExp
    groupStmts <- forPhasesBackward groups $ \written later grp ->
      lowerPhaseGroup sd ad combExp written later grp
    pure (sd ++ concat groupStmts, ad)

  EScatterGen _ combExp defaultsExp phases -> do
    -- Each phase iterates over its own shape σ and inlines the generator
    -- bodies for index, value, and (optionally) guard directly into the loop;
    -- all phases write into the single buffer initialised from defaults.
    -- Mirrors the per-phase structure of EScatterChain combined with the
    -- inline-generator structure of EScatterGenerate.
    (sd, ad) <- lowerScatterTarget lowerExp defaultsExp
    -- A phase's streams are evaluated in the outer environment.  Once an
    -- earlier phase has written the target, a read of the defaults is no read
    -- of the target ('targetAliasesWith').  And a defaults variable that a
    -- later phase reads stays live past the @own@, which therefore copies, so
    -- an earlier phase can read that variable directly instead of a snapshot.
    -- The phases are lowered last to first to know what the later ones read.
    phaseStmts <- forPhasesBackward phases $ \written later (ScatterGenPhase shpExp idxFnExp valFnExp mGuardFnExp) -> do
      (sshp, ashp) <- lowerExp shpExp
      shp1D <- is1DShapeM shpExp
      n <- freshCVar "n"
      i <- freshIterVar "i"
      val <- freshCVar "val"
      oldVal <- freshCVar "old"
      newVal <- freshCVar "new"
      idx <- freshCVar "idx"
      combStmts <- inlineScatterCombine ad combExp val oldVal newVal
      -- The guard is part of the stream block that is hoisted and privatized
      -- with the index and value; only its atom gates the accumulation.
      let accumStmts = scatterCombineWrite ad (AVar idx) oldVal newVal combStmts
          loopBody kernelStmts mGuardAtom =
            case mGuardAtom of
              Nothing    -> kernelStmts ++ accumStmts
              Just gAtom -> kernelStmts ++ [ SIf gAtom accumStmts [] ]
      if shp1D
        then do
          routeStmts <- inlineArrayFn1D idxFnExp i idx
          valStmts <- inlineArrayFn1D valFnExp i val
          (guardStmts, mGuardAtom) <- case mGuardFnExp of
            Nothing -> pure ([], Nothing)
            Just guardFnExp -> do
              guardVal <- freshCVar "guard"
              gs <- inlineArrayFn1D guardFnExp i guardVal
              pure (gs, Just (AVar guardVal))
          (hoistedCalls, kernelStmts0) <-
            hoistZeroArgValueProcCallsWith sd (routeStmts ++ valStmts ++ guardStmts)
          (kernelGroups, snapSetup) <- privatizePhaseStreams written later ad (sd ++ hoistedCalls) [kernelStmts0]
          let kernelStmts = concat kernelGroups
          pure ( sshp
               ++ hoistedCalls
               ++ snapSetup
               ++ [ SAssign n (RShapeSize ashp)
                  , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                      (loopBody kernelStmts mGuardAtom)
                  ]
               )
        else do
          ndIdx <- freshCVar "nd"
          registerCType ndIdx CTTuple
          noteDenseLinearIndex ndIdx i
          routeStmts <- inlineArrayFn idxFnExp ndIdx idx
          valStmts <- inlineArrayFn valFnExp ndIdx val
          (guardStmts, mGuardAtom) <- case mGuardFnExp of
            Nothing -> pure ([], Nothing)
            Just guardFnExp -> do
              guardVal <- freshCVar "guard"
              gs <- inlineArrayFn guardFnExp ndIdx guardVal
              pure (gs, Just (AVar guardVal))
          (hoistedCalls, kernelStmts0) <-
            hoistZeroArgValueProcCallsWith sd (routeStmts ++ valStmts ++ guardStmts)
          (kernelGroups, snapSetup) <- privatizePhaseStreams written later ad (sd ++ hoistedCalls) [kernelStmts0]
          let kernelStmts = concat kernelGroups
          pure ( sshp
               ++ hoistedCalls
               ++ snapSetup
               ++ [ SAssign n (RShapeSize ashp)
                  , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain [])
                      ( SAssign ndIdx (RFlatToNd (AVar i) ashp)
                          : loopBody kernelStmts mGuardAtom
                      )
                  ]
               )
    pure (sd ++ concat phaseStmts, ad)

  EGather _ idxArrExp srcArrExp -> do
    (sidx, aidx) <- lowerExp idxArrExp
    (ssrc, asrc) <- lowerExp srcArrExp
    idxTy <- ctypeOfAtom aidx
    idxShp <- freshCVar "shp"
    srcShp <- freshCVar "srcShp"
    arr    <- freshCVar "arr"
    n      <- freshCVar "n"
    i      <- freshIterVar "i"
    ndIdx  <- freshCVar "ndIdx"
    flat   <- freshCVar "flat"
    val    <- freshCVar "val"
    noteReadOnlyAtom aidx
    noteReadOnlyAtom asrc
    markArrayFreshWriteOnce arr
    noteDenseReadAtom aidx
    noteIndirectReadAtom asrc
    markContiguousWriteArray arr
    let scalarRoutes =
          case idxTy of
            CTArray CTInt64 -> True
            _ -> False
    pure ( sidx ++ ssrc
         ++ [ SAssign idxShp (RArrayShape aidx)
            , SAssign srcShp (RArrayShape asrc)
            , SAssign arr    (RArrayAlloc (AVar idxShp))
            , SAssign n      (RShapeSize (AVar idxShp))
            , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopMap [])
                ( [ SAssign ndIdx (RArrayLoad aidx (AVar i)) ]
                  ++ (if scalarRoutes
                        then [SAssign flat (RAtom (AVar ndIdx))]
                        else [SAssign flat (RNdToFlat (AVar ndIdx) (AVar srcShp))])
                  ++ [ SAssign val (RArrayLoad asrc (AVar flat))
                     , SArrayWrite (AVar arr) (AVar i) (AVar val)
                     ]
                )
            ]
         , AVar arr
         )

  EReadArray _ shapeExp fileExp -> do
    (ss, as') <- lowerExp shapeExp
    (sf, af) <- lowerExp fileExp
    t <- freshCVar "t"
    pure (ss ++ sf ++ [SAssign t (RCall "hyd_read_array_csv" [af, as'])], AVar t)

  EReadArrayFloat _ shapeExp fileExp -> do
    (ss, as') <- lowerExp shapeExp
    (sf, af) <- lowerExp fileExp
    t <- freshCVar "t"
    pure (ss ++ sf ++ [SAssign t (RCall "hyd_read_float_array_csv" [af, as'])], AVar t)

  EWriteArray _ arrExp pathExp -> do
    (sa, aa) <- lowerExp arrExp
    (sp, ap) <- lowerExp pathExp
    pure (sa ++ sp ++ [SAssign (BS.pack "_discarded") (RCall "hyd_write_array_csv" [aa, ap])], AUnit)

  EWriteArrayFloat _ arrExp pathExp -> do
    (sa, aa) <- lowerExp arrExp
    (sp, ap) <- lowerExp pathExp
    pure (sa ++ sp ++ [SAssign (BS.pack "_discarded") (RCall "hyd_write_array_csv_float" [aa, ap])], AUnit)

  EGetEnvInt _ v -> do
    (sv, av) <- lowerExp v
    t <- freshCVar "t"
    pure (sv ++ [SAssign t (RCall "getenv_int" [av])], AVar t)

  EGetEnvString _ v -> do
    (sv, av) <- lowerExp v
    t <- freshCVar "t"
    pure (sv ++ [SAssign t (RCall "getenv_string" [av])], AVar t)

  EStencil _ bnd fnExp arrExp -> do
    (sa, aa) <- lowerExp arrExp
    (sDef, maDef) <- case bnd of
      BConst defExp -> do (s, a) <- lowerExp defExp; pure (s, Just a)
      _             -> pure ([], Nothing)
    mLambda <- extractStencilFn fnExp
    let (accVar, bodyExp) = case mLambda of
          Just r  -> r
          Nothing -> error "EStencil: expected a single-parameter lambda function"
    let rank = detectStencilRank accVar bodyExp
    (bodyExp', accCalls) <- substituteAccCalls accVar rank bodyExp
    shp    <- freshCVar "shp"
    outArr <- freshCVar "arr"
    let mConstAccesses =
          if canSplitStencilBoundary bnd
            then traverse constStencilAccess accCalls
            else Nothing
    case (rank, mConstAccesses) of
      (1, Just constAccesses) -> do
        n <- freshCVar "n"
        splitLoops <-
          lowerSplitStencil1D
            aa
            (AVar shp)
            (AVar outArr)
            (AVar n)
            bnd
            maDef
            bodyExp'
            accCalls
            constAccesses
        pure
          ( sa ++ sDef
          ++ [ SAssign shp    (RArrayShape aa)
             , SAssign outArr (RArrayAlloc (AVar shp))
             , SAssign n      (RShapeSize (AVar shp))
             ]
          ++ splitLoops
          , AVar outArr
          )
      (2, Just constAccesses) -> do
        n0 <- freshCVar "n0"
        n1 <- freshCVar "n1"
        splitLoops <-
          lowerSplitStencil2D
            aa
            (AVar shp)
            (AVar outArr)
            (AVar n0)
            (AVar n1)
            bnd
            maDef
            bodyExp'
            accCalls
            constAccesses
        pure
          ( sa ++ sDef
          ++ [ SAssign shp    (RArrayShape aa)
             , SAssign outArr (RArrayAlloc (AVar shp))
             , SAssign n0     (RProj 0 (AVar shp))
             , SAssign n1     (RProj 1 (AVar shp))
             ]
          ++ splitLoops
          , AVar outArr
          )
      (3, Just constAccesses) -> do
        n0 <- freshCVar "n0"
        n1 <- freshCVar "n1"
        n2 <- freshCVar "n2"
        splitLoops <-
          lowerSplitStencil3D
            aa
            (AVar shp)
            (AVar outArr)
            (AVar n0)
            (AVar n1)
            (AVar n2)
            bnd
            maDef
            bodyExp'
            accCalls
            constAccesses
        pure
          ( sa ++ sDef
          ++ [ SAssign shp    (RArrayShape aa)
             , SAssign outArr (RArrayAlloc (AVar shp))
             , SAssign n0     (RProj 0 (AVar shp))
             , SAssign n1     (RProj 1 (AVar shp))
             , SAssign n2     (RProj 2 (AVar shp))
             ]
          ++ splitLoops
          , AVar outArr
          )
      _ -> do
        n <- freshCVar "n"
        i <- freshIterVar "i"
        (preLoopStmts, idxVars, dimVars) <- case rank of
          2 -> do
            n0   <- freshCVar "n0"
            n1   <- freshCVar "n1"
            i0   <- freshCVar "i0"
            i1   <- freshCVar "i1"
            itmp <- freshCVar "itmp"
            let stmts = [ SAssign n0   (RProj 0 (AVar shp))
                        , SAssign n1   (RProj 1 (AVar shp))
                        , SAssign i0   (RBinOp CDiv (AVar i) (AVar n1))
                        , SAssign itmp (RBinOp CMul (AVar i0) (AVar n1))
                        , SAssign i1   (RBinOp CSub (AVar i) (AVar itmp))
                        ]
            pure (stmts, [i0, i1], [n0, n1])
          3 -> do
            n0 <- freshCVar "n0"
            n1 <- freshCVar "n1"
            n2 <- freshCVar "n2"
            ndIdx <- freshCVar "nd_idx"
            i0 <- freshCVar "i0"
            i1 <- freshCVar "i1"
            i2 <- freshCVar "i2"
            registerCType ndIdx CTTuple
            let stmts =
                  [ SAssign n0 (RProj 0 (AVar shp))
                  , SAssign n1 (RProj 1 (AVar shp))
                  , SAssign n2 (RProj 2 (AVar shp))
                  , SAssign ndIdx (RFlatToNd (AVar i) (AVar shp))
                  , SAssign i0 (RProj 0 (AVar ndIdx))
                  , SAssign i1 (RProj 1 (AVar ndIdx))
                  , SAssign i2 (RProj 2 (AVar ndIdx))
                  ]
            pure (stmts, [i0, i1, i2], [n0, n1, n2])
          _ -> pure ([], [i], [n])
        bndStmtss <- mapM
          (genBndStmts aa (map AVar idxVars) (map AVar dimVars) bnd maDef)
          accCalls
        (sb, ab) <- lowerExp bodyExp'
        let loopBody = preLoopStmts
                    ++ concat bndStmtss
                    ++ sb
                    ++ [SArrayWrite (AVar outArr) (AVar i) ab]
        pure ( sa ++ sDef
            ++ [ SAssign shp    (RArrayShape aa)
               , SAssign outArr (RArrayAlloc (AVar shp))
               , SAssign n      (RShapeSize (AVar shp))
               , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain []) loopBody
               ]
             , AVar outArr
             )

-- | Extract the accessor variable name and body from a stencil function expression.
-- Handles both inline lambdas and named functions registered in the environment.
type StencilConstAccess = ([Integer], CVar)

canSplitStencilBoundary :: BoundaryCondition a -> Bool
canSplitStencilBoundary bnd = case bnd of
  BClamp   -> True
  BConst _ -> True
  _        -> False

constStencilAccess :: ([Exp Range], CVar) -> Maybe StencilConstAccess
constStencilAccess (offsetExprs, resultVar) = do
  offsets <- mapM staticIntExp offsetExprs
  pure (offsets, resultVar)

staticIntExp :: Exp Range -> Maybe Integer
staticIntExp expr = case expr of
  EInt _ n -> Just n
  ENeg _ e -> negate <$> staticIntExp e
  EBinOp _ lhs op rhs -> do
    x <- staticIntExp lhs
    y <- staticIntExp rhs
    case op of
      Plus _   -> Just (x + y)
      Minus _  -> Just (x - y)
      Times _  -> Just (x * y)
      Divide _ | y /= 0 -> Just (x `quot` y)
      Mod _    | y /= 0 -> Just (x `rem` y)
      _ -> Nothing
  _ ->
    Nothing

stencilFootprint :: Int -> [StencilConstAccess] -> Maybe [(Integer, Integer)]
stencilFootprint rank accesses
  | all (\(offsets, _) -> length offsets == rank) accesses =
      Just [footprintForDim dim | dim <- [0 .. rank - 1]]
  | otherwise =
      Nothing
  where
    footprintForDim dim =
      let dimOffsets = [offsets !! dim | (offsets, _) <- accesses]
          lo = minimum (0 : dimOffsets)
          hi = maximum (0 : dimOffsets)
      in (max 0 (negate lo), max 0 hi)

shiftIndexAtom :: Atom -> Atom -> LowerM ([Stmt], Atom)
shiftIndexAtom base (AInt 0) = pure ([], base)
shiftIndexAtom base off = do
  shifted <- freshCVar "idx"
  pure ([SAssign shifted (RBinOp CAdd base off)], AVar shifted)

data StencilDimSegmentKind
  = SegInterior
  | SegLeft Integer
  | SegRight Integer
  | SegExact Integer Integer
  deriving (Eq, Show)

data StencilDimSegment = StencilDimSegment
  { sdsPrelude :: [Stmt]
  , sdsBound   :: IndexExpr
  , sdsOffset  :: Atom
  , sdsKind    :: StencilDimSegmentKind
  }

buildStencilCaseChain :: [([Stmt], Atom, [Stmt])] -> [Stmt] -> [Stmt]
buildStencilCaseChain [] fallback = fallback
buildStencilCaseChain ((prelude, cond, body) : rest) fallback =
  prelude ++ [SIf cond body (buildStencilCaseChain rest fallback)]

genericStencilSegments1D :: Atom -> Integer -> Integer -> LowerM [StencilDimSegment]
genericStencilSegments1D nAtom leftPad rightPad = do
  rightSegs <- mapM mkRightSeg [0 .. rightPad - 1]
  let leftSegs =
        [ StencilDimSegment [] (IConst 1) (AInt k) (SegLeft k)
        | k <- [0 .. leftPad - 1]
        ]
      interiorSeg =
        StencilDimSegment
          []
          (IAdd (atomToIndexExpr nAtom) (IConst (negate (leftPad + rightPad))))
          (AInt leftPad)
          SegInterior
  pure (interiorSeg : leftSegs ++ rightSegs)
  where
    mkRightSeg k = do
      start <- freshCVar "bd_start"
      pure $
        StencilDimSegment
          [SAssign start (RBinOp CAdd nAtom (AInt (k - rightPad)))]
          (IConst 1)
          (AVar start)
          (SegRight k)

exactStencilSegments1D :: Integer -> [StencilDimSegment]
exactStencilSegments1D size =
  [ StencilDimSegment [] (IConst 1) (AInt ix) (SegExact size ix)
  | ix <- [0 .. size - 1]
  ]

-- | Record stencil footprint facts for the iterators of a stencil-interior
-- loop.  The facts key the per-dimension @(backwardRadius, forwardRadius)@ by
-- iterator variable so downstream passes (temporal skewing) can read the
-- legal skew coefficient off the footprint without dependence analysis.
recordStencilFacts :: [CVar] -> [StencilConstAccess] -> LowerM ()
recordStencilFacts iters constAccesses =
  case stencilFootprint (length iters) constAccesses of
    Just pads ->
      modify' $ \s -> s
        { lsStencilFacts =
            foldr
              (\(iter, (back, fwd)) -> M.insert iter (StencilFact back fwd))
              (lsStencilFacts s)
              (zip iters pads)
        }
    Nothing -> pure ()

mkStencilLoop1D :: IndexExpr -> Atom -> (Atom -> LowerM [Stmt]) -> LowerM Stmt
mkStencilLoop1D bound offset buildBody = do
  i <- freshIterVar "i"
  (shiftStmts, idxAtom) <- shiftIndexAtom (AVar i) offset
  body <- buildBody idxAtom
  pure $ SLoop (LoopSpec [i] [bound] Serial Nothing LoopMap []) (shiftStmts ++ body)

mkStencilLoop2D
  :: IndexExpr
  -> IndexExpr
  -> Atom
  -> Atom
  -> (Atom -> Atom -> LowerM [Stmt])
  -> LowerM Stmt
mkStencilLoop2D rowBound colBound rowOffset colOffset buildBody = do
  i <- freshIterVar "i"
  j <- freshIterVar "j"
  (rowShiftStmts, rowAtom) <- shiftIndexAtom (AVar i) rowOffset
  (colShiftStmts, colAtom) <- shiftIndexAtom (AVar j) colOffset
  body <- buildBody rowAtom colAtom
  pure $
    SLoop
      (LoopSpec [i, j] [rowBound, colBound] Serial Nothing LoopMap [])
      (rowShiftStmts ++ colShiftStmts ++ body)

mkStencilLoop3D
  :: IndexExpr
  -> IndexExpr
  -> IndexExpr
  -> Atom
  -> Atom
  -> Atom
  -> (Atom -> Atom -> Atom -> LowerM [Stmt])
  -> LowerM Stmt
mkStencilLoop3D depthBound rowBound colBound depthOffset rowOffset colOffset buildBody = do
  i <- freshIterVar "i"
  j <- freshIterVar "j"
  k <- freshIterVar "k"
  (depthShiftStmts, depthAtom) <- shiftIndexAtom (AVar i) depthOffset
  (rowShiftStmts, rowAtom) <- shiftIndexAtom (AVar j) rowOffset
  (colShiftStmts, colAtom) <- shiftIndexAtom (AVar k) colOffset
  body <- buildBody depthAtom rowAtom colAtom
  pure $
    SLoop
      (LoopSpec [i, j, k] [depthBound, rowBound, colBound] Serial Nothing LoopMap [])
      (depthShiftStmts ++ rowShiftStmts ++ colShiftStmts ++ body)

buildFlatIndex2D :: Atom -> Atom -> Atom -> LowerM ([Stmt], Atom)
buildFlatIndex2D shapeAtom rowAtom colAtom = do
  idx <- freshCVar "idx"
  flat <- freshCVar "flat"
  registerCType idx CTTuple
  pure
    ( [ SAssign idx (RTuple [rowAtom, colAtom])
      , SAssign flat (RNdToFlat (AVar idx) shapeAtom)
      ]
    , AVar flat
    )

buildFlatIndex3DTuple :: Atom -> Atom -> Atom -> Atom -> LowerM ([Stmt], Atom)
buildFlatIndex3DTuple shapeAtom depthAtom rowAtom colAtom = do
  idx <- freshCVar "idx"
  flat <- freshCVar "flat"
  registerCType idx CTTuple
  pure
    ( [ SAssign idx (RTuple [depthAtom, rowAtom, colAtom])
      , SAssign flat (RNdToFlat (AVar idx) shapeAtom)
      ]
    , AVar flat
    )

specializeClampIndex1D
  :: Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Integer
  -> LowerM ([Stmt], Atom)
specializeClampIndex1D nMinus1Atom rightPad segKind idxAtom offset =
  case segKind of
    SegInterior ->
      shiftIndexAtom idxAtom (AInt offset)
    SegLeft k
      | k + offset < 0 ->
          pure ([], AInt 0)
      | otherwise ->
          shiftIndexAtom idxAtom (AInt offset)
    SegRight k
      | offset >= rightPad - k ->
          pure ([], nMinus1Atom)
      | otherwise ->
          shiftIndexAtom idxAtom (AInt offset)
    SegExact size ix
      | ix + offset < 0 ->
          pure ([], AInt 0)
      | ix + offset >= size ->
          pure ([], AInt (size - 1))
      | otherwise ->
          shiftIndexAtom idxAtom (AInt offset)

specializeConstIndex1D
  :: Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Integer
  -> LowerM (Maybe ([Stmt], Atom))
specializeConstIndex1D rightPad segKind idxAtom offset =
  case segKind of
    SegInterior ->
      Just <$> shiftIndexAtom idxAtom (AInt offset)
    SegLeft k
      | k + offset < 0 ->
          pure Nothing
      | otherwise ->
          Just <$> shiftIndexAtom idxAtom (AInt offset)
    SegRight k
      | offset >= rightPad - k ->
          pure Nothing
      | otherwise ->
          Just <$> shiftIndexAtom idxAtom (AInt offset)
    SegExact size ix
      | ix + offset < 0 || ix + offset >= size ->
          pure Nothing
      | otherwise ->
          Just <$> shiftIndexAtom idxAtom (AInt offset)

genSpecializedStencilLoad1D
  :: Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> StencilConstAccess
  -> LowerM [Stmt]
genSpecializedStencilLoad1D arrAtom bnd maDef nMinus1Atom rightPad segKind idxAtom ([offset], resultVar) =
  case bnd of
    BClamp -> do
      (loadStmts, loadIdx) <- specializeClampIndex1D nMinus1Atom rightPad segKind idxAtom offset
      pure (loadStmts ++ [SAssign resultVar (RArrayLoad arrAtom loadIdx)])
    BConst _ -> do
      let defAtom = fromMaybe (AInt 0) maDef
      mLoad <- specializeConstIndex1D rightPad segKind idxAtom offset
      pure $
        case mLoad of
          Just (loadStmts, loadIdx) ->
            loadStmts ++ [SAssign resultVar (RArrayLoad arrAtom loadIdx)]
          Nothing ->
            [SAssign resultVar (RAtom defAtom)]
    _ ->
      error "genSpecializedStencilLoad1D: unsupported boundary"
genSpecializedStencilLoad1D _ _ _ _ _ _ _ _ =
  error "genSpecializedStencilLoad1D: expected rank-1 constant offsets"

genSpecializedStencilLoad2D
  :: Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> StencilConstAccess
  -> LowerM [Stmt]
genSpecializedStencilLoad2D
  arrAtom
  shapeAtom
  bnd
  maDef
  rowMinus1Atom
  bottomPad
  rowKind
  rowAtom
  colMinus1Atom
  rightPad
  colKind
  colAtom
  ([rowOffset, colOffset], resultVar) =
    case bnd of
      BClamp -> do
        (rowStmts, rowIdx) <- specializeClampIndex1D rowMinus1Atom bottomPad rowKind rowAtom rowOffset
        (colStmts, colIdx) <- specializeClampIndex1D colMinus1Atom rightPad colKind colAtom colOffset
        (flatStmts, flatIdx) <- buildFlatIndex2D shapeAtom rowIdx colIdx
        pure (rowStmts ++ colStmts ++ flatStmts ++ [SAssign resultVar (RArrayLoad arrAtom flatIdx)])
      BConst _ -> do
        let defAtom = fromMaybe (AInt 0) maDef
        mRow <- specializeConstIndex1D bottomPad rowKind rowAtom rowOffset
        mCol <- specializeConstIndex1D rightPad colKind colAtom colOffset
        case (mRow, mCol) of
          (Just (rowStmts, rowIdx), Just (colStmts, colIdx)) -> do
            (flatStmts, flatIdx) <- buildFlatIndex2D shapeAtom rowIdx colIdx
            pure (rowStmts ++ colStmts ++ flatStmts ++ [SAssign resultVar (RArrayLoad arrAtom flatIdx)])
          _ ->
            pure [SAssign resultVar (RAtom defAtom)]
      _ ->
        error "genSpecializedStencilLoad2D: unsupported boundary"
genSpecializedStencilLoad2D _ _ _ _ _ _ _ _ _ _ _ _ _ =
  error "genSpecializedStencilLoad2D: expected rank-2 constant offsets"

genSpecializedStencilLoad3D
  :: Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> StencilConstAccess
  -> LowerM [Stmt]
genSpecializedStencilLoad3D
  arrAtom
  shapeAtom
  bnd
  maDef
  depthMinus1Atom
  backPad
  depthKind
  depthAtom
  rowMinus1Atom
  bottomPad
  rowKind
  rowAtom
  colMinus1Atom
  rightPad
  colKind
  colAtom
  ([depthOffset, rowOffset, colOffset], resultVar) =
    case bnd of
      BClamp -> do
        (depthStmts, depthIdx) <- specializeClampIndex1D depthMinus1Atom backPad depthKind depthAtom depthOffset
        (rowStmts, rowIdx) <- specializeClampIndex1D rowMinus1Atom bottomPad rowKind rowAtom rowOffset
        (colStmts, colIdx) <- specializeClampIndex1D colMinus1Atom rightPad colKind colAtom colOffset
        (flatStmts, flatIdx) <- buildFlatIndex3DTuple shapeAtom depthIdx rowIdx colIdx
        pure (depthStmts ++ rowStmts ++ colStmts ++ flatStmts ++ [SAssign resultVar (RArrayLoad arrAtom flatIdx)])
      BConst _ -> do
        let defAtom = fromMaybe (AInt 0) maDef
        mDepth <- specializeConstIndex1D backPad depthKind depthAtom depthOffset
        mRow <- specializeConstIndex1D bottomPad rowKind rowAtom rowOffset
        mCol <- specializeConstIndex1D rightPad colKind colAtom colOffset
        case (mDepth, mRow, mCol) of
          (Just (depthStmts, depthIdx), Just (rowStmts, rowIdx), Just (colStmts, colIdx)) -> do
            (flatStmts, flatIdx) <- buildFlatIndex3DTuple shapeAtom depthIdx rowIdx colIdx
            pure (depthStmts ++ rowStmts ++ colStmts ++ flatStmts ++ [SAssign resultVar (RArrayLoad arrAtom flatIdx)])
          _ ->
            pure [SAssign resultVar (RAtom defAtom)]
      _ ->
        error "genSpecializedStencilLoad3D: unsupported boundary"
genSpecializedStencilLoad3D _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ =
  error "genSpecializedStencilLoad3D: expected rank-3 constant offsets"

buildSpecializedStencilBody1D
  :: Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Exp Range
  -> [StencilConstAccess]
  -> LowerM [Stmt]
buildSpecializedStencilBody1D arrAtom outAtom bnd maDef nMinus1Atom rightPad segKind idxAtom bodyExp constAccesses = do
  loadStmtss <-
    mapM
      (genSpecializedStencilLoad1D arrAtom bnd maDef nMinus1Atom rightPad segKind idxAtom)
      constAccesses
  (bodyStmts, resultAtom) <- lowerExp bodyExp
  pure (concat loadStmtss ++ bodyStmts ++ [SArrayWrite outAtom idxAtom resultAtom])

buildSpecializedStencilBody2D
  :: Atom
  -> Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Exp Range
  -> [StencilConstAccess]
  -> LowerM [Stmt]
buildSpecializedStencilBody2D
  arrAtom
  shapeAtom
  outAtom
  bnd
  maDef
  rowMinus1Atom
  bottomPad
  rowKind
  rowAtom
  colMinus1Atom
  rightPad
  colKind
  colAtom
  bodyExp
  constAccesses = do
    loadStmtss <-
      mapM
        ( genSpecializedStencilLoad2D
            arrAtom
            shapeAtom
            bnd
            maDef
            rowMinus1Atom
            bottomPad
            rowKind
            rowAtom
            colMinus1Atom
            rightPad
            colKind
            colAtom
        )
        constAccesses
    (bodyStmts, resultAtom) <- lowerExp bodyExp
    (flatStmts, flatIdx) <- buildFlatIndex2D shapeAtom rowAtom colAtom
    pure (concat loadStmtss ++ bodyStmts ++ flatStmts ++ [SArrayWrite outAtom flatIdx resultAtom])

buildSpecializedStencilBody3D
  :: Atom
  -> Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Atom
  -> Integer
  -> StencilDimSegmentKind
  -> Atom
  -> Exp Range
  -> [StencilConstAccess]
  -> LowerM [Stmt]
buildSpecializedStencilBody3D
  arrAtom
  shapeAtom
  outAtom
  bnd
  maDef
  depthMinus1Atom
  backPad
  depthKind
  depthAtom
  rowMinus1Atom
  bottomPad
  rowKind
  rowAtom
  colMinus1Atom
  rightPad
  colKind
  colAtom
  bodyExp
  constAccesses = do
    loadStmtss <-
      mapM
        ( genSpecializedStencilLoad3D
            arrAtom
            shapeAtom
            bnd
            maDef
            depthMinus1Atom
            backPad
            depthKind
            depthAtom
            rowMinus1Atom
            bottomPad
            rowKind
            rowAtom
            colMinus1Atom
            rightPad
            colKind
            colAtom
        )
        constAccesses
    (bodyStmts, resultAtom) <- lowerExp bodyExp
    (flatStmts, flatIdx) <- buildFlatIndex3DTuple shapeAtom depthAtom rowAtom colAtom
    pure (concat loadStmtss ++ bodyStmts ++ flatStmts ++ [SArrayWrite outAtom flatIdx resultAtom])

emitStencilLoops1D
  :: [StencilDimSegment]
  -> Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Atom
  -> Integer
  -> Exp Range
  -> [StencilConstAccess]
  -> LowerM [Stmt]
emitStencilLoops1D segments arrAtom outAtom bnd maDef nMinus1Atom rightPad bodyExp constAccesses =
  fmap concat $
    mapM
      (\seg -> do
          loop <-
            mkStencilLoop1D (sdsBound seg) (sdsOffset seg) $
              \idxAtom ->
                buildSpecializedStencilBody1D
                  arrAtom
                  outAtom
                  bnd
                  maDef
                  nMinus1Atom
                  rightPad
                  (sdsKind seg)
                  idxAtom
                  bodyExp
                  constAccesses
          case (sdsKind seg, loop) of
            (SegInterior, SLoop spec _) ->
              recordStencilFacts (lsIters spec) constAccesses
            _ -> pure ()
          pure (sdsPrelude seg ++ [loop])
      )
      segments

emitStencilLoops2D
  :: [StencilDimSegment]
  -> [StencilDimSegment]
  -> Atom
  -> Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Atom
  -> Integer
  -> Atom
  -> Integer
  -> Exp Range
  -> [StencilConstAccess]
  -> LowerM [Stmt]
emitStencilLoops2D
  rowSegs
  colSegs
  arrAtom
  shapeAtom
  outAtom
  bnd
  maDef
  rowMinus1Atom
  bottomPad
  colMinus1Atom
  rightPad
  bodyExp
  constAccesses =
    fmap concat $
      mapM
        (\rowSeg -> fmap concat $
            mapM
              (\colSeg -> do
                  loop <-
                    mkStencilLoop2D
                      (sdsBound rowSeg)
                      (sdsBound colSeg)
                      (sdsOffset rowSeg)
                      (sdsOffset colSeg)
                      (\rowAtom colAtom ->
                          buildSpecializedStencilBody2D
                            arrAtom
                            shapeAtom
                            outAtom
                            bnd
                            maDef
                            rowMinus1Atom
                            bottomPad
                            (sdsKind rowSeg)
                            rowAtom
                            colMinus1Atom
                            rightPad
                            (sdsKind colSeg)
                            colAtom
                            bodyExp
                            constAccesses
                      )
                  case (sdsKind rowSeg, sdsKind colSeg, loop) of
                    (SegInterior, SegInterior, SLoop spec _) ->
                      recordStencilFacts (lsIters spec) constAccesses
                    _ -> pure ()
                  pure (sdsPrelude rowSeg ++ sdsPrelude colSeg ++ [loop])
              )
              colSegs
        )
        rowSegs

emitStencilLoops3D
  :: [StencilDimSegment]
  -> [StencilDimSegment]
  -> [StencilDimSegment]
  -> Atom
  -> Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Atom
  -> Integer
  -> Atom
  -> Integer
  -> Atom
  -> Integer
  -> Exp Range
  -> [StencilConstAccess]
  -> LowerM [Stmt]
emitStencilLoops3D
  depthSegs
  rowSegs
  colSegs
  arrAtom
  shapeAtom
  outAtom
  bnd
  maDef
  depthMinus1Atom
  backPad
  rowMinus1Atom
  bottomPad
  colMinus1Atom
  rightPad
  bodyExp
  constAccesses =
    fmap concat $
      mapM
        (\depthSeg -> fmap concat $
            mapM
              (\rowSeg -> fmap concat $
                  mapM
                    (\colSeg -> do
                        loop <-
                          mkStencilLoop3D
                            (sdsBound depthSeg)
                            (sdsBound rowSeg)
                            (sdsBound colSeg)
                            (sdsOffset depthSeg)
                            (sdsOffset rowSeg)
                            (sdsOffset colSeg)
                            (\depthAtom rowAtom colAtom ->
                                buildSpecializedStencilBody3D
                                  arrAtom
                                  shapeAtom
                                  outAtom
                                  bnd
                                  maDef
                                  depthMinus1Atom
                                  backPad
                                  (sdsKind depthSeg)
                                  depthAtom
                                  rowMinus1Atom
                                  bottomPad
                                  (sdsKind rowSeg)
                                  rowAtom
                                  colMinus1Atom
                                  rightPad
                                  (sdsKind colSeg)
                                  colAtom
                                  bodyExp
                                  constAccesses
                            )
                        case (sdsKind depthSeg, sdsKind rowSeg, sdsKind colSeg, loop) of
                          (SegInterior, SegInterior, SegInterior, SLoop spec _) ->
                            recordStencilFacts (lsIters spec) constAccesses
                          _ -> pure ()
                        pure (sdsPrelude depthSeg ++ sdsPrelude rowSeg ++ sdsPrelude colSeg ++ [loop])
                    )
                    colSegs
              )
              rowSegs
        )
        depthSegs

lowerSplitStencil1D
  :: Atom
  -> Atom
  -> Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Exp Range
  -> [([Exp Range], CVar)]
  -> [StencilConstAccess]
  -> LowerM [Stmt]
lowerSplitStencil1D arrAtom _shapeAtom outAtom nAtom bnd maDef bodyExp accCalls constAccesses =
  case stencilFootprint 1 constAccesses of
    Just [(leftPad, rightPad)] -> do
      let totalPad = leftPad + rightPad
      nMinus1Atom <- case (bnd, rightPad > 0) of
        (BClamp, True) -> do
          nm1 <- freshCVar "nm1"
          pure (Just (nm1, [SAssign nm1 (RBinOp CSub nAtom (AInt 1))]))
        _ ->
          pure Nothing
      largeSegs <- genericStencilSegments1D nAtom leftPad rightPad
      largeStmts <-
        emitStencilLoops1D
          largeSegs
          arrAtom
          outAtom
          bnd
          maDef
          (maybe (AInt 0) (AVar . fst) nMinus1Atom)
          rightPad
          bodyExp
          constAccesses
      if totalPad == 0
        then pure (maybe [] snd nMinus1Atom ++ largeStmts)
        else do
          largeCond <- freshCVar "bd_large"
          exactCases <-
            mapM
              (\size -> do
                  cond <- freshCVar "bd_eq"
                  exactStmts <-
                    emitStencilLoops1D
                      (exactStencilSegments1D size)
                      arrAtom
                      outAtom
                      bnd
                      maDef
                      (maybe (AInt 0) (AVar . fst) nMinus1Atom)
                      rightPad
                      bodyExp
                      constAccesses
                  pure ([SAssign cond (RBinOp CEq nAtom (AInt size))], AVar cond, exactStmts)
              )
              [0 .. totalPad - 1]
          pure $
            maybe [] snd nMinus1Atom
              ++ [ SAssign largeCond (RBinOp CGe nAtom (AInt totalPad))
                 , SIf (AVar largeCond) largeStmts (buildStencilCaseChain exactCases [])
                 ]
    _ ->
      error "lowerSplitStencil1D: expected rank-1 constant-access footprint"

lowerSplitStencil2D
  :: Atom
  -> Atom
  -> Atom
  -> Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Exp Range
  -> [([Exp Range], CVar)]
  -> [StencilConstAccess]
  -> LowerM [Stmt]
lowerSplitStencil2D arrAtom shapeAtom outAtom n0Atom n1Atom bnd maDef bodyExp accCalls constAccesses =
  case stencilFootprint 2 constAccesses of
    Just [(topPad, bottomPad), (leftPad, rightPad)] -> do
      let rowTotalPad = topPad + bottomPad
          colTotalPad = leftPad + rightPad
      mRowMinus1 <- case (bnd, bottomPad > 0) of
        (BClamp, True) -> do
          nm1 <- freshCVar "n0m1"
          pure (Just (nm1, [SAssign nm1 (RBinOp CSub n0Atom (AInt 1))]))
        _ ->
          pure Nothing
      mColMinus1 <- case (bnd, rightPad > 0) of
        (BClamp, True) -> do
          nm1 <- freshCVar "n1m1"
          pure (Just (nm1, [SAssign nm1 (RBinOp CSub n1Atom (AInt 1))]))
        _ ->
          pure Nothing
      let rowMinus1Atom = maybe (AInt 0) (AVar . fst) mRowMinus1
          colMinus1Atom = maybe (AInt 0) (AVar . fst) mColMinus1
          prelude = maybe [] snd mRowMinus1 ++ maybe [] snd mColMinus1
      let emitForRowSegs rowSegs = do
            largeColSegs <- genericStencilSegments1D n1Atom leftPad rightPad
            largeColStmts <-
              emitStencilLoops2D
                rowSegs
                largeColSegs
                arrAtom
                shapeAtom
                outAtom
                bnd
                maDef
                rowMinus1Atom
                bottomPad
                colMinus1Atom
                rightPad
                bodyExp
                constAccesses
            if colTotalPad == 0
              then pure largeColStmts
              else do
                colLarge <- freshCVar "bd_col_large"
                exactColCases <-
                  mapM
                    (\size -> do
                        cond <- freshCVar "bd_col_eq"
                        exactColStmts <-
                          emitStencilLoops2D
                            rowSegs
                            (exactStencilSegments1D size)
                            arrAtom
                            shapeAtom
                            outAtom
                            bnd
                            maDef
                            rowMinus1Atom
                            bottomPad
                            colMinus1Atom
                            rightPad
                            bodyExp
                            constAccesses
                        pure ([SAssign cond (RBinOp CEq n1Atom (AInt size))], AVar cond, exactColStmts)
                    )
                    [0 .. colTotalPad - 1]
                pure
                  [ SAssign colLarge (RBinOp CGe n1Atom (AInt colTotalPad))
                  , SIf (AVar colLarge) largeColStmts (buildStencilCaseChain exactColCases [])
                  ]
      largeRowSegs <- genericStencilSegments1D n0Atom topPad bottomPad
      largeRowStmts <- emitForRowSegs largeRowSegs
      if rowTotalPad == 0
        then pure (prelude ++ largeRowStmts)
        else do
          rowLarge <- freshCVar "bd_row_large"
          exactRowCases <-
            mapM
              (\size -> do
                  cond <- freshCVar "bd_row_eq"
                  exactRowStmts <- emitForRowSegs (exactStencilSegments1D size)
                  pure ([SAssign cond (RBinOp CEq n0Atom (AInt size))], AVar cond, exactRowStmts)
              )
              [0 .. rowTotalPad - 1]
          pure $
            prelude
              ++ [ SAssign rowLarge (RBinOp CGe n0Atom (AInt rowTotalPad))
                 , SIf (AVar rowLarge) largeRowStmts (buildStencilCaseChain exactRowCases [])
                 ]
    _ ->
      error "lowerSplitStencil2D: expected rank-2 constant-access footprint"

lowerSplitStencil3D
  :: Atom
  -> Atom
  -> Atom
  -> Atom
  -> Atom
  -> Atom
  -> BoundaryCondition Range
  -> Maybe Atom
  -> Exp Range
  -> [([Exp Range], CVar)]
  -> [StencilConstAccess]
  -> LowerM [Stmt]
lowerSplitStencil3D arrAtom shapeAtom outAtom n0Atom n1Atom n2Atom bnd maDef bodyExp accCalls constAccesses =
  case stencilFootprint 3 constAccesses of
    Just [(frontPad, backPad), (topPad, bottomPad), (leftPad, rightPad)] -> do
      let depthTotalPad = frontPad + backPad
          rowTotalPad = topPad + bottomPad
          colTotalPad = leftPad + rightPad
      mDepthMinus1 <- case (bnd, backPad > 0) of
        (BClamp, True) -> do
          nm1 <- freshCVar "n0m1"
          pure (Just (nm1, [SAssign nm1 (RBinOp CSub n0Atom (AInt 1))]))
        _ ->
          pure Nothing
      mRowMinus1 <- case (bnd, bottomPad > 0) of
        (BClamp, True) -> do
          nm1 <- freshCVar "n1m1"
          pure (Just (nm1, [SAssign nm1 (RBinOp CSub n1Atom (AInt 1))]))
        _ ->
          pure Nothing
      mColMinus1 <- case (bnd, rightPad > 0) of
        (BClamp, True) -> do
          nm1 <- freshCVar "n2m1"
          pure (Just (nm1, [SAssign nm1 (RBinOp CSub n2Atom (AInt 1))]))
        _ ->
          pure Nothing
      let depthMinus1Atom = maybe (AInt 0) (AVar . fst) mDepthMinus1
          rowMinus1Atom = maybe (AInt 0) (AVar . fst) mRowMinus1
          colMinus1Atom = maybe (AInt 0) (AVar . fst) mColMinus1
          prelude = maybe [] snd mDepthMinus1 ++ maybe [] snd mRowMinus1 ++ maybe [] snd mColMinus1
      let emitForDepthSegs depthSegs = do
            let emitForRowSegs rowSegs = do
                  largeColSegs <- genericStencilSegments1D n2Atom leftPad rightPad
                  largeColStmts <-
                    emitStencilLoops3D
                      depthSegs
                      rowSegs
                      largeColSegs
                      arrAtom
                      shapeAtom
                      outAtom
                      bnd
                      maDef
                      depthMinus1Atom
                      backPad
                      rowMinus1Atom
                      bottomPad
                      colMinus1Atom
                      rightPad
                      bodyExp
                      constAccesses
                  if colTotalPad == 0
                    then pure largeColStmts
                    else do
                      colLarge <- freshCVar "bd_col_large"
                      exactColCases <-
                        mapM
                          (\size -> do
                              cond <- freshCVar "bd_col_eq"
                              exactColStmts <-
                                emitStencilLoops3D
                                  depthSegs
                                  rowSegs
                                  (exactStencilSegments1D size)
                                  arrAtom
                                  shapeAtom
                                  outAtom
                                  bnd
                                  maDef
                                  depthMinus1Atom
                                  backPad
                                  rowMinus1Atom
                                  bottomPad
                                  colMinus1Atom
                                  rightPad
                                  bodyExp
                                  constAccesses
                              pure ([SAssign cond (RBinOp CEq n2Atom (AInt size))], AVar cond, exactColStmts)
                          )
                          [0 .. colTotalPad - 1]
                      pure
                        [ SAssign colLarge (RBinOp CGe n2Atom (AInt colTotalPad))
                        , SIf (AVar colLarge) largeColStmts (buildStencilCaseChain exactColCases [])
                        ]
            let emitForLargeRows = do
                  largeRowSegs <- genericStencilSegments1D n1Atom topPad bottomPad
                  largeRowStmts <- emitForRowSegs largeRowSegs
                  if rowTotalPad == 0
                    then pure largeRowStmts
                    else do
                      rowLarge <- freshCVar "bd_row_large"
                      exactRowCases <-
                        mapM
                          (\size -> do
                              cond <- freshCVar "bd_row_eq"
                              exactRowStmts <- emitForRowSegs (exactStencilSegments1D size)
                              pure ([SAssign cond (RBinOp CEq n1Atom (AInt size))], AVar cond, exactRowStmts)
                          )
                          [0 .. rowTotalPad - 1]
                      pure
                        [ SAssign rowLarge (RBinOp CGe n1Atom (AInt rowTotalPad))
                        , SIf (AVar rowLarge) largeRowStmts (buildStencilCaseChain exactRowCases [])
                        ]
            emitForLargeRows
      largeDepthSegs <- genericStencilSegments1D n0Atom frontPad backPad
      largeDepthStmts <- emitForDepthSegs largeDepthSegs
      if depthTotalPad == 0
        then pure (prelude ++ largeDepthStmts)
        else do
          depthLarge <- freshCVar "bd_depth_large"
          exactDepthCases <-
            mapM
              (\size -> do
                  cond <- freshCVar "bd_depth_eq"
                  exactDepthStmts <- emitForDepthSegs (exactStencilSegments1D size)
                  pure ([SAssign cond (RBinOp CEq n0Atom (AInt size))], AVar cond, exactDepthStmts)
              )
              [0 .. depthTotalPad - 1]
          pure $
            prelude
              ++ [ SAssign depthLarge (RBinOp CGe n0Atom (AInt depthTotalPad))
                 , SIf (AVar depthLarge) largeDepthStmts (buildStencilCaseChain exactDepthCases [])
                 ]
    _ ->
      error "lowerSplitStencil3D: expected rank-3 constant-access footprint"

extractStencilFn :: Exp Range -> LowerM (Maybe (Var, Exp Range))
extractStencilFn (ELetIn _ (Dec _ _name [PVar _ accVar] _ _ body) _) =
  pure $ Just (accVar, body)
extractStencilFn (EVar _ name) = do
  mFn <- lookupFn name
  case mFn of
    Just ([PVar _ accVar], body) -> pure $ Just (accVar, body)
    _                            -> pure Nothing
extractStencilFn _ = pure Nothing

-- | Detect stencil rank (1, 2, or 3) by scanning body for accessor call patterns.
detectStencilRank :: Var -> Exp Range -> Int
detectStencilRank accVar body = fromMaybe 1 (go body)
  where
    go (EApp _ (EApp _ (EApp _ (EVar _ v) _) _) _) | v == accVar = Just 3
    go (EApp _ (EApp _ (EVar _ v) _) _) | v == accVar = Just 2
    go (EApp _ (EVar _ v) _)             | v == accVar = Just 1
    go (EApp _ f x)                   = go f <|> go x
    go (EBinOp _ l _ r)               = go l <|> go r
    go (ENeg _ e)                      = go e
    go (EUnOp _ _ e)                   = go e
    go (ELetIn _ (Dec _ _ _ _ _ b) e)    = go b <|> go e
    go (EIfThenElse _ c t el)          = go c <|> go t <|> go el
    go (EIfThen _ c t)                 = go c <|> go t
    go (EPair _ e1 e2)                 = go e1 <|> go e2
    go (ERecord _ fields)              = foldr (<|>) Nothing (map (go . snd) fields)
    go (ERecordProj _ e _)             = go e
    go (EProj _ _ e)                   = go e
    go _                               = Nothing

-- | Substitute all accessor call sites in the body with fresh CVars.
-- Returns the transformed body and a list of (offsetExprs, resultVar) pairs.
substituteAccCalls :: Var -> Int -> Exp Range
                   -> LowerM (Exp Range, [([Exp Range], CVar)])
substituteAccCalls accVar rank = go
  where
    go expr = case expr of
      EApp r (EApp _ (EApp _ (EVar _ v) d0) d1) d2 | v == accVar && rank == 3 -> do
        rv <- freshCVar "sten"
        pure (EVar r rv, [([d0, d1, d2], rv)])
      EApp r (EApp _ (EVar _ v) d0) d1 | v == accVar && rank == 2 -> do
        rv <- freshCVar "sten"
        pure (EVar r rv, [([d0, d1], rv)])
      EApp r (EVar _ v) d | v == accVar && rank == 1 -> do
        rv <- freshCVar "sten"
        pure (EVar r rv, [([d], rv)])
      EApp r f x -> do
        (f', ps1) <- go f
        (x', ps2) <- go x
        pure (EApp r f' x', ps1 ++ ps2)
      EBinOp r e1 op e2 -> do
        (e1', ps1) <- go e1
        (e2', ps2) <- go e2
        pure (EBinOp r e1' op e2', ps1 ++ ps2)
      ENeg r e -> do (e', ps) <- go e; pure (ENeg r e', ps)
      EUnOp r op e -> do (e', ps) <- go e; pure (EUnOp r op e', ps)
      ELetIn r (Dec da dn dp dw dt db) e -> do
        (db', ps1) <- go db
        (e',  ps2) <- go e
        pure (ELetIn r (Dec da dn dp dw dt db') e', ps1 ++ ps2)
      EIfThenElse r c t el -> do
        (c', ps1) <- go c; (t', ps2) <- go t; (el', ps3) <- go el
        pure (EIfThenElse r c' t' el', ps1 ++ ps2 ++ ps3)
      EIfThen r c t -> do
        (c', ps1) <- go c; (t', ps2) <- go t
        pure (EIfThen r c' t', ps1 ++ ps2)
      EPair r e1 e2 -> do
        (e1', ps1) <- go e1; (e2', ps2) <- go e2
        pure (EPair r e1' e2', ps1 ++ ps2)
      ERecord r fields -> do
        fields' <- mapM
          (\(field, fieldExp) -> do
            (fieldExp', ps) <- go fieldExp
            pure ((field, fieldExp'), ps))
          fields
        pure (ERecord r (map fst fields'), concatMap snd fields')
      ERecordProj r e field -> do
        (e', ps) <- go e
        pure (ERecordProj r e' field, ps)
      EProj r ix e -> do (e', ps) <- go e; pure (EProj r ix e', ps)
      _ -> pure (expr, [])

-- | Generate boundary-conditioned load statements for one accessor call site.
genBndStmts :: Atom              -- source array
            -> [Atom]            -- current ND index atoms
            -> [Atom]            -- dimension size atoms
            -> BoundaryCondition Range
            -> Maybe Atom        -- default value atom for BConst
            -> ([Exp Range], CVar)
            -> LowerM [Stmt]
genBndStmts aa idxAtoms dimAtoms bnd maDef (offsetExprs, resultVar) = do
  offsetPairs <- mapM lowerExp offsetExprs
  let offsetStmtss = map fst offsetPairs
      offsetAtoms  = map snd offsetPairs
  bndStmts <- case (idxAtoms, dimAtoms, offsetAtoms) of
    ([iAtom], [nAtom], [dAtom]) ->
      genBnd1D aa iAtom nAtom dAtom bnd maDef resultVar
    ([i0, i1], [n0, n1], [d0, d1]) ->
      genBnd2D aa i0 i1 n0 n1 d0 d1 bnd maDef resultVar
    ([i0, i1, i2], [n0, n1, n2], [d0, d1, d2]) ->
      genBnd3D aa i0 i1 i2 n0 n1 n2 d0 d1 d2 bnd maDef resultVar
    _ -> error "genBndStmts: unsupported stencil rank"
  pure (concat offsetStmtss ++ bndStmts)

-- | Compute the bounded 1D index into a fresh variable (no array load).
-- For BConst, stores the raw (unchecked) index — caller handles OOB.
genBnd1DVar :: Atom -> Atom -> Atom -> BoundaryCondition Range
            -> LowerM (CVar, [Stmt])
genBnd1DVar nAtom iAtom dAtom bnd = do
  raw <- freshCVar "raw"
  bi  <- freshCVar "bi"
  stmts <- case bnd of
    BClamp -> do
      lt0 <- freshCVar "lt0"
      geN <- freshCVar "geN"
      nm1 <- freshCVar "nm1"
      pure [ SAssign raw (RBinOp CAdd iAtom dAtom)
           , SAssign bi  (RAtom (AVar raw))
           , SAssign lt0 (RBinOp CLt (AVar raw) (AInt 0))
           , SIf (AVar lt0) [SAssign bi (RAtom (AInt 0))] []
           , SAssign nm1 (RBinOp CSub nAtom (AInt 1))
           , SAssign geN (RBinOp CGe (AVar bi) nAtom)
           , SIf (AVar geN) [SAssign bi (RAtom (AVar nm1))] []
           ]
    BWrap -> do
      q   <- freshCVar "q"
      tmp <- freshCVar "tmp"
      lt0 <- freshCVar "lt0"
      pure [ SAssign raw (RBinOp CAdd iAtom dAtom)
           , SAssign q   (RBinOp CDiv (AVar raw) nAtom)
           , SAssign tmp (RBinOp CMul (AVar q) nAtom)
           , SAssign bi  (RBinOp CSub (AVar raw) (AVar tmp))
           , SAssign lt0 (RBinOp CLt (AVar bi) (AInt 0))
           , SIf (AVar lt0) [SAssign bi (RBinOp CAdd (AVar bi) nAtom)] []
           ]
    BMirror -> do
      nm1    <- freshCVar "nm1"
      period <- freshCVar "period"
      q      <- freshCVar "q"
      tmp    <- freshCVar "tmp"
      r      <- freshCVar "r"
      lt0    <- freshCVar "lt0"
      geN    <- freshCVar "geN"
      pure [ SAssign raw    (RBinOp CAdd iAtom dAtom)
           , SAssign nm1    (RBinOp CSub nAtom (AInt 1))
           , SAssign period (RBinOp CMul (AInt 2) (AVar nm1))
           , SAssign q      (RBinOp CDiv (AVar raw) (AVar period))
           , SAssign tmp    (RBinOp CMul (AVar q) (AVar period))
           , SAssign r      (RBinOp CSub (AVar raw) (AVar tmp))
           , SAssign lt0    (RBinOp CLt (AVar r) (AInt 0))
           , SIf (AVar lt0) [SAssign r (RBinOp CAdd (AVar r) (AVar period))] []
           , SAssign geN    (RBinOp CGe (AVar r) nAtom)
           , SIf (AVar geN) [SAssign r (RBinOp CSub (AVar period) (AVar r))] []
           , SAssign bi (RAtom (AVar r))
           ]
    BConst _ ->
      -- Raw (unchecked) index; OOB check happens at flat-index level in genBnd2D.
      pure [ SAssign raw (RBinOp CAdd iAtom dAtom)
           , SAssign bi  (RAtom (AVar raw))
           ]
  pure (bi, stmts)

-- | Generate 1D boundary arithmetic and array load into resultVar.
genBnd1D :: Atom -> Atom -> Atom -> Atom
         -> BoundaryCondition Range -> Maybe Atom -> CVar -> LowerM [Stmt]
genBnd1D aa iAtom nAtom dAtom bnd maDef resultVar = case bnd of
  BConst _ -> do
    raw <- freshCVar "raw"
    ge0 <- freshCVar "ge0"
    ltN <- freshCVar "ltN"
    ib  <- freshCVar "ib"
    let defAtom = fromMaybe (AInt 0) maDef
    pure [ SAssign raw (RBinOp CAdd iAtom dAtom)
         , SAssign ge0 (RBinOp CGe (AVar raw) (AInt 0))
         , SAssign ltN (RBinOp CLt (AVar raw) nAtom)
         , SAssign ib  (RBinOp CAnd (AVar ge0) (AVar ltN))
         , SIf (AVar ib)
             [SAssign resultVar (RArrayLoad aa (AVar raw))]
             [SAssign resultVar (RAtom defAtom)]
         ]
  _ -> do
    (bi, bndStmts) <- genBnd1DVar nAtom iAtom dAtom bnd
    pure $ bndStmts ++ [SAssign resultVar (RArrayLoad aa (AVar bi))]

-- | Generate 2D boundary arithmetic and array load into resultVar.
-- Dimensions are bounded independently (except BConst which checks both).
genBnd2D :: Atom -> Atom -> Atom -> Atom -> Atom -> Atom -> Atom
         -> BoundaryCondition Range -> Maybe Atom -> CVar -> LowerM [Stmt]
genBnd2D aa i0 i1 n0 n1 d0 d1 bnd maDef resultVar = case bnd of
  BConst _ -> do
    raw0 <- freshCVar "raw0"
    raw1 <- freshCVar "raw1"
    ge0a <- freshCVar "ge0a"; ltNa <- freshCVar "ltNa"
    ge0b <- freshCVar "ge0b"; ltNb <- freshCVar "ltNb"
    ib0  <- freshCVar "ib0";  ib1  <- freshCVar "ib1"
    ib   <- freshCVar "ib"
    n1r0 <- freshCVar "n1r0"; flatBi <- freshCVar "fbi"
    let defAtom = fromMaybe (AInt 0) maDef
    pure [ SAssign raw0  (RBinOp CAdd i0 d0)
         , SAssign raw1  (RBinOp CAdd i1 d1)
         , SAssign ge0a  (RBinOp CGe (AVar raw0) (AInt 0))
         , SAssign ltNa  (RBinOp CLt (AVar raw0) n0)
         , SAssign ge0b  (RBinOp CGe (AVar raw1) (AInt 0))
         , SAssign ltNb  (RBinOp CLt (AVar raw1) n1)
         , SAssign ib0   (RBinOp CAnd (AVar ge0a) (AVar ltNa))
         , SAssign ib1   (RBinOp CAnd (AVar ge0b) (AVar ltNb))
         , SAssign ib    (RBinOp CAnd (AVar ib0)  (AVar ib1))
         , SAssign n1r0  (RBinOp CMul (AVar raw0) n1)
         , SAssign flatBi (RBinOp CAdd (AVar n1r0) (AVar raw1))
         , SIf (AVar ib)
             [SAssign resultVar (RArrayLoad aa (AVar flatBi))]
             [SAssign resultVar (RAtom defAtom)]
         ]
  _ -> do
    (bi0, stmts0) <- genBnd1DVar n0 i0 d0 bnd
    (bi1, stmts1) <- genBnd1DVar n1 i1 d1 bnd
    n1bi0  <- freshCVar "n1bi0"
    flatBi <- freshCVar "fbi"
    pure ( stmts0 ++ stmts1
        ++ [ SAssign n1bi0  (RBinOp CMul (AVar bi0) n1)
           , SAssign flatBi (RBinOp CAdd (AVar n1bi0) (AVar bi1))
           , SAssign resultVar (RArrayLoad aa (AVar flatBi))
           ]
         )

buildFlatIndex3D :: Atom -> Atom -> Atom -> Atom -> Atom -> LowerM ([Stmt], Atom)
buildFlatIndex3D i0Atom i1Atom i2Atom n1Atom n2Atom = do
  n1i0 <- freshCVar "n1i0"
  row <- freshCVar "row"
  rowN2 <- freshCVar "row_n2"
  flat <- freshCVar "flat"
  pure
    ( [ SAssign n1i0 (RBinOp CMul i0Atom n1Atom)
      , SAssign row (RBinOp CAdd (AVar n1i0) i1Atom)
      , SAssign rowN2 (RBinOp CMul (AVar row) n2Atom)
      , SAssign flat (RBinOp CAdd (AVar rowN2) i2Atom)
      ]
    , AVar flat
    )

genBnd3D
  :: Atom -> Atom -> Atom -> Atom -> Atom -> Atom -> Atom -> Atom -> Atom -> Atom
  -> BoundaryCondition Range -> Maybe Atom -> CVar -> LowerM [Stmt]
genBnd3D aa i0 i1 i2 n0 n1 n2 d0 d1 d2 bnd maDef resultVar = case bnd of
  BConst _ -> do
    raw0 <- freshCVar "raw0"
    raw1 <- freshCVar "raw1"
    raw2 <- freshCVar "raw2"
    ge0a <- freshCVar "ge0a"; ltNa <- freshCVar "ltNa"
    ge0b <- freshCVar "ge0b"; ltNb <- freshCVar "ltNb"
    ge0c <- freshCVar "ge0c"; ltNc <- freshCVar "ltNc"
    ib0  <- freshCVar "ib0";  ib1  <- freshCVar "ib1"; ib2 <- freshCVar "ib2"
    ib01 <- freshCVar "ib01"; ib <- freshCVar "ib"
    let defAtom = fromMaybe (AInt 0) maDef
    (flatStmts, flatIdx) <- buildFlatIndex3D (AVar raw0) (AVar raw1) (AVar raw2) n1 n2
    pure $
      [ SAssign raw0 (RBinOp CAdd i0 d0)
      , SAssign raw1 (RBinOp CAdd i1 d1)
      , SAssign raw2 (RBinOp CAdd i2 d2)
      , SAssign ge0a (RBinOp CGe (AVar raw0) (AInt 0))
      , SAssign ltNa (RBinOp CLt (AVar raw0) n0)
      , SAssign ge0b (RBinOp CGe (AVar raw1) (AInt 0))
      , SAssign ltNb (RBinOp CLt (AVar raw1) n1)
      , SAssign ge0c (RBinOp CGe (AVar raw2) (AInt 0))
      , SAssign ltNc (RBinOp CLt (AVar raw2) n2)
      , SAssign ib0 (RBinOp CAnd (AVar ge0a) (AVar ltNa))
      , SAssign ib1 (RBinOp CAnd (AVar ge0b) (AVar ltNb))
      , SAssign ib2 (RBinOp CAnd (AVar ge0c) (AVar ltNc))
      , SAssign ib01 (RBinOp CAnd (AVar ib0) (AVar ib1))
      , SAssign ib (RBinOp CAnd (AVar ib01) (AVar ib2))
      ]
      ++ flatStmts
      ++ [ SIf (AVar ib)
             [SAssign resultVar (RArrayLoad aa flatIdx)]
             [SAssign resultVar (RAtom defAtom)]
         ]
  _ -> do
    (bi0, stmts0) <- genBnd1DVar n0 i0 d0 bnd
    (bi1, stmts1) <- genBnd1DVar n1 i1 d1 bnd
    (bi2, stmts2) <- genBnd1DVar n2 i2 d2 bnd
    (flatStmts, flatIdx) <- buildFlatIndex3D (AVar bi0) (AVar bi1) (AVar bi2) n1 n2
    pure $
      stmts0
        ++ stmts1
        ++ stmts2
        ++ flatStmts
        ++ [SAssign resultVar (RArrayLoad aa flatIdx)]

handleApp :: Exp Range -> Exp Range -> LowerM ([Stmt], Atom)
handleApp fn arg = case fn of
  EVar _ fName -> do
    mFn <- lookupFnForCall fName
    case mFn of
      Just (pats, body) -> do
        (sa, aa) <- lowerExp arg
        case pats of
          (pat1:restPats) -> do
            -- Use bindAppliedPat (not bindPatAtom) so that a PVec [p]
            -- pattern applied to a CTInt64 atom correctly wraps the scalar
            -- in a 1-element tuple before projecting.  This matches how
            -- multi-arg application sites (lines ~2046, ~2066) work, and
            -- is necessary when a map over sort_indices output calls a
            -- function with an index-pattern ([i]) parameter.
            bindStmts <- bindAppliedPat pat1 arg aa
            if null restPats
              then do
                (sb, ab) <- lowerExp body
                pure (sa ++ bindStmts ++ sb, ab)
              else do
                newName <- freshCVar (BS.append fName "__partial")
                registerFn newName restPats body
                pure (sa ++ bindStmts, AVar newName)
          [] -> do
            t <- freshCVar "t"
            pure (sa ++ [SAssign t (RCall fName [aa])], AVar t)
      Nothing -> do
        (sa, aa) <- lowerExp arg
        t <- freshCVar "t"
        pure (sa ++ [SAssign t (RCall fName [aa])], AVar t)
  -- Saturated binary operator: ((op) lhs) rhs  →  lhs op rhs
  -- This pattern appears when fusion builds EApp (EApp (EOp op) lhs) rhs
  -- instead of EBinOp, e.g. the fused scatter combinator.
  EApp _ (EOp _ op) innerArg -> do
    (s1, a1) <- lowerExp innerArg
    (s2, a2) <- lowerExp arg
    t <- freshCVar "t"
    let bop = lowerBinOp op
    mapM_ (registerCType t) (binopResultCType bop)
    pure (s1 ++ s2 ++ [SAssign t (RBinOp bop a1 a2)], AVar t)

  EApp _ (EVar _ fName) firstArg -> do
    mFn <- lookupFnForCall fName
    case mFn of
      Just (pats, body) | length pats >= 2 -> do
        (s1, a1) <- lowerExp firstArg
        (s2, a2) <- lowerExp arg
        b1 <- bindAppliedPat (pats !! 0) firstArg a1
        b2 <- bindAppliedPat (pats !! 1) arg a2
        let restPats = drop 2 pats
        if null restPats
          then do
            (sb, ab) <- lowerExp body
            pure (s1 ++ s2 ++ b1 ++ b2 ++ sb, ab)
          else do
            newName <- freshCVar (BS.append fName "__partial")
            registerFn newName restPats body
            pure (s1 ++ s2 ++ b1 ++ b2, AVar newName)
      _ -> do
        (sf, af) <- lowerExp fn
        (sa, aa) <- lowerExp arg
        case af of
          AVar pName -> do
            mPartialFn <- lookupFnForCall pName
            case mPartialFn of
              Just (pats, body) -> case pats of
                (pat1:restPats) -> do
                  bindStmts <- bindAppliedPat pat1 arg aa
                  if null restPats
                    then do
                      (sb, ab) <- lowerExp body
                      pure (sf ++ sa ++ bindStmts ++ sb, ab)
                    else do
                      newName <- freshCVar (BS.append pName "__partial")
                      registerFn newName restPats body
                      pure (sf ++ sa ++ bindStmts, AVar newName)
                [] -> do
                  t <- freshCVar "t"
                  pure (sf ++ sa ++ [SAssign t (RCall pName [aa])], AVar t)
              Nothing -> do
                t <- freshCVar "t"
                pure (sf ++ sa ++ [SAssign t (RCall "__apply" [af, aa])], AVar t)
          _ -> do
            t <- freshCVar "t"
            pure (sf ++ sa ++ [SAssign t (RCall "__apply" [af, aa])], AVar t)
  _ -> do
    (sf, af) <- lowerExp fn
    (sa, aa) <- lowerExp arg
    case af of
      AVar pName -> do
        mFn <- lookupFnForCall pName
        case mFn of
          Just (pats, body) -> case pats of
            (pat1:restPats) -> do
              bindStmts <- bindAppliedPat pat1 arg aa
              if null restPats
                then do
                  (sb, ab) <- lowerExp body
                  pure (sf ++ sa ++ bindStmts ++ sb, ab)
                else do
                  newName <- freshCVar (BS.append pName "__partial")
                  registerFn newName restPats body
                  pure (sf ++ sa ++ bindStmts, AVar newName)
            [] -> do
              t <- freshCVar "t"
              pure (sf ++ sa ++ [SAssign t (RCall pName [aa])], AVar t)
          Nothing -> do
            t <- freshCVar "t"
            pure (sf ++ sa ++ [SAssign t (RCall "__apply" [af, aa])], AVar t)
      _ -> do
        t <- freshCVar "t"
        pure (sf ++ sa ++ [SAssign t (RCall "__apply" [af, aa])], AVar t)


ctypeOfAtom :: Atom -> LowerM CType
ctypeOfAtom (AFloat _)  = pure CTDouble
ctypeOfAtom (ABool _)   = pure CTBool
ctypeOfAtom AUnit       = pure CTUnit
ctypeOfAtom (AString _) = pure CTInt64
ctypeOfAtom (AInt _)    = pure CTInt64
ctypeOfAtom (AVar v)    = gets $ \s ->
  -- Prefer the type discovered locally during lowering; fall back to the
  -- per-binder type environment from the monomorphization pass so that
  -- source binders (e.g. polymorphic combine-function parameters specialized
  -- to a concrete element type) are never reported as CTUnknown.
  case M.lookup v (lsTypeEnv s) of
    Just t | t /= CTUnknown -> t
    local -> case M.lookup v (lsBinderTypeEnv s) of
      Just bt -> bt
      Nothing -> fromMaybe CTUnknown local
ctypeOfAtom (AVecVar _) = pure CTUnknown

-- | Determine the @CElemType@ of an atom for use in @RPairMake@.
-- Returns 'Nothing' when the atom's type is unknown or not representable
-- as a 'CElemType'.  Callers must not fall back to 'CEInt' silently;
-- unregistered pair types are left for CFGTyping to recover correctly.
elemTypeOfAtom :: Atom -> LowerM (Maybe CElemType)
elemTypeOfAtom (AFloat _) = pure (Just CEFloat)
elemTypeOfAtom (ABool _)  = pure (Just CEBool)
elemTypeOfAtom (AInt _)   = pure (Just CEInt)
elemTypeOfAtom (AVar v)   = gets $ \st ->
  case M.lookup v (lsTypeEnv st) of
    Just ct -> ctypeToElemType ct
    Nothing -> Nothing
elemTypeOfAtom _          = pure Nothing

-- | Check if an atom is positively confirmed to be a scalar integer.
-- Returns True only when we have evidence the atom is not a tuple.
-- Used by EProj lowering to decide whether @proj 0 x@ can be elided.
isAtomConfirmedScalar :: [Stmt] -> Atom -> LowerM Bool
isAtomConfirmedScalar _ (AInt {})  = pure True
isAtomConfirmedScalar _ (AFloat {}) = pure True
isAtomConfirmedScalar _ (ABool {}) = pure True
isAtomConfirmedScalar stmts (AVar v) = do
  -- Check (a): was the variable produced by a definitively scalar RHS?
  let byRHS = case reverse stmts of
        (SAssign v' rhs' : _) | v == v' -> case rhs' of
          RAtom (AInt {})  -> True
          RAtom (AFloat {}) -> True
          RBinOp {}        -> True
          RUnOp {}         -> True
          RArrayLoad {}    -> True
          _                -> False
        _ -> False
  if byRHS then pure True else do
    -- Check (b): is the variable explicitly registered in the type env?
    mTy <- gets (M.lookup v . lsTypeEnv)
    pure $ case mTy of
      Just CTInt64  -> True
      Just CTDouble -> True
      Just CTBool   -> True
      _             -> False
isAtomConfirmedScalar _ _ = pure False

-- | Register a concrete @CType@ for a variable in @lsTypeEnv@.
registerCType :: CVar -> CType -> LowerM ()
registerCType v ct = modify' $ \st ->
  st { lsTypeEnv = M.insert v ct (lsTypeEnv st) }

-- | Record @arr@ as an array of @elemTy@, unless the element type is not known
-- yet (a value loaded from an array whose own type lowering has not seen).
-- An @array of unknown@ entry would block 'CFGTyping' from recovering the
-- element type from the array's writes.
registerArrayOf :: CVar -> CType -> LowerM ()
registerArrayOf arr elemTy
  | elemTy == CTUnknown = pure ()
  | otherwise = registerCType arr (CTArray elemTy)

emptyArrayFact :: ArrayFact
emptyArrayFact = ArrayFact
  { afFreshAlloc = False
  , afWriteOnce = False
  , afReadOnly = False
  , afOrderedAccum = False
  }

recordArrayFact :: CVar -> (ArrayFact -> ArrayFact) -> LowerM ()
recordArrayFact v updateFact = modify' $ \st ->
  let fact = updateFact (M.findWithDefault emptyArrayFact v (lsArrayFacts st))
  in st { lsArrayFacts = M.insert v fact (lsArrayFacts st) }

markArrayFreshWriteOnce :: CVar -> LowerM ()
markArrayFreshWriteOnce v =
  recordArrayFact v $ \fact ->
    fact { afFreshAlloc = True, afWriteOnce = True }

noteReadOnlyAtom :: Atom -> LowerM ()
noteReadOnlyAtom (AVar v) =
  recordArrayFact v $ \fact -> fact { afReadOnly = True }
noteReadOnlyAtom _ = pure ()

recordVectorAccessFact :: CVar -> (VectorAccessFact -> VectorAccessFact) -> LowerM ()
recordVectorAccessFact v updateFact = modify' $ \st ->
  let fact = updateFact (M.findWithDefault emptyVectorAccessFact v (lsVectorAccessFacts st))
  in st { lsVectorAccessFacts = M.insert v fact (lsVectorAccessFacts st) }

-- | Update vector-access facts only when the atom is a named CFG variable.
noteVectorAccessAtom :: (VectorAccessFact -> VectorAccessFact) -> Atom -> LowerM ()
noteVectorAccessAtom updateFact (AVar v) = recordVectorAccessFact v updateFact
noteVectorAccessAtom _ _ = pure ()

noteDenseLinearIndex :: CVar -> CVar -> LowerM ()
noteDenseLinearIndex v iter =
  recordVectorAccessFact v $ \fact -> fact { vxfDenseLinearIndexOf = Just iter }

propagateDenseLinearIndex :: CVar -> Atom -> LowerM ()
propagateDenseLinearIndex dst (AVar src) = do
  mOrigin <- gets $ fmap vxfDenseLinearIndexOf . M.lookup src . lsVectorAccessFacts
  case mOrigin of
    Just (Just iter) -> noteDenseLinearIndex dst iter
    _ -> pure ()
propagateDenseLinearIndex _ _ = pure ()

atomHasDenseLinearOrigin :: Atom -> LowerM Bool
atomHasDenseLinearOrigin (AVar v) =
  gets $ maybe False ((/= Nothing) . vxfDenseLinearIndexOf) . M.lookup v . lsVectorAccessFacts
atomHasDenseLinearOrigin _ = pure False

atomDenseLinearOrigin :: Atom -> LowerM (Maybe CVar)
atomDenseLinearOrigin (AVar v) =
  gets $ maybe Nothing vxfDenseLinearIndexOf . M.lookup v . lsVectorAccessFacts
atomDenseLinearOrigin _ = pure Nothing

propagateDenseLinearIndexBinOp :: CVar -> BinOp -> Atom -> Atom -> LowerM ()
propagateDenseLinearIndexBinOp dst bop a b = do
  originA <- atomDenseLinearOrigin a
  originB <- atomDenseLinearOrigin b
  case bop of
    CAdd -> case (originA, originB) of
      (Just iter, Nothing) -> noteDenseLinearIndex dst iter
      (Nothing, Just iter) -> noteDenseLinearIndex dst iter
      _ -> pure ()
    CSub -> case (originA, originB) of
      (Just iter, Nothing) -> noteDenseLinearIndex dst iter
      _ -> pure ()
    _ ->
      pure ()

propagateTupleDenseLinearIndex :: CVar -> [Atom] -> LowerM ()
propagateTupleDenseLinearIndex dst atoms =
  case unsnoc atoms of
    Just (prefix, lastAtom) -> do
      prefixOrigins <- mapM atomDenseLinearOrigin prefix
      lastOrigin <- atomDenseLinearOrigin lastAtom
      case (all (== Nothing) prefixOrigins, lastOrigin) of
        (True, Just iter) -> noteDenseLinearIndex dst iter
        _ -> pure ()
    Nothing ->
      pure ()

noteDenseReadAtom :: Atom -> LowerM ()
noteDenseReadAtom =
  noteVectorAccessAtom $ \fact -> fact { vxfDenseRead = True }

noteIndirectReadAtom :: Atom -> LowerM ()
noteIndirectReadAtom =
  noteVectorAccessAtom $ \fact -> fact { vxfIndirectRead = True }

markContiguousWriteArray :: CVar -> LowerM ()
markContiguousWriteArray v =
  recordVectorAccessFact v $ \fact -> fact { vxfContiguousWrite = True }

whenM :: Monad m => m Bool -> m () -> m ()
whenM cond action = do
  ok <- cond
  when ok action

-- | Return Just (ct1, ct2) if the atom names a pair variable, Nothing otherwise.
pairElemTypes :: Atom -> LowerM (Maybe (CElemType, CElemType))
pairElemTypes (AVar v) = gets $ \st ->
  case M.lookup v (lsTypeEnv st) of
    Just (CTPair t1 t2) | Just et1 <- ctypeToElemType t1
                        , Just et2 <- ctypeToElemType t2 -> Just (et1, et2)
    _ -> Nothing
pairElemTypes _        = pure Nothing

recordFieldType :: Atom -> Var -> LowerM (Maybe CType)
recordFieldType (AVar v) field = gets $ \st ->
  case M.lookup v (lsTypeEnv st) of
    Just (CTRecord fields) -> lookup field fields
    _ -> Nothing
recordFieldType _ _ = pure Nothing

-- | Propagate concrete type info from a source atom to a destination
-- variable. Call this whenever a plain copy of the form
-- @SAssign dst (RAtom srcAtom)@
-- is emitted so that subsequent uses of the destination can correctly determine
-- its type.
propagatePairInfo :: CVar -> Atom -> LowerM ()
propagatePairInfo dst (AVar src) = do
  st <- get
  case M.lookup src (lsTypeEnv st) of
    Just ct -> registerCType dst ct
    Nothing -> pure ()
propagatePairInfo _ _ = pure ()

elemTypeToCTypeMaybe :: CElemType -> Maybe CType
elemTypeToCTypeMaybe ceTy = case ceTy of
  CEInt -> Just CTInt64
  CEFloat -> Just CTDouble
  CEBool -> Just CTBool
  CEPair ct1 ct2 -> Just (CTPair (elemTypeToCType ct1) (elemTypeToCType ct2))
  CEArray elt -> Just (CTArray elt)

lowerBinOp :: Operator a -> BinOp
lowerBinOp (Plus _) = CAdd
lowerBinOp (Minus _) = CSub
lowerBinOp (Times _) = CMul
lowerBinOp (Divide _) = CDiv
lowerBinOp (Mod _) = CMod
lowerBinOp (Eq _) = CEq
lowerBinOp (Neq _) = CNeq
lowerBinOp (Lt _) = CLt
lowerBinOp (Le _) = CLe
lowerBinOp (Gt _) = CGt
lowerBinOp (Ge _) = CGe
lowerBinOp (And _) = CAnd
lowerBinOp (Or _) = COr
lowerBinOp (PlusF _) = CAddF
lowerBinOp (MinusF _) = CSubF
lowerBinOp (TimesF _) = CMulF
lowerBinOp (DivideF _) = CDivF
lowerBinOp (EqF _) = CEqF
lowerBinOp (NeqF _) = CNeqF
lowerBinOp (LtF _) = CLtF
lowerBinOp (LeF _) = CLeF
lowerBinOp (GtF _) = CGtF
lowerBinOp (GeF _) = CGeF
lowerBinOp (Atan2 _) = CAtan2
lowerBinOp (PowF _) = CPowF
lowerBinOp (MinF _) = CMinF
lowerBinOp (MaxF _) = CMaxF


-- | The result 'CType' of a binary operator, if statically known.
binopResultCType :: BinOp -> Maybe CType
binopResultCType op = case op of
  CAdd  -> Just CTInt64;  CSub -> Just CTInt64;  CMul -> Just CTInt64
  CDiv  -> Just CTInt64;  CMod -> Just CTInt64
  CEq   -> Just CTBool;   CNeq -> Just CTBool
  CLt   -> Just CTBool;   CLe  -> Just CTBool
  CGt   -> Just CTBool;   CGe  -> Just CTBool
  CAnd  -> Just CTBool;   COr  -> Just CTBool
  CAddF -> Just CTDouble; CSubF -> Just CTDouble
  CMulF -> Just CTDouble; CDivF -> Just CTDouble
  CEqF  -> Just CTBool;   CNeqF -> Just CTBool
  CLtF  -> Just CTBool;   CLeF  -> Just CTBool
  CGtF  -> Just CTBool;   CGeF  -> Just CTBool
  CAtan2 -> Just CTDouble; CPowF -> Just CTDouble
  CMinF -> Just CTDouble;  CMaxF -> Just CTDouble

-- | Lower a unary math function (Float -> Float) to a CFG RUnOp.
-- | Lower a filter over its source's flat row-major index space, in blocks of
-- 'filterBlock' elements.
lowerFilterFlat :: Exp Range -> Exp Range -> LowerM ([Stmt], Atom)
lowerFilterFlat gExp xsExp = do
  -- Stable parallel filter in three phases over blocks of 'filterBlock'
  -- elements:
  --   1. (parallel over blocks) cnt[b] := number of kept elements in b
  --   2. (serial over blocks)   off[b] := exclusive prefix sum of cnt; the
  --      total is the result's length, so the result is allocated here
  --   3. (parallel over blocks) copy b's kept elements to off[b].. in order
  -- Both modes lower this way: a source-order result is one of the orders
  -- an unordered filter may produce.
  --
  -- Only phase 3 reads the source, once per kept element, so a 1-D
  -- 'EGenerate' source is not materialised: its index function is inlined
  -- there, evaluating each element at most once.  The size comes from the
  -- guard, which has the source's shape.
  (sg, ag) <- lowerExp gExp
  i2 <- freshCVar "flt_i2"
  xi <- freshCVar "flt_xi"
  registerCType i2 CTInt64
  mGenFn <- peelToGenerate1D xsExp
  (sx, readXi) <- case mGenFn of
    Just genFn -> do
      stmts <- inlineArrayFn1D genFn i2 xi
      (hoisted, perElem) <- hoistZeroArgValueProcCallsWith sg stmts
      pure (hoisted, perElem)
    Nothing -> do
      (sxs, ax) <- lowerExp xsExp
      xsTy <- ctypeOfAtom ax
      case xsTy of
        CTArray t -> registerCType xi t
        _         -> pure ()
      pure (sxs, [SAssign xi (RArrayLoad ax (AVar i2))])
  elemTy <- ctypeOfAtom (AVar xi)
  shp <- freshCVar "flt_shp"
  n <- freshCVar "flt_n"
  outShp <- freshCVar "flt_outshp"
  out <- freshCVar "flt_out"
  nbShp <- freshCVar "flt_nbshp"
  nbNum <- freshCVar "flt_nbnum"
  nbNum1 <- freshCVar "flt_nbnum1"
  nb <- freshCVar "flt_nb"
  cnt <- freshCVar "flt_cnt"
  off <- freshCVar "flt_off"
  b <- freshCVar "flt_b"
  lo <- freshCVar "flt_lo"
  hi0 <- freshCVar "flt_hi0"
  hiLt <- freshCVar "flt_hilt"
  hi <- freshCVar "flt_hi"
  len <- freshCVar "flt_len"
  k <- freshCVar "flt_k"
  i <- freshCVar "flt_i"
  gi <- freshCVar "flt_gi"
  c0 <- freshCVar "flt_c0"
  c1 <- freshCVar "flt_c1"
  b2 <- freshCVar "flt_b2"
  lo2 <- freshCVar "flt_lo2"
  hi02 <- freshCVar "flt_hi02"
  hiLt2 <- freshCVar "flt_hilt2"
  hi2 <- freshCVar "flt_hi2"
  len2 <- freshCVar "flt_len2"
  k2 <- freshCVar "flt_k2"
  gi2 <- freshCVar "flt_gi2"
  p0 <- freshCVar "flt_p0"
  p1 <- freshCVar "flt_p1"
  sb <- freshCVar "flt_sb"
  sbPrev <- freshCVar "flt_sbprev"
  offPrev <- freshCVar "flt_offprev"
  cntPrev <- freshCVar "flt_cntprev"
  offCur <- freshCVar "flt_offcur"
  hasBlocks <- freshCVar "flt_hasblocks"
  lastB <- freshCVar "flt_lastb"
  offLast <- freshCVar "flt_offlast"
  cntLast <- freshCVar "flt_cntlast"
  total <- freshCVar "flt_total"
  tj <- freshCVar "flt_tj"
  mapM_ (`registerCType` CTInt64)
    [ n, nbNum, nbNum1, nb, b, lo, hi0, hi, len, k, i, c0, c1, b2, lo2, hi02, hi2, len2, k2
    , p0, p1, sb, sbPrev, offPrev, cntPrev, offCur, lastB, offLast, cntLast, total, tj ]
  mapM_ (`registerCType` CTBool) [hiLt, hiLt2, gi, gi2, hasBlocks]
  registerCType shp CTTuple
  registerCType outShp CTTuple
  registerCType nbShp CTTuple
  registerCType cnt (CTArray CTInt64)
  registerCType off (CTArray CTInt64)
  registerArrayOf out elemTy
  -- Filtering arrays of arrays stays serial (see 'storesArrays').
  let par
        | hasArrayLeaves elemTy = Serial
        | otherwise = Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
      blk = AInt filterBlock
      -- [lo, hi) of block bv, clamped to n.
      bounds bv lov hi0v hiLtv hiv lenv =
        [ SAssign lov (RBinOp CMul (AVar bv) blk)
        , SAssign hi0v (RBinOp CAdd (AVar lov) blk)
        , SAssign hiLtv (RBinOp CLt (AVar hi0v) (AVar n))
        , SIf (AVar hiLtv) [SAssign hiv (RAtom (AVar hi0v))] [SAssign hiv (RAtom (AVar n))]
        , SAssign lenv (RBinOp CSub (AVar hiv) (AVar lov))
        ]
  pure
    ( sg ++ sx ++
      [ SAssign shp (RArrayShape ag)
      , SAssign n (RShapeSize (AVar shp))
      , SAssign nbNum (RBinOp CAdd (AVar n) (AInt (filterBlock - 1)))
      , SAssign nb (RBinOp CDiv (AVar nbNum) blk)
      , SAssign nbShp (RTuple [AVar nb])
      , SAssign cnt (RArrayAlloc (AVar nbShp))
      , SAssign off (RArrayAlloc (AVar nbShp))
      -- 1. count per block
      , SLoop (LoopSpec [b] [IVar nb] par Nothing LoopPlain [])
          ( bounds b lo hi0 hiLt hi len ++
            [ SArrayWrite (AVar cnt) (AVar b) (AInt 0)
            , SLoop (LoopSpec [k] [IVar len] Serial Nothing LoopPlain [])
                [ SAssign i (RBinOp CAdd (AVar lo) (AVar k))
                , SAssign gi (RArrayLoad ag (AVar i))
                , SIf (AVar gi)
                    [ SAssign c0 (RArrayLoad (AVar cnt) (AVar b))
                    , SAssign c1 (RBinOp CAdd (AVar c0) (AInt 1))
                    , SArrayWrite (AVar cnt) (AVar b) (AVar c1)
                    ]
                    []
                ]
            ] )
      -- 2. exclusive scan of the block counts, and the total
      , SAssign hasBlocks (RBinOp CLt (AInt 0) (AVar nb))
      , SIf (AVar hasBlocks)
          [ SArrayWrite (AVar off) (AInt 0) (AInt 0)
          , SAssign nbNum1 (RBinOp CSub (AVar nb) (AInt 1))
          , SLoop (LoopSpec [sb] [IVar nbNum1] Serial Nothing LoopPlain [])
              [ SAssign sbPrev (RAtom (AVar sb))
              , SAssign offPrev (RArrayLoad (AVar off) (AVar sbPrev))
              , SAssign cntPrev (RArrayLoad (AVar cnt) (AVar sbPrev))
              , SAssign offCur (RBinOp CAdd (AVar offPrev) (AVar cntPrev))
              , SAssign tj (RBinOp CAdd (AVar sb) (AInt 1))
              , SArrayWrite (AVar off) (AVar tj) (AVar offCur)
              ]
          , SAssign lastB (RBinOp CSub (AVar nb) (AInt 1))
          , SAssign offLast (RArrayLoad (AVar off) (AVar lastB))
          , SAssign cntLast (RArrayLoad (AVar cnt) (AVar lastB))
          , SAssign total (RBinOp CAdd (AVar offLast) (AVar cntLast))
          ]
          [ SAssign total (RAtom (AInt 0)) ]
      , SAssign outShp (RTuple [AVar total])
      , SAssign out (RArrayAlloc (AVar outShp))
      -- 3. copy each block's kept elements, in order, to its offset
      , SLoop (LoopSpec [b2] [IVar nb] par Nothing LoopPlain [])
          ( bounds b2 lo2 hi02 hiLt2 hi2 len2 ++
            [ SLoop (LoopSpec [k2] [IVar len2] Serial Nothing LoopPlain [])
                [ SAssign i2 (RBinOp CAdd (AVar lo2) (AVar k2))
                , SAssign gi2 (RArrayLoad ag (AVar i2))
                , SIf (AVar gi2)
                    ( [ SAssign p0 (RArrayLoad (AVar off) (AVar b2)) ]
                      ++ readXi ++
                      [ SArrayWrite (AVar out) (AVar p0) (AVar xi)
                      , SAssign p1 (RBinOp CAdd (AVar p0) (AInt 1))
                      , SArrayWrite (AVar off) (AVar b2) (AVar p1)
                      ] )
                    []
                ]
            ] )
      ]
    , AVar out
    )

-- | A filter operand that is a generate of rank two or more, possibly
-- reshaped: its shape and index function.  (A filter's result is in row-major
-- order, which a reshape keeps.)
filterRowsOf :: Exp Range -> Maybe (Exp Range, Exp Range)
filterRowsOf expr = case expr of
  EReshape _ _ e@EGenerate {} -> filterRowsOf e
  EGenerate _ shp fn
    | maybe False (>= 2) (shapeRankExp shp) -> Just (shp, fn)
  _ -> Nothing

-- | Two shape vectors written with the same variables and literals.
sameShapeExp :: Exp a -> Exp a -> Bool
sameShapeExp a b = case (a, b) of
  (EVec _ xs, EVec _ ys) -> length xs == length ys && and (zipWith same xs ys)
  _ -> False
  where
    same (EVar _ x) (EVar _ y) = x == y
    same (EInt _ x) (EInt _ y) = x == y
    same _ _ = False

-- | Filter whose guard is @generate sh g@ with @sh@ of rank two or more.  The
-- blocks are the rows of @sh@'s last axis, in order, so the result is the same
-- as 'lowerFilterFlat''s: the kept elements in source order.  The guard is
-- never materialised.  Each row's column loop has the form
-- "Language.Hydrangea.GuardBounds" looks for: a row-major index, the guard
-- computed from it, and @if guard then ...@.  So a guard with a conjunct
-- @k < e(row)@ runs each row only over its first @e(row)@ columns, and a
-- ragged rectangle costs its live cells, not its area.
lowerFilterRows :: Exp Range -> Exp Range -> Exp Range -> LowerM ([Stmt], Atom)
lowerFilterRows gShpExp gFn xsExp = do
  (ss, ashp) <- lowerExp gShpExp
  idx1 <- freshCVar "flt_idx"
  idx2 <- freshCVar "flt_idx2"
  mapM_ (`registerCType` CTTuple) [idx1, idx2]
  gi1 <- freshCVar "flt_gi"
  gi2 <- freshCVar "flt_gi2"
  flat1 <- freshCVar "flt_flat"
  flat2 <- freshCVar "flt_flat2"
  xi <- freshCVar "flt_xi"
  g1 <- inlineArrayFn gFn idx1 gi1
  g2 <- inlineArrayFn gFn idx2 gi2
  (sx, readX) <- case filterRowsOf xsExp of
    Just (xShp, xFn) | sameShapeExp xShp gShpExp -> do
      st <- inlineArrayFn xFn idx2 xi
      pure ([], st)
    _ -> do
      mGen <- peelToGenerate1D xsExp
      case mGen of
        Just genFn -> do
          st <- inlineArrayFn1D genFn flat2 xi
          pure ([], st)
        Nothing -> do
          (sxs, ax) <- lowerExp xsExp
          xsTy <- ctypeOfAtom ax
          case xsTy of
            CTArray t -> registerCType xi t
            _ -> pure ()
          pure (sxs, [SAssign xi (RArrayLoad ax (AVar flat2))])
  let prior = ss ++ sx
  (h1, g1') <- hoistZeroArgValueProcCallsWith prior g1
  (h2, g2') <- hoistZeroArgValueProcCallsWith (prior ++ h1) g2
  (h3, readX') <- hoistZeroArgValueProcCallsWith (prior ++ h1 ++ h2) readX
  elemTy <- ctypeOfAtom (AVar xi)
  initShp <- freshCVar "flt_initshp"
  rows <- freshCVar "flt_rows"
  w <- freshCVar "flt_w"
  outShp <- freshCVar "flt_outshp"
  out <- freshCVar "flt_out"
  rowsShp <- freshCVar "flt_rowshp"
  cnt <- freshCVar "flt_cnt"
  off <- freshCVar "flt_off"
  b <- freshCVar "flt_b"
  base <- freshCVar "flt_base"
  k <- freshCVar "flt_k"
  c0 <- freshCVar "flt_c0"
  c1 <- freshCVar "flt_c1"
  b2 <- freshCVar "flt_b2"
  base2 <- freshCVar "flt_base2"
  k2 <- freshCVar "flt_k2"
  p0 <- freshCVar "flt_p0"
  p1 <- freshCVar "flt_p1"
  sb <- freshCVar "flt_sb"
  nr1 <- freshCVar "flt_nr1"
  offPrev <- freshCVar "flt_offprev"
  cntPrev <- freshCVar "flt_cntprev"
  offCur <- freshCVar "flt_offcur"
  sb1 <- freshCVar "flt_sb1"
  hasRows <- freshCVar "flt_hasrows"
  lastR <- freshCVar "flt_lastr"
  offLast <- freshCVar "flt_offlast"
  cntLast <- freshCVar "flt_cntlast"
  total <- freshCVar "flt_total"
  mapM_ (`registerCType` CTInt64)
    [ rows, w, b, base, k, c0, c1, b2, base2, k2, p0, p1, sb, nr1, offPrev, cntPrev
    , offCur, sb1, lastR, offLast, cntLast, total, flat1, flat2 ]
  registerCType hasRows CTBool
  mapM_ (`registerCType` CTTuple) [initShp, outShp, rowsShp]
  registerCType cnt (CTArray CTInt64)
  registerCType off (CTArray CTInt64)
  registerArrayOf out elemTy
  let serialOnly = hasArrayLeaves elemTy
      -- Rows can differ in length by orders of magnitude.
      parRows
        | serialOnly = Serial
        | otherwise = Parallel (ParallelSpec ParallelGeneric (Just "schedule(dynamic, 64)") Nothing)
      -- At rank 2 the index is (row, column) itself: no division.
      rowIndex flatV idxV rowV baseV kv =
        [ SAssign flatV (RBinOp CAdd (AVar baseV) (AVar kv))
        , SAssign idxV (if shapeRankExp gShpExp == Just 2
                          then RTuple [AVar rowV, AVar kv]
                          else RFlatToNd (AVar flatV) ashp)
        ]
  pure
    ( ss ++ sx ++ h1 ++ h2 ++ h3 ++
      [ SAssign initShp (RShapeInit ashp)
      , SAssign rows (RShapeSize (AVar initShp))
      , SAssign w (RShapeLast ashp)
      , SAssign rowsShp (RTuple [AVar rows])
      , SAssign cnt (RArrayAlloc (AVar rowsShp))
      , SAssign off (RArrayAlloc (AVar rowsShp))
      -- 1. count per row
      , SLoop (LoopSpec [b] [IVar rows] parRows Nothing LoopPlain [])
          [ SAssign base (RBinOp CMul (AVar b) (AVar w))
          , SArrayWrite (AVar cnt) (AVar b) (AInt 0)
          , SLoop (LoopSpec [k] [IVar w] Serial Nothing LoopPlain [])
              ( rowIndex flat1 idx1 b base k ++ g1' ++
                [ SIf (AVar gi1)
                    [ SAssign c0 (RArrayLoad (AVar cnt) (AVar b))
                    , SAssign c1 (RBinOp CAdd (AVar c0) (AInt 1))
                    , SArrayWrite (AVar cnt) (AVar b) (AVar c1)
                    ]
                    []
                ] )
          ]
      -- 2. exclusive scan of the row counts, and the total
      , SAssign hasRows (RBinOp CLt (AInt 0) (AVar rows))
      , SIf (AVar hasRows)
          [ SArrayWrite (AVar off) (AInt 0) (AInt 0)
          , SAssign nr1 (RBinOp CSub (AVar rows) (AInt 1))
          , SLoop (LoopSpec [sb] [IVar nr1] Serial Nothing LoopPlain [])
              [ SAssign offPrev (RArrayLoad (AVar off) (AVar sb))
              , SAssign cntPrev (RArrayLoad (AVar cnt) (AVar sb))
              , SAssign offCur (RBinOp CAdd (AVar offPrev) (AVar cntPrev))
              , SAssign sb1 (RBinOp CAdd (AVar sb) (AInt 1))
              , SArrayWrite (AVar off) (AVar sb1) (AVar offCur)
              ]
          , SAssign lastR (RBinOp CSub (AVar rows) (AInt 1))
          , SAssign offLast (RArrayLoad (AVar off) (AVar lastR))
          , SAssign cntLast (RArrayLoad (AVar cnt) (AVar lastR))
          , SAssign total (RBinOp CAdd (AVar offLast) (AVar cntLast))
          ]
          [ SAssign total (RAtom (AInt 0)) ]
      , SAssign outShp (RTuple [AVar total])
      , SAssign out (RArrayAlloc (AVar outShp))
      -- 3. copy each row's kept elements, in order, to its offset
      , SLoop (LoopSpec [b2] [IVar rows] parRows Nothing LoopPlain [])
          [ SAssign base2 (RBinOp CMul (AVar b2) (AVar w))
          , SLoop (LoopSpec [k2] [IVar w] Serial Nothing LoopPlain [])
              ( rowIndex flat2 idx2 b2 base2 k2 ++ g2' ++
                [ SIf (AVar gi2)
                    ( [ SAssign p0 (RArrayLoad (AVar off) (AVar b2)) ]
                      ++ readX' ++
                      [ SArrayWrite (AVar out) (AVar p0) (AVar xi)
                      , SAssign p1 (RBinOp CAdd (AVar p0) (AInt 1))
                      , SArrayWrite (AVar off) (AVar b2) (AVar p1)
                      ] )
                    []
                ] )
          ]
      ]
    , AVar out
    )

-- | Elements per block in the parallel filter lowering.
filterBlock :: Integer
filterBlock = 4096

lowerMathUnOp :: UnOp -> Exp Range -> LowerM ([Stmt], Atom)
lowerMathUnOp op e = do
  (s, a) <- lowerExp e
  t <- freshCVar "t"
  registerCType t CTDouble
  pure (s ++ [SAssign t (RUnOp op a)], AVar t)

atomToIndexExpr :: Atom -> IndexExpr
atomToIndexExpr (AVar v) = IVar v
atomToIndexExpr (AInt n) = IConst n
atomToIndexExpr _ = IConst 0

-- | If @src@ names a function value (a binding present in the function
-- environment), alias @dst@ to the same definition and report 'True'.  This is
-- what makes function-valued parameters work: when a user function such as
-- @apply f a = map f a@ is inlined and @f@ is bound to an argument that is
-- itself a function (a top-level function, a lambda, or another function-valued
-- variable), @f@ becomes resolvable by the function-inlining helpers at its use
-- sites.  No value-level assignment is emitted, because a function is not a
-- first-class C value.
aliasFnBinding :: CVar -> Atom -> LowerM Bool
aliasFnBinding dst (AVar v) = do
  mFn <- lookupFn v
  case mFn of
    Just (ps, b) -> registerFn dst ps b >> pure True
    Nothing      -> pure False
aliasFnBinding _ _ = pure False

bindCopyVar :: CVar -> Atom -> LowerM [Stmt]
bindCopyVar dst src = do
  isFn <- aliasFnBinding dst src
  if isFn
    then pure []
    else do
      -- Only propagate a concrete type when the source atom has one registered.
      -- For AVar atoms not yet in lsTypeEnv (e.g. array parameters inlined from
      -- a callee), ctypeOfAtom would return the CTInt64 default, incorrectly
      -- poisoning the destination's type in procTypeEnv and blocking later
      -- backward-propagation through RArrayLoad / RArrayShape.
      mSrcTy <- case src of
        AVar v  -> gets (M.lookup v . lsTypeEnv)
        _       -> Just <$> ctypeOfAtom src
      mapM_ (registerCType dst) mSrcTy
      propagatePairInfo dst src
      pure [SAssign dst (RAtom src)]

bindPatAtom :: Pat Range -> Atom -> LowerM [Stmt]
bindPatAtom (PVar _ v) src = bindCopyVar v src
bindPatAtom (PBound _ v _) src = bindCopyVar v src
bindPatAtom (PVec _ ps) src = bindPVecPats ps src
bindPatAtom (PPair _ p1 p2) src = do
  fstVar <- freshCVar "fst"
  sndVar <- freshCVar "snd"
  mPairTys <- pairElemTypes src
  let (fstRhs, sndRhs) = case mPairTys of
        Just (ct1, ct2) -> (RPairFst ct1 src, RPairSnd ct2 src)
        Nothing         -> (RProj 0 src,       RProj 1 src)
  fstStmts <- bindPatAtom p1 (AVar fstVar)
  sndStmts <- bindPatAtom p2 (AVar sndVar)
  pure $ [SAssign fstVar fstRhs, SAssign sndVar sndRhs] ++ fstStmts ++ sndStmts

bindAppliedPat :: Pat Range -> Exp Range -> Atom -> LowerM [Stmt]
bindAppliedPat pat arg src =
  case (pat, arg) of
    (PVec _ ps, EVec _ _) -> bindPVecPats ps src
    (PVec _ [p], _) -> do
      srcTy <- ctypeOfAtom src
      if srcTy == CTInt64
        then do
          tupleSrc <- freshCVar "idx1"
          bindStmts <- bindPVecPats [p] (AVar tupleSrc)
          pure $ [SAssign tupleSrc (RTuple [src])] ++ bindStmts
        else bindPVecPats [p] src
    _ -> bindPatAtom pat src

bindPVecPats :: [Pat Range] -> Atom -> LowerM [Stmt]
bindPVecPats pats src = concat <$> zipWithM bindElement [0..] pats
  where
    bindElement idx pat = do
      t <- freshCVar "p"
      let names = patVarNames pat
      when (idx == 0) $ propagateDenseLinearIndex t src
      scalar1D <- case idx of
        0 -> do
          hasDenseOrigin <- atomHasDenseLinearOrigin src
          explicitIntTy <- case src of
            AVar v -> gets $ (== Just CTInt64) . M.lookup v . lsTypeEnv
            _ -> pure False
          pure $ hasDenseOrigin && explicitIntTy
        _ -> pure False
      let projStmt
            | scalar1D = SAssign t (RAtom src)
            | otherwise = SAssign t (RProj idx src)
      -- An index component is an integer.  Recording it here keeps a body
      -- that returns a component unchanged (@fn [j, k] => j@) from leaving the
      -- generated array's element type unknown.
      registerCType t CTInt64
      case names of
        (pv:_) -> do
          registerCType pv CTInt64
          propagateDenseLinearIndex pv (AVar t)
          pure [projStmt, SAssign pv (RAtom (AVar t))]
        [] -> pure [projStmt]

-- | Rename occurrences of a variable inside atoms/rhs/statements.
-- Used to avoid accidental collisions between lowered temporaries and
-- parameter names when inlining user-defined functions.
renameVarInAtom :: CVar -> CVar -> Atom -> Atom
renameVarInAtom old new at =
  case at of
    AVar v | v == old -> AVar new
    AVecVar v | v == old -> AVecVar new
    _ -> at

renameVarInIndexExpr :: CVar -> CVar -> IndexExpr -> IndexExpr
renameVarInIndexExpr old new ie = case ie of
  IVar v | v == old -> IVar new
  IConst{} -> ie
  IAdd a b -> IAdd (renameVarInIndexExpr old new a) (renameVarInIndexExpr old new b)
  ISub a b -> ISub (renameVarInIndexExpr old new a) (renameVarInIndexExpr old new b)
  IMul a b -> IMul (renameVarInIndexExpr old new a) (renameVarInIndexExpr old new b)
  IDiv a b -> IDiv (renameVarInIndexExpr old new a) (renameVarInIndexExpr old new b)
  ITuple es -> ITuple (map (renameVarInIndexExpr old new) es)
  IProj i e -> IProj i (renameVarInIndexExpr old new e)
  IFlatToNd a b -> IFlatToNd (renameVarInIndexExpr old new a) (renameVarInIndexExpr old new b)
  INdToFlat a b -> INdToFlat (renameVarInIndexExpr old new a) (renameVarInIndexExpr old new b)
  ICall f args -> ICall f (map (renameVarInIndexExpr old new) args)
  _ -> ie

renameVarInRHS :: CVar -> CVar -> RHS -> RHS
renameVarInRHS old new = mapRHSAtoms (renameVarInAtom old new)

renameVarInReductionSpec :: CVar -> CVar -> ReductionSpec -> ReductionSpec
renameVarInReductionSpec old new (ReductionSpec acc initE redop) =
  let acc' = if acc == old then new else acc
      initE' = renameVarInIndexExpr old new initE
  in ReductionSpec acc' initE' redop

renameLoopSpec :: CVar -> CVar -> LoopSpec -> LoopSpec
renameLoopSpec old new (LoopSpec its bounds exec red role origins) =
  let its' = map (\t -> if t == old then new else t) its
      bounds' = map (renameVarInIndexExpr old new) bounds
      red' = fmap (renameVarInReductionSpec old new) red
      origins' = map (renameVarInIndexExpr old new) origins
  in LoopSpec its' bounds' exec red' role origins'

renameVarInStmt :: CVar -> CVar -> Stmt -> Stmt
renameVarInStmt old new stmt =
  case stmt of
    SAssign v rhs -> SAssign (if v == old then new else v) (renameVarInRHS old new rhs)
    SArrayWrite a b c -> SArrayWrite (renameVarInAtom old new a) (renameVarInAtom old new b) (renameVarInAtom old new c)
    SLoop spec body -> SLoop (renameLoopSpec old new spec) (map (renameVarInStmt old new) body)
    SParallelRegion body -> SParallelRegion (map (renameVarInStmt old new) body)
    SIf cond tBranch eBranch -> SIf (renameVarInAtom old new cond) (map (renameVarInStmt old new) tBranch) (map (renameVarInStmt old new) eBranch)
    SReturn a -> SReturn (renameVarInAtom old new a)
    SBreak -> SBreak

renameVarInStmts :: CVar -> CVar -> [Stmt] -> [Stmt]
renameVarInStmts old new = map (renameVarInStmt old new)

renameReadVarInStmt :: CVar -> CVar -> Stmt -> Stmt
renameReadVarInStmt old new stmt =
  case stmt of
    SAssign v rhs -> SAssign v (renameVarInRHS old new rhs)
    SArrayWrite arr idx val ->
      SArrayWrite arr (renameVarInAtom old new idx) (renameVarInAtom old new val)
    SLoop spec body ->
      SLoop (renameLoopSpec old new spec) (map (renameReadVarInStmt old new) body)
    SParallelRegion body ->
      SParallelRegion (map (renameReadVarInStmt old new) body)
    SIf cond tBranch eBranch ->
      SIf
        (renameVarInAtom old new cond)
        (map (renameReadVarInStmt old new) tBranch)
        (map (renameReadVarInStmt old new) eBranch)
    SReturn a -> SReturn (renameVarInAtom old new a)
    SBreak -> SBreak

renameReadVarInStmts :: CVar -> CVar -> [Stmt] -> [Stmt]
renameReadVarInStmts old new = map (renameReadVarInStmt old new)

------------------------------------------------------------------------
-- Scatter target privatization
------------------------------------------------------------------------

-- | Allocate a private copy of an array and fill it with that array's current
-- contents, returning the copy's variable and the statements that build it.
--
-- The fill is an IR loop rather than a runtime memcpy call so that the usual
-- pipeline still applies: it vectorizes, and (because the buffer is marked
-- fresh and write-once) it is eligible for 'hoistLoopArrayTemps' inside an
-- @iterate@.  Its 'LoopCopy' role keeps it serial: the C compiler turns it
-- into a memcpy, which is cheaper than an OpenMP region for the buffer sizes
-- that get snapshotted.
snapshotArray :: Atom -> LowerM (CVar, [Stmt])
snapshotArray src = do
  shpV  <- freshCVar "snap_shp"
  nV    <- freshCVar "snap_n"
  snapV <- freshCVar "snap"
  elemV <- freshCVar "snap_elem"
  k     <- freshIterVar "k"
  srcTy <- ctypeOfAtom src
  let elemTy = case srcTy of
        CTArray et -> et
        _          -> CTInt64
  registerCType shpV CTTuple
  registerCType nV CTInt64
  registerCType elemV elemTy
  registerArrayOf snapV elemTy
  markArrayFreshWriteOnce snapV
  markContiguousWriteArray snapV
  pure
    ( snapV
    , [ SAssign shpV (RArrayShape src)
      , SAssign snapV (RArrayAlloc (AVar shpV))
      , SAssign nV (RShapeSize (AVar shpV))
      , SLoop (LoopSpec [k] [atomToIndexExpr (AVar nV)] Serial Nothing LoopCopy [])
          [ SAssign elemV (RArrayLoad src (AVar k))
          , SArrayWrite (AVar snapV) (AVar k) (AVar elemV)
          ]
      ]
    )

-- | Lower a scatter's defaults to a buffer the scatter may write in place.
--
-- A scatter builds a new array, but its lowering writes straight into the
-- defaults buffer, which is only faithful when nothing else can observe that
-- buffer afterwards.  So the scatter writes into @hyd_array_own(t)@: @t@
-- itself when its storage is unshared, and a private copy otherwise.
-- 'Language.Hydrangea.Ownership'
-- resolves it at codegen: when @t@ dies at the scatter the reference moves
-- in, and the runtime count decides between writing in place and copying;
-- when @t@ is still read afterwards (by the program, or by the scatter's own
-- streams) it is retained first, so the count is at least 2 and the scatter
-- gets a copy.  A top-level value's cache and a view each hold a reference
-- too, so neither is ever written in place.
--
-- A target the defaults expression has just allocated (or owned) is
-- unshared by construction, so it is used as is: that keeps the allocation
-- facts later passes key on the variable.
lowerScatterTarget :: (Exp Range -> LowerM ([Stmt], Atom)) -> Exp Range -> LowerM ([Stmt], Atom)
lowerScatterTarget lower defaultsExp = do
  (sd, ad) <- lower defaultsExp
  case ad of
    AVar t | not (freshlyOwned t sd) -> do
      dst <- freshCVar "own"
      -- A target is an array even where its own type is still unknown (an
      -- unannotated parameter); CFGTyping carries this back to @t@.
      ty <- ctypeOfAtom ad
      registerCType dst $ case ty of
        CTArray _ -> ty
        _         -> CTArray CTInt64
      -- No other live array is this buffer (see 'Language.Hydrangea.Ownership'),
      -- which is what Parallelize reads these facts as: the scatter loop has
      -- its destination to itself, as it had the copy this replaces.
      markArrayFreshWriteOnce dst
      pure (sd ++ [SAssign dst (RCall "hyd_array_own" [ad])], AVar dst)
    _ -> pure (sd, ad)
  where
    freshlyOwned t sd =
      not (null [() | SAssign v rhs <- sd, v == t, ownsResult rhs])
        && length [() | SAssign v _ <- sd, v == t] == 1
    ownsResult rhs = case rhs of
      RArrayAlloc _ -> True
      RCall "hyd_array_own" _ -> True
      _ -> False

-- | Index an array by its flat offset wherever the lowering indexed it by an
-- index tuple.  A scatter's index stream can hold tuples (@fn [k] => [k]@,
-- or a 2-D target's @[r, c]@), and every scatter form loads and writes its
-- target at the index as given, so each such access gets
-- @shp = shape(a); flat = nd_to_flat(idx, shp)@ in front of it.
flattenTupleIndices :: Map CVar CType -> [Stmt] -> LowerM [Stmt]
flattenTupleIndices typeEnv body = goBlock body
  where
    tys = recoverProcTypeEnv M.empty M.empty (mkProc "" [] body) { procTypeEnv = typeEnv }
    isTuple v = M.lookup v tys == Just CTTuple
    goBlock = fmap concat . mapM goStmt
    goStmt stmt = case stmt of
      SAssign x (RArrayLoad a (AVar t)) | isTuple t -> do
        (pre, flat) <- flatten a t
        pure (pre ++ [SAssign x (RArrayLoad a flat)])
      SArrayWrite a (AVar t) v | isTuple t -> do
        (pre, flat) <- flatten a t
        pure (pre ++ [SArrayWrite a flat v])
      SLoop spec b -> (\b' -> [SLoop spec b']) <$> goBlock b
      SParallelRegion b -> (\b' -> [SParallelRegion b']) <$> goBlock b
      SIf c thn els -> (\t' e' -> [SIf c t' e']) <$> goBlock thn <*> goBlock els
      _ -> pure [stmt]
    flatten a t = do
      shp <- freshCVar "ishp"
      flat <- freshCVar "iflat"
      registerCType shp CTTuple
      registerCType flat CTInt64
      pure ([SAssign shp (RArrayShape a), SAssign flat (RNdToFlat (AVar t) (AVar shp))], AVar flat)

-- | Move each scatter's @dst = hyd_array_own(t)@ down to the first statement
-- that uses @dst@, normally the scatter loop itself.
--
-- 'lowerScatterTarget' emits the @own@ right after the defaults, but the
-- scatter's operands are lowered after that, and materialised streams (a
-- @gather@ of the target, say) read @t@.  A read of @t@ after the @own@ keeps
-- @t@ alive there, so the target would be copied.  Past those reads, @t@ can
-- die at the @own@ and the scatter writes in place, after every stream has
-- been computed.  The move stops early at anything that assigns @t@ or
-- leaves the block.
sinkScatterOwns :: [Stmt] -> [Stmt]
sinkScatterOwns = foldr step []
  where
    step stmt rest = case stmt of
      SAssign x (RCall "hyd_array_own" [AVar t]) -> place x t stmt rest
      SLoop spec body -> SLoop spec (sinkScatterOwns body) : rest
      SParallelRegion body -> SParallelRegion (sinkScatterOwns body) : rest
      SIf c thn els -> SIf c (sinkScatterOwns thn) (sinkScatterOwns els) : rest
      _ -> stmt : rest

    place x t own rest = case rest of
      next : more
        | passable next,
          x `S.notMember` usedVarsStmt next,
          S.null (S.fromList [x, t] `S.intersection` definedVarsStmt next) ->
            next : place x t own more
      _ -> own : rest

    passable stmt = case stmt of
      SReturn _ -> False
      SBreak -> False
      _ -> True

-- | Break a read-write aliasing hazard inside a scatter.
--
-- A scatter denotes \"evaluate the index\/value\/guard streams, then apply the
-- writes to a copy of the defaults\", but we execute it in place, writing
-- straight into the defaults buffer.  That is only faithful while nothing in
-- the loop body /reads/ that buffer: if a stream does, later iterations
-- observe earlier iterations' writes and the scatter silently degrades from a
-- snapshot-then-write (Jacobi) step into a cascading (Gauss-Seidel) one.
-- Fusing a producer that reads the target into the scatter makes this
-- reachable from source.
--
-- So when the streams do read the target, snapshot it and point their reads at
-- the snapshot.  The accumulator's own read-modify-write must keep addressing
-- the live buffer, so only the stream statements handed in here are redirected
-- -- never the combine.
--
-- The snapshot is O(target); materialising the streams instead would be
-- O(iteration space).  Which is cheaper depends on the program, and only the
-- former is available once the streams have already been fused in.
privatizeScatterStreams :: Atom -> [Stmt] -> [[Stmt]] -> LowerM ([[Stmt]], [Stmt])
privatizeScatterStreams = privatizePhaseStreams False S.empty

-- | 'privatizeScatterStreams' for one phase of a phased scatter.  @written@
-- says an earlier phase has written the target, and @later@ holds the
-- variables the later phases read.  A defaults variable @t@ in @later@ is
-- live past @own(t)@, so the target is a copy and @t@ needs no snapshot.
privatizePhaseStreams :: Bool -> Set CVar -> Atom -> [Stmt] -> [[Stmt]] -> LowerM ([[Stmt]], [Stmt])
privatizePhaseStreams written later target defs groups = case target of
  AVar _ | not (S.null touched) -> do
      (snapV, setup) <- snapshotArray target
      let redirect g = foldr (\a acc -> renameReadVarInStmts a snapV acc) g (S.toList touched)
      pure (map redirect groups, setup)
  _ -> pure (groups, [])
  where
    touched =
      (S.unions (map usedVarsStmts groups) `S.intersection` targetAliasesWith written target defs)
        `S.difference` assignedVars
        `S.difference` (later `S.intersection` ownSources)
    assignedVars = S.fromList [v | SAssign v _ <- concat groups]
    ownSources = S.fromList
      [src | SAssign w (RCall "hyd_array_own" [AVar src]) <- defs, AVar w == target]

-- | Names that certainly denote the same buffer as @target@ here: the target
-- itself, anything copied from it, and any other call to the same zero-argument
-- value proc (those are cached, so every call returns one shared buffer).
--
-- A target made by 'lowerScatterTarget' as @hyd_array_own(t)@ may be @t@'s
-- own buffer, so @t@'s aliases count too.  Redirecting the streams' reads of
-- @t@ to a snapshot also keeps @t@ from being read after the scatter starts,
-- which is what lets it die at the @own@ and be written in place.
--
-- That holds only while the owned buffer is unwritten.  Once an earlier
-- scatter in @defs@ has written it (@scatter c (scatter c t ...) ...@), it
-- no longer holds @t@'s value, and a snapshot of it would show the streams
-- the earlier writes.  Their reads of @t@ then stay reads of @t@, which keeps
-- @t@ alive past the @own@, so the @own@ copies.
targetAliases :: Atom -> [Stmt] -> Set CVar
targetAliases = targetAliasesWith False

-- | 'targetAliases', told whether something outside @defs@ (an earlier phase)
-- has already written the target.
targetAliasesWith :: Bool -> Atom -> [Stmt] -> Set CVar
targetAliasesWith written target defs = case target of
  AVar t ->
    let viaCall = case listToMaybe [f | SAssign w (RCall f []) <- defs, w == t] of
          Just fn -> S.fromList [w | SAssign w (RCall f' []) <- defs, f' == fn]
          Nothing -> S.empty
        writtenAfterOwn = written || any writes defs
        writes s = case s of
          SAssign w _ | w == t -> False
          _ -> t `S.member` definedVarsStmt s
        viaOwn
          | writtenAfterOwn = S.empty
          | otherwise =
              S.unions [targetAliases src defs | SAssign w (RCall "hyd_array_own" [src]) <- defs, w == t]
        direct = S.insert t viaCall
        viaCopy = S.fromList [w | SAssign w (RAtom (AVar v)) <- defs, v `S.member` direct]
    in direct `S.union` viaCopy `S.union` viaOwn
  _ -> S.empty

-- | 'privatizeScatterStreams' for scatters whose streams are already
-- materialised arrays: there are no statements to rewrite, just operand atoms
-- that may name the target buffer itself (@scatter c p p vals@).
privatizeScatterOperands :: Atom -> [Stmt] -> [Atom] -> LowerM ([Atom], [Stmt])
privatizeScatterOperands target defs operands
  | not (any aliased operands) = pure (operands, [])
  | otherwise = do
      (snapV, setup) <- snapshotArray target
      pure (map (\a -> if aliased a then AVar snapV else a) operands, setup)
  where
    aliases = targetAliases target defs
    aliased (AVar v) = S.member v aliases
    aliased _        = False

-- | Group phases by source shape (ignoring source positions), keeping the
-- order in which each shape first appears.
groupPhasesByShape :: [ScatterGenPhase Range] -> [[ScatterGenPhase Range]]
groupPhasesByShape [] = []
groupPhasesByShape (p : ps) =
  let (same, rest) = partition (\q -> key q == key p) ps
  in (p : same) : groupPhasesByShape rest
  where
    key q = () <$ sgpShape q

-- | One loop over a group's shared 1-D source shape.  The body evaluates each
-- phase's route, value and guard for the index and then applies that phase's
-- read-modify-write to the target.
lowerPhaseGroup
  :: [Stmt] -> Atom -> Exp Range -> Bool -> Set CVar -> [ScatterGenPhase Range] -> LowerM [Stmt]
lowerPhaseGroup _ _ _ _ _ [] = pure []
lowerPhaseGroup sd ad combExp written later grp@(p0 : _) = do
  (sshp, ashp) <- lowerExp (sgpShape p0)
  n <- freshCVar "n"
  i <- freshIterVar "i"
  (hoisted, parts) <- foldM (lowerPhase i) ([], []) grp
  (kernels, snapSetup) <-
    privatizePhaseStreams written later ad (sd ++ hoisted) [k | (k, _, _) <- parts]
  let body = concat
        [ k ++ maybe upd (\g -> [SIf g upd []]) mGuard
        | (k, (_, mGuard, upd)) <- zip kernels parts ]
  pure ( sshp ++ hoisted ++ snapSetup
       ++ [ SAssign n (RShapeSize ashp)
          , SLoop (LoopSpec [i] [atomToIndexExpr (AVar n)] Serial Nothing LoopPlain []) body
          ] )
  where
    lowerPhase i (hoisted, parts) (ScatterGenPhase _ idxFnExp valFnExp mGuardFnExp) = do
      val <- freshCVar "val"
      oldVal <- freshCVar "old"
      newVal <- freshCVar "new"
      idx <- freshCVar "idx"
      combStmts <- inlineScatterCombine ad combExp val oldVal newVal
      routeStmts <- inlineArrayFn1D idxFnExp i idx
      valStmts <- inlineArrayFn1D valFnExp i val
      (guardStmts, mGuard) <- case mGuardFnExp of
        Nothing -> pure ([], Nothing)
        Just guardFnExp -> do
          guardVal <- freshCVar "guard"
          gs <- inlineArrayFn1D guardFnExp i guardVal
          pure (gs, Just (AVar guardVal))
      (calls, kernel) <- hoistZeroArgValueProcCallsWith (sd ++ hoisted) (routeStmts ++ valStmts ++ guardStmts)
      pure (hoisted ++ calls, parts ++ [(kernel, mGuard, scatterCombineWrite ad (AVar idx) oldVal newVal combStmts)])

-- | 'forM' over a scatter's phases, run last to first.  Each step learns
-- whether an earlier phase exists (every phase writes the target) and which
-- variables the later phases' statements use.  The results are in phase order.
forPhasesBackward :: Monad m => [a] -> (Bool -> Set CVar -> a -> m [Stmt]) -> m [[Stmt]]
forPhasesBackward xs f = fst <$> foldM step ([], S.empty) (reverse (zip [0 :: Int ..] xs))
  where
    step (acc, later) (k, x) = do
      s <- f (k > 0) later x
      pure (s : acc, later `S.union` usedVarsStmts s)

hoistZeroArgValueProcCalls :: [Stmt] -> LowerM ([Stmt], [Stmt])
hoistZeroArgValueProcCalls = hoistZeroArgValueProcCallsWith []

-- | 'hoistZeroArgValueProcCalls', reusing the calls already made in
-- @priorStmts@.  A cached zero-argument procedure returns the same buffer on
-- every call, so reusing its name keeps that aliasing visible to
-- 'privatizeScatterStreams'.
hoistZeroArgValueProcCallsWith :: [Stmt] -> [Stmt] -> LowerM ([Stmt], [Stmt])
hoistZeroArgValueProcCallsWith priorStmts stmts = go seedCache M.empty [] [] stmts
  where
    seedCache = M.fromList [(f, v) | SAssign v (RCall f []) <- priorStmts]
    go _ _ hoisted acc [] = pure (reverse hoisted, reverse acc)
    go procCache subst hoisted acc (stmt:rest) = do
      let stmt' = foldl' (\s (old, new) -> renameVarInStmt old new s) stmt (M.toList subst)
      case stmt' of
        SAssign v (RCall f []) -> do
          isValueProc <- gets (S.member f . lsValueProcs)
          if isValueProc
            then case M.lookup f procCache of
              Just cachedVar ->
                go procCache (M.insert v cachedVar subst) hoisted acc rest
              Nothing -> do
                cachedVar <- freshCVar (f <> "_cache")
                let callStmt = SAssign cachedVar (RCall f [])
                    procCache' = M.insert f cachedVar procCache
                    subst' = M.insert v cachedVar subst
                go procCache' subst' (callStmt : hoisted) acc rest
            else
              go procCache subst hoisted (stmt' : acc) rest
        _ ->
          go procCache subst hoisted (stmt' : acc) rest

reductionRedopFromBinOp :: BinOp -> Maybe Redop
reductionRedopFromBinOp bop = case bop of
  CAdd  -> Just RAdd
  CAddF -> Just RAddNeg0
  CMul  -> Just RMul
  CMulF -> Just RMul
  _     -> Nothing

-- | The reduction spec for a step whose accumulator starts at @ai@.  Float
-- addition is 'RAddNeg0' (partial results seeded at the exact identity
-- -0.0) unless @ai@ is a float literal other than -0.0, which makes the
-- built-in +0.0 seed exact too (see 'Redop').
reductionSpecFor :: CVar -> Atom -> Maybe Redop -> Maybe ReductionSpec
reductionSpecFor acc ai = fmap (ReductionSpec acc (atomToIndexExpr ai) . seeded)
  where
    seeded RAddNeg0 | AFloat x <- ai, not (isNegativeZero x) = RAdd
    seeded op = op

-- | Lower one reduction step.  The step carries a 'Redop' (licensing
-- privatised and SIMD partial results) only when the combine is a
-- primitive operator, directly or through a binding @f x y = x op y@
-- ('combineOperator').  Any other combine is a fold in order, even when its
-- inlined body ends in @acc + e@ ('lowerBlockReduce1D' handles combines
-- declared regroupable).
lowerReductionStep :: Exp Range -> CVar -> CVar -> LowerM ([Stmt], Maybe Redop)
lowerReductionStep fnExp acc elem' = do
  mOp <- combineOperator fnExp
  case mOp of
    Just op ->
      let bop = lowerBinOp op
      in pure ([SAssign acc (RBinOp bop (AVar acc) (AVar elem'))], reductionRedopFromBinOp bop)
    Nothing -> do
      stmts <- inlineBinaryFn fnExp acc elem' acc
      pure (stmts, Nothing)

-- | Whether a combine is declared regroupable (@let regroup f x y = ...@),
-- named or written in place.
combineDeclaredRegroup :: Exp Range -> LowerM Bool
combineDeclaredRegroup fnExp = case fnExp of
  EVar _ name -> gets (S.member name . lsRegroupFns)
  ELetIn _ (Dec _ n _ _ ann _) (EVar _ n') | n == n' -> pure (decAnnRegroup ann)
  _ -> pure False

-- | A 1-D reduction of @n@ elements whose combine is declared regroupable but
-- is not a primitive operator, so it has no OpenMP reduction.  Blocks of
-- 'reduceBlock' elements are folded in parallel, each starting from its own
-- first element (no identity is needed), and the partial results are then
-- folded into the initial value in block order.  A regroupable combine may
-- group its contributions in any way, so this is one of the reduction's
-- results.  @elemAt i v@ computes element @i@ into @v@.  Leaves the result in
-- @acc@; 'Nothing' when the combine is not regroupable or the accumulator is
-- not a scalar.
lowerBlockReduce1D
  :: Exp Range -> Atom -> Atom -> (CVar -> CVar -> LowerM [Stmt]) -> CVar
  -> LowerM (Maybe [Stmt])
lowerBlockReduce1D fnExp initAtom n elemAt acc = do
  regroup <- combineDeclaredRegroup fnExp
  accTy <- ctypeOfAtom initAtom
  if not regroup || accTy `notElem` [CTInt64, CTDouble, CTBool]
    then pure Nothing
    else do
      let int64Var name = do
            v <- freshCVar name
            registerCType v CTInt64
            pure v
      nb <- int64Var "red_nb"
      nbNum <- int64Var "red_nbnum"
      b <- int64Var "red_b"
      lo <- int64Var "red_lo"
      hi0 <- int64Var "red_hi0"
      hi <- int64Var "red_hi"
      len <- int64Var "red_len"
      rest <- int64Var "red_rest"
      start <- int64Var "red_start"
      k <- int64Var "red_k"
      i <- int64Var "red_i"
      sb <- int64Var "red_sb"
      nbShp <- freshCVar "red_nbshp"
      parts <- freshCVar "red_parts"
      hiLt <- freshCVar "red_hilt"
      part <- freshCVar "red_part"
      e0 <- freshCVar "red_e0"
      e <- freshCVar "red_e"
      p <- freshCVar "red_p"
      registerCType nbShp CTTuple
      registerArrayOf parts accTy
      registerCType hiLt CTBool
      mapM_ (`registerCType` accTy) [part, e0, e, p, acc]
      firstStmts <- elemAt lo e0
      elemStmts <- elemAt i e
      foldStmts <- inlineBinaryFn fnExp part e part
      combineStmts <- inlineBinaryFn fnExp acc p acc
      let blk = AInt reduceBlock
          serial bound iter body = SLoop (LoopSpec [iter] [atomToIndexExpr (AVar bound)] Serial Nothing LoopFold []) body
          par = Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
      pure $ Just
        [ SAssign nbNum (RBinOp CAdd n (AInt (reduceBlock - 1)))
        , SAssign nb (RBinOp CDiv (AVar nbNum) blk)
        , SAssign nbShp (RTuple [AVar nb])
        , SAssign parts (RArrayAlloc (AVar nbShp))
        , SLoop (LoopSpec [b] [IVar nb] par Nothing LoopPlain [])
            ( [ SAssign lo (RBinOp CMul (AVar b) blk)
              , SAssign hi0 (RBinOp CAdd (AVar lo) blk)
              , SAssign hiLt (RBinOp CLt (AVar hi0) n)
              , SIf (AVar hiLt) [SAssign hi (RAtom (AVar hi0))] [SAssign hi (RAtom n)]
              , SAssign len (RBinOp CSub (AVar hi) (AVar lo))
              , SAssign rest (RBinOp CSub (AVar len) (AInt 1))
              , SAssign start (RBinOp CAdd (AVar lo) (AInt 1))
              ]
              ++ firstStmts
              ++ [ SAssign part (RAtom (AVar e0))
                 , serial rest k
                     ( SAssign i (RBinOp CAdd (AVar start) (AVar k))
                         : elemStmts ++ foldStmts )
                 , SArrayWrite (AVar parts) (AVar b) (AVar part)
                 ] )
        , SAssign acc (RAtom initAtom)
        , serial nb sb
            ( SAssign p (RArrayLoad (AVar parts) (AVar sb)) : combineStmts )
        ]

-- | Elements per block in the parallel lowering of a regroupable reduction.
reduceBlock :: Integer
reduceBlock = 4096

-- | The primitive operator a combine denotes: the operator itself, or a
-- binding @f x y = x op y@ of it (named, or written in place as
-- @let f x y = x op y in f@).  These accumulations may be regrouped.
combineOperator :: Exp Range -> LowerM (Maybe (Operator Range))
combineOperator fnExp = case fnExp of
  EOp _ op -> pure (Just op)
  EVar _ name -> maybe Nothing (uncurry operatorBinding) <$> lookupFn name
  ELetIn _ (Dec _ n ps _ _ b) (EVar _ n') | n == n' -> pure (operatorBinding ps b)
  _ -> pure Nothing
  where
    operatorBinding ps b = case (ps, b) of
      ([PVar _ x, PVar _ y], EBinOp _ (EVar _ bx) op (EVar _ by)) | bx == x, by == y -> Just op
      _ -> Nothing

-- | Inline a scatter combine into @target@'s update.  Unless the combine is
-- a regroupable operator, the target is marked 'afOrderedAccum' so the
-- parallelizer keeps its updates in order (atomically or by compare and
-- swap) instead of privatising partial results.
inlineScatterCombine :: Atom -> Exp Range -> CVar -> CVar -> CVar -> LowerM [Stmt]
inlineScatterCombine target combExp val oldVal newVal = do
  mOp <- combineOperator combExp
  let regroupable = maybe False (\op -> reductionRedopFromBinOp (lowerBinOp op) /= Nothing) mOp
  case target of
    AVar v | not regroupable -> recordArrayFact v $ \fact -> fact { afOrderedAccum = True }
    _ -> pure ()
  inlineBinaryFn combExp val oldVal newVal

-- | Returns True when the given shape expression is a 1-element vector,
-- meaning the array is 1-dimensional. Used to skip hyd_flat_to_nd in scatter
-- loops, replacing it with the raw loop counter.
is1DShapeExp :: Exp a -> Bool
is1DShapeExp (EVec _ [_]) = True
is1DShapeExp _            = False

-- | Rank-1 test that also accepts @shape_of xs@ for a 1-D @xs@, using the
-- ranks inference recorded.
is1DShapeM :: Exp a -> LowerM Bool
is1DShapeM shpExp = (== Just 1) <$> shapeRankM shpExp

-- | Does an expression mention the variable @v@?  Cheap: only the forms that
-- appear in index arithmetic are inspected, anything else counts as no.
expMentionsVar :: Var -> Exp a -> Bool
expMentionsVar v = go
  where
    go e = case e of
      EVar _ w        -> w == v
      EIndex _ i a    -> go i || go a
      ECheckIndex _ i d a -> go i || go d || go a
      EGather _ i a   -> go i || go a
      EBinOp _ l _ r  -> go l || go r
      EUnOp _ _ e1    -> go e1
      ENeg _ e1       -> go e1
      EVec _ es       -> any go es
      EApp _ f x      -> go f || go x
      EProj _ _ e1    -> go e1
      EIfThen _ c t   -> go c || go t
      EIfThenElse _ c t e1 -> go c || go t || go e1
      _               -> False

-- | Extract the single variable bound by a simple (PVar/PBound) pattern.
patVar :: Pat a -> Maybe Var
patVar (PVar _ v)     = Just v
patVar (PBound _ v _) = Just v
patVar _              = Nothing

-- | The core scatter update at @dst[idxAtom]@: read the current value into
-- @oldVal@, run @combStmts@ (which computes @newVal@ from @val@ and @oldVal@),
-- then write @newVal@ back.
scatterCombineWrite :: Atom -> Atom -> CVar -> CVar -> [Stmt] -> [Stmt]
scatterCombineWrite dst idxAtom oldVal newVal combStmts =
  [ SAssign oldVal (RArrayLoad dst idxAtom) ]
  ++ combStmts
  ++ [ SArrayWrite dst idxAtom (AVar newVal) ]

-- | Lowering for the four scan variants.  @reverse'@ traverses the array
-- right-to-left, writing at @ix = n-1-k@; @inclusive@ writes the /updated/
-- accumulator after each step rather than the accumulator from before it.
-- @prefix@ names the generated variables so each variant stays distinguishable.
lowerScanFamily
  :: ByteString -> Bool -> Bool
  -> Exp Range -> Exp Range -> Exp Range
  -> LowerM ([Stmt], Atom)
lowerScanFamily prefix reverse' inclusive fnExp initExp arrExp = do
  (si, ai) <- lowerExp initExp
  (sa, aa) <- lowerExp arrExp
  shp    <- freshCVar (prefix <> "_shp")
  n      <- freshCVar (prefix <> "_n")
  outArr <- freshCVar (prefix <> "_arr")
  acc    <- freshCVar (prefix <> "_acc")
  k      <- freshCVar (prefix <> "_k")
  elem'  <- freshCVar (prefix <> "_elem")
  accTy  <- ctypeOfAtom ai
  -- Only register concrete types; CTUnknown must not enter procTypeEnv.
  when (accTy /= CTUnknown) $ do
    registerCType acc accTy
    registerArrayOf outArr accTy
  propagatePairInfo acc ai
  bodyStmts <- inlineBinaryFn fnExp acc elem' acc
  (idxAtom, dirPrelude, loopPrelude) <-
    if reverse'
      then do
        n1 <- freshCVar (prefix <> "_n1")
        ix <- freshCVar (prefix <> "_ix")
        pure ( AVar ix
             , [ SAssign n1 (RBinOp CSub (AVar n) (AInt 1)) ]
             , [ SAssign ix (RBinOp CSub (AVar n1) (AVar k)) ] )
      else pure (AVar k, [], [])
  let loadElem = SAssign elem' (RArrayLoad aa idxAtom)
      writeOut = SArrayWrite (AVar outArr) idxAtom (AVar acc)
      stepBody
        | inclusive = loopPrelude ++ [loadElem] ++ bodyStmts ++ [writeOut]
        | otherwise = loopPrelude ++ [loadElem, writeOut] ++ bodyStmts
  pure ( si ++ sa
       ++ [ SAssign shp (RArrayShape aa)
          , SAssign n (RShapeLast (AVar shp)) ]
       ++ dirPrelude
       ++ [ SAssign outArr (RArrayAlloc (AVar shp))
          , SAssign acc (RAtom ai)
          , SLoop (LoopSpec [k] [atomToIndexExpr (AVar n)] Serial Nothing LoopFold [])
              stepBody
          ]
       , AVar outArr
       )

-- | Lowering for @foldl@ and @foldl_while@ over the three source forms
-- (@fill@, @generate@, and a materialised array).  @mPred@ is 'Nothing' for a
-- plain fold; @Just predExp@ adds the early-exit guard @predStmts ++ break@ that
-- turns it into @foldl_while@.  The accumulator loops in @foldl_acc@ and the
-- result is @AVar acc@.
lowerFold
  :: Maybe (Exp Range) -> Exp Range -> Exp Range -> Exp Range
  -> LowerM ([Stmt], Atom)
lowerFold mPred fnExp initExp arrExp = do
  (si, ai) <- lowerExp initExp
  acc   <- freshCVar "foldl_acc"
  k     <- freshCVar "foldl_k"
  elem' <- freshCVar "foldl_elem"
  propagatePairInfo acc ai
  bodyStmts <- inlineBinaryFn fnExp acc elem' acc
  -- foldl_while prefixes each iteration with a predicate test that breaks the
  -- loop before processing the next element; a plain foldl has no guard.
  guardStmts <- case mPred of
    Nothing -> pure []
    Just predExp -> do
      predV <- freshCVar "foldl_pred"
      predStmts <- inlineScalarFn predExp acc predV
      pure (predStmts ++ [SIf (AVar predV) [] [SBreak]])
  let foldLoop bnd body = SLoop (LoopSpec [k] [bnd] Serial Nothing LoopFold []) body
  case arrExp of
    -- fill: the element is a constant, assigned once before the loop.
    EFill _ shapeExp valExp -> do
      (sv, av) <- lowerExp valExp
      let loopBody = guardStmts ++ bodyStmts
      case shapeLength1DExp shapeExp of
        Just lenExp -> do
          (sl, alen) <- lowerExp lenExp
          pure ( si ++ sl ++ sv
               ++ [ SAssign acc   (RAtom ai)
                  , SAssign elem' (RAtom av)
                  , foldLoop (atomToIndexExpr alen) loopBody
                  ]
               , AVar acc )
        Nothing -> do
          (ss, as') <- lowerExp shapeExp
          n <- freshCVar "foldl_n"
          pure ( si ++ ss ++ sv
               ++ [ SAssign n     (RShapeSize as')
                  , SAssign acc   (RAtom ai)
                  , SAssign elem' (RAtom av)
                  , foldLoop (atomToIndexExpr (AVar n)) loopBody
                  ]
               , AVar acc )
    -- generate: inline the generator body into the loop; no temporary array.
    EGenerate _ shapeExp genFnExp -> do
      (ss, as') <- lowerExp shapeExp
      n <- freshCVar "foldl_n"
      genStmts <- inlineArrayFn1D genFnExp k elem'
      pure ( si ++ ss
           ++ [ SAssign n   (RShapeSize as')
              , SAssign acc (RAtom ai)
              , foldLoop (atomToIndexExpr (AVar n)) (guardStmts ++ genStmts ++ bodyStmts)
              ]
           , AVar acc )
    -- materialised array: load each element from the array.
    _ -> do
      (sa, aa) <- lowerExp arrExp
      shp <- freshCVar "foldl_shp"
      n   <- freshCVar "foldl_n"
      pure ( si ++ sa
           ++ [ SAssign shp (RArrayShape aa)
              , SAssign n (RShapeLast (AVar shp))
              , SAssign acc (RAtom ai)
              , foldLoop (atomToIndexExpr (AVar n))
                  (guardStmts ++ [SAssign elem' (RArrayLoad aa (AVar k))] ++ bodyStmts)
              ]
           , AVar acc )

inlineArrayFn :: Exp Range -> CVar -> CVar -> LowerM [Stmt]
inlineArrayFn fnExp paramVar resultVar = case fnExp of
  EVar _ name -> do
    mFn <- lookupFn name
    case mFn of
      Just ([pat], body) -> do
        (stmts, atom) <- lowerExp body
        case pat of
          _ | Just x <- patVar pat -> do
            px <- freshCVar "p"
            let stmts' = renameVarInStmts x px stmts
                atom' = renameVarInAtom x px atom
            atomTy <- ctypeOfAtom atom'
            registerCType resultVar atomTy
            propagatePairInfo resultVar atom'
            bindParam <- bindCopyVar px (AVar paramVar)
            pure $ bindParam ++ stmts' ++ [SAssign resultVar (RAtom atom')]
          PVec _ ps -> do
            paramTy <- ctypeOfAtom (AVar paramVar)
            binds <-
              case (ps, paramTy) of
                ([_], CTInt64) -> do
                  tupleParam <- freshCVar "idx1"
                  bindStmts <- bindPVecPats ps (AVar tupleParam)
                  pure $ [SAssign tupleParam (RTuple [AVar paramVar])] ++ bindStmts
                _ -> bindPVecPats ps (AVar paramVar)
            (stmts', atom') <- lowerExp body
            atomTy <- ctypeOfAtom atom'
            registerCType resultVar atomTy
            propagatePairInfo resultVar atom'
            pure $ binds ++ stmts' ++ [SAssign resultVar (RAtom atom')]
          PPair _ _ _ -> do
            binds <- bindPatAtom pat (AVar paramVar)
            (stmts', atom') <- lowerExp body
            atomTy <- ctypeOfAtom atom'
            registerCType resultVar atomTy
            propagatePairInfo resultVar atom'
            pure $ binds ++ stmts' ++ [SAssign resultVar (RAtom atom')]
      _ -> pure [SAssign resultVar (RCall name [AVar paramVar])]
  ELetIn _ (Dec _ name pats _ _ body) rest -> do
    registerFn name pats body
    inlineArrayFn rest paramVar resultVar
  _ -> do
    (sf, af) <- lowerExp fnExp
    case af of
      AVar partialName -> do
        mPart <- lookupFn partialName
        case mPart of
          Just _ -> do
            partStmts <- inlineArrayFn (EVar noRange partialName) paramVar resultVar
            pure $ sf ++ partStmts
          Nothing -> pure $ sf ++ [SAssign resultVar (RCall "__apply" [af, AVar paramVar])]
      _ -> pure $ sf ++ [SAssign resultVar (RCall "__apply" [af, AVar paramVar])]

-- | The parts of a nested append, in order.
appendParts :: Exp Range -> [Exp Range]
appendParts (EAppend _ a b) = appendParts a ++ appendParts b
appendParts e = [e]

-- | One 1-D part of an append consumed by a loop over @i@: setup statements,
-- the trip count, and the per-iteration statements binding @el@ to element
-- @i@.  A generate (under any local functions it uses) is inlined; anything
-- else is lowered to an array and read.
lowerAppendPart :: Exp Range -> CVar -> CVar -> LowerM ([Stmt], Atom, [Stmt])
lowerAppendPart e i el = case e of
  ELetIn _ (Dec _ name pats@(_ : _) _ _ body) rest
    | endsInGenerate rest -> registerFn name pats body >> lowerAppendPart rest i el
  EGenerate _ shapeExp genExp -> do
    (ss, as') <- lowerExp shapeExp
    n <- freshCVar "n"
    body <- inlineArrayFn1D genExp i el
    pure (ss ++ [SAssign n (RShapeSize as')], AVar n, body)
  _ -> do
    (ss, src) <- lowerExp e
    srcTy <- ctypeOfAtom src
    case srcTy of
      CTArray et | et /= CTUnknown -> registerCType el et
      _ -> pure ()
    noteReadOnlyAtom src
    noteDenseReadAtom src
    shp <- freshCVar "shp"
    n <- freshCVar "n"
    pure ( ss ++ [SAssign shp (RArrayShape src), SAssign n (RShapeSize (AVar shp))]
         , AVar n, [SAssign el (RArrayLoad src (AVar i))] )
  where
    endsInGenerate x = case x of
      ELetIn _ (Dec _ _ (_ : _) _ _ _) rest -> endsInGenerate rest
      EGenerate {} -> True
      _ -> False

-- | Strip any leading 'ELetIn' function-definition wrappers, registering each
-- function along the way, and return the generator function expression if the
-- innermost expression is a 1-D 'EGenerate'.  Returns 'Nothing' for any other
-- array expression.  Safe to call even in the fallback path because
-- 'registerFn' is idempotent (plain Map.insert).
peelToGenerate1D :: Exp Range -> LowerM (Maybe (Exp Range))
peelToGenerate1D expr = case expr of
  ELetIn _ (Dec _ name pats _ _ body) rest -> do
    registerFn name pats body
    peelToGenerate1D rest
  EGenerate _ shape genFnExp
    | shapeRankExp shape == Just 1 -> pure (Just genFnExp)
  _ -> pure Nothing

inlineArrayFn1D :: Exp Range -> CVar -> CVar -> LowerM [Stmt]
inlineArrayFn1D fnExp paramVar resultVar = case fnExp of
  EVar _ name -> do
    mFn <- lookupFn name
    case mFn of
      Just ([pat], body) -> do
        bindStmts <- case pat of
          _ | Just x <- patVar pat -> do
            propagateDenseLinearIndex x (AVar paramVar)
            bindCopyVar x (AVar paramVar)
          PVec _ [p] | Just x <- patVar p -> do
            propagateDenseLinearIndex x (AVar paramVar)
            bindCopyVar x (AVar paramVar)
          PVec _ [p] -> do
            paramTy <- ctypeOfAtom (AVar paramVar)
            if paramTy == CTInt64
              then do
                tupleParam <- freshCVar "idx1"
                propagateDenseLinearIndex tupleParam (AVar paramVar)
                bindVecStmts <- bindPVecPats [p] (AVar tupleParam)
                pure $ [SAssign tupleParam (RTuple [AVar paramVar])] ++ bindVecStmts
              else bindPVecPats [p] (AVar paramVar)
          _ -> pure [SAssign resultVar (RCall name [AVar paramVar])]
        case bindStmts of
          [SAssign v (RCall f [AVar p])] | v == resultVar && f == name && p == paramVar ->
            pure bindStmts
          _ -> do
            (stmts, atom) <- lowerExp body
            atomTy <- ctypeOfAtom atom
            registerCType resultVar atomTy
            propagatePairInfo resultVar atom
            pure $ bindStmts ++ stmts ++ [SAssign resultVar (RAtom atom)]
      _ -> pure [SAssign resultVar (RCall name [AVar paramVar])]
  ELetIn _ (Dec _ name pats _ _ body) rest -> do
    registerFn name pats body
    inlineArrayFn1D rest paramVar resultVar
  _ -> do
    (sf, af) <- lowerExp fnExp
    case af of
      AVar partialName -> do
        mPart <- lookupFn partialName
        case mPart of
          Just _ -> do
            partStmts <- inlineArrayFn1D (EVar noRange partialName) paramVar resultVar
            pure $ sf ++ partStmts
          Nothing -> pure $ sf ++ [SAssign resultVar (RCall "__apply" [af, AVar paramVar])]
      _ -> pure $ sf ++ [SAssign resultVar (RCall "__apply" [af, AVar paramVar])]

-- | The parameter and body of a one-parameter function, written either as a
-- lambda (@let f x = body in f@) or as the name of a known function.
resolveUnaryFn :: Exp Range -> LowerM (Maybe (Range, Var, Exp Range))
resolveUnaryFn fnExp = case fnExp of
  ELetIn _ (Dec a f [PVar _ x] _ _ body) (EVar _ f') | f == f' -> pure (Just (a, x, body))
  EVar a name -> do
    mFn <- lookupFn name
    pure $ case mFn of
      Just ([PVar _ x], body) -> Just (a, x, body)
      _ -> Nothing
  _ -> pure Nothing

inlineScalarFn :: Exp Range -> CVar -> CVar -> LowerM [Stmt]
inlineScalarFn fnExp paramVar resultVar = case fnExp of
  EVar _ name -> do
    mFn <- lookupFn name
    case mFn of
      Just ([pat], body) | Just x <- patVar pat -> do
        -- Propagate paramVar's type to x before lowering the body so that
        -- index-pattern functions applied to x inside (e.g. `row_of x` where
        -- row_of expects [i]) can correctly determine whether to wrap the
        -- argument in a tuple.
        paramTy <- ctypeOfAtom (AVar paramVar)
        when (paramTy /= CTUnknown) $ registerCType x paramTy
        (stmts, atom) <- lowerExp body
        px <- freshCVar "p"
        let stmts' = renameVarInStmts x px stmts
            atom' = renameVarInAtom x px atom
        atomTy <- ctypeOfAtom atom'
        registerCType resultVar atomTy
        propagatePairInfo resultVar atom'
        bindParam <- bindCopyVar px (AVar paramVar)
        pure $ bindParam ++ stmts' ++ [SAssign resultVar (RAtom atom')]
      Just ([PVec _ ps], body) -> do
        binds <-
          case ps of
            [_] -> do
              paramTy <- ctypeOfAtom (AVar paramVar)
              if paramTy == CTInt64
                then do
                  tupleParam <- freshCVar "idx1"
                  bindStmts <- bindPVecPats ps (AVar tupleParam)
                  pure $ [SAssign tupleParam (RTuple [AVar paramVar])] ++ bindStmts
                else bindPVecPats ps (AVar paramVar)
            _ -> bindPVecPats ps (AVar paramVar)
        (stmts, atom) <- lowerExp body
        atomTy <- ctypeOfAtom atom
        registerCType resultVar atomTy
        propagatePairInfo resultVar atom
        pure $ binds ++ stmts ++ [SAssign resultVar (RAtom atom)]
      _ -> pure [SAssign resultVar (RCall name [AVar paramVar])]
  ELetIn _ (Dec _ name pats _ _ body) rest -> do
    registerFn name pats body
    inlineScalarFn rest paramVar resultVar
  _ -> do
    mEta <- etaExpandPartial 1 fnExp
    case mEta of
      Just lam -> inlineScalarFn lam paramVar resultVar
      Nothing -> do
        (sf, af) <- lowerExp fnExp
        pure $ sf ++ [SAssign resultVar (RCall "__apply" [af, AVar paramVar])]

-- | Eta-expand a partial application of a named function, @f a1 .. ak@, into
-- @let g x1 .. xn = f a1 .. ak x1 .. xn in g@, so the inliners can treat it like
-- any local function.  The arguments are re-evaluated at every call, so this
-- is done only when that is harmless: each argument is a variable, a literal,
-- or arithmetic on them.
etaExpandPartial :: Int -> Exp Range -> LowerM (Maybe (Exp Range))
etaExpandPartial arity fnExp = case collectApp fnExp [] of
  (EVar r f, args@(_ : _))
    | all simpleArg args -> do
        g <- freshCVar "eta"
        xs <- mapM (const (freshCVar "eta_x")) [1 .. arity]
        let call = foldl (EApp r) (EVar r f) (args ++ map (EVar r) xs)
        pure (Just (ELetIn r (Dec r g (map (PVar r) xs) Nothing noDecAnn call) (EVar r g)))
  _ -> pure Nothing
  where
    collectApp (EApp _ g a) acc = collectApp g (a : acc)
    collectApp e acc = (e, acc)
    simpleArg e = case e of
      EVar {} -> True
      EInt {} -> True
      EFloat {} -> True
      EBool {} -> True
      EUnit {} -> True
      ENeg _ a -> simpleArg a
      EBinOp _ a _ b -> simpleArg a && simpleArg b
      _ -> False

-- | Lower an array expression for use as a sequential input to a consumer loop.
--
-- When the expression is @EMap fn src@ (possibly wrapped in @ELetIn@
-- function-binding wrappers), the map result is *not* materialised.  Instead
-- we lower @src@ once (as setup) and emit per-iteration statements that load
-- @src[loopVar]@ and then inline @fn@ to produce @resultVar@.  This avoids
-- allocating a temporary array and makes the dedup/scatter loops process
-- their inputs without an extra pass.
--
-- For any other expression the array is materialised normally and each
-- iteration does a plain @RArrayLoad@.
--
-- Returns @(setup_stmts, src_atom, per_iter_stmts)@ where
--   * @setup_stmts@ run once before the consumer loop,
--   * @src_atom@ is the underlying source array atom (useful for shape queries),
--   * @per_iter_stmts@ produce @resultVar = expr[loopVar]@ each iteration.
lowerForSeqConsume :: Exp Range -> CVar -> CVar -> LowerM ([Stmt], Atom, [Stmt])
lowerForSeqConsume arrExp loopVar resultVar = case arrExp of
  EMap _ fn src -> do
    (ssrc, asrc) <- lowerExp src
    elem' <- freshCVar "elem"
    srcTy <- ctypeOfAtom asrc
    case srcTy of
      CTArray et -> registerCType elem' et
      _          -> pure ()
    bodyStmts <- inlineScalarFn fn elem' resultVar
    let perIter = SAssign elem' (RArrayLoad asrc (AVar loopVar)) : bodyStmts
    pure (ssrc, asrc, perIter)
  ELetIn _ (Dec _ name pats _ _ body) rest
    | not (null pats) -> do
        registerFn name pats body
        lowerForSeqConsume rest loopVar resultVar
    | otherwise -> materialize
  _ -> materialize
  where
    materialize = do
      (sarr, aarr) <- lowerExp arrExp
      pure (sarr, aarr, [SAssign resultVar (RArrayLoad aarr (AVar loopVar))])

inlineBinaryFn :: Exp Range -> CVar -> CVar -> CVar -> LowerM [Stmt]
inlineBinaryFn fnExp param1 param2 resultVar = case fnExp of
  EOp _ op ->
    pure [ SAssign resultVar (RBinOp (lowerBinOp op) (AVar param1) (AVar param2)) ]
  EVar _ name -> do
    mFn <- lookupFn name
    case mFn of
      Just ([PVar _ x, PVar _ y], body) ->
        case body of
          EBinOp _ (EVar _ bx) op' (EVar _ by) | bx == x, by == y ->
            pure [ SAssign resultVar (RBinOp (lowerBinOp op') (AVar param1) (AVar param2)) ]
          _ -> do
            -- Seed the parameter types from the input element types (recovered
            -- via the binder-type environment) before lowering the body, then
            -- propagate the body's result type to resultVar.  Without this a
            -- polymorphic combine such as @fn x y => x@ leaves resultVar (and
            -- the array it fills) typed as CTUnknown.
            param1Ty <- ctypeOfAtom (AVar param1)
            param2Ty <- ctypeOfAtom (AVar param2)
            when (param1Ty /= CTUnknown) $ registerCType x param1Ty
            when (param2Ty /= CTUnknown) $ registerCType y param2Ty
            propagatePairInfo x (AVar param1)
            (stmts, atom) <- lowerExp body
            atomTy <- ctypeOfAtom atom
            px <- freshCVar "p"
            py <- freshCVar "p"
            let stmts' = renameVarInStmts x px $ renameVarInStmts y py stmts
                atom' = renameVarInAtom x px $ renameVarInAtom y py atom
            when (atomTy /= CTUnknown) $ registerCType resultVar atomTy
            propagatePairInfo px (AVar param1)
            propagatePairInfo resultVar atom'
            pure $ [ SAssign px (RAtom (AVar param1))
                   , SAssign py (RAtom (AVar param2))
                   ] ++ stmts' ++ [SAssign resultVar (RAtom atom')]
      _ -> do
        t <- freshCVar "t"
        pure [ SAssign t (RCall name [AVar param1])
             , SAssign resultVar (RCall "__apply" [AVar t, AVar param2])
             ]
  ELetIn _ (Dec _ name pats _ _ body) rest -> do
    registerFn name pats body
    inlineBinaryFn rest param1 param2 resultVar
  _ -> etaExpandPartial 2 fnExp >>= \case
   Just lam -> inlineBinaryFn lam param1 param2 resultVar
   Nothing -> do
    (sf, af) <- lowerExp fnExp
    case af of
      AVar partialName -> do
        mPart <- lookupFn partialName
        case mPart of
          Just _ -> do
            partStmts <- inlineBinaryFn (EVar noRange partialName) param1 param2 resultVar
            pure $ sf ++ partStmts
          Nothing -> do
            t <- freshCVar "t"
            pure $ sf ++ [ SAssign t (RCall "__apply" [af, AVar param1])
                         , SAssign resultVar (RCall "__apply" [AVar t, AVar param2])
                         ]
      _ -> do
        t <- freshCVar "t"
        pure $ sf ++ [ SAssign t (RCall "__apply" [af, AVar param1])
                     , SAssign resultVar (RCall "__apply" [AVar t, AVar param2])
                     ]
