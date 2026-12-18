{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module: Language.Hydrangea.CFGTyping
--
-- Conservative type recovery for CFG procedures.
--
-- The authoritative source of CFG types is 'procTypeEnv', but some downstream
-- passes need a slightly richer environment after optimization introduces new
-- temporaries or when direct-call result types are only known at the
-- program level. This module centralizes that recovery logic so passes do not
-- each grow their own local type reconstruction.
--
-- The analysis is intentionally conservative:
--
-- * it trusts 'procTypeEnv' when present,
-- * it propagates only simple RHS result types,
-- * it recovers array element types from writes and already-typed loads, and
-- * it uses direct-call return types discovered at the program level.
--
-- Notably, it does /not/ infer array element types backwards from floating
-- arithmetic alone.
module Language.Hydrangea.CFGTyping
  ( TypeEnv
  , inferAtomType
  , inferBinOpResultType
  , lookupArrayElemType
  , recoverProcTypeEnv
  , inferProgramReturnTypes
  , buildCallParamTypes
  , CallParamTypes
  ) where

import Control.Applicative ((<|>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Language.Hydrangea.CFG
import Language.Hydrangea.CFGCore (Atom(..), BinOp(..), CType(..), UnOp(..))
import Language.Hydrangea.CFGCore qualified as C

-- | Recovered type information for CFG variables within one procedure.
type TypeEnv = Map CVar CType

-- | Maps each procedure name to the ordered types of its formal parameters.
-- 'Nothing' entries indicate parameters whose types could not be determined.
type CallParamTypes = Map CVar [Maybe CType]

-- | Merge two 'CType' values, preferring Float over Int at every leaf position.
-- The lowering pass defaults unknown types to Int, so when the fixpoint
-- discovers a Float type through arithmetic, it should upgrade.
mergeCType :: CType -> CType -> CType
mergeCType (CTPair a1 a2) (CTPair b1 b2) = CTPair (mergeCType a1 b1) (mergeCType a2 b2)
mergeCType CTInt64 CTDouble = CTDouble
mergeCType CTDouble CTInt64 = CTDouble
mergeCType _ b = b  -- default: prefer the new type

bindVarType :: CVar -> CType -> TypeEnv -> TypeEnv
bindVarType v ct typeEnv = case M.lookup v typeEnv of
  Nothing -> M.insert v ct typeEnv
  Just ct' | ct' == ct -> typeEnv
  -- Merge pair types component-wise: the lowering pass sometimes registers
  -- pair types with defaulted CEInt components (via elemTypeOfAtom) that are
  -- wrong. The fixpoint discovers correct types later, so we merge them.
  Just ct'@(CTPair _ _) | CTPair _ _ <- ct ->
    let merged = mergeCType ct' ct
    in if merged == ct' then typeEnv else M.insert v merged typeEnv
  -- Allow Int→Float upgrade for scalars: lowering defaults to Int, but
  -- float arithmetic discovers the correct type.
  Just CTInt64 | ct == CTDouble -> M.insert v ct typeEnv
  _ -> typeEnv

bindAtomType :: Atom -> CType -> TypeEnv -> TypeEnv
bindAtomType atom ct typeEnv = case atom of
  AVar v -> bindVarType v ct typeEnv
  _ -> typeEnv

inferAtomType :: TypeEnv -> Atom -> Maybe CType
inferAtomType typeEnv atom = case atom of
  AVar v -> M.lookup v typeEnv
  AInt {} -> Just CTInt64
  AFloat {} -> Just CTDouble
  ABool {} -> Just CTBool
  AUnit -> Just CTUnit
  AString {} -> Just CTInt64
  AVecVar {} -> Nothing

lookupArrayElemType :: TypeEnv -> Atom -> Maybe CType
lookupArrayElemType typeEnv atom = case atom of
  AVar v -> case M.lookup v typeEnv of
    Just (CTArray eltTy) -> Just eltTy
    _ -> Nothing
  _ -> Nothing

binOpSignature :: BinOp -> Maybe (CType, CType)
binOpSignature op = case op of
  CAdd -> Just (CTInt64, CTInt64)
  CSub -> Just (CTInt64, CTInt64)
  CMul -> Just (CTInt64, CTInt64)
  CDiv -> Just (CTInt64, CTInt64)
  CMod -> Just (CTInt64, CTInt64)
  CEq -> Just (CTBool, CTInt64)
  CNeq -> Just (CTBool, CTInt64)
  CLt -> Just (CTBool, CTInt64)
  CLe -> Just (CTBool, CTInt64)
  CGt -> Just (CTBool, CTInt64)
  CGe -> Just (CTBool, CTInt64)
  CAnd -> Just (CTBool, CTBool)
  COr -> Just (CTBool, CTBool)
  CAddF -> Just (CTDouble, CTDouble)
  CSubF -> Just (CTDouble, CTDouble)
  CMulF -> Just (CTDouble, CTDouble)
  CDivF -> Just (CTDouble, CTDouble)
  CEqF -> Just (CTBool, CTDouble)
  CNeqF -> Just (CTBool, CTDouble)
  CLtF -> Just (CTBool, CTDouble)
  CLeF -> Just (CTBool, CTDouble)
  CGtF -> Just (CTBool, CTDouble)
  CGeF -> Just (CTBool, CTDouble)
  CAtan2 -> Just (CTDouble, CTDouble)
  CPowF -> Just (CTDouble, CTDouble)
  CMinF -> Just (CTDouble, CTDouble)
  CMaxF -> Just (CTDouble, CTDouble)

inferBinOpResultType :: BinOp -> Maybe CType
inferBinOpResultType = fmap fst . binOpSignature

inferBinOpOperandType :: BinOp -> Maybe CType
inferBinOpOperandType = fmap snd . binOpSignature

unOpSignature :: UnOp -> (Maybe CType, Maybe CType)
unOpSignature op = case op of
  CNot -> (Just CTBool, Just CTBool)
  CNeg -> (Nothing, Nothing)
  CSqrt -> (Just CTDouble, Just CTDouble)
  CExpF -> (Just CTDouble, Just CTDouble)
  CLog -> (Just CTDouble, Just CTDouble)
  CSin -> (Just CTDouble, Just CTDouble)
  CCos -> (Just CTDouble, Just CTDouble)
  CAbsF -> (Just CTDouble, Just CTDouble)
  CFloorF -> (Just CTDouble, Just CTDouble)
  CCeilF -> (Just CTDouble, Just CTDouble)
  CErf -> (Just CTDouble, Just CTDouble)
  CTan -> (Just CTDouble, Just CTDouble)
  CAsin -> (Just CTDouble, Just CTDouble)
  CAcos -> (Just CTDouble, Just CTDouble)
  CAtan -> (Just CTDouble, Just CTDouble)
  CTanh -> (Just CTDouble, Just CTDouble)
  CFloatOf -> (Just CTDouble, Just CTInt64)
  CIntOf -> (Just CTInt64, Just CTDouble)

inferUnOpResultType :: UnOp -> Maybe CType
inferUnOpResultType = fst . unOpSignature

inferUnOpOperandType :: UnOp -> Maybe CType
inferUnOpOperandType = snd . unOpSignature

inferCallType :: Map CVar CType -> CVar -> Maybe CType
inferCallType callTypes fn =
  M.lookup fn callTypes <|> case fn of
    "hyd_read_array_csv" -> Just (CTArray CTInt64)
    "hyd_read_float_array_csv" -> Just (CTArray CTDouble)
    "hyd_flat_to_nd" -> Just CTTuple
    "getenv_int" -> Just CTInt64
    "getenv_string" -> Just CTInt64
    _ -> Nothing

inferStmtTypes :: Map CVar CType -> CallParamTypes -> TypeEnv -> Stmt -> TypeEnv
inferStmtTypes callTypes callParamTypes typeEnv stmt = case stmt of
  SAssign v rhs -> inferAssignTypes callTypes callParamTypes typeEnv v rhs
  SArrayWrite arr _ val ->
    -- Derive the array element type from the written value.
    case (arr, inferAtomType typeEnv val) of
      (AVar arrV, Just eltTy) -> M.insert arrV (CTArray eltTy) typeEnv
      _ -> typeEnv
  SLoop _ body ->
    inferStmtListTypes callTypes callParamTypes typeEnv body
  SParallelRegion body ->
    inferStmtListTypes callTypes callParamTypes typeEnv body
  SIf _ thn els ->
    let thnEnv = inferStmtListTypes callTypes callParamTypes typeEnv thn
        elsEnv = inferStmtListTypes callTypes callParamTypes thnEnv els
    in elsEnv
  SReturn _ ->
    typeEnv
  SBreak ->
    typeEnv

inferAssignTypes :: Map CVar CType -> CallParamTypes -> TypeEnv -> CVar -> C.RHS -> TypeEnv
inferAssignTypes callTypes callParamTypes typeEnv v rhs = case rhs of
  C.RAtom atom ->
    -- For pair copies (e.g., fold accumulator init), merge types bidirectionally
    -- so that correct types from fold bodies can flow back to initializers.
    case (inferAtomType typeEnv atom, M.lookup v typeEnv) of
      (Just sct@(CTPair _ _), Just dct@(CTPair _ _)) ->
        let merged = mergeCType sct dct
        in bindAtomType atom merged (M.insert v merged typeEnv)
      (Just ct@(CTPair _ _), _) ->
        bindAtomType atom ct (M.insert v ct typeEnv)
      (_, Just ct@(CTPair _ _)) ->
        bindAtomType atom ct typeEnv
      (Just ct, _) ->
        bindAtomType atom ct (bindVarType v ct typeEnv)
      (Nothing, Just ct) ->
        bindAtomType atom ct typeEnv
      _ -> typeEnv
  C.RBinOp op a1 a2 ->
    let typeEnv1 = maybe typeEnv (\ct -> bindVarType v ct typeEnv) (inferBinOpResultType op)
    in case inferBinOpOperandType op of
         Just argTy -> bindAtomType a1 argTy (bindAtomType a2 argTy typeEnv1)
         Nothing -> typeEnv1
  C.RUnOp op a ->
    case op of
      CNeg ->
        case inferAtomType typeEnv a <|> M.lookup v typeEnv of
          Just ct@CTDouble -> bindAtomType a ct (bindVarType v ct typeEnv)
          Just ct@CTInt64  -> bindAtomType a ct (bindVarType v ct typeEnv)
          _ -> typeEnv
      _ ->
        let typeEnv1 = maybe typeEnv (\ct -> bindVarType v ct typeEnv) (inferUnOpResultType op)
        in case inferUnOpOperandType op of
             Just argTy -> bindAtomType a argTy typeEnv1
             Nothing -> typeEnv1
  C.RArrayAlloc {} ->
    typeEnv
  C.RArrayCopy {} ->
    typeEnv
  C.RArrayLoad arr _ ->
    case lookupArrayElemType typeEnv arr of
      Just eltTy ->
        bindVarType v eltTy typeEnv
      Nothing ->
        case M.lookup v typeEnv of
          Just eltTy -> bindAtomType arr (CTArray eltTy) typeEnv
          Nothing -> typeEnv
  C.RArrayShape _ ->
    bindVarType v CTTuple typeEnv
  C.RProj i src ->
    -- Tuple projections yield CTInt64 (tuples hold shape/index integers).
    -- Pair projections are re-derived from the current pair element types.
    case inferAtomType typeEnv src of
      Just CTTuple             -> bindVarType v CTInt64 typeEnv
      Just (CTPair ct1 ct2)    -> M.insert v (if i == 0 then ct1 else ct2) typeEnv
      _ -> typeEnv
  C.RPairMake _et1 _et2 a1 a2 ->
    -- Derive pair type from inferred element types.  The CElemType annotations
    -- from lowering may be wrong (elemTypeOfAtom defaults to CEInt when the
    -- type is unknown at lowering time), so we do NOT fall back to them.
    -- Instead, when atom types are incomplete, check whether the result
    -- variable already has a pair type from context (e.g., fold accumulator
    -- back-propagation through RAtom) and use that to fill in missing types.
    case (inferAtomType typeEnv a1, inferAtomType typeEnv a2) of
      (Just ct1, Just ct2) ->
        bindAtomType a1 ct1 (bindAtomType a2 ct2 (M.insert v (CTPair ct1 ct2) typeEnv))
      (mct1, mct2) ->
        case M.lookup v typeEnv of
          Just (CTPair ct1 ct2) ->
            let aCt1 = maybe ct1 id mct1
                aCt2 = maybe ct2 id mct2
            in bindAtomType a1 aCt1 (bindAtomType a2 aCt2 (M.insert v (CTPair aCt1 aCt2) typeEnv))
          _ -> typeEnv
  C.RPairFst _ct a ->
    case inferAtomType typeEnv a of
      Just (CTPair ct1 _) -> M.insert v ct1 typeEnv
      _ -> typeEnv
  C.RPairSnd _ct a ->
    case inferAtomType typeEnv a of
      Just (CTPair _ ct2) -> M.insert v ct2 typeEnv
      _ -> typeEnv
  C.RShapeSize _ ->
    bindVarType v CTInt64 typeEnv
  C.RShapeInit _ ->
    bindVarType v CTTuple typeEnv
  C.RShapeLast _ ->
    bindVarType v CTInt64 typeEnv
  -- Returns its argument, or a copy of it.
  C.RCall "hyd_array_own" [a] ->
    inferAssignTypes callTypes callParamTypes typeEnv v (C.RAtom a)
  -- A new reference to its argument's storage.
  C.RCall "hyd_array_retain" [a] ->
    inferAssignTypes callTypes callParamTypes typeEnv v (C.RAtom a)
  C.RCall fn args ->
    let typeEnv1 = maybe typeEnv (\ct -> bindVarType v ct typeEnv) (inferCallType callTypes fn)
        mParamTypes = M.findWithDefault [] fn callParamTypes
    in foldl (\env (arg, mpt) -> case mpt of
                 Just pt -> bindAtomType arg pt env
                 Nothing -> env
              ) typeEnv1 (zip args mParamTypes)
  _ ->
    typeEnv

-- | Collect all @(srcVar, projIdx, resultVar)@ triples from @RProj@
-- assignments in a statement list, recursing into loops and conditionals.
collectProjAssigns :: [Stmt] -> [(CVar, Integer, CVar)]
collectProjAssigns = concatMap go
  where
    go stmt = case stmt of
      SAssign v (C.RProj i (AVar src)) -> [(src, i, v)]
      SLoop _ body -> collectProjAssigns body
      SIf _ thn els -> collectProjAssigns thn ++ collectProjAssigns els
      _ -> []

-- | After a fixpoint pass, infer source pair types from known RProj result types.
-- For each source variable that appears as both @RProj 0 src@ and @RProj 1 src@
-- and whose result variables have known types, bind src to @CTPair ct0 ct1@.
inferProjSourceTypes :: TypeEnv -> [(CVar, Integer, CVar)] -> TypeEnv
inferProjSourceTypes typeEnv projAssigns =
  foldl bindIfKnown typeEnv (M.toList projBySource)
  where
    projBySource :: Map CVar (Map Integer CVar)
    projBySource = foldl (\m (src, i, v) ->
                            M.insertWith M.union src (M.singleton i v) m)
                         M.empty projAssigns
    bindIfKnown env (src, iToV) =
      -- Only infer a pair type when the source has no existing type;
      -- an existing CTTuple or CTArray must not be overridden.
      case M.lookup src env of
        Just _ -> env   -- already typed; leave it alone
        Nothing ->
          case (M.lookup 0 iToV >>= (`M.lookup` env),
                M.lookup 1 iToV >>= (`M.lookup` env)) of
            (Just ct0, Just ct1) -> M.insert src (CTPair ct0 ct1) env
            _ -> env

inferStmtListTypes :: Map CVar CType -> CallParamTypes -> TypeEnv -> [Stmt] -> TypeEnv
inferStmtListTypes callTypes callParamTypes initialEnv stmts = outerGo initialEnv
  where
    projAssigns = collectProjAssigns stmts
    -- Inner fixpoint: propagate types through assignments until stable.
    innerGo typeEnv =
      let typeEnv' = foldl (inferStmtTypes callTypes callParamTypes) typeEnv stmts
      in if typeEnv' == typeEnv then typeEnv else innerGo typeEnv'
    -- Outer fixpoint: after propagating types, infer source pair types from
    -- RProj uses. Repeat if any new pair types are discovered.
    outerGo typeEnv =
      let after = innerGo typeEnv
          withPairs = inferProjSourceTypes after projAssigns
      in if withPairs == after then after else outerGo withPairs

collectReturnAtoms :: [Stmt] -> [Atom]
collectReturnAtoms = concatMap go
  where
    go stmt = case stmt of
      SReturn atom -> [atom]
      SLoop _ body -> collectReturnAtoms body
      SIf _ thn els -> collectReturnAtoms thn ++ collectReturnAtoms els
      _ -> []

inferProcReturnType :: Map CVar CType -> Proc -> Maybe CType
inferProcReturnType callTypes proc = do
  atom <- case collectReturnAtoms (procBody proc) of
    [retAtom] -> Just retAtom
    _ -> Nothing
  inferAtomType typeEnv atom
  where
    typeEnv = inferStmtListTypes callTypes M.empty (procTypeEnv proc) (procBody proc)

inferProgramReturnTypes :: Program -> Map CVar CType
inferProgramReturnTypes (Program procs) = foldl addProc M.empty procs
  where
    addProc callTypes proc =
      case inferProcReturnType callTypes proc of
        Just retTy -> M.insert (procName proc) retTy callTypes
        Nothing -> callTypes

-- | Build a map from procedure name to its ordered parameter types.
-- Runs a single-pass type recovery (without inter-proc argument propagation)
-- to discover parameter types that are not recorded in 'procTypeEnv' at
-- lowering time (e.g. array parameters typed only via backward propagation
-- through 'RArrayLoad').
buildCallParamTypes :: Map CVar CType -> [Proc] -> CallParamTypes
buildCallParamTypes retTypes procs = M.fromList
  [ (procName proc, map (\p -> M.lookup p recoveredEnv) (procParams proc))
  | proc <- procs
  , let recoveredEnv = inferStmtListTypes retTypes M.empty (procTypeEnv proc) (procBody proc)
  ]

-- | Recover a richer per-procedure type environment from CFG structure,
-- a map of direct-call return types, and a map of callee parameter types.
recoverProcTypeEnv :: Map CVar CType -> CallParamTypes -> Proc -> TypeEnv
recoverProcTypeEnv callTypes callParamTypes proc =
  inferStmtListTypes callTypes callParamTypes (procTypeEnv proc) (procBody proc)
