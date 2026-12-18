{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module: Language.Hydrangea.CFGCore
--
-- Shared value-level building blocks for the CFG IR.
--
-- This module defines the leaf vocabulary used throughout the CFG pipeline:
-- variable names, scalar/vector atoms, concrete lowered types, and the
-- right-hand-side operations that can appear in assignments. "Language.Hydrangea.CFG"
-- builds the statement and procedure layer on top of these definitions.
module Language.Hydrangea.CFGCore
  ( CVar
  , BinOp(..)
  , UnOp(..)
  , Atom(..)
  , RHS(..)
  , rhsAtoms
  , mapRHSAtoms
  , Redop(..)
  , CElemType(..)
  , CType(..)
  , floatMathUnOps
  , binOpCallName
  , isFloatBinOp
  , elemTypeToCType
  , ctypeToElemType
  ) where

import Data.ByteString.Lazy.Char8 (ByteString)

-- | Canonical variable name used across CFG representations.
type CVar = ByteString

-- | Binary operators used in scalar and vector CFG expressions.
data BinOp
  = CAdd
  | CSub
  | CMul
  | CDiv
  | CMod
  | CEq
  | CNeq
  | CLt
  | CLe
  | CGt
  | CGe
  | CAnd
  | COr
  | CAddF
  | CSubF
  | CMulF
  | CDivF
  | CEqF
  | CNeqF
  | CLtF
  | CLeF
  | CGtF
  | CGeF
  | CAtan2  -- ^ @atan2(a, b)@; rendered as a call, not infix.
  | CPowF   -- ^ @pow(a, b)@
  | CMinF   -- ^ @fmin(a, b)@
  | CMaxF   -- ^ @fmax(a, b)@
  deriving (Eq, Show)

-- | Unary operators used in scalar and vector CFG expressions.
data UnOp
  = CNot
  | CNeg
  | CSqrt
  | CExpF
  | CLog
  | CSin
  | CCos
  | CAbsF
  | CFloorF
  | CCeilF
  | CErf
  | CTan
  | CAsin
  | CAcos
  | CAtan
  | CTanh
  | CFloatOf
  | CIntOf
  deriving (Eq, Show)

-- | Math functions of type @Float -> Float@ (excluding casts).
floatMathUnOps :: [UnOp]
floatMathUnOps =
  [CSqrt, CExpF, CLog, CSin, CCos, CAbsF, CFloorF, CCeilF, CErf,
   CTan, CAsin, CAcos, CAtan, CTanh]

-- | The C/MSL function name of a binary operator written as a call
-- (@atan2(a, b)@) rather than infix.  'Nothing' for infix operators.
binOpCallName :: BinOp -> Maybe String
binOpCallName op = case op of
  CAtan2 -> Just "atan2"
  CPowF  -> Just "pow"
  CMinF  -> Just "fmin"
  CMaxF  -> Just "fmax"
  _      -> Nothing

-- | Binary operators of type @Float -> Float -> Float@.
isFloatBinOp :: BinOp -> Bool
isFloatBinOp op = op `elem` [CAddF, CSubF, CMulF, CDivF, CAtan2, CPowF, CMinF, CMaxF]

-- | Side-effect-free values referenced by CFG statements.
data Atom
  = AVar CVar
  | AInt Integer
  | AFloat Double
  | ABool Bool
  | AUnit
  | AString ByteString
  | AVecVar CVar  -- ^ Explicit SIMD value introduced by vectorization.
  deriving (Eq, Show)

-- | Element type descriptor for pair construction, used to carry type
-- information through the CFG IR so the code generator can emit the
-- correct C struct type without a separate type environment.
data CElemType
  = CEInt
  | CEFloat
  | CEBool
  | CEPair CElemType CElemType
  | CEArray CType  -- ^ always a @hyd_array_t*@ field; the element type is
                   --   needed to load through a projected component
  deriving (Eq, Show, Ord)

-- | Concrete C type for all values appearing in generated code.
-- Covers scalars, arrays, shape tuples, pairs, and named struct records.
--
-- 'CTRecord' carries an ordered list of (field name, field type) pairs.
data CType
  = CTInt64                           -- ^ int64_t
  | CTDouble                          -- ^ double
  | CTBool                            -- ^ bool (int)
  | CTUnit                            -- ^ unit (void / unused)
  | CTTuple                           -- ^ shape tuple (hyd_tuple_t; components are all int)
  | CTArray CType                     -- ^ hyd_array_t* of element type
  | CTPair CType CType                -- ^ hyd_pair_XY_t struct
  | CTRecord [(ByteString, CType)]    -- ^ record value with normalized field order
  | CTUnknown                         -- ^ type not yet determined; must not reach codegen
  deriving (Eq, Ord, Show)

-- | Lift a 'CElemType' (pair-component descriptor) to the full 'CType'.
elemTypeToCType :: CElemType -> CType
elemTypeToCType CEInt            = CTInt64
elemTypeToCType CEFloat          = CTDouble
elemTypeToCType CEBool           = CTBool
elemTypeToCType (CEPair ct1 ct2) = CTPair (elemTypeToCType ct1) (elemTypeToCType ct2)
elemTypeToCType (CEArray elt)    = CTArray elt

-- | Project a 'CType' back to 'CElemType', if it is representable as one.
-- Returns 'Nothing' for types that cannot appear as pair components
-- (tuples, records).  Arrays map to 'CEArray' so that pairs of arrays can be
-- represented and lowered to the correct @hyd_pair_aa_t@ struct.
ctypeToElemType :: CType -> Maybe CElemType
ctypeToElemType CTInt64           = Just CEInt
ctypeToElemType CTDouble          = Just CEFloat
ctypeToElemType CTBool            = Just CEBool
ctypeToElemType (CTPair ct1 ct2)  = CEPair <$> ctypeToElemType ct1 <*> ctypeToElemType ct2
ctypeToElemType (CTArray CTUnknown) = Just (CEArray CTDouble)
ctypeToElemType (CTArray elt)     = Just (CEArray elt)
ctypeToElemType CTUnknown         = Nothing
ctypeToElemType _                 = Nothing

-- | Right-hand-side expressions for @SAssign@ in the CFG.
--
-- These constructors cover pure scalar operations, tuple and record
-- manipulation, array and shape primitives, direct procedure calls, and the
-- explicit vector instructions introduced by the vectorizer.
data RHS
  = RAtom Atom
  | RBinOp BinOp Atom Atom
  | RUnOp UnOp Atom
  | RTuple [Atom]
  | RProj Integer Atom
  | RRecord [(ByteString, Atom)]
  | RRecordProj ByteString Atom
  | RPairMake CElemType CElemType Atom Atom
  | RPairFst CElemType Atom    -- ^ Type of the extracted first field.
  | RPairSnd CElemType Atom    -- ^ Type of the extracted second field.
  | RArrayAlloc Atom           -- ^ Allocate an array with the given shape.
  | RArrayCopy Atom            -- ^ Allocate and copy an existing array.
  | RArrayLoad Atom Atom
  | RArrayShape Atom
  | RShapeSize Atom
  | RShapeInit Atom
  | RShapeLast Atom
  | RFlatToNd Atom Atom
  | RNdToFlat Atom Atom
  | R2DToFlat Atom Atom
  | RCall CVar [Atom]
  | RVecLoad Atom Atom
  | RVecStore Atom Atom Atom
  | RVecBinOp BinOp Atom Atom
  | RVecUnOp UnOp Atom
  | RVecSplat Atom
  | RVecReduce BinOp Atom
  | RArrayFree Atom
  deriving (Eq, Show)

-- | All atoms directly referenced by a right-hand side, in left-to-right order.
rhsAtoms :: RHS -> [Atom]
rhsAtoms rhs = case rhs of
  RAtom a             -> [a]
  RBinOp _ a b        -> [a, b]
  RUnOp _ a           -> [a]
  RTuple as           -> as
  RProj _ a           -> [a]
  RRecord fields      -> map snd fields
  RRecordProj _ a     -> [a]
  RPairMake _ _ a b   -> [a, b]
  RPairFst _ a        -> [a]
  RPairSnd _ a        -> [a]
  RArrayAlloc a       -> [a]
  RArrayCopy a        -> [a]
  RArrayLoad a b      -> [a, b]
  RArrayShape a       -> [a]
  RShapeSize a        -> [a]
  RShapeInit a        -> [a]
  RShapeLast a        -> [a]
  RFlatToNd a b       -> [a, b]
  RNdToFlat a b       -> [a, b]
  R2DToFlat a b       -> [a, b]
  RCall _ args        -> args
  RVecLoad a b        -> [a, b]
  RVecStore a b c     -> [a, b, c]
  RVecBinOp _ a b     -> [a, b]
  RVecUnOp _ a        -> [a]
  RVecSplat a         -> [a]
  RVecReduce _ a      -> [a]
  RArrayFree a        -> [a]

-- | Transform every atom of a right-hand side, preserving its structure.
mapRHSAtoms :: (Atom -> Atom) -> RHS -> RHS
mapRHSAtoms f rhs = case rhs of
  RAtom a               -> RAtom (f a)
  RBinOp op a b         -> RBinOp op (f a) (f b)
  RUnOp op a            -> RUnOp op (f a)
  RTuple as             -> RTuple (map f as)
  RProj i a             -> RProj i (f a)
  RRecord fields        -> RRecord [(field, f a) | (field, a) <- fields]
  RRecordProj field a   -> RRecordProj field (f a)
  RPairMake c1 c2 a b   -> RPairMake c1 c2 (f a) (f b)
  RPairFst c a          -> RPairFst c (f a)
  RPairSnd c a          -> RPairSnd c (f a)
  RArrayAlloc a         -> RArrayAlloc (f a)
  RArrayCopy a          -> RArrayCopy (f a)
  RArrayLoad a b        -> RArrayLoad (f a) (f b)
  RArrayShape a         -> RArrayShape (f a)
  RShapeSize a          -> RShapeSize (f a)
  RShapeInit a          -> RShapeInit (f a)
  RShapeLast a          -> RShapeLast (f a)
  RFlatToNd a b         -> RFlatToNd (f a) (f b)
  RNdToFlat a b         -> RNdToFlat (f a) (f b)
  R2DToFlat a b         -> R2DToFlat (f a) (f b)
  RCall fn args         -> RCall fn (map f args)
  RVecLoad a b          -> RVecLoad (f a) (f b)
  RVecStore a b c       -> RVecStore (f a) (f b) (f c)
  RVecBinOp op a b      -> RVecBinOp op (f a) (f b)
  RVecUnOp op a         -> RVecUnOp op (f a)
  RVecSplat a           -> RVecSplat (f a)
  RVecReduce op a       -> RVecReduce op (f a)
  RArrayFree a          -> RArrayFree (f a)

-- | Reduction operators used by @ReductionSpec@ in CFG.
--
-- Regrouping starts every partial result at a seed.  For 'RMul' the seed
-- 1 is an exact identity, and for integer 'RAdd' so is 0.  For float
-- addition the exact identity is -0.0, since +0.0 + -0.0 = +0.0.  The
-- built-in OpenMP seed +0.0 still gives an exact result whenever the
-- initial value is known not to be -0.0: a sum is -0.0 only when every
-- leaf is, so the exact result is then never -0.0, and +0.0 seeds change
-- no other result.  'RAdd' is used for those; 'RAddNeg0' is float addition
-- whose partial results must start at -0.0.
data Redop = RAdd | RMul | RAddNeg0
  deriving (Eq, Show)
