{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-orphans #-}

{-|
Module: Language.Hydrangea.Syntax

Abstract syntax for the Hydrangea source language: types, expressions,
declarations, and patterns.

Types use a functor @'TypeF'@ with an outer @'Fix'@ (aliased as @'Type'@).
The same functor is reused for unification-backed types (@'UType'@), which
are @UTerm TypeF IntVar@.  Refinement wrappers (@'TyRefineF'@) bind a
symbolic name to a value for use in refinement predicates stored on
@'Polytype'@ schemes.

Expression nodes carry a generic annotation @a@ (typically a source
@'Range'@) so that parsers, error reporters, and later passes can attach
position information.
-}
module Language.Hydrangea.Syntax where

import Control.Unification hiding (applyBindings, (=:=))
import Control.Unification.IntVar
import Data.ByteString.Lazy.Char8 (ByteString)
import Data.ByteString.Char8 qualified as BS
import Data.ByteString.Lazy.Char8 qualified as BSL
import Data.Eq.Deriving
import Data.Functor.Fixedpoint
import Data.List (sortOn)
import Data.Ord.Deriving
import GHC.Generics (Generic1)
import Language.Hydrangea.Predicate (RefinePred, TaggedPred)
import Text.Show.Deriving

-- | Variables in source syntax are lazy bytestring names.
type Var = ByteString

deriving instance Unifiable []
deriving instance Unifiable ((,) Var)

-- | Pattern synonym for a type variable node.
pattern TyVar :: Var -> Type
pattern TyVar v = Fix (TyVarF v)

-- | Pattern synonym for the boolean type.
pattern TyBool :: Type
pattern TyBool = Fix TyBoolF

-- | Pattern synonym for the integer type.
pattern TyInt :: Type
pattern TyInt = Fix TyIntF

-- | Pattern synonym for the floating-point type.
pattern TyFloat :: Type
pattern TyFloat = Fix TyFloatF

-- | Pattern synonym for the unit type.
pattern TyUnit :: Type
pattern TyUnit = Fix TyUnitF

-- | Pattern synonym for the string type.
pattern TyString :: Type
pattern TyString = Fix TyStringF

-- | Pattern synonym for a pair type.
pattern TyPair :: Type -> Type -> Type
pattern TyPair t1 t2 = Fix (TyPairF t1 t2)

-- | Pattern synonym for a structural record type.
pattern TyRecord :: [(Var, Type)] -> Type
pattern TyRecord fields = Fix (TyRecordF fields)

-- | Pattern synonym for the inductive tuple form used for shapes.
pattern TyCons :: Type -> Type -> Type
pattern TyCons t1 t2 = Fix (TyConsF t1 t2)

-- | Pattern synonym for a function type.
pattern TyFun :: Type -> Type -> Type
pattern TyFun t1 t2 = Fix (TyFunF t1 t2)

-- | Pattern synonym for an array type carrying shape and element type.
pattern TyArray :: Type -> Type -> Type
pattern TyArray shape elt = Fix (TyArrayF shape elt)

-- | Pattern synonym for a refinement wrapper around a base type.
pattern TyRefine :: Var -> Type -> Type
pattern TyRefine v t = Fix (TyRefineF v t)

-- | Shape functor for Hydrangea types.  A concrete 'Type' is @Fix TypeF@;
-- a unification type is @UTerm TypeF IntVar@.
data TypeF f
  = TyVarF Var           -- ^ Type variable.
  | TyRefineF Var f      -- ^ Refinement wrapper binding a symbolic name to a type.
  | TyUnitF              -- ^ Unit type @()@.
  | TyIntF               -- ^ Integer type.
  | TyFloatF             -- ^ Double-precision floating-point type.
  | TyBoolF              -- ^ Boolean type.
  | TyStringF            -- ^ String type.
  | TyConsF f f          -- ^ Inductive tuple cons used for shapes: @Int * Int * ()@.
  | TyPairF f f          -- ^ Heterogeneous product of two types; lowers to a C struct.
  | TyRecordF [(Var, f)] -- ^ Structural record with named fields in canonical order.
  | TyArrayF f f         -- ^ Array with a shape (inductive tuple) and an element type.
  | TyDynF f             -- ^ One-dimensional array of unknown length.
  | TyFunF f f           -- ^ Function type.
  deriving (Functor, Foldable, Traversable, Generic1, Unifiable)

-- | Create a type variable node.
tyVar :: Var -> Fix TypeF
tyVar v = Fix $ TyVarF v

-- | Create a unit type node.
tyUnit :: Fix TypeF
tyUnit = Fix TyUnitF

-- | Create an integer type node.
tyInt :: Fix TypeF
tyInt = Fix TyIntF

-- | Create a floating-point type node.
tyFloat :: Fix TypeF
tyFloat = Fix TyFloatF

-- | Create a boolean type node.
tyBool :: Fix TypeF
tyBool = Fix TyBoolF

-- | Create a pair type node.
tyPair :: Fix TypeF -> Fix TypeF -> Fix TypeF
tyPair t1 t2 = Fix $ TyPairF t1 t2

-- | Sort record fields into canonical name order.
normalizeRecordFields :: [(Var, a)] -> [(Var, a)]
normalizeRecordFields = sortOn fst

-- | Create a record type node with fields canonicalized by name.
tyRecord :: [(Var, Fix TypeF)] -> Fix TypeF
tyRecord = Fix . TyRecordF . normalizeRecordFields

-- | Create an inductive tuple node.
tyCons :: Fix TypeF -> Fix TypeF -> Fix TypeF
tyCons t1 t2 = Fix $ TyConsF t1 t2

-- | Create a function type node.
tyFun :: Fix TypeF -> Fix TypeF -> Fix TypeF
tyFun t1 t2 = Fix $ TyFunF t1 t2

deriving instance (Show f) => Show (TypeF f)

deriving instance (Eq f) => Eq (TypeF f)

deriving instance (Ord f) => Ord (TypeF f)

-- | Concrete Hydrangea type: the fixed point of 'TypeF'.
type Type = Fix TypeF

-- | Hydrangea type with unification variables: @UTerm TypeF IntVar@.
type UType = UTerm TypeF IntVar

-- | Universally quantified type scheme with tagged refinement predicates.
--
-- Predicates are split into hypotheses (@Hyp@, known facts) and obligations
-- (@Obl@, safety conditions that must be entailed).  The @Pred@ alias is kept
-- for backward compatibility in patterns that peel @untagPred@.
data Poly t = Forall [Var] [TaggedPred] t
  deriving (Functor, Eq, Show, Ord)

-- | Fully elaborated polymorphic types over concrete syntax types.
type Polytype = Poly Type

$(deriveShow1 ''TypeF)
$(deriveEq1 ''TypeF)
$(deriveOrd1 ''TypeF)

-- | Polymorphic types whose bodies may still contain unification variables.
type UPolytype = Poly UType

-- | An annotated name (distinct from 'Var', which carries no annotation).
data Name a = Name a ByteString
  deriving (Functor, Foldable, Eq, Show)

-- | Convert a @Name@ to a @Var@ by stripping the annotation.
unName :: Name a -> Var
unName (Name _ bs) = bs

-- | Annotations a declaration carries besides its refinement: an optional
-- type, and whether the function is declared regroupable
-- (@let regroup f x y = ...@).  An accumulation whose combining function is
-- regroupable may group its contributions in any way.  The built-in @+@ and
-- @*@ are regroupable.
data DecAnn = DecAnn
  { decAnnType    :: Maybe Polytype
  , decAnnRegroup :: Bool
  } deriving (Eq, Show, Ord)

-- | No type annotation, not regroupable.
noDecAnn :: DecAnn
noDecAnn = DecAnn Nothing False

-- | Top-level or local value/function declaration.
data Dec a
  = Dec a Var [Pat a] (Maybe RefinePred) DecAnn (Exp a)
  deriving (Functor, Foldable)

deriving instance (Show a) => Show (Dec a)

deriving instance (Eq a) => Eq (Dec a)

deriving instance (Ord a) => Ord (Dec a)

-- | Extract the binding name from a declaration.
decName :: Dec a -> Var
decName (Dec _ name _ _ _ _) = name

-- | Extract an optional user-supplied polytype annotation from a declaration.
decPolyTy :: Dec a -> Maybe Polytype
decPolyTy (Dec _ _ _ _ ann _) = decAnnType ann

-- | Whether a declaration is declared regroupable.
decRegroup :: Dec a -> Bool
decRegroup (Dec _ _ _ _ ann _) = decAnnRegroup ann

-- | Whether a top-level name is a clone made by the specialization pass
-- ("Language.Hydrangea.Specialize"), named @f__spec_N@.  A clone has a single
-- use, so inference keeps it monomorphic and lets that use fix its types.
isSpecCloneName :: Var -> Bool
isSpecCloneName v = not (BS.null (snd (BS.breakSubstring "__spec_" (BSL.toStrict v))))

-- | A top-level item of a source file: a declaration, an @import "name"@
-- of another source file, or a @type name = ty@ alias.  Imports and aliases
-- are resolved by "Language.Hydrangea.Module" before inference, so later
-- passes only ever see declarations.
data TopItem a
  = TopDec (Dec a)
  | TopImport a ByteString
  | TopTypeAlias a Var Type
  deriving (Functor)

deriving instance (Show a) => Show (TopItem a)
deriving instance (Eq a) => Eq (TopItem a)

-- | A single phase of a scatter chain.
-- Each phase contributes to the same output buffer using the chain's combine function.
data ScatterPhase a = ScatterPhase
  { spIndex  :: Exp a        -- ^ index array: positions to scatter into
  , spValues :: Exp a        -- ^ values array: values to scatter
  , spGuard  :: Maybe (Exp a) -- ^ optional guard: only contribute when true
  } deriving (Functor, Foldable)

deriving instance (Show a) => Show (ScatterPhase a)
deriving instance (Eq a)   => Eq   (ScatterPhase a)
deriving instance (Ord a)  => Ord  (ScatterPhase a)

-- | A single phase of a fused scatter-gen chain (@EScatterGen@).
-- Rather than materializing index/values/guard as arrays, each phase iterates
-- over @sgpShape@ and inlines the generator bodies @sgpIndexFn@, @sgpValueFn@,
-- and optionally @sgpGuardFn@.  Each generator body is a function expression that
-- takes a single index argument of shape @sgpShape@.
data ScatterGenPhase a = ScatterGenPhase
  { sgpShape   :: Exp a       -- ^ iteration shape σ
  , sgpIndexFn :: Exp a       -- ^ index generator function (Idx σ -> dst index)
  , sgpValueFn :: Exp a       -- ^ value generator function (Idx σ -> element)
  , sgpGuardFn :: Maybe (Exp a) -- ^ optional guard generator function (Idx σ -> Bool)
  } deriving (Functor, Foldable)

deriving instance (Show a) => Show (ScatterGenPhase a)
deriving instance (Eq a)   => Eq   (ScatterGenPhase a)
deriving instance (Ord a)  => Ord  (ScatterGenPhase a)

-- | Result order of a filter ('EFilter').
data FilterMode = FilterStable | FilterUnordered
  deriving (Eq, Ord, Show)

-- | Expression AST parameterised by an annotation @a@ (typically a source 'Range').
data Exp a
  = -- | Integer literal with its annotation and numeric value
    EInt a Integer
  | -- | Float literal with its annotation and numeric value (double precision)
    EFloat a Double
  | -- | Variable reference (annotation, variable name)
    EVar a Var
  | -- | String literal (annotation, contents)
    EString a ByteString
  | -- | Unit value @()@ (annotation)
    EUnit a
  | -- | Boolean literal (annotation, value)
    EBool a Bool
  | -- | Vector/tuple construction; a list of element expressions
    EVec a [Exp a]
  | -- | Function/application: @f x@
    EApp a (Exp a) (Exp a)
  | -- | If-then expression without an @else@ branch (treated as unit/partial)
    EIfThen a (Exp a) (Exp a)
  | -- | If-then-else expression (condition, then-branch, else-branch)
    EIfThenElse a (Exp a) (Exp a) (Exp a)
  | -- | Unary numeric negation: @-e@
    ENeg a (Exp a)
  | -- | Binary operator application (lhs, operator, rhs)
    EBinOp a (Exp a) (Operator a) (Exp a)
  | -- | Unary operator application (e.g. @fst@, @snd@, @not@)
    EUnOp a (UnOperator a) (Exp a)
  | -- | Operator value used as a first-class operator
    EOp a (Operator a)
  | -- | Let-binding: @let ... in ...@ (annotation, declaration, body)
    ELetIn a (Dec a) (Exp a)
  | -- | Projection from an inductive tuple by index (annotation, index, tuple)
    EProj a Integer (Exp a)
  | -- | Pair construction: (e1, e2) — a product of two values of arbitrary types.
    -- Distinct from shape vec literals ([e1, e2]) and compiles to a C struct.
    EPair a (Exp a) (Exp a)
  | -- | Record construction with named fields in source order.
    -- Later passes can normalize fields when they need canonical ordering.
    ERecord a [(Var, Exp a)]
  | -- | Named field projection from a record.
    ERecordProj a (Exp a) Var
  | -- | Generate an immutable array from a shape expression and an index function.
    -- The function receives one index tuple per element in row-major order.
    EGenerate a (Exp a) (Exp a)
  | -- | Map a function over every element of an array.
    EMap a (Exp a) (Exp a)
  | -- | Zip two arrays with a binary function.
    EZipWith a (Exp a) (Exp a) (Exp a)
  | -- | Concatenate two arrays along their trailing/rightmost axis.
    -- Both arrays must share their leading dimensions and element type;
    -- their trailing dims add: @append : Array[s, n1] -> Array[s, n2] -> Array[s, n1+n2]@.
    EAppend a (Exp a) (Exp a)
  | -- | Reduce an array along the trailing/rightmost axis (rank-lowering): function, initial value, array
    EReduce a (Exp a) (Exp a) (Exp a)
  | -- | Reduce a generated array along the trailing axis without materializing it: function, init, shape, generator
    EReduceGenerate a (Exp a) (Exp a) (Exp a) (Exp a)
  | -- | Strict left fold over a 1-D array; the accumulator type may differ from the element type.
    -- @foldl : (s -> a -> s) -> s -> Array[n, a] -> s@
    EFoldl a (Exp a) (Exp a) (Exp a)
  | -- | Early-exiting left fold: stops iterating when the predicate on the accumulator is false.
    -- @foldl_while : (s -> bool) -> (s -> a -> s) -> s -> Array[n, a] -> s@
    EFoldlWhile a (Exp a) (Exp a) (Exp a) (Exp a)
  | -- | Exclusive prefix scan over a 1-D array.
    -- @scan : (s -> a -> s) -> s -> Array[n, a] -> Array[n, s]@
    -- The output at position @i@ is the state /before/ consuming element @i@.
    EScan a (Exp a) (Exp a) (Exp a)
  | -- | Inclusive prefix scan over a 1-D array.
    -- @scan_inclusive : (s -> a -> s) -> s -> Array[n, a] -> Array[n, s]@
    -- The output at position @i@ is the state /after/ consuming element @i@.
    EScanInclusive a (Exp a) (Exp a) (Exp a)
  | -- | Exclusive right-to-left prefix scan over a 1-D array.
    -- @scanr : (s -> a -> s) -> s -> Array[n, a] -> Array[n, s]@
    -- The output at position @i@ is the right-scan state /before/ consuming @arr[i]@.
    EScanR a (Exp a) (Exp a) (Exp a)
  | -- | Inclusive right-to-left prefix scan over a 1-D array.
    -- @scanr_inclusive : (s -> a -> s) -> s -> Array[n, a] -> Array[n, s]@
    -- The output at position @i@ is the right-scan state /after/ consuming @arr[i]@.
    EScanRInclusive a (Exp a) (Exp a) (Exp a)
  | -- | Segmented reduction: reduces each @vals[offsets[i] : offsets[i+1]]@ from left to right.
    -- @segmented_reduce : (s -> a -> s) -> s -> offsets -> vals -> Array[nsegs, s]@
    ESegmentedReduce a (Exp a) (Exp a) (Exp a) (Exp a)
  | -- | Stable sort returning the permutation of indices that sorts the input keys in ascending order.
    -- @sort_indices : Array[n, Int] -> Array[n, Int]@
    ESortIndices a (Exp a)
  | -- | Generate the integer sequence [0, 1, …, n-1].
    -- Elements are guaranteed to be valid indices into any array of size n.
    -- @iota : Int -> Array[n, Int]@
    EIota a (Exp a)
  | -- | Assert that every element of an integer array is a valid index into an array of size N.
    -- This is a type-level annotation (no runtime check); the user is responsible for
    -- correctness.  Gather-safety checking will accept the result as an index array for
    -- any source array whose first dimension is at least N.
    -- @make_index : Int -> Array[s, Int] -> Array[s, Int]@
    EMakeIndex a (Exp a) (Exp a)
  | -- | Sum duplicate entries of a COO sparse matrix in sorted row-major order.
    -- @coo_sum_duplicates : nrows -> ncols -> nnz -> rows -> cols -> vals -> COO@
    ECOOSumDuplicates a (Exp a) (Exp a) (Exp a) (Exp a) (Exp a) (Exp a)
  | -- | Convert a sorted COO sparse matrix to CSR format.
    -- @csr_from_sorted_coo : nrows -> ncols -> nnz -> rows -> cols -> vals -> CSR@
    ECSRFromSortedCOO a (Exp a) (Exp a) (Exp a) (Exp a) (Exp a) (Exp a)
  | -- | Permute elements into a default array using an index mapping
    EPermute a (Exp a) (Exp a) (Exp a) (Exp a)
  | -- | Scatter values into a default array using an index array
    EScatter a (Exp a) (Exp a) (Exp a) (Exp a)
  | -- | Scatter values into a default array using an index array,
    --   but only contribute source positions whose guard array entry is true.
    --   Fields: combine, defaults, index array, values array, guard array.
    EScatterGuarded a (Exp a) (Exp a) (Exp a) (Exp a) (Exp a)
  | -- | Scatter generated values without materialising an intermediate values array.
    --   Equivalent to @EScatter c d idx (EGenerate (EShapeOf idx) valFn)@.
    --   Fields: combine, defaults, index array, value generator function.
    EScatterGenerate a (Exp a) (Exp a) (Exp a) (Exp a)
  | -- | N-phase scatter chain into a single shared buffer.
    -- All phases use the same combine function @c@ and execute sequentially.
    -- The buffer is initialised from @dflt@ and reused across all phases,
    -- eliminating all intermediate scatter results.
    -- Fields: combine, defaults, phases.
    EScatterChain a (Exp a) (Exp a) [ScatterPhase a]
  | -- | N-phase scatter chain where each phase's index/value/guard arrays are
    -- expressed as generator kernels rather than materialized arrays.
    -- This is the scatter-side analog of
    -- @EReduceGenerate@, generalized to multiple phases (analog of
    -- @EScatterChain@).  Each phase iterates over its own shape σ and inlines
    -- @sgpIndexFn@, @sgpValueFn@, and optionally @sgpGuardFn@ directly into
    -- the per-phase loop.  All phases write into the shared buffer initialised
    -- from @dflt@, using the shared combine function @c@.
    -- Fields: combine, defaults, phases.
    EScatterGen a (Exp a) (Exp a) [ScatterGenPhase a]
  | -- | Generator-driven scatter phases with no order between them: a scatter
    -- whose index, value and guard streams are appends of generates, one phase
    -- per part.  The contributions to a cell may be combined in any order, so
    -- lowering may run several phases in one loop.
    -- Fields: combine, defaults, phases.
    EScatterPar a (Exp a) (Exp a) [ScatterGenPhase a]
  | -- | Gather values from an array using an index array
    EGather a (Exp a) (Exp a)
  | -- | Index into an array: index, array
    EIndex a (Exp a) (Exp a)
  | -- | Check index into an array with default value: index, default value, array
    ECheckIndex a (Exp a) (Exp a) (Exp a)
  | -- | Filter: order mode, guard array, source array of the same shape.
    -- @filter_stable g xs@ and @filter_unordered g xs@ have type @Dyn a@: the
    -- elements of @xs@ whose guard is true, in row-major source order or in
    -- any order, as a one-dimensional array with one cell per kept element.
    -- Its length is not known statically, so it is only used through
    -- 'EOpenDyn'.
    EFilter a FilterMode (Exp a) (Exp a)
  | -- | The array inside a @Dyn a@; the identity at runtime.  The parser
    -- desugars @unpack [k] xs = e in body@ to
    -- @let xs = \<open\> e in let k = proj 0 (shape_of xs) in body@.
    EOpenDyn a (Exp a)
  | -- | Fill an array of the given shape with a constant value
    EFill a (Exp a) (Exp a)
  | -- | Extract the shape of an array as a tuple of integers
    EShapeOf a (Exp a)
  | -- | Replicate an array according to a shape specification
    EReplicate a [ShapeDim a] (Exp a)
  | -- | Slice an array using per-dimension slice specifications
    ESlice a [SliceDim a] (Exp a)
  | -- | Reshape an array to a new shape
    EReshape a (Exp a) (Exp a)
  | -- | Read an array from a CSV file: read_array shape "file.csv"
    EReadArray a (Exp a) (Exp a)
  | -- | Read a float array from a CSV file: read_array_float shape "file.csv"
    EReadArrayFloat a (Exp a) (Exp a)
  | -- | Write an array to a CSV file: write_array arr "file.csv"
    EWriteArray a (Exp a) (Exp a)
  | -- | Write a float array to a CSV file: write_array_float arr "file.csv"
    EWriteArrayFloat a (Exp a) (Exp a)
  | -- | Read an integer from an environment variable: get_env_int "VAR"
    EGetEnvInt a (Exp a)
  | -- | Read a string from an environment variable: get_env_string "VAR"
    EGetEnvString a (Exp a)
  | -- | Stencil computation: boundary condition, accessor function, source array.
    -- The accessor function receives a curried offset function @acc@ such that
    -- @acc d@ (1D) or @acc d0 d1@ (2D) returns the element at
    -- @current_index + offset@ subject to the boundary condition.
    -- stencil : Boundary -> ((Int -> a) -> b) -> Array[sh, a] -> Array[sh, b]
    EStencil a (BoundaryCondition a) (Exp a) (Exp a)
  | -- | Iterate a function over an array-valued state for a fixed number of steps.
    -- @iterate : Int -> Array[sh, a] -> (Array[sh, a] -> Array[sh, a]) -> Array[sh, a]@
    -- @iterate n init step@ applies @step@ to @init@ exactly @n@ times and returns the result.
    EIterate a (Exp a) (Exp a) (Exp a)
  | -- | Bound-annotated let-in: @let x bound E = rhs in body@.
    -- Asserts (and if possible verifies statically) that @rhs@ evaluates to a
    -- value in @[0, E)@, then binds @x@ with that value-bound annotation for
    -- propagation through @body@.  Identity at runtime.
    EBoundLetIn a Var (Exp a) (Exp a) (Exp a)
  | -- | Reification barrier: @reify e@ evaluates @e@ and returns the result.
    -- Semantically identical to @e@, but instructs the fusion pass to
    -- materialize the result rather than fusing it into consumers.  Use this
    -- on array-valued expressions that are shared across multiple consumers
    -- whose fusion would replicate expensive work (e.g. a reduce inside a
    -- generate that is used in three downstream maps).
    EReify a (Exp a)
  deriving (Functor, Foldable)

-- | Boundary condition for stencil operations.
-- Determines what value is returned when an offset index falls outside the
-- array's valid range.
data BoundaryCondition a
  = -- | Clamp: repeat the nearest edge element.
    BClamp
  | -- | Wrap: treat the array as periodic (modular indexing).
    BWrap
  | -- | Mirror: reflect at the boundary (fold-back indexing).
    BMirror
  | -- | Constant: return a user-supplied default value for out-of-bounds accesses.
    BConst (Exp a)
  deriving (Functor, Foldable, Show, Eq, Ord)

-- | Shape dimensions for replicate specifications.
data ShapeDim a
  = -- | Preserve a dimension from the source array.
    ShapeAll a
  | -- | Introduce a new dimension with an explicit size.
    ShapeAny a (Exp a)
  | -- | Introduce a new dimension sized by an expression.
    ShapeDim a (Exp a)
  deriving (Functor, Foldable, Show, Eq, Ord)

-- | Slice dimensions for array slicing.
data SliceDim a
  = -- | Preserve the full dimension.
    SliceAll a
  | -- | Slice a dimension by (start, length).
    SliceRange a (Exp a) (Exp a)
  deriving (Functor, Foldable, Show, Eq, Ord)

-- | Extract the outer annotation carried by an expression node.
firstParam :: Exp a -> a
firstParam = \case
  EInt a _ -> a
  EFloat a _ -> a
  EVar a _ -> a
  EString a _ -> a
  EUnit a -> a
  EBool a _ -> a
  EVec a _ -> a
  EApp a _ _ -> a
  EIfThen a _ _ -> a
  EIfThenElse a _ _ _ -> a
  ENeg a _ -> a
  EBinOp a _ _ _ -> a
  EUnOp a _ _ -> a
  EOp a _ -> a
  ELetIn a _ _ -> a
  EProj a _ _ -> a
  EPair a _ _ -> a
  ERecord a _ -> a
  ERecordProj a _ _ -> a
  EGenerate a _ _ -> a
  EMap a _ _ -> a
  EZipWith a _ _ _ -> a
  EAppend a _ _ -> a
  EReduce a _ _ _ -> a
  EReduceGenerate a _ _ _ _ -> a
  EFoldl a _ _ _ -> a
  EFoldlWhile a _ _ _ _ -> a
  EScan a _ _ _ -> a
  EScanInclusive a _ _ _ -> a
  EScanR a _ _ _ -> a
  EScanRInclusive a _ _ _ -> a
  ESegmentedReduce a _ _ _ _ -> a
  ESortIndices a _ -> a
  EIota a _ -> a
  EMakeIndex a _ _ -> a
  ECOOSumDuplicates a _ _ _ _ _ _ -> a
  ECSRFromSortedCOO a _ _ _ _ _ _ -> a
  EPermute a _ _ _ _ -> a
  EScatter a _ _ _ _ -> a
  EScatterGuarded a _ _ _ _ _ -> a
  EScatterGenerate a _ _ _ _ -> a
  EScatterChain a _ _ _ -> a
  EScatterGen a _ _ _ -> a
  EScatterPar a _ _ _ -> a
  EGather a _ _ -> a
  EIndex a _ _ -> a
  ECheckIndex a _ _ _ -> a
  EFilter a _ _ _ -> a
  EOpenDyn a _ -> a
  EFill a _ _ -> a
  EShapeOf a _ -> a
  EReplicate a _ _ -> a
  ESlice a _ _ -> a
  EReshape a _ _ -> a
  EReadArray a _ _ -> a
  EReadArrayFloat a _ _ -> a
  EWriteArray a _ _ -> a
  EWriteArrayFloat a _ _ -> a
  EGetEnvInt a _ -> a
  EGetEnvString a _ -> a
  EStencil a _ _ _ -> a
  EBoundLetIn a _ _ _ _ -> a
  EIterate a _ _ _ -> a
  EReify a _ -> a

deriving instance (Show a) => Show (Exp a)

deriving instance (Eq a) => Eq (Exp a)

deriving instance (Ord a) => Ord (Exp a)

-- | Unary operators in surface syntax.
data UnOperator a
  = Not a     -- ^ Logical negation.
  | Fst a     -- ^ First projection.
  | Snd a     -- ^ Second projection.
  | Sqrt a    -- ^ Square root (@Float -> Float@).
  | ExpF a    -- ^ Natural exponential (@Float -> Float@).
  | Log a     -- ^ Natural logarithm (@Float -> Float@).
  | Sin a     -- ^ Sine (@Float -> Float@).
  | Cos a     -- ^ Cosine (@Float -> Float@).
  | AbsF a    -- ^ Absolute value (@Float -> Float@).
  | FloorF a  -- ^ Floor (@Float -> Float@).
  | CeilF a   -- ^ Ceiling (@Float -> Float@).
  | Erf a     -- ^ Error function (@Float -> Float@).
  | Tan a     -- ^ Tangent (@Float -> Float@).
  | Asin a    -- ^ Arc sine (@Float -> Float@).
  | Acos a    -- ^ Arc cosine (@Float -> Float@).
  | Atan a    -- ^ Arc tangent (@Float -> Float@).
  | Tanh a    -- ^ Hyperbolic tangent (@Float -> Float@).
  | FloatOf a -- ^ Integer-to-float cast (@Int -> Float@).
  | IntOf a   -- ^ Float-to-integer truncation toward zero (@Float -> Int@).
  deriving (Functor, Foldable, Show, Eq, Ord)

-- | Binary operators in surface syntax.
data Operator a
  = Plus a    -- ^ Integer addition.
  | Minus a   -- ^ Integer subtraction.
  | Times a   -- ^ Integer multiplication.
  | Divide a  -- ^ Integer division.
  | Mod a     -- ^ Integer remainder, truncating toward zero as in C (`(-1) % m` is -1).
  | Eq a      -- ^ Integer equality.
  | Neq a     -- ^ Integer inequality.
  | Lt a      -- ^ Integer less-than.
  | Le a      -- ^ Integer less-than-or-equal.
  | Gt a      -- ^ Integer greater-than.
  | Ge a      -- ^ Integer greater-than-or-equal.
  | And a     -- ^ Boolean conjunction.
  | Or a      -- ^ Boolean disjunction.
  | PlusF a   -- ^ Float addition.
  | MinusF a  -- ^ Float subtraction.
  | TimesF a  -- ^ Float multiplication.
  | DivideF a -- ^ Float division.
  | EqF a     -- ^ Float equality.
  | NeqF a    -- ^ Float inequality.
  | LtF a     -- ^ Float less-than.
  | LeF a     -- ^ Float less-than-or-equal.
  | GtF a     -- ^ Float greater-than.
  | GeF a     -- ^ Float greater-than-or-equal.
  | Atan2 a   -- ^ Two-argument arc tangent @atan2 y x@ (prefix form).
  | PowF a    -- ^ Float power @pow_f x y@ (prefix form).
  | MinF a    -- ^ Float minimum @min_f x y@ (prefix form).
  | MaxF a    -- ^ Float maximum @max_f x y@ (prefix form).
  deriving (Functor, Foldable, Show, Eq, Ord)

-- | Float builtins written in prefix form (@atan2 y x@) rather than infix.
isPrefixOperator :: Operator a -> Bool
isPrefixOperator op = case op of
  Atan2 _ -> True
  PowF _  -> True
  MinF _  -> True
  MaxF _  -> True
  _       -> False

-- | Patterns used for function parameters and destructuring binds.
data Pat a
  = PVar a Var
  | PVec a [Pat a]
  | -- | Bound-annotated index pattern: @[i bound E]@.
    -- Declares that the index variable @i@ is in @[0, E)@.  Used inside
    -- @generate@ to enable value-bound propagation to the output array.
    PBound a Var (Exp a)
  | PPair a (Pat a) (Pat a)
    -- ^ Pair destructuring pattern: @(p1, p2)@.  Allows single-argument
    --   functions to bind both components of a pair argument.
  deriving (Functor, Foldable)

instance (Show a) => Show (Pat a) where
  show (PVar a v) = "PVar (" ++ show a ++ ") " ++ show v
  show (PVec a ps) = "PVec (" ++ show a ++ ") " ++ show ps
  show (PBound a v _) = "PBound (" ++ show a ++ ") " ++ show v ++ " <expr>"
  show (PPair a p1 p2) = "PPair (" ++ show a ++ ") " ++ show p1 ++ " " ++ show p2

instance (Eq a) => Eq (Pat a) where
  PVar a1 v1       == PVar a2 v2       = a1 == a2 && v1 == v2
  PVec a1 ps1      == PVec a2 ps2      = a1 == a2 && ps1 == ps2
  PBound a1 v1 _   == PBound a2 v2 _   = a1 == a2 && v1 == v2
  PPair a1 p1a p1b == PPair a2 p2a p2b = a1 == a2 && p1a == p2a && p1b == p2b
  _                == _                = False

patConstructorRank :: Pat a -> Int
patConstructorRank = \case
  PVar {} -> 0
  PVec {} -> 1
  PBound {} -> 2
  PPair {} -> 3

compareSamePattern :: Ord a => Pat a -> Pat a -> Ordering
compareSamePattern (PVar a1 v1) (PVar a2 v2) = compare a1 a2 <> compare v1 v2
compareSamePattern (PVec a1 ps1) (PVec a2 ps2) = compare a1 a2 <> compare ps1 ps2
compareSamePattern (PBound a1 v1 _) (PBound a2 v2 _) = compare a1 a2 <> compare v1 v2
compareSamePattern (PPair a1 p1a p1b) (PPair a2 p2a p2b) =
  compare a1 a2 <> compare p1a p2a <> compare p1b p2b
compareSamePattern _ _ = EQ

instance (Ord a) => Ord (Pat a) where
  compare p1 p2 =
    compare (patConstructorRank p1) (patConstructorRank p2)
      <> compareSamePattern p1 p2

-- | Apply a function to the immediate sub-expressions of an expression,
-- including those inside its local declarations, patterns, shapes and
-- boundary conditions.
mapSubExps :: (Exp a -> Exp a) -> Exp a -> Exp a
mapSubExps f e = case e of
  EInt {}    -> e
  EFloat {}  -> e
  EVar {}    -> e
  EString {} -> e
  EUnit {}   -> e
  EBool {}   -> e
  EOp {}     -> e
  EVec a es -> EVec a (map f es)
  EApp a g x -> EApp a (f g) (f x)
  EIfThen a c t -> EIfThen a (f c) (f t)
  EIfThenElse a c t el -> EIfThenElse a (f c) (f t) (f el)
  ENeg a x -> ENeg a (f x)
  EBinOp a l op r -> EBinOp a (f l) op (f r)
  EUnOp a op x -> EUnOp a op (f x)
  ELetIn a (Dec da n ps w ann b) body -> ELetIn a (Dec da n (map pat ps) w ann (f b)) (f body)
  EBoundLetIn a v bnd rhs body -> EBoundLetIn a v (f bnd) (f rhs) (f body)
  EProj a i x -> EProj a i (f x)
  EPair a x y -> EPair a (f x) (f y)
  ERecord a fs -> ERecord a [(k, f v) | (k, v) <- fs]
  ERecordProj a x k -> ERecordProj a (f x) k
  EGenerate a sz g -> EGenerate a (f sz) (f g)
  EMap a g arr -> EMap a (f g) (f arr)
  EZipWith a g x y -> EZipWith a (f g) (f x) (f y)
  EAppend a x y -> EAppend a (f x) (f y)
  EReduce a g z arr -> EReduce a (f g) (f z) (f arr)
  EReduceGenerate a g z sh gen -> EReduceGenerate a (f g) (f z) (f sh) (f gen)
  EIterate a n i g -> EIterate a (f n) (f i) (f g)
  EFoldl a g z arr -> EFoldl a (f g) (f z) (f arr)
  EFoldlWhile a p g z arr -> EFoldlWhile a (f p) (f g) (f z) (f arr)
  EScan a g z arr -> EScan a (f g) (f z) (f arr)
  EScanInclusive a g z arr -> EScanInclusive a (f g) (f z) (f arr)
  EScanR a g z arr -> EScanR a (f g) (f z) (f arr)
  EScanRInclusive a g z arr -> EScanRInclusive a (f g) (f z) (f arr)
  ESegmentedReduce a g z o vs -> ESegmentedReduce a (f g) (f z) (f o) (f vs)
  ESortIndices a arr -> ESortIndices a (f arr)
  EIota a n -> EIota a (f n)
  EMakeIndex a n arr -> EMakeIndex a (f n) (f arr)
  ECOOSumDuplicates a x1 x2 x3 x4 x5 x6 -> ECOOSumDuplicates a (f x1) (f x2) (f x3) (f x4) (f x5) (f x6)
  ECSRFromSortedCOO a x1 x2 x3 x4 x5 x6 -> ECSRFromSortedCOO a (f x1) (f x2) (f x3) (f x4) (f x5) (f x6)
  EPermute a c d p arr -> EPermute a (f c) (f d) (f p) (f arr)
  EScatter a c d i x -> EScatter a (f c) (f d) (f i) (f x)
  EScatterGuarded a c d i x g -> EScatterGuarded a (f c) (f d) (f i) (f x) (f g)
  EScatterGenerate a c d i g -> EScatterGenerate a (f c) (f d) (f i) (f g)
  EScatterChain a c d phases ->
    EScatterChain a (f c) (f d) [ScatterPhase (f i) (f v) (f <$> mg) | ScatterPhase i v mg <- phases]
  EScatterGen a c d phases ->
    EScatterGen a (f c) (f d)
      [ScatterGenPhase (f sh) (f i) (f v) (f <$> mg) | ScatterGenPhase sh i v mg <- phases]
  EScatterPar a c d phases ->
    EScatterPar a (f c) (f d)
      [ScatterGenPhase (f sh) (f i) (f v) (f <$> mg) | ScatterGenPhase sh i v mg <- phases]
  EGather a i arr -> EGather a (f i) (f arr)
  EIndex a i arr -> EIndex a (f i) (f arr)
  ECheckIndex a i d arr -> ECheckIndex a (f i) (f d) (f arr)
  EFilter a m g xs -> EFilter a m (f g) (f xs)
  EOpenDyn a e -> EOpenDyn a (f e)
  EFill a sz v -> EFill a (f sz) (f v)
  EShapeOf a arr -> EShapeOf a (f arr)
  EReplicate a dims arr -> EReplicate a (map shapeDim dims) (f arr)
  ESlice a dims arr -> ESlice a (map sliceDim dims) (f arr)
  EReshape a sz arr -> EReshape a (f sz) (f arr)
  EStencil a bc g arr -> EStencil a (boundary bc) (f g) (f arr)
  EReify a arr -> EReify a (f arr)
  EReadArray a sz p -> EReadArray a (f sz) (f p)
  EReadArrayFloat a sz p -> EReadArrayFloat a (f sz) (f p)
  EWriteArray a arr p -> EWriteArray a (f arr) (f p)
  EWriteArrayFloat a arr p -> EWriteArrayFloat a (f arr) (f p)
  EGetEnvInt a x -> EGetEnvInt a (f x)
  EGetEnvString a x -> EGetEnvString a (f x)
  where
    pat p = case p of
      PBound pa v x -> PBound pa v (f x)
      PVec pa ps -> PVec pa (map pat ps)
      PPair pa p1 p2 -> PPair pa (pat p1) (pat p2)
      _ -> p
    shapeDim d = case d of
      ShapeAny a x -> ShapeAny a (f x)
      ShapeDim a x -> ShapeDim a (f x)
      _ -> d
    sliceDim d = case d of
      SliceRange a st l -> SliceRange a (f st) (f l)
      _ -> d
    boundary bc = case bc of
      BConst x -> BConst (f x)
      _ -> bc
