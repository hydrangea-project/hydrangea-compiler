{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module: Language.Hydrangea.GatherBoundsSpec
--
-- Tests for static index bounds checking ("Language.Hydrangea.BoundsCheck"),
-- mostly of gathers and scatters whose indices come from other arrays.  A
-- refuted access is an error; an access the checker can neither prove nor
-- refute is a warning.
module Language.Hydrangea.GatherBoundsSpec (spec) where

import Data.ByteString.Lazy.Char8 (ByteString)
import Data.ByteString.Lazy.Char8 qualified as BS
import Data.List (isInfixOf)
import Language.Hydrangea.Frontend (inferDecsTop, inferDecsTopWithWarnings, readDecs, typeCheckExp, readExp)
import Test.Hspec

-- | Parse and type-check a sequence of top-level declarations.
-- Returns @Right _@ on success, @Left msg@ on error.
checkDecs :: ByteString -> IO (Either String ())
checkDecs src =
  case readDecs src of
    Left err   -> pure (Left ("Parse error: " ++ err))
    Right decs -> do
      result <- inferDecsTop decs
      pure $ case result of
        Left msg -> Left msg
        Right _  -> Right ()

expectDecsOk :: ByteString -> Expectation
expectDecsOk src = do
  result <- checkDecs src
  case result of
    Left msg -> expectationFailure ("Expected success but got error: " ++ msg)
    Right () -> pure ()

expectDecsError :: ByteString -> (String -> Bool) -> Expectation
expectDecsError src predicate = do
  result <- checkDecs src
  case result of
    Left msg -> msg `shouldSatisfy` predicate
    Right () -> expectationFailure "Expected a type error but typechecking succeeded"

-- | The program type-checks and every obligation is proved: no warnings.
expectVerified :: [ByteString] -> Expectation
expectVerified src = boundsWarnings src >>= (`shouldBe` Right [])

-- | Some obligation is not proved: an error or a warning.
expectUnverified :: [ByteString] -> Expectation
expectUnverified src = boundsWarnings src >>= (`shouldNotBe` Right [])

boundsWarnings :: [ByteString] -> IO (Either String [String])
boundsWarnings src = case readDecs (BS.unlines src) of
  Left err -> fail ("Parse error: " ++ err)
  Right decs -> fmap (map show . snd) <$> inferDecsTopWithWarnings decs

-- | Parse and type-check a single expression (helper for iota/make_index type
-- shape tests that can be written as expressions).
expectExpOk :: ByteString -> Expectation
expectExpOk src =
  case readExp src of
    Left err -> expectationFailure ("Parse error: " ++ err)
    Right e  -> do
      res <- typeCheckExp e
      case res of
        Left msg -> expectationFailure ("Expected success but got: " ++ msg)
        Right _  -> pure ()

spec :: Spec
spec = describe "gather bounds checking" $ do

  -- ------------------------------------------------------------------ --
  -- iota
  -- ------------------------------------------------------------------ --
  describe "iota" $ do

    it "typechecks iota as an expression" $ do
      expectExpOk "iota 5"

    it "typechecks iota as a top-level binding" $ do
      expectDecsOk $ BS.unlines
        [ "let idx = iota 5"
        , "let main = idx"
        ]

    it "iota n is a safe index for a same-sized source array" $ do
      -- iota 5 produces elements in [0,5); src has 5 elements — safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [5] (let f [i] = i in f)"
        , "let idx = iota 5"
        , "let main = gather idx src"
        ]

    it "iota n is a safe index when source is strictly larger" $ do
      -- iota 3 elements all < 3 <= 10 — safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [10] (let f [i] = i in f)"
        , "let idx = iota 3"
        , "let main = gather idx src"
        ]

    it "iota n is rejected when source is smaller" $ do
      -- iota 10 elements may be up to 9; src has only 5 — unsafe
      expectDecsError
        ( BS.unlines
            [ "let src = generate [5] (let f [i] = i in f)"
            , "let idx = iota 10"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "iota 1 is a safe index for a 1-element source" $ do
      expectDecsOk $ BS.unlines
        [ "let src = generate [1] (let f [i] = i in f)"
        , "let idx = iota 1"
        , "let main = gather idx src"
        ]

  -- ------------------------------------------------------------------ --
  -- sort_indices
  -- ------------------------------------------------------------------ --
  describe "sort_indices" $ do

    it "sort_indices result is a safe index for the source array" $ do
      -- sort_indices keys is a permutation of [0, len(keys)), always safe
      expectDecsOk $ BS.unlines
        [ "let keys = generate [5] (let f [i] = i in f)"
        , "let perm = sort_indices keys"
        , "let main = gather perm keys"
        ]

    it "sort_indices result is a safe index for a same-sized array" $ do
      expectDecsOk $ BS.unlines
        [ "let keys  = generate [8] (let f [i] = i in f)"
        , "let vals  = generate [8] (let f [i] = i * 2 in f)"
        , "let perm  = sort_indices keys"
        , "let main  = gather perm vals"
        ]

    it "sort_indices result is rejected when dest is smaller than source" $ do
      -- perm indexes into src (size 3) but perm values come from keys (size 5)
      -- so values can be up to 4, but src only has 3 elements — unsafe
      expectDecsError
        ( BS.unlines
            [ "let keys = generate [5] (let f [i] = i in f)"
            , "let src  = generate [3] (let f [i] = i in f)"
            , "let perm = sort_indices keys"
            , "let main = gather perm src"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- make_index
  -- ------------------------------------------------------------------ --
  describe "make_index" $ do

    it "make_index asserts a bound that satisfies gather" $ do
      expectDecsOk $ BS.unlines
        [ "let src     = generate [10] (let f [i] = i in f)"
        , "let raw_idx = generate [5]  (let f [i] = 0 in f)"
        , "let idx     = make_index 10 raw_idx"
        , "let main    = gather idx src"
        ]

    it "make_index with bound equal to source size is accepted" $ do
      expectDecsOk $ BS.unlines
        [ "let src     = generate [4] (let f [i] = i in f)"
        , "let raw_idx = generate [4] (let f [i] = 0 in f)"
        , "let idx     = make_index 4 raw_idx"
        , "let main    = gather idx src"
        ]

    it "make_index with bound larger than source is rejected" $ do
      expectDecsError
        ( BS.unlines
            [ "let src     = generate [4] (let f [i] = i in f)"
            , "let raw_idx = generate [5] (let f [i] = i in f)"
            , "let idx     = make_index 5 raw_idx"
            , "let main    = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- gather with untracked indices: a warning, not a silent pass
  -- ------------------------------------------------------------------ --
  describe "gather without established bounds" $ do

    it "gather with indices read from a file emits 'could not verify' warning" $ do
      -- The checker does not know the contents of input files, so it cannot
      -- prove the gather safe; it warns rather than passing silently.
      let src = BS.unlines
            [ "let src = generate [5] (let g [i] = i in g)"
            , "let idx = read_array [5] \"idx.csv\""
            , "let main = gather idx src"
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg -> expectationFailure ("Expected success with warning: " ++ msg)
            Right (_, warnings) ->
              warnings `shouldSatisfy` any (isInfixOf "could not verify")

    it "gather with a division body is verified exactly" $ do
      let src = BS.unlines
            [ "let src = generate [10] (let g [i] = i * 2 in g)"
            , "let idx = generate [3]  (let f [i] = i / 2 in f)"
            , "let main = gather idx src"
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg -> expectationFailure ("Expected success: " ++ msg)
            Right (_, warnings) ->
              warnings `shouldSatisfy` all (not . isInfixOf "could not verify")

  -- ------------------------------------------------------------------ --
  -- Division under a bound annotation
  -- ------------------------------------------------------------------ --
  -- For [i bound N], i / k lies below (N-1)/k + 1.
  -- ------------------------------------------------------------------ --
  describe "division bounds with PBound annotation" $ do

    it "PBound i/2: bound = ceil(10/2) = 5; safe when source has 5 elements" $ do
      -- [i bound 10]: i < 10 → i/2 < (10-1)/2+1 = 5.  5 ≤ 5
      expectDecsOk $ BS.unlines
        [ "let src = generate [5] (let g [i] = i in g)"
        , "let idx = generate [10] (let f [i bound 10] = i / 2 in f)"
        , "let main = gather idx src"
        ]

    it "PBound i/2: bound = 5; rejected when source has only 4 elements" $ do
      -- [i bound 10] → i/2 bound = 5, but src has only 4 elements → unsafe.
      expectDecsError
        ( BS.unlines
            [ "let src = generate [4] (let g [i] = i in g)"
            , "let idx = generate [10] (let f [i bound 10] = i / 2 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "PBound i/3: bound = ceil(9/3) = 3; safe when source has 3 elements" $ do
      -- [i bound 9] → i/3 bound = (9-1)/3+1 = 3.  3 ≤ 3
      expectDecsOk $ BS.unlines
        [ "let src = generate [3] (let g [i] = i in g)"
        , "let idx = generate [9] (let f [i bound 9] = i / 3 in f)"
        , "let main = gather idx src"
        ]

    it "PBound (i/2)+1: bound = 6; safe when source has 6 elements" $ do
      -- [i bound 10] → i/2 bound = 5 → (i/2)+1 bound = 6.  6 ≤ 6
      expectDecsOk $ BS.unlines
        [ "let src = generate [6] (let g [i] = i in g)"
        , "let idx = generate [10] (let f [i bound 10] = i / 2 + 1 in f)"
        , "let main = gather idx src"
        ]

    it "PBound (i/2)+1: bound = 6; rejected when source has only 5 elements" $ do
      -- [i bound 10] → (i/2)+1 bound = 6, but src has only 5 elements → unsafe.
      expectDecsError
        ( BS.unlines
            [ "let src = generate [5] (let g [i] = i in g)"
            , "let idx = generate [10] (let f [i bound 10] = i / 2 + 1 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")
  -- ------------------------------------------------------------------ --
  -- A generate body that is arithmetic over the index variable (i + 1,
  -- i % M, i * k, a constant) needs no [i bound N] annotation.
  -- ------------------------------------------------------------------ --
  describe "generate body bound auto-inference without PBound" $ do

    it "i+1 body: safe gather into N+1-element source passes" $ do
      -- i < 5, so i+1 ≤ 5; src has 6 elements — safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [6] (let g [i] = i in g)"
        , "let idx = generate [5] (let f [i] = i + 1 in f)"
        , "let main = gather idx src"
        ]

    it "i+1 body: unsafe gather into N-element source is rejected" $ do
      -- i < 5, so i+1 ≤ 5; src has only 5 elements — unsafe
      expectDecsError
        ( BS.unlines
            [ "let src = generate [5] (let g [i] = i in g)"
            , "let idx = generate [5] (let f [i] = i + 1 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "i%4 body: safe gather into 4-element source passes" $ do
      -- i % 4 is in [0, 4); src has 4 elements — safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [4] (let g [i] = i in g)"
        , "let idx = generate [10] (let f [i] = i % 4 in f)"
        , "let main = gather idx src"
        ]

    it "i%4 body: unsafe gather into 3-element source is rejected" $ do
      -- i % 4 may be up to 3; src has only 3 elements — unsafe
      expectDecsError
        ( BS.unlines
            [ "let src = generate [3] (let g [i] = i in g)"
            , "let idx = generate [10] (let f [i] = i % 4 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "i*2 body: safe gather into 2N-element source passes" $ do
      -- i < 5, so i*2 < 10; src has 10 elements — safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [10] (let g [i] = i in g)"
        , "let idx = generate [5]  (let f [i] = i * 2 in f)"
        , "let main = gather idx src"
        ]

    it "i*2 body: unsafe gather into N-element source is rejected" $ do
      -- i < 5, so i*2 < 10; src has only 5 elements — unsafe
      expectDecsError
        ( BS.unlines
            [ "let src = generate [5] (let g [i] = i in g)"
            , "let idx = generate [5] (let f [i] = i * 2 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "constant 0 body: safe gather into any non-empty source passes" $ do
      -- All elements are 0; src has 5 elements — safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [5] (let g [i] = i in g)"
        , "let idx = generate [10] (let f [i] = 0 in f)"
        , "let main = gather idx src"
        ]

    it "constant 3 body: safe gather into 4-element source passes" $ do
      -- All elements are 3; src has 4 elements — safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [4] (let g [i] = i in g)"
        , "let idx = generate [10] (let f [i] = 3 in f)"
        , "let main = gather idx src"
        ]

    it "constant 3 body: unsafe gather into 3-element source is rejected" $ do
      -- All elements are 3; src has only 3 elements — unsafe
      expectDecsError
        ( BS.unlines
            [ "let src = generate [3] (let g [i] = i in g)"
            , "let idx = generate [10] (let f [i] = 3 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "scatter with i*2 indices auto-inferred: safe into 2N-element dst passes" $ do
      -- i < 5, i*2 < 10; dst has 10 elements — safe
      expectDecsOk $ BS.unlines
        [ "let n   = 5"
        , "let dst  = fill [10] 0"
        , "let vals = fill [n] 1"
        , "let main = scatter (+) dst"
        , "  (generate [n] (let f [i] = i * 2 in f))"
        , "  vals"
        ]

    it "scatter with i*2 indices: rejected when dst is too small" $ do
      -- i < 5, i*2 < 10; dst has only 5 elements — unsafe
      expectDecsError
        ( BS.unlines
            [ "let n   = 5"
            , "let dst  = fill [5] 0"
            , "let vals = fill [n] 1"
            , "let main = scatter (+) dst"
            , "  (generate [n] (let f [i] = i * 2 in f))"
            , "  vals"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- PBound value bound propagation through generator bodies
  -- ------------------------------------------------------------------ --
  describe "PBound value bound propagation" $ do

    it "identity body [i bound N] propagates bound N to gather" $ do
      -- generate [N] (let f [i bound N] = i in f) has elements below N
      expectDecsOk $ BS.unlines
        [ "let src = generate [5] (let g [i] = i in g)"
        , "let idx = generate [5] (let f [i bound 5] = i in f)"
        , "let main = gather idx src"
        ]

    it "i+1 body with [i bound N] propagates bound N+1" $ do
      -- elements < N+1; src size = N+1 — safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [6] (let g [i] = i in g)"
        , "let idx = generate [5] (let f [i bound 5] = i + 1 in f)"
        , "let main = gather idx src"
        ]

    it "i+1 body with wrong source size is rejected" $ do
      -- elements bounded by N+1=6 but src has only 5 — unsafe
      expectDecsError
        ( BS.unlines
            [ "let src = generate [5] (let g [i] = i in g)"
            , "let idx = generate [5] (let f [i bound 5] = i + 1 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "generate with a division body and no annotation is checked exactly" $ do
      -- i / 2 for i < 5 is at most 2, so the gather into 3 elements is safe
      -- and into 2 elements is not.  No annotation is needed either way.
      expectDecsOk
        ( BS.unlines
            [ "let src = generate [3] (let g [i] = i in g)"
            , "let idx = generate [5] (let f [i] = i / 2 in f)"
            , "let main = gather idx src"
            ]
        )
      expectDecsError
        ( BS.unlines
            [ "let src = generate [2] (let g [i] = i in g)"
            , "let idx = generate [5] (let f [i] = i / 2 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "PBound soundness check: shape must not exceed declared bound" $ do
      -- generate [10] with [i bound 5] — shape 10 > bound 5: unsound
      expectDecsError
        ( BS.unlines
            [ "let src = generate [5] (let g [i] = i in g)"
            , "let idx = generate [10] (let f [i bound 5] = i in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- make_index obligation discharge
  -- ------------------------------------------------------------------ --
  describe "make_index obligation discharge" $ do

    -- When the elements are known to be in range (here, a generate whose body
    -- is a constant), the make_index assertion is proved without a warning.
    it "make_index with known source bound is discharged cleanly" $ do
      let src = BS.unlines
            [ "let src     = generate [10] (let f [i] = i in f)"
            , "let raw_idx = generate [5]  (let f [i] = 0 in f)"
            , "let idx     = make_index 10 raw_idx"
            , "let main    = gather idx src"
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg  -> expectationFailure ("Expected success: " ++ msg)
            Right (_, warnings) ->
              warnings `shouldSatisfy` all (not . isInfixOf "make_index bound not statically verified")

    -- When the elements are not known, the assertion can be neither proved
    -- nor refuted, which is a "could not verify" note rather than an error.
    it "make_index with unknown source bound emits could-not-verify note" $ do
      let src = BS.unlines
            [ "let src     = generate [10] (let f [i] = i in f)"
            , "let raw_idx = read_array [5] \"idx.csv\""
            , "let idx     = make_index 10 raw_idx"
            , "let main    = gather idx src"
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg  -> expectationFailure ("Expected success with warning: " ++ msg)
            Right (_, warnings) -> do
              warnings `shouldSatisfy` all (not . isInfixOf "make_index bound not statically verified")
              warnings `shouldSatisfy` any (isInfixOf "could not verify")

  describe "generator bodies of fused forms" $ do

    it "checks the generator of reduce_generate" $ do
      expectDecsError
        ( BS.unlines
            [ "let xs = generate [4] (fn [i] => i)"
            , "let main = index () (reduce_generate (+) 0 [5] (fn [k] => index [k] xs))"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "accepts a reduce_generate whose generator is in bounds" $ do
      expectDecsOk
        ( BS.unlines
            [ "let xs = generate [5] (fn [i] => i)"
            , "let main = index () (reduce_generate (+) 0 [5] (fn [k] => index [k] xs))"
            ]
        )

  -- ------------------------------------------------------------------ --
  -- index bounds checking
  -- ------------------------------------------------------------------ --
  describe "index bounds checking" $ do

    it "index with EBoundLetIn bound is safe when arr is large enough" $ do
      -- let y bound 5 = 3 in index [y] arr; arr has 5 elements → safe
      expectDecsOk $ BS.unlines
        [ "let arr  = generate [5] (let f [i] = i in f)"
        , "let main = let y bound 5 = 3 in index [y] arr"
        ]

    it "index with bound larger than arr is rejected" $ do
      -- let y bound 5 = 3 in index [y] arr; arr has 4 elements → unsafe
      expectDecsError
        ( BS.unlines
            [ "let arr  = generate [4] (let f [i] = i in f)"
            , "let main = let y bound 5 = 4 in index [y] arr"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "index x+1 with bound is safe when arr is large enough" $ do
      -- x bound 5 → bound of x+1 = 6 → arr has 6 elements → safe
      expectDecsOk $ BS.unlines
        [ "let arr  = generate [6] (let f [i] = i in f)"
        , "let main = let x bound 5 = 3 in index [x + 1] arr"
        ]

    it "index x+1 with bound too large is rejected" $ do
      -- x bound 5 → bound of x+1 = 6 → arr has 5 elements → unsafe
      expectDecsError
        ( BS.unlines
            [ "let arr  = generate [5] (let f [i] = i in f)"
            , "let main = let x bound 5 = 4 in index [x + 1] arr"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "index inside generator with PBound is safe" $ do
      -- i bound 5 via PBound, arr has 5 elements → safe
      expectDecsOk $ BS.unlines
        [ "let arr  = generate [5] (let f [i] = i in f)"
        , "let main = generate [5] (let f [i bound 5] = index [i] arr in f)"
        ]

    it "index inside generator with PBound, arr too small, is rejected" $ do
      -- i bound 5 via PBound, arr has 4 elements → unsafe
      expectDecsError
        ( BS.unlines
            [ "let arr  = generate [4] (let f [i] = i in f)"
            , "let main = generate [5] (let f [i bound 5] = index [i] arr in f)"
            ]
        )
        (isInfixOf "UnsatConstraints")

  describe "standalone function obligations" $ do
    it "defers a standalone index obligation to call sites without warning" $ do
      -- A function is checked where it is called, so a function no call reaches
      -- gives no warning.
      let src = BS.unlines
            [ "let arr  = generate [5] (let f [i] = i in f)"
            , "let f [i] = index [i] arr"  -- standalone function, i is free
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg -> expectationFailure ("Expected success: " ++ msg)
            Right (_, warnings) ->
              warnings `shouldBe` []

  describe "parametric index safety" $ do
    it "verifies index safety when generate size matches indexed array size" $ do
      -- f [i] indexes into 5-element arr; main = generate [5] f is safe
      expectDecsOk $ BS.unlines
        [ "let arr  = generate [5] (let g [i] = i in g)"
        , "let f [i] = index [i] arr"
        , "let main = generate [5] f"
        ]

    it "rejects index safety when generate size exceeds indexed array size" $ do
      -- f [i] indexes into 3-element arr; main = generate [5] f is unsafe
      expectDecsError
        ( BS.unlines
            [ "let arr  = generate [3] (let g [i] = i in g)"
            , "let f [i] = index [i] arr"
            , "let main = generate [5] f"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "verifies concrete index variable when value is known" $ do
      -- let x = 2 in index [x] arr where arr has 5 elements
      -- x = 2, and 2 < 5
      let src = BS.unlines
            [ "let arr  = generate [5] (let g [i] = i in g)"
            , "let main = let x = 2 in index [x] arr"
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg -> expectationFailure ("Expected success: " ++ msg)
            Right (_, warnings) ->
              warnings `shouldSatisfy` all (not . isInfixOf "could not verify")

    it "rejects concrete out-of-bounds index variable" $ do
      -- let x = 6 in index [x] arr where arr has 5 elements → 6 < 5 is false
      expectDecsError
        ( BS.unlines
            [ "let arr  = generate [5] (let g [i] = i in g)"
            , "let main = let x = 6 in index [x] arr"
            ]
        )
        (isInfixOf "UnsatConstraints")

    -- Arithmetic over let-bound constants is computed exactly.

    it "verifies arithmetic index when result is in bounds" $ do
      -- let x = 3 in index [x + 1] arr (5 elements) → 4 < 5
      let src = BS.unlines
            [ "let arr  = generate [5] (let g [i] = i in g)"
            , "let main = let x = 3 in index [x + 1] arr"
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg -> expectationFailure ("Expected success: " ++ msg)
            Right (_, warnings) ->
              warnings `shouldSatisfy` all (not . isInfixOf "could not verify")

    it "rejects arithmetic index at exact boundary" $ do
      -- let x = 4 in index [x + 1] arr (5 elements) → 5 < 5 is false
      expectDecsError
        ( BS.unlines
            [ "let arr  = generate [5] (let g [i] = i in g)"
            , "let main = let x = 4 in index [x + 1] arr"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "verifies last valid concrete index" $ do
      -- let x = 4 in index [x] arr (5 elements) → 4 < 5
      let src = BS.unlines
            [ "let arr  = generate [5] (let g [i] = i in g)"
            , "let main = let x = 4 in index [x] arr"
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg -> expectationFailure ("Expected success: " ++ msg)
            Right (_, warnings) ->
              warnings `shouldSatisfy` all (not . isInfixOf "could not verify")

    it "rejects index at exactly arr size" $ do
      -- let x = 5 in index [x] arr (5 elements) → 5 < 5 is false
      expectDecsError
        ( BS.unlines
            [ "let arr  = generate [5] (let g [i] = i in g)"
            , "let main = let x = 5 in index [x] arr"
            ]
        )
        (isInfixOf "UnsatConstraints")

    -- Inline generator lambdas are checked like named functions.

    it "verifies index inside inline generator lambda" $ do
      -- generate [5] (let f [i] = index [i] arr in f) where arr has 5 elements
      expectDecsOk $ BS.unlines
        [ "let arr  = generate [5] (let g [i] = i in g)"
        , "let main = generate [5] (let f [i] = index [i] arr in f)"
        ]

    it "rejects index inside inline generator lambda when size mismatches" $ do
      -- generate [5] (let f [i] = index [i] arr in f) where arr has 3 elements
      expectDecsError
        ( BS.unlines
            [ "let arr  = generate [3] (let g [i] = i in g)"
            , "let main = generate [5] (let f [i] = index [i] arr in f)"
            ]
        )
        (isInfixOf "UnsatConstraints")

    -- Chained index: f accesses two arrays; both must be safe.

    it "verifies when both arrays match the generate size" $ do
      expectDecsOk $ BS.unlines
        [ "let a = generate [4] (let g [i] = i in g)"
        , "let b = generate [4] (let g [i] = i * 2 in g)"
        , "let f [i] = index [i] a + index [i] b"
        , "let main = generate [4] f"
        ]

    it "rejects when second array is too small" $ do
      -- a has 4 elements, b has 3 — f indexing b with i up to 3 is unsafe
      expectDecsError
        ( BS.unlines
            [ "let a = generate [4] (let g [i] = i in g)"
            , "let b = generate [3] (let g [i] = i * 2 in g)"
            , "let f [i] = index [i] a + index [i] b"
            , "let main = generate [4] f"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- map bounds propagation
  -- ------------------------------------------------------------------ --
  describe "map bounds propagation" $ do

    it "identity map over iota preserves bound for gather" $ do
      expectDecsOk $ BS.unlines
        [ "let src    = generate [5] (let f [i] = i in f)"
        , "let idx    = map (let f x = x in f) (iota 5)"
        , "let main   = gather idx src"
        ]

    it "map x+1 over iota 5 is safe when source has 6 elements" $ do
      expectDecsOk $ BS.unlines
        [ "let src    = generate [6] (let f [i] = i in f)"
        , "let idx    = map (let f x = x + 1 in f) (iota 5)"
        , "let main   = gather idx src"
        ]

    it "map x+1 over iota 5 is rejected when source has only 5 elements" $ do
      expectDecsError
        ( BS.unlines
            [ "let src    = generate [5] (let f [i] = i in f)"
            , "let idx    = map (let f x = x + 1 in f) (iota 5)"
            , "let main   = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "map x*2 over iota 5 is safe when source has 10 elements" $ do
      expectDecsOk $ BS.unlines
        [ "let src    = generate [10] (let f [i] = i in f)"
        , "let idx    = map (let f x = x * 2 in f) (iota 5)"
        , "let main   = gather idx src"
        ]

    it "map x*2 over iota 5 is rejected when source has only 8 elements" $ do
      expectDecsError
        ( BS.unlines
            [ "let src    = generate [8] (let f [i] = i in f)"
            , "let idx    = map (let f x = x * 2 in f) (iota 5)"
            , "let main   = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "map over generate with PBound propagates bound" $ do
      expectDecsOk $ BS.unlines
        [ "let src    = generate [5]  (let g [i] = i in g)"
        , "let base   = generate [5]  (let f [i bound 5] = i in f)"
        , "let idx    = map (let f x = x in f) base"
        , "let main   = gather idx src"
        ]

    it "chained maps compose bounds correctly" $ do
      expectDecsOk $ BS.unlines
        [ "let src    = generate [12] (let f [i] = i in f)"
        , "let step1  = map (let f x = x + 1 in f) (iota 5)"
        , "let idx    = map (let f x = x * 2 in f) step1"
        , "let main   = gather idx src"
        ]

    it "chained maps rejected when source too small for composed bound" $ do
      expectDecsError
        ( BS.unlines
            [ "let src    = generate [10] (let f [i] = i in f)"
            , "let step1  = map (let f x = x + 1 in f) (iota 5)"
            , "let idx    = map (let f x = x * 2 in f) step1"
            , "let main   = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

  describe "named helper bounds propagation" $ do

    it "tracks a named helper through generate for safe gather without warnings" $ do
      let src = BS.unlines
            [ "let shift x = x + 1"
            , "let src   = generate [6] (let g [i] = i in g)"
            , "let idx   = generate [5] (let f [i] = shift i in f)"
            , "let main  = gather idx src"
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg -> expectationFailure ("Expected success: " ++ msg)
            Right (_, warnings) ->
              warnings `shouldSatisfy` all (not . isInfixOf "could not verify")

    it "rejects a named helper through generate when the source is too small" $ do
      expectDecsError
        ( BS.unlines
            [ "let shift x = x + 1"
            , "let src   = generate [5] (let g [i] = i in g)"
            , "let idx   = generate [5] (let f [i] = shift i in f)"
            , "let main  = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "tracks a curried helper with an exact scalar argument through generate" $ do
      let src = BS.unlines
            [ "let shift_by k x = x + k"
            , "let src   = generate [6] (let g [i] = i in g)"
            , "let idx   = generate [5] (let f [i] = shift_by 1 i in f)"
            , "let main  = gather idx src"
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg -> expectationFailure ("Expected success: " ++ msg)
            Right (_, warnings) ->
              warnings `shouldSatisfy` all (not . isInfixOf "could not verify")

    it "rejects a curried helper through generate when the source is too small" $ do
      expectDecsError
        ( BS.unlines
            [ "let shift_by k x = x + k"
            , "let src   = generate [5] (let g [i] = i in g)"
            , "let idx   = generate [5] (let f [i] = shift_by 1 i in f)"
            , "let main  = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "map with non-inline fn: out-of-bounds caught (f x = x+1, iota 5 vs src [3])" $ do
      -- f x = x + 1 over iota 5 gives elements [1..5]; src has only 3 elements → unsafe.
      expectDecsError
        ( BS.unlines
            [ "let src    = generate [3] (let g [i] = i in g)"
            , "let f x    = x + 1"
            , "let idx    = map f (iota 5)"
            , "let main   = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "map with non-inline fn: in-bounds passes (f x = x+1, iota 5 vs src [6])" $ do
      -- Elements [1..5] from f(iota 5), src has 6 elements → safe.
      expectDecsOk $ BS.unlines
        [ "let src    = generate [6] (let g [i] = i in g)"
        , "let f x    = x + 1"
        , "let idx    = map f (iota 5)"
        , "let main   = gather idx src"
        ]

    -- The elements of iota pass through a mapped function unchanged.
    it "iota element bound propagates through an identity map (safe)" $ do
      -- map identity (iota 5) has elements below 5; src has exactly 5
      -- elements → safe.
      expectDecsOk $ BS.unlines
        [ "let src    = generate [5] (let g [i] = i in g)"
        , "let idx    = map (let f x = x in f) (iota 5)"
        , "let main   = gather idx src"
        ]

    it "iota element bound propagates through an identity map (rejected)" $ do
      -- map identity (iota 5) has elements up to 4; src has only 4 elements
      -- → unsafe.
      expectDecsError
        ( BS.unlines
            [ "let src    = generate [4] (let g [i] = i in g)"
            , "let idx    = map (let f x = x in f) (iota 5)"
            , "let main   = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    -- A named function mapped over iota is checked for the elements it is
    -- applied to.
    it "map with a named function: index in the function rejected" $ do
      -- f i = index [i] src requires i < 3; map f (iota 5) feeds i in [0..4] → unsafe.
      expectDecsError
        ( BS.unlines
            [ "let src    = generate [3] (let g [i] = i in g)"
            , "let f i    = index [i] src"
            , "let main   = map f (iota 5)"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "map with a named function: index in the function accepted" $ do
      -- f i = index [i] src requires i < 5; map f (iota 5) feeds i in [0..4] → safe.
      expectDecsOk $ BS.unlines
        [ "let src    = generate [5] (let g [i] = i in g)"
        , "let f i    = index [i] src"
        , "let main   = map f (iota 5)"
        ]

  -- ------------------------------------------------------------------ --
  -- ------------------------------------------------------------------ --
  describe "fill bounds propagation" $ do

    it "fill with a literal constant gives a bounded array" $ do
      -- fill [5] 3: all elements = 3, bounded by 4; source has 4 elements
      expectDecsOk $ BS.unlines
        [ "let src = generate [4] (let f [i] = i in f)"
        , "let idx = fill [5] 3"
        , "let main = gather idx src"
        ]

    it "fill with too-large constant is rejected" $ do
      -- fill [5] 4: elements = 4, bound = 5; source has 4 elements (< 5)
      expectDecsError
        ( BS.unlines
            [ "let src = generate [4] (let f [i] = i in f)"
            , "let idx = fill [5] 4"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "fill with EBoundLetIn value propagates bound" $ do
      -- let v bound 5 = 3: v < 5; source has 5 elements
      expectDecsOk $ BS.unlines
        [ "let src = generate [5] (let f [i] = i in f)"
        , "let main = let v bound 5 = 3 in gather (fill [3] v) src"
        ]

  -- ------------------------------------------------------------------ --
  -- replicate bounds
  -- ------------------------------------------------------------------ --
  describe "replicate bounds propagation" $ do

    it "replicate preserves value bound for gather" $ do
      -- iota 5 has bound 5; replicate to [2][5] keeps bound; src has 5 elements
      expectDecsOk $ BS.unlines
        [ "let src  = generate [5] (let f [i] = i in f)"
        , "let idx1 = iota 5"
        , "let idx2 = replicate [2, All] idx1"
        , "let main = gather idx2 src"
        ]

    it "replicate with too-large source is rejected" $ do
      expectDecsError
        ( BS.unlines
            [ "let src  = generate [4] (let f [i] = i in f)"
            , "let idx1 = iota 5"
            , "let idx2 = replicate [2, All] idx1"
            , "let main = gather idx2 src"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- slice bounds
  -- ------------------------------------------------------------------ --
  describe "slice bounds propagation" $ do

    it "slice preserves value bound for gather" $ do
      -- iota 10 has bound 10; slice [0:5] gives 5 elements still bounded by 10
      expectDecsOk $ BS.unlines
        [ "let src  = generate [10] (let f [i] = i in f)"
        , "let full = iota 10"
        , "let idx  = slice [[0, 5]] full"
        , "let main = gather idx src"
        ]

    it "slice with too-small source is rejected" $ do
      expectDecsError
        ( BS.unlines
            [ "let src  = generate [4] (let f [i] = i in f)"
            , "let full = iota 10"
            , "let idx  = slice [[0, 5]] full"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- reshape bounds
  -- ------------------------------------------------------------------ --
  describe "reshape bounds propagation" $ do

    it "reshape preserves value bound for gather" $ do
      -- iota 6 has bound 6; reshape to [2][3] keeps bound; src has 6 elements
      expectDecsOk $ BS.unlines
        [ "let src  = generate [6] (let f [i] = i in f)"
        , "let flat = iota 6"
        , "let idx  = reshape [2, 3] flat"
        , "let main = gather idx src"
        ]

    it "reshape with too-small source is rejected" $ do
      expectDecsError
        ( BS.unlines
            [ "let src  = generate [5] (let f [i] = i in f)"
            , "let flat = iota 6"
            , "let idx  = reshape [2, 3] flat"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- gather output bounds (chained gather)
  -- ------------------------------------------------------------------ --
  describe "gather output bounds propagation" $ do

    it "gather result carries source element bound for chained gather" $ do
      -- src2 has elements = indices into src1; gather1 gathers those indices;
      -- gather2 uses gather1 output as new indices into src1
      expectDecsOk $ BS.unlines
        [ "let src1  = generate [5] (let f [i] = i in f)"
        , "let idx1  = iota 5"
        , "let src2  = iota 5"
        , "let tmp   = gather idx1 src2"
        , "let main  = gather tmp src1"
        ]

    it "chained gather is rejected when final source is too small" $ do
      expectDecsError
        ( BS.unlines
            [ "let src1  = generate [4] (let f [i] = i in f)"
            , "let idx1  = iota 5"
            , "let src2  = iota 5"
            , "let tmp   = gather idx1 src2"
            , "let main  = gather tmp src1"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- multi-dimensional gather bounds
  -- ------------------------------------------------------------------ --
  describe "multi-dimensional gather bounds" $ do

    it "2D generate (EVec body) → 2D gather, safe" $ do
      -- generate [K] (let f [k] = [k, 0] in f) produces Array[K] (Int,Int)
      -- where component 0 < K and component 1 < 1 (constant 0).
      -- src : Array[K][10] Int, so dim 0 = K and dim 1 = 10.
      expectDecsOk $ BS.unlines
        [ "let src  = generate [10, 10] (let f [i, j] = i in f)"
        , "let idx  = generate [10] (let f [k] = [k, 0] in f)"
        , "let main = gather idx src"
        ]

    it "2D generate → 2D gather, rejected when first component too large" $ do
      -- src has only 5 rows but the index first component can be up to K=10
      expectDecsError
        ( BS.unlines
            [ "let src  = generate [5, 10] (let f [i, j] = i in f)"
            , "let idx  = generate [10] (let f [k] = [k, 0] in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "2D generate → 2D gather, safe when constant second component is in range" $ do
      expectDecsOk $ BS.unlines
        [ "let src  = generate [10, 5] (let f [i, j] = i in f)"
        , "let idx  = generate [10] (let f [k] = [k, 0] in f)"
        , "let main = gather idx src"
        ]

    it "1D gather with a scalar index array" $ do
      expectDecsOk $ BS.unlines
        [ "let src  = generate [10] (let f [i bound 10] = i in f)"
        , "let idx  = iota 10"
        , "let main = gather idx src"
        ]

    it "map producing pairs → 2D gather, safe" $ do
      -- map (let f x = [x, 0] in f) (iota K) produces Array[K] (Int,Int)
      -- whose components are below K and 1.
      expectDecsOk $ BS.unlines
        [ "let src  = generate [10, 10] (let f [i, j] = i in f)"
        , "let idx  = map (let f x = [x, 0] in f) (iota 10)"
        , "let main = gather idx src"
        ]

  -- ------------------------------------------------------------------ --
  -- scatter_guarded bounds checking
  -- ------------------------------------------------------------------ --
  describe "scatter_guarded bounds checking" $ do

    it "iota N as index into fill [N] 0 is safe" $ do
      -- iota 5 elements in [0,5); dst has 5 elements — safe
      expectDecsOk $ BS.unlines
        [ "let dst  = fill [5] 0"
        , "let idx  = iota 5"
        , "let vals = fill [5] 1"
        , "let keep = fill [5] true"
        , "let main = scatter_guarded (+) dst idx vals keep"
        ]

    it "iota N as index into fill [N+1] 0 is safe" $ do
      -- iota 5 elements bounded by 5; dst has 6 elements — 5 ≤ 6
      expectDecsOk $ BS.unlines
        [ "let dst  = fill [6] 0"
        , "let idx  = iota 5"
        , "let vals = fill [5] 1"
        , "let keep = fill [5] true"
        , "let main = scatter_guarded (+) dst idx vals keep"
        ]

    it "iota 6 as index into fill [5] 0 is rejected" $ do
      -- iota 6 elements may be up to 5; dst has only 5 elements — 6 ≤ 5 is false → unsafe
      expectDecsError
        ( BS.unlines
            [ "let dst  = fill [5] 0"
            , "let idx  = iota 6"
            , "let vals = fill [6] 1"
            , "let keep = fill [6] true"
            , "let main = scatter_guarded (+) dst idx vals keep"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "make_index N annotation satisfies obligation for fill [N]" $ do
      -- make_index N asserts elements below N; fill [N] has N elements → safe
      expectDecsOk $ BS.unlines
        [ "let n    = 8"
        , "let dst  = fill [n] 0"
        , "let raw  = generate [n] (let f [i] = 0 in f)"
        , "let idx  = make_index n raw"
        , "let vals = fill [n] 1"
        , "let keep = fill [n] true"
        , "let main = scatter_guarded (+) dst idx vals keep"
        ]

    it "make_index 6 annotation rejected for fill [5] destination" $ do
      -- make_index 6 asserts bound = 6; dst has dim = 5 — 6 ≤ 5 is false → unsafe
      expectDecsError
        ( BS.unlines
            [ "let dst  = fill [5] 0"
            , "let idx  = make_index 6 (iota 6)"
            , "let vals = fill [6] 1"
            , "let keep = fill [6] true"
            , "let main = scatter_guarded (+) dst idx vals keep"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "untracked index (no make_index) produces a warning, not an error" $ do
      -- Routes read from a file are not tracked, so the checker cannot prove
      -- or refute the scatter: a warning, not an error.
      let src = BS.unlines
            [ "let dst  = fill [5] 0"
            , "let idx  = read_array [5] \"idx.csv\""
            , "let vals = fill [5] 1"
            , "let keep = fill [5] true"
            , "let main = scatter_guarded (+) dst idx vals keep"
            ]
      case readDecs src of
        Left err -> expectationFailure ("Parse error: " ++ err)
        Right decs -> do
          result <- inferDecsTopWithWarnings decs
          case result of
            Left msg -> expectationFailure ("Expected success but got error: " ++ msg)
            Right (_, warnings) ->
              warnings `shouldSatisfy` any (isInfixOf "could not verify")

  -- ------------------------------------------------------------------ --
  -- scatter (unguarded) bounds checking
  -- ------------------------------------------------------------------ --
  describe "scatter bounds checking" $ do

    it "iota N as index into fill [N] 0 is safe for scatter" $ do
      expectDecsOk $ BS.unlines
        [ "let dst  = fill [5] 0"
        , "let idx  = iota 5"
        , "let vals = fill [5] 1"
        , "let main = scatter (+) dst idx vals"
        ]

    it "iota 6 as index into fill [5] 0 is rejected for scatter" $ do
      expectDecsError
        ( BS.unlines
            [ "let dst  = fill [5] 0"
            , "let idx  = iota 6"
            , "let vals = fill [6] 1"
            , "let main = scatter (+) dst idx vals"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- % operator: type checking and bounds inference
  -- ------------------------------------------------------------------ --
  describe "% modulo operator" $ do

    it "x % m typechecks as Int" $ do
      expectDecsOk $ BS.unlines
        [ "let main = 7 % 3"
        ]

    it "% binds tighter than + (precedence)" $ do
      -- 10 % 3 + 1 = 1 + 1 = 2, not 10 % 4 = 2
      expectDecsOk $ BS.unlines
        [ "let main = 10 % 3 + 1"
        ]

    it "% result bound from constant modulus is used for gather" $ do
      -- generate [5] (let f [i bound 5] = i % 3 in f) has elements below 3;
      -- src has 3 → safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [3] (let g [i] = i in g)"
        , "let idx = generate [5] (let f [i bound 5] = i % 3 in f)"
        , "let main = gather idx src"
        ]

    it "% result bound too large for source is rejected" $ do
      -- i % 4 has bound 4; src has only 3 elements → 4 ≤ 3 is false → unsafe
      expectDecsError
        ( BS.unlines
            [ "let src = generate [3] (let g [i] = i in g)"
            , "let idx = generate [5] (let f [i bound 5] = i % 4 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "% with concrete modulus propagates bound for scatter" $ do
      -- i % 4 has bound 4; dst has 4 elements → 4 ≤ 4
      expectDecsOk $ BS.unlines
        [ "let n  = 10"
        , "let dst  = fill [4] 0"
        , "let vals = fill [n] 1"
        , "let keep = fill [n] true"
        , "let main = scatter_guarded (+) dst"
        ,   "  (generate [n] (let f [i bound n] = i % 4 in f))"
        ,   "  vals keep"
        ]

    it "% chain: x % m is a safe EBoundLetIn rhs with bound annotation" $ do
      -- let x bound 5 = 7 % 5 in index [x] arr(5) — x < 5 → safe
      expectDecsOk $ BS.unlines
        [ "let arr  = generate [5] (let g [i] = i in g)"
        , "let main = let x bound 5 = 7 % 5 in index [x] arr"
        ]

  -- ------------------------------------------------------------------ --
  -- Nonlinear integer arithmetic under bound annotations
  -- ------------------------------------------------------------------ --
  describe "NIA bounds verification via EBoundLetIn" $ do

    it "2D flat index: z*ny + y < ny*nz given 0<=y<ny, 0<=z<nz" $ do
      -- let y bound ny = ...; let z bound nz = ...;
      -- let flat bound (ny * nz) = z * ny + y: the bound is proved
      expectDecsOk $ BS.unlines
        [ "let ny = 4"
        , "let nz = 3"
        , "let dst  = fill [(ny * nz)] 0"
        , "let vals = fill [6] 1"
        , "let keep = fill [6] true"
        , "let main = scatter_guarded (+) dst"
        ,   "  (generate [6]"
        ,   "    (let f [i bound 6] ="
        ,   "       let y bound ny = i % ny in"
        ,   "       let z bound nz = (i / ny) % nz in"
        ,   "       let flat bound (ny * nz) = z * ny + y in"
        ,   "       flat in"
        ,   "     f))"
        ,   "  vals keep"
        ]

    it "3D flat index: (z*ny + y)*nx + x < nx*ny*nz" $ do
      -- The voxel_rasterization benchmark pattern, with concrete constants.
      -- x<nx, y<ny, z<nz → (z*ny+y)*nx+x < nx*ny*nz is proved.
      expectDecsOk $ BS.unlines
        [ "let nx = 3"
        , "let ny = 4"
        , "let nz = 2"
        , "let n  = 10"
        , "let dst  = fill [(nx * ny * nz)] 0"
        , "let vals = fill [n] 1"
        , "let keep = fill [n] true"
        , "let main = scatter_guarded (+) dst"
        ,   "  (generate [n]"
        ,   "    (let route [p] ="
        ,   "       let x bound nx = (p * 17 + 3) % nx in"
        ,   "       let y bound ny = (p * 29 + 5) % ny in"
        ,   "       let z bound nz = (p * 43 + 7) % nz in"
        ,   "       let flat bound (nx * ny * nz) = ((z * ny) + y) * nx + x in"
        ,   "       flat in"
        ,   "     route))"
        ,   "  vals keep"
        ]

    it "NIA: incorrect bound on flat index is rejected" $ do
      -- flat = (z*4 + y)*3 + x lies in [0, 24) (it is 23 at z=1, y=3, x=2),
      -- but dst has only nx*ny*nz - 1 = 23 elements → unsafe.
      expectDecsError
        ( BS.unlines
            [ "let nx = 3"
            , "let ny = 4"
            , "let nz = 2"
            , "let n  = 11"
            , "let dst  = fill [(nx * ny * nz - 1)] 0"
            , "let vals = fill [n] 1"
            , "let keep = fill [n] true"
            , "let main = scatter_guarded (+) dst"
            ,   "  (generate [n]"
            ,   "    (let route [p] ="
            ,   "       let x bound nx = (p * 17 + 3) % nx in"
            ,   "       let y bound ny = (p * 29 + 5) % ny in"
            ,   "       let z bound nz = (p * 43 + 7) % nz in"
            ,   "       let flat bound (nx * ny * nz) = ((z * ny) + y) * nx + x in"
            ,   "       flat in"
            ,   "     route))"
            ,   "  vals keep"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- max expression bounds
  -- ------------------------------------------------------------------ --
  -- `max e1 e2` lies below the larger of the bounds of e1 and e2.
  -- ------------------------------------------------------------------ --
  describe "max expression bounds" $ do

    it "max i k: safe gather when source >= max(N, k+1)" $ do
      -- i < 5, k = 3; max(i, 3) < 5; src has 5 elements → safe
      expectDecsOk $ BS.unlines
        [ "let max a b = if a > b then a else b"
        , "let src = generate [5] (let g [i] = i in g)"
        , "let idx = generate [5] (let f [i] = max i 3 in f)"
        , "let main = gather idx src"
        ]

    it "max i k: rejected when source < max(N, k+1)" $ do
      -- i < 5, k = 4; max(i, 4) can be 4; src has only 4 elements → rejected
      expectDecsError
        ( BS.unlines
            [ "let max a b = if a > b then a else b"
            , "let src = generate [4] (let g [i] = i in g)"
            , "let idx = generate [5] (let f [i] = max i 4 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "max i i: safe when source size matches generate size" $ do
      -- i < 3; max(i, i) = i < 3; src has 3 elements → safe
      expectDecsOk $ BS.unlines
        [ "let max a b = if a > b then a else b"
        , "let src = generate [3] (let g [i] = i in g)"
        , "let idx = generate [3] (let f [i] = max i i in f)"
        , "let main = gather idx src"
        ]

    it "max of i and constant too large: rejected" $ do
      -- max(i, 5) where i < 3 → bound is max(3, 6) = 6; src has 5 elements → rejected
      expectDecsError
        ( BS.unlines
            [ "let max a b = if a > b then a else b"
            , "let src = generate [5] (let g [i] = i in g)"
            , "let idx = generate [3] (let f [i] = max i 5 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- if-then-else conditional bounds
  -- ------------------------------------------------------------------ --
  -- Each branch of `if cond then e1 else e2` must be in bounds.
  -- ------------------------------------------------------------------ --
  describe "if-then-else conditional bounds" $ do

    it "if-then-else: safe when both branches in range" $ do
      -- i < 5: then-branch = i+1 (< 6), else-branch = i (< 5); max bound = 6; src has 6 → safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [6] (let g [i] = i in g)"
        , "let idx = generate [5] (let f [i] = if i > 0 then i + 1 else i in f)"
        , "let main = gather idx src"
        ]

    it "if-then-else: rejected when combined bound exceeds source" $ do
      -- then-branch = i+1 (bound 6), else-branch = i (bound 5); max = 6; src has 5 → rejected
      expectDecsError
        ( BS.unlines
            [ "let src = generate [5] (let g [i] = i in g)"
            , "let idx = generate [5] (let f [i] = if i > 0 then i + 1 else i in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "if-then-else with constant branches: safe" $ do
      -- then = 0, else = 1; bound = max(1, 2) = 2; src has 2 elements → safe
      expectDecsOk $ BS.unlines
        [ "let src = generate [2] (let g [i] = i in g)"
        , "let idx = generate [5] (let f [i] = if i > 0 then 0 else 1 in f)"
        , "let main = gather idx src"
        ]

    it "if-then-else with constant branches: rejected when source too small" $ do
      -- then = 0, else = 2; bound = max(1, 3) = 3; src has 2 elements → rejected
      expectDecsError
        ( BS.unlines
            [ "let src = generate [2] (let g [i] = i in g)"
            , "let idx = generate [5] (let f [i] = if i > 0 then 0 else 2 in f)"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- Sizes that flow through several arrays
  -- ------------------------------------------------------------------ --
  describe "transitive constant propagation" $ do

    it "two-hop shape chain: gather safe when sizes match via transitivity" $ do
      -- iota 5 → sort_indices → gather against generate [5]:
      -- the permutation's elements are below 5, and src has 5 elements → safe
      expectDecsOk $ BS.unlines
        [ "let src  = generate [5] (let g [i] = i in g)"
        , "let base = iota 5"
        , "let idx  = sort_indices base"
        , "let main = gather idx src"
        ]

    it "two-hop shape chain: gather rejected when source too small" $ do
      -- iota 6 → sort_indices, gather against generate [5]: elements up to 5 → unsafe
      expectDecsError
        ( BS.unlines
            [ "let src  = generate [5] (let g [i] = i in g)"
            , "let base = iota 6"
            , "let idx  = sort_indices base"
            , "let main = gather idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "three-hop chain: map over sort_indices over iota is verified" $ do
      -- iota 5 → sort_indices (bound = 5) → identity map (bound = 5) → gather [5]
      expectDecsOk $ BS.unlines
        [ "let src  = generate [5] (let g [i] = i in g)"
        , "let base = iota 5"
        , "let perm = sort_indices base"
        , "let idx  = map (let f x = x in f) perm"
        , "let main = gather idx src"
        ]

  -- ------------------------------------------------------------------ --
  -- coo_sum_duplicates / csr_from_sorted_coo element-bound propagation
  -- ------------------------------------------------------------------ --
  -- The index arrays these constructors return (rows/cols for COO, col_idx
  -- for CSR) are known to lie below nrows and ncols, so gathers through them
  -- need no annotations.
  -- ------------------------------------------------------------------ --
  describe "sparse array constructor bound propagation" $ do

    it "COO: gather coo.rows into nrows-sized source accepted" $ do
      -- coo_sum_duplicates 3 4 6 … produces rows below 3;
      -- gather into generate [3] is therefore safe.
      expectDecsOk $ BS.unlines
        [ "let rows = generate [6] (let f [i] = i / 2 in f)"
        , "let cols = generate [6] (let f [i] = i / 2 in f)"
        , "let vals = generate [6] (let f [i] = i + 1 in f)"
        , "let coo  = coo_sum_duplicates 3 4 6 rows cols vals"
        , "let src  = generate [3] (let g [i] = i in g)"
        , "let main = gather coo.rows src"
        ]

    it "COO: gather coo.rows into under-sized source rejected" $ do
      -- rows bound = 3 but src has only 2 elements → unsafe
      expectDecsError
        ( BS.unlines
            [ "let rows = generate [6] (let f [i] = i / 2 in f)"
            , "let cols = generate [6] (let f [i] = i / 2 in f)"
            , "let vals = generate [6] (let f [i] = i + 1 in f)"
            , "let coo  = coo_sum_duplicates 3 4 6 rows cols vals"
            , "let src  = generate [2] (let g [i] = i in g)"
            , "let main = gather coo.rows src"
            ]
        )
        (isInfixOf "UnsatConstraints")

    it "COO: gather coo.cols into ncols-sized source accepted" $ do
      -- cols bound = 4; gather into generate [4] is safe
      expectDecsOk $ BS.unlines
        [ "let rows = generate [6] (let f [i] = i / 2 in f)"
        , "let cols = generate [6] (let f [i] = i / 2 in f)"
        , "let vals = generate [6] (let f [i] = i + 1 in f)"
        , "let coo  = coo_sum_duplicates 3 4 6 rows cols vals"
        , "let src  = generate [4] (let g [i] = i in g)"
        , "let main = gather coo.cols src"
        ]

    it "CSR: gather csr.col_idx into ncols-sized source accepted" $ do
      -- csr_from_sorted_coo 3 4 … produces col_idx below 4;
      -- gather into generate [4] is therefore safe.
      expectDecsOk $ BS.unlines
        [ "let rows = generate [4] (let f [i] = i / 2 in f)"
        , "let cols = generate [4] (let f [i] = i in f)"
        , "let vals = generate [4] (let f [i] = i + 1 in f)"
        , "let csr  = csr_from_sorted_coo 3 4 4 rows cols vals"
        , "let src  = generate [4] (let g [i] = i in g)"
        , "let main = gather csr.col_idx src"
        ]

    it "CSR: gather csr.col_idx into under-sized source rejected" $ do
      -- col_idx bound = 4 but src has only 3 elements → unsafe
      expectDecsError
        ( BS.unlines
            [ "let rows = generate [4] (let f [i] = i / 2 in f)"
            , "let cols = generate [4] (let f [i] = i in f)"
            , "let vals = generate [4] (let f [i] = i + 1 in f)"
            , "let csr  = csr_from_sorted_coo 3 4 4 rows cols vals"
            , "let src  = generate [3] (let g [i] = i in g)"
            , "let main = gather csr.col_idx src"
            ]
        )
        (isInfixOf "UnsatConstraints")

  -- ------------------------------------------------------------------ --
  -- bound propagation through nested lets and generates                 --
  -- ------------------------------------------------------------------ --
  -- An element read from a make_index array, through any chain of lets, is
  -- known to lie below the asserted bound.
  describe "bound propagation through nested lets" $ do

    -- 'col_idx' is a make_index with bound ncols, so an element read from it
    -- is below ncols.
    it "let-bound index element inherits array value bound" $ do
      expectDecsOk $ BS.unlines
        [ "let ncols    = 5"
        , "let nnz      = 4"
        , "let raw_idx  = generate [nnz] (fn [i] => 0)"
        , "let col_idx  = make_index ncols raw_idx"
        , "let x_vec    = generate [ncols] (fn [i] => i)"
        , "let get_val [k] = let col = index [k] col_idx in index [col] x_vec"
        , "let main = generate [nnz] get_val"
        ]

    it "let-bound index element: rejected when dest array too small" $ do
      -- col_idx has value bound ncols=5, but x_vec only has 4 elements.
      expectDecsError
        ( BS.unlines
            [ "let ncols    = 5"
            , "let nnz      = 4"
            , "let raw_idx  = generate [nnz] (fn [i] => i)"
            , "let col_idx  = make_index ncols raw_idx"
            , "let x_vec    = generate [3] (fn [i] => i)"
            , "let get_val [k] = let col = index [k] col_idx in index [col] x_vec"
            , "let main = generate [nnz] get_val"
            ]
        )
        (isInfixOf "UnsatConstraints")

    -- 'col' is bounded by col_idx's bound; indexing into x_vec is safe.
    it "scalar let chain propagates bound for gather" $ do
      expectDecsOk $ BS.unlines
        [ "let ncols   = 6"
        , "let nnz     = 3"
        , "let raw_idx = generate [nnz] (fn [i] => 0)"
        , "let col_idx = make_index ncols raw_idx"
        , "let x_vec   = generate [ncols] (fn [i] => i)"
        , "let main    = generate [nnz] (fn [k] =>"
        , "                let col = index [k] col_idx in"
        , "                index [col] x_vec)"
        ]

    it "scalar let chain: rejected when destination too small" $ do
      -- col_idx value bound = 6, but x_vec has only 5 elements.
      expectDecsError
        ( BS.unlines
            [ "let ncols   = 6"
            , "let nnz     = 3"
            , "let raw_idx = generate [nnz] (fn [i] => i + 3)"
            , "let col_idx = make_index ncols raw_idx"
            , "let x_vec   = generate [5] (fn [i] => i)"
            , "let main    = generate [nnz] (fn [k] =>"
            , "                let col = index [k] col_idx in"
            , "                index [col] x_vec)"
            ]
        )
        (isInfixOf "UnsatConstraints")

    -- The generator index 'k' ranges over the generate's shape, so reading
    -- col_idx at k is in bounds.
    it "generate index parameter bound enables nested let chains" $ do
      expectDecsOk $ BS.unlines
        [ "let ncols    = 4"
        , "let nnz      = 6"
        , "let raw_idx  = generate [nnz] (fn [i] => 0)"
        , "let col_idx  = make_index ncols raw_idx"
        , "let x_vec    = generate [ncols] (fn [j] => j)"
        , "let main     = generate [nnz] (fn [k] =>"
        , "                 let col = index [k] col_idx in"
        , "                 index [col] x_vec)"
        ]

    -- SpMV-style: a column index read from col_idx indexes the vector.
    it "SpMV-style nested generate: col index bounded by ncols" $ do
      expectDecsOk $ BS.unlines
        [ "let ncols    = 5"
        , "let nnz      = 8"
        , "let raw_idx  = generate [nnz] (fn [i] => 0)"
        , "let col_idx  = make_index ncols raw_idx"
        , "let x_vec    = generate [ncols] (fn [j] => j)"
        , "let main     = generate [nnz] (fn [k] =>"
        , "                 let col = index [k] col_idx in"
        , "                 index [col] x_vec)"
        ]

    it "SpMV-style: rejected when x_vec too small for col bound" $ do
      -- col values bounded by ncols=5 but x_vec has only 4 elements.
      expectDecsError
        ( BS.unlines
            [ "let ncols    = 5"
            , "let nnz      = 8"
            , "let raw_idx  = generate [nnz] (fn [i] => i % 5)"
            , "let col_idx  = make_index ncols raw_idx"
            , "let x_vec    = generate [4] (fn [j] => j)"
            , "let main     = generate [nnz] (fn [k] =>"
            , "                 let col = index [k] col_idx in"
            , "                 index [col] x_vec)"
            ]
        )
        (isInfixOf "UnsatConstraints")

  describe "call-site fact isolation" $ do

    -- A helper called with different constant arguments is checked separately
    -- at each call: facts from one call must not constrain another, or two
    -- moduli would contradict each other (3 = 5).
    it "accepts a local helper applied with two different constant arguments" $ do
      expectDecsOk $ BS.unlines
        [ "let main ="
        , "  let n = get_env_int \"N\" in"
        , "  let imod x m = x - ((x / m) * m) in"
        , "  let a = generate [n] (let f [i] = imod i 3 in f) in"
        , "  let b = generate [n] (let g [i] = imod i 5 in g) in"
        , "  index () (reduce (+) 0 a) + index () (reduce (+) 0 b)"
        ]

    -- kde_chain pattern: one helper called through wrappers with distinct
    -- phase constants, feeding separate generates.
    it "accepts a helper called via wrappers with distinct constant phases" $ do
      expectDecsOk $ BS.unlines
        [ "let main ="
        , "  let n = get_env_int \"N\" in"
        , "  let shift p [k] = k + p in"
        , "  let s0 idx = shift 2 idx in"
        , "  let s1 idx = shift 7 idx in"
        , "  let a = generate [n] s0 in"
        , "  let b = generate [n] s1 in"
        , "  index () (reduce (+) 0 a) + index () (reduce (+) 0 b)"
        ]

    -- Single-call-site helpers keep their call-site facts: the index helper's
    -- parameter bound still grounds the gather-style obligation, and an
    -- actually-unsafe single call site is still rejected.
    it "still rejects an unsafe single call site of a helper" $ do
      expectDecsError
        ( BS.unlines
            [ "let arr = generate [4] (fn [i] => i)"
            , "let pick j = index [j] arr"
            , "let main = pick 9"
            ]
        )
        (isInfixOf "UnsatConstraints")

  describe "division and modulo in index obligations" $ do

    -- Integer division and remainder are exact in the checker, truncating
    -- as C does.
    it "verifies index [i / 2] into a same-length array" $ do
      expectDecsOk $ BS.unlines
        [ "let arr = generate [8] (fn [i] => i)"
        , "let main = generate [8] (fn [i] => index [i / 2] arr)"
        ]

    it "verifies index [i % 8] into an 8-element array" $ do
      expectDecsOk $ BS.unlines
        [ "let arr = generate [8] (fn [i] => i)"
        , "let main = generate [100] (fn [i] => index [i % 8] arr)"
        ]

    it "rejects index [i % 8] into a 7-element array" $ do
      expectDecsError
        ( BS.unlines
            [ "let arr = generate [7] (fn [i] => i)"
            , "let main = generate [100] (fn [i] => index [i % 8] arr)"
            ]
        )
        (isInfixOf "UnsatConstraints")

    -- Division is exact in the checker, with C's truncation, so a bucket
    -- index computed by division is proved in range.
    it "verifies a bound-annotated bucket index computed with division" $ do
      expectDecsOk $ BS.unlines
        [ "let main ="
        , "  let n = get_env_int \"N\" in"
        , "  let bins = get_env_int \"BINS\" in"
        , "  if bins > 0 then"
        , "    let hist ="
        , "      scatter (+) (fill [bins] 0)"
        , "        (generate [n] (let f [i] = let b bound bins = (i * bins) / n in b in f))"
        , "        (generate [n] (let g [i] = 1 in g)) in"
        , "    index () (reduce (+) 0 hist)"
        , "  else 0"
        ]

  describe "arrays of unknown length" $ do
    let frontierLoop lim =
          [ "let n = 20"
          , "let next = generate [n] (fn [v] => (v * 11) % " <> lim <> ")"
          , "let front0 = filter_stable (generate [n] (fn [v] => v = 3)) (generate [n] (fn [v] => v))"
          , "let step st ="
          , "  unpack [k] fr = snd st in"
          , "  let seen = scatter (let w a b = a in w) (fst st) fr (generate [k] (fn [j] => 1)) in"
          , "  (seen, filter_stable (generate [k, 2] (fn [j, c] => index [index [j] fr] seen = c))"
          , "                       (generate [k, 2] (fn [j, c] => index [index [j] fr] next)))"
          , "let main = fst (iterate 5 (fill [n] 0, front0) step)"
          ]

    it "accepts reads below an unpacked length" $
      expectVerified
        [ "let main = unpack [k] xs = filter_stable (generate [9] (fn [i] => i % 2 = 0)) (generate [9] (fn [i] => i)) in"
        , "  generate [k] (fn [j] => index [j] xs)" ]

    it "knows a kept element satisfied the guard" $
      expectVerified
        [ "let small = fill [5] 1"
        , "let main = unpack [k] xs = filter_stable (generate [9] (fn [i] => i < 5)) (generate [9] (fn [i] => i)) in"
        , "  generate [k] (fn [j] => index [index [j] xs] small)" ]

    it "does not verify a read at the source's length" $
      expectUnverified
        [ "let main = unpack [k] xs = filter_stable (generate [9] (fn [i] => i % 2 = 0)) (generate [9] (fn [i] => i)) in"
        , "  generate [9] (fn [j] => index [j] xs)" ]

    it "carries a frontier's entries through a loop as indices" $
      expectVerified (frontierLoop "n")

    it "drops that invariant when a step does not keep it" $
      expectUnverified (frontierLoop "(n + 1)")

    it "checks a loop without the invariant when a step does not keep it" $
      -- The entries leave [0, 20), but every read of them is guarded.
      expectVerified
        [ "let n = 20"
        , "let next = generate [n] (fn [v] => v)"
        , "let front0 = filter_stable (generate [n] (fn [v] => v = 3)) (generate [n] (fn [v] => v))"
        , "let step st ="
        , "  unpack [k] fr = snd st in"
        , "  (fst st, filter_stable (generate [k] (fn [j] => check_index [index [j] fr] 0 next < 9))"
        , "                         (generate [k] (fn [j] => index [j] fr + 7)))"
        , "let main = snd (iterate 5 (fill [n] 0, front0) step)"
        ]

    it "rejects using a Dyn as an array without unpacking it" $
      expectDecsError
        "let main = index [0] (filter_stable (generate [9] (fn [i] => i < 5)) (generate [9] (fn [i] => i)))"
        (const True)
