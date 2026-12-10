{-# LANGUAGE OverloadedStrings #-}

module Language.Hydrangea.ParallelizeSpec (spec) where

import Data.Map.Strict qualified as Map
import Language.Hydrangea.CFG
import Language.Hydrangea.CFGCore (Atom(..), BinOp(..), CType(..), RHS(..), Redop(..))
import Language.Hydrangea.Parallelize (parallelizeProc, parallelizeStmts)
import Language.Hydrangea.Tile (tileStmts)
import Test.Hspec

spec :: Spec
spec = describe "Parallelize" $ do
  it "preserves lowering-provided reduction metadata" $ do
    let inner = SLoop (LoopSpec ["k"] [IVar "n"] Serial (Just (ReductionSpec "acc" (IConst 1) RMul)) LoopReduction [])
                  [SAssign "acc" (RBinOp CMul (AVar "acc") (AInt 2))]
    case parallelizeStmts [inner] of
      [SLoop spec' _] -> do
        lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
        lsRed spec' `shouldBe` Just (ReductionSpec "acc" (IConst 1) RMul)
      _ -> expectationFailure "Expected a single parallelized loop"

  it "parallelizes simple single-level map loops without nested-loop heuristics" $ do
    let loop = SLoop (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain [])
                 [SArrayWrite (AVar "out") (AVar "i") (AInt 1)]
    case parallelizeStmts [loop] of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
      _ -> expectationFailure "Expected a single parallelized loop"

  it "parallelizes a loop inside a conditional" $ do
    let loop = SLoop (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain [])
                 [SArrayWrite (AVar "out") (AVar "i") (AInt 1)]
    case parallelizeStmts [SIf (AVar "c") [loop] []] of
      [SIf _ [SLoop spec' _] []] ->
        lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
      _ -> expectationFailure "Expected a conditional around one loop"

  it "parallelizes simple LoopMap kernels at top level" $ do
    let loop = SLoop (LoopSpec ["i"] [IConst 8] Serial Nothing LoopMap [])
                 [SArrayWrite (AVar "out") (AVar "i") (AInt 1)]
    case parallelizeStmts [loop] of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
      _ -> expectationFailure "Expected a single parallelized map loop"

  it "uses procArrayFacts to parallelize conservative LoopMap bodies" $ do
    -- Two opaque reads from the same source array never race, so both the
    -- fallback path and the fact-guided path parallelize this loop.  The
    -- fact-guided path also handles loops where the fallback would block on a
    -- write hazard.
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 8] Serial Nothing LoopMap [])
            [ SAssign "left" (RArrayLoad (AVar "src") (AVar "leftIx"))
            , SAssign "right" (RArrayLoad (AVar "src") (AVar "rightIx"))
            , SArrayWrite (AVar "out") (AVar "dstIx") (AInt 1)
            ]
        proc =
          (mkProc "p" ["src"] [loop])
            { procArrayFacts =
                Map.fromList
                  [ ("src", ArrayFact False False True False)
                  , ("out", ArrayFact True True False False)
                  ]
            }
    case parallelizeStmts [loop] of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
      _ -> expectationFailure "Expected a single parallelized loop"
    case procBody (parallelizeProc proc) of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
      _ -> expectationFailure "Expected a single fact-parallelized loop"

  it "keeps fresh LoopMap writes on the generic parallel path even with concrete types" $ do
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 8] Serial Nothing LoopMap [])
            [ SAssign "x" (RArrayLoad (AVar "src") (AVar "i"))
            , SArrayWrite (AVar "out") (AVar "i") (AVar "x")
            ]
        proc =
          (mkProc "p" [] [loop])
            { procArrayFacts =
                Map.fromList
                  [ ("src", ArrayFact False False True False)
                  , ("out", ArrayFact True True False False)
                  ]
            , procTypeEnv =
                Map.fromList
                  [ ("src", CTArray CTInt64)
                  , ("out", CTArray CTInt64)
                  , ("x", CTInt64)
                  ]
            }
    case procBody (parallelizeProc proc) of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
      _ -> expectationFailure "Expected a single generic fact-parallelized loop"

  it "does not use procArrayFacts to justify read-write updates of the same array" $ do
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 8] Serial Nothing LoopMap [])
            [ SAssign "x" (RArrayLoad (AVar "out") (AVar "readIx"))
            , SArrayWrite (AVar "out") (AVar "writeIx") (AVar "x")
            ]
        proc =
          (mkProc "p" [] [loop])
            { procArrayFacts =
                Map.fromList
                  [("out", ArrayFact True True False False)]
            }
    case procBody (parallelizeProc proc) of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Serial
      _ -> expectationFailure "Expected a single conservative read-write loop"

  it "keeps fallback parallelization off colliding scatter-style updates" $ do
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain [])
            [ SAssign "idx" (RArrayLoad (AVar "routes") (AVar "i"))
            , SAssign "val" (RArrayLoad (AVar "vals") (AVar "i"))
            , SAssign "old" (RArrayLoad (AVar "out") (AVar "idx"))
            , SAssign "new" (RBinOp CAdd (AVar "val") (AVar "old"))
            , SArrayWrite (AVar "out") (AVar "idx") (AVar "new")
            ]
    case parallelizeStmts [loop] of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Serial
      _ -> expectationFailure "Expected scatter-style read/write loop to remain serial"

  it "parallelizes injective scatter kernels when route analysis proves unique writes" $ do
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain [])
            [ SAssign "nd" (RFlatToNd (AVar "i") (AVar "shp"))
            , SAssign "idx" (RProj 0 (AVar "nd"))
            , SAssign "val" (RArrayLoad (AVar "vals") (AVar "i"))
            , SAssign "old" (RArrayLoad (AVar "out") (AVar "idx"))
            , SAssign "new" (RBinOp CAdd (AVar "val") (AVar "old"))
            , SArrayWrite (AVar "out") (AVar "idx") (AVar "new")
            ]
        proc =
          (mkProc "p" [] [loop])
            { procArrayFacts =
                Map.fromList
                  [ ("out", ArrayFact True True False False)
                  , ("vals", ArrayFact False False True False)
                  ]
            }
    case procBody (parallelizeProc proc) of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelScatterDirect Nothing Nothing)
      _ -> expectationFailure "Expected injective scatter loop to parallelize"

  it "uses privatized scatter for non-injective integer scatter kernels with fresh destinations" $ do
    -- With the relaxed predicate, fresh+write-once destinations
    -- privatize by default.  This case has no static dest allocation
    -- in the procedure body, so the symbolic-size branch fires.
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain [])
            [ SAssign "idx" (RArrayLoad (AVar "routes") (AVar "i"))
            , SAssign "val" (RArrayLoad (AVar "vals") (AVar "i"))
            , SAssign "old" (RArrayLoad (AVar "out") (AVar "idx"))
            , SAssign "new" (RBinOp CAdd (AVar "val") (AVar "old"))
            , SArrayWrite (AVar "out") (AVar "idx") (AVar "new")
            ]
        proc =
          (mkProc "p" [] [loop])
            { procArrayFacts =
                Map.fromList
                  [ ("out", ArrayFact True True False False)
                  , ("routes", ArrayFact False False True False)
                  , ("vals", ArrayFact False False True False)
                  ]
            , procTypeEnv =
                Map.fromList
                  [ ("out", CTArray CTInt64)
                  , ("idx", CTInt64)
                  , ("val", CTInt64)
                  , ("old", CTInt64)
                  , ("new", CTInt64)
                  ]
            }
    case procBody (parallelizeProc proc) of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelScatterPrivatizedIntAdd Nothing Nothing)
      _ -> expectationFailure "Expected non-injective integer scatter-add loop to use privatized strategy"

  it "does not treat a conditional read of the destination as an independent overwrite" $ do
    -- r := val in one branch, r := old in the other: a read-modify-write,
    -- which must use the CAS loop rather than an atomic store.
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain [])
            [ SAssign "idx" (RArrayLoad (AVar "routes") (AVar "i"))
            , SAssign "val" (RArrayLoad (AVar "vals") (AVar "i"))
            , SAssign "old" (RArrayLoad (AVar "out") (AVar "idx"))
            , SAssign "unset" (RBinOp CEq (AVar "old") (AInt (-1)))
            , SIf (AVar "unset") [SAssign "r" (RAtom (AVar "val"))] [SAssign "r" (RAtom (AVar "old"))]
            , SIf (AVar "unset") [SAssign "q" (RAtom (AVar "old"))] [SAssign "q" (RAtom (AVar "val"))]
            , SArrayWrite (AVar "out") (AVar "idx") (AVar "q")
            ]
        proc =
          (mkProc "p" [] [loop])
            { procArrayFacts =
                Map.fromList
                  [ ("out", ArrayFact True True False False)
                  , ("routes", ArrayFact False False True False)
                  , ("vals", ArrayFact False False True False)
                  ]
            , procTypeEnv =
                Map.fromList
                  [ ("out", CTArray CTInt64), ("idx", CTInt64), ("val", CTInt64)
                  , ("old", CTInt64), ("unset", CTBool), ("r", CTInt64), ("q", CTInt64) ]
            }
    case procBody (parallelizeProc proc) of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelScatterRMWInt Nothing Nothing)
      _ -> expectationFailure "Expected the conditional read-modify-write to use the CAS-loop strategy"

  it "parallelizes a colliding scatter with any pure combine via a CAS loop" $ do
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain [])
            [ SAssign "idx" (RArrayLoad (AVar "routes") (AVar "i"))
            , SAssign "val" (RArrayLoad (AVar "vals") (AVar "i"))
            , SAssign "old" (RArrayLoad (AVar "out") (AVar "idx"))
            , SAssign "new" (RBinOp CMul (AVar "val") (AVar "old"))
            , SArrayWrite (AVar "out") (AVar "idx") (AVar "new")
            ]
        proc =
          (mkProc "p" [] [loop])
            { procArrayFacts =
                Map.fromList
                  [ ("out", ArrayFact True True False False)
                  , ("routes", ArrayFact False False True False)
                  , ("vals", ArrayFact False False True False)
                  ]
            , procTypeEnv =
                Map.fromList
                  [ ("out", CTArray CTInt64)
                  , ("idx", CTInt64)
                  , ("val", CTInt64)
                  , ("old", CTInt64)
                  , ("new", CTInt64)
                  ]
            }
    case procBody (parallelizeProc proc) of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelScatterRMWInt Nothing Nothing)
      _ -> expectationFailure "Expected colliding multiply scatter to use the CAS-loop strategy"

  it "uses privatized scatter for guarded colliding integer add kernels" $ do
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain [])
            [ SAssign "guard" (RArrayLoad (AVar "guards") (AVar "i"))
            , SIf (AVar "guard")
                [ SAssign "idx" (RArrayLoad (AVar "routes") (AVar "i"))
                , SAssign "val" (RArrayLoad (AVar "vals") (AVar "i"))
                , SAssign "old" (RArrayLoad (AVar "out") (AVar "idx"))
                , SAssign "new" (RBinOp CAdd (AVar "val") (AVar "old"))
                , SArrayWrite (AVar "out") (AVar "idx") (AVar "new")
                ]
                []
            ]
        proc =
          (mkProc "p" [] [loop])
            { procArrayFacts =
                Map.fromList
                  [ ("out", ArrayFact True True False False)
                  , ("routes", ArrayFact False False True False)
                  , ("vals", ArrayFact False False True False)
                  , ("guards", ArrayFact False False True False)
                  ]
            , procTypeEnv =
                Map.fromList
                  [ ("out", CTArray CTInt64)
                  , ("idx", CTInt64)
                  , ("val", CTInt64)
                  , ("old", CTInt64)
                  , ("new", CTInt64)
                  ]
            }
    case procBody (parallelizeProc proc) of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelScatterPrivatizedIntAdd Nothing Nothing)
      _ -> expectationFailure "Expected guarded integer scatter-add loop to use privatized strategy"

  it "uses privatized scatter for colliding floating-point add kernels" $ do
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain [])
            [ SAssign "idx" (RArrayLoad (AVar "routes") (AVar "i"))
            , SAssign "val" (RArrayLoad (AVar "vals") (AVar "i"))
            , SAssign "old" (RArrayLoad (AVar "out") (AVar "idx"))
            , SAssign "new" (RBinOp CAddF (AVar "val") (AVar "old"))
            , SArrayWrite (AVar "out") (AVar "idx") (AVar "new")
            ]
        proc =
          (mkProc "p" [] [loop])
            { procArrayFacts =
                Map.fromList
                  [ ("out", ArrayFact True True False False)
                  , ("routes", ArrayFact False False True False)
                  , ("vals", ArrayFact False False True False)
                  ]
            , procTypeEnv =
                Map.fromList
                  [ ("out", CTArray CTDouble)
                  , ("idx", CTInt64)
                  , ("val", CTDouble)
                  , ("old", CTDouble)
                  , ("new", CTDouble)
                  ]
            }
    case procBody (parallelizeProc proc) of
      [SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelScatterPrivatizedFloatAdd Nothing Nothing)
      _ -> expectationFailure "Expected floating-point scatter-add loop to use privatized strategy"

  it "uses privatized scatter for dense colliding integer add kernels with enough work" $ do
    let loop =
          SLoop
            (LoopSpec ["i"] [IConst 64] Serial Nothing LoopPlain [])
            [ SAssign "idx" (RArrayLoad (AVar "routes") (AVar "i"))
            , SAssign "val" (RArrayLoad (AVar "vals") (AVar "i"))
            , SAssign "old" (RArrayLoad (AVar "out") (AVar "idx"))
            , SAssign "new" (RBinOp CAdd (AVar "val") (AVar "old"))
            , SArrayWrite (AVar "out") (AVar "idx") (AVar "new")
            ]
        proc =
          (mkProc "p" [] [SAssign "shp" (RTuple [AInt 8]), SAssign "out" (RArrayAlloc (AVar "shp")), loop])
            { procArrayFacts =
                Map.fromList
                  [ ("out", ArrayFact True True False False)
                  , ("routes", ArrayFact False False True False)
                  , ("vals", ArrayFact False False True False)
                  ]
            , procTypeEnv =
                Map.fromList
                  [ ("out", CTArray CTInt64)
                  , ("idx", CTInt64)
                  , ("val", CTInt64)
                  , ("old", CTInt64)
                  , ("new", CTInt64)
                  ]
            }
    case procBody (parallelizeProc proc) of
      [_, _, SLoop spec' _] -> lsExec spec' `shouldBe` Parallel (ParallelSpec ParallelScatterPrivatizedIntAdd Nothing Nothing)
      _ -> expectationFailure "Expected dense colliding scatter loop to use privatized strategy"

  it "keeps inner reduction loops serial under a map-reduction outer loop" $ do
    let inner = SLoop (LoopSpec ["k"] [IVar "n"] Serial (Just (ReductionSpec "acc" (IConst 0) RAdd)) LoopReduction [])
                  [SAssign "acc" (RBinOp CAdd (AVar "acc") (AInt 1))]
        outer = SLoop (LoopSpec ["j"] [IConst 8] Serial Nothing LoopMapReduction [])
                  [SAssign "acc" (RAtom (AInt 0)), inner]
    case parallelizeStmts [outer] of
      [SLoop outerSpec [_, SLoop innerSpec _]] -> do
        lsExec outerSpec `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
        lsExec innerSpec `shouldBe` Serial
      _ -> expectationFailure "Expected nested map-reduction structure"

  it "keeps fresh LoopMapReduction writes on the generic path instead of atomic-write fallback" $ do
    let inner =
          SLoop
            (LoopSpec ["k"] [IVar "n"] Serial (Just (ReductionSpec "acc" (IConst 0) RAdd)) LoopReduction [])
            [SAssign "acc" (RBinOp CAdd (AVar "acc") (AInt 1))]
        outer =
          SLoop
            (LoopSpec ["j"] [IConst 8] Serial Nothing LoopMapReduction [])
            [ SAssign "acc" (RAtom (AInt 0))
            , inner
            , SArrayWrite (AVar "out") (AVar "j") (AVar "acc")
            ]
        proc =
          (mkProc "p" [] [outer])
            { procArrayFacts = Map.fromList [("out", ArrayFact True True False False)]
            , procTypeEnv =
                Map.fromList
                  [ ("out", CTArray CTInt64)
                  , ("acc", CTInt64)
                  ]
            }
    case procBody (parallelizeProc proc) of
      [SLoop outerSpec [_, SLoop innerSpec _, _]] -> do
        lsExec outerSpec `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
        lsExec innerSpec `shouldBe` Serial
      _ -> expectationFailure "Expected fact-guided generic outer map-reduction loop"

  it "does not parallelize scalar reduction wrapper loops" $ do
    let inner = SLoop (LoopSpec ["k"] [IVar "n"] Serial (Just (ReductionSpec "acc" (IConst 0) RAdd)) LoopReduction [])
                  [SAssign "acc" (RBinOp CAdd (AVar "acc") (AInt 1))]
        wrapper = SLoop (LoopSpec ["j"] [IVar "one"] Serial Nothing LoopReductionWrapper [])
                    [SAssign "acc" (RAtom (AInt 0)), inner]
    case parallelizeStmts [wrapper] of
      [SLoop wrapperSpec [_, SLoop innerSpec _]] -> do
        lsExec wrapperSpec `shouldBe` Serial
        lsExec innerSpec `shouldBe` Serial
      _ -> expectationFailure "Expected scalar reduction wrapper structure"

  it "parallelizes tiled top-level reduction wrappers when they carry reduction metadata" $ do
    let reductionLoop =
          SLoop
            (LoopSpec ["k"] [IConst 4096] Serial (Just (ReductionSpec "acc" (IConst 0) RAdd)) LoopReduction [])
            [ SAssign "x" (RArrayLoad (AVar "arr") (AVar "k"))
            , SAssign "acc" (RBinOp CAdd (AVar "acc") (AVar "x"))
            ]
    case parallelizeStmts (tileStmts [reductionLoop]) of
      [SLoop wrapperSpec body] -> do
        lsRole wrapperSpec `shouldBe` LoopReductionWrapper
        lsExec wrapperSpec `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
        lsRed wrapperSpec `shouldBe` Just (ReductionSpec "acc" (IConst 0) RAdd)
        case last body of
          SLoop innerSpec _ -> do
            lsExec innerSpec `shouldBe` Serial
            lsRed innerSpec `shouldBe` Just (ReductionSpec "acc" (IConst 0) RAdd)
          other -> expectationFailure ("Expected inner local reduction loop, got: " <> show other)
      other -> expectationFailure ("Expected tiled reduction wrapper structure, got: " <> show other)

  it "keeps nested reduction loops serial under an outer plain parallel loop" $ do
    let inner = SLoop (LoopSpec ["k"] [IVar "n"] Serial (Just (ReductionSpec "acc" (IConst 0) RAdd)) LoopReduction [])
                  [SAssign "acc" (RBinOp CAdd (AVar "acc") (AInt 1))]
        outer = SLoop (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain [])
                  [SAssign "acc" (RAtom (AInt 0)), inner]
    case parallelizeStmts [outer] of
      [SLoop outerSpec [_, SLoop innerSpec _]] -> do
        lsExec outerSpec `shouldBe` Parallel (ParallelSpec ParallelGeneric Nothing Nothing)
        lsExec innerSpec `shouldBe` Serial
      _ -> expectationFailure "Expected outer loop with nested reduction"

  describe "loop bodies with several updates" $ do
    let upd k g =
          [ SAssign ("idx" <> k) (RArrayLoad (AVar ("routes" <> k)) (AVar "i"))
          , SAssign ("g" <> k) (RArrayLoad (AVar g) (AVar "i"))
          , SIf (AVar ("g" <> k))
              [ SAssign ("old" <> k) (RArrayLoad (AVar "out") (AVar ("idx" <> k)))
              , SAssign ("new" <> k) (RBinOp CAdd (AVar ("old" <> k)) (AInt 1))
              , SArrayWrite (AVar "out") (AVar ("idx" <> k)) (AVar ("new" <> k))
              ]
              []
          ]
        mkLoop body = SLoop (LoopSpec ["i"] [IConst 8] Serial Nothing LoopPlain []) body
        mkProcWith body =
          (mkProc "p" [] [mkLoop body])
            { procArrayFacts =
                Map.fromList
                  [ ("out", ArrayFact True True False False)
                  , ("routesa", ArrayFact False False True False)
                  , ("routesb", ArrayFact False False True False)
                  , ("ga", ArrayFact False False True False)
                  , ("gb", ArrayFact False False True False)
                  ]
            , procTypeEnv = Map.fromList [("out", CTArray CTInt64)]
            }
        execOf proc = case procBody (parallelizeProc proc) of
          [SLoop spec' _] -> Just (lsExec spec')
          _               -> Nothing
    it "splits a body into its guarded updates" $
      fmap length (splitAddUpdates (upd "a" "ga" ++ upd "b" "gb")) `shouldBe` Just 2
    it "privatizes every update of a two-update body" $
      execOf (mkProcWith (upd "a" "ga" ++ upd "b" "gb"))
        `shouldBe` Just (Parallel (ParallelSpec ParallelScatterPrivatizedIntAdd Nothing Nothing))
    it "rejects a body whose prefix hides an overwrite of the destination" $ do
      let hidden = [SIf (AVar "ga") [SArrayWrite (AVar "out") (AInt 0) (AInt 7)] []]
          body = hidden ++ upd "b" "gb"
      splitAddUpdates body `shouldBe` Nothing
      execOf (mkProcWith body) `shouldBe` Just Serial
