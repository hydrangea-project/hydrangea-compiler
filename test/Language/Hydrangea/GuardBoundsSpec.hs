{-# LANGUAGE OverloadedStrings #-}

module Language.Hydrangea.GuardBoundsSpec (spec) where

import Data.Map.Strict qualified as M

import Language.Hydrangea.CFG
import Language.Hydrangea.CFGCore (Atom (..), BinOp (..), CType (..), RHS (..))
import Language.Hydrangea.GuardBounds
import Test.Hspec

-- | A flat loop over an n x m rectangle whose body computes @bound@ from the
-- row index @j@ and scatters under the guard @k < bound@.
flatLoop :: [Stmt] -> RHS -> [Stmt] -> [Stmt]
flatLoop pre boundRhs els =
  pre ++
  [ SAssign "shp" (RTuple [AVar "n", AVar "m"])
  , SAssign "sz" (RShapeSize (AVar "shp"))
  , SLoop (LoopSpec ["i"] [IVar "sz"] Serial Nothing LoopPlain [])
      [ SAssign "nd" (RFlatToNd (AVar "i") (AVar "shp"))
      , SAssign "j" (RProj 0 (AVar "nd"))
      , SAssign "k" (RProj 1 (AVar "nd"))
      , SAssign "len" boundRhs
      , SAssign "g" (RBinOp CLt (AVar "k") (AVar "len"))
      , SIf (AVar "g") [SArrayWrite (AVar "out") (AVar "j") (AVar "k")] els
      ]
  ]

tyEnv :: M.Map CVar CType
tyEnv = M.fromList
  [ ("j", CTInt64), ("k", CTInt64), ("len", CTInt64), ("g", CTBool), ("i", CTInt64)
  , ("c", CTInt64), ("x", CTInt64), ("flat", CTInt64), ("nd", CTTuple)
  , ("lens", CTArray CTInt64), ("out", CTArray CTInt64), ("out2", CTArray CTInt64) ]

loopsOf :: [Stmt] -> M.Map CVar RaggedLoop
loopsOf = fst . raggedLoops tyEnv

spec :: Spec
spec = describe "GuardBounds" $ do

  it "bounds the columns of a row by a guard on the column index" $ do
    let (loops, tys) = raggedLoops tyEnv (flatLoop [] (RArrayLoad (AVar "lens") (AVar "j")) [])
    case M.lookup "i" loops of
      Just (RaggedLoop Nothing (Just nest)) -> do
        inRows nest `shouldBe` AVar "n"
        inCols nest `shouldBe` AVar "m"
        inLimit nest `shouldBe`
          Just (Limit [SAssign "len_gb_i" (RArrayLoad (AVar "lens") (AVar (inRowIter nest)))]
                      (AVar "len_gb_i") False)
      other -> expectationFailure ("unexpected: " ++ show other)
    M.lookup "len_gb_i" tys `shouldBe` Just CTInt64

  it "does not fire when the bound reads the array the loop writes" $
    loopsOf (flatLoop [] (RArrayLoad (AVar "out") (AVar "j")) []) `shouldBe` M.empty

  it "does not fire when the bound reads a copy of the array the loop writes" $
    loopsOf (flatLoop [SAssign "out2" (RAtom (AVar "out"))]
                      (RArrayLoad (AVar "out2") (AVar "j")) [])
      `shouldBe` M.empty

  it "does not fire when the bound depends on the column" $
    loopsOf (flatLoop [] (RArrayLoad (AVar "lens") (AVar "k")) []) `shouldBe` M.empty

  it "does not fire when the guard has an else branch" $
    loopsOf (flatLoop [] (RArrayLoad (AVar "lens") (AVar "j"))
                      [SArrayWrite (AVar "out") (AVar "j") (AInt 0)])
      `shouldBe` M.empty

  it "does not fire when the body allocates before the guard" $
    let body = [ SAssign "a" (RArrayAlloc (AVar "shp"))
               , SAssign "g" (RBinOp CLt (AVar "i") (AVar "cnt"))
               , SIf (AVar "g") [SArrayWrite (AVar "out") (AVar "i") (AInt 1)] [] ]
        stmts = [SLoop (LoopSpec ["i"] [IVar "n"] Serial Nothing LoopPlain []) body]
     in loopsOf stmts `shouldBe` M.empty

  it "clamps a 1-D loop by an invariant bound on its iterator" $
    let body = [ SAssign "g" (RBinOp CGe (AVar "cnt") (AVar "i"))
               , SIf (AVar "g") [SArrayWrite (AVar "out") (AVar "i") (AInt 1)] [] ]
        stmts = [SLoop (LoopSpec ["i"] [IVar "n"] Serial Nothing LoopPlain []) body]
     in M.lookup "i" (loopsOf stmts)
          `shouldBe` Just (RaggedLoop (Just (Limit [] (AVar "cnt") True)) Nothing)

  it "fires past a pure conditional before the guard (an index clamp)" $
    let clamp = SIf (AVar "c")
                  [SAssign "e" (RAtom (AVar "k"))]
                  [SAssign "e" (RAtom (AInt 0))]
        (pre, rest) = splitAt 3 (loopBody (flatLoop [] (RArrayLoad (AVar "lens") (AVar "j")) []))
        stmts = withBody (pre ++ [SAssign "c" (RBinOp CLt (AVar "k") (AInt 9)), clamp] ++ rest)
     in case M.lookup "i" (loopsOf stmts) of
          Just (RaggedLoop Nothing (Just nest)) -> inLimit nest `shouldSatisfy` (/= Nothing)
          other -> expectationFailure ("unexpected: " ++ show other)

  it "does not take a bound from a variable a conditional assigns" $
    let clamp = SIf (AVar "c")
                  [SAssign "len" (RArrayLoad (AVar "lens") (AVar "j"))]
                  [SAssign "len" (RAtom (AInt 0))]
        body = [ SAssign "nd" (RFlatToNd (AVar "i") (AVar "shp"))
               , SAssign "j" (RProj 0 (AVar "nd"))
               , SAssign "k" (RProj 1 (AVar "nd"))
               , SAssign "c" (RBinOp CLt (AVar "j") (AInt 9))
               , clamp
               , SAssign "g" (RBinOp CLt (AVar "k") (AVar "len"))
               , SIf (AVar "g") [SArrayWrite (AVar "out") (AVar "j") (AVar "k")] [] ]
     in loopsOf (withBody body) `shouldBe` M.empty

  it "bounds a row's column loop through a row-major index" $
    case M.lookup "k" (loopsOf (rowLoop rowMajorIdx guardedWrite)) of
      Just (RaggedLoop (Just lim) Nothing) -> do
        limAtom lim `shouldBe` AVar "len_gb_k"
        -- The row coordinate is recomputed at column 0.
        limPrelude lim `shouldSatisfy` any (== SAssign "flat_gb_k" (RBinOp CAdd (AVar "base") (AInt 0)))
      other -> expectationFailure ("unexpected: " ++ show other)

  it "bounds a row's column loop through a (row, column) tuple" $
    case M.lookup "k" (loopsOf (rowLoop tupleIdx guardedWrite)) of
      Just (RaggedLoop (Just lim) Nothing) -> limAtom lim `shouldBe` AVar "len_gb_k"
      other -> expectationFailure ("unexpected: " ++ show other)

  it "bounds an accumulation whose dropped contributions are the identity" $
    M.lookup "k" (loopsOf (rowLoop tupleIdx (guardedSum 0 CAdd)))
      `shouldSatisfy` (/= Nothing)

  it "does not bound an accumulation whose else contribution is not the identity" $ do
    M.lookup "k" (loopsOf (rowLoop tupleIdx (guardedSum 1 CAdd))) `shouldBe` Nothing
    M.lookup "k" (loopsOf (rowLoop tupleIdx (guardedSum 0 CMul))) `shouldBe` Nothing

  it "does not treat a row index from outside any enclosing loop as a row" $
    let stmts = [ SAssign "base" (RBinOp CMul (AVar "r") (AVar "m"))
                , SLoop (LoopSpec ["k"] [IVar "m"] Serial Nothing LoopPlain [])
                    (rowMajorIdx ++ guardedWrite) ]
     in M.lookup "k" (loopsOf (shapeDef : stmts)) `shouldBe` Nothing

  it "does not take a bound from a variable the body changes" $
    let body = tupleIdx ++
          [ SAssign "len" (RAtom (AVar "acc"))
          , SAssign "g" (RBinOp CLt (AVar "k") (AVar "len"))
          , SIf (AVar "g") [SAssign "acc" (RBinOp CAdd (AVar "acc") (AInt 1))] [] ]
     in M.lookup "k" (loopsOf (rowLoop [] body)) `shouldBe` Nothing
  where
    shapeDef = SAssign "shp" (RTuple [AVar "n", AVar "m"])
    -- for r < n: base = r * m; for k < m: <idx>; <body>
    rowLoop idx body =
      [ shapeDef
      , SLoop (LoopSpec ["r"] [IVar "n"] Serial Nothing LoopPlain [])
          [ SAssign "base" (RBinOp CMul (AVar "r") (AVar "m"))
          , SLoop (LoopSpec ["k"] [IVar "m"] Serial Nothing LoopPlain []) (idx ++ body) ] ]
    rowMajorIdx =
      [ SAssign "flat" (RBinOp CAdd (AVar "base") (AVar "k"))
      , SAssign "nd" (RFlatToNd (AVar "flat") (AVar "shp"))
      , SAssign "j" (RProj 0 (AVar "nd"))
      , SAssign "c" (RProj 1 (AVar "nd")) ]
    tupleIdx =
      [ SAssign "nd" (RTuple [AVar "r", AVar "k"])
      , SAssign "j" (RProj 0 (AVar "nd"))
      , SAssign "c" (RProj 1 (AVar "nd")) ]
    guardedWrite =
      [ SAssign "len" (RArrayLoad (AVar "lens") (AVar "j"))
      , SAssign "g" (RBinOp CLt (AVar "c") (AVar "len"))
      , SIf (AVar "g") [SArrayWrite (AVar "out") (AVar "j") (AVar "c")] [] ]
    guardedSum ident op =
      [ SAssign "len" (RArrayLoad (AVar "lens") (AVar "j"))
      , SAssign "g" (RBinOp CLt (AVar "c") (AVar "len"))
      , SIf (AVar "g") [SAssign "x" (RAtom (AInt 1))] [SAssign "x" (RAtom (AInt ident))]
      , SAssign "acc" (RBinOp op (AVar "acc") (AVar "x")) ]
    loopBody stmts = case last stmts of
      SLoop _ b -> b
      _ -> []
    withBody b =
      [ SAssign "shp" (RTuple [AVar "n", AVar "m"])
      , SAssign "sz" (RShapeSize (AVar "shp"))
      , SLoop (LoopSpec ["i"] [IVar "sz"] Serial Nothing LoopPlain []) b ]
