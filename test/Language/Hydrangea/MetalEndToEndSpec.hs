{-# LANGUAGE OverloadedStrings #-}

-- | Differential end-to-end tests for the Metal backend: each program is run
-- by the interpreter and on the GPU, and the printed result of @main@ must
-- agree (integers exactly, floats to single-precision tolerance, since Metal
-- computes in fp32).
--
-- Programs the backend may not offload yet are listed with 'RefuseOrMatch':
-- the backend may refuse them, but if it produces output that output must be
-- right. A silent wrong answer fails every test here.
--
-- Skipped when the Metal toolchain (@xcrun@) is not installed.
module Language.Hydrangea.MetalEndToEndSpec (spec) where

import Control.Monad (forM_, unless)
import Data.ByteString.Lazy.Char8 (ByteString)
import Data.ByteString.Lazy.Char8 qualified as BS
import Data.Map qualified as Map
import Language.Hydrangea.CLI (selectProgramDecs)
import Language.Hydrangea.CodegenMSL (codegenMSL, defaultMSLOptions)
import Language.Hydrangea.Frontend
  ( evalDecsFrontend,
    lowerToCFGWithTypesWithOptions,
    optimizeMetalCFGWithTiling,
    readDecs,
  )
import Language.Hydrangea.Infer (defaultInferOptions)
import Language.Hydrangea.Interpreter (Value (..))
import Language.Hydrangea.MetalBackend
  ( MetalBuild (..),
    buildMetalExecutable,
    metalToolchainAvailable,
  )
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Hspec
import Text.Read (readMaybe)

-- | What a test demands of the Metal backend.
data Expect
  = -- | Must compile, run on the GPU, and match the interpreter.
    MustMatch
  | -- | May be refused at codegen time; if not, must match the interpreter.
    RefuseOrMatch

-- | A numeric result element: integers compare exactly, floats approximately.
data Num' = NInt Integer | NFloat Double
  deriving (Show)

-- | Flatten the interpreter's value of @main@ to its printed elements.
flattenValue :: Value -> Maybe [Num']
flattenValue v = case v of
  VInt n -> Just [NInt n]
  VFloat f -> Just [NFloat f]
  VBool b -> Just [NInt (if b then 1 else 0)]
  VArray _ vs -> concat <$> traverse flattenValue vs
  _ -> Nothing

-- | Numbers in the last non-empty line the Metal harness printed.
parseMetalOutput :: String -> [Double]
parseMetalOutput out =
  case reverse (filter (not . all (== ' ')) (lines out)) of
    [] -> []
    (l : _) ->
      [ d
      | w <- words (map (\c -> if c `elem` ("[],()" :: String) then ' ' else c) l),
        Just d <- [readMaybe (fixup w)]
      ]
  where
    -- 'read' rejects a number with a trailing point, such as "3.".
    fixup w
      | last w == '.' = w ++ "0"
      | otherwise = w

agrees :: Num' -> Double -> Bool
agrees (NInt n) d = fromInteger n == d
agrees (NFloat x) d = abs (x - d) <= 1.0e-4 * max 1 (abs x)

-- | Outcome of running a program on the GPU.
data MetalRun = Refused String | Ran String

runOnMetal :: Bool -> ByteString -> IO MetalRun
runOnMetal tiling src = do
  decs <- either fail pure (readDecs src >>= selectProgramDecs [])
  prog <- lowerToCFGWithTypesWithOptions defaultInferOptions decs
  case codegenMSL defaultMSLOptions (optimizeMetalCFGWithTiling tiling prog) of
    Left err -> pure (Refused err)
    Right art ->
      withSystemTempDirectory "hyd_metal_test" $ \dir -> do
        built <- buildMetalExecutable art dir
        case built of
          Left err -> fail ("Metal build failed:\n" ++ err)
          Right b -> do
            (ec, out, err) <- readProcessWithExitCode (mbExecutable b) [mbMetallib b] ""
            case ec of
              ExitSuccess -> pure (Ran out)
              ExitFailure c -> fail ("Metal program exited with " ++ show c ++ ":\n" ++ err)

interpretMain :: ByteString -> IO [Num']
interpretMain src = do
  decs <- either fail pure (readDecs src)
  env <- either (fail . show) pure =<< evalDecsFrontend decs
  case Map.lookup "main" env >>= flattenValue of
    Just xs -> pure xs
    Nothing -> fail "interpreter: `main` is missing or not a numeric value"

checkProgram :: Bool -> Expect -> ByteString -> Expectation
checkProgram tiling expect src = do
  expected <- interpretMain src
  run <- runOnMetal tiling src
  case (run, expect) of
    (Refused err, MustMatch) -> expectationFailure ("Metal backend refused the program:\n" ++ err)
    (Refused _, RefuseOrMatch) -> pure ()
    (Ran out, _) -> do
      let got = parseMetalOutput out
          shown = "expected " ++ show expected ++ "\n  but Metal printed: " ++ out
      unless (length got == length expected && and (zipWith agrees expected got)) $
        expectationFailure shown

cases :: [(String, Expect, ByteString)]
cases =
  [ ( "a 1-D integer map",
      MustMatch,
      BS.unlines
        [ "let xs = generate [100] (fn [i] => i * 3)",
          "let main = map (fn x => x + 1) xs"
        ]
    ),
    ( "a float map (single-precision tolerance)",
      MustMatch,
      BS.unlines
        [ "let xs = generate [64] (fn [i] => float_of i *. 0.25)",
          "let main = map (fn x => x *. x +. 1.5) xs"
        ]
    ),
    ( "a 2-D generate",
      MustMatch,
      "let main = generate [8, 16] (fn [i, j] => i * 100 + j)\n"
    ),
    -- The thread index is unsigned; arithmetic on the iterator must still be
    -- signed 64-bit, so these go negative rather than wrapping to 2^32 - k.
    ( "a map whose index arithmetic goes negative",
      MustMatch,
      "let main = generate [6] (fn [i] => i - 3)\n"
    ),
    ( "a 2-D map whose index arithmetic goes negative",
      MustMatch,
      "let main = generate [2, 3] (fn [i, j] => j - i - 1)\n"
    ),
    ( "a scatter-add of index-derived negative values",
      MustMatch,
      BS.unlines
        [ "let main =",
          "  let src = generate [64] (fn [i] => i) in",
          "  scatter (+) (fill [4] 0) (map (fn x => x % 4) src) (map (fn x => x - 30) src)"
        ]
    ),
    ( "a per-row reduction (map-reduction)",
      MustMatch,
      BS.unlines
        [ "let add x y = x + y",
          "let m = generate [64, 64] (fn [i, j] => i + j)",
          "let main = reduce add 0 m"
        ]
    ),
    ( "a gather",
      MustMatch,
      BS.unlines
        [ "let vals = generate [16] (fn [i] => i * 10)",
          "let idx = generate [16] (fn [i] => (i * 7) % 16)",
          "let main = gather idx vals"
        ]
    ),
    ( "an integer scatter-add with positive contributions",
      MustMatch,
      BS.unlines
        [ "let main =",
          "  let src = generate [8] (fn [i] => i) in",
          "  scatter (+) (fill [4] 0) (map (fn x => x / 2) src) (map (fn x => x * 3 + 1) src)"
        ]
    ),
    ( "an integer scatter-add with negative contributions",
      MustMatch,
      BS.unlines
        [ "let main =",
          "  let src = generate [8] (fn [i] => i) in",
          "  scatter (+) (fill [4] 0) (map (fn x => x / 2) src) (map (fn x => 0 - (x * 3 + 1)) src)"
        ]
    ),
    ( "an integer scatter-add whose totals exceed 2^32",
      MustMatch,
      BS.unlines
        [ "let main =",
          "  let src = generate [8] (fn [i] => i) in",
          "  scatter (+) (fill [4] 0) (map (fn x => x / 2) src) (map (fn x => 3000000000) src)"
        ]
    ),
    ( "an integer scatter-add into negative defaults",
      MustMatch,
      BS.unlines
        [ "let main =",
          "  let src = generate [64] (fn [i] => i) in",
          "  scatter (+) (fill [4] (0 - 5000000000)) (map (fn x => x % 4) src) (map (fn x => x - 30) src)"
        ]
    ),
    ( "a float scatter-add",
      MustMatch,
      BS.unlines
        [ "let main =",
          "  let src = generate [256] (fn [i] => i) in",
          "  scatter (+.) (fill [8] 0.0) (map (fn x => x % 8) src) (map (fn x => float_of x *. 0.5) src)"
        ]
    ),
    -- Whole-array reductions. The parallelizer marks these loops Parallel (for
    -- an OpenMP reduction clause), but they are not map kernels: run as one,
    -- every thread's contribution would be lost.
    ( "an integer dot product",
      RefuseOrMatch,
      BS.unlines
        [ "let add x y = x + y",
          "let mul x y = x * y",
          "let a = read_array [3] \"examples/dotA.csv\"",
          "let b = read_array [3] \"examples/dotB.csv\"",
          "let main = reduce add 0 (zipwith mul a b)"
        ]
    ),
    ( "a float dot product of reshaped slices",
      RefuseOrMatch,
      BS.unlines
        [ "let add x y = x +. y",
          "let mul x y = x *. y",
          "let row = reshape [3] (generate [1, 3] (fn [i, j] => float_of (j + 1)))",
          "let col = reshape [3] (generate [3, 1] (fn [i, j] => float_of (i + 4)))",
          "let main = reduce add 0.0 (zipwith mul row col)"
        ]
    ),
    ( "a large integer sum",
      RefuseOrMatch,
      BS.unlines
        [ "let add x y = x + y",
          "let main = reduce add 0 (generate [100000] (fn [i] => i % 7))"
        ]
    )
  ]

spec :: Spec
spec = describe "Metal backend (differential, runs on the GPU)" $
  forM_ [(False, "untiled"), (True, "tiled")] $ \(tiling, label) ->
    describe label $
      forM_ cases $ \(name, expect, src) ->
        it ("agrees with the interpreter on " ++ name) $ do
          available <- metalToolchainAvailable
          if available
            then checkProgram tiling expect src
            else pendingWith "Metal toolchain (xcrun) not installed"
