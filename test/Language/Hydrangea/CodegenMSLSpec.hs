{-# LANGUAGE OverloadedStrings #-}

-- | The Metal harness is Objective-C that runs only on a machine with a
-- Metal device, so these tests check its structure: the order in which the
-- host defines, uploads, dispatches and reads back arrays.
module Language.Hydrangea.CodegenMSLSpec (spec) where

import Data.ByteString.Lazy.Char8 (ByteString)
import Data.ByteString.Lazy.Char8 qualified as BS
import Data.List (findIndex, isInfixOf, isPrefixOf)
import Language.Hydrangea.CodegenMSL
import Language.Hydrangea.Frontend
import Language.Hydrangea.Infer (defaultInferOptions)
import Test.Hspec

-- | The lines of the harness's @main@ function for a source program.
harnessMain :: ByteString -> IO [String]
harnessMain src = case readDecs src of
  Left err -> fail err
  Right decs -> do
    prog <- lowerToCFGWithTypesWithOptions defaultInferOptions decs
    case codegenMSL defaultMSLOptions (optimizeMetalCFGWithTiling False prog) of
      Left err -> fail err
      Right art ->
        pure (dropWhile (not . ("int main(" `isPrefixOf`)) (lines (mslHarnessSource art)))

-- | Index of the first line containing the needle.
lineOf :: String -> [String] -> Maybe Int
lineOf needle = findIndex (needle `isInfixOf`)

spec :: Spec
spec = describe "Metal harness" $ do
  -- The histogram's source array is computed on the host between the two
  -- dispatches (the first fills the bins), and the bins are the result.
  let histogram = BS.unlines
        [ "let data = generate [1024] (fn [i] => i)"
        , "let main = scatter (+) (fill [64] 0) (map (fn x => x % 64) data) (map (fn x => x * x) data)"
        ]

  it "uploads a host-computed input after the statement that defines it" $ do
    ls <- harnessMain histogram
    let defined = lineOf "= data();" ls
        uploaded = lineOf "// upload external input" ls
    defined `shouldSatisfy` (/= Nothing)
    uploaded `shouldSatisfy` (/= Nothing)
    uploaded `shouldSatisfy` (> defined)

  it "reads the result back from the GPU before printing it" $ do
    ls <- harnessMain histogram
    let readBack = lineOf "// read back GPU output" ls
        printed = lineOf "printf(\"[\")" ls
    readBack `shouldSatisfy` (/= Nothing)
    printed `shouldSatisfy` (> readBack)
