{-# LANGUAGE OverloadedStrings #-}
module Language.Hydrangea.DiagnosticsSpec (spec) where

import Data.ByteString.Lazy.Char8 (ByteString)
import Language.Hydrangea.ErrorFormat
import Language.Hydrangea.Frontend (readDecs)
import Language.Hydrangea.Infer (runInferDecs)
import Test.Hspec

parseFailure :: ByteString -> IO Diagnostic
parseFailure src =
  case readDecs src of
    Left err -> pure (parseErrorDiagnostic err)
    Right _ -> fail "expected a parse error"

diagnose :: ByteString -> IO [Diagnostic]
diagnose src = do
  decs <- either fail pure (readDecs src)
  result <- runInferDecs decs
  pure $ case result of
    Left err -> [typeErrorDiagnostic err]
    Right (_, warnings) -> map warningDiagnostic warnings

spec :: Spec
spec = do
  describe "parse errors" $ do
    it "points at the start of the unexpected token" $ do
      d <- parseFailure "let main =\n  let x = in x\n"
      d `shouldBe` Diagnostic SevError (Just ((2, 11), (2, 12))) "Parse error"

    it "locates an unclosed comment" $ do
      d <- parseFailure "let a = 1\n(* open"
      diagMessage d `shouldBe` "unclosed comment"
      diagSpan d `shouldSatisfy` (/= Nothing)

    it "locates a stray comment terminator" $ do
      d <- parseFailure "let a = 1 *)\n"
      d `shouldBe` Diagnostic SevError (Just ((1, 11), (1, 12))) "unexpected closing comment"

  describe "type errors" $ do
    it "carries the source range" $ do
      ds <- diagnose "let a = 1\nlet main = a + true\n"
      ds `shouldBe` [Diagnostic SevError (Just ((2, 16), (2, 20))) "Type mismatch"]

    it "explains a bounds violation that has no inputs to report" $ do
      ds <- diagnose
        "let xs = generate [10] (let f [i] = i in f)\nlet main = index [20] xs\n"
      map diagMessage ds `shouldSatisfy` all (not . null)
      concatMap diagMessage ds `shouldContain` "out of bounds for every input"

  describe "rendering" $ do
    it "uses file:line:column: severity: message without colour codes" $
      renderDiagnostic (Just "a.hyd") Nothing
        (Diagnostic SevError (Just ((2, 3), (2, 4))) "Parse error")
        `shouldBe` "a.hyd:2:3: error: Parse error"

    it "reads the position out of a warning" $
      warningDiagnostic "4:7: could not verify index"
        `shouldBe` Diagnostic SevWarning (Just ((4, 7), (4, 8))) "could not verify index"

    it "escapes JSON down to ASCII" $
      diagnosticsJson [Diagnostic SevWarning Nothing "a \"b\"\n\x2014"]
        `shouldBe` "[{\"severity\":\"warning\",\"message\":\"a \\\"b\\\"\\n\\u2014\"}]"
