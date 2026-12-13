{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module: Language.Hydrangea.ErrorFormat
--
-- Diagnostics for parse errors, type errors and warnings, rendered either for
-- people (@file:line:col: severity: message@) or as JSON for editors.
module Language.Hydrangea.ErrorFormat
  ( Diagnostic (..)
  , Severity (..)
  , typeErrorDiagnostic
  , parseErrorDiagnostic
  , warningDiagnostic
  , renderDiagnostic
  , diagnosticsJson
  , colorizeDiagnostic
  , formatTypeError
  , formatEvalError
  ) where

import Data.ByteString.Lazy.Char8 (ByteString)
import qualified Data.ByteString.Lazy.Char8 as BS
import Data.Char (isDigit, ord)
import Data.List (intercalate, isPrefixOf, isSuffixOf, stripPrefix)
import Language.Hydrangea.Infer (TypeError(..))
import Language.Hydrangea.Interpreter (EvalError(..))
import Language.Hydrangea.Lexer (AlexPosn(..), Range(..))
import Language.Hydrangea.Predicate (Var)
import Language.Hydrangea.Pretty ()
import Text.PrettyPrint.HughesPJClass (render, pPrint)
import Text.Printf (printf)
import System.Console.ANSI

data Severity = SevError | SevWarning
  deriving (Eq, Show)

-- | A compiler message.  'diagSpan' is
-- @((line, column), (endLine, endColumn))@, one-based with an exclusive end,
-- and is 'Nothing' when the source location is unknown.
data Diagnostic = Diagnostic
  { diagSeverity :: Severity
  , diagSpan     :: Maybe ((Int, Int), (Int, Int))
  , diagMessage  :: String
  } deriving (Eq, Show)

rangeSpan :: Range -> ((Int, Int), (Int, Int))
rangeSpan (Range (AlexPn _ sl sc) (AlexPn _ el ec)) = ((sl, sc), (el, ec))

typeErrorDiagnostic :: TypeError -> Diagnostic
typeErrorDiagnostic err =
  let (mr, message) = typeErrorSummary err
  in Diagnostic SevError (rangeSpan <$> mr) message

-- | Read a lexer or parser failure, which carries its position in the text
-- as @... at line L, column C@.
parseErrorDiagnostic :: String -> Diagnostic
parseErrorDiagnostic raw =
  case breakOn " at line " raw of
    Just (what, rest)
      | (l@(_ : _), rest') <- span isDigit rest
      , Just rest'' <- stripPrefix ", column " rest'
      , (c@(_ : _), _) <- span isDigit rest'' ->
          let at = (read l, read c)
          in Diagnostic SevError (Just (at, (fst at, snd at + 1))) (clean what)
    _ -> Diagnostic SevError Nothing (clean raw)
  where
    clean m = maybe m id (stripPrefix "Error: " m)
    breakOn _ "" = Nothing
    breakOn sep s@(c : cs)
      | Just rest <- stripPrefix sep s = Just ("", rest)
      | otherwise = fmap (\(a, b) -> (c : a, b)) (breakOn sep cs)

-- | Read an inference warning, which starts with @line:column: @ when its
-- position is known.
warningDiagnostic :: String -> Diagnostic
warningDiagnostic raw
  | (l@(_ : _), ':' : rest) <- span isDigit raw
  , (c@(_ : _), ':' : ' ' : message) <- span isDigit rest =
      let at = (read l, read c)
      in Diagnostic SevWarning (Just (at, (fst at, snd at + 1))) message
  | otherwise = Diagnostic SevWarning Nothing raw

-- | @file:line:column: severity: message@, followed by the offending source
-- line when the source and position are known.
renderDiagnostic :: Maybe FilePath -> Maybe ByteString -> Diagnostic -> String
renderDiagnostic mfile mcontent (Diagnostic sev mspan message) =
  location ++ severityName sev ++ ": " ++ message ++ formatSnippet mspan mcontent
  where
    file = maybe "<input>" id mfile
    location = case mspan of
      Just ((l, c), _) -> file ++ ":" ++ show l ++ ":" ++ show c ++ ": "
      Nothing -> file ++ ": "

severityName :: Severity -> String
severityName SevError = "error"
severityName SevWarning = "warning"

-- | Colour the first line of a rendered diagnostic.
colorizeDiagnostic :: Severity -> String -> String
colorizeDiagnostic sev text =
  let (hdr, rest) = break (== '\n') text
      color = if sev == SevError then Red else Yellow
  in setSGRCode [SetColor Foreground Vivid color] ++ hdr ++ setSGRCode [Reset] ++ rest

-- | A JSON array of diagnostics.  The output is pure ASCII, so it does not
-- depend on the locale of the process that writes it.
diagnosticsJson :: [Diagnostic] -> String
diagnosticsJson ds = "[" ++ intercalate "," (map one ds) ++ "]"
  where
    one (Diagnostic sev mspan message) =
      "{\"severity\":" ++ str (severityName sev)
        ++ ",\"message\":" ++ str message
        ++ maybe "" position mspan
        ++ "}"
    position ((l, c), (el, ec)) =
      concat
        [ ",\"line\":", show l, ",\"column\":", show c
        , ",\"endLine\":", show el, ",\"endColumn\":", show ec
        ]
    str s = "\"" ++ concatMap escape s ++ "\""
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape ch
      | ord ch >= 32 && ord ch < 127 = [ch]
      | ord ch < 0x10000 = unit (ord ch)
      | otherwise =
          let n = ord ch - 0x10000
          in unit (0xD800 + n `div` 0x400) ++ unit (0xDC00 + n `mod` 0x400)
    unit n = printf "\\u%04x" n

typeErrorSummary :: TypeError -> (Maybe Range, String)
typeErrorSummary err =
  case err of
    UnboundVar mr v -> (mr, "Unbound variable: " ++ BS.unpack v)
    Infinite mr _ _ -> (mr, "Infinite type (occurs check)")
    Mismatch mr _ _ -> (mr, "Type mismatch")
    InvalidPoly mr _ -> (mr, "Invalid polymorphic type")
    DuplicateRecordField mr field -> (mr, "Duplicate record field: " ++ BS.unpack field)
    MissingRecordField mr field -> (mr, "Missing record field: " ++ BS.unpack field)
    UnsatConstraints preds mWitness ->
      ( Nothing
      , "UnsatConstraints: unsatisfiable array-safety constraints\n"
        ++ unlines ["  - " ++ render (pPrint p) | p <- preds]
        ++ case mWitness of
             Nothing -> ""
             Just ws -> "  counterexample: "
                        ++ intercalate ", " [prettyVar v ++ " = " ++ show n | (v, n) <- ws]
      )
    BoundsViolation mr what detail ->
      ( mr
      , "UnsatConstraints: " ++ what ++ " may be out of bounds\n  " ++ detail
      )
    MiscError mr -> (mr, "Type error")

-- | Demangle a synthetic SMT variable name for human-readable counterexample output.
prettyVar :: Var -> String
prettyVar v =
  let s = BS.unpack v
  in if "__vbound__" `isSuffixOf` s
       then "vbound(" ++ take (length s - 10) s ++ ")"
       else case splitOnFirst "__dim__" s of
              Just (arr, dimIx) -> "dim(" ++ arr ++ ", " ++ dimIx ++ ")"
              Nothing           -> s

-- | Split a string at the first occurrence of a separator.
splitOnFirst :: String -> String -> Maybe (String, String)
splitOnFirst _   [] = Nothing
splitOnFirst sep s@(c:cs)
  | sep `isPrefixOf` s = Just ("", drop (length sep) s)
  | otherwise =
      case splitOnFirst sep cs of
        Nothing        -> Nothing
        Just (l, r)    -> Just (c : l, r)

formatSnippet :: Maybe ((Int, Int), (Int, Int)) -> Maybe ByteString -> String
formatSnippet mspan mcontent =
  case (mspan, mcontent) of
    (Just ((sline, scol), (eline, ecol)), Just content) ->
      let ls = BS.lines content
          idx = max 0 (sline - 1)
          srcLine = if idx < length ls then BS.unpack (ls !! idx) else ""
          startCol = max 1 scol
          endCol = if sline == eline then max startCol ecol else length srcLine + 1
          caretLen = max 1 (endCol - startCol)
          caretLine = replicate (startCol - 1) ' ' ++ replicate caretLen '^'
          gutter = show sline
          pad = replicate (length gutter) ' '
      in "\n" ++ gutter ++ " | " ++ srcLine ++ "\n" ++ pad ++ " | " ++ caretLine
    _ -> ""

-- | Format a 'TypeError' with an optional filename and source snippet.
formatTypeError :: Maybe FilePath -> Maybe ByteString -> TypeError -> String
formatTypeError mfile mcontent =
  renderDiagnostic mfile mcontent . typeErrorDiagnostic

-- | Format an 'EvalError' as a short runtime error message.
formatEvalError :: Maybe FilePath -> Maybe ByteString -> EvalError -> String
formatEvalError _ _ err =
  case err of
    UnboundVariable v -> "Runtime error: unbound variable: " ++ BS.unpack v
    TypeError msg -> "Type error: " ++ msg
    IndexOutOfBounds msg -> "Index out of bounds: " ++ msg
    DivisionByZero -> "Division by zero"
    MismatchedPatterns msg -> "Pattern match failed: " ++ msg
    InvalidArrayOperation msg -> "Invalid array operation: " ++ msg
    ArityMismatch msg -> "Arity mismatch: " ++ msg
    RuntimeError msg -> "Runtime error: " ++ msg
