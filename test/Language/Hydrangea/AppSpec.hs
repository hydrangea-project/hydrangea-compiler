{-# LANGUAGE OverloadedStrings #-}

-- | Interactive programs: source modules (@import@, @type@), flexible record
-- projection, app entry checking, and end-to-end runs of the generated app
-- glue under the headless host.
module Language.Hydrangea.AppSpec (spec) where

import Control.Monad (forM_)
import Data.ByteString qualified as BSS
import Data.ByteString.Lazy.Char8 qualified as BS
import Data.List (isInfixOf)
import Data.Map qualified as Map
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Hspec

import Language.Hydrangea.App
import Language.Hydrangea.CFGPipeline (PipelineOptions (..), defaultPipelineOptions)
import Language.Hydrangea.CodegenC (AppGlue (..), CodegenOptions (..), defaultCodegenOptions)
import Language.Hydrangea.Frontend
import Language.Hydrangea.Infer (InferOptions (..), defaultInferOptions, runInferDecsWithOptions)
import Language.Hydrangea.Lexer (Range)
import Language.Hydrangea.Module (resolveModule)
import Language.Hydrangea.Syntax

-- | Resolve a module whose imports come from an in-memory file table.
loadWith :: [(String, BS.ByteString)] -> BS.ByteString -> IO (Either String [Dec Range])
loadWith files = resolveModule readImport "main.hyd"
  where
    table = Map.fromList files
    readImport _ name =
      let file = BS.unpack name ++ ".hyd"
       in pure $ case Map.lookup file table of
            Just src -> Right (file, src)
            Nothing -> Left ("cannot find module \"" ++ BS.unpack name ++ "\"")

decsOf :: BS.ByteString -> IO [Dec Range]
decsOf src = case readDecs src of
  Left err -> fail ("parse error: " ++ err)
  Right ds -> pure ds

inferOk :: BS.ByteString -> Expectation
inferOk src = do
  ds <- decsOf src
  res <- runInferDecsWithOptions defaultInferOptions ds
  case res of
    Left err -> expectationFailure ("expected to type check, got " ++ show err)
    Right _ -> pure ()

inferFails :: BS.ByteString -> Expectation
inferFails src = do
  ds <- decsOf src
  res <- runInferDecsWithOptions defaultInferOptions ds
  case res of
    Left _ -> pure ()
    Right _ -> expectationFailure "expected a type error"

prepare :: BS.ByteString -> IO (Either AppError ([Dec Range], AppShape))
prepare src = decsOf src >>= prepareApp defaultInferOptions

appErrorContaining :: BS.ByteString -> String -> Expectation
appErrorContaining src fragment = do
  res <- prepare src
  case res of
    Left (AppError msg) -> msg `shouldSatisfy` isInfixOf fragment
    Left (AppTypeError err) -> expectationFailure ("expected an app error, got a type error: " ++ show err)
    Right _ -> expectationFailure "expected the app to be rejected"

-- | Compile an app with the headless host, run it, and return the bytes of
-- each frame written plus the host's output.
runHeadless :: [String] -> [String] -> BS.ByteString -> IO ([BSS.ByteString], String)
runHeadless cflags hostArgs src = do
  prepared <- prepare src
  (decs, shape) <- case prepared of
    Left (AppError msg) -> fail ("not an app: " ++ msg)
    Left (AppTypeError err) -> fail (show err)
    Right r -> pure r
  let codegenOpts = defaultCodegenOptions
        { codegenEmitMain = False
        , codegenApp = Just (AppGlue (appStateful shape) (appHasStep shape))
        }
      pipelineOpts = defaultPipelineOptions { poEnableParallelization = False }
  csrc <- compileToCOptIOWithAllOptions defaultFrontendOptions defaultInferOptions pipelineOpts codegenOpts True decs
  withSystemTempDirectory "hydrangea-app-test" $ \dir -> do
    let cpath = dir </> "app.c"
        exe = dir </> "app"
    writeFile cpath csrc
    (cc, _, cerr) <- readProcessWithExitCode "cc"
      (["-O1", "-std=c99"] ++ cflags
        ++ ["-Iruntime", "-Ithird_party/simde", "-o", exe, cpath,
            "runtime/hyd_app_headless.c", "runtime/hyd_write_csv.c", "-lm"]) ""
    case cc of
      ExitFailure _ -> fail ("C compilation failed:\n" ++ cerr)
      ExitSuccess -> pure ()
    (rc, out, err) <- readProcessWithExitCode exe (("--out=" ++ dir) : hostArgs) ""
    case rc of
      ExitFailure n -> fail ("app exited with " ++ show n ++ ":\n" ++ out ++ err)
      ExitSuccess -> pure ()
    let frames = [k | a <- hostArgs, Just k <- [stripFrames a]]
        n = case frames of
          (k : _) -> k
          [] -> 1
    ppms <- mapM (\f -> BSS.readFile (dir </> ("frame_" ++ pad4 f ++ ".ppm"))) [0 .. n - 1]
    pure (ppms, out ++ err)
  where
    stripFrames a = case splitAt (length ("--frames=" :: String)) a of
      ("--frames=", k) -> Just (read k :: Int)
      _ -> Nothing
    pad4 k = let s = show k in replicate (4 - length s) '0' ++ s

-- | The RGB triples of a binary PPM.
ppmPixels :: BSS.ByteString -> [(Int, Int, Int)]
ppmPixels bytes = triples (BSS.unpack body)
  where
    -- Skip the three header lines: magic, size, max value.
    body = iterate (BSS.drop 1 . BSS.dropWhile (/= 10)) bytes !! 3
    triples (r : g : b : rest) = (fromIntegral r, fromIntegral g, fromIntegral b) : triples rest
    triples _ = []

withCC :: IO () -> IO ()
withCC action = do
  mcc <- findExecutable "cc"
  case mcc of
    Nothing -> pendingWith "cc (C compiler) not found on PATH"
    Just _ -> action

spec :: Spec
spec = do
  describe "modules" $ do
    it "puts an import's declarations before the importer's" $ do
      res <- loadWith [("lib.hyd", "let two = 2\nlet three = 3\n")]
               "import \"lib\"\nlet main = two + three\n"
      fmap (map decName) res `shouldBe` Right ["two", "three", "main"]

    it "loads a module imported twice only once" $ do
      res <- loadWith [ ("a.hyd", "import \"c\"\nlet a = c\n")
                      , ("b.hyd", "import \"c\"\nlet b = c\n")
                      , ("c.hyd", "let c = 1\n") ]
               "import \"a\"\nimport \"b\"\nlet main = a + b\n"
      fmap (map decName) res `shouldBe` Right ["c", "a", "b", "main"]

    it "rejects an import cycle" $ do
      res <- loadWith [("a.hyd", "import \"b\"\nlet a = 1\n"), ("b.hyd", "import \"a\"\nlet b = 2\n")]
               "import \"a\"\nlet main = a\n"
      either (isInfixOf "cycle") (const False) res `shouldBe` True

    it "reports a missing import" $ do
      res <- loadWith [] "import \"nowhere\"\nlet main = 1\n"
      either (isInfixOf "nowhere") (const False) res `shouldBe` True

    it "expands type aliases in annotations, through other aliases" $ do
      res <- loadWith []
        "type v2 = {x: float, y: float}\ntype seg = (v2, v2)\nlet len s : seg -> float = (snd s).x -. (fst s).x\n"
      case res of
        Right [Dec _ _ _ _ ann _] ->
          decAnnType ann `shouldBe`
            Just (Forall [] [] (tyFun (TyPair (tyRecord [("x", TyFloat), ("y", TyFloat)])
                                              (tyRecord [("x", TyFloat), ("y", TyFloat)]))
                                      TyFloat))
        other -> expectationFailure ("unexpected result: " ++ show (fmap (map decName) other))

    it "rejects a recursive type alias" $ do
      res <- loadWith [] "type t = (int, t)\nlet main = 1\n"
      either (isInfixOf "recursive") (const False) res `shouldBe` True

  describe "flexible record projection" $ do
    it "types a function that reads fields of an unannotated record" $
      inferOk "let len2 v = sqrt (v.x *. v.x +. v.y *. v.y)\nlet main = len2 {x = 3.0, y = 4.0}\n"

    it "evaluates it" $ do
      ds <- decsOf "let len2 v = sqrt (v.x *. v.x +. v.y *. v.y)\nlet main = len2 {x = 3.0, y = 4.0}\n"
      env <- evalDecsFrontend ds
      fmap (fmap show . Map.lookup "main") env `shouldSatisfy` either (const False) (== Just "VFloat 5.0")

    it "closes the record to the fields used, as in Standard ML" $
      inferFails "let getx v = v.x +. 1.0\nlet main = getx {x = 1.0, y = 2.0}\n"

    it "still rejects a field the record does not have" $
      inferFails "let gety v = v.y\nlet main = gety {x = 1.0}\n"

    it "checks a typed value binding" $
      inferFails "let x : float = 3\n"

  describe "app entries" $ do
    it "accepts a stateless view" $ do
      res <- prepare "let view inp = generate [inp.height, inp.width] (fn [i, j] => i + j)\n"
      fmap snd (either (Left . show) Right res) `shouldBe` Right (AppShape False False)

    it "requires a view" $
      appErrorContaining "let main = 1\n" "view"

    it "requires an init for a step" $
      appErrorContaining "let step inp st = st\nlet view inp st = generate [1, 1] (fn [i, j] => 0)\n" "init"

    it "requires view to return a 2-D int array" $
      appErrorContaining "let view inp = generate [2, 2] (fn [i, j] => 0.5)\n" "2-D array"

    it "lists the host's fields when an entry reads an unknown one" $
      appErrorContaining "let view inp = generate [1, 1] (fn [i, j] => inp.keyboard)\n" "mouse_x"

    it "types a view that reads only part of its state record" $ do
      res <- prepare $ BS.unlines
        [ "let init inp = {count = 0, acc = fill [2] 0}"
        , "let step inp st = {count = st.count + 1, acc = st.acc}"
        , "let view inp st = generate [1, 1] (fn [i, j] => st.count)" ]
      fmap snd (either (Left . show) Right res) `shouldBe` Right (AppShape True True)

  describe "headless runs" $ do
    it "renders a stateless app's pixels and input" $ withCC $ do
      (frames, _) <- runHeadless [] ["--frames=2", "--size=4x3"] $
        "let view inp = generate [inp.height, inp.width] (fn [i, j] => i * 65536 + j * 256 + inp.frame)\n"
      length frames `shouldBe` 2
      forM_ (zip [0 ..] frames) $ \(f, bytes) ->
        ppmPixels bytes `shouldBe` [(i, j, f) | i <- [0 .. 2], j <- [0 .. 3]]

    it "threads state through step without leaking" $ withCC $ do
      (frames, out) <- runHeadless ["-DHYD_RC_CHECK"] ["--frames=4"] $ BS.unlines
        [ "let init inp = {count = 0, acc = fill [2] 5}"
        , "let step inp st = {count = st.count + 1, acc = map (fn x => x + 1) st.acc}"
        , "let view inp st = generate [1, 2] (fn [i, j] => st.count * 256 + index [j] st.acc)" ]
      map ppmPixels frames `shouldBe` [[(0, k, 5 + k), (0, k, 5 + k)] | k <- [0 .. 3]]
      out `shouldSatisfy` isInfixOf "leaked=0"
