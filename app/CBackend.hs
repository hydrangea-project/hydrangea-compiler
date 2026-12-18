-- |
-- Module: CBackend
--
-- External C compilation backend used by the CLI.
--
-- The backend writes generated C to a temporary directory, selects a compiler,
-- optionally probes for OpenMP support, builds against the Hydrangea runtime,
-- and then either runs the executable or leaves the artifacts on disk.
module CBackend (compileAndRunC, AppHost (..), compileApp) where

import System.IO.Temp (withSystemTempDirectory)
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode, createProcess, proc, waitForProcess, callProcess)
import System.Directory (findExecutable)
import System.Environment (lookupEnv)
import System.Directory (copyFile)
import System.Exit (ExitCode(..))
import Control.Monad (when)

-- | Choose the compiler in CLI order: explicit @--cc@ override, then @$CC@,
-- then the platform default @cc@.
selectCompiler :: Maybe String -> Maybe String -> String
selectCompiler mcc envCC =
  case mcc of
    Just s | not (null s) -> s
    _ ->
      case envCC of
        Just s | not (null s) -> s
        _ -> "cc"

probeOpenMPSupport :: FilePath -> String -> IO (Maybe String)
probeOpenMPSupport dir ccCmd = do
  let probeSrc = unlines
        [ "#include <omp.h>"
        , "int main(void) {"
        , "  int x = 0;"
        , "#pragma omp parallel reduction(+:x)"
        , "  { x += 1; }"
        , "  return x;"
        , "}"
        ]
      probeFile = dir </> "probe_openmp.c"
      probeExe = dir </> "probe_openmp"
      probeFlags = ["-fopenmp", "-std=c99", "-o", probeExe, probeFile]
  writeFile probeFile probeSrc
  (probeExit, _, probeErr) <- readProcessWithExitCode ccCmd probeFlags ""
  pure $
    case probeExit of
      ExitSuccess -> Nothing
      ExitFailure _ -> Just probeErr

warnOpenMPProbeFailure :: String -> String -> IO ()
warnOpenMPProbeFailure ccCmd probeErr = do
  putStrLn $
    "Warning: selected C compiler '" ++ ccCmd
      ++ "' does not accept -fopenmp (or failed to link OpenMP)."
  putStrLn
    "If you're on macOS, consider installing and using Homebrew's gcc (e.g. gcc-15) and pass it via --cc=gcc-15 or CC=gcc-15."
  putStrLn "You can also run with --no-parallel to disable generating OpenMP flags."
  putStrLn "Compiler output:"
  putStrLn probeErr

keepBuiltArtifacts :: FilePath -> FilePath -> IO ()
keepBuiltArtifacts cpath exe = do
  let destC = "hydrangea_out.c"
      destExe = "hydrangea_out"
  copyFile cpath destC
  copyFile exe destExe
  -- Ensure the copied executable remains runnable.
  callProcess "chmod" ["+x", destExe]

-- | Compile generated C, optionally preserve the artifacts, and optionally run
-- the produced executable.
--
-- If @keepC@ is true, copy the generated source and executable to the current
-- directory as @hydrangea_out.c@ and @hydrangea_out@. If @compileOnly@ is
-- true, stop after compilation. If @parallel@ is true, request OpenMP support
-- and probe whether the selected compiler accepts the relevant flags.
-- @extraFlags@ are passed to the C compiler before the sources (e.g.
-- @-DHYD_RC_CHECK@ for the runtime's reference-count checker).
compileAndRunC :: Maybe String -> [String] -> String -> Bool -> Bool -> Bool -> IO ExitCode
compileAndRunC mcc extraFlags src keepC compileOnly parallel =
  withSystemTempDirectory "hydrangea" $ \dir -> do
    let cpath = dir </> "out.c"
        exe = dir </> "hydrangea_out"
    writeFile cpath src
    -- Prefer an explicit CLI override, then the CC environment variable, then
    -- the platform default compiler.
    envCC <- lookupEnv "CC"
    let ccCmd = selectCompiler mcc envCC
        ompFlags = if parallel then ["-fopenmp"] else []
        flags = ["-O3", "-march=native", "-std=c99"] ++ ompFlags ++ extraFlags ++ ["-Iruntime", "-Ithird_party/simde", "-o", exe, cpath, "runtime/hyd_write_csv.c", "-lm"]
    when parallel $ do
      probeResult <- probeOpenMPSupport dir ccCmd
      case probeResult of
        Nothing -> pure ()
        Just probeErr -> warnOpenMPProbeFailure ccCmd probeErr
    (cExit, _cout, cerr) <- readProcessWithExitCode ccCmd flags ""
    case cExit of
      ExitFailure {} -> do
        putStrLn "C compilation failed:" >> putStrLn cerr
        pure cExit
      ExitSuccess -> do
        when keepC (keepBuiltArtifacts cpath exe)
        if compileOnly
          then pure ExitSuccess
          else do
            (_, _, _, ph) <- createProcess (proc exe [])
            waitForProcess ph

-- | Which host an interactive app is linked with.
data AppHost
  = HostWindow    -- ^ @runtime/hyd_app_sdl.c@: an SDL2 window
  | HostHeadless  -- ^ @runtime/hyd_app_headless.c@: PPM frames, no display
  deriving (Eq, Show)

-- | Compile an app's generated C (program plus @hyd_app_*@ glue) with a host,
-- then run it with @runArgs@ unless @compileOnly@.  @keepExe@ names where to
-- keep the executable (it is built in a temporary directory otherwise).
compileApp
  :: Maybe String -> [String] -> String -> AppHost -> Bool -> Bool -> Maybe FilePath -> [String]
  -> IO ExitCode
compileApp mcc extraFlags src host parallel compileOnly keepExe runArgs =
  withSystemTempDirectory "hydrangea-app" $ \dir -> do
    let cpath = dir </> "app.c"
        exe = dir </> "hydrangea_app"
    writeFile cpath src
    envCC <- lookupEnv "CC"
    let ccCmd = selectCompiler mcc envCC
        ompFlags = if parallel then ["-fopenmp"] else []
    hostFlags <- case host of
      HostHeadless -> pure (Right (["runtime/hyd_app_headless.c"], []))
      HostWindow -> fmap (\(cf, libs) -> (["runtime/hyd_app_sdl.c"] ++ cf, libs)) <$> sdlFlags
    case hostFlags of
      Left err -> putStrLn err >> pure (ExitFailure 1)
      Right (hostArgs, libArgs) -> do
        when parallel $ do
          probeResult <- probeOpenMPSupport dir ccCmd
          maybe (pure ()) (warnOpenMPProbeFailure ccCmd) probeResult
        let flags = ["-O3", "-march=native", "-std=c99"] ++ ompFlags ++ extraFlags
                      ++ ["-Iruntime", "-Ithird_party/simde", "-o", exe, cpath]
                      ++ hostArgs ++ ["runtime/hyd_write_csv.c"] ++ libArgs ++ ["-lm"]
        (cExit, _cout, cerr) <- readProcessWithExitCode ccCmd flags ""
        case cExit of
          ExitFailure {} -> do
            putStrLn "C compilation failed:" >> putStrLn cerr
            pure cExit
          ExitSuccess -> do
            mapM_ (\dest -> copyFile exe dest >> callProcess "chmod" ["+x", dest]) keepExe
            if compileOnly
              then pure ExitSuccess
              else do
                (_, _, _, ph) <- createProcess (proc exe runArgs)
                waitForProcess ph

-- | Compiler and linker flags for SDL2, from @sdl2-config@ or @pkg-config@.
sdlFlags :: IO (Either String ([String], [String]))
sdlFlags = do
  viaConfig <- tryTool "sdl2-config" ["--cflags"] ["--libs"]
  case viaConfig of
    Just r -> pure (Right r)
    Nothing -> do
      viaPkg <- tryTool "pkg-config" ["--cflags", "sdl2"] ["--libs", "sdl2"]
      pure $ maybe (Left noSDL) Right viaPkg
  where
    tryTool tool cflagArgs libArgs = do
      found <- findExecutable tool
      case found of
        Nothing -> pure Nothing
        Just path -> do
          (e1, cf, _) <- readProcessWithExitCode path cflagArgs ""
          (e2, libs, _) <- readProcessWithExitCode path libArgs ""
          pure $ if e1 == ExitSuccess && e2 == ExitSuccess
            then Just (words cf, words libs)
            else Nothing
    noSDL = unlines
      [ "--app needs SDL2, but neither sdl2-config nor pkg-config found it."
      , "Install SDL2 (for example `brew install sdl2`, or use `nix develop`), or render"
      , "frames without a display: --app-frames=N [--app-out=DIR]."
      ]
