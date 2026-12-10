-- |
-- Module: Language.Hydrangea.MetalBackend
--
-- Metal compute toolchain driver.
--
-- Takes 'MSLArtifacts' from the MSL codegen, drives the xcrun Metal
-- toolchain to produce a @.metallib@, compiles the ObjC harness with
-- clang, and optionally runs the resulting executable.
--
-- Prerequisites (macOS only):
--   * Xcode command-line tools (@xcrun@)
--   * @clang@ in PATH (ships with Xcode CLT)
module Language.Hydrangea.MetalBackend
  ( MetalBuild (..),
    metalToolchainAvailable,
    buildMetalExecutable,
    compileAndRunMetal,
  )
where

import Control.Monad (when)
import Data.Maybe (isJust)
import Language.Hydrangea.CodegenMSL (MSLArtifacts (..))
import System.Directory (copyFile, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process
  ( createProcess,
    proc,
    readProcessWithExitCode,
    waitForProcess,
  )

-- | A built Metal program: run @mbExecutable@ with @mbMetallib@ as its only
-- argument.
data MetalBuild = MetalBuild
  { mbExecutable :: FilePath,
    mbMetallib :: FilePath
  }

keepGeneratedSources :: Bool -> FilePath -> FilePath -> IO ()
keepGeneratedSources keepMetal metalFile harnessFile =
  when keepMetal $ do
    copyFile metalFile "hydrangea_out.metal"
    copyFile harnessFile "hydrangea_out.m"
    putStrLn "Kept Metal sources: hydrangea_out.metal, hydrangea_out.m"

writeOpenMPStub :: FilePath -> IO ()
writeOpenMPStub ompStubFile =
  writeFile ompStubFile $
    unlines
      [ "/* omp.h stub for Metal harness (GPU handles parallelism) */",
        "#ifndef OMP_H_STUB",
        "#define OMP_H_STUB",
        "static inline int omp_get_max_threads(void) { return 1; }",
        "static inline int omp_get_thread_num(void)  { return 0; }",
        "static inline int omp_get_num_threads(void) { return 1; }",
        "#endif"
      ]

-- | True when @xcrun@ is on the PATH (the Metal toolchain is installed).
metalToolchainAvailable :: IO Bool
metalToolchainAvailable = isJust <$> findExecutable "xcrun"

-- | Run a build tool; on failure return its label and stderr.
runTool :: String -> [String] -> String -> IO (Either String ())
runTool cmd args failureLabel = do
  (exitCode, _, stderrText) <- readProcessWithExitCode cmd args ""
  pure $ case exitCode of
    ExitSuccess -> Right ()
    ExitFailure _ -> Left (failureLabel ++ "\n" ++ stderrText)

-- | Compile the kernel to a @.metallib@ and the harness to an executable, both
-- inside @dir@. Returns the failing step's diagnostics on error.
buildMetalExecutable :: MSLArtifacts -> FilePath -> IO (Either String MetalBuild)
buildMetalExecutable artifacts dir = do
  let metalFile = dir </> "kernel.metal"
      airFile = dir </> "kernel.air"
      metallibFile = dir </> "kernel.metallib"
      harnessFile = dir </> "harness.m"
      exeFile = dir </> "harness_exe"
      harnessFlags =
        [ "-O2",
          "-fobjc-arc",
          "-framework",
          "Metal",
          "-framework",
          "Foundation",
          "-framework",
          "CoreGraphics",
          "-Iruntime",
          "-Ithird_party/simde",
          "-I" ++ dir,
          "-o",
          exeFile,
          harnessFile,
          "runtime/hyd_write_csv.c"
        ]
  writeFile metalFile (mslKernelSource artifacts)
  writeFile harnessFile (mslHarnessSource artifacts)
  writeOpenMPStub (dir </> "omp.h")
  available <- metalToolchainAvailable
  if not available
    then
      pure . Left $
        "xcrun not found. Install Xcode command-line tools:\n  xcode-select --install"
    else do
      r1 <- runTool "xcrun" ["-sdk", "macosx", "metal", "-c", "-o", airFile, metalFile] "Metal shader compilation failed:"
      r2 <- either (pure . Left) (const (runTool "xcrun" ["-sdk", "macosx", "metallib", "-o", metallibFile, airFile] "metallib linking failed:")) r1
      r3 <- either (pure . Left) (const (runTool "clang" harnessFlags "Harness compilation failed:")) r2
      pure (MetalBuild exeFile metallibFile <$ r3)

-- | Compile and optionally run a Metal kernel + ObjC harness.
--
-- @keepMetal@: if True, copy the generated @.metal@ and harness @.m@ to the
-- working directory as @hydrangea_out.metal@ and @hydrangea_out.m@.
--
-- @compileOnly@: if True, stop after compilation.
compileAndRunMetal :: MSLArtifacts -> Bool -> Bool -> IO ExitCode
compileAndRunMetal artifacts keepMetal compileOnly =
  withSystemTempDirectory "hydrangea_metal" $ \dir -> do
    built <- buildMetalExecutable artifacts dir
    keepGeneratedSources keepMetal (dir </> "kernel.metal") (dir </> "harness.m")
    case built of
      Left err -> do
        hPutStrLn stderr ("hydrangea: " ++ err)
        pure (ExitFailure 1)
      Right b
        | compileOnly -> pure ExitSuccess
        | otherwise -> do
            (_, _, _, ph) <- createProcess (proc (mbExecutable b) [mbMetallib b])
            waitForProcess ph
