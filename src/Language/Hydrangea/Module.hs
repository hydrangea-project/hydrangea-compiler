{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module: Language.Hydrangea.Module
--
-- Source files with @import "name"@ and @type name = ty@ items.
--
-- An import names another source file, @name.hyd@, which is looked up first
-- next to the importing file, then in each directory of @$HYDRANGEA_LIB@
-- (colon separated), then in @lib/@ under the working directory.  Each file
-- is loaded once, however many files import it; an import cycle is an error.
--
-- Imports are flat: the declarations of every imported file come before the
-- importing file's own, in import order, so a later binding shadows an
-- earlier one of the same name.  Unused imported declarations are removed by
-- the usual pruning.
--
-- Type aliases are global and are expanded in every type annotation before
-- the declarations are returned, so the rest of the compiler never sees an
-- import or an alias.
module Language.Hydrangea.Module
  ( loadModuleFile
  , loadModuleSource
  , resolveModule
  , expandAliases
  , libSearchPath
  ) where

import Control.Monad (foldM)
import Data.ByteString.Lazy.Char8 (ByteString)
import qualified Data.ByteString.Lazy.Char8 as BS
import Data.Functor.Fixedpoint (Fix (..))
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Language.Hydrangea.Lexer (Range, runAlex)
import Language.Hydrangea.Parser (parseModule)
import Language.Hydrangea.Syntax
import Language.Hydrangea.Util (stripStringQuotes)
import System.Directory (canonicalizePath, doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (<.>), (</>))

-- | Parse a source file's items.
parseItems :: ByteString -> Either String [TopItem Range]
parseItems src = runAlex src parseModule

-- | The directories searched for imports after the importing file's own
-- directory: each entry of @$HYDRANGEA_LIB@, then @lib@.
libSearchPath :: IO [FilePath]
libSearchPath = do
  env <- lookupEnv "HYDRANGEA_LIB"
  let fromEnv = maybe [] (filter (not . null) . splitColons) env
  pure (fromEnv ++ ["lib"])
  where
    splitColons s = case break (== ':') s of
      (a, []) -> [a]
      (a, _ : rest) -> a : splitColons rest

-- | Load a source file and everything it imports.
loadModuleFile :: FilePath -> IO (Either String [Dec Range])
loadModuleFile path = do
  src <- BS.readFile path
  loadModuleSource path src

-- | Load a source file whose contents are already read.  @path@ locates its
-- imports; it is not read again.
loadModuleSource :: FilePath -> ByteString -> IO (Either String [Dec Range])
loadModuleSource path src = do
  searchPath <- libSearchPath
  let readImport fromDir name = do
        let file = BS.unpack name <.> "hyd"
            candidates = (fromDir </> file) : map (</> file) searchPath
        found <- firstExisting candidates
        case found of
          Nothing -> pure (Left ("cannot find import \"" ++ BS.unpack name
                               ++ "\"; looked for " ++ show candidates))
          Just p -> do
            canon <- canonicalizePath p
            text <- BS.readFile p
            pure (Right (canon, text))
  root <- canonicalizePath path
  resolveModule readImport root src

firstExisting :: [FilePath] -> IO (Maybe FilePath)
firstExisting [] = pure Nothing
firstExisting (p : ps) = do
  ok <- doesFileExist p
  if ok then pure (Just p) else firstExisting ps

-- | State of a module load: files loaded so far, the declarations gathered
-- in order, and the aliases with the file that defined each.
data Loaded = Loaded
  { loadedFiles :: Set FilePath
  , loadedDecs :: [[Dec Range]]   -- ^ reversed, one list per file
  , loadedAliases :: Map Var (Type, FilePath)
  }

-- | Resolve a module given a way to read an import: from the importing
-- file's directory and the import's name, its canonical path and contents.
-- Exposed so tests can load modules from memory.
resolveModule
  :: (FilePath -> ByteString -> IO (Either String (FilePath, ByteString)))
  -> FilePath
  -> ByteString
  -> IO (Either String [Dec Range])
resolveModule readImport rootPath rootSrc = do
  result <- visit [] (Loaded Set.empty [] Map.empty) (rootPath, rootSrc)
  pure $ do
    loaded <- result
    let aliases = Map.map fst (loadedAliases loaded)
    checkAliasCycles aliases
    let decs = concat (reverse (loadedDecs loaded))
    pure (map (expandAliasesDec aliases) decs)
  where
    visit :: [FilePath] -> Loaded -> (FilePath, ByteString) -> IO (Either String Loaded)
    visit stack st (path, src)
      | path `elem` stack =
          pure (Left ("import cycle: " ++ unwords (reverse (path : stack))))
      | path `Set.member` loadedFiles st = pure (Right st)
      | otherwise =
          case parseItems src of
            Left err -> pure (Left (inFile rootPath path err))
            Right items -> do
              let imports = [name | TopImport _ name <- items]
              -- Mark the file loaded up front so a diamond loads it once.
              let st0 = st { loadedFiles = Set.insert path (loadedFiles st) }
              stE <- foldM (step path) (Right st0) imports
              pure $ do
                st1 <- stE
                aliases <- foldM (addAlias path) (loadedAliases st1)
                             [(n, t) | TopTypeAlias _ n t <- items]
                pure st1 { loadedDecs = [d | TopDec d <- items] : loadedDecs st1
                         , loadedAliases = aliases }
      where
        step _ (Left err) _ = pure (Left err)
        step from (Right st') rawName = do
          let name = stripStringQuotes rawName
          r <- readImport (takeDirectory from) name
          case r of
            Left err -> pure (Left (inFile rootPath from err))
            Right file -> visit (path : stack) st' file

    addAlias file m (name, ty) =
      case Map.lookup name m of
        Just (ty', file')
          | ty' /= ty ->
              Left (inFile rootPath file ("type alias " ++ BS.unpack name
                    ++ " is already defined differently in " ++ file'))
        _ -> Right (Map.insert name (ty, file) m)

-- | Attribute an error to an imported file.  Errors in the root file are left
-- as they are, so their @at line L, column C@ position still points into the
-- source the caller shows; an imported file's position is reworded so it is
-- not mistaken for one in the root file.
inFile :: FilePath -> FilePath -> String -> String
inFile root file msg
  | file == root = msg
  | otherwise = "in " ++ file ++ ": " ++ reword msg
  where
    reword m = case m of
      [] -> []
      _ | Just rest <- dropPrefix " at line " m -> " on line " ++ reword rest
      (c : cs) -> c : reword cs
    dropPrefix pre str
      | take (length pre) str == pre = Just (drop (length pre) str)
      | otherwise = Nothing

-- | Reject an alias that refers to itself, directly or through others.
checkAliasCycles :: Map Var Type -> Either String ()
checkAliasCycles aliases = mapM_ (go []) (Map.keys aliases)
  where
    go seen name
      | name `elem` seen =
          Left ("recursive type alias: " ++ unwords (map BS.unpack (reverse (name : seen))))
      | otherwise =
          case Map.lookup name aliases of
            Nothing -> Right ()
            Just ty -> mapM_ (go (name : seen)) (Set.toList (tyVarNames ty))

tyVarNames :: Type -> Set Var
tyVarNames (Fix t) = case t of
  TyVarF v -> Set.singleton v
  _ -> foldMap tyVarNames t

-- | Replace alias names in a type, leaving the given bound names alone.
expandAliases :: Map Var Type -> Set Var -> Type -> Type
expandAliases aliases bound = go
  where
    go (Fix t) = case t of
      TyVarF v
        | not (v `Set.member` bound), Just ty <- Map.lookup v aliases -> go ty
      TyRecordF fields -> tyRecord [(f, go ft) | (f, ft) <- fields]
      _ -> Fix (fmap go t)

expandAliasesPoly :: Map Var Type -> Polytype -> Polytype
expandAliasesPoly aliases (Forall vs preds ty) =
  Forall vs preds (expandAliases aliases (Set.fromList vs) ty)

expandAliasesDec :: Map Var Type -> Dec Range -> Dec Range
expandAliasesDec aliases
  | Map.null aliases = id
  | otherwise = goDec
  where
    goDec (Dec a n ps w ann body) =
      Dec a n ps w ann { decAnnType = fmap (expandAliasesPoly aliases) (decAnnType ann) } (goExp body)
    goExp e = case e of
      ELetIn a d body -> ELetIn a (goDec d) (goExp body)
      _ -> mapSubExps goExp e
