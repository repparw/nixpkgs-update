{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Outpaths
  ( currentOutpathSet,
    currentOutpathSetUncached,
    currentOutpathSetSince,
    currentOutpathSetWithConfig,
    currentOutpathSetSinceWithConfig,
    IncrementalConfig (..),
    defaultIncrementalConfig,
    ResultLine (..),
    Outpath (..),
    dummyOutpathSetBefore,
    dummyOutpathSetAfter,
    packageRebuilds,
    numPackageRebuilds,
    outpathReport,
    -- Exported for unit and integration testing
    ChunkKind (..),
    ChunkSpec (..),
    ChunkMeta (..),
    ChunkDeps (..),
    IndexManifest (..),
    DepTables (..),
    InvertedIndex (..),
    GitChangeKind (..),
    GitChange (..),
    parseResultsBS,
    splitAttrPathComponents,
    normPosixPath,
    parseStraceLog,
    indexDirPath,
    parseGitDiffRawZ,
    parseGitUntrackedZ,
    buildChunkPlan,
    computeDirtyChunks,
    shouldFallbackToFull,
  )
where

import qualified Codec.Compression.GZip as GZip
import Control.Concurrent (MVar, forkIO, newEmptyMVar, newMVar, newQSem, putMVar, signalQSem, takeMVar, waitQSem, withMVar)
import Control.Exception (SomeException, bracket, bracketOnError, catch, finally, try)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', encode)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import Data.Char (digitToInt, isHexDigit, isOctDigit)
import Data.Hex (hex)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntSet as IS
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Ord (Down (..))
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import qualified Data.Vector as V
import GHC.Generics (Generic)
import qualified Git
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude hiding (catch, err)
import System.Directory
  ( canonicalizePath,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    findExecutable,
    getCurrentDirectory,
    removeDirectoryRecursive,
    removeFile,
    renameDirectory,
    renameFile,
  )
import System.Environment (getEnvironment, lookupEnv)
import System.FilePath (dropTrailingPathSeparator, takeDirectory)
import System.IO (IOMode (AppendMode), SeekMode (AbsoluteSeek), openFile, stderr)
import System.IO.Error (isDoesNotExistError)
import System.IO.Temp (withSystemTempDirectory)
import System.IO.Unsafe (unsafePerformIO)
import qualified System.Posix.Files as F
import System.Posix.IO (FileLock, LockRequest (WriteLock), closeFd, handleToFd, waitToSetLock)
import System.Posix.Process (getProcessID)
import qualified Utils

-- | Schema version for the on-disk incremental index.
indexSchemaVersion :: Int
indexSchemaVersion = 3

-- | Tight Linux strace syscall set empirically verified with 0 missing paths on Nix 2.35+.
tightStraceSyscalls :: String
tightStraceSyscalls =
  "openat,openat2,open,stat,lstat,newfstatat,statx,access,faccessat,faccessat2,readlink,readlinkat,getdents64,getdents"

-- | Tuning knobs for chunk-isolated incremental outpath evaluation.
data IncrementalConfig = IncrementalConfig
  { -- | Minimum top-level attributes before incremental chunking activates.
    -- Tiny synthetic trees (e.g. 512-attr replay fixtures) stay on single-process nix-env.
    icMinTopLevelAttrs :: Int,
    -- | Target number of lexicographic top-level package chunks.
    icTargetTopChunks :: Int,
    -- | Minimum attributes per top-level chunk.
    icMinAttrsPerTopChunk :: Int,
    -- | Minimum attributes in a python3*Packages / haskellPackages set before sub-chunking it.
    icMinSubSetAttrs :: Int,
    -- | Target number of sub-chunks for python3*Packages sets.
    icPythonSubChunks :: Int,
    -- | Target number of sub-chunks for haskellPackages.
    icHaskellSubChunks :: Int,
    -- | Bounded parallelism for chunk evaluation.
    icMaxWorkers :: Int,
    -- | Fall back to full unsplit eval if dirty package chunk fraction exceeds this.
    icMaxDirtyFraction :: Double,
    -- | Fall back to full unsplit eval if estimated 2-worker dirty wall time (ms) exceeds this.
    icMaxEstWallMs :: Int,
    -- | Optional override for strace executable path (Nothing = search PATH).
    icStraceExe :: Maybe FilePath
  }
  deriving (Eq, Show)

defaultIncrementalConfig :: IncrementalConfig
defaultIncrementalConfig =
  IncrementalConfig
    { icMinTopLevelAttrs = 1000,
      icTargetTopChunks = 40,
      icMinAttrsPerTopChunk = 100,
      icMinSubSetAttrs = 200,
      icPythonSubChunks = 6,
      icHaskellSubChunks = 4,
      icMaxWorkers = 2,
      icMaxDirtyFraction = 0.45,
      icMaxEstWallMs = 130000,
      icStraceExe = Nothing
    }

outPathsExpr :: Text
outPathsExpr =
  [interpolate|
{ checkMeta
, path ? ./.
}:
let
  lib = import (path + "/lib");
  hydraJobs = import (path + "/pkgs/top-level/release.nix")
    # Compromise: accuracy vs. resources needed for evaluation.
    # we only evaluate one architecture per OS as we most likely catch all
    # mass-rebuilds this way.
    {
      supportedSystems = [
        "x86_64-linux"
     ];

      nixpkgsArgs = {
        config = {
          allowUnfree = true;
          allowInsecurePredicate = x: true;
          checkMeta = checkMeta;

          handleEvalIssue = reason: errormsg:
            let
              fatalErrors = [
                "unknown-meta" "broken-outputs"
              ];
            in if builtins.elem reason fatalErrors
              then abort errormsg
              else true;

          inHydra = true;
        };
      };
    };
  nixosJobs = import (path + "/nixos/release.nix") {
    supportedSystems = [ "x86_64-linux" ];
  };
  recurseIntoAttrs = attrs: attrs // { recurseForDerivations = true; };

  # hydraJobs leaves recurseForDerivations as empty attrmaps;
  # that would break nix-env and we also need to recurse everywhere.
  tweak = lib.mapAttrs
    (name: val:
      if name == "recurseForDerivations" then true
      else if lib.isAttrs val && val.type or null != "derivation"
              then recurseIntoAttrs (tweak val)
      else val
    );

  # Some of these contain explicit references to platform(s) we want to avoid;
  # some even (transitively) depend on ~/.nixpkgs/config.nix (!)
  blacklist = [
    "tarball" "metrics" "manual"
    "darwin-tested" "unstable" "stdenvBootstrapTools"
    "moduleSystem" "lib-tests" # these just confuse the output
  ];

in
  tweak (
    (builtins.removeAttrs hydraJobs blacklist)
    // {
      nixosTests.simple-container = nixosJobs.tests.simple-container;
      nixosTests.simple-vm = nixosJobs.tests.simple-vm;
    }
  )
|]

planNixExpr :: Text
planNixExpr =
  [interpolate|
{ path
, outpathsNix
}:
let
  tree = import outpathsNix { inherit path; checkMeta = false; };
  topNames = builtins.filter (n: n != "recurseForDerivations") (builtins.attrNames tree);
  isSubSetName = n:
    n == "haskellPackages"
    || (builtins.match "python3[0-9]+Packages" n != null);
  subCandidates = builtins.filter isSubSetName topNames;
  subNames = builtins.listToAttrs (map (p: {
    name = p;
    value =
      let
        r = builtins.tryEval (
          let v = tree.$${p};
          in if builtins.isAttrs v && (v.type or null) != "derivation"
             then builtins.filter (n: n != "recurseForDerivations") (builtins.attrNames v)
             else []
        );
      in if r.success then r.value else [];
  }) subCandidates);
in {
  inherit topNames subNames;
}
|]

chunkNixExpr :: Text
chunkNixExpr =
  [interpolate|
{ path
, checkMeta
, outpathsNix
}:
let
  tree = import outpathsNix { inherit path checkMeta; };
  spec = builtins.fromJSON (builtins.readFile (builtins.getEnv "CHUNK_SPEC"));
  filterRange = attrs: lo: hi: exclude:
    let
      names = builtins.attrNames attrs;
      drop = builtins.filter (n:
        n != "recurseForDerivations" && (
          builtins.elem n exclude
          || (lo != "" && n < lo)
          || (hi != "" && n >= hi)
        )
      ) names;
    in builtins.removeAttrs attrs drop;
in
  if spec.kind == "top_range" then
    filterRange tree (spec.lo or "") (spec.hi or "") (spec.exclude or [])
  else if spec.kind == "sub_range" then
    if builtins.hasAttr spec.parent tree && builtins.isAttrs tree.$${spec.parent} then
      {
        $${spec.parent} = (filterRange tree.$${spec.parent} (spec.lo or "") (spec.hi or "") (spec.exclude or []))
          // { recurseForDerivations = true; };
      }
    else
      {}
  else if spec.kind == "top_names" then
    let
      names = builtins.attrNames tree;
      drop = builtins.filter (n: !(builtins.elem n spec.names)) names;
    in builtins.removeAttrs tree drop
  else
    abort "unknown chunk kind: $${spec.kind}"
|]

aliasesNixExpr :: Text
aliasesNixExpr =
  [interpolate|
{ path
, checkMeta
, outpathsNix
}:
let
  root = import outpathsNix { inherit path checkMeta; };
  keep = builtins.fromJSON (builtins.readFile (builtins.getEnv "KEEP"));
  select = mask: value:
    if mask == {} then value else
    (builtins.mapAttrs (n: next: select next value.$${n}) mask)
    // { recurseForDerivations = true; };
in select keep root
|]

exprBundleHash :: Text
exprBundleHash =
  TE.decodeUtf8With TEE.lenientDecode
    . hex
    . SHA256.hash
    . TE.encodeUtf8
    $ T.intercalate "\n---\n" [outPathsExpr, planNixExpr, chunkNixExpr, aliasesNixExpr]

nixEnvExe :: String
nixEnvExe = Tools.nix ++ "-env"

nixInstantiateExe :: String
nixInstantiateExe = Tools.nix ++ "-instantiate"

data Outpath = Outpath
  { mayName :: Maybe Text,
    storePath :: Text
  }
  deriving (Eq, Ord, Show)

data ResultLine = ResultLine
  { package :: Text,
    architecture :: Text,
    outpaths :: Vector Outpath
  }
  deriving (Eq, Ord, Show)

data ChunkKind
  = ChunkTopRange
  | ChunkSubRange
  | ChunkTopNames
  deriving (Eq, Ord, Show, Generic)

instance ToJSON ChunkKind where
  toJSON ChunkTopRange = Aeson.String "top_range"
  toJSON ChunkSubRange = Aeson.String "sub_range"
  toJSON ChunkTopNames = Aeson.String "top_names"

instance FromJSON ChunkKind where
  parseJSON = Aeson.withText "ChunkKind" $ \case
    "top_range" -> pure ChunkTopRange
    "sub_range" -> pure ChunkSubRange
    "top_names" -> pure ChunkTopNames
    other -> fail $ "Unknown ChunkKind: " <> T.unpack other

data ChunkSpec = ChunkSpec
  { csId :: Text,
    csKind :: ChunkKind,
    csParent :: Maybe Text,
    csLo :: Text,
    csHi :: Text,
    csExclude :: [Text],
    csNames :: [Text],
    csAlwaysDirty :: Bool,
    csTrace :: Bool
  }
  deriving (Eq, Show, Generic)

instance ToJSON ChunkSpec where
  toJSON c =
    Aeson.object
      [ "id" Aeson..= csId c,
        "kind" Aeson..= csKind c,
        "parent" Aeson..= csParent c,
        "lo" Aeson..= csLo c,
        "hi" Aeson..= csHi c,
        "exclude" Aeson..= csExclude c,
        "names" Aeson..= csNames c,
        "always_dirty" Aeson..= csAlwaysDirty c,
        "trace" Aeson..= csTrace c
      ]

instance FromJSON ChunkSpec where
  parseJSON = Aeson.withObject "ChunkSpec" $ \o ->
    ChunkSpec
      <$> o Aeson..: "id"
      <*> o Aeson..: "kind"
      <*> o Aeson..:? "parent"
      <*> o Aeson..:? "lo" Aeson..!= ""
      <*> o Aeson..:? "hi" Aeson..!= ""
      <*> o Aeson..:? "exclude" Aeson..!= []
      <*> o Aeson..:? "names" Aeson..!= []
      <*> o Aeson..:? "always_dirty" Aeson..!= False
      <*> o Aeson..:? "trace" Aeson..!= True

data ChunkMeta = ChunkMeta
  { cmId :: Text,
    cmRows :: Int,
    cmWallMs :: Int,
    cmAlwaysDirty :: Bool,
    cmTraced :: Bool,
    cmDigest :: Text
  }
  deriving (Eq, Show, Generic)

instance ToJSON ChunkMeta

instance FromJSON ChunkMeta

data ChunkDeps = ChunkDeps
  { cdContentOpens :: Set Text,
    cdDirReads :: Set Text,
    cdStatMissing :: Set Text,
    cdStatOnlyExisting :: Set Text,
    cdSymlinkReads :: Set Text
  }
  deriving (Eq, Show)

emptyChunkDeps :: ChunkDeps
emptyChunkDeps = ChunkDeps S.empty S.empty S.empty S.empty S.empty

data IndexManifest = IndexManifest
  { imSchemaVersion :: Int,
    imBaseRev :: Text,
    imRoot :: FilePath,
    imExprHash :: Text,
    imChunks :: [ChunkSpec],
    imChunkMetas :: [ChunkMeta],
    imDiscardedAliases :: [Text]
  }
  deriving (Eq, Show, Generic)

instance ToJSON IndexManifest

instance FromJSON IndexManifest

data DepTables = DepTables
  { dtFileToChunks :: Map Text [Int],
    dtDirToChunks :: Map Text [Int],
    dtStatMissingToChunks :: Map Text [Int],
    dtStatOnlyExistingToChunks :: Map Text [Int],
    dtSymlinkToChunks :: Map Text [Int]
  }
  deriving (Eq, Show, Generic)

instance ToJSON DepTables

instance FromJSON DepTables

data InvertedIndex = InvertedIndex
  { iiManifest :: IndexManifest,
    iiDeps :: DepTables
  }
  deriving (Eq, Show)

data PlanResponse = PlanResponse
  { prTopNames :: [Text],
    prSubNames :: Map Text [Text]
  }
  deriving (Eq, Show)

instance FromJSON PlanResponse where
  parseJSON = Aeson.withObject "PlanResponse" $ \o ->
    PlanResponse
      <$> o Aeson..: "topNames"
      <*> o Aeson..: "subNames"

data GitChangeKind
  = ChangeModified
  | ChangeAdded
  | ChangeDeleted
  | ChangeTypeChanged
  deriving (Eq, Ord, Show)

data GitChange = GitChange
  { gcKind :: GitChangeKind,
    gcPath :: Text,
    gcIsSymlink :: Bool
  }
  deriving (Eq, Ord, Show)

-- | Process-local lock registry so file locks also serialize threads within one OS process.
{-# NOINLINE localLocksRef #-}
localLocksRef :: IORef (Map FilePath (MVar ()))
localLocksRef = unsafePerformIO (newIORef M.empty)

withLocalLock :: FilePath -> IO a -> IO a
withLocalLock key action = do
  fresh <- newMVar ()
  mv <- atomicModifyIORef' localLocksRef $ \m ->
    case M.lookup key m of
      Just existing -> (m, existing)
      Nothing -> (M.insert key fresh m, fresh)
  withMVar mv (\() -> action)

-- | Singleflight advisory lock across both threads and OS processes.
withFileLock :: FilePath -> IO a -> IO a
withFileLock lockPath action =
  withLocalLock lockPath $ do
    createDirectoryIfMissing True (takeDirectory lockPath)
    bracket acquire closeFd $ \fd -> do
      let lockReq :: FileLock
          lockReq = (WriteLock, AbsoluteSeek, 0, 0)
      waitToSetLock fd lockReq
      action
  where
    acquire = bracketOnError (openFile lockPath AppendMode) (\_ -> pure ()) handleToFd

writeFileAtomicBS :: FilePath -> BS.ByteString -> IO ()
writeFileAtomicBS target contents = do
  createDirectoryIfMissing True (takeDirectory target)
  pid <- getProcessID
  let tmp = target <> ".tmp." <> show pid
  bracketOnError
    (BS.writeFile tmp contents >> pure tmp)
    (\p -> removeFile p `catch` ignoreDNE)
    (\p -> renameFile p target)

ignoreDNE :: IOError -> IO ()
ignoreDNE e
  | isDoesNotExistError e = pure ()
  | otherwise = pure ()

writeNixSupportFiles :: FilePath -> IO (FilePath, FilePath, FilePath, FilePath)
writeNixSupportFiles cacheDir = do
  let outpathFile = cacheDir </> "outpaths.nix"
      planFile = cacheDir </> "outpaths-plan.nix"
      chunkFile = cacheDir </> "outpaths-chunk.nix"
      aliasesFile = cacheDir </> "outpaths-aliases.nix"
  writeIfChanged outpathFile outPathsExpr
  writeIfChanged planFile planNixExpr
  writeIfChanged chunkFile chunkNixExpr
  writeIfChanged aliasesFile aliasesNixExpr
  pure (outpathFile, planFile, chunkFile, aliasesFile)
  where
    writeIfChanged path content = do
      let bs = TE.encodeUtf8 content
      exists <- doesFileExist path
      same <-
        if exists
          then (== bs) <$> BS.readFile path
          else pure False
      unless same (writeFileAtomicBS path bs)

-- | Strict ByteString fast path parser matching the original Parsec ResultLine semantics.
parseResultsBS :: BS.ByteString -> Either Text (Set ResultLine)
parseResultsBS raw = go S.empty (BS8.lines raw)
  where
    go !acc [] = Right acc
    go !acc (ln : rest) =
      let trimmed = stripCR ln
       in if BS.null trimmed
            then go acc rest
            else case parseLineBS trimmed of
              Left err -> Left err
              Right rl -> go (S.insert rl acc) rest

    stripCR bs =
      case BS.unsnoc bs of
        Just (pfx, 13) -> pfx
        _ -> bs

    parseLineBS line =
      let (col1, rest1) = BS.break (== 32) line
          col2 = BS.dropWhile (\w -> w == 32 || w == 9) rest1
       in if BS.null col1 || BS.null col2
            then Left ("Failed to parse outpath line: " <> decodeLenient col1 <> " " <> decodeLenient col2)
            else
              let (pkgBS, archBS) = splitPkgArch col1
                  outs = V.fromList (map parseOutpathBS (BS.split 59 col2))
               in Right $! ResultLine (decodeLenient pkgBS) (decodeLenient archBS) outs

    splitPkgArch bs =
      case BS.elemIndexEnd 46 bs of
        Nothing -> (BS.empty, bs)
        Just idx -> (BS.take idx bs, BS.drop (idx + 1) bs)

    parseOutpathBS part =
      case BS.elemIndex 61 part of
        Nothing -> Outpath Nothing (decodeLenient part)
        Just idx -> Outpath (Just (decodeLenient (BS.take idx part))) (decodeLenient (BS.drop (idx + 1) part))

decodeLenient :: BS.ByteString -> Text
decodeLenient = TE.decodeUtf8With TEE.lenientDecode

-- | Split a nix-env -qaP attrpath column respecting Nix double-quoted components
-- (e.g. "\"with.dot\".x86_64-linux" -> ["with.dot", "x86_64-linux"]).
splitAttrPathComponents :: Text -> [Text]
splitAttrPathComponents txt = reverse (map (T.pack . reverse) (go False "" [] (T.unpack txt)))
  where
    go _ cur acc [] = cur : acc
    go False cur acc ('"' : rest) = go True cur acc rest
    go False cur acc ('.' : rest) = go False "" (cur : acc) rest
    go False cur acc (c : rest) = go False (c : cur) acc rest
    go True cur acc ('\\' : c : rest) = go True (c : cur) acc rest
    go True cur acc ('"' : rest) = go False cur acc rest
    go True cur acc (c : rest) = go True (c : cur) acc rest

-- | Normalize a POSIX path (collapsing duplicate slashes, ".", and "..") matching os.path.normpath.
normPosixPath :: BS.ByteString -> BS.ByteString
normPosixPath bs
  | BS.null bs = "."
  | otherwise =
      let isAbs = BS.head bs == 47
          parts = filter (\p -> not (BS.null p) && p /= ".") (BS.split 47 bs)
          resolved = reverse (foldl' step [] parts)
       in case (isAbs, resolved) of
            (True, []) -> "/"
            (True, xs) -> "/" <> BS.intercalate "/" xs
            (False, []) -> "."
            (False, xs) -> BS.intercalate "/" xs
  where
    step [] ".." = if BS.head bs == 47 then [] else [".."]
    step (".." : xs) ".." = ".." : ".." : xs
    step (_ : xs) ".." = xs
    step xs seg = seg : xs

-- | Convert an absolute path into a relative path under canonical repoRoot, or Nothing if outside.
relToRoot :: BS.ByteString -> BS.ByteString -> Maybe BS.ByteString
relToRoot rootBS absPath
  | absPath == rootBS = Just "."
  | (rootBS <> "/") `BS.isPrefixOf` absPath = Just (BS.drop (BS.length rootBS + 1) absPath)
  | otherwise = Nothing

-- | Extract a C-style double-quoted string from a strace argument substring.
extractQuotedStr :: BS.ByteString -> Maybe (BS.ByteString, BS.ByteString)
extractQuotedStr bs =
  case BS.elemIndex 34 bs of -- '"'
    Nothing -> Nothing
    Just idx -> go [] (BS.drop (idx + 1) bs)
  where
    go acc rest =
      case BS.uncons rest of
        Nothing -> Nothing
        Just (34, after) -> Just (BS.pack (reverse acc), after)
        Just (92, after) ->
          -- '\\'
          case BS.uncons after of
            Nothing -> Nothing
            Just (110, r) -> go (10 : acc) r -- \n
            Just (116, r) -> go (9 : acc) r -- \t
            Just (114, r) -> go (13 : acc) r -- \r
            Just (34, r) -> go (34 : acc) r -- \"
            Just (92, r) -> go (92 : acc) r -- \\
            Just (120, r) -- \xHH
              | BS.length r >= 2
                  && isHexByte (BS.index r 0)
                  && isHexByte (BS.index r 1) ->
                  let hi = hexVal (BS.index r 0)
                      lo = hexVal (BS.index r 1)
                   in go (fromIntegral (hi * 16 + lo) : acc) (BS.drop 2 r)
            Just (b, r)
              | isOctByte b ->
                  let (octRest, tailBS) = BS.span isOctByte (BS.take 2 r)
                      allOct = BS.cons b octRest
                      val = BS.foldl' (\a c -> a * 8 + fromIntegral (c - 48)) (0 :: Int) allOct
                      remBS = BS.drop (BS.length octRest) r
                   in if BS.null tailBS || True
                        then go (fromIntegral (val `mod` 256) : acc) remBS
                        else go (b : acc) r
            Just (b, r) -> go (b : acc) r
        Just (b, after) -> go (b : acc) after

    isHexByte w = isHexDigit (toEnum (fromIntegral w))
    isOctByte w = isOctDigit (toEnum (fromIntegral w))
    hexVal w = digitToInt (toEnum (fromIntegral w))

extractFdPath :: BS.ByteString -> Maybe BS.ByteString
extractFdPath token =
  let trimmed = BS8.dropWhile (== ' ') token
      (digits, rest) = BS.span (\w -> w >= 48 && w <= 57) trimmed
   in if BS.null digits
        then Nothing
        else case BS.uncons rest of
          Just (60, afterLt) ->
            -- '<'
            case BS.elemIndex 62 afterLt of -- '>'
              Nothing -> Nothing
              Just gtIdx -> Just (BS.take gtIdx afterLt)
          _ -> Nothing

extractRetFdPath :: BS.ByteString -> Maybe BS.ByteString
extractRetFdPath retTail =
  case BS.elemIndex 60 retTail of -- '<'
    Nothing -> Nothing
    Just ltIdx ->
      let afterLt = BS.drop (ltIdx + 1) retTail
       in case BS.elemIndex 62 afterLt of -- '>'
            Nothing -> Nothing
            Just gtIdx -> Just (BS.take gtIdx afterLt)

resolveAtPath :: BS.ByteString -> BS.ByteString -> BS.ByteString -> Maybe BS.ByteString
resolveAtPath cwdBS dirfdToken pathBS
  | not (BS.null pathBS) && BS.head pathBS == 47 = Just (normPosixPath pathBS)
  | Just base <- extractFdPath dirfdToken = Just (joinNorm base pathBS)
  | BS8.strip dirfdToken == "AT_FDCWD" = Just (joinNorm cwdBS pathBS)
  | otherwise = Nothing
  where
    joinNorm base p
      | BS.null p || p == "." = normPosixPath base
      | otherwise = normPosixPath (base <> "/" <> p)

data RawTraceAcc = RawTraceAcc
  { rtaUnfinished :: !(Map (BS.ByteString, BS.ByteString) BS.ByteString),
    rtaOpens :: !(Set BS.ByteString),
    rtaOpenDirFlag :: !(Set BS.ByteString),
    rtaDirReads :: !(Set BS.ByteString),
    rtaStatExisting :: !(Set BS.ByteString),
    rtaStatMissing :: !(Set BS.ByteString),
    rtaSymlinkReads :: !(Set BS.ByteString),
    rtaSymlinkCandidatePaths :: !(Set BS.ByteString)
  }

emptyRawTraceAcc :: RawTraceAcc
emptyRawTraceAcc = RawTraceAcc M.empty S.empty S.empty S.empty S.empty S.empty S.empty S.empty

-- | Parse a strace -f -y log into exact file/dir/stat/symlink dependency sets under repoRoot.
parseStraceLog :: FilePath -> BS.ByteString -> BS.ByteString -> IO ChunkDeps
parseStraceLog traceFile rootBS cwdBS = do
  raw <- BS.readFile traceFile
  let acc = foldl' (processLine rootBS cwdBS) emptyRawTraceAcc (BS8.lines raw)
  unless ("+++ exited with 0 +++\n" `BS.isSuffixOf` raw && M.null (rtaUnfinished acc)) $
    fail "Incomplete dependency trace"
  let rootFp = BS8.unpack rootBS
  -- Classify open() targets that lacked O_DIRECTORY (check each unique path once).
  (openDirs, openFiles) <- classifyOpens rootFp (S.toList (rtaOpens acc))
  -- Detect symlink components for any open where argument path differed from kernel-resolved fd path.
  extraSymlinks <- findSymlinkComponents rootFp (S.toList (rtaSymlinkCandidatePaths acc))
  let dirReadsBS = S.unions [rtaDirReads acc, rtaOpenDirFlag acc, openDirs]
      contentOpensBS = openFiles
      statOnlyExistingBS = S.difference (S.difference (rtaStatExisting acc) contentOpensBS) dirReadsBS
      symlinkReadsBS = S.union (rtaSymlinkReads acc) extraSymlinks
  pure
    ChunkDeps
      { cdContentOpens = S.map decodeLenient contentOpensBS,
        cdDirReads = S.map decodeLenient dirReadsBS,
        cdStatMissing = S.map decodeLenient (rtaStatMissing acc),
        cdStatOnlyExisting = S.map decodeLenient statOnlyExistingBS,
        cdSymlinkReads = S.map decodeLenient symlinkReadsBS
      }
  where
    classifyOpens rootFp paths = foldM step (S.empty, S.empty) paths
      where
        step (!dirs, !files) rel = do
          isDir <- doesDirectoryExist (rootFp </> BS8.unpack rel)
          if isDir
            then pure (S.insert rel dirs, files)
            else pure (dirs, S.insert rel files)

    findSymlinkComponents rootFp paths = foldM checkPath S.empty paths
      where
        checkPath !acc rel = do
          let prefixes = pathPrefixes rel
          foldM
            ( \s p -> do
                isSym <- isSymlinkOnDisk (rootFp </> BS8.unpack p)
                pure (if isSym then S.insert p s else s)
            )
            acc
            prefixes

    pathPrefixes rel =
      let segs = filter (not . BS.null) (BS.split 47 rel)
       in scanl1 (\a b -> a <> "/" <> b) segs

    isSymlinkOnDisk fp =
      (F.isSymbolicLink <$> F.getSymbolicLinkStatus fp) `catch` (\(_ :: SomeException) -> pure False)

processLine :: BS.ByteString -> BS.ByteString -> RawTraceAcc -> BS.ByteString -> RawTraceAcc
processLine rootBS cwdBS acc line =
  let (pid, afterPid) = BS.span (\w -> w >= 48 && w <= 57) line
      rest0 = BS8.dropWhile (== ' ') afterPid
   in if BS.null pid || BS.null rest0
        then acc
        else case BS.stripPrefix "<... " rest0 of
          Just afterDots ->
            -- "<... syscall resumed>tail"
            let (sc, afterSc) = BS.break (== 32) afterDots
             in case BS.stripPrefix " resumed>" afterSc of
                  Just tailPart ->
                    let key = (pid, sc)
                        headPart = M.findWithDefault BS.empty key (rtaUnfinished acc)
                        acc' = acc {rtaUnfinished = M.delete key (rtaUnfinished acc)}
                     in handleComplete rootBS cwdBS acc' sc (headPart <> tailPart)
                  Nothing -> acc
          Nothing ->
            let (sc, afterSc) = BS.break (== 40) rest0 -- '('
             in case BS.uncons afterSc of
                  Just (40, body) ->
                    case findLastSubstr "<unfinished ...>" body of
                      Just idx ->
                        let headPart = BS.take idx body
                         in acc {rtaUnfinished = M.insert (pid, sc) headPart (rtaUnfinished acc)}
                      Nothing ->
                        handleComplete rootBS cwdBS acc sc body
                  _ -> acc

findLastSubstr :: BS.ByteString -> BS.ByteString -> Maybe Int
findLastSubstr needle haystack =
  let (before, match) = BS.breakSubstring needle haystack
   in if BS.null match
        then Nothing
        else Just (go (BS.length before) (BS.drop (BS.length before + 1) haystack))
  where
    go best remBS =
      let (b, m) = BS.breakSubstring needle remBS
       in if BS.null m
            then best
            else
              let pos = best + 1 + BS.length b
               in go pos (BS.drop (BS.length b + 1) remBS)

handleComplete :: BS.ByteString -> BS.ByteString -> RawTraceAcc -> BS.ByteString -> BS.ByteString -> RawTraceAcc
handleComplete rootBS cwdBS acc sc rest
  | not (rootBS `BS.isInfixOf` rest) && not (hasRelativeAtFdcwd rest) = acc
  | otherwise =
      case findLastSubstr ") = " rest of
        Nothing -> acc
        Just retIdx ->
          let argsStr = BS.take retIdx rest
              afterEq = BS.drop (retIdx + 4) rest
              (retVal, retTail) = BS.break (\w -> w == 32 || w == 60) afterEq
              isErr = not (BS.null retVal) && BS.head retVal == 45 -- '-'
              isEnoent = isErr && ("ENOENT" `BS.isInfixOf` retTail || "ENOTDIR" `BS.isInfixOf` retTail)
           in case sc of
                "getdents64" -> handleGetdents argsStr
                "getdents" -> handleGetdents argsStr
                "openat" -> handleOpenAt argsStr retTail isErr isEnoent
                "openat2" -> handleOpenAt argsStr retTail isErr isEnoent
                "open" -> handleOpen argsStr retTail isErr isEnoent
                "newfstatat" -> handleStatAt argsStr isErr isEnoent
                "statx" -> handleStatAt argsStr isErr isEnoent
                "faccessat" -> handleStatAt argsStr isErr isEnoent
                "faccessat2" -> handleStatAt argsStr isErr isEnoent
                "stat" -> handleStat argsStr isErr isEnoent
                "lstat" -> handleStat argsStr isErr isEnoent
                "access" -> handleStat argsStr isErr isEnoent
                "readlinkat" -> handleReadlinkAt argsStr isErr isEnoent
                "readlink" -> handleReadlink argsStr isErr isEnoent
                _ -> acc
  where
    hasRelativeAtFdcwd bs =
      "AT_FDCWD, \"" `BS.isInfixOf` bs && not ("AT_FDCWD, \"/" `BS.isInfixOf` bs)

    handleGetdents argsStr =
      case extractFdPath argsStr of
        Just p ->
          case relToRoot rootBS (normPosixPath p) of
            Just rel -> acc {rtaDirReads = S.insert rel (rtaDirReads acc)}
            Nothing -> acc
        Nothing -> acc

    handleOpenAt argsStr retTail isErr isEnoent =
      let (dirfd, afterComma) = BS.break (== 44) argsStr
       in case BS.uncons afterComma of
            Just (44, restArgs) ->
              case extractQuotedStr restArgs of
                Just (p, flagsStr) ->
                  let relArg = resolveAtPath cwdBS dirfd p >>= relToRoot rootBS
                      relRet = extractRetFdPath retTail >>= (relToRoot rootBS . normPosixPath)
                   in recordOpen relArg relRet flagsStr isErr isEnoent
                Nothing -> acc
            _ -> acc

    handleOpen argsStr retTail isErr isEnoent =
      case extractQuotedStr argsStr of
        Just (p, flagsStr) ->
          let relArg = resolveAtPath cwdBS "AT_FDCWD" p >>= relToRoot rootBS
              relRet = extractRetFdPath retTail >>= (relToRoot rootBS . normPosixPath)
           in recordOpen relArg relRet flagsStr isErr isEnoent
        Nothing -> acc

    recordOpen relArg relRet flagsStr isErr isEnoent
      | isEnoent =
          case relArg of
            Just r -> acc {rtaStatMissing = S.insert r (rtaStatMissing acc)}
            Nothing -> acc
      | isErr = acc
      | otherwise =
          let isDirFlag = "O_DIRECTORY" `BS.isInfixOf` flagsStr
              rels = catMaybes [relArg, relRet]
              acc1 =
                if isDirFlag
                  then acc {rtaOpenDirFlag = foldl' (flip S.insert) (rtaOpenDirFlag acc) rels}
                  else acc {rtaOpens = foldl' (flip S.insert) (rtaOpens acc) rels}
           in case (relArg, relRet) of
                (Just r1, Just r2)
                  | r1 /= r2 ->
                      acc1 {rtaSymlinkCandidatePaths = S.insert r1 (rtaSymlinkCandidatePaths acc1)}
                _ -> acc1

    handleStatAt argsStr isErr isEnoent =
      let (dirfd, afterComma) = BS.break (== 44) argsStr
       in case BS.uncons afterComma of
            Just (44, restArgs) ->
              case extractQuotedStr restArgs of
                Just (p, _) -> recordStat (resolveAtPath cwdBS dirfd p >>= relToRoot rootBS) isErr isEnoent
                Nothing -> acc
            _ -> acc

    handleStat argsStr isErr isEnoent =
      case extractQuotedStr argsStr of
        Just (p, _) -> recordStat (resolveAtPath cwdBS "AT_FDCWD" p >>= relToRoot rootBS) isErr isEnoent
        Nothing -> acc

    recordStat Nothing _ _ = acc
    recordStat (Just r) isErr isEnoent
      | isEnoent = acc {rtaStatMissing = S.insert r (rtaStatMissing acc)}
      | isErr = acc
      | otherwise = acc {rtaStatExisting = S.insert r (rtaStatExisting acc)}

    handleReadlinkAt argsStr isErr isEnoent =
      let (dirfd, afterComma) = BS.break (== 44) argsStr
       in case BS.uncons afterComma of
            Just (44, restArgs) ->
              case extractQuotedStr restArgs of
                Just (p, _) -> recordReadlink (resolveAtPath cwdBS dirfd p >>= relToRoot rootBS) isErr isEnoent
                Nothing -> acc
            _ -> acc

    handleReadlink argsStr isErr isEnoent =
      case extractQuotedStr argsStr of
        Just (p, _) -> recordReadlink (resolveAtPath cwdBS "AT_FDCWD" p >>= relToRoot rootBS) isErr isEnoent
        Nothing -> acc

    recordReadlink Nothing _ _ = acc
    recordReadlink (Just r) isErr isEnoent
      | isEnoent = acc {rtaStatMissing = S.insert r (rtaStatMissing acc)}
      | isErr = acc
      | otherwise = acc {rtaSymlinkReads = S.insert r (rtaSymlinkReads acc)}

-- | Parse `git diff --raw -z --no-renames <baseRev>` into typed GitChange events.
-- Returns Left if an unsupported entry (e.g. submodule 160000, unmerged U, unknown code) is present.
parseGitDiffRawZ :: BS.ByteString -> Either Text [GitChange]
parseGitDiffRawZ raw
  | BS.null raw = Right []
  | otherwise = go [] (splitNul raw)
  where
    splitNul bs =
      let parts = BS.split 0 bs
       in case reverse parts of
            ("" : revRest) -> reverse revRest
            _ -> parts

    go acc [] = Right (reverse acc)
    go acc (hdr : pathBS : rest) = do
      (oldMode, newMode, statusCode) <- parseHeader hdr
      when (oldMode == "160000" || newMode == "160000") $
        Left "Submodule change detected in git diff"
      let isSym = oldMode == "120000" || newMode == "120000"
          relPath = decodeLenient pathBS
      when (T.null relPath || T.isPrefixOf "../" relPath) $
        Left ("Unsupported path in git diff: " <> relPath)
      case BS8.unpack statusCode of
        "M" -> go (GitChange ChangeModified relPath isSym : acc) rest
        "A" -> go (GitChange ChangeAdded relPath isSym : acc) rest
        "D" -> go (GitChange ChangeDeleted relPath isSym : acc) rest
        "T" -> go (GitChange ChangeTypeChanged relPath isSym : acc) rest
        ('R' : _) ->
          case rest of
            (newPathBS : rest2) ->
              let newRel = decodeLenient newPathBS
               in go (GitChange ChangeAdded newRel isSym : GitChange ChangeDeleted relPath isSym : acc) rest2
            [] -> Left "Truncated rename record in git diff"
        ('C' : _) ->
          case rest of
            (newPathBS : rest2) ->
              let newRel = decodeLenient newPathBS
               in go (GitChange ChangeAdded newRel isSym : acc) rest2
            [] -> Left "Truncated copy record in git diff"
        other -> Left ("Unsupported git diff status code: " <> T.pack other)
    go _ [_] = Left "Truncated record in git diff --raw -z"

    parseHeader hdr =
      case BS.uncons hdr of
        Just (58, body) ->
          -- ':'
          case BS8.words body of
            [oldMode, newMode, _oldSha, _newSha, statusCode] ->
              Right (oldMode, newMode, statusCode)
            _ -> Left ("Malformed git diff --raw header: " <> decodeLenient hdr)
        _ -> Left ("Missing ':' in git diff --raw header: " <> decodeLenient hdr)

-- | Git's --directory includes otherwise invisible empty directories.
-- A collapsed subtree is handled by a full evaluation before parsing.
parseGitUntrackedZ :: BS.ByteString -> [GitChange]
parseGitUntrackedZ raw
  | BS.null raw = []
  | otherwise =
      [ GitChange ChangeAdded (decodeLenient p) False
      | p <- BS.split 0 raw,
        not (BS.null p)
      ]

-- | Build a balanced, total, disjoint chunk plan from sorted top-level and sub-set attr names.
buildChunkPlan :: IncrementalConfig -> [Text] -> Map Text [Text] -> [ChunkSpec]
buildChunkPlan cfg topNames subNamesMap =
  let topSet = S.fromList topNames
      hasReleaseChecks = S.member "release-checks" topSet
      specialMeta = filter (`S.member` topSet) ["nixosTests", "tested"]
      splitSubSets =
        [ (parent, sort names)
        | (parent, names) <- M.toAscList subNamesMap,
          length names >= icMinSubSetAttrs cfg
        ]
      excluded =
        (if hasReleaseChecks then ["release-checks"] else [])
          ++ specialMeta
          ++ map fst splitSubSets
      excludedSet = S.fromList excluded
      remainingTop = sort (filter (`S.notMember` excludedSet) topNames)
      nTop =
        if null remainingTop
          then 0
          else
            max
              1
              ( min
                  (icTargetTopChunks cfg)
                  (max 1 (length remainingTop `div` max 1 (icMinAttrsPerTopChunk cfg)))
              )
      c00 =
        [ ChunkSpec
            { csId = "c00_release_checks",
              csKind = ChunkTopNames,
              csParent = Nothing,
              csLo = "",
              csHi = "",
              csExclude = [],
              csNames = ["release-checks"],
              csAlwaysDirty = True,
              csTrace = False
            }
        | hasReleaseChecks
        ]
      c01 =
        [ ChunkSpec
            { csId = "c01_nixos_and_tested",
              csKind = ChunkTopNames,
              csParent = Nothing,
              csLo = "",
              csHi = "",
              csExclude = [],
              csNames = specialMeta,
              csAlwaysDirty = False,
              csTrace = True
            }
        | not (null specialMeta)
        ]
      topRanges = partitionRanges nTop remainingTop
      topSpecs =
        [ ChunkSpec
            { csId = T.pack ("top_" <> pad2 i),
              csKind = ChunkTopRange,
              csParent = Nothing,
              csLo = lo,
              csHi = hi,
              csExclude = excluded,
              csNames = [],
              csAlwaysDirty = False,
              csTrace = True
            }
        | (i, (lo, hi)) <- zip [0 :: Int ..] topRanges
        ]
      subSpecs = concatMap mkSubSpecs splitSubSets
   in c00 ++ c01 ++ topSpecs ++ subSpecs
  where
    mkSubSpecs (parent, names) =
      let target =
            if parent == "haskellPackages"
              then icHaskellSubChunks cfg
              else icPythonSubChunks cfg
          k = max 1 (min target (length names))
          ranges = partitionRanges k names
       in [ ChunkSpec
              { csId = parent <> "_" <> T.pack (pad2 i),
                csKind = ChunkSubRange,
                csParent = Just parent,
                csLo = lo,
                csHi = hi,
                csExclude = [],
                csNames = [],
                csAlwaysDirty = False,
                csTrace = True
              }
          | (i, (lo, hi)) <- zip [0 :: Int ..] ranges
          ]

    pad2 n = if n < 10 then "0" <> show n else show n

partitionRanges :: Int -> [Text] -> [(Text, Text)]
partitionRanges k names
  | k <= 0 || null names = []
  | k == 1 = [("", "")]
  | otherwise =
      let v = V.fromList names
          n = V.length v
          actualK = min k n
          boundaries = [v V.! ((i * n) `div` actualK) | i <- [1 .. actualK - 1]]
          los = "" : boundaries
          his = boundaries ++ [""]
       in zip los his

-- | Sound invalidation: map changed git events to the exact set of dirty chunk indices.
-- Takes two IO predicates:
--   * existsInBase relPath: True iff relPath existed as a file or directory in baseRev
--   * dirExistsNow relPath: True iff relPath currently exists as a directory in working tree
computeDirtyChunks ::
  (Text -> IO Bool) ->
  (Text -> IO Bool) ->
  InvertedIndex ->
  [GitChange] ->
  IO (Set Int)
computeDirtyChunks existsInBase dirExistsNow idx changes = do
  let chunks = imChunks (iiManifest idx)
      alwaysDirty =
        IS.fromList
          [ i
          | (i, c) <- zip [0 :: Int ..] chunks,
            csAlwaysDirty c
          ]
      dt = iiDeps idx
  dirtyIS <- foldM (applyChange dt) alwaysDirty changes
  pure (S.fromList (IS.toList dirtyIS))
  where
    lookupChunks m key = IS.fromList (M.findWithDefault [] key m)

    applyChange dt acc ch =
      case gcKind ch of
        ChangeModified -> do
          let baseDirty =
                IS.unions
                  [ acc,
                    lookupChunks (dtFileToChunks dt) (gcPath ch),
                    lookupChunks (dtSymlinkToChunks dt) (gcPath ch)
                  ]
          if gcIsSymlink ch
            then
              pure $
                IS.unions
                  [ baseDirty,
                    lookupChunks (dtStatOnlyExistingToChunks dt) (gcPath ch),
                    lookupChunks (dtDirToChunks dt) (parentRel (gcPath ch))
                  ]
            else pure baseDirty
        ChangeAdded -> addInvalidation dt acc (gcPath ch)
        ChangeDeleted -> deleteInvalidation dt acc (gcPath ch)
        ChangeTypeChanged -> do
          acc1 <- deleteInvalidation dt acc (gcPath ch)
          addInvalidation dt acc1 (gcPath ch)

    addInvalidation dt acc rel = do
      let acc0 =
            IS.unions
              [ acc,
                lookupChunks (dtFileToChunks dt) rel,
                lookupChunks (dtSymlinkToChunks dt) rel
              ]
      walkUpAdd dt acc0 rel

    walkUpAdd dt acc cur = do
      let acc1 = IS.union acc (lookupChunks (dtStatMissingToChunks dt) cur)
      if cur == "."
        then pure (IS.union acc1 (lookupChunks (dtDirToChunks dt) "."))
        else do
          existed <-
            if M.member cur (dtDirToChunks dt)
              then pure True
              else existsInBase cur
          if existed
            then pure (IS.union acc1 (lookupChunks (dtDirToChunks dt) cur))
            else walkUpAdd dt acc1 (parentRel cur)

    deleteInvalidation dt acc rel = do
      let acc0 =
            IS.unions
              [ acc,
                lookupChunks (dtFileToChunks dt) rel,
                lookupChunks (dtSymlinkToChunks dt) rel,
                lookupChunks (dtStatOnlyExistingToChunks dt) rel
              ]
      walkUpDel dt acc0 (parentRel rel)

    walkUpDel dt acc cur = do
      let acc1 = IS.union acc (lookupChunks (dtDirToChunks dt) cur)
      if cur == "."
        then pure acc1
        else do
          stillDir <- dirExistsNow cur
          if stillDir
            then pure acc1
            else
              let acc2 = IS.union acc1 (lookupChunks (dtStatOnlyExistingToChunks dt) cur)
               in walkUpDel dt acc2 (parentRel cur)

parentRel :: Text -> Text
parentRel p =
  let stripped = T.pack (dropTrailingPathSeparator (T.unpack p))
      d = T.pack (takeDirectory (T.unpack stripped))
   in if T.null d || d == stripped then "." else d

-- | Hybrid fallback decision: fall back to unsplit full eval when dirty fanout or est. wall is too high.
shouldFallbackToFull :: IncrementalConfig -> InvertedIndex -> Set Int -> Bool
shouldFallbackToFull cfg idx dirtySet =
  let chunks = imChunks (iiManifest idx)
      pkgIndices = [i | (i, c) <- zip [0 :: Int ..] chunks, not (csAlwaysDirty c)]
      totalPkg = length pkgIndices
      dirtyPkg = length (filter (`S.member` dirtySet) pkgIndices)
      frac =
        if totalPkg == 0
          then 1.0
          else fromIntegral dirtyPkg / fromIntegral totalPkg
      metaById = M.fromList [(cmId m, m) | m <- imChunkMetas (iiManifest idx)]
      estChunkWallMs c =
        case M.lookup (csId c) metaById of
          Nothing -> 5000
          Just m ->
            if cmTraced m
              then round (fromIntegral (cmWallMs m) / (1.30 :: Double))
              else cmWallMs m
      dirtyTimes =
        [ estChunkWallMs c
        | (i, c) <- zip [0 :: Int ..] chunks,
          S.member i dirtySet
        ]
      estMakespanMs = scheduleWorkersMs (max 1 (icMaxWorkers cfg)) dirtyTimes
   in totalPkg >= 4
        && (frac > icMaxDirtyFraction cfg || estMakespanMs > icMaxEstWallMs cfg)

scheduleWorkersMs :: Int -> [Int] -> Int
scheduleWorkersMs nWorkers times =
  let sorted = sortOn Down times
      initLoads = replicate nWorkers (0 :: Int)
      finalLoads = foldl' assign initLoads sorted
   in foldl' max 0 finalLoads
  where
    assign loads t =
      case sort loads of
        (smallest : rest) -> (smallest + t) : rest
        [] -> [t]

-- | Build child environment with GC_MARKERS=1 default plus extra overrides.
mkChildEnv :: [(String, String)] -> IO [(String, String)]
mkChildEnv overrides = do
  base <- getEnvironment
  root <- getCurrentDirectory
  let extra = ("NIX_PATH", "nixpkgs=" <> root) : overrides
  let hasGC = any ((== "GC_MARKERS") . fst) base
      withGC = if hasGC then base else ("GC_MARKERS", "1") : base
      extraKeys = S.fromList (map fst extra)
      filtered = filter ((`S.notMember` extraKeys) . fst) withGC
  pure (extra ++ filtered)

-- | Quick capability check: ensure strace exists AND ptrace is permitted in this environment.
probeStrace :: IncrementalConfig -> IO (Maybe FilePath)
probeStrace cfg = do
  mExe <- case icStraceExe cfg of
    Just p -> pure (Just p)
    Nothing -> findExecutable "strace"
  case mExe of
    Nothing -> pure Nothing
    Just exe -> do
      eRes <-
        try @SomeException $
          readProcess
            ( proc
                exe
                ["-f", "-y", "-e", "trace=openat", "-o", "/dev/null", "true"]
            )
      case eRes of
        Right (ExitSuccess, _, _) -> pure (Just exe)
        _ -> pure Nothing

-- | Evaluate a single chunk (optionally traced with strace) and return raw stdout + deps + wall ms.
runChunk ::
  FilePath ->
  FilePath ->
  FilePath ->
  Maybe FilePath ->
  ChunkSpec ->
  FilePath ->
  IO (Either Text (BS.ByteString, ChunkDeps, Int))
runChunk chunkNixFile outpathsNixFile repoDir mStraceExe spec workDir = do
  t0 <- getCurrentTime
  let specFile = workDir </> (T.unpack (csId spec) <> ".spec.json")
      traceFile = workDir </> (T.unpack (csId spec) <> ".strace.log")
  BSL.writeFile specFile (encode spec)
  envVars <- mkChildEnv [("CHUNK_SPEC", specFile)]
  let nixArgs =
        [ "-f",
          chunkNixFile,
          "-qaP",
          "--no-name",
          "--out-path",
          "--arg",
          "path",
          "./.",
          "--arg",
          "checkMeta",
          "true",
          "--arg",
          "outpathsNix",
          outpathsNixFile,
          "--show-trace"
        ]
      (exe, args, doTrace) =
        case (csTrace spec, mStraceExe) of
          (True, Just stracePath) ->
            ( stracePath,
              ["-f", "-y", "-s", "4096", "-e", "trace=" <> tightStraceSyscalls, "-o", traceFile, nixEnvExe] ++ nixArgs,
              True
            )
          _ -> (nixEnvExe, nixArgs, False)
      pc = setEnv envVars (proc exe args)
  res <-
    ( do
        (code, outL, errL) <- readProcess pc
        t1 <- getCurrentTime
        let wallMs = max 1 (round (realToFrac (diffUTCTime t1 t0) * (1000 :: Double)))
        case code of
          ExitSuccess -> do
            BSL.hPut stderr errL
            let outBS = BSL.toStrict outL
            deps <-
              if doTrace
                then do
                  canonRepo <- canonicalizePath repoDir
                  cwd <- getCurrentDirectory >>= canonicalizePath
                  parseStraceLog traceFile (BS8.pack (dropTrailingPathSeparator canonRepo)) (BS8.pack (dropTrailingPathSeparator cwd))
                else pure emptyChunkDeps
            if doTrace && S.null (cdContentOpens deps)
              then pure (Left ("Missing checkout reads in trace for " <> csId spec))
              else pure (Right (outBS, deps, wallMs))
          ExitFailure n ->
            let errText = bytestringToText errL
             in pure
                  ( Left $
                      "Chunk "
                        <> csId spec
                        <> " failed (Received ExitFailure "
                        <> tshow n
                        <> "):\n"
                        <> T.takeEnd 2000 errText
                  )
    )
      `finally` (removeFile traceFile `catch` ignoreDNE)
  pure res

-- | Run a list of tasks with bounded concurrency and fail-fast cancellation of queued work.
runBoundedFailFast :: Int -> [IO (Either Text a)] -> IO (Either Text [a])
runBoundedFailFast maxWorkers tasks = do
  sem <- newQSem (max 1 maxWorkers)
  failedRef <- newIORef (Nothing :: Maybe Text)
  mvars <- forM tasks $ \task -> do
    mv <- newEmptyMVar
    _ <- forkIO $ do
      waitQSem sem
      res <-
        ( do
            alreadyFailed <- readIORef failedRef
            case alreadyFailed of
              Just err -> pure (Left err)
              Nothing -> do
                r <- task `catch` (\(e :: SomeException) -> pure (Left (tshow e)))
                case r of
                  Left err -> do
                    writeIORef failedRef (Just err)
                    pure (Left err)
                  Right v -> pure (Right v)
        )
          `finally` signalQSem sem
      putMVar mv res
    pure mv
  results <- mapM takeMVar mvars
  pure (sequence results)

-- | Split raw nix-env lines into (col1, col2) pairs for alias collision detection.
extractKeyVals :: BS.ByteString -> Either Text [(BS.ByteString, BS.ByteString)]
extractKeyVals raw = mapM parseOne nonEmptyLines
  where
    nonEmptyLines = filter (not . BS.null) (map stripCR (BS8.lines raw))
    stripCR bs = case BS.unsnoc bs of
      Just (pfx, 13) -> pfx
      _ -> bs
    parseOne ln =
      let (col1, rest1) = BS.break (== 32) ln
          col2 = BS.dropWhile (\w -> w == 32 || w == 9) rest1
       in if BS.null col1 || BS.null col2
            then Left ("Malformed nix-env output line: " <> decodeLenient ln)
            else Right (col1, col2)

-- | Build nested JSON mask for aliases.nix from a list of full attrpath keys.
data KeepTree = KeepLeaf | KeepBranch (Map Text KeepTree)
  deriving (Eq, Show)

instance ToJSON KeepTree where
  toJSON KeepLeaf = Aeson.object []
  toJSON (KeepBranch m) = toJSON m

buildKeepMask :: [Text] -> KeepTree
buildKeepMask = foldl' insertOne (KeepBranch M.empty)
  where
    insertOne tree key = go (splitAttrPathComponents key) tree
    go [] _ = KeepLeaf
    go (c : cs) (KeepBranch m) =
      let child = M.findWithDefault (if null cs then KeepLeaf else KeepBranch M.empty) c m
       in KeepBranch (M.insert c (go cs child) m)
    go _ KeepLeaf = KeepLeaf

-- | Run aliases.nix to resolve cross-chunk outpath collisions.
runAliasReconciliation ::
  FilePath ->
  FilePath ->
  FilePath ->
  FilePath ->
  Map BS.ByteString BS.ByteString ->
  Set BS.ByteString ->
  IO (Either Text (Set BS.ByteString))
runAliasReconciliation aliasesNixFile outpathsNixFile _repoDir workDir rowsByKey recheckKeys
  | S.null recheckKeys = pure (Right S.empty)
  | otherwise = do
      let maskFile = workDir </> "alias_mask.json"
          mask = buildKeepMask (map decodeLenient (S.toList recheckKeys))
      BSL.writeFile maskFile (encode mask)
      envVars <- mkChildEnv [("KEEP", maskFile)]
      let pc =
            setEnv envVars $
              proc
                nixEnvExe
                [ "-f",
                  aliasesNixFile,
                  "-qaP",
                  "--no-name",
                  "--out-path",
                  "--arg",
                  "path",
                  "./.",
                  "--arg",
                  "checkMeta",
                  "true",
                  "--arg",
                  "outpathsNix",
                  outpathsNixFile,
                  "--show-trace"
                ]
      (code, outL, errL) <- readProcess pc
      case code of
        ExitFailure n ->
          pure
            ( Left $
                "Alias reconciliation failed (Received ExitFailure "
                  <> tshow n
                  <> "): "
                  <> T.takeEnd 1000 (bytestringToText errL)
            )
        ExitSuccess -> do
          BSL.hPut stderr errL
          case extractKeyVals (BSL.toStrict outL) of
            Left err -> pure (Left err)
            Right kvs ->
              let checkSeen (!seen) (k, v)
                    | S.notMember k recheckKeys = Left ("Unexpected alias key: " <> decodeLenient k)
                    | S.member k seen = Left ("Duplicate alias key: " <> decodeLenient k)
                    | M.lookup k rowsByKey /= Just v = Left ("Alias outpath mismatch for: " <> decodeLenient k)
                    | otherwise = Right (S.insert k seen)
               in case foldM checkSeen S.empty kvs of
                    Left err -> pure (Left err)
                    Right seen -> pure (Right (S.difference recheckKeys seen))

-- | Merge chunk outputs and reconcile cross-chunk outpath collisions.
mergeAndReconcile ::
  FilePath ->
  FilePath ->
  FilePath ->
  FilePath ->
  [(Int, BS.ByteString)] ->
  Maybe (Set Int, Set BS.ByteString) ->
  IO (Either Text (BS.ByteString, Set BS.ByteString))
mergeAndReconcile aliasesNixFile outpathsNixFile repoDir workDir chunkOutputs mIncCtx = do
  case buildMaps chunkOutputs of
    Left err -> pure (Left err)
    Right (rowsByKey, groupsByVal) -> do
      let (recheckKeys, cleanDiscard) = selectAliasRecheck groupsByVal mIncCtx
      eAliasDiscard <- runAliasReconciliation aliasesNixFile outpathsNixFile repoDir workDir rowsByKey recheckKeys
      case eAliasDiscard of
        Left err -> pure (Left err)
        Right aliasDiscard -> do
          let totalDiscard = S.union cleanDiscard aliasDiscard
              finalLines =
                [ k <> "  " <> v
                | (k, v) <- M.toAscList rowsByKey,
                  S.notMember k totalDiscard
                ]
              mergedBS =
                if null finalLines
                  then BS.empty
                  else BS.intercalate "\n" finalLines <> "\n"
          pure (Right (mergedBS, totalDiscard))
  where
    buildMaps outputs = foldM addChunk (M.empty, M.empty) outputs
    addChunk (!rowsAcc, !groupsAcc) (cIdx, rawOut) = do
      kvs <- extractKeyVals rawOut
      foldM
        ( \(!r, !g) (k, v) ->
            if M.member k r
              then Left ("Duplicate attrpath across chunks: " <> decodeLenient k)
              else Right (M.insert k v r, M.insertWith (++) v [(cIdx, k)] g)
        )
        (rowsAcc, groupsAcc)
        kvs

    selectAliasRecheck groupsByVal Nothing =
      -- Full baseline reconciliation: check every cross-chunk collision group.
      let recheck =
            M.foldl'
              ( \acc members ->
                  let distinctChunks = IS.fromList (map fst members)
                   in if IS.size distinctChunks > 1
                        then foldl' (\s (_, k) -> S.insert k s) acc members
                        else acc
              )
              S.empty
              groupsByVal
       in (recheck, S.empty)
    selectAliasRecheck groupsByVal (Just (dirtySet, baseDiscarded)) =
      -- Incremental reconciliation:
      -- Recheck any cross-chunk group touching >=1 dirty chunk OR containing any previously
      -- discarded alias (preserving 3-way pointer-sharing soundness if a winner moved away).
      let recheck =
            M.foldl'
              ( \acc members ->
                  let distinctChunks = IS.fromList (map fst members)
                   in if IS.size distinctChunks > 1
                        && ( any ((`S.member` dirtySet) . fst) members
                               || any ((`S.member` baseDiscarded) . snd) members
                           )
                        then foldl' (\s (_, k) -> S.insert k s) acc members
                        else acc
              )
              S.empty
              groupsByVal
       in (recheck, S.empty)

-- | Query Nix for top-level and sub-set attrNames to dynamically partition chunks.
discoverChunkPlan ::
  IncrementalConfig ->
  FilePath ->
  FilePath ->
  FilePath ->
  IO (Either Text (Int, [ChunkSpec]))
discoverChunkPlan cfg planNixFile outpathsNixFile _repoDir = do
  envVars <- mkChildEnv []
  let pc =
        setEnv envVars $
          proc
            nixInstantiateExe
            [ "--eval",
              "--strict",
              "--json",
              "--arg",
              "path",
              "./.",
              "--arg",
              "outpathsNix",
              outpathsNixFile,
              planNixFile
            ]
  eRes <- try @SomeException (readProcess pc)
  case eRes of
    Left ex -> pure (Left ("nix-instantiate plan failed: " <> tshow ex))
    Right (ExitFailure n, _, errL) ->
      pure (Left ("nix-instantiate plan exited " <> tshow n <> ": " <> T.takeEnd 500 (bytestringToText errL)))
    Right (ExitSuccess, outL, _) ->
      case eitherDecodeStrict' (BSL.toStrict outL) of
        Left err -> pure (Left ("Failed to decode plan JSON: " <> T.pack err))
        Right (PlanResponse tops subs) ->
          pure (Right (length tops, buildChunkPlan cfg tops subs))

indexDirPath :: FilePath -> FilePath -> Text -> FilePath
indexDirPath cacheDir root rev = cacheDir </> (T.unpack (scopedRev root rev) <> ".inc-index")

plainCachePath :: FilePath -> Text -> FilePath
plainCachePath cacheDir rev = cacheDir </> ("inc-v3-" <> T.unpack rev)

digest :: BS.ByteString -> Text
digest = TE.decodeUtf8 . hex . SHA256.hash

-- Scope the flat cache to this checkout. A Nix derivation can include its
-- absolute path. Keep the checksum and payload in a single atomic file.
writeBaseline :: FilePath -> BS.ByteString -> IO ()
writeBaseline target paths =
  writeFileAtomicBS target (TE.encodeUtf8 (digest paths) <> "\n" <> paths)

assertCleanBaseline :: Text -> ExceptT Text IO ()
assertCleanBaseline rev = do
  headRev <- Git.headRev
  changes <- Git.diffRawZ rev
  others <- Git.untrackedFilesZ
  unless (headRev == rev && BS.null changes && BS.null others) $
    throwE "Cannot build or reuse a revision cache from a dirty checkout"

lockFilePath :: FilePath -> Text -> FilePath
lockFilePath cacheDir rev = cacheDir </> (T.unpack rev <> ".lock")

-- | Load and integrity-check an on-disk incremental index for baseRev.
loadIncrementalIndex :: FilePath -> Text -> IO (Either Text InvertedIndex)
loadIncrementalIndex cacheDir baseRev = do
  root <- getCurrentDirectory
  let dir = indexDirPath cacheDir root baseRev
      manifestPath = dir </> "manifest.json"
      depsPath = dir </> "deps.json.gz"
      readyPath = dir </> "COMPLETE"
  hasReady <- doesFileExist readyPath
  if not hasReady
    then pure (Left "incremental index not present")
    else do
      eResult <- try @SomeException $ do
        manifestBS <- BS.readFile manifestPath
        marker <- BS.readFile readyPath
        depsRaw <- BS.readFile depsPath
        unless (marker == TE.encodeUtf8 (digest (manifestBS <> depsRaw))) $ fail "Invalid incremental index checksum"
        case eitherDecodeStrict' manifestBS of
          Left err -> pure (Left ("corrupt manifest.json: " <> T.pack err))
          Right manifest
            | imSchemaVersion manifest /= indexSchemaVersion ->
                pure (Left "incremental index schema version mismatch")
            | imRoot manifest /= root -> pure (Left "index belongs to another checkout")
            | imBaseRev manifest /= baseRev ->
                pure (Left "incremental index rev mismatch")
            | imExprHash manifest /= exprBundleHash ->
                pure (Left "incremental index expression hash mismatch")
            | null (imChunks manifest) ->
                pure (Left "incremental index has no chunks")
            | otherwise -> do
                allChunksExist <-
                  and
                    <$> mapM
                      (\c -> doesFileExist (dir </> "chunks" </> (T.unpack (csId c) <> ".out")))
                      (imChunks manifest)
                if not allChunksExist
                  then pure (Left "incremental index missing chunk output file(s)")
                  else do
                    let depsBS = BSL.toStrict (GZip.decompress (BSL.fromStrict depsRaw))
                    case eitherDecodeStrict' depsBS of
                      Left err -> pure (Left ("corrupt deps.json.gz: " <> T.pack err))
                      Right deps -> pure (Right (InvertedIndex manifest deps))
      case eResult of
        Left ex -> pure (Left ("failed reading incremental index: " <> tshow ex))
        Right r -> pure r

-- | Build the traced baseline chunk index atomically and write both .inc-index/ and plain cache.
buildAndPersistIndex ::
  IncrementalConfig ->
  FilePath ->
  FilePath ->
  FilePath ->
  FilePath ->
  FilePath ->
  FilePath ->
  Text ->
  [ChunkSpec] ->
  IO (Either Text BS.ByteString)
buildAndPersistIndex cfg cacheDir outpathsNixFile chunkNixFile aliasesNixFile repoDir straceExe rev chunks = do
  pid <- getProcessID
  let finalDir = indexDirPath cacheDir repoDir rev
      tmpDir = cacheDir </> (T.unpack rev <> ".inc-index.tmp." <> show pid)
      chunksDir = tmpDir </> "chunks"
  bracket
    ( do
        removeDirectoryRecursive tmpDir `catch` (\(_ :: SomeException) -> pure ())
        createDirectoryIfMissing True chunksDir
        pure tmpDir
    )
    (\d -> removeDirectoryRecursive d `catch` (\(_ :: SomeException) -> pure ()))
    $ \_ -> do
      let indexedChunks = zip [0 :: Int ..] chunks
          -- Schedule top_range first, then sub_range, then top_names for good 2-worker balance.
          priority c = case csKind c of
            ChunkTopRange -> 0 :: Int
            ChunkSubRange -> 1
            ChunkTopNames -> 2
          ordered = sortOn (priority . snd) indexedChunks
      putStrLn $
        "[outpaths] building "
          <> show (length chunks)
          <> "-chunk traced baseline index for "
          <> T.unpack rev
      withSystemTempDirectory "nixpkgs-update-base-eval" $ \workDir -> do
        eRuns <-
          runBoundedFailFast (icMaxWorkers cfg) $
            map
              ( \(idx, spec) -> do
                  r <- runChunk chunkNixFile outpathsNixFile repoDir (Just straceExe) spec workDir
                  pure (fmap (\res -> (idx, spec, res)) r)
              )
              ordered
        case eRuns of
          Left err -> pure (Left err)
          Right results -> do
            let sortedRes = sortOn (\(idx, _, _) -> idx) results
            forM_ sortedRes $ \(_, spec, (outBS, _, _)) ->
              BS.writeFile (chunksDir </> (T.unpack (csId spec) <> ".out")) outBS
            let chunkOutputs = [(idx, outBS) | (idx, _, (outBS, _, _)) <- sortedRes]
            eMerged <- mergeAndReconcile aliasesNixFile outpathsNixFile repoDir workDir chunkOutputs Nothing
            case eMerged of
              Left err -> pure (Left err)
              Right (mergedBS, discardedSet) -> do
                let metas =
                      [ ChunkMeta
                          { cmId = csId spec,
                            cmRows = length (filter (not . BS.null) (BS8.lines outBS)),
                            cmWallMs = wallMs,
                            cmAlwaysDirty = csAlwaysDirty spec,
                            cmTraced = csTrace spec,
                            cmDigest = digest outBS
                          }
                      | (_, spec, (outBS, _, wallMs)) <- sortedRes
                      ]
                    depsTable = buildInvertedDepTables [(idx, deps) | (idx, _, (_, deps, _)) <- sortedRes]
                    manifest =
                      IndexManifest
                        { imSchemaVersion = indexSchemaVersion,
                          imBaseRev = rev,
                          imRoot = repoDir,
                          imExprHash = exprBundleHash,
                          imChunks = chunks,
                          imChunkMetas = metas,
                          imDiscardedAliases = sort (map decodeLenient (S.toList discardedSet))
                        }
                let manifestBS = BSL.toStrict (encode manifest)
                    depsBS = BSL.toStrict (GZip.compress (encode depsTable))
                BS.writeFile (tmpDir </> "manifest.json") manifestBS
                BS.writeFile (tmpDir </> "deps.json.gz") depsBS
                BS.writeFile (tmpDir </> "COMPLETE") (TE.encodeUtf8 (digest (manifestBS <> depsBS)))
                clean <- runExceptT (assertCleanBaseline rev)
                either (fail . T.unpack) pure clean
                removeDirectoryRecursive finalDir `catch` (\(_ :: SomeException) -> pure ())
                renameDirectory tmpDir finalDir
                writeBaseline (plainCachePath cacheDir (scopedRev repoDir rev)) mergedBS
                putStrLn $
                  "[outpaths] incremental baseline index ready ("
                    <> show (M.size (dtFileToChunks depsTable))
                    <> " files, "
                    <> show (M.size (dtDirToChunks depsTable))
                    <> " dirs)"
                pure (Right mergedBS)

buildInvertedDepTables :: [(Int, ChunkDeps)] -> DepTables
buildInvertedDepTables chunkDeps =
  DepTables
    { dtFileToChunks = invert cdContentOpens,
      dtDirToChunks = invert cdDirReads,
      dtStatMissingToChunks = invert cdStatMissing,
      dtStatOnlyExistingToChunks = invert cdStatOnlyExisting,
      dtSymlinkToChunks = invert cdSymlinkReads
    }
  where
    invert proj =
      M.map (IS.toAscList) $
        foldl'
          ( \acc (idx, deps) ->
              S.foldl' (\m path -> M.insertWith IS.union path (IS.singleton idx) m) acc (proj deps)
          )
          M.empty
          chunkDeps

scopedRev :: FilePath -> Text -> Text
scopedRev root rev = rev <> "-" <> digest (TE.encodeUtf8 (T.pack root))

-- | Unsplit single-process nix-env evaluation. Keep diagnostics out of the inventory.
outPathBS :: (MonadIO m) => ExceptT Text m BS.ByteString
outPathBS = do
  cacheDir <- liftIO Utils.outpathCacheDir
  (outpathFile, _, _, _) <- liftIO $ writeNixSupportFiles cacheDir
  liftIO $ putStrLn "[outpaths] eval start"
  envVars <- liftIO $ mkChildEnv []
  (result, diagnostics) <-
    tryIOTextET $
      readProcess_ $
        setEnv envVars $
          proc
            nixEnvExe
            [ "-f",
              outpathFile,
              "-qaP",
              "--no-name",
              "--out-path",
              "--arg",
              "path",
              "./.",
              "--arg",
              "checkMeta",
              "true",
              "--show-trace"
            ]
  liftIO $ BSL.hPut stderr diagnostics
  when (BSL.null result) $ throwE "Empty outpath inventory"
  liftIO $ putStrLn "[outpaths] eval end"
  pure (BSL.toStrict result)

-- | Read optional env overrides for incremental thresholds (used in testing/tuning).
effectiveConfig :: IncrementalConfig -> IO IncrementalConfig
effectiveConfig cfg = do
  mMin <- lookupEnv "NIXPKGS_UPDATE_INC_MIN_ATTRS"
  mWorkers <- lookupEnv "NIXPKGS_UPDATE_INC_WORKERS"
  mDisable <- lookupEnv "NIXPKGS_UPDATE_DISABLE_INCREMENTAL"
  let cfg1 = case mMin >>= readMaybeInt of
        Just n -> cfg {icMinTopLevelAttrs = n}
        Nothing -> cfg
      cfg2 = case mWorkers >>= readMaybeInt of
        Just n | n >= 1 -> cfg1 {icMaxWorkers = n}
        _ -> cfg1
      cfg3 = case mDisable of
        Just "1" -> cfg2 {icMinTopLevelAttrs = maxBound}
        Just "true" -> cfg2 {icMinTopLevelAttrs = maxBound}
        _ -> cfg2
  pure cfg3
  where
    readMaybeInt s =
      case reads s of
        [(n, "")] -> Just n
        _ -> Nothing

-- | Evaluate (or load cached) outpath set for HEAD, building the incremental index when eligible.
currentOutpathSet :: (MonadIO m) => ExceptT Text m (Set ResultLine)
currentOutpathSet = currentOutpathSetWithConfig defaultIncrementalConfig

currentOutpathSetWithConfig :: (MonadIO m) => IncrementalConfig -> ExceptT Text m (Set ResultLine)
currentOutpathSetWithConfig rawCfg = do
  cfg <- liftIO $ effectiveConfig rawCfg
  rev <- Git.headRev
  cacheDir <- liftIO Utils.outpathCacheDir
  ExceptT $ liftIO $ runExceptT (assertCleanBaseline rev)
  root <- liftIO getCurrentDirectory
  let key = scopedRev root rev <> if icMinTopLevelAttrs cfg == maxBound then "-full" else ""
      cacheFile = plainCachePath cacheDir key
  mayCached <- liftIO $ lookupOutPathByRevBS cacheDir key
  opBS <- case mayCached of
    Just paths -> pure paths
    Nothing -> do
      -- Serialize baseline build per commit across workers via singleflight file lock.
      res <- liftIO $ withFileLock (lockFilePath cacheDir rev) $ do
        mayCached2 <- lookupOutPathByRevBS cacheDir key
        case mayCached2 of
          Just paths -> pure (Right paths)
          Nothing -> runExceptT (buildBaselineUnderLock cfg cacheDir cacheFile rev)
      hoistEither res
  parseResultsBS opBS & hoistEither

buildBaselineUnderLock ::
  IncrementalConfig ->
  FilePath ->
  FilePath ->
  Text ->
  ExceptT Text IO BS.ByteString
buildBaselineUnderLock cfg cacheDir cacheFile rev = do
  repoDir <- liftIO getCurrentDirectory
  (outpathFile, planFile, chunkFile, aliasesFile) <- liftIO $ writeNixSupportFiles cacheDir
  mStrace <- if icMinTopLevelAttrs cfg == maxBound then pure Nothing else liftIO $ probeStrace cfg
  inGit <- liftIO Git.isGitRepo
  case (mStrace, inGit) of
    (Just straceExe, True) -> do
      ePlan <- liftIO $ discoverChunkPlan cfg planFile outpathFile repoDir
      case ePlan of
        Right (topCount, chunks)
          | topCount >= icMinTopLevelAttrs cfg && length chunks >= 2 -> do
              eBuilt <- liftIO $ buildAndPersistIndex cfg cacheDir outpathFile chunkFile aliasesFile repoDir straceExe rev chunks
              case eBuilt of
                Right bs -> pure bs
                Left err -> do
                  -- Check whether this was a real Nix eval failure (propagate!) vs tracing setup failure.
                  if "Received ExitFailure" `T.isInfixOf` err
                    then throwE err
                    else do
                      liftIO $ putStrLn $ "[outpaths] incremental index build fell back to full eval: " <> T.unpack err
                      fallbackFullBaseline cacheFile
        Right _ -> fallbackFullBaseline cacheFile
        Left err -> do
          liftIO $ putStrLn $ "[outpaths] chunk discovery fell back to full eval: " <> T.unpack err
          fallbackFullBaseline cacheFile
    _ -> fallbackFullBaseline cacheFile
  where
    fallbackFullBaseline target = do
      paths <- outPathBS
      assertCleanBaseline rev
      liftIO $ writeBaseline target paths
      pure paths

-- | Evaluate the current (edited) working tree, using incremental dirty-chunk eval against HEAD if indexed.
currentOutpathSetUncached :: (MonadIO m) => ExceptT Text m (Set ResultLine)
currentOutpathSetUncached = do
  eRev <- lift $ runExceptT Git.headRev
  case eRev of
    Right rev -> currentOutpathSetSince rev
    Left _ -> do
      opBS <- outPathBS
      parseResultsBS opBS & hoistEither

-- | Evaluate the current (edited) working tree incrementally relative to baseRev when indexed,
-- falling back cleanly to unsplit full eval whenever incremental preconditions are not met.
currentOutpathSetSince :: (MonadIO m) => Text -> ExceptT Text m (Set ResultLine)
currentOutpathSetSince = currentOutpathSetSinceWithConfig defaultIncrementalConfig

currentOutpathSetSinceWithConfig :: (MonadIO m) => IncrementalConfig -> Text -> ExceptT Text m (Set ResultLine)
currentOutpathSetSinceWithConfig rawCfg baseRev = do
  cfg <- liftIO $ effectiveConfig rawCfg
  cacheDir <- liftIO Utils.outpathCacheDir
  eIdx <-
    if icMinTopLevelAttrs cfg == maxBound
      then pure (Left "incremental evaluation disabled")
      else liftIO $ loadIncrementalIndex cacheDir baseRev
  case eIdx of
    Left _ -> fullEval
    Right idx -> do
      inGit <- liftIO Git.isGitRepo
      if not inGit
        then fullEval
        else do
          eDiffRaw <- lift $ runExceptT (Git.diffRawZ baseRev)
          eUntracked <- lift $ runExceptT Git.untrackedFilesZ
          case (eDiffRaw, eUntracked) of
            (Right _, Right untrackedRaw) | "/\0" `BS.isInfixOf` untrackedRaw -> fullEval
            (Right diffRaw, Right untrackedRaw) ->
              case parseGitDiffRawZ diffRaw of
                Left reason -> do
                  liftIO $ putStrLn $ "[outpaths] incremental fallback (" <> T.unpack reason <> ")"
                  fullEval
                Right trackedChanges -> do
                  let untrackedChanges = parseGitUntrackedZ untrackedRaw
                      allChanges = trackedChanges ++ untrackedChanges
                  repoDir <- liftIO getCurrentDirectory
                  dirtySet <-
                    liftIO $
                      computeDirtyChunks
                        (Git.objectExistsAtRev baseRev)
                        (\rel -> doesDirectoryExist (repoDir </> T.unpack rel))
                        idx
                        allChanges
                  if shouldFallbackToFull cfg idx dirtySet
                    then do
                      liftIO $
                        putStrLn $
                          "[outpaths] incremental fallback: "
                            <> show (S.size dirtySet)
                            <> "/"
                            <> show (length (imChunks (iiManifest idx)))
                            <> " dirty chunks exceeds threshold"
                      fullEval
                    else runIncrementalEdited cfg cacheDir repoDir baseRev idx dirtySet
            _ -> fullEval
  where
    fullEval = do
      opBS <- outPathBS
      parseResultsBS opBS & hoistEither

runIncrementalEdited ::
  (MonadIO m) =>
  IncrementalConfig ->
  FilePath ->
  FilePath ->
  Text ->
  InvertedIndex ->
  Set Int ->
  ExceptT Text m (Set ResultLine)
runIncrementalEdited cfg cacheDir repoDir baseRev idx dirtySet = do
  (outpathFile, _, chunkFile, aliasesFile) <- liftIO $ writeNixSupportFiles cacheDir
  let manifest = iiManifest idx
      chunks = imChunks manifest
      metaById = M.fromList [(cmId m, m) | m <- imChunkMetas manifest]
      dirtySpecs =
        sortOn
          (Down . maybe 1 cmWallMs . (`M.lookup` metaById) . csId . snd)
          [(i, c) | (i, c) <- zip [0 :: Int ..] chunks, S.member i dirtySet]
  liftIO $
    putStrLn $
      "[outpaths] incremental eval start ("
        <> show (length dirtySpecs)
        <> "/"
        <> show (length chunks)
        <> " dirty chunks)"
  eMerged <- liftIO $ withSystemTempDirectory "nixpkgs-update-inc-eval" $ \workDir -> do
    -- Run ONLY dirty chunks, UNTRACED, with bounded parallelism and fail-fast error propagation!
    eDirtyRuns <-
      runBoundedFailFast (icMaxWorkers cfg) $
        map
          ( \(cIdx, spec) -> do
              r <- runChunk chunkFile outpathFile repoDir Nothing spec workDir
              pure (fmap (\(outBS, _, _) -> (cIdx, outBS)) r)
          )
          dirtySpecs
    case eDirtyRuns of
      Left err -> pure (Left (True, err)) -- True = real Nix eval failure; propagate!
      Right dirtyOutputs -> do
        let dirtyMap = M.fromList dirtyOutputs
            baseChunksDir = indexDirPath cacheDir repoDir baseRev </> "chunks"
        eAllOutputs <-
          try @SomeException $
            forM (zip [0 :: Int ..] chunks) $ \(cIdx, spec) ->
              case M.lookup cIdx dirtyMap of
                Just bs -> pure (cIdx, bs)
                Nothing -> do
                  bs <- BS.readFile (baseChunksDir </> (T.unpack (csId spec) <> ".out"))
                  unless ((cmDigest <$> M.lookup (csId spec) metaById) == Just (digest bs)) $
                    fail "Invalid clean chunk checksum"
                  pure (cIdx, bs)
        case eAllOutputs of
          Left ex -> pure (Left (False, "failed reading clean base chunk: " <> tshow ex))
          Right allOutputs -> do
            let baseDiscardedBS = S.fromList (map TE.encodeUtf8 (imDiscardedAliases manifest))
            eRec <-
              mergeAndReconcile
                aliasesFile
                outpathFile
                repoDir
                workDir
                allOutputs
                (Just (dirtySet, baseDiscardedBS))
            case eRec of
              Left err -> pure (Left (False, err))
              Right (mergedBS, _) -> pure (Right mergedBS)
  liftIO $ putStrLn "[outpaths] incremental eval end"
  case eMerged of
    Right mergedBS -> parseResultsBS mergedBS & hoistEither
    Left (True, err) -> throwE err
    Left (False, err) -> do
      liftIO $ putStrLn $ "[outpaths] incremental merge fallback to full eval: " <> T.unpack err
      opBS <- outPathBS
      parseResultsBS opBS & hoistEither

lookupOutPathByRevBS :: FilePath -> Text -> IO (Maybe BS.ByteString)
lookupOutPathByRevBS dir rev = do
  let file = plainCachePath dir rev
  fileExists <- F.fileExist file
  if fileExists
    then do
      raw <- BS.readFile file
      let (expected, rest) = BS.break (== 10) raw
          paths = BS.drop 1 rest
      pure $ if BS.null paths || expected /= TE.encodeUtf8 (digest paths) then Nothing else Just paths
    else pure Nothing

dummyOutpathSetBefore :: Text -> Set ResultLine
dummyOutpathSetBefore attrPath = S.singleton (ResultLine attrPath "x86-64" (V.singleton (Outpath (Just "attrPath") "fakepath")))

dummyOutpathSetAfter :: Text -> Set ResultLine
dummyOutpathSetAfter attrPath = S.singleton (ResultLine attrPath "x86-64" (V.singleton (Outpath (Just "attrPath") "fakepath-edited")))

packageRebuilds :: Set ResultLine -> Vector Text
packageRebuilds = S.toList >>> fmap package >>> sort >>> V.fromList >>> V.uniq

numPackageRebuilds :: Set ResultLine -> Int
numPackageRebuilds diff = V.length $ packageRebuilds diff

outpathReport :: Set ResultLine -> Text
outpathReport diff =
  let pkg = tshow $ V.length $ packageRebuilds diff
      firstFifty = T.unlines $ V.toList $ V.take 50 $ packageRebuilds diff
      numPaths = tshow $ S.size diff
   in [interpolate|
        $numPaths total rebuild path(s)

        $pkg package rebuild(s)

        First fifty rebuilds by attrpath
        $firstFifty
      |]
