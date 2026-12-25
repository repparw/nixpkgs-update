{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE InterruptibleFFI #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Outpaths
  ( currentOutpathSet,
    currentOutpathBytes,
    currentOutpathSetUncached,
    ResultLine,
    dummyOutpathSetBefore,
    dummyOutpathSetAfter,
    packageRebuilds,
    numPackageRebuilds,
    outpathReport,
    parseResultsBS,
    lookupOutPathByRev,
    lookupOutPathByRevBS,
    cachedOutpathBytesWith,
    writeFileAtomic,
    withFileLock,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, withMVarMasked)
import qualified Control.Exception as E
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Encoding.Error as T
import qualified Data.Vector as V
import Data.Word (Word8)
import Foreign.C.Error (throwErrnoIfMinus1Retry_)
import Foreign.C.Types (CInt (..))
import qualified Git
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude
import qualified System.Directory
import System.Environment (getEnvironment)
import System.IO (hClose, openBinaryTempFile, stderr)
import System.IO.Error (isDoesNotExistError)
import System.IO.Unsafe (unsafePerformIO)
import qualified System.Posix.Files as F
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, openFd)
import System.Posix.Process (getProcessID)
import System.Posix.Types (Fd (..))
import Text.Parsec (parse)
import Text.Parser.Char
import Text.Parser.Combinators
import Text.Printf (printf)
import qualified Utils

foreign import ccall interruptible "sys/file.h flock"
  c_flock :: CInt -> CInt -> IO CInt

-- POSIX/BSD/Linux/Darwin flock(2) LOCK_EX constant.
lockEx :: CInt
lockEx = 2

{-# NOINLINE localLocksVar #-}
localLocksVar :: MVar (Map.Map FilePath (Int, MVar ()))
localLocksVar = unsafePerformIO (newMVar Map.empty)

-- Serialize concurrent threads within the same process before entering a
-- blocking flock(2) call so non-threaded RTS green threads cannot deadlock.
withLocalLock :: FilePath -> IO a -> IO a
withLocalLock lockPath action =
  E.mask \restore -> do
    lockMVar <- modifyMVar localLocksVar \locks ->
      case Map.lookup lockPath locks of
        Just (waiters, mv) ->
          let !waiters' = waiters + 1
           in pure (Map.insert lockPath (waiters', mv) locks, mv)
        Nothing -> do
          mv <- newMVar ()
          pure (Map.insert lockPath (1, mv) locks, mv)
    let releaseRef = modifyMVar_ localLocksVar \locks ->
          pure $ case Map.lookup lockPath locks of
            Just (waiters, mv)
              | waiters > 1 -> Map.insert lockPath (waiters - 1, mv) locks
            _ -> Map.delete lockPath locks
    ( withMVarMasked lockMVar \_ ->
        restore action
      )
      `E.finally` releaseRef

-- Acquire an exclusive cross-process POSIX flock on lockPath.
-- The lock file is intentionally never unlinked to avoid the unlink-and-recreate
-- inode race between concurrent workers.
withFileLock :: FilePath -> IO a -> IO a
withFileLock lockPath action =
  withLocalLock lockPath $
    E.bracket
      ( openFd
          lockPath
          ReadWrite
          defaultFileFlags {creat = Just 0o644, cloexec = True}
      )
      closeFd
      \(Fd fd) -> do
        throwErrnoIfMinus1Retry_ "flock" (c_flock fd lockEx)
        action

-- Write bytes to a unique temp file in dir and atomically rename over targetName.
-- Cleans up the temp file on any error or async exception.
writeFileAtomic :: FilePath -> FilePath -> BS.ByteString -> IO ()
writeFileAtomic dir targetName contents = do
  pid <- getProcessID
  let targetPath = dir </> targetName
      prefix = targetName <> ".tmp." <> show pid <> "."
  E.mask \restore -> do
    (tmpPath, handle) <- openBinaryTempFile dir prefix
    let cleanup = do
          hClose handle `E.catch` \(_ :: IOError) -> pure ()
          System.Directory.removeFile tmpPath `E.catch` \e ->
            if isDoesNotExistError e then pure () else E.throwIO e
    restore
      ( do
          BS.hPut handle contents
          hClose handle
          F.rename tmpPath targetPath
      )
      `E.onException` cleanup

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

normalizeProcessOutput :: BSL.ByteString -> BS.ByteString
normalizeProcessOutput rawL =
  let raw = BSL.toStrict rawL
   in if BS.all (< 0x80) raw
        then raw
        else T.encodeUtf8 (T.decodeUtf8With T.lenientDecode raw)

outPathAt :: (MonadIO m) => FilePath -> ExceptT Text m BS.ByteString
outPathAt sourceDir = do
  cacheDir <- liftIO Utils.outpathCacheDir
  let outpathFile = cacheDir </> "outpaths.nix"
  liftIO $ writeFileAtomic cacheDir "outpaths.nix" (T.encodeUtf8 outPathsExpr)
  liftIO $ putStrLn "[outpaths] eval start"
  config <- liftIO $ do
    env <- getEnvironment
    let nixPath = "nixpkgs=" <> sourceDir
        env' = ("NIX_PATH", nixPath) : filter ((/= "NIX_PATH") . fst) env
    pure $
      setEnv env' $
        setWorkingDir sourceDir $
          proc
            (Tools.nix <> "-env")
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
  -- Diagnostics may contain checkout-specific paths. Only stdout is an inventory.
  (output, diagnostics) <- tryIOTextET $ readProcess_ config
  liftIO $ BSL.hPut stderr diagnostics
  let result = normalizeProcessOutput output
  when (BS.null result) $ throwError "nix-env returned an empty outpath inventory"
  liftIO $ putStrLn "[outpaths] eval end"
  pure result

outPath :: (MonadIO m) => ExceptT Text m BS.ByteString
outPath = liftIO System.Directory.getCurrentDirectory >>= outPathAt

data Outpath = Outpath
  { mayName :: Maybe Text,
    storePath :: Text
  }
  deriving (Eq, Ord, Show)

data ResultLine
  = FastResultLine !BS.ByteString !BS.ByteString
  | SlowResultLine !Text !Text !(Vector Outpath)
  deriving (Eq, Ord, Show)

emptyResultLine :: ResultLine
emptyResultLine = SlowResultLine "" "" (V.singleton (Outpath Nothing ""))

package :: ResultLine -> Text
package (FastResultLine attrArch _) =
  let (prefix, _) = BS.breakEnd (== 46) attrArch
   in if BS.null prefix
        then ""
        else T.decodeUtf8With T.lenientDecode (BS.init prefix)
package (SlowResultLine pkg _ _) = pkg

-- Older entries may contain locale-encoded text, diagnostics or paths from
-- the caller's checkout. They cannot safely be reused for this evaluation.
cacheName :: Text -> FilePath
cacheName rev = "utf8-v3-" <> T.unpack rev

-- Singleflight cached outpath retrieval: lock-free read on warm hit,
-- exclusive flock + double-checked lookup + atomic temp+rename on cold miss.
cachedOutpathBytesWith ::
  Text ->
  ExceptT Text IO BS.ByteString ->
  ExceptT Text IO BS.ByteString
cachedOutpathBytesWith rev compute = do
  mayOp <- lift $ lookupOutPathByRevBS rev
  case mayOp of
    Just paths -> pure paths
    Nothing -> do
      dir <- Utils.outpathCacheDir
      let lockPath = dir </> (T.unpack rev <> ".lock")
      res <- liftIO $ withFileLock lockPath $ runExceptT do
        cachedAfterLock <- lift $ lookupOutPathByRevBS rev
        case cachedAfterLock of
          Just paths -> pure paths
          Nothing -> do
            paths <- compute
            liftIO $ writeFileAtomic dir (cacheName rev) paths
            pure paths
      hoistEither res

-- Example query result line:
-- testInput :: Text
-- testInput =
--   "haskellPackages.amazonka-dynamodb-streams.x86_64-linux                        doc=/nix/store/m4rpsc9nx0qcflh9ni6qdlg6hbkwpicc-amazonka-dynamodb-streams-1.6.0-doc;/nix/store/rvd4zydr22a7j5kgnmg5x6695c7bgqbk-amazonka-dynamodb-streams-1.6.0\nhaskellPackages.agum.x86_64-darwin                                            doc=/nix/store/n526rc0pa5h0krdzsdni5agcpvcd3cb9-agum-2.7-doc;/nix/store/s59r75svbjm724q5iaprq4mln5k6wcr9-agum-2.7"
-- Nix can observe the absolute path. A different worktree at the same
-- revision can legitimately have different derivations. Evaluate cold
-- baselines in-place before any edits and retain the exact bytes for later.
currentOutpathBytes :: (MonadIO m) => ExceptT Text m BS.ByteString
currentOutpathBytes = do
  repo <- liftIO System.Directory.getCurrentDirectory
  rev <- Git.headRev
  Git.assertCleanWorktree
  let scope = T.pack $ concatMap (printf "%02x") $ BS.unpack $ SHA256.hash $ T.encodeUtf8 $ T.pack repo
  ExceptT $ liftIO $ runExceptT $ cachedOutpathBytesWith (rev <> "-" <> scope) do
    bytes <- outPathAt repo
    Git.assertCleanWorktree
    after <- Git.headRev
    unless (after == rev) $ throwE "HEAD changed during baseline evaluation"
    pure bytes

currentOutpathSet :: (MonadIO m) => ExceptT Text m (Set ResultLine)
currentOutpathSet = currentOutpathBytes >>= hoistEither . parseResultsBS

currentOutpathSetUncached :: (MonadIO m) => ExceptT Text m (Set ResultLine)
currentOutpathSetUncached = do
  op <- outPath
  parseResultsBS op & hoistEither

lookupOutPathByRevBS :: (MonadIO m) => Text -> m (Maybe BS.ByteString)
lookupOutPathByRevBS rev = do
  dir <- Utils.outpathCacheDir
  let file = dir </> (cacheName rev)
  mRaw <-
    liftIO $
      (Just <$> BS.readFile file)
        `E.catch` \e ->
          if isDoesNotExistError e
            then pure Nothing
            else E.throwIO e
  case mRaw of
    Nothing -> pure Nothing
    Just raw
      | BS.null raw || not (BS.isValidUtf8 raw) -> pure Nothing
      | otherwise -> pure (Just raw)

lookupOutPathByRev :: (MonadIO m) => Text -> m (Maybe Text)
lookupOutPathByRev rev =
  fmap (T.decodeUtf8With T.lenientDecode) <$> lookupOutPathByRevBS rev

dummyOutpathSetBefore :: Text -> Set ResultLine
dummyOutpathSetBefore attrPath = S.singleton (canonicalizeResultLine attrPath "x86-64" (V.singleton (Outpath (Just "attrPath") "fakepath")))

dummyOutpathSetAfter :: Text -> Set ResultLine
dummyOutpathSetAfter attrPath = S.singleton (canonicalizeResultLine attrPath "x86-64" (V.singleton (Outpath (Just "attrPath") "fakepath-edited")))

isPrintableAsciiByte :: Word8 -> Bool
isPrintableAsciiByte b = b >= 32 && b < 127

isNonSpaceAsciiByte :: Word8 -> Bool
isNonSpaceAsciiByte b = b > 32 && b < 127

isCanonicalAttrArch :: BS.ByteString -> Bool
isCanonicalAttrArch attrArch =
  not (BS.null attrArch)
    && BS.head attrArch /= 46
    && BS.last attrArch /= 46
    && BS.all isNonSpaceAsciiByte attrArch
    && case BS.elemIndexEnd 46 attrArch of
      Nothing -> True
      Just idx -> idx > 0 && BS.index attrArch (idx - 1) /= 46

parseLineBS :: BS.ByteString -> Maybe ResultLine
parseLineBS line
  | BS.null line = Nothing
  | otherwise =
      let (attrArch, rest) = BS.break (== 32) line
       in if BS.null rest || not (isCanonicalAttrArch attrArch)
            then Nothing
            else
              let rawOutpaths = BS.dropWhile (== 32) rest
               in if BS.null rawOutpaths || not (BS.all isPrintableAsciiByte rawOutpaths)
                    then Nothing
                    else Just $! FastResultLine attrArch rawOutpaths

parseCanonicalTable :: BS.ByteString -> Maybe (Set ResultLine)
parseCanonicalTable bs =
  let hasTrailingNewline = BS.last bs == 10
      body = if hasTrailingNewline then BS.init bs else bs
   in if BS.null body
        then Nothing
        else do
          baseSet <- go body S.empty
          pure $
            if hasTrailingNewline
              then S.insert emptyResultLine baseSet
              else baseSet
  where
    go remaining acc =
      case BS.elemIndex 10 remaining of
        Nothing -> do
          line <- parseLineBS remaining
          pure $! S.insert line acc
        Just idx -> do
          line <- parseLineBS (BS.take idx remaining)
          let !acc' = S.insert line acc
          go (BS.drop (idx + 1) remaining) acc'

parseResultsBS :: BS.ByteString -> Either Text (Set ResultLine)
parseResultsBS bs
  | BS.null bs = Right $ S.singleton emptyResultLine
  | otherwise =
      case parseCanonicalTable bs of
        Just resultSet -> Right resultSet
        Nothing ->
          parse parseResults "outpath" (T.decodeUtf8With T.lenientDecode bs)
            & fmapL tshow

canonicalizeResultLine :: Text -> Text -> Vector Outpath -> ResultLine
canonicalizeResultLine pkg arch outs =
  case (toCanonicalAttrArch pkg arch, toCanonicalRawOutpaths outs) of
    (Just attrArch, Just rawOutpaths) -> FastResultLine attrArch rawOutpaths
    _ -> SlowResultLine pkg arch outs

toCanonicalAttrArch :: Text -> Text -> Maybe BS.ByteString
toCanonicalAttrArch pkg arch =
  let pkgBS = T.encodeUtf8 pkg
      archBS = T.encodeUtf8 arch
   in if BS.null archBS
        || BS.elem 46 archBS
        || not (BS.all isNonSpaceAsciiByte archBS)
        then Nothing
        else
          if BS.null pkgBS
            then Just archBS
            else
              if BS.head pkgBS == 46
                || BS.last pkgBS == 46
                || not (BS.all isNonSpaceAsciiByte pkgBS)
                then Nothing
                else Just (pkgBS <> "." <> archBS)

toCanonicalRawOutpaths :: Vector Outpath -> Maybe BS.ByteString
toCanonicalRawOutpaths outs
  | V.null outs = Nothing
  | otherwise = do
      parts <- mapM renderOutpath (V.toList outs)
      let joined = BS.intercalate ";" parts
      if BS.null joined || BS.head joined == 32
        then Nothing
        else Just joined
  where
    renderOutpath (Outpath mName path) =
      let pathBS = T.encodeUtf8 path
       in if not (BS.all isPrintableAsciiByte pathBS) || BS.elem 59 pathBS
            then Nothing
            else case mName of
              Nothing ->
                if BS.elem 61 pathBS
                  then Nothing
                  else Just pathBS
              Just name ->
                let nameBS = T.encodeUtf8 name
                 in if not (BS.all isPrintableAsciiByte nameBS) || BS.elem 61 nameBS
                      then Nothing
                      else Just (nameBS <> "=" <> pathBS)

parseResults :: (CharParsing m) => m (Set ResultLine)
parseResults = S.fromList <$> parseResultLine `sepEndBy` newline

parseResultLine :: (CharParsing m) => m ResultLine
parseResultLine =
  canonicalizeResultLine
    <$> (T.dropWhileEnd (== '.') <$> parseAttrpath)
    <*> parseArchitecture
    <* spaces
    <*> parseOutpaths

parseAttrpath :: (CharParsing m) => m Text
parseAttrpath = T.concat <$> many (try parseAttrpathPart)

parseAttrpathPart :: (CharParsing m) => m Text
parseAttrpathPart = T.snoc <$> (T.pack <$> many (noneOf ". ")) <*> char '.'

parseArchitecture :: (CharParsing m) => m Text
parseArchitecture = T.pack <$> many (noneOf " ")

parseOutpaths :: (CharParsing m) => m (Vector Outpath)
parseOutpaths = V.fromList <$> (parseOutpath `sepBy1` char ';')

parseOutpath :: (CharParsing m) => m Outpath
parseOutpath =
  Outpath
    <$> optional (try (T.pack <$> (many (noneOf "=\n") <* char '=')))
    <*> (T.pack <$> many (noneOf ";\n"))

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
