{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Outpaths
  ( currentOutpathSet,
    currentOutpathSetUncached,
    ResultLine,
    dummyOutpathSetBefore,
    dummyOutpathSetAfter,
    packageRebuilds,
    numPackageRebuilds,
    outpathReport,
    parseResultsBS,
    lookupOutPathByRev,
  )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.List (sort)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Encoding.Error as T
import qualified Data.Text.IO as T
import qualified Data.Vector as V
import Data.Word (Word8)
import GHC.IO.Exception (IOErrorType (InvalidArgument))
import qualified Git
import OurPrelude
import qualified System.Directory
import System.IO.Error (mkIOError)
import qualified System.Posix.Files as F
import Text.Parsec (parse)
import Text.Parser.Char
import Text.Parser.Combinators
import qualified Utils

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

outPath :: (MonadIO m) => ExceptT Text m BS.ByteString
outPath = do
  cacheDir <- liftIO $ Utils.outpathCacheDir
  let outpathFile = (cacheDir </> "outpaths.nix")
  liftIO $ T.writeFile outpathFile outPathsExpr
  liftIO $ putStrLn "[outpaths] eval start"
  currentDir <- liftIO $ System.Directory.getCurrentDirectory
  result <-
    ourReadProcessInterleavedBS_ $
      proc
        "nix-env"
        [ "-f",
          outpathFile,
          "-qaP",
          "--no-name",
          "--out-path",
          "--arg",
          "path",
          currentDir,
          "--arg",
          "checkMeta",
          "true",
          "--show-trace"
        ]
  liftIO $ putStrLn "[outpaths] eval end"
  let strictBytes = BSL.toStrict result
  pure $
    if BS.all (< 0x80) strictBytes
      then strictBytes
      else T.encodeUtf8 $ T.decodeUtf8With T.lenientDecode strictBytes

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

-- Example query result line:
-- testInput :: Text
-- testInput =
--   "haskellPackages.amazonka-dynamodb-streams.x86_64-linux                        doc=/nix/store/m4rpsc9nx0qcflh9ni6qdlg6hbkwpicc-amazonka-dynamodb-streams-1.6.0-doc;/nix/store/rvd4zydr22a7j5kgnmg5x6695c7bgqbk-amazonka-dynamodb-streams-1.6.0\nhaskellPackages.agum.x86_64-darwin                                            doc=/nix/store/n526rc0pa5h0krdzsdni5agcpvcd3cb9-agum-2.7-doc;/nix/store/s59r75svbjm724q5iaprq4mln5k6wcr9-agum-2.7"
currentOutpathSet :: (MonadIO m) => ExceptT Text m (Set ResultLine)
currentOutpathSet = do
  rev <- Git.headRev
  mayOp <- lift $ lookupOutPathByRev rev
  op <- case mayOp of
    Just paths -> pure paths
    Nothing -> do
      paths <- outPath
      dir <- Utils.outpathCacheDir
      let file = dir <> "/" <> T.unpack rev
      liftIO $ BS.writeFile file paths
      pure paths
  parseResultsBS op & hoistEither

currentOutpathSetUncached :: (MonadIO m) => ExceptT Text m (Set ResultLine)
currentOutpathSetUncached = do
  op <- outPath
  parseResultsBS op & hoistEither

lookupOutPathByRev :: (MonadIO m) => Text -> m (Maybe BS.ByteString)
lookupOutPathByRev rev = do
  dir <- Utils.outpathCacheDir
  let file = dir <> "/" <> T.unpack rev
  fileExists <- liftIO $ F.fileExist file
  case fileExists of
    False -> return Nothing
    True -> do
      paths <- liftIO $ BS.readFile file
      if BS.all (< 0x80) paths
        then pure $ Just paths
        else case T.decodeUtf8' paths of
          Right _ -> pure $ Just paths
          Left decodeErr ->
            liftIO $
              ioError $
                mkIOError InvalidArgument ("invalid UTF-8 in cached outpaths: " <> show decodeErr) Nothing (Just file)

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
