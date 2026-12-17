{-# LANGUAGE OverloadedStrings #-}

module NixpkgsReview
  ( BaselineCacheInput (..),
    BaselineEntry (..),
    BaselineInterface (..),
    BaselineLookupResult (..),
    baselineCacheDir,
    baselineCacheKey,
    baselineCachePath,
    baselineSchemaVersion,
    cacheDir,
    defaultBaselineInterface,
    isConcreteCommitRev,
    readBaselineChecked,
    runReport,
    runWithInterface,
    writeBaselineAtomic,
  )
where

import Control.Exception (IOException, onException, try)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', encode, object, withObject, (.:), (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Char (isHexDigit)
import Data.Hex (hex)
import Data.Map (Map)
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified File as F
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude
import Polysemy.Output (Output, output)
import qualified Process as P
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.Environment.XDG.BaseDir (getUserCacheDir)
import System.Exit ()
import System.IO (hClose, hFlush)
import System.IO.Error (isDoesNotExistError)
import System.IO.Temp (openTempFile)
import qualified Utils
import Prelude hiding (log)

baselineSchemaVersion :: Int
baselineSchemaVersion = 1

data BaselineCacheInput = BaselineCacheInput
  { bciBaseRev :: Text,
    bciOptions :: Map String String,
    bciToolIdentity :: Text
  }
  deriving (Eq, Show)

data BaselineEntry = BaselineEntry
  { beSchemaVersion :: Int,
    beStatus :: Text,
    beBaseRev :: Text,
    beOptions :: Map String String,
    beToolIdentity :: Text,
    bePayloadSha256 :: Text,
    bePayload :: Text
  }
  deriving (Eq, Show)

instance ToJSON BaselineEntry where
  toJSON entry =
    object
      [ "schemaVersion" .= beSchemaVersion entry,
        "status" .= beStatus entry,
        "baseRev" .= beBaseRev entry,
        "options" .= M.toAscList (beOptions entry),
        "toolIdentity" .= beToolIdentity entry,
        "payloadSha256" .= bePayloadSha256 entry,
        "payload" .= bePayload entry
      ]

instance FromJSON BaselineEntry where
  parseJSON = withObject "BaselineEntry" \o -> do
    schema <- o .: "schemaVersion"
    status <- o .: "status"
    baseRev <- o .: "baseRev"
    opts <- M.fromList <$> o .: "options"
    toolId <- o .: "toolIdentity"
    checksum <- o .: "payloadSha256"
    payload <- o .: "payload"
    pure
      BaselineEntry
        { beSchemaVersion = schema,
          beStatus = status,
          beBaseRev = baseRev,
          beOptions = opts,
          beToolIdentity = toolId,
          bePayloadSha256 = checksum,
          bePayload = payload
        }

data BaselineLookupResult
  = BaselineHit FilePath BaselineEntry
  | BaselineMiss
  | BaselineInvalid Text
  deriving (Eq, Show)

data BaselineInterface
  = NativeBaselineFlag String
  | UnsupportedBaselineInterface Text
  deriving (Eq, Show)

-- | Pinned nixpkgs-review 4.0.0 does not provide a CLI flag to inject or reuse
-- a precomputed baseline evaluation, and `nixpkgs-review rev` evaluates
-- `fetch_refs(remote, branch)` (upstream `master` tip) rather than `mergeBase`.
-- Fall back cleanly to unmodified `nixpkgs-review rev` instead of changing
-- review coverage or approximating with Outpaths / `--package`.
defaultBaselineInterface :: BaselineInterface
defaultBaselineInterface =
  UnsupportedBaselineInterface
    "pinned nixpkgs-review 4.0.0 lacks a native baseline-cache flag and evaluates upstream branch tip rather than mergeBase"

cacheDir :: IO FilePath
cacheDir = getUserCacheDir "nixpkgs-review"

revDir :: FilePath -> Text -> FilePath
revDir cache commit = cache <> "/rev-" <> T.unpack commit

baselineCacheDir :: FilePath -> FilePath
baselineCacheDir cache = cache </> "baseline-cache"

isConcreteCommitRev :: Text -> Bool
isConcreteCommitRev rev =
  let len = T.length rev
   in (len == 40 || len == 64) && T.all isHexDigit rev

sha256HexLazy :: BSL.ByteString -> Text
sha256HexLazy = T.toLower . TE.decodeUtf8 . hex . SHA256.hashlazy

sha256HexStrict :: BS.ByteString -> Text
sha256HexStrict = T.toLower . TE.decodeUtf8 . hex . SHA256.hash

baselineCacheKey :: BaselineCacheInput -> Text
baselineCacheKey input =
  let canonical =
        encode $
          object
            [ "schemaVersion" .= baselineSchemaVersion,
              "baseRev" .= T.toLower (bciBaseRev input),
              "options" .= M.toAscList (bciOptions input),
              "toolIdentity" .= bciToolIdentity input
            ]
   in sha256HexLazy canonical

baselineCachePath :: FilePath -> BaselineCacheInput -> FilePath
baselineCachePath cache input =
  baselineCacheDir cache </> (T.unpack (baselineCacheKey input) <> ".json")

writeBaselineAtomic :: FilePath -> BaselineCacheInput -> Text -> IO FilePath
writeBaselineAtomic cache input payload = do
  let dir = baselineCacheDir cache
      targetPath = baselineCachePath cache input
      entry =
        BaselineEntry
          { beSchemaVersion = baselineSchemaVersion,
            beStatus = "complete",
            beBaseRev = T.toLower (bciBaseRev input),
            beOptions = bciOptions input,
            beToolIdentity = bciToolIdentity input,
            bePayloadSha256 = sha256HexStrict (TE.encodeUtf8 payload),
            bePayload = payload
          }
      encoded = encode entry
  createDirectoryIfMissing True dir
  (tmpPath, handle) <- openTempFile dir "baseline-.json.tmp"
  let cleanup = do
        _ <- try @IOException (hClose handle)
        _ <- try @IOException (removeFile tmpPath)
        pure ()
  ( do
      BSL.hPut handle encoded
      hFlush handle
      hClose handle
      renameFile tmpPath targetPath
      pure targetPath
    )
    `onException` cleanup

readBaselineChecked :: FilePath -> BaselineCacheInput -> IO BaselineLookupResult
readBaselineChecked cache input = do
  let targetPath = baselineCachePath cache input
  readResult <- try @IOException (BS.readFile targetPath)
  case readResult of
    Left ioErr
      | isDoesNotExistError ioErr -> pure BaselineMiss
      | otherwise -> pure $ BaselineInvalid ("unreadable cache file: " <> tshow ioErr)
    Right raw ->
      case eitherDecodeStrict' raw of
        Left decodeErr ->
          pure $ BaselineInvalid ("corrupt baseline JSON: " <> T.pack decodeErr)
        Right entry ->
          let expectedRev = T.toLower (bciBaseRev input)
              expectedChecksum = sha256HexStrict (TE.encodeUtf8 (bePayload entry))
           in if beSchemaVersion entry /= baselineSchemaVersion
                then pure $ BaselineInvalid "stale baseline schema version"
                else
                  if beStatus entry /= "complete"
                    then pure $ BaselineInvalid ("incomplete baseline status: " <> beStatus entry)
                    else
                      if T.toLower (beBaseRev entry) /= expectedRev
                        || beOptions entry /= bciOptions input
                        || beToolIdentity entry /= bciToolIdentity input
                        then pure $ BaselineInvalid "baseline metadata does not match evaluation inputs"
                        else
                          if bePayloadSha256 entry /= expectedChecksum
                            then pure $ BaselineInvalid "baseline payload checksum mismatch"
                            else pure $ BaselineHit targetPath entry

runWithInterface ::
  (Members '[F.File, P.Process, Output Text, Embed IO] r) =>
  BaselineInterface ->
  FilePath ->
  Text ->
  Text ->
  Map String String ->
  Text ->
  Sem r Text
runWithInterface baselineInterface cache baseRev commit nprOptions toolIdentity =
  let timeout = "180m" :: Text
      optionArgs = M.foldMapWithKey (\k v -> ["--" ++ k, v]) nprOptions
   in do
        baselineArgs <-
          case baselineInterface of
            UnsupportedBaselineInterface reason -> do
              output $ "[check][nixpkgs-review] baseline cache unavailable (" <> reason <> "); using standard nixpkgs-review rev"
              pure []
            NativeBaselineFlag flag
              | not (isConcreteCommitRev baseRev) -> do
                  output $ "[check][nixpkgs-review] non-concrete base revision " <> baseRev <> "; skipping baseline cache"
                  pure []
              | otherwise -> do
                  let cacheInput =
                        BaselineCacheInput
                          { bciBaseRev = baseRev,
                            bciOptions = nprOptions,
                            bciToolIdentity = toolIdentity
                          }
                  lookupRes <- embed $ readBaselineChecked cache cacheInput
                  case lookupRes of
                    BaselineHit path _ -> do
                      output $ "[check][nixpkgs-review] reusing cached baseline " <> T.pack path
                      pure [flag, path]
                    BaselineMiss -> do
                      output "[check][nixpkgs-review] baseline cache miss; using standard nixpkgs-review rev"
                      pure []
                    BaselineInvalid reason -> do
                      output $ "[check][nixpkgs-review] invalid baseline cache (" <> reason <> "); falling back to standard nixpkgs-review rev"
                      pure []
        -- TODO: probably just skip running nixpkgs-review if the directory
        -- already exists
        void $
          ourReadProcessInterleavedSem $
            proc "rm" ["-rf", revDir cache commit]
        (exitCode, _nixpkgsReviewOutput) <-
          ourReadProcessInterleavedSem $
            proc Tools.timeout $
              [ T.unpack timeout,
                Tools.nixpkgsReview,
                "rev",
                T.unpack commit,
                "--no-shell"
              ]
                ++ baselineArgs
                ++ optionArgs
        case exitCode of
          ExitFailure 124 -> do
            output $ "[check][nixpkgs-review] took longer than " <> timeout <> " and timed out"
            return $ ":warning: nixpkgs-review took longer than " <> timeout <> " and timed out"
          _ -> do
            reportExists <- embed $ doesFileExist (revDir cache commit <> "/report.md")
            if reportExists
              then F.read $ (revDir cache commit) <> "/report.md"
              else do
                output $ "[check][nixpkgs-review] report.md does not exist"
                return $ ":x: nixpkgs-review failed"

-- Assumes we are already in nixpkgs dir
runReport :: (Text -> IO ()) -> Text -> Text -> Map String String -> IO Text
runReport log mergeBase commit nprOptions = do
  log "[check][nixpkgs-review]"
  c <- cacheDir
  msg <-
    runFinal
      . embedToFinal
      . F.runIO
      . P.runIO
      . Utils.runLog log
      $ runWithInterface defaultBaselineInterface c mergeBase commit nprOptions (T.pack Tools.nixpkgsReview)
  log msg
  return msg
