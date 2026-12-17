{-# LANGUAGE OverloadedStrings #-}

module NixpkgsReviewSpec where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as BSL
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified File as F
import qualified NixpkgsReview as NR
import OurPrelude
import qualified Process as P
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import qualified Utils

main :: IO ()
main = hspec spec

sampleRevA :: Text
sampleRevA = "0123456789abcdef0123456789abcdef01234567"

sampleRevB :: Text
sampleRevB = "fedcba9876543210fedcba9876543210fedcba98"

sampleCommit :: Text
sampleCommit = "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

prodOptions :: M.Map String String
prodOptions =
  M.fromList
    [ ("extra-nixpkgs-config", "{ allowBroken = false; }"),
      ("num-eval-workers", "3"),
      ("max-memory-size", "4096")
    ]

sampleInput :: NR.BaselineCacheInput
sampleInput =
  NR.BaselineCacheInput
    { NR.bciBaseRev = sampleRevA,
      NR.bciOptions = prodOptions,
      NR.bciToolIdentity = "/nix/store/00000000000000000000000000000000-nixpkgs-review-4.0.0/bin/nixpkgs-review"
    }

runRecordingProcess ::
  (Member (Embed IO) r) =>
  IORef [String] ->
  [(ExitCode, BSL.ByteString)] ->
  Sem (P.Process ': r) a ->
  Sem r a
runRecordingProcess logRef responses sem = do
  idxRef <- embed $ newIORef (0 :: Int)
  interpret
    ( \case
        P.Read config -> do
          embed $ modifyIORef' logRef (<> [show config])
          pure (ExitSuccess, "", "")
        P.ReadInterleaved config -> do
          embed $ modifyIORef' logRef (<> [show config])
          i <- embed $ readIORef idxRef
          embed $ modifyIORef' idxRef (+ 1)
          let (code, out) = if i < length responses then responses !! i else (ExitSuccess, "")
          pure (code, out)
    )
    sem

spec :: Spec
spec = do
  describe "isConcreteCommitRev" do
    it "accepts 40-char and 64-char hex commit SHAs" do
      NR.isConcreteCommitRev sampleRevA `shouldBe` True
      NR.isConcreteCommitRev (T.replicate 64 "a") `shouldBe` True

    it "rejects mutable symbolic refs and malformed strings" do
      NR.isConcreteCommitRev "HEAD" `shouldBe` False
      NR.isConcreteCommitRev "master" `shouldBe` False
      NR.isConcreteCommitRev "" `shouldBe` False
      NR.isConcreteCommitRev (T.replicate 40 "z") `shouldBe` False

  describe "baselineCacheKey" do
    it "is deterministic regardless of Map construction order and rev hex casing" do
      let optsReversed =
            M.fromList
              [ ("max-memory-size", "4096"),
                ("num-eval-workers", "3"),
                ("extra-nixpkgs-config", "{ allowBroken = false; }")
              ]
          input2 =
            sampleInput
              { NR.bciBaseRev = T.toUpper sampleRevA,
                NR.bciOptions = optsReversed
              }
      NR.baselineCacheKey sampleInput `shouldBe` NR.baselineCacheKey input2

    it "changes when baseRev, options, or tool identity changes" do
      let diffRev = sampleInput {NR.bciBaseRev = sampleRevB}
          diffConfig =
            sampleInput
              { NR.bciOptions = M.insert "extra-nixpkgs-config" "{ allowBroken = true; }" prodOptions
              }
          diffSystems =
            sampleInput
              { NR.bciOptions = M.insert "systems" "all" prodOptions
              }
          diffTool =
            sampleInput
              { NR.bciToolIdentity = "/nix/store/11111111111111111111111111111111-nixpkgs-review-4.1.0/bin/nixpkgs-review"
              }
      NR.baselineCacheKey diffRev `shouldNotBe` NR.baselineCacheKey sampleInput
      NR.baselineCacheKey diffConfig `shouldNotBe` NR.baselineCacheKey sampleInput
      NR.baselineCacheKey diffSystems `shouldNotBe` NR.baselineCacheKey sampleInput
      NR.baselineCacheKey diffTool `shouldNotBe` NR.baselineCacheKey sampleInput

  describe "atomic baseline cache read/write validation" do
    it "returns BaselineMiss when cache entry does not exist" do
      withSystemTempDirectory "npr-cache-miss" \tmp -> do
        res <- NR.readBaselineChecked tmp sampleInput
        res `shouldBe` NR.BaselineMiss

    it "round-trips a complete baseline entry atomically" do
      withSystemTempDirectory "npr-cache-hit" \tmp -> do
        let payload = "{\"x86_64-linux\":[{\"attr\":\"hello\",\"out\":\"/nix/store/abc-hello\"}]}"
        writtenPath <- NR.writeBaselineAtomic tmp sampleInput payload
        res <- NR.readBaselineChecked tmp sampleInput
        case res of
          NR.BaselineHit path entry -> do
            path `shouldBe` writtenPath
            NR.beStatus entry `shouldBe` "complete"
            NR.bePayload entry `shouldBe` payload
          other -> expectationFailure ("Expected BaselineHit, got: " <> show other)

    it "rejects corrupt or truncated JSON" do
      withSystemTempDirectory "npr-cache-corrupt" \tmp -> do
        let path = NR.baselineCachePath tmp sampleInput
        createDirectoryIfMissing True (NR.baselineCacheDir tmp)
        TIO.writeFile path "{\"schemaVersion\": 1, \"status\": \"com"
        res <- NR.readBaselineChecked tmp sampleInput
        case res of
          NR.BaselineInvalid msg -> T.isInfixOf "corrupt" msg `shouldBe` True
          other -> expectationFailure ("Expected BaselineInvalid, got: " <> show other)

    it "rejects incomplete baseline entries" do
      withSystemTempDirectory "npr-cache-incomplete" \tmp -> do
        let path = NR.baselineCachePath tmp sampleInput
            incompleteEntry =
              object
                [ "schemaVersion" .= NR.baselineSchemaVersion,
                  "status" .= ("in-progress" :: Text),
                  "baseRev" .= sampleRevA,
                  "options" .= M.toAscList prodOptions,
                  "toolIdentity" .= NR.bciToolIdentity sampleInput,
                  "payloadSha256" .= ("deadbeef" :: Text),
                  "payload" .= ("{}" :: Text)
                ]
        createDirectoryIfMissing True (NR.baselineCacheDir tmp)
        BSL.writeFile path (encode incompleteEntry)
        res <- NR.readBaselineChecked tmp sampleInput
        case res of
          NR.BaselineInvalid msg -> T.isInfixOf "incomplete" msg `shouldBe` True
          other -> expectationFailure ("Expected BaselineInvalid, got: " <> show other)

    it "rejects stale schema versions" do
      withSystemTempDirectory "npr-cache-stale" \tmp -> do
        let path = NR.baselineCachePath tmp sampleInput
            staleEntry =
              object
                [ "schemaVersion" .= (NR.baselineSchemaVersion + 99),
                  "status" .= ("complete" :: Text),
                  "baseRev" .= sampleRevA,
                  "options" .= M.toAscList prodOptions,
                  "toolIdentity" .= NR.bciToolIdentity sampleInput,
                  "payloadSha256" .= ("deadbeef" :: Text),
                  "payload" .= ("{}" :: Text)
                ]
        createDirectoryIfMissing True (NR.baselineCacheDir tmp)
        BSL.writeFile path (encode staleEntry)
        res <- NR.readBaselineChecked tmp sampleInput
        case res of
          NR.BaselineInvalid msg -> T.isInfixOf "stale" msg `shouldBe` True
          other -> expectationFailure ("Expected BaselineInvalid, got: " <> show other)

    it "rejects payload checksum mismatches" do
      withSystemTempDirectory "npr-cache-checksum" \tmp -> do
        let path = NR.baselineCachePath tmp sampleInput
            tamperedEntry =
              object
                [ "schemaVersion" .= NR.baselineSchemaVersion,
                  "status" .= ("complete" :: Text),
                  "baseRev" .= sampleRevA,
                  "options" .= M.toAscList prodOptions,
                  "toolIdentity" .= NR.bciToolIdentity sampleInput,
                  "payloadSha256" .= ("0000000000000000000000000000000000000000000000000000000000000000" :: Text),
                  "payload" .= ("{\"tampered\":true}" :: Text)
                ]
        createDirectoryIfMissing True (NR.baselineCacheDir tmp)
        BSL.writeFile path (encode tamperedEntry)
        res <- NR.readBaselineChecked tmp sampleInput
        case res of
          NR.BaselineInvalid msg -> T.isInfixOf "checksum" msg `shouldBe` True
          other -> expectationFailure ("Expected BaselineInvalid, got: " <> show other)

    it "rejects entries whose embedded metadata does not match requested inputs" do
      withSystemTempDirectory "npr-cache-meta" \tmp -> do
        let otherInput = sampleInput {NR.bciBaseRev = sampleRevB}
        otherPath <- NR.writeBaselineAtomic tmp otherInput "{\"ok\":true}"
        let targetPath = NR.baselineCachePath tmp sampleInput
        raw <- BSL.readFile otherPath
        BSL.writeFile targetPath raw
        res <- NR.readBaselineChecked tmp sampleInput
        case res of
          NR.BaselineInvalid msg -> T.isInfixOf "metadata" msg `shouldBe` True
          other -> expectationFailure ("Expected BaselineInvalid, got: " <> show other)

    it "handles simultaneous writers and concurrent readers without partial reads or temp-file leaks" do
      withSystemTempDirectory "npr-cache-concurrent" \tmp -> do
        let numWriters = 8 :: Int
            numReaders = 8 :: Int
            iters = 15 :: Int
        writerDones <-
          forM [1 .. numWriters] \wid -> do
            done <- newEmptyMVar
            _ <- forkIO do
              forM_ [1 .. iters] \i -> do
                let payload = "{\"writer\":" <> tshow wid <> ",\"iter\":" <> tshow i <> "}"
                _ <- NR.writeBaselineAtomic tmp sampleInput payload
                pure ()
              putMVar done ()
            pure done
        readerDones <-
          replicateM numReaders do
            done <- newEmptyMVar
            _ <- forkIO do
              results <- replicateM iters (NR.readBaselineChecked tmp sampleInput)
              putMVar done results
            pure done
        mapM_ takeMVar writerDones
        allReads <- concat <$> mapM takeMVar readerDones
        let invalids = [r | r@(NR.BaselineInvalid _) <- allReads]
        invalids `shouldBe` []
        files <- listDirectory (NR.baselineCacheDir tmp)
        filter (T.isInfixOf ".tmp" . T.pack) files `shouldBe` []
        finalRes <- NR.readBaselineChecked tmp sampleInput
        case finalRes of
          NR.BaselineHit _ _ -> pure ()
          other -> expectationFailure ("Expected final BaselineHit, got: " <> show other)

  describe "runWithInterface" do
    it "passes cached baseline flag on valid cache hit with native interface" do
      withSystemTempDirectory "npr-run-hit" \tmp -> do
        cachedPath <- NR.writeBaselineAtomic tmp sampleInput "{\"packages\":[]}"
        let revOutDir = tmp </> ("rev-" <> T.unpack sampleCommit)
        createDirectoryIfMissing True revOutDir
        TIO.writeFile (revOutDir </> "report.md") "ok report"
        procsRef <- newIORef []
        logsRef <- newIORef []
        let logger t = modifyIORef' logsRef (<> [t])
        res <-
          runFinal
            . embedToFinal
            . F.runIO
            . runRecordingProcess procsRef [(ExitSuccess, ""), (ExitSuccess, "")]
            . Utils.runLog logger
            $ NR.runWithInterface
              (NR.NativeBaselineFlag "--baseline-cache")
              tmp
              sampleRevA
              sampleCommit
              prodOptions
              (NR.bciToolIdentity sampleInput)
        res `shouldBe` "ok report"
        procs <- readIORef procsRef
        length procs `shouldBe` 2
        T.isInfixOf (T.pack ("--baseline-cache " <> cachedPath)) (T.pack (procs !! 1)) `shouldBe` True

    it "falls back cleanly to standard nixpkgs-review rev on corrupt cache entry" do
      withSystemTempDirectory "npr-run-corrupt" \tmp -> do
        createDirectoryIfMissing True (NR.baselineCacheDir tmp)
        TIO.writeFile (NR.baselineCachePath tmp sampleInput) "{corrupt"
        let revOutDir = tmp </> ("rev-" <> T.unpack sampleCommit)
        createDirectoryIfMissing True revOutDir
        TIO.writeFile (revOutDir </> "report.md") "fallback report"
        procsRef <- newIORef []
        logsRef <- newIORef []
        let logger t = modifyIORef' logsRef (<> [t])
        res <-
          runFinal
            . embedToFinal
            . F.runIO
            . runRecordingProcess procsRef [(ExitSuccess, ""), (ExitSuccess, "")]
            . Utils.runLog logger
            $ NR.runWithInterface
              (NR.NativeBaselineFlag "--baseline-cache")
              tmp
              sampleRevA
              sampleCommit
              prodOptions
              (NR.bciToolIdentity sampleInput)
        res `shouldBe` "fallback report"
        procs <- readIORef procsRef
        logs <- readIORef logsRef
        T.isInfixOf "--baseline-cache" (T.pack (procs !! 1)) `shouldBe` False
        any (T.isInfixOf "falling back to standard nixpkgs-review rev") logs `shouldBe` True

    it "uses unmodified nixpkgs-review rev when interface is unsupported (pinned 4.0.0)" do
      withSystemTempDirectory "npr-run-unsupported" \tmp -> do
        let revOutDir = tmp </> ("rev-" <> T.unpack sampleCommit)
        createDirectoryIfMissing True revOutDir
        TIO.writeFile (revOutDir </> "report.md") "stock report"
        procsRef <- newIORef []
        logsRef <- newIORef []
        let logger t = modifyIORef' logsRef (<> [t])
        res <-
          runFinal
            . embedToFinal
            . F.runIO
            . runRecordingProcess procsRef [(ExitSuccess, ""), (ExitSuccess, "")]
            . Utils.runLog logger
            $ NR.runWithInterface
              NR.defaultBaselineInterface
              tmp
              sampleRevA
              sampleCommit
              prodOptions
              (NR.bciToolIdentity sampleInput)
        res `shouldBe` "stock report"
        procs <- readIORef procsRef
        logs <- readIORef logsRef
        length procs `shouldBe` 2
        T.isInfixOf "--baseline-cache" (T.pack (procs !! 1)) `shouldBe` False
        any (T.isInfixOf "baseline cache unavailable") logs `shouldBe` True

    it "preserves 180m timeout handling on ExitFailure 124" do
      withSystemTempDirectory "npr-run-timeout" \tmp -> do
        procsRef <- newIORef []
        logsRef <- newIORef []
        let logger t = modifyIORef' logsRef (<> [t])
        res <-
          runFinal
            . embedToFinal
            . F.runIO
            . runRecordingProcess procsRef [(ExitSuccess, ""), (ExitFailure 124, "")]
            . Utils.runLog logger
            $ NR.runWithInterface
              NR.defaultBaselineInterface
              tmp
              sampleRevA
              sampleCommit
              prodOptions
              (NR.bciToolIdentity sampleInput)
        res `shouldBe` ":warning: nixpkgs-review took longer than 180m and timed out"
