{-# LANGUAGE OverloadedStrings #-}

module NixSpec where

import Control.Monad.State.Strict (State, modify', runState)
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Nix
import OurPrelude
import Test.Hspec

main :: IO ()
main = hspec spec

type BuildResponse = (ExitCode, BSL.ByteString, BSL.ByteString)

runRecording ::
  (Text -> BuildResponse) ->
  ((Text -> State [Text] BuildResponse) -> ExceptT Text (State [Text]) Text) ->
  (Either Text Text, [Text])
runRecording respond action =
  let (res, revCalls) = runState (runExceptT (action recordAndRespond)) []
   in (res, reverse revCalls)
  where
    recordAndRespond target = do
      modify' (target :)
      pure (respond target)

mkStderr :: Text -> BuildResponse
mkStderr stderrText = (ExitFailure 1, "", BSL.fromStrict (TE.encodeUtf8 stderrText))

hashMismatchStderr :: Text -> Text
hashMismatchStderr gotHash =
  T.unlines
    [ "error: hash mismatch in fixed-output derivation '/nix/store/00000000000000000000000000000000-source.drv':",
      "         specified: sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=",
      "            got:    " <> gotHash,
      "error: Cannot build '/nix/store/00000000000000000000000000000000-source.drv'."
    ]

buildErrorStderr :: Text
buildErrorStderr =
  T.unlines
    [ "curl: (22) The requested URL returned error: 404",
      "error: Cannot build '/nix/store/00000000000000000000000000000000-source.drv'."
    ]

missingAttrStderr :: Text -> Text
missingAttrStderr attr =
  "error: attribute '" <> attr <> "' in selection path '" <> attr <> "' not found\n"

spec :: Spec
spec = do
  describe "getHashFromBuild" do
    it "returns primary src hash without falling back even when stderr also mentions Cannot build" do
      let expectedHash = "sha256-1111111111111111111111111111111111111111111="
          respond "pkg.src" = mkStderr (hashMismatchStderr expectedHash)
          respond other = mkStderr ("unexpected target: " <> other)
          (result, calls) =
            runRecording respond \runBuild ->
              Nix.getHashFromBuildWith (Nix.getHashFromBuildTargetWith runBuild) "pkg"
      result `shouldBe` Right expectedHash
      calls `shouldBe` ["pkg.src"]

    it "falls back to originalSrc when src fails with an evaluation error" do
      let expectedHash = "sha256-2222222222222222222222222222222222222222222="
          respond "pkg.src" = mkStderr (missingAttrStderr "pkg.src")
          respond "pkg.originalSrc" = mkStderr (hashMismatchStderr expectedHash)
          respond other = mkStderr ("unexpected target: " <> other)
          (result, calls) =
            runRecording respond \runBuild ->
              Nix.getHashFromBuildWith (Nix.getHashFromBuildTargetWith runBuild) "pkg"
      result `shouldBe` Right expectedHash
      calls `shouldBe` ["pkg.src", "pkg.originalSrc"]

    it "falls back to originalSrc when src succeeds unexpectedly" do
      let expectedHash = "sha256-3333333333333333333333333333333333333333333="
          respond "pkg.src" = (ExitSuccess, "", "")
          respond "pkg.originalSrc" = mkStderr (hashMismatchStderr expectedHash)
          respond other = mkStderr ("unexpected target: " <> other)
          (result, calls) =
            runRecording respond \runBuild ->
              Nix.getHashFromBuildWith (Nix.getHashFromBuildTargetWith runBuild) "pkg"
      result `shouldBe` Right expectedHash
      calls `shouldBe` ["pkg.src", "pkg.originalSrc"]

    it "falls back to main attribute for direct fixed-output derivations" do
      let expectedHash = "sha256-4444444444444444444444444444444444444444444="
          respond "pkg.src" = mkStderr (missingAttrStderr "pkg.src")
          respond "pkg.originalSrc" = mkStderr (missingAttrStderr "pkg.originalSrc")
          respond "pkg" = mkStderr (hashMismatchStderr expectedHash)
          respond other = mkStderr ("unexpected target: " <> other)
          (result, calls) =
            runRecording respond \runBuild ->
              Nix.getHashFromBuildWith (Nix.getHashFromBuildTargetWith runBuild) "pkg"
      result `shouldBe` Right expectedHash
      calls `shouldBe` ["pkg.src", "pkg.originalSrc", "pkg"]

    it "short-circuits without fallback on primary source build failure" do
      let respond "pkg.src" = mkStderr buildErrorStderr
          respond other = mkStderr ("unexpected fallback target: " <> other)
          (result, calls) =
            runRecording respond \runBuild ->
              Nix.getHashFromBuildWith (Nix.getHashFromBuildTargetWith runBuild) "pkg"
      calls `shouldBe` ["pkg.src"]
      case result of
        Left errText -> errText `shouldSatisfy` ("error: Cannot build '" `T.isInfixOf`)
        Right h -> expectationFailure ("Expected Left, got Right " <> T.unpack h)

    it "short-circuits without falling back to main attribute on originalSrc build failure" do
      let respond "pkg.src" = mkStderr (missingAttrStderr "pkg.src")
          respond "pkg.originalSrc" = mkStderr buildErrorStderr
          respond other = mkStderr ("unexpected fallback target: " <> other)
          (result, calls) =
            runRecording respond \runBuild ->
              Nix.getHashFromBuildWith (Nix.getHashFromBuildTargetWith runBuild) "pkg"
      calls `shouldBe` ["pkg.src", "pkg.originalSrc"]
      case result of
        Left errText -> errText `shouldSatisfy` ("error: Cannot build '" `T.isInfixOf`)
        Right h -> expectationFailure ("Expected Left, got Right " <> T.unpack h)

    it "tries all fallback targets when each fails with an evaluation error" do
      let respond target = mkStderr (missingAttrStderr target)
          (result, calls) =
            runRecording respond \runBuild ->
              Nix.getHashFromBuildWith (Nix.getHashFromBuildTargetWith runBuild) "pkg"
      calls `shouldBe` ["pkg.src", "pkg.originalSrc", "pkg"]
      case result of
        Left errText -> do
          errText `shouldSatisfy` ("pkg.src" `T.isInfixOf`)
          errText `shouldSatisfy` ("pkg.originalSrc" `T.isInfixOf`)
          errText `shouldSatisfy` ("'pkg'" `T.isInfixOf`)
        Right h -> expectationFailure ("Expected Left, got Right " <> T.unpack h)

  describe "getHashFromBuildTarget" do
    it "targets the main derivation directly without probing src or originalSrc" do
      let expectedHash = "sha256-5555555555555555555555555555555555555555555="
          respond "pkg" = mkStderr (hashMismatchStderr expectedHash)
          respond other = mkStderr ("unexpected target: " <> other)
          (result, calls) =
            runRecording respond \runBuild ->
              Nix.getHashFromBuildTargetWith runBuild "pkg"
      result `shouldBe` Right expectedHash
      calls `shouldBe` ["pkg"]
