{-# LANGUAGE OverloadedStrings #-}

module UpdateSpec where

import Control.Monad.Writer (Writer, runWriter, tell)
import Data.Text (Text)
import qualified Data.Text.IO as T
import Test.Hspec
import qualified Update
import qualified Utils

record :: Text -> a -> Writer [Text] a
record label value = tell [label] >> pure value

main :: IO ()
main = hspec spec

-- Tests here will write their actual results to an actual*.md file next to the
-- expected one. If you are updating the PR description, run the test suite and
-- copy all the actuals over to expected. This can be viewed with `git diff`
-- then to ensure your changes look as expected.
spec :: Spec
spec = do
  describe "updateScript metadata gating" do
    it "skips oldHash and oldRev pre-rewrite while retaining oldSrcUrl and oldVerMay when hasUpdateScript is True" do
      let (meta, calls) =
            runWriter $
              Update.fetchPreRewriteMetadata
                True
                (record "oldHash" "sha256-old")
                (record "oldSrcUrl" "https://github.com/example/repo/archive/v1.0.tar.gz")
                (record "oldRev" "v1.0")
                (record "oldVer" (Just "1.0"))
      meta
        `shouldBe` Update.PreRewriteMetadata
          { Update.preOldHash = "",
            Update.preOldSrcUrl = "https://github.com/example/repo/archive/v1.0.tar.gz",
            Update.preOldRev = "",
            Update.preOldVerMay = Just "1.0"
          }
      calls `shouldBe` ["oldSrcUrl", "oldVer"]

    it "evaluates all pre-rewrite metadata in order when hasUpdateScript is False" do
      let (meta, calls) =
            runWriter $
              Update.fetchPreRewriteMetadata
                False
                (record "oldHash" "sha256-old")
                (record "oldSrcUrl" "https://github.com/example/repo/archive/v1.0.tar.gz")
                (record "oldRev" "v1.0")
                (record "oldVer" (Just "1.0"))
      meta
        `shouldBe` Update.PreRewriteMetadata
          { Update.preOldHash = "sha256-old",
            Update.preOldSrcUrl = "https://github.com/example/repo/archive/v1.0.tar.gz",
            Update.preOldRev = "v1.0",
            Update.preOldVerMay = Just "1.0"
          }
      calls `shouldBe` ["oldHash", "oldSrcUrl", "oldRev", "oldVer"]

    it "skips newSrcUrl, newHash, and newRev post-rewrite while retaining newVerMay when hasUpdateScript is True" do
      let (meta, calls) =
            runWriter $
              Update.fetchPostRewriteMetadata
                True
                (record "newSrcUrl" "https://github.com/example/repo/archive/v2.0.tar.gz")
                (record "newHash" "sha256-new")
                (record "newRev" "v2.0")
                (record "newVer" (Just "2.0"))
      meta
        `shouldBe` Update.PostRewriteMetadata
          { Update.postNewSrcUrl = Nothing,
            Update.postNewHash = "",
            Update.postNewRev = "",
            Update.postNewVerMay = Just "2.0"
          }
      calls `shouldBe` ["newVer"]

    it "evaluates all post-rewrite metadata in order when hasUpdateScript is False" do
      let (meta, calls) =
            runWriter $
              Update.fetchPostRewriteMetadata
                False
                (record "newSrcUrl" "https://github.com/example/repo/archive/v2.0.tar.gz")
                (record "newHash" "sha256-new")
                (record "newRev" "v2.0")
                (record "newVer" (Just "2.0"))
      meta
        `shouldBe` Update.PostRewriteMetadata
          { Update.postNewSrcUrl = Just "https://github.com/example/repo/archive/v2.0.tar.gz",
            Update.postNewHash = "sha256-new",
            Update.postNewRev = "v2.0",
            Update.postNewVerMay = Just "2.0"
          }
      calls `shouldBe` ["newSrcUrl", "newHash", "newRev", "newVer"]

    it "resolves deferred newSrcUrl on publish when postNewSrcUrl is Nothing" do
      let (resolved, calls) =
            runWriter $
              Update.resolvePublishSrcUrl
                Nothing
                (record "deferredNewSrcUrl" "https://github.com/example/repo/archive/v2.0.tar.gz")
      resolved `shouldBe` "https://github.com/example/repo/archive/v2.0.tar.gz"
      calls `shouldBe` ["deferredNewSrcUrl"]

    it "reuses precomputed newSrcUrl on publish without re-evaluating when Just (including empty)" do
      let (resolvedNonEmpty, callsNonEmpty) =
            runWriter $
              Update.resolvePublishSrcUrl
                (Just "https://github.com/example/repo/archive/v2.0.tar.gz")
                (record "deferredNewSrcUrl" "should-not-run")
      let (resolvedEmpty, callsEmpty) =
            runWriter $
              Update.resolvePublishSrcUrl
                (Just "")
                (record "deferredNewSrcUrl" "should-not-run")
      resolvedNonEmpty `shouldBe` "https://github.com/example/repo/archive/v2.0.tar.gz"
      callsNonEmpty `shouldBe` []
      resolvedEmpty `shouldBe` ""
      callsEmpty `shouldBe` []

  describe "PR message" do
    -- Common mock options
    let options = Utils.Options False False "r-ryantm" "" False False False False mempty
    let updateEnv = Utils.UpdateEnv "foobar" "1.0" "1.1" (Just "https://update-site.com") options
    let metaDescription = "\"Foobar package description\""
    let metaHomepage = "\"https://foobar-homepage.com\""
    let metaChangelog = "\"https://foobar-homepage.com/changelog/v1.2.3\""
    let rewriteMsgs = ["Version Update", "Other Update"]
    let releaseUrl = "https://github.com/foobar/releases"
    let compareUrl = "https://github.com/foobar/compare"
    let resultCheckReport = "- Some other check"
    let commitHash = "af39cf77a0d42a4f6771043ec54221ed"
    let attrPath = "foobar"
    let maintainersCc = "@maintainer1"
    let resultPath = "/nix/store/some-hash-path"
    let opReport = "123 total rebuild path(s)"
    let cveRep = ""
    let cacheTestInstructions = ""
    let nixpkgsReviewMsg = "nixpkgs-review comment body"

    it "matches a simple mock example" do
      expected <- T.readFile "test_data/expected_pr_description_1.md"
      let actual = Update.prMessage updateEnv metaDescription metaHomepage metaChangelog rewriteMsgs releaseUrl compareUrl resultCheckReport commitHash attrPath maintainersCc resultPath opReport cveRep cacheTestInstructions nixpkgsReviewMsg
      T.writeFile "test_data/actual_pr_description_1.md" actual
      actual `shouldBe` expected

    it "does not include Nixpkgs review section when no review was done" do
      expected <- T.readFile "test_data/expected_pr_description_2.md"
      let nixpkgsReviewMsg' = ""
      let actual = Update.prMessage updateEnv metaDescription metaHomepage metaChangelog rewriteMsgs releaseUrl compareUrl resultCheckReport commitHash attrPath maintainersCc resultPath opReport cveRep cacheTestInstructions nixpkgsReviewMsg'
      T.writeFile "test_data/actual_pr_description_2.md" actual
      actual `shouldBe` expected

    it "escapes at-mentions" do
      expected <- T.readFile "test_data/expected_pr_description_3.md"
      let metaDescription' = "\"Package by @foo and @bar\""
      let actual = Update.prMessage updateEnv metaDescription' metaHomepage metaChangelog rewriteMsgs releaseUrl compareUrl resultCheckReport commitHash attrPath maintainersCc resultPath opReport cveRep cacheTestInstructions nixpkgsReviewMsg
      T.writeFile "test_data/actual_pr_description_3.md" actual
      actual `shouldBe` expected
