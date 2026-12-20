{-# LANGUAGE OverloadedStrings #-}

module GitSpec where

import qualified Data.Text as T
import Git (findAutoUpdateBranchMessage)
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude
import System.Directory (withCurrentDirectory)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Utils (branchPrefix)

main :: IO ()
main = hspec spec

git_ :: [String] -> IO ()
git_ args =
  runProcess_ $ silently $ proc Tools.git args

gitOut :: [String] -> IO Text
gitOut args =
  T.strip . bytestringToText <$> readProcessInterleaved_ (proc Tools.git args)

mkCommit :: Text -> Text -> IO Text
mkCommit tree msg =
  gitOut
    [ "-c",
      "user.name=Test",
      "-c",
      "user.email=test@example.com",
      "-c",
      "commit.gpgsign=false",
      "commit-tree",
      T.unpack tree,
      "-m",
      T.unpack msg
    ]

baselineFindAutoUpdateBranchMessage :: Text -> IO (Either Text (Maybe Text))
baselineFindAutoUpdateBranchMessage pName = runExceptT $ do
  remoteBranches <-
    ourReadProcessInterleaved_
      (proc Tools.git ["branch", "--remote", "--format=%(refname:short) %(subject)"])
      & fmapRT (T.lines >>> fmap (T.strip >>> T.breakOn " "))
  return $
    lookup ("origin/" <> branchPrefix <> pName) remoteBranches
      & fmap (T.drop 1)

withTestRepo :: IO a -> IO a
withTestRepo action =
  withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir ->
    withCurrentDirectory tmpDir $ do
      git_ ["init", "-q"]
      tree <- gitOut ["write-tree"]

      cFoo <- mkCommit tree "foo: 1.0 -> 2.0"
      cDirSub <- mkCommit tree "dir/sub: 1.0 -> 2.0"
      cEmpty <- mkCommit tree ""
      cSpaces <- mkCommit tree "  leading and trailing spaces  "
      cMulti <- mkCommit tree "multi: 1.0 -> 2.0\n\nDetailed body line"
      cUtf8 <- mkCommit tree "utf8: 1.0 -> 2.0 — café"
      cLocalCollision <- mkCommit tree "local-collision: 1.0 -> 2.0"
      cTarget <- mkCommit tree "target: 1.0 -> 2.0"
      cOtherRemote <- mkCommit tree "other: 1.0 -> 2.0"

      git_ ["update-ref", "refs/remotes/origin/auto-update/foo", T.unpack cFoo]
      git_ ["update-ref", "refs/remotes/origin/auto-update/dir/sub", T.unpack cDirSub]
      git_ ["update-ref", "refs/remotes/origin/auto-update/empty-subject", T.unpack cEmpty]
      git_ ["update-ref", "refs/remotes/origin/auto-update/spaced-subject", T.unpack cSpaces]
      git_ ["update-ref", "refs/remotes/origin/auto-update/multiline", T.unpack cMulti]
      git_ ["update-ref", "refs/remotes/origin/auto-update/utf8", T.unpack cUtf8]
      git_ ["update-ref", "refs/remotes/origin/auto-update/local-collision", T.unpack cLocalCollision]
      git_ ["update-ref", "refs/heads/origin/auto-update/local-collision", T.unpack cLocalCollision]
      git_ ["update-ref", "refs/remotes/origin/auto-update/target", T.unpack cTarget]
      git_ ["symbolic-ref", "refs/remotes/origin/auto-update/sym", "refs/remotes/origin/auto-update/target"]
      git_ ["update-ref", "refs/remotes/upstream/auto-update/only-upstream", T.unpack cOtherRemote]

      action

spec :: Spec
spec =
  around_ withTestRepo $
    describe "findAutoUpdateBranchMessage" do
      let expectParity pName expected = do
            actual <- runExceptT (findAutoUpdateBranchMessage pName)
            baseline <- baselineFindAutoUpdateBranchMessage pName
            actual `shouldBe` Right expected
            actual `shouldBe` baseline

      it "returns the commit subject for an exact remote auto-update branch" do
        expectParity "foo" (Just "foo: 1.0 -> 2.0")

      it "returns Nothing when no matching branch exists" do
        expectParity "missing" Nothing
        expectParity "only-upstream" Nothing

      it "returns Nothing on prefix collisions when only a nested branch exists" do
        expectParity "dir" Nothing
        expectParity "dir/sub" (Just "dir/sub: 1.0 -> 2.0")

      it "returns Nothing for glob metacharacters" do
        expectParity "*" Nothing
        expectParity "fo?" Nothing
        expectParity "fo[o]" Nothing

      it "returns Nothing for empty or invalid refnames" do
        expectParity "" Nothing
        expectParity "a..b" Nothing
        expectParity "../master" Nothing
        expectParity "-flag" Nothing

      it "matches git branch --remote on local branch shortname collisions" do
        expectParity "local-collision" Nothing

      it "handles empty commit subjects" do
        expectParity "empty-subject" (Just "")

      it "handles leading and trailing whitespace in commit subjects" do
        expectParity "spaced-subject" (Just "  leading and trailing spaces")

      it "returns only the first line for multi-line commit messages" do
        expectParity "multiline" (Just "multi: 1.0 -> 2.0")

      it "preserves UTF-8 commit subjects" do
        expectParity "utf8" (Just "utf8: 1.0 -> 2.0 — café")

      it "matches git branch --remote for symbolic refs" do
        expectParity "sym" (Just "target: 1.0 -> 2.0")
