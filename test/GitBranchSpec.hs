{-# LANGUAGE OverloadedStrings #-}

module GitBranchSpec where

import Control.Exception (bracket_)
import qualified Data.Text as T
import Git (findAutoUpdateBranchMessage)
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude
import System.Directory (withCurrentDirectory)
import System.IO.Temp (withSystemTempDirectory)
import qualified System.Posix.Env as Env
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

setupTestRepo :: IO ()
setupTestRepo = do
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

withTestRepo :: (FilePath -> IO ()) -> IO ()
withTestRepo action = do
  -- Git hooks can point even a temporary directory at the caller's repository.
  output <- readProcessStdout_ (proc Tools.git ["rev-parse", "--local-env-vars"])
  let names = lines $ T.unpack $ bytestringToText output
  inherited <- filter ((`elem` names) . fst) <$> Env.getEnvironment
  bracket_
    (mapM_ (Env.unsetEnv . fst) inherited)
    (forM_ inherited \(name, value) -> Env.setEnv name value True)
    $ withSystemTempDirectory "nixpkgs-update-git-spec" \tmpDir -> do
      withCurrentDirectory tmpDir setupTestRepo
      action tmpDir

lookupCases :: [(String, Text, Maybe Text)]
lookupCases =
  [ ("exact remote auto-update branch", "foo", Just "foo: 1.0 -> 2.0"),
    ("missing branch", "missing", Nothing),
    ("non-origin remote branch", "only-upstream", Nothing),
    ("prefix collision when only nested branch exists", "dir", Nothing),
    ("nested branch exact match", "dir/sub", Just "dir/sub: 1.0 -> 2.0"),
    ("glob wildcard '*'", "*", Nothing),
    ("glob wildcard '?'", "fo?", Nothing),
    ("glob character class '[...]'", "fo[o]", Nothing),
    ("empty refname", "", Nothing),
    ("invalid refname with '..'", "a..b", Nothing),
    ("path traversal refname", "../master", Nothing),
    ("flag-like refname", "-flag", Nothing),
    ("local branch short-name collision", "local-collision", Nothing),
    ("empty commit subject", "empty-subject", Just ""),
    ("leading and trailing whitespace in commit subject", "spaced-subject", Just "  leading and trailing spaces"),
    ("multi-line commit message", "multiline", Just "multi: 1.0 -> 2.0"),
    ("UTF-8 commit subject", "utf8", Just "utf8: 1.0 -> 2.0 — café"),
    ("symbolic ref", "sym", Just "target: 1.0 -> 2.0")
  ]

spec :: Spec
spec =
  aroundAll withTestRepo $
    describe "findAutoUpdateBranchMessage" do
      forM_ lookupCases \(label, pName, expected) ->
        it label \tmpDir ->
          withCurrentDirectory tmpDir do
            actual <- runExceptT (findAutoUpdateBranchMessage pName)
            baseline <- baselineFindAutoUpdateBranchMessage pName
            actual `shouldBe` Right expected
            actual `shouldBe` baseline
