{-# LANGUAGE OverloadedStrings #-}

module GitSpec where

import Control.Monad (forM_)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Git
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude (bytestringToText, proc, readProcess, readProcessStdout_, runExceptT, runProcess_, silently, (</>))
import System.Directory (removeFile, withCurrentDirectory)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink)
import Test.Hspec

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "parseRawPatchDiff" do
    it "parses an empty diff" do
      Git.parseRawPatchDiff "" `shouldBe` Just ("", [])

    it "parses single-path, rename, copy, special-char paths, and preserves patch text" do
      let patch =
            T.unlines
              [ "diff --git a/snapshot/package.nix b/snapshot/package.nix",
                "--- a/snapshot/package.nix",
                "+++ b/snapshot/package.nix",
                "@@ -1 +1 @@",
                "-1",
                "+diff --git a/fake.nix b/fake.nix"
              ]
          raw =
            T.concat
              [ ":100644 100644 1111111... 0000000... M\0pkgs/with space:quote\"\\t.nix\0",
                ":100644 100644 2222222 2222222 R100\0pkgs/old.nix\0pkgs/new.nix\0",
                ":100644 100644 3333333 3333333 C095\0pkgs/src.nix\0pkgs/dst.nix\0",
                ":120000 100644 4444444 0000000 T\0pkgs/link.nix\0",
                "\0",
                patch
              ]
      Git.parseRawPatchDiff raw
        `shouldBe` Just
          ( patch,
            [ "pkgs/with space:quote\"\\t.nix",
              "pkgs/new.nix",
              "pkgs/dst.nix",
              "pkgs/link.nix"
            ]
          )

    it "returns Nothing on malformed or interleaved-stderr output" do
      let cases :: [(String, T.Text)]
          cases =
            [ ("leading stderr warning", "warning: CRLF\n:100644 100644 1111111 0000000 M\0a.nix\0\0"),
              ("separator without records", "\0diff --git a/a.nix b/a.nix\n"),
              ("missing patch separator", ":100644 100644 1111111 0000000 M\0a.nix\0"),
              ("combined diff record", "::100644 100644 100644 1111111 2222222 0000000 MM\0a.nix\0\0"),
              ("invalid mode", ":10064 100644 1111111 0000000 M\0a.nix\0\0"),
              ("invalid hash", ":100644 100644 zzzzzzz 0000000 M\0a.nix\0\0"),
              ("invalid status", ":100644 100644 1111111 0000000 Z\0a.nix\0\0"),
              ("empty path", ":100644 100644 1111111 0000000 M\0\0\0"),
              ("truncated rename", ":100644 100644 1111111 1111111 R100\0old.nix\0")
            ]
      forM_ cases \(label, raw) ->
        (label, Git.parseRawPatchDiff raw) `shouldBe` (label, Nothing)

    it "matches git diff and git diff --name-only -z across git diff prefix and rename configs" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \dir -> do
        let git_ args = runProcess_ $ silently $ proc Tools.git ("-C" : dir : args)
            gitOut args = bytestringToText <$> readProcessStdout_ (proc Tools.git ("-C" : dir : args))
            resetRepo = do
              git_ ["reset", "--hard", "HEAD"]
              git_ ["clean", "-fdx"]
            checkParity :: String -> [String] -> IO ()
            checkParity label extraConfig = do
              rawOut <- gitOut (extraConfig <> ["diff", "--raw", "-p", "-z", "HEAD"])
              expectedPatch <- gitOut (extraConfig <> ["diff", "HEAD"])
              expectedFiles <-
                filter (not . T.null) . T.splitOn "\0"
                  <$> gitOut (extraConfig <> ["diff", "HEAD", "--name-only", "-z"])
              (label, Git.parseRawPatchDiff rawOut)
                `shouldBe` (label, Just (expectedPatch, expectedFiles))

        git_ ["init", "-q"]
        git_ ["config", "user.name", "Test"]
        git_ ["config", "user.email", "test@example.com"]
        TIO.writeFile (dir </> "package.nix") "1\n"
        TIO.writeFile (dir </> "b.nix") "2\n"
        TIO.writeFile (dir </> "copy_src.nix") (T.replicate 10 "hello world\n")
        TIO.writeFile (dir </> "del.nix") "old\n"
        TIO.writeFile (dir </> "with space.nix") "s\n"
        createSymbolicLink "package.nix" (dir </> "link.nix")
        git_ ["add", "."]
        git_ ["commit", "-q", "-m", "init"]

        -- Empty diff
        checkParity "empty diff" []

        -- Custom diff.srcPrefix and diff.dstPrefix (regression for a/snapshot/ & b/snapshot/)
        TIO.writeFile (dir </> "package.nix") "diff --git a/fake.nix b/fake.nix\n"
        checkParity
          "custom diff.srcPrefix and diff.dstPrefix"
          ["-c", "diff.srcPrefix=a/snapshot/", "-c", "diff.dstPrefix=b/snapshot/"]
        checkParity "diff.noprefix=true" ["-c", "diff.noprefix=true"]
        checkParity "diff.mnemonicPrefix=true" ["-c", "diff.mnemonicPrefix=true"]
        resetRepo

        -- Multi-file + deleted + staged new + symlink-to-file typechange + path with space
        TIO.writeFile (dir </> "package.nix") "changed\n"
        removeFile (dir </> "del.nix")
        TIO.writeFile (dir </> "new.nix") "added\n"
        git_ ["add", "new.nix"]
        removeFile (dir </> "link.nix")
        TIO.writeFile (dir </> "link.nix") "now regular file\n"
        TIO.writeFile (dir </> "with space.nix") "changed\n"
        checkParity
          "multi + delete + staged new + typechange + space"
          ["-c", "diff.srcPrefix=a/snapshot/", "-c", "diff.dstPrefix=b/snapshot/"]
        resetRepo

        -- Rename (staged)
        git_ ["mv", "b.nix", "renamed.nix"]
        checkParity "rename" []
        resetRepo

        -- Copy (diff.renames=copies)
        TIO.writeFile (dir </> "copy_src.nix") (T.replicate 10 "hello world\n" <> "extra\n")
        TIO.writeFile (dir </> "copy_dst.nix") (T.replicate 10 "hello world\n")
        git_ ["add", "copy_dst.nix"]
        checkParity "copy" ["-c", "diff.renames=copies"]
        resetRepo

  describe "diffWithFileNames" do
    it "preserves literal filenames on forced fallback and works with Git.show" do
      withSystemTempDirectory "nixpkgs-update-git-fallback-spec" \dir -> do
        let git_ args = runProcess_ $ silently $ proc Tools.git ("-C" : dir : args)
            specialPath = "caf\x00e9\ttab.nix" :: T.Text
            specialFile = dir </> T.unpack specialPath

        git_ ["init", "-q"]
        git_ ["config", "user.name", "Test"]
        git_ ["config", "user.email", "test@example.com"]
        git_ ["config", "core.quotePath", "true"]
        TIO.writeFile specialFile "old\n"
        git_ ["add", "."]
        git_ ["commit", "-q", "-m", "init"]
        git_ ["update-ref", "refs/remotes/upstream/master", "HEAD"]

        withCurrentDirectory dir do
          -- Empty diff on forced fallback
          emptyFallback <- runExceptT $ Git.diffWithFileNamesWith (const Nothing) "HEAD"
          emptyFallback `shouldBe` Right ("", [])

          -- Modify path that line-oriented --name-only would quote
          TIO.writeFile specialFile "new\n"
          fastResult <- runExceptT $ Git.diffWithFileNames "HEAD"
          fallbackResult <- runExceptT $ Git.diffWithFileNamesWith (const Nothing) "HEAD"
          fallbackResult `shouldBe` fastResult
          fmap snd fallbackResult `shouldBe` Right [specialPath]

          case fallbackResult of
            Right (_, [returnedPath]) -> do
              shown <- runExceptT $ Git.show "master" returnedPath
              shown `shouldBe` Right "old\n"
            other ->
              expectationFailure ("expected single changed file, got: " <> show other)

    it "ignores stderr warnings such as core.safecrlf=warn on raw and fallback paths" do
      withSystemTempDirectory "nixpkgs-update-git-stderr-spec" \dir -> do
        let git_ args = runProcess_ $ silently $ proc Tools.git ("-C" : dir : args)
            gitOut args = bytestringToText <$> readProcessStdout_ (proc Tools.git ("-C" : dir : args))
            testFile = dir </> "test.nix"

        git_ ["init", "-q"]
        git_ ["config", "user.name", "Test"]
        git_ ["config", "user.email", "test@example.com"]
        TIO.writeFile testFile "old\n"
        git_ ["add", "test.nix"]
        git_ ["commit", "-q", "-m", "init"]
        git_ ["update-ref", "refs/remotes/upstream/master", "HEAD"]
        git_ ["config", "core.autocrlf", "true"]
        git_ ["config", "core.safecrlf", "warn"]
        TIO.writeFile testFile "new\n"

        (_, _, stderrBytes) <- readProcess $ proc Tools.git ("-C" : dir : ["diff", "HEAD", "--name-only", "-z"])
        T.null (bytestringToText stderrBytes) `shouldBe` False

        expectedPatch <- gitOut ["diff", "HEAD"]
        withCurrentDirectory dir do
          fastResult <- runExceptT $ Git.diffWithFileNames "HEAD"
          fastResult `shouldBe` Right (expectedPatch, ["test.nix"])

          fallbackResult <- runExceptT $ Git.diffWithFileNamesWith (const Nothing) "HEAD"
          fmap snd fallbackResult `shouldBe` Right ["test.nix"]

          case fallbackResult of
            Right (_, [returnedPath]) -> do
              shown <- runExceptT $ Git.show "master" returnedPath
              shown `shouldBe` Right "old\n"
            other ->
              expectationFailure ("expected single changed file, got: " <> show other)
