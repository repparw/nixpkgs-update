{-# LANGUAGE OverloadedStrings #-}

module GitSpec where

import Control.Monad (forM_)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Git
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude (bytestringToText, proc, readProcessStdout_, runProcess_, silently, (</>))
import System.Directory (removeFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink)
import Test.Hspec

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "diffFileNamesFromDiff" do
    it "parses a single-file edit" do
      let diffText =
            T.unlines
              [ "diff --git a/pkgs/by-name/fo/foo/package.nix b/pkgs/by-name/fo/foo/package.nix",
                "index 1111111..2222222 100644",
                "--- a/pkgs/by-name/fo/foo/package.nix",
                "+++ b/pkgs/by-name/fo/foo/package.nix",
                "@@ -1 +1 @@",
                "-version = \"1.0\";",
                "+version = \"1.1\";"
              ]
      Git.diffFileNamesFromDiff diffText
        `shouldBe` Just ["pkgs/by-name/fo/foo/package.nix"]

    it "parses multi-file edits while preserving order" do
      let diffText =
            T.unlines
              [ "diff --git a/pkgs/foo/default.nix b/pkgs/foo/default.nix",
                "--- a/pkgs/foo/default.nix",
                "+++ b/pkgs/foo/default.nix",
                "@@ -1 +1 @@",
                "-1",
                "+2",
                "diff --git a/pkgs/foo/sources.json b/pkgs/foo/sources.json",
                "--- a/pkgs/foo/sources.json",
                "+++ b/pkgs/foo/sources.json",
                "@@ -1 +1 @@",
                "-a",
                "+b"
              ]
      Git.diffFileNamesFromDiff diffText
        `shouldBe` Just ["pkgs/foo/default.nix", "pkgs/foo/sources.json"]

    it "parses binary files, deleted files, and staged new files" do
      let diffText =
            T.unlines
              [ "diff --git a/assets/logo.png b/assets/logo.png",
                "index 1111111..2222222 100644",
                "Binary files a/assets/logo.png and b/assets/logo.png differ",
                "diff --git a/pkgs/old.nix b/pkgs/old.nix",
                "deleted file mode 100644",
                "index 3333333..0000000",
                "--- a/pkgs/old.nix",
                "+++ /dev/null",
                "@@ -1 +0,0 @@",
                "-old",
                "diff --git a/pkgs/new.nix b/pkgs/new.nix",
                "new file mode 100644",
                "index 0000000..4444444",
                "--- /dev/null",
                "+++ b/pkgs/new.nix",
                "@@ -0,0 +1 @@",
                "+new"
              ]
      Git.diffFileNamesFromDiff diffText
        `shouldBe` Just ["assets/logo.png", "pkgs/old.nix", "pkgs/new.nix"]

    it "deduplicates symlink-to-file typechanges while preserving order" do
      let diffText =
            T.unlines
              [ "diff --git a/pkgs/a.nix b/pkgs/a.nix",
                "deleted file mode 120000",
                "--- a/pkgs/a.nix",
                "+++ /dev/null",
                "@@ -1 +0,0 @@",
                "-target.nix",
                "diff --git a/pkgs/a.nix b/pkgs/a.nix",
                "new file mode 100644",
                "--- /dev/null",
                "+++ b/pkgs/a.nix",
                "@@ -0,0 +1 @@",
                "+regular file",
                "diff --git a/pkgs/b.nix b/pkgs/b.nix",
                "--- a/pkgs/b.nix",
                "+++ b/pkgs/b.nix",
                "@@ -1 +1 @@",
                "-1",
                "+2"
              ]
      Git.diffFileNamesFromDiff diffText
        `shouldBe` Just ["pkgs/a.nix", "pkgs/b.nix"]

    it "ignores hunk lines containing diff --git" do
      let diffText =
            T.unlines
              [ "diff --git a/test/fixture.patch b/test/fixture.patch",
                "--- a/test/fixture.patch",
                "+++ b/test/fixture.patch",
                "@@ -1,2 +1,3 @@",
                " diff --git a/fake/context.nix b/fake/context.nix",
                "-diff --git a/fake/removed.nix b/fake/removed.nix",
                "+diff --git a/fake/added.nix b/fake/added.nix"
              ]
      Git.diffFileNamesFromDiff diffText
        `shouldBe` Just ["test/fixture.patch"]

    it "returns Nothing on renames, spaces, C-quoted paths, unsafe chars, non-git headers, and empty diffs" do
      let cases :: [(String, T.Text)]
          cases =
            [ ("empty diff", ""),
              ("no diff headers", "just some text\n"),
              ( "rename",
                T.unlines
                  [ "diff --git a/pkgs/old.nix b/pkgs/new.nix",
                    "similarity index 100%",
                    "rename from pkgs/old.nix",
                    "rename to pkgs/new.nix"
                  ]
              ),
              ( "path with spaces",
                "diff --git a/pkgs/my pkg/default.nix b/pkgs/my pkg/default.nix\n"
              ),
              ( "C-quoted path",
                "diff --git \"a/pkgs/foo\\tbar.nix\" \"b/pkgs/foo\\tbar.nix\"\n"
              ),
              ( "path with embedded quote",
                "diff --git a/pkgs/foo\"bar.nix b/pkgs/foo\"bar.nix\n"
              ),
              ( "path with backslash",
                "diff --git a/pkgs/foo\\bar.nix b/pkgs/foo\\bar.nix\n"
              ),
              ( "path with tab",
                "diff --git a/pkgs/foo\tbar.nix b/pkgs/foo\tbar.nix\n"
              ),
              ( "path with carriage return",
                "diff --git a/pkgs/foo.nix b/pkgs/foo.nix\r\n"
              ),
              ( "empty path",
                "diff --git a/ b/\n"
              ),
              ( "combined diff header",
                "diff --cc pkgs/foo.nix\n"
              ),
              ( "noprefix header",
                "diff --git pkgs/foo.nix pkgs/foo.nix\n"
              ),
              ( "mixed valid and ambiguous header",
                T.unlines
                  [ "diff --git a/pkgs/ok.nix b/pkgs/ok.nix",
                    "diff --git a/pkgs/old.nix b/pkgs/new.nix"
                  ]
              )
            ]
      forM_ cases \(label, diffText) ->
        (label, Git.diffFileNamesFromDiff diffText) `shouldBe` (label, Nothing)

    it "matches git diff --name-only on real git diffs and falls back on ambiguous headers" do
      withSystemTempDirectory "nixpkgs-update-git-spec" \dir -> do
        let git_ args = runProcess_ $ silently $ proc Tools.git ("-C" : dir : args)
            gitOut args = bytestringToText <$> readProcessStdout_ (proc Tools.git ("-C" : dir : args))
            resetRepo = do
              git_ ["reset", "--hard", "HEAD"]
              git_ ["clean", "-fdx"]
            checkParity label expectDirect = do
              diffText <- gitOut ["diff", "HEAD"]
              expected <- T.lines <$> gitOut ["diff", "HEAD", "--name-only"]
              case (expectDirect, Git.diffFileNamesFromDiff diffText) of
                (True, Just actual) -> (label, actual) `shouldBe` (label, expected)
                (False, Nothing) -> pure ()
                (_, other) -> expectationFailure $ label <> ": unexpected result " <> show other <> " (expected names: " <> show expected <> ")"

        git_ ["init", "-q"]
        git_ ["config", "user.name", "Test"]
        git_ ["config", "user.email", "test@example.com"]
        TIO.writeFile (dir </> "a.nix") "1\n"
        TIO.writeFile (dir </> "b.nix") "2\n"
        TIO.writeFile (dir </> "del.nix") "old\n"
        TIO.writeFile (dir </> "with space.nix") "s\n"
        createSymbolicLink "a.nix" (dir </> "link.nix")
        git_ ["add", "."]
        git_ ["commit", "-q", "-m", "init"]

        -- Single-file edit with hunk line containing diff --git
        TIO.writeFile (dir </> "a.nix") "diff --git a/fake.nix b/fake.nix\n"
        checkParity "single edit with hunk diff line" True
        resetRepo

        -- Multi-file + deleted + staged new + symlink-to-file typechange
        TIO.writeFile (dir </> "a.nix") "changed\n"
        removeFile (dir </> "del.nix")
        TIO.writeFile (dir </> "new.nix") "added\n"
        git_ ["add", "new.nix"]
        removeFile (dir </> "link.nix")
        TIO.writeFile (dir </> "link.nix") "now regular file\n"
        checkParity "multi + delete + staged new + typechange" True
        resetRepo

        -- Rename (staged) -> fallback
        git_ ["mv", "b.nix", "renamed.nix"]
        checkParity "rename" False
        resetRepo

        -- Path with space -> fallback
        TIO.writeFile (dir </> "with space.nix") "changed\n"
        checkParity "path with space" False
        resetRepo
