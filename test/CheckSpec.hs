module CheckSpec where

import qualified Check
import Control.Exception (bracket_)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectoryIfMissing,
    doesFileExist,
    findExecutable,
    getPermissions,
    setOwnerExecutable,
    setPermissions,
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath (searchPathSeparator, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "version check" do
    let seaweedVersion234 = T.pack "version 30GB 2.34 linux amd64"
    it "finds the version when present" do
      Check.hasVersion (T.pack "The version is 2.34") (T.pack "2.34") `shouldBe` True
      Check.hasVersion (T.pack "The version is 2.34.") (T.pack "2.34") `shouldBe` True
      Check.hasVersion (T.pack "2.34 is the version") (T.pack "2.34") `shouldBe` True
      Check.hasVersion seaweedVersion234 (T.pack "2.34") `shouldBe` True

    it "doesn't produce false positives" do
      Check.hasVersion (T.pack "The version is 12.34") (T.pack "2.34") `shouldBe` False
      Check.hasVersion (T.pack "The version is 2.345") (T.pack "2.34") `shouldBe` False
      Check.hasVersion (T.pack "The version is 2.35") (T.pack "2.34") `shouldBe` False
      Check.hasVersion (T.pack "2.35 is the version") (T.pack "2.34") `shouldBe` False
      Check.hasVersion (T.pack "2.345 is the version") (T.pack "2.34") `shouldBe` False
      Check.hasVersion (T.pack "12.34 is the version") (T.pack "2.34") `shouldBe` False
      Check.hasVersion seaweedVersion234 (T.pack "2.35") `shouldBe` False

    it "negative lookahead construction" do
      Check.versionWithoutPath "/nix/store/z9l2xakz7cgw6yfh83nh542pvc0g4rkq-geeqie-2.0.1" (T.pack "2.0.1") `shouldBe` "(?<!\\Qz9l2xakz7cgw6yfh83nh542pvc0g4rkq-geeqie-\\E)\\Q2.0.1\\E"
      Check.versionWithoutPath "/nix/store/z9l2xakz7cgw6yfh83nh542pvc0g4rkq-abc" (T.pack "2.0.1") `shouldBe` "\\Q2.0.1\\E"
      Check.versionWithoutPath "/nix/store/z9l2xakz7cgw6yfh83nh542pvc0g4rkq-2.0.1-dev" (T.pack "2.0.1") `shouldBe` "(?<!\\Qz9l2xakz7cgw6yfh83nh542pvc0g4rkq-\\E)\\Q2.0.1\\E"

  describe "foundVersionInFileNames" do
    it "skips find when the root store path contains the expected version" do
      withRecordingFind \_ findCalls -> do
        let rootPath = "/nix/store/z9l2xakz7cgw6yfh83nh542pvc0g4rkq-geeqie-2.0.1"
        res <- Check.foundVersionInFileNames (T.pack "2.0.1") rootPath
        res `shouldBe` Just (T.pack ("- found 2.0.1 in filename of file in " <> rootPath <> "\n"))
        findCalls `shouldReturn` 0

    it "falls back to find when the root path has a word-boundary collision and a child matches" do
      withRecordingFind \tmpDir findCalls -> do
        let rootPath = tmpDir </> "pkg-2.0.10"
        createDirectoryIfMissing True (rootPath </> "share")
        writeFile (rootPath </> "share" </> "pkg-2.0.1.txt") ""
        res <- Check.foundVersionInFileNames (T.pack "2.0.1") rootPath
        res `shouldBe` Just (T.pack ("- found 2.0.1 in filename of file in " <> rootPath <> "\n"))
        findCalls `shouldReturn` 1

    it "returns Nothing when the root path has a word-boundary collision and no child matches" do
      withRecordingFind \tmpDir findCalls -> do
        let rootPath = tmpDir </> "pkg-2.0.10"
        createDirectoryIfMissing True (rootPath </> "bin")
        writeFile (rootPath </> "bin" </> "pkg") ""
        res <- Check.foundVersionInFileNames (T.pack "2.0.1") rootPath
        res `shouldBe` Nothing
        findCalls `shouldReturn` 1

withRecordingFind :: (FilePath -> IO Int -> IO a) -> IO a
withRecordingFind action =
  withSystemTempDirectory "check-spec" \tmpDir -> do
    realFind <- maybe (fail "find executable not found on PATH") pure =<< findExecutable "find"
    let binDir = tmpDir </> "bin"
        fakeFind = binDir </> "find"
        logFile = tmpDir </> "find-calls.log"
    createDirectoryIfMissing True binDir
    writeFile
      fakeFind
      ( unlines
          [ "#!/bin/sh",
            "printf '%s\\n' \"$*\" >> " <> shellQuote logFile,
            "exec " <> shellQuote realFind <> " \"$@\""
          ]
      )
    perms <- getPermissions fakeFind
    setPermissions fakeFind (setOwnerExecutable True perms)
    oldPath <- lookupEnv "PATH"
    let newPath = maybe binDir (\p -> binDir <> [searchPathSeparator] <> p) oldPath
        restorePath = maybe (unsetEnv "PATH") (setEnv "PATH") oldPath
        readCallCount = do
          exists <- doesFileExist logFile
          if exists
            then length . T.lines <$> TIO.readFile logFile
            else pure 0
    bracket_ (setEnv "PATH" newPath) restorePath (action tmpDir readCallCount)
  where
    shellQuote s = "'" <> concatMap (\c -> if c == '\'' then "'\\''" else [c]) s <> "'"
