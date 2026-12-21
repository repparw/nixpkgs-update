module CheckSpec where

import qualified Check
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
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
    it "matches when the root store path contains the expected version" do
      let rootPath = "/nix/store/z9l2xakz7cgw6yfh83nh542pvc0g4rkq-geeqie-2.0.1"
      res <- Check.foundVersionInFileNames (T.pack "2.0.1") rootPath
      res `shouldBe` Just (T.pack ("- found 2.0.1 in filename of file in " <> rootPath <> "\n"))

    it "falls back to scanning child files when the root path omits the version" do
      withSystemTempDirectory "check-spec" \tmpDir -> do
        let rootPath = tmpDir </> "pkg-without-version"
        createDirectoryIfMissing True (rootPath </> "lib")
        writeFile (rootPath </> "lib" </> "libpkg-2.0.1.so") ""
        res <- Check.foundVersionInFileNames (T.pack "2.0.1") rootPath
        res `shouldBe` Just (T.pack ("- found 2.0.1 in filename of file in " <> rootPath <> "\n"))

    it "returns Nothing when neither the root path nor child files contain the version" do
      withSystemTempDirectory "check-spec" \tmpDir -> do
        let rootPath = tmpDir </> "pkg-without-version"
        createDirectoryIfMissing True (rootPath </> "bin")
        writeFile (rootPath </> "bin" </> "pkg") ""
        res <- Check.foundVersionInFileNames (T.pack "2.0.1") rootPath
        res `shouldBe` Nothing

    it "does not false-positive on word-boundary collisions in the root path" do
      withSystemTempDirectory "check-spec" \tmpDir -> do
        let rootPath = tmpDir </> "pkg-2.0.10"
        createDirectoryIfMissing True (rootPath </> "bin")
        writeFile (rootPath </> "bin" </> "pkg") ""
        res <- Check.foundVersionInFileNames (T.pack "2.0.1") rootPath
        res `shouldBe` Nothing

    it "falls back to child files when the root path has a word-boundary collision" do
      withSystemTempDirectory "check-spec" \tmpDir -> do
        let rootPath = tmpDir </> "pkg-2.0.10"
        createDirectoryIfMissing True (rootPath </> "share")
        writeFile (rootPath </> "share" </> "pkg-2.0.1.txt") ""
        res <- Check.foundVersionInFileNames (T.pack "2.0.1") rootPath
        res `shouldBe` Just (T.pack ("- found 2.0.1 in filename of file in " <> rootPath <> "\n"))
