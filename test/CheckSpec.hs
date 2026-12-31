{-# LANGUAGE OverloadedStrings #-}

module CheckSpec where

import qualified Check
import Control.Exception (bracket_)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.FilePath ((</>))
import System.IO.Error (isPermissionError, tryIOError)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink, nullFileMode, ownerModes, setFileMode)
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

  describe "foundVersionInOutputs" do
    it "finds the version in a normal text file" do
      withSystemTempDirectory "check-spec" \tmpDir -> do
        writeFile (tmpDir </> "info.txt") "release 2.0.1\n"
        res <- Check.foundVersionInOutputs "2.0.1" tmpDir
        res `shouldBe` Just ("- found 2.0.1 with grep in " <> T.pack tmpDir <> "\n")

    it "returns Nothing when the version is absent" do
      withSystemTempDirectory "check-spec" \tmpDir -> do
        writeFile (tmpDir </> "info.txt") "release 1.9.0\n"
        res <- Check.foundVersionInOutputs "2.0.1" tmpDir
        res `shouldBe` Nothing

    it "finds the version in binary files containing NUL bytes" do
      withSystemTempDirectory "check-spec" \tmpDir -> do
        BS.writeFile (tmpDir </> "app.bin") (BS.pack [0x7f, 0x45, 0x4c, 0x46, 0x00] <> "version 2.0.1" <> BS.pack [0x00, 0xff])
        res <- Check.foundVersionInOutputs "2.0.1" tmpDir
        res `shouldBe` Just ("- found 2.0.1 with grep in " <> T.pack tmpDir <> "\n")

    it "handles broken symlinks alongside matching and non-matching files" do
      withSystemTempDirectory "check-spec" \tmpDir -> do
        createSymbolicLink "/nonexistent/target" (tmpDir </> "broken-link")
        resNoMatch <- Check.foundVersionInOutputs "2.0.1" tmpDir
        resNoMatch `shouldBe` Nothing
        writeFile (tmpDir </> "match.txt") "2.0.1\n"
        resMatch <- Check.foundVersionInOutputs "2.0.1" tmpDir
        resMatch `shouldBe` Just ("- found 2.0.1 with grep in " <> T.pack tmpDir <> "\n")

    it "ignores occurrences preceded only by the store path prefix" do
      withSystemTempDirectory "check-spec" \tmpDir -> do
        let resultPath = tmpDir </> "z9l2xakz7cgw6yfh83nh542pvc0g4rkq-geeqie-2.0.1"
        createDirectoryIfMissing True (resultPath </> "bin")
        writeFile (resultPath </> "bin" </> "wrapper") ("exec " <> resultPath <> "/bin/.geeqie-wrapped \"$@\"\n")
        resPrefixOnly <- Check.foundVersionInOutputs "2.0.1" resultPath
        resPrefixOnly `shouldBe` Nothing
        writeFile (resultPath </> "bin" </> "version.txt") "geeqie 2.0.1\n"
        resWithVersion <- Check.foundVersionInOutputs "2.0.1" resultPath
        resWithVersion `shouldBe` Just ("- found 2.0.1 with grep in " <> T.pack resultPath <> "\n")

    it "returns Nothing when a matching tree also contains a read error" do
      withSystemTempDirectory "check-spec" \tmpDir -> do
        writeFile (tmpDir </> "match.txt") "release 2.0.1\n"
        let unreadableDir = tmpDir </> "unreadable"
        createDirectoryIfMissing True unreadableDir
        bracket_
          (setFileMode unreadableDir nullFileMode)
          (setFileMode unreadableDir ownerModes)
          do
            readAttempt <- tryIOError (listDirectory unreadableDir)
            case readAttempt of
              Right _ ->
                pendingWith "process can read mode-000 directories"
              Left err
                | isPermissionError err -> do
                    res <- Check.foundVersionInOutputs "2.0.1" tmpDir
                    res `shouldBe` Nothing
                | otherwise -> ioError err
