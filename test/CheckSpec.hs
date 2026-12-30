module CheckSpec where

import qualified Check
import Control.Exception (bracket)
import Data.Foldable (traverse_)
import qualified Data.Text as T
import System.Directory (createDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

main :: IO ()
main = hspec spec

withEnv :: [(String, Maybe String)] -> IO a -> IO a
withEnv overrides action =
  bracket acquire restore (const action)
  where
    acquire = do
      originals <- traverse (\(k, _) -> (\v -> (k, v)) <$> lookupEnv k) overrides
      traverse_ apply overrides
      pure originals
    restore = traverse_ apply
    apply (k, Just v) = setEnv k v
    apply (k, Nothing) = unsetEnv k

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

  describe "hasGistToken" do
    it "returns False when ~/.gist is absent" do
      withSystemTempDirectory "check-spec" \home ->
        withEnv [("HOME", Just home), ("GITHUB_URL", Nothing)] do
          Check.hasGistToken `shouldReturn` False

    it "returns True when ~/.gist is a regular file" do
      withSystemTempDirectory "check-spec" \home -> do
        writeFile (home </> ".gist") "token\n"
        withEnv [("HOME", Just home), ("GITHUB_URL", Nothing)] do
          Check.hasGistToken `shouldReturn` True

    it "returns False when ~/.gist is a directory" do
      withSystemTempDirectory "check-spec" \home -> do
        createDirectory (home </> ".gist")
        withEnv [("HOME", Just home), ("GITHUB_URL", Nothing)] do
          Check.hasGistToken `shouldReturn` False

    it "returns True when GITHUB_URL is non-empty" do
      withSystemTempDirectory "check-spec" \home ->
        withEnv [("HOME", Just home), ("GITHUB_URL", Just "https://github.example.com")] do
          Check.hasGistToken `shouldReturn` True

    it "returns False when GITHUB_URL is empty and ~/.gist is absent" do
      withSystemTempDirectory "check-spec" \home ->
        withEnv [("HOME", Just home), ("GITHUB_URL", Just "")] do
          Check.hasGistToken `shouldReturn` False

    it "returns False when HOME is unset" do
      withEnv [("HOME", Nothing), ("GITHUB_URL", Nothing)] do
        Check.hasGistToken `shouldReturn` False
