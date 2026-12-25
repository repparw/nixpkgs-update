{-# LANGUAGE OverloadedStrings #-}

module NixSpec where

import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Nix
import OurPrelude
import System.Directory (findExecutable, withCurrentDirectory)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import qualified Utils

main :: IO ()
main = hspec spec

withNixFixture :: Text -> (FilePath -> IO ()) -> IO ()
withNixFixture defaultNix action = do
  mNix <- findExecutable "nix"
  case mNix of
    Nothing -> pure ()
    Just _ ->
      withSystemTempDirectory "nix-spec" $ \tmpDir -> do
        TIO.writeFile (tmpDir </> "default.nix") defaultNix
        withCurrentDirectory tmpDir (action tmpDir)

spec :: Spec
spec = do
  describe "stripPositionLine" do
    it "strips trailing line numbers" do
      Nix.stripPositionLine "/repo/pkgs/by-name/he/hello/package.nix:58"
        `shouldBe` "/repo/pkgs/by-name/he/hello/package.nix"

    it "handles metadata.nix positions like discord" do
      Nix.stripPositionLine "/repo/pkgs/by-name/di/discord/metadata.nix:68"
        `shouldBe` "/repo/pkgs/by-name/di/discord/metadata.nix"

    it "preserves colons in path segments when stripping trailing line number" do
      Nix.stripPositionLine "/repo/pkgs/foo:bar/default.nix:12"
        `shouldBe` "/repo/pkgs/foo:bar/default.nix"

    it "leaves paths without a trailing line number unchanged" do
      Nix.stripPositionLine "/repo/pkgs/foo:bar/default.nix"
        `shouldBe` "/repo/pkgs/foo:bar/default.nix"

  describe "positionToDerivationFile" do
    it "strips nixpkgsDir prefix and line number" do
      Nix.positionToDerivationFile "/work/nixpkgs" "/work/nixpkgs/pkgs/by-name/di/discord/metadata.nix:68"
        `shouldBe` Just "pkgs/by-name/di/discord/metadata.nix"

    it "strips whitespace around position string" do
      Nix.positionToDerivationFile "/work/nixpkgs" " /work/nixpkgs/pkgs/development/python-modules/requests/default.nix:83 \n"
        `shouldBe` Just "pkgs/development/python-modules/requests/default.nix"

    it "returns Nothing when position is outside nixpkgsDir" do
      Nix.positionToDerivationFile "/work/nixpkgs" "/nix/store/abc-source/pkgs/hello/package.nix:10"
        `shouldBe` Nothing

  describe "decodePreEval" do
    it "decodes complete JSON and strips whitespace" do
      let json =
            BSL.fromStrict
              "{\"hasUpdateScript\":true,\"position\":\"/repo/pkgs/hello/package.nix:42\\n\",\"hash\":\" sha256-abc= \",\"srcUrl\":\"https://example.com/a.tar.gz\\n\",\"rev\":\"v1.0 \",\"version\":\" 1.0.0\\n\"}"
      Nix.decodePreEval json
        `shouldBe` Right
          Nix.PreEval
            { Nix.preHasUpdateScript = True,
              Nix.prePosition = Just "/repo/pkgs/hello/package.nix:42",
              Nix.preHash = Just "sha256-abc=",
              Nix.preSrcUrl = Just "https://example.com/a.tar.gz",
              Nix.preRev = Just "v1.0",
              Nix.preVersion = Just "1.0.0"
            }

    it "distinguishes empty string from null" do
      let json =
            BSL.fromStrict
              "{\"hasUpdateScript\":false,\"position\":null,\"hash\":null,\"srcUrl\":\"\",\"rev\":null,\"version\":\"\"}"
      Nix.decodePreEval json
        `shouldBe` Right
          Nix.PreEval
            { Nix.preHasUpdateScript = False,
              Nix.prePosition = Nothing,
              Nix.preHash = Nothing,
              Nix.preSrcUrl = Just "",
              Nix.preRev = Nothing,
              Nix.preVersion = Just ""
            }

    it "fails when required hasUpdateScript field is missing" do
      Nix.decodePreEval "{}" `shouldSatisfy` isLeft

  describe "decodePostEval" do
    it "decodes complete JSON and strips whitespace" do
      let json =
            BSL.fromStrict
              "{\"hash\":\"sha256-new=\",\"srcUrl\":\"https://example.com/b.tar.gz\",\"rev\":\"v2.0\",\"version\":\"2.0.0\",\"description\":\" Great tool \\n\",\"homepage\":\"https://example.com \",\"changelog\":\"https://example.com/CHANGES\",\"maintainers\":\"@alice @bob \"}"
      Nix.decodePostEval json
        `shouldBe` Right
          Nix.PostEval
            { Nix.postHash = Just "sha256-new=",
              Nix.postSrcUrl = Just "https://example.com/b.tar.gz",
              Nix.postRev = Just "v2.0",
              Nix.postVersion = Just "2.0.0",
              Nix.postDescription = "Great tool",
              Nix.postHomepage = "https://example.com",
              Nix.postChangelog = "https://example.com/CHANGES",
              Nix.postMaintainers = "@alice @bob"
            }

    it "defaults null or missing meta fields to empty text" do
      let json =
            BSL.fromStrict
              "{\"hash\":null,\"srcUrl\":null,\"rev\":null,\"version\":null,\"description\":null,\"homepage\":null,\"changelog\":null,\"maintainers\":null}"
      Nix.decodePostEval json `shouldBe` Right Nix.emptyPostEval

  describe "package identity" do
    it "escapes selectors, rejects ambiguity, and verifies direct names and versions" do
      let fixture =
            T.unlines
              [ "{ config ? {}, overlays ? [] }:",
                "let mk = name: builtins.derivation { inherit name; version = \"1.0\"; system = builtins.currentSystem; builder = \"/bin/false\"; }; in {",
                "  plain = mk \"foo-1.0\"; plus = mk \"foo+-1.0\"; foo = mk \"unrelated-1.0\";",
                "  first = mk \"dup-1.0\"; second = mk \"dup-1.0\";",
                "  prefixed = (mk \"python3.13-prefixed-1.0\") // { pname = \"prefixed\"; };",
                "  alias = if config.allowAliases or true then mk \"unrelated-1.0\" else mk \"alias-1.0\";",
                "  malformed = (mk \"malformed-1.0\") // { version = 42; };",
                "  conflict = (mk \"conflict-1.0\") // { version = \"9\"; };",
                "}"
              ]
          resolve name = runExceptT $ Nix.lookupAttrPath (Utils.UpdateEnv name "1.0" "2" Nothing (error "unused options"))
      withNixFixture fixture $ \_ -> do
        resolve "prefixed" `shouldReturn` Right "prefixed"
        resolve "foo+" `shouldReturn` Right "plus"
        resolve "foo" `shouldReturn` Right "plain"
        forM_ ["dup", "alias", "malformed", "conflict", "missing"] $ \name -> resolve name >>= (`shouldSatisfy` isLeft)

  describe "coalesced Nix eval expressions (when nix is available)" do
    it "recovers independent fields after evaluation errors and preserves maintainer errors" do
      let fixture =
            T.unlines
              [ "{ config ? {}, overlays ? [] }: {",
                "  before = { updateScript = true; version = \"1\"; src.version = {}.missing; };",
                "  after = { src.rev = \"unchanged\"; meta.changelog = {}.missing; };",
                "  broken = { meta.maintainers = [ { github = throw \"invalid\"; } ]; };",
                "  lazy = { src = { version = \"1\"; rev = \"r\"; drvAttrs = { urls = [ \"url\" ]; outputHash = \"h\"; }; }; originalSrc = {}.missing; };",
                "}"
              ]
      withNixFixture fixture $ \_ -> do
        runExceptT (Nix.evalPreMetadata "before") `shouldReturn` Right (Nix.PreEval True Nothing Nothing Nothing Nothing (Just "1"))
        runExceptT (Nix.postRev <$> Nix.evalPostMetadata "after") `shouldReturn` Right (Just "unchanged")
        runExceptT (Nix.evalPostMetadata "broken") >>= (`shouldSatisfy` isLeft)
        runExceptT (Nix.evalPreMetadata "lazy") `shouldReturn` Right (Nix.PreEval False Nothing (Just "h") (Just "url") (Just "r") (Just "1"))

    it "uses native Nix coercion for nested hashes, URLs, revisions and versions" do
      let fixture =
            T.unlines
              [ "{ config ? {}, overlays ? [] }:",
                "let wrap = s: { outPath.outPath = s; }; p = {",
                "  version = \"main\"; updateScript = true;",
                "  src = { rev.__toString = _: { outPath = \"rev\"; }; version = wrap \"1\";",
                "          drvAttrs = { outputHash = wrap \"hash\"; urls = [ (wrap \"url\") ]; }; };",
                "}; in { inherit p; forced = p // { meta.changelog = {}.missing; }; }"
              ]
          expected = Nix.PostEval (Just "hash") (Just "url") (Just "rev") (Just "1") "" "" "" ""
      withNixFixture fixture $ \_ -> do
        runExceptT (Nix.evalPostMetadata "p") `shouldReturn` Right expected
        runExceptT (Nix.evalPostMetadata "forced") `shouldReturn` Right expected

    it "preserves srcOrMain precedence across src, originalSrc, and main" do
      let fixture =
            T.unlines
              [ "{ config ? {}, overlays ? [] }: {",
                "  fromSrc = {",
                "    updateScript = ./update.sh;",
                "    version = \"main-ver\";",
                "    rev = \"main-rev\";",
                "    drvAttrs = { outputHash = \"main-hash\"; urls = [ \"https://main\" ]; };",
                "    originalSrc = { version = \"orig-ver\"; rev = \"orig-rev\"; drvAttrs = { outputHash = \"orig-hash\"; urls = [ \"https://orig\" ]; }; };",
                "    src = { version = \"src-ver\"; rev = \"src-rev\"; drvAttrs = { outputHash = \"src-hash\"; urls = [ \"https://src\" ]; }; };",
                "    meta = { position = \"/repo/pkgs/from-src/package.nix:17\"; };",
                "  };",
                "  fromOriginalSrc = {",
                "    version = \"main-ver\";",
                "    rev = \"main-rev\";",
                "    src = { rev = 123; drvAttrs = { urls = []; }; };",
                "    originalSrc = { rev = \"orig-rev\"; drvAttrs = { outputHash = \"orig-hash\"; urls = [ \"https://orig\" ]; }; };",
                "  };",
                "  fromMain = {",
                "    version = \"main-ver\";",
                "    rev = \"main-rev\";",
                "    drvAttrs = { outputHash = \"main-hash\"; urls = [ \"https://main\" ]; };",
                "    src = null;",
                "  };",
                "}"
              ]
      withNixFixture fixture $ \_ -> do
        rSrc <- runExceptT $ Nix.evalPreMetadata "fromSrc"
        rSrc
          `shouldBe` Right
            Nix.PreEval
              { Nix.preHasUpdateScript = True,
                Nix.prePosition = Just "/repo/pkgs/from-src/package.nix:17",
                Nix.preHash = Just "src-hash",
                Nix.preSrcUrl = Just "https://src",
                Nix.preRev = Just "src-rev",
                Nix.preVersion = Just "src-ver"
              }
        rOrig <- runExceptT $ Nix.evalPreMetadata "fromOriginalSrc"
        rOrig
          `shouldBe` Right
            Nix.PreEval
              { Nix.preHasUpdateScript = False,
                Nix.prePosition = Nothing,
                Nix.preHash = Just "orig-hash",
                Nix.preSrcUrl = Just "https://orig",
                Nix.preRev = Just "orig-rev",
                Nix.preVersion = Just "main-ver"
              }
        rMain <- runExceptT $ Nix.evalPreMetadata "fromMain"
        rMain
          `shouldBe` Right
            Nix.PreEval
              { Nix.preHasUpdateScript = False,
                Nix.prePosition = Nothing,
                Nix.preHash = Just "main-hash",
                Nix.preSrcUrl = Just "https://main",
                Nix.preRev = Just "main-rev",
                Nix.preVersion = Just "main-ver"
              }

    it "isolates throwing and non-string fields without aborting sibling fields" do
      let fixture =
            T.unlines
              [ "{ config ? {}, overlays ? [] }: {",
                "  tricky = {",
                "    version = \"3.2.1\";",
                "    src = throw \"broken src\";",
                "    originalSrc = {",
                "      drvAttrs = {",
                "        outputHash = throw \"bad hash\";",
                "        urls = [ (throw \"bad url\") ];",
                "      };",
                "    };",
                "    drvAttrs = {",
                "      outputHash = \"sha256-fallback=\";",
                "      urls = [ \"https://fallback.example/a.tgz\" ];",
                "    };",
                "    meta = {",
                "      description = \"Works fine\";",
                "      homepage = [ \"https://list-homepage\" ];",
                "      changelog = [ \"https://c1\" \"https://c2\" ];",
                "      maintainers = [",
                "        { github = \"alice\"; }",
                "        { name = \"No GitHub\"; }",
                "        { github = \"\"; }",
                "        { github = \"bob\"; }",
                "      ];",
                "    };",
                "  };",
                "}"
              ]
      withNixFixture fixture $ \_ -> do
        rPre <- runExceptT $ Nix.evalPreMetadata "tricky"
        rPre
          `shouldBe` Right
            Nix.PreEval
              { Nix.preHasUpdateScript = False,
                Nix.prePosition = Nothing,
                Nix.preHash = Just "sha256-fallback=",
                Nix.preSrcUrl = Just "https://fallback.example/a.tgz",
                Nix.preRev = Nothing,
                Nix.preVersion = Just "3.2.1"
              }
        rPost <- runExceptT $ Nix.evalPostMetadata "tricky"
        rPost
          `shouldBe` Right
            Nix.PostEval
              { Nix.postHash = Just "sha256-fallback=",
                Nix.postSrcUrl = Just "https://fallback.example/a.tgz",
                Nix.postRev = Nothing,
                Nix.postVersion = Just "3.2.1",
                Nix.postDescription = "Works fine",
                Nix.postHomepage = "",
                Nix.postChangelog = "",
                Nix.postMaintainers = "@alice @bob"
              }
