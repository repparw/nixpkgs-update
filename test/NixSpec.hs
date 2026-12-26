{-# LANGUAGE OverloadedStrings #-}

module NixSpec where

import Control.Exception (bracket)
import Control.Monad.Trans.Except (runExceptT)
import Data.Either (isLeft)
import qualified Data.Text as T
import qualified Nix
import System.Directory (createDirectoryIfMissing, withCurrentDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import qualified Utils

main :: IO ()
main = hspec spec

mkUpdateEnv :: T.Text -> Utils.UpdateEnv
mkUpdateEnv pkgName =
  Utils.UpdateEnv
    pkgName
    "1.0"
    "2.0"
    Nothing
    (Utils.Options False False "" "" False False False False mempty)

withEnvVar :: String -> String -> IO a -> IO a
withEnvVar key val action =
  bracket
    ( do
        prev <- lookupEnv key
        setEnv key val
        pure prev
    )
    (maybe (unsetEnv key) (setEnv key))
    (const action)

withTestFlake :: (FilePath -> IO ()) -> IO ()
withTestFlake action =
  withSystemTempDirectory "nixpkgs-update-lookup-spec" \tmpDir -> do
    let flakeDir = tmpDir </> "flake"
        homeDir = tmpDir </> "home"
        storeDir = tmpDir </> "store"
    createDirectoryIfMissing True flakeDir
    createDirectoryIfMissing True homeDir
    createDirectoryIfMissing True storeDir
    writeFile (flakeDir </> "flake.nix") $
      unlines
        [ "{",
          "  outputs = { self }: {",
          "    pkgWithSrc = {",
          "      name = \"pkgWithSrc-1.0\";",
          "      src = { name = \"source\"; };",
          "    };",
          "    pkgNoSrc = {",
          "      name = \"pkgNoSrc-1.0\";",
          "    };",
          "    pkgBrokenSrc = {",
          "      name = \"pkgBrokenSrc-1.0\";",
          "      src = throw \"src must not be evaluated\";",
          "    };",
          "    pkgThrowingNameWithSrc = {",
          "      name = throw \"unavailable\";",
          "      src = {",
          "        name = \"source\";",
          "        drvAttrs.urls = [ \"https://github.com/example/test/archive/v1.tar.gz\" ];",
          "      };",
          "    };",
          "    pkgAttrSetWithSrcNoName = {",
          "      src = {",
          "        name = \"source\";",
          "        drvAttrs.urls = [ \"https://github.com/example/no-name/archive/v1.tar.gz\" ];",
          "      };",
          "    };",
          "    pkgOriginalSrcOnly = {",
          "      originalSrc = {",
          "        name = \"source\";",
          "        drvAttrs.urls = [ \"https://github.com/example/orig-src/archive/v1.tar.gz\" ];",
          "      };",
          "    };",
          "    otherAttr = {",
          "      name = \"realPkgMismatch-1.0\";",
          "    };",
          "  };",
          "}"
        ]
    withEnvVar "HOME" homeDir $
      withEnvVar "XDG_CACHE_HOME" (homeDir </> ".cache") $
        withEnvVar "NIX_REMOTE" ("local?root=" <> storeDir) $
          withEnvVar "NIX_CONFIG" ("experimental-features = nix-command flakes\nstore = " <> storeDir <> "\nbuild-users-group =\n") $
            action flakeDir

spec :: Spec
spec = aroundAll withTestFlake do
  describe "Nix.lookupAttrPath" do
    it "succeeds for packages with named src, without src, or with broken src" \flakeDir ->
      withCurrentDirectory flakeDir do
        runExceptT (Nix.lookupAttrPath (mkUpdateEnv "pkgWithSrc")) `shouldReturn` Right "pkgWithSrc"
        runExceptT (Nix.lookupAttrPath (mkUpdateEnv "pkgNoSrc")) `shouldReturn` Right "pkgNoSrc"
        runExceptT (Nix.lookupAttrPath (mkUpdateEnv "pkgBrokenSrc")) `shouldReturn` Right "pkgBrokenSrc"

    it "preserves usable source URLs when top-level name throws or is absent" \flakeDir ->
      withCurrentDirectory flakeDir do
        runExceptT (Nix.lookupAttrPath (mkUpdateEnv "pkgThrowingNameWithSrc") >>= Nix.getSrcUrl)
          `shouldReturn` Right "https://github.com/example/test/archive/v1.tar.gz"
        runExceptT (Nix.lookupAttrPath (mkUpdateEnv "pkgAttrSetWithSrcNoName") >>= Nix.getSrcUrl)
          `shouldReturn` Right "https://github.com/example/no-name/archive/v1.tar.gz"
        runExceptT (Nix.lookupAttrPath (mkUpdateEnv "pkgOriginalSrcOnly") >>= Nix.getSrcUrl)
          `shouldReturn` Right "https://github.com/example/orig-src/archive/v1.tar.gz"

    it "rejects missing attributes and mismatched pname without running nix -qa" \flakeDir ->
      withCurrentDirectory flakeDir do
        resMissing <- runExceptT (Nix.lookupAttrPath (mkUpdateEnv "missingPkg"))
        case resMissing of
          Left failure -> do
            failure `shouldSatisfy` T.isInfixOf ".#missingPkg"
            failure `shouldNotSatisfy` T.isInfixOf "-qa"
          Right attrPath ->
            expectationFailure ("Expected missingPkg lookup to fail, got: " <> T.unpack attrPath)
        resMismatch <- runExceptT (Nix.lookupAttrPath (mkUpdateEnv "realPkgMismatch"))
        resMismatch `shouldSatisfy` isLeft
