{-# LANGUAGE OverloadedStrings #-}

module RewriteSpec where

import Data.IORef
import qualified Data.Text.IO as T
import OurPrelude
import qualified Rewrite
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

main :: IO ()
main = hspec spec

data VendorOp = GetVendorHash | GetHashFromBuild | Build
  deriving (Eq, Show)

mkDrv :: Text -> Text
mkDrv vendorHashExpr =
  "buildGoModule {\n  pname = \"demo\";\n  vendorHash = " <> vendorHashExpr <> ";\n}\n"

fakeSha256 :: Text
fakeSha256 = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="

runVendorCase ::
  Text ->
  Text ->
  [Either Text Text] ->
  [Either Text ()] ->
  IO (Either Text (), Text, [(VendorOp, Text)])
runVendorCase initialContents oldHash hashResponses buildResponses =
  withSystemTempDirectory "rewrite-spec" $ \dir -> do
    let drvFile = dir </> "default.nix"
    T.writeFile drvFile initialContents
    callsRef <- newIORef []
    hashRef <- newIORef hashResponses
    buildRef <- newIORef buildResponses
    let record op = do
          contents <- liftIO $ T.readFile drvFile
          liftIO $ modifyIORef' callsRef (<> [(op, contents)])
        pop ref label = do
          xs <- liftIO $ readIORef ref
          case xs of
            [] -> throwE ("unexpected " <> label <> " call")
            (y : ys) -> do
              liftIO $ writeIORef ref ys
              either throwE return y
        ops =
          Rewrite.VendorHashOps
            { Rewrite.getVendorHash = do
                record GetVendorHash
                return oldHash,
              Rewrite.getVendorHashFromBuild = do
                record GetHashFromBuild
                pop hashRef "getHashFromBuild",
              Rewrite.buildVendorPackage = do
                record Build
                pop buildRef "build"
            }
    res <- runExceptT $ Rewrite.updateVendorHash ops (\_ -> return ()) drvFile
    finalContents <- T.readFile drvFile
    calls <- readIORef callsRef
    return (res, finalContents, calls)

spec :: Spec
spec = do
  describe "updateVendorHash" do
    let oldHash = "\"sha256-oldHash000000000000000000000000000000000=\""
        newHash = "sha256-newHash000000000000000000000000000000000="
        nonNullDrv = mkDrv oldHash
        fakeDrv = mkDrv ("\"" <> fakeSha256 <> "\"")
        newDrv = mkDrv ("\"" <> newHash <> "\"")
        nullDrv = mkDrv "null"

    it "handles non-null pass without a speculative null build" do
      (res, finalContents, calls) <-
        runVendorCase nonNullDrv oldHash [Right newHash] [Right ()]
      res `shouldBe` Right ()
      finalContents `shouldBe` newDrv
      calls
        `shouldBe` [ (GetVendorHash, nonNullDrv),
                     (GetHashFromBuild, fakeDrv),
                     (Build, newDrv)
                   ]

    it "handles non-null build failure without a speculative null build" do
      (res, finalContents, calls) <-
        runVendorCase nonNullDrv oldHash [Right newHash] [Left "nix build failed.\nboom"]
      res `shouldBe` Left "nix build failed.\nboom"
      finalContents `shouldBe` newDrv
      calls
        `shouldBe` [ (GetVendorHash, nonNullDrv),
                     (GetHashFromBuild, fakeDrv),
                     (Build, newDrv)
                   ]

    it "tries null once on inconclusive fake-hash probe and keeps original error when null also fails" do
      let hashErr = "stderr did not split as expected: network timeout"
      (res, finalContents, calls) <-
        runVendorCase nonNullDrv oldHash [Left hashErr] [Left "nix build failed.\nnull failed"]
      res `shouldBe` Left hashErr
      finalContents `shouldBe` nonNullDrv
      calls
        `shouldBe` [ (GetVendorHash, nonNullDrv),
                     (GetHashFromBuild, fakeDrv),
                     (Build, nullDrv)
                   ]

    it "falls back to a single null build on non-null to null transition regardless of stderr wording" do
      let deleteVendorErr = "vendor folder already exists, please set 'deleteVendor = true;' or remove it"
      (res, finalContents, calls) <-
        runVendorCase nonNullDrv oldHash [Left deleteVendorErr] [Right ()]
      res `shouldBe` Right ()
      finalContents `shouldBe` nullDrv
      calls
        `shouldBe` [ (GetVendorHash, nonNullDrv),
                     (GetHashFromBuild, fakeDrv),
                     (Build, nullDrv)
                   ]

    it "runs a single build on null pass" do
      (res, finalContents, calls) <-
        runVendorCase nullDrv "null" [] [Right ()]
      res `shouldBe` Right ()
      finalContents `shouldBe` nullDrv
      calls
        `shouldBe` [ (GetVendorHash, nullDrv),
                     (Build, nullDrv)
                   ]

    let mkDrvWithOther vendorHashExpr =
          "buildGoModule {\n  pname = \"demo\";\n  vendorHash = " <> vendorHashExpr <> ";\n  other = null;\n}\n"
        nullWithOtherDrv = mkDrvWithOther "null"
        fakeWithOtherDrv = mkDrvWithOther ("\"" <> fakeSha256 <> "\"")
        newWithOtherDrv = mkDrvWithOther ("\"" <> newHash <> "\"")

    it "rewrites only vendorHash on null to non-null transition" do
      (res, finalContents, calls) <-
        runVendorCase nullWithOtherDrv "null" [Right newHash] [Left "nix build failed.\nvendor missing", Right ()]
      res `shouldBe` Right ()
      finalContents `shouldBe` newWithOtherDrv
      calls
        `shouldBe` [ (GetVendorHash, nullWithOtherDrv),
                     (Build, nullWithOtherDrv),
                     (GetHashFromBuild, fakeWithOtherDrv),
                     (Build, newWithOtherDrv)
                   ]

    it "restores original on null to non-null probe failure" do
      let hashErr = "stderr did not split as expected: extraction failed"
      (res, finalContents, calls) <-
        runVendorCase nullWithOtherDrv "null" [Left hashErr] [Left "nix build failed.\nvendor missing"]
      res `shouldBe` Left hashErr
      finalContents `shouldBe` nullWithOtherDrv
      calls
        `shouldBe` [ (GetVendorHash, nullWithOtherDrv),
                     (Build, nullWithOtherDrv),
                     (GetHashFromBuild, fakeWithOtherDrv)
                   ]

    it "refuses ambiguous vendorHash assignments without editing or probing" do
      let ambiguousDrv =
            "buildGoModule {\n  vendorHash = "
              <> oldHash
              <> ";\n  nested = { vendorHash = "
              <> oldHash
              <> "; };\n}\n"
      (res, finalContents, calls) <-
        runVendorCase ambiguousDrv oldHash [] []
      res `shouldSatisfy` isLeft
      finalContents `shouldBe` ambiguousDrv
      calls `shouldBe` [(GetVendorHash, ambiguousDrv)]

    it "fails closed on commented vendorHash with dotted vendorHash suffix without editing or probing" do
      let commentedWithDottedDrv =
            "buildGoModule {\n  vendorHash = /* pin */ "
              <> oldHash
              <> ";\n  passthru.example.vendorHash = "
              <> oldHash
              <> ";\n}\n"
      (res, finalContents, calls) <-
        runVendorCase commentedWithDottedDrv oldHash [Left "build succeeded unexpectedly"] [Right ()]
      res `shouldSatisfy` isLeft
      finalContents `shouldBe` commentedWithDottedDrv
      calls `shouldBe` [(GetVendorHash, commentedWithDottedDrv)]

    it "fails closed when another candidate vendorHash assignment cannot be resolved" do
      let unresolvedWithNestedDrv =
            "buildGoModule {\n  vendorHash = /* pin */ "
              <> oldHash
              <> ";\n  nested = { vendorHash = "
              <> oldHash
              <> "; };\n}\n"
      (res, finalContents, calls) <-
        runVendorCase unresolvedWithNestedDrv oldHash [Left "build succeeded unexpectedly"] [Right ()]
      res `shouldSatisfy` isLeft
      finalContents `shouldBe` unresolvedWithNestedDrv
      calls `shouldBe` [(GetVendorHash, unresolvedWithNestedDrv)]
