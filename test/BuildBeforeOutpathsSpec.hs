{-# LANGUAGE OverloadedStrings #-}

module BuildBeforeOutpathsSpec where

import Control.Monad.Except (runExceptT)
import qualified Data.Set as S
import qualified Data.Vector as V
import qualified Nix
import qualified Outpaths
import qualified Skiplist
import Test.Hspec
import qualified Update

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "Skiplist.isPythonDerivation" do
    it "detects derivations using buildPythonPackage" do
      Skiplist.isPythonDerivation "python3Packages.buildPythonPackage rec { pname = \"foo\"; }" `shouldBe` True
      Skiplist.isPythonDerivation "{ version = \"1.0\"; } # buildPythonPackage" `shouldBe` True

    it "returns False for non-Python derivations" do
      Skiplist.isPythonDerivation "stdenv.mkDerivation rec { pname = \"demo\"; }" `shouldBe` False
      Skiplist.isPythonDerivation "{ version = \"1.0\"; }" `shouldBe` False

    it "preserves Skiplist.python threshold behavior at 100 vs 101" do
      let pyDrv = "buildPythonPackage { pname = \"demo\"; }"
      res100 <- runExceptT (Skiplist.python 100 pyDrv)
      res101 <- runExceptT (Skiplist.python 101 pyDrv)
      res100 `shouldBe` Right ()
      res101 `shouldBe` Left "Python package with too many package rebuilds 101  > 100"

  describe "Outpaths.attrPathOutpathsChanged" do
    let baseDemo =
          Outpaths.ResultLine
            "demo"
            "x86_64-linux"
            ( V.fromList
                [ Outpaths.Outpath (Just "doc") "/nix/store/aaa-demo-1.0-doc",
                  Outpaths.Outpath Nothing "/nix/store/bbb-demo-1.0"
                ]
            )
        baseOther =
          Outpaths.ResultLine
            "dep1"
            "x86_64-linux"
            (V.fromList [Outpaths.Outpath Nothing "/nix/store/ccc-dep1-fixed"])
        baselineSet = S.fromList [baseDemo, baseOther]

    it "returns Just True when the target attrPath outpath changed" do
      let editedDemo =
            Outpaths.ResultLine
              "demo"
              "x86_64-linux"
              ( V.fromList
                  [ Outpaths.Outpath Nothing "/nix/store/ddd-demo-2.0",
                    Outpaths.Outpath (Just "doc") "/nix/store/eee-demo-2.0-doc"
                  ]
              )
      Outpaths.attrPathOutpathsChanged "demo" baselineSet [editedDemo] `shouldBe` Just True

    it "returns Just False when the target attrPath outpath is unchanged regardless of output order (zero case)" do
      let sameDemoReordered =
            Outpaths.ResultLine
              "demo"
              "x86_64-linux"
              ( V.fromList
                  [ Outpaths.Outpath Nothing "/nix/store/bbb-demo-1.0",
                    Outpaths.Outpath (Just "doc") "/nix/store/aaa-demo-1.0-doc"
                  ]
              )
      Outpaths.attrPathOutpathsChanged "demo" baselineSet [sameDemoReordered] `shouldBe` Just False

    it "returns Nothing when attrPath is absent from mergeBaseOutpathSet" do
      let evaluatedMissing =
            Outpaths.ResultLine
              "missingPkg"
              "x86_64-linux"
              (V.fromList [Outpaths.Outpath Nothing "/nix/store/fff-missing-2.0"])
      Outpaths.attrPathOutpathsChanged "missingPkg" baselineSet [evaluatedMissing] `shouldBe` Nothing

    it "returns Nothing when single-attribute evaluation returns no matching entries" do
      Outpaths.attrPathOutpathsChanged "demo" baselineSet [] `shouldBe` Nothing

  describe "Nix.parseAttrPathOutpathsJson" do
    it "parses single-attribute outpath JSON into ResultLine values" do
      let raw =
            "[{\"arch\":\"x86_64-linux\",\"outpaths\":[{\"name\":null,\"path\":\"/nix/store/bbb-demo-2.0\"},{\"name\":\"doc\",\"path\":\"/nix/store/aaa-demo-2.0-doc\"}]}]"
      Nix.parseAttrPathOutpathsJson "demo" raw
        `shouldBe` Right
          [ Outpaths.ResultLine
              "demo"
              "x86_64-linux"
              ( V.fromList
                  [ Outpaths.Outpath Nothing "/nix/store/bbb-demo-2.0",
                    Outpaths.Outpath (Just "doc") "/nix/store/aaa-demo-2.0-doc"
                  ]
              )
          ]

    it "returns an empty list when nix-instantiate evaluates to null" do
      Nix.parseAttrPathOutpathsJson "missingPkg" "null" `shouldBe` Right []

    it "returns Left on malformed JSON" do
      case Nix.parseAttrPathOutpathsJson "demo" "not-json" of
        Left _ -> pure ()
        Right res -> expectationFailure ("Expected Left, got Right " <> show res)

  describe "Update.decideBuildOutpathsOrder" do
    let nonPyDrv = "stdenv.mkDerivation { pname = \"demo\"; }"
        pyDrv = "buildPythonPackage { pname = \"demo\"; }"

    it "keeps default OutpathsThenBuild when experimental opt-in is disabled" do
      Update.decideBuildOutpathsOrder False True nonPyDrv (Just True)
        `shouldBe` Update.OutpathsThenBuild

    it "enters BuildThenOutpaths when opt-in is enabled, calcOutpaths is True, non-Python, and outpath changed" do
      Update.decideBuildOutpathsOrder True True nonPyDrv (Just True)
        `shouldBe` Update.BuildThenOutpaths

    it "falls back to OutpathsThenBuild for Python packages (protecting python101)" do
      Update.decideBuildOutpathsOrder True True pyDrv (Just True)
        `shouldBe` Update.OutpathsThenBuild

    it "falls back to OutpathsThenBuild when target outpath did not change (protecting zero)" do
      Update.decideBuildOutpathsOrder True True nonPyDrv (Just False)
        `shouldBe` Update.OutpathsThenBuild

    it "falls back to OutpathsThenBuild when precheck is Nothing (missing attrPath or eval error)" do
      Update.decideBuildOutpathsOrder True True nonPyDrv Nothing
        `shouldBe` Update.OutpathsThenBuild

    it "falls back to OutpathsThenBuild when calcOutpaths is False" do
      Update.decideBuildOutpathsOrder True False nonPyDrv (Just True)
        `shouldBe` Update.OutpathsThenBuild

    it "documents the both-fail counterexample: opt-in cannot detect unrelated full-tree eval errors before Nix.build" do
      -- When an edit changes the target non-Python package's outpath (precheckChanged = Just True)
      -- and also breaks full-tree evaluation of another attribute, opt-in enters BuildThenOutpaths
      -- and reports `nix build failed.` instead of the full-tree evaluation error (`Received ExitFailure 9`).
      -- Default mode (optIn = False) preserves full-tree evaluation precedence.
      Update.decideBuildOutpathsOrder False True nonPyDrv (Just True)
        `shouldBe` Update.OutpathsThenBuild
      Update.decideBuildOutpathsOrder True True nonPyDrv (Just True)
        `shouldBe` Update.BuildThenOutpaths
