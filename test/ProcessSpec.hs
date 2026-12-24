{-# LANGUAGE OverloadedStrings #-}

module ProcessSpec where

import qualified Data.Text as T
import qualified Nix
import OurPrelude
import qualified Process as P
import qualified System.Process.Typed as TP
import Test.Hspec

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  let testProc = TP.shell "whatever"
  let runTestProc input = run . runError @TP.ExitCodeException . P.runPure input

  describe "read_" do
    it "gives Left with ExitCodeException under runPure with ExitFailure" do
      let result = runTestProc [(ExitFailure 1, "", "")] (P.read_ testProc)
      first TP.eceExitCode result `shouldBe` Left (ExitFailure 1)

  describe "ReadInterleaved" do
    it "concatenates stdout and stderr under runPure" do
      let result = runTestProc [(ExitSuccess, "foo", "bar")] (P.readInterleaved testProc)
      first TP.eceExitCode result `shouldBe` Right (ExitSuccess, "foobar")

  describe "Nix.readLastLogLines" do
    it "retains the last 30 lines of a large mixed-stream log with a final unterminated line" do
      let script =
            "i=1; while [ \"$i\" -le 2000 ]; do "
              <> "printf 'out-%d-0123456789abcdef0123456789abcdef\\n' \"$i\"; "
              <> "printf 'err-%d-0123456789abcdef0123456789abcdef\\n' \"$i\" >&2; "
              <> "i=$((i + 1)); done; "
              <> "printf 'final-unterminated-line' >&2"
          expectedLines =
            "err-1986-0123456789abcdef0123456789abcdef"
              : concat
                [ [ "out-" <> tshow i <> "-0123456789abcdef0123456789abcdef",
                    "err-" <> tshow i <> "-0123456789abcdef0123456789abcdef"
                  ]
                | i <- [1987 .. 2000 :: Int]
                ]
              ++ ["final-unterminated-line"]
      res <- runExceptT (Nix.readLastLogLines 30 (TP.shell script))
      res `shouldBe` Right (T.unlines expectedLines)

    it "preserves exact interleaving order of sequential stdout and stderr writes" do
      res <-
        runExceptT $
          Nix.readLastLogLines
            30
            (TP.shell "printf 'out1\\n'; printf 'err1\\n' >&2; printf 'out2\\n'; printf 'err2\\n' >&2")
      res `shouldBe` Right "out1\nerr1\nout2\nerr2\n"

    it "returns Left with ExitCodeException on non-zero exit and preserves <|> fallback" do
      res <-
        runExceptT $
          Nix.readLastLogLines
            30
            (TP.shell "printf 'boom\\n' >&2; exit 42")
      case res of
        Right txt -> expectationFailure ("Expected Left, got Right: " <> T.unpack txt)
        Left errMsg -> do
          T.isInfixOf "ExitFailure 42" errMsg `shouldBe` True
          T.isInfixOf "boom" errMsg `shouldBe` True

      fallbackRes <-
        runExceptT $
          (Nix.readLastLogLines 30 (TP.shell "exit 1") >> pure ("primary" :: Text))
            <|> pure ("fallback" :: Text)
      fallbackRes `shouldBe` Right "fallback"
