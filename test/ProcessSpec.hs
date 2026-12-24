{-# LANGUAGE OverloadedStrings #-}

module ProcessSpec where

import OurPrelude
import qualified Process as P
import qualified System.Process.Typed as TP
import System.Timeout (timeout)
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

  describe "RunSilent" do
    it "returns mocked ExitSuccess and ExitFailure 124 under runPure" do
      let result =
            runTestProc
              [(ExitSuccess, "ignored-out", "ignored-err"), (ExitFailure 124, "timeout-out", "timeout-err")]
              ((,) <$> P.runSilent testProc <*> P.runSilent testProc)
      first TP.eceExitCode result `shouldBe` Right (ExitSuccess, ExitFailure 124)

    it "succeeds without SIGPIPE on large stdout and stderr writes under runIO" do
      let largeWriteProc =
            TP.shell "dd if=/dev/zero bs=65536 count=32 && dd if=/dev/zero bs=65536 count=32 >&2"
      exitCode <- runM . P.runIO $ P.runSilent largeWriteProc
      exitCode `shouldBe` ExitSuccess

    it "overrides a nonempty stdin stream with immediate EOF under runIO" do
      let nonemptyStdinProc =
            TP.setStdin (TP.byteStringInput "unexpected-stdin\n") $
              TP.shell "bytes=$(dd bs=1 count=1 2>/dev/null) && test -z \"$bytes\""
      mExitCode <- timeout 5000000 $ runM . P.runIO $ P.runSilent nonemptyStdinProc
      mExitCode `shouldBe` Just ExitSuccess
