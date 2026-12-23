{-# LANGUAGE OverloadedStrings #-}

module ProcessSpec where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import OurPrelude
import qualified Process as P
import System.IO (hClose)
import System.IO.Temp (withSystemTempFile)
import qualified System.Process.Typed as TP
import Test.Hspec

main :: IO ()
main = hspec spec

legacyLastLines ::
  Int ->
  ProcessConfig stdin stdoutIgnored stderrIgnored ->
  IO (Either Text Text)
legacyLastLines n pc =
  runExceptT $
    ourReadProcessInterleaved_ pc
      & fmap (T.lines >>> reverse >>> take n >>> reverse >>> T.unlines)

assertBytesParity :: Int -> BS.ByteString -> IO Text
assertBytesParity n bytes =
  withSystemTempFile "last-lines-test" $ \path h -> do
    hClose h
    BS.writeFile path bytes
    let pc = TP.proc "cat" [path]
    expected <- legacyLastLines n pc
    actual <- runExceptT (ourReadProcessInterleavedLastLines_ n pc)
    actual `shouldBe` expected
    case actual of
      Right txt -> pure txt
      Left errMsg -> expectationFailure ("Expected Right, got Left: " <> T.unpack errMsg) >> pure ""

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

  describe "ourReadProcessInterleavedLastLines_" do
    it "handles empty output" do
      txt <- assertBytesParity 30 BS.empty
      txt `shouldBe` ""

    it "handles fewer than 30 lines with trailing newline" do
      txt <- assertBytesParity 30 "line1\nline2\nline3\n"
      txt `shouldBe` "line1\nline2\nline3\n"

    it "handles fewer than 30 lines without trailing newline" do
      txt <- assertBytesParity 30 "line1\nline2\nline3"
      txt `shouldBe` "line1\nline2\nline3\n"

    it "handles more than 30 lines with and without trailing newline" do
      let lines50 = BS.intercalate "\n" [BS.pack (map (fromIntegral . fromEnum) ("line-" <> show i)) | i <- [1 .. 50 :: Int]]
      txtWithNl <- assertBytesParity 30 (lines50 <> "\n")
      length (T.lines txtWithNl) `shouldBe` 30
      T.isPrefixOf "line-21\n" txtWithNl `shouldBe` True
      T.isSuffixOf "line-50\n" txtWithNl `shouldBe` True

      txtWithoutNl <- assertBytesParity 30 lines50
      txtWithoutNl `shouldBe` txtWithNl

    it "handles maxLines <= 0 while draining output" do
      txt0 <- assertBytesParity 0 (BS.replicate (100 * 1024) 97 <> "\n")
      txt0 `shouldBe` ""
      txtNeg <- assertBytesParity (-5) "a\nb\nc\n"
      txtNeg `shouldBe` ""

    it "preserves trailing blank lines" do
      txt1 <- assertBytesParity 30 "\n"
      txt1 `shouldBe` "\n"
      txt2 <- assertBytesParity 30 "a\n\n"
      txt2 `shouldBe` "a\n\n"
      txt3 <- assertBytesParity 2 "a\nb\n\n\n"
      txt3 `shouldBe` "\n\n"

    it "preserves CRLF line endings including across 64 KiB chunk boundary" do
      txt1 <- assertBytesParity 30 "a\r\nb\r\nc\r\n"
      txt1 `shouldBe` "a\r\nb\r\nc\r\n"
      let splitCrlf = BS.replicate (64 * 1024 - 1) 120 <> "\r\nsecond\r\n"
      txt2 <- assertBytesParity 30 splitCrlf
      length (T.lines txt2) `shouldBe` 2

    it "matches lenient UTF-8 decoding for invalid/truncated bytes before newlines and across chunk boundaries" do
      let invalidBytes =
            BS.concat
              [ "ok1\n",
                BS.pack [0xc3, 10],
                BS.pack [0xe2, 0x82, 10],
                BS.pack [0xff, 0xfe, 10],
                BS.pack [0x80, 10],
                "tail-",
                BS.pack [0xc3]
              ]
      _ <- assertBytesParity 30 invalidBytes
      _ <- assertBytesParity 3 invalidBytes

      -- Valid 3-byte UTF-8 character (€ = 0xE2 0x82 0xAC) split across a 64 KiB boundary
      let splitUtf8 = BS.replicate (64 * 1024 - 2) 97 <> BS.pack [0xe2, 0x82, 0xac, 10] <> "after\n"
      txt <- assertBytesParity 30 splitUtf8
      T.isSuffixOf "\x20ac\nafter\n" txt `shouldBe` True

    it "handles lines spanning multiple 64 KiB chunks" do
      let longLine = BS.replicate (140 * 1024) 65
      let payload = "before\n" <> longLine <> "\nafter\n"
      txt <- assertBytesParity 2 payload
      length (T.lines txt) `shouldBe` 2
      T.isSuffixOf "\nafter\n" txt `shouldBe` True

    it "skips superseded prefixes in large multi-chunk logs" do
      let lineBytes i = BS.pack (map (fromIntegral . fromEnum) ("log-entry-number-" <> show i <> "-padding-0123456789abcdef\n"))
      let bigLog = BS.concat [lineBytes i | i <- [1 .. 8000 :: Int]]
      txt <- assertBytesParity 30 bigLog
      length (T.lines txt) `shouldBe` 30
      T.isPrefixOf "log-entry-number-7971-" txt `shouldBe` True
      T.isSuffixOf "log-entry-number-8000-padding-0123456789abcdef\n" txt `shouldBe` True

    it "interleaves stdout and stderr" do
      res <-
        runExceptT $
          ourReadProcessInterleavedLastLines_
            30
            (TP.shell "printf 'out1\\n'; printf 'err1\\n' >&2; printf 'out2\\n'; printf 'err2\\n' >&2")
      case res of
        Left errMsg -> expectationFailure ("Expected Right, got Left: " <> T.unpack errMsg)
        Right txt -> do
          let ls = T.lines txt
          length ls `shouldBe` 4
          ls `shouldContain` ["out1"]
          ls `shouldContain` ["err1"]
          ls `shouldContain` ["out2"]
          ls `shouldContain` ["err2"]

    it "returns Left with ExitCodeException on non-zero exit and preserves <|> fallback" do
      res <-
        runExceptT $
          ourReadProcessInterleavedLastLines_
            30
            (TP.shell "printf 'boom\\n' >&2; exit 42")
      case res of
        Right txt -> expectationFailure ("Expected Left, got Right: " <> T.unpack txt)
        Left errMsg -> do
          T.isInfixOf "ExitFailure 42" errMsg `shouldBe` True
          T.isInfixOf "boom" errMsg `shouldBe` True

      fallbackRes <-
        runExceptT $
          (ourReadProcessInterleavedLastLines_ 30 (TP.shell "exit 1") >> pure ("primary" :: Text))
            <|> pure ("fallback" :: Text)
      fallbackRes `shouldBe` Right "fallback"
