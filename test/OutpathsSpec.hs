{-# LANGUAGE OverloadedStrings #-}

module OutpathsSpec where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import qualified Control.Exception as E
import Control.Monad (forM, forM_, replicateM)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Encoding.Error as T
import qualified Data.Vector as V
import GHC.IO.Encoding (getLocaleEncoding, setLocaleEncoding)
import qualified Outpaths
import System.Directory (createDirectory, doesFileExist, listDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import System.IO (TextEncoding, latin1, mkTextEncoding, utf8)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Process (ProcessStatus (Exited), exitImmediately, forkProcess, getProcessStatus)
import Test.Hspec
import Text.Parsec (parse)
import Text.Parser.Char
import Text.Parser.Combinators
import qualified Utils

-- Reference copy of the original Parsec parser for differential parity checks.
data RefOutpath = RefOutpath (Maybe T.Text) T.Text
  deriving (Eq, Ord, Show)

data RefResultLine = RefResultLine
  { refPackage :: T.Text,
    refArchitecture :: T.Text,
    refOutpaths :: V.Vector RefOutpath
  }
  deriving (Eq, Ord, Show)

refParseResults :: (CharParsing m) => m (S.Set RefResultLine)
refParseResults = S.fromList <$> refParseResultLine `sepEndBy` newline

refParseResultLine :: (CharParsing m) => m RefResultLine
refParseResultLine =
  RefResultLine
    <$> (T.dropWhileEnd (== '.') <$> refParseAttrpath)
    <*> refParseArchitecture
    <* spaces
    <*> refParseOutpaths

refParseAttrpath :: (CharParsing m) => m T.Text
refParseAttrpath = T.concat <$> many (try refParseAttrpathPart)

refParseAttrpathPart :: (CharParsing m) => m T.Text
refParseAttrpathPart = T.snoc <$> (T.pack <$> many (noneOf ". ")) <*> char '.'

refParseArchitecture :: (CharParsing m) => m T.Text
refParseArchitecture = T.pack <$> many (noneOf " ")

refParseOutpaths :: (CharParsing m) => m (V.Vector RefOutpath)
refParseOutpaths = V.fromList <$> (refParseOutpath `sepBy1` char ';')

refParseOutpath :: (CharParsing m) => m RefOutpath
refParseOutpath =
  RefOutpath
    <$> optional (try (T.pack <$> (many (noneOf "=\n") <* char '=')))
    <*> (T.pack <$> many (noneOf ";\n"))

refDiffSummary :: BS.ByteString -> BS.ByteString -> (Int, Int, [T.Text])
refDiffSummary beforeBS afterBS =
  case ( parse refParseResults "outpath" (T.decodeUtf8With T.lenientDecode beforeBS),
         parse refParseResults "outpath" (T.decodeUtf8With T.lenientDecode afterBS)
       ) of
    (Right beforeSet, Right afterSet) ->
      let diff = S.difference beforeSet afterSet
          pkgs = V.toList $ V.uniq $ V.fromList $ sortText $ fmap refPackage (S.toList diff)
       in (S.size diff, length pkgs, pkgs)
    (l, r) -> error $ "reference parse failed: " <> show (l, r)
  where
    sortText = S.toList . S.fromList

newDiffSummary :: BS.ByteString -> BS.ByteString -> (Int, Int, [T.Text])
newDiffSummary beforeBS afterBS =
  case (Outpaths.parseResultsBS beforeBS, Outpaths.parseResultsBS afterBS) of
    (Right beforeSet, Right afterSet) ->
      let diff = S.difference beforeSet afterSet
       in (S.size diff, Outpaths.numPackageRebuilds diff, V.toList (Outpaths.packageRebuilds diff))
    (l, r) -> error $ "new parse failed: " <> show (l, r)

expectParity :: BS.ByteString -> BS.ByteString -> Expectation
expectParity beforeBS afterBS =
  newDiffSummary beforeBS afterBS `shouldBe` refDiffSummary beforeBS afterBS

withEnvVar :: String -> String -> IO a -> IO a
withEnvVar key val action =
  E.bracket
    (lookupEnv key <* setEnv key val)
    (\old -> maybe (unsetEnv key) (setEnv key) old)
    (const action)

withTempCacheDir :: (FilePath -> IO a) -> IO a
withTempCacheDir action =
  withSystemTempDirectory "outpaths-cache-test" \dir ->
    withEnvVar "CACHE_DIRECTORY" dir do
      cacheDir <- Utils.outpathCacheDir
      action cacheDir

withCachedBytes :: TextEncoding -> BS.ByteString -> IO a -> IO a
withCachedBytes encoding bytes action =
  withTempCacheDir \cacheDir -> do
    BS.writeFile (cacheDir </> "deadbeef") bytes
    E.bracket getLocaleEncoding setLocaleEncoding \_ -> do
      setLocaleEncoding encoding
      action

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "parseResultsBS" do
    it "treats column padding width changes as identical" do
      let baseline = "haskellPackages.foo.x86_64-linux    doc=/nix/store/aaa-doc;/nix/store/bbb\n"
          edited = "haskellPackages.foo.x86_64-linux                doc=/nix/store/aaa-doc;/nix/store/bbb\n"
      newDiffSummary baseline edited `shouldBe` (0, 0, [])
      expectParity baseline edited

    it "handles trailing newlines identically to Parsec" do
      let withNl = "foo.x86_64-linux  /nix/store/aaa\n"
          withoutNl = "foo.x86_64-linux  /nix/store/aaa"
      expectParity withNl withNl
      expectParity withoutNl withoutNl
      expectParity withNl withoutNl
      expectParity withoutNl withNl

    it "handles empty input identically to Parsec" do
      let normalRow = "foo.x86_64-linux  /nix/store/aaa\n"
      expectParity "" ""
      expectParity "" normalRow
      expectParity normalRow ""

    it "returns an empty package name for dotless attributes" do
      let baseline = "x86_64-linux  /nix/store/aaa\n"
          edited = "x86_64-linux  /nix/store/bbb\n"
      newDiffSummary baseline edited `shouldBe` (1, 1, [""])
      expectParity baseline edited

    it "detects multi-output line changes and deduplicates packages across architectures" do
      let baseline =
            BS.intercalate
              "\n"
              [ "haskellPackages.foo.x86_64-linux   doc=/nix/store/a-doc;/nix/store/a",
                "haskellPackages.foo.aarch64-linux  doc=/nix/store/b-doc;/nix/store/b",
                "bar.x86_64-linux                   /nix/store/c"
              ]
              <> "\n"
          edited =
            BS.intercalate
              "\n"
              [ "haskellPackages.foo.x86_64-linux   doc=/nix/store/a2-doc;/nix/store/a2",
                "haskellPackages.foo.aarch64-linux  doc=/nix/store/b2-doc;/nix/store/b2",
                "bar.x86_64-linux                   /nix/store/c"
              ]
              <> "\n"
      newDiffSummary baseline edited `shouldBe` (2, 1, ["haskellPackages.foo"])
      expectParity baseline edited

    it "matches Parsec on interleaved ASCII and non-ASCII stderr lines" do
      let clean = "foo.x86_64-linux  /nix/store/aaa\nbar.x86_64-linux  /nix/store/bbb\n"
          withAsciiWarn =
            "warning: Nix search path entry '/missing' does not exist, ignoring\n"
              <> "foo.x86_64-linux  /nix/store/aaa\n"
              <> "bar.x86_64-linux  /nix/store/ccc\n"
          withUnicodeWarn =
            T.encodeUtf8 "trace: \x2018foo\x2019 is deprecated\n"
              <> "foo.x86_64-linux  /nix/store/aaa\n"
              <> "bar.x86_64-linux  /nix/store/ccc\n"
          withSpacelessStderr =
            "stderr-token\n"
              <> "foo.x86_64-linux  /nix/store/aaa\n"
              <> "bar.x86_64-linux  /nix/store/ccc\n"
      expectParity clean withAsciiWarn
      expectParity withAsciiWarn clean
      expectParity clean withUnicodeWarn
      expectParity withUnicodeWarn clean
      expectParity clean withSpacelessStderr
      expectParity withSpacelessStderr clean

    it "matches Parsec on extra blank lines vs normal edited row" do
      let edited = "foo.x86_64-linux  /nix/store/aaa\n"
      expectParity "foo.x86_64-linux  /nix/store/aaa\n\n" edited
      expectParity "\nfoo.x86_64-linux  /nix/store/aaa\n" edited
      expectParity "foo.x86_64-linux  /nix/store/aaa\n\nbar.x86_64-linux  /nix/store/bbb\n" edited

    it "matches Parsec on a tab in place of column padding vs normal edited row" do
      let baseline = "foo.x86_64-linux\t/nix/store/aaa\n"
          edited = "foo.x86_64-linux  /nix/store/aaa\n"
      newDiffSummary baseline edited `shouldBe` (1, 1, ["foo"])
      expectParity baseline edited

    it "matches Parsec on foo..x86_64-linux vs foo.x86_64-linux" do
      let baseline = "foo..x86_64-linux  /nix/store/aaa\n"
          edited = "foo.x86_64-linux  /nix/store/aaa\n"
      newDiffSummary baseline edited `shouldBe` (0, 0, [])
      expectParity baseline edited

    it "matches Parsec on a baseline containing bad\\n\\x00=;\\n" do
      let edited = "foo.x86_64-linux  /nix/store/aaa\n"
      expectParity "bad\n\0=;\n" edited
      expectParity "bad\n\0=;\nfoo.x86_64-linux  /nix/store/aaa\n" edited

    it "uses lenient UTF-8 decoding when parsing non-UTF-8 bytes" do
      let rawWithBadByte = "foo.x86_64-linux  /nix/store/aaa\xff\n"
          edited = "foo.x86_64-linux  /nix/store/bbb\n"
      expectParity rawWithBadByte edited

  describe "lookupOutPathByRev" do
    let lookupCache = Outpaths.lookupOutPathByRev "deadbeef"
        row = "préfix.x86_64-linux  /nix/store/aaa\n"
        encoded = T.encodeUtf8 row

    it "returns Nothing when cache entry is absent" do
      withTempCacheDir \_ ->
        lookupCache `shouldReturn` Nothing

    it "throws IOException when cache entry is a directory" do
      withTempCacheDir \cacheDir -> do
        createDirectory (cacheDir </> "deadbeef")
        lookupCache `shouldThrow` anyIOException

    it "rejects invalid bytes in a UTF-8 locale" do
      withCachedBytes utf8 (encoded <> BS.singleton 0xff) $
        lookupCache `shouldThrow` anyIOException

    it "rejects UTF-8 outside the ASCII range in the C locale" do
      ascii <- mkTextEncoding "ASCII"
      withCachedBytes ascii encoded $
        lookupCache `shouldThrow` anyIOException

    it "decodes non-ASCII cache entries using the locale encoding" do
      withCachedBytes utf8 encoded $
        lookupCache `shouldReturn` Just row
      withCachedBytes latin1 "pr\233fix.x86_64-linux  /nix/store/aaa\n" $
        lookupCache `shouldReturn` Just row

  describe "cachedOutpathBytesWith singleflight and atomic writes" do
    it "runs evaluation once for 4 concurrent Haskell threads on a cold rev" do
      withTempCacheDir \cacheDir -> do
        evalCount <- newIORef (0 :: Int)
        let payload = "foo.x86_64-linux  /nix/store/aaa\nbar.x86_64-linux  /nix/store/bbb\n"
            rev = "0123456789abcdef"
        dones <- replicateM 4 newEmptyMVar
        forM_ dones \done ->
          forkIO do
            res <- runExceptT $ Outpaths.cachedOutpathBytesWith rev do
              liftIO do
                atomicModifyIORef' evalCount (\n -> (n + 1, ()))
                threadDelay 80000
              pure payload
            putMVar done res
        results <- mapM takeMVar dones
        readIORef evalCount `shouldReturn` 1
        results `shouldBe` replicate 4 (Right payload)
        BS.readFile (cacheDir </> T.unpack rev) `shouldReturn` payload
        entries <- listDirectory cacheDir
        filter (".tmp." `isInfixOf`) entries `shouldBe` []

    it "runs evaluation once across 4 concurrent OS processes using flock" do
      withTempCacheDir \cacheDir -> do
        let payload = "pkg.x86_64-linux  doc=/nix/store/doc;/nix/store/out\n"
            rev = "fedcba9876543210"
            counterFile = cacheDir </> "evals.log"
            workerCount = 4 :: Int
        pids <- forM [1 .. workerCount] \i ->
          forkProcess do
            res <- runExceptT $ Outpaths.cachedOutpathBytesWith rev do
              liftIO do
                BS.appendFile counterFile "1\n"
                threadDelay 150000
              pure payload
            case res of
              Right bs -> BS.writeFile (cacheDir </> ("worker-" <> show i <> ".out")) bs
              Left err -> BS.writeFile (cacheDir </> ("worker-" <> show i <> ".err")) (T.encodeUtf8 err)
            exitImmediately ExitSuccess
        statuses <- forM pids \pid -> getProcessStatus True False pid
        statuses `shouldBe` replicate workerCount (Just (Exited ExitSuccess))
        evalLines <- BS.readFile counterFile
        length (BS.split 10 evalLines) `shouldBe` 2 -- exactly one "1\n" line
        forM_ [1 .. workerCount] \i ->
          BS.readFile (cacheDir </> ("worker-" <> show i <> ".out")) `shouldReturn` payload
        BS.readFile (cacheDir </> T.unpack rev) `shouldReturn` payload
        entries <- listDirectory cacheDir
        filter (".tmp." `isInfixOf`) entries `shouldBe` []

    it "leaves no corrupt cache file or stray temp file when evaluation fails" do
      withTempCacheDir \cacheDir -> do
        let rev = "badrev123456"
            payload = "ok.x86_64-linux  /nix/store/good\n"
        r1 <- runExceptT $ Outpaths.cachedOutpathBytesWith rev (throwError "eval failed")
        r1 `shouldBe` Left "eval failed"
        doesFileExist (cacheDir </> T.unpack rev) `shouldReturn` False
        entriesAfterFail <- listDirectory cacheDir
        filter (".tmp." `isInfixOf`) entriesAfterFail `shouldBe` []

        -- Subsequent caller cleanly evaluates and writes cache.
        r2 <- runExceptT $ Outpaths.cachedOutpathBytesWith rev (pure payload)
        r2 `shouldBe` Right payload
        BS.readFile (cacheDir </> T.unpack rev) `shouldReturn` payload

    it "releases lock and leaves no stray files when interrupted by an async exception" do
      withTempCacheDir \cacheDir -> do
        let rev = "interruptedrev"
            payload = "recovered.x86_64-linux  /nix/store/recovered\n"
        started <- newEmptyMVar
        finished <- newEmptyMVar
        tid <- forkIO do
          (_ :: Either E.SomeException (Either T.Text BS.ByteString)) <-
            E.try $ runExceptT $ Outpaths.cachedOutpathBytesWith rev do
              liftIO do
                putMVar started ()
                threadDelay 5000000
              pure "should-never-be-written\n"
          putMVar finished ()
        takeMVar started
        killThread tid
        takeMVar finished
        doesFileExist (cacheDir </> T.unpack rev) `shouldReturn` False
        entriesAfterKill <- listDirectory cacheDir
        filter (".tmp." `isInfixOf`) entriesAfterKill `shouldBe` []

        -- Subsequent caller acquires the released lock and populates cache.
        r <- runExceptT $ Outpaths.cachedOutpathBytesWith rev (pure payload)
        r `shouldBe` Right payload
        BS.readFile (cacheDir </> T.unpack rev) `shouldReturn` payload
