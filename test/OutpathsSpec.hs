{-# LANGUAGE OverloadedStrings #-}

module OutpathsSpec where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import qualified Control.Exception as E
import Control.Monad (forM, forM_, replicateM)
import Control.Monad.Except (runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Encoding.Error as T
import qualified Data.Vector as V
import GHC.IO.Encoding (getLocaleEncoding, setLocaleEncoding)
import qualified Git
import qualified NixpkgsUpdate.Tools as Tools
import qualified Outpaths
import System.Directory (createDirectory, createDirectoryIfMissing, createDirectoryLink, doesFileExist, getCurrentDirectory, listDirectory, renameDirectory, withCurrentDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import System.IO (TextEncoding, latin1, mkTextEncoding, utf8)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Process (ProcessStatus (Exited), exitImmediately, forkProcess, getProcessStatus)
import System.Process.Typed (proc, readProcessStdout_, runProcess_)
import Test.Hspec
import Text.Parsec (parse)
import Text.Parser.Char
import Text.Parser.Combinators
import qualified Update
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
    BS.writeFile (cacheDir </> "utf8-v3-deadbeef") bytes
    E.bracket getLocaleEncoding setLocaleEncoding \_ -> do
      setLocaleEncoding encoding
      action

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "worktree cleanup" do
    it "allows pre-cleaning a fresh package path" do
      withSystemTempDirectory "fresh-package" \dir ->
        Git.worktreeRemove (dir </> "missing")

    it "reuses a clean path within a worker, isolates workers, and ignores checkout diagnostics" do
      withTempCacheDir $ \cacheDir ->
        withSystemTempDirectory "outpath-repo" $ \repo ->
          withEnvVar "GIT_CONFIG_GLOBAL" "/dev/null" $
            withEnvVar "NIX_REMOTE" "dummy://" $
              withEnvVar "NIX_PATH" ("nixpkgs=" <> repo) $
                withCurrentDirectory repo do
                  let git args = runProcess_ $ proc Tools.git args
                      opts = Utils.Options False True "fixture" "" False False True True mempty
                      run worker attr = withEnvVar "WORKER_NAME" worker $
                        Update.withWorktree "HEAD" attr (Utils.UpdateEnv attr "1" "2" Nothing opts) do
                          root <- getCurrentDirectory
                          Right clean <- runExceptT Outpaths.currentOutpathBytes
                          writeFile "version.nix" "\"2\""
                          Right edited <- runExceptT Outpaths.currentOutpathSetUncached
                          baselineSet <- either (fail . T.unpack) pure (Outpaths.parseResultsBS clean)
                          V.toList (Outpaths.packageRebuilds (S.difference baselineSet edited)) `shouldBe` ["package"]
                          pure (root, clean)
                  git ["init", "-q"]
                  forM_ ["lib", "pkgs/top-level", "nixos"] $ createDirectoryIfMissing True
                  writeFile "lib/default.nix" "{ inherit (builtins) isAttrs mapAttrs; }"
                  writeFile "mk.nix" "name: derivation { inherit name; system = \"x86_64-linux\"; builder = \"/bin/false\"; }"
                  writeFile "version.nix" "\"1\""
                  writeFile "pkgs/top-level/release.nix" "_: builtins.trace (toString ./.) { package.x86_64-linux = import ../../mk.nix (\"pkg-\" + import ../../version.nix); }"
                  writeFile "nixos/release.nix" "_: { tests.simple-container.x86_64-linux = import ../mk.nix (builtins.baseNameOf (toString ../.)); tests.simple-vm.x86_64-linux = import ../mk.nix (if (builtins.tryEval <nixpkgs/parent-only.nix>).success then \"leaked\" else \"ok\"); }"
                  git ["add", "."]
                  git ["-c", "user.name=fixture", "-c", "user.email=test@example.invalid", "commit", "-qm", "fixture"]
                  parent <- Utils.cacheDir
                  let stale = parent </> "batch-worktrees/worker1"
                  git ["worktree", "add", "-q", "-b", "prior", stale, "HEAD"]
                  renameDirectory stale (parent </> "moved")
                  let other = parent </> "unrelated"
                  git ["worktree", "add", "-q", "-b", "unrelated", other, "HEAD"]
                  renameDirectory other (parent </> "moved-other")
                  first <- run "worker1" "a"
                  registered <- readProcessStdout_ $ proc Tools.git ["worktree", "list", "--porcelain", "-z"]
                  BSL.toStrict registered `shouldSatisfy` BS.isInfixOf "branch refs/heads/unrelated\0"
                  writeFile "parent-only.nix" "true"
                  run "worker1" "b" `shouldReturn` first
                  (root2, bytes2) <- run "worker2" "c"
                  root2 `shouldNotBe` fst first
                  bytes2 `shouldNotBe` snd first
                  names <- listDirectory cacheDir
                  length (filter ("utf8-v3-" `isPrefixOf`) names) `shouldBe` 2
                  -- A symlink must never redirect force removal to another slot.
                  git ["worktree", "add", "-q", "-b", "neighbor", root2, "HEAD"]
                  writeFile (root2 </> "marker") "keep"
                  createDirectoryLink root2 stale
                  run "worker1" "blocked" `shouldThrow` anyIOException
                  doesFileExist (root2 </> "marker") `shouldReturn` True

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
        createDirectory (cacheDir </> "utf8-v3-deadbeef")
        lookupCache `shouldThrow` anyIOException

    it "ignores legacy, empty and corrupt entries" do
      withTempCacheDir \cacheDir -> do
        BS.writeFile (cacheDir </> "deadbeef") encoded
        lookupCache `shouldReturn` Nothing
      forM_ ["", encoded <> BS.singleton 0xff] \bytes ->
        withCachedBytes utf8 bytes $
          lookupCache `shouldReturn` Nothing

    it "returns exactly the writer's bytes regardless of the reader's locale" do
      ascii <- mkTextEncoding "ASCII"
      forM_ [utf8, latin1, ascii] \encoding ->
        withCachedBytes encoding encoded do
          lookupCache `shouldReturn` Just row
          runExceptT (Outpaths.cachedOutpathBytesWith "deadbeef" (throwError "unexpected miss")) `shouldReturn` Right encoded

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
        BS.readFile (cacheDir </> ("utf8-v3-" <> T.unpack rev)) `shouldReturn` payload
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
        BS.readFile (cacheDir </> ("utf8-v3-" <> T.unpack rev)) `shouldReturn` payload
        entries <- listDirectory cacheDir
        filter (".tmp." `isInfixOf`) entries `shouldBe` []

    it "leaves no corrupt cache file or stray temp file when evaluation fails" do
      withTempCacheDir \cacheDir -> do
        let rev = "badrev123456"
            payload = "ok.x86_64-linux  /nix/store/good\n"
        r1 <- runExceptT $ Outpaths.cachedOutpathBytesWith rev (throwError "eval failed")
        r1 `shouldBe` Left "eval failed"
        doesFileExist (cacheDir </> ("utf8-v3-" <> T.unpack rev)) `shouldReturn` False
        entriesAfterFail <- listDirectory cacheDir
        filter (".tmp." `isInfixOf`) entriesAfterFail `shouldBe` []

        -- Subsequent caller cleanly evaluates and writes cache.
        r2 <- runExceptT $ Outpaths.cachedOutpathBytesWith rev (pure payload)
        r2 `shouldBe` Right payload
        BS.readFile (cacheDir </> ("utf8-v3-" <> T.unpack rev)) `shouldReturn` payload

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
        doesFileExist (cacheDir </> ("utf8-v3-" <> T.unpack rev)) `shouldReturn` False
        entriesAfterKill <- listDirectory cacheDir
        filter (".tmp." `isInfixOf`) entriesAfterKill `shouldBe` []

        -- Subsequent caller acquires the released lock and populates cache.
        r <- runExceptT $ Outpaths.cachedOutpathBytesWith rev (pure payload)
        r `shouldBe` Right payload
        BS.readFile (cacheDir </> ("utf8-v3-" <> T.unpack rev)) `shouldReturn` payload
