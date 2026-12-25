{-# LANGUAGE OverloadedStrings #-}

module OutpathsSpec where

import Control.Exception (SomeException, bracket, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Vector as V
import qualified Git
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude hiding (err, setEnv)
import Outpaths
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable, removeDirectory, removeFile, withCurrentDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink)
import Test.Hspec

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "parseResultsBS" do
    it "parses multi-output, single-output, dotted, and dotless (release-checks) lines identically to Outpaths" do
      let sample =
            BS8.unlines
              [ "haskellPackages.amazonka-dynamodb-streams.x86_64-linux   doc=/nix/store/aaa-doc;/nix/store/bbb-out",
                "\"with.dot\".x86_64-linux                                  /nix/store/ccc-dot",
                "release-checks                                           /nix/store/ddd-checks",
                ""
              ]
          expected =
            S.fromList
              [ ResultLine
                  "haskellPackages.amazonka-dynamodb-streams"
                  "x86_64-linux"
                  ( V.fromList
                      [ Outpath (Just "doc") "/nix/store/aaa-doc",
                        Outpath Nothing "/nix/store/bbb-out"
                      ]
                  ),
                ResultLine
                  "\"with.dot\""
                  "x86_64-linux"
                  (V.singleton (Outpath Nothing "/nix/store/ccc-dot")),
                ResultLine
                  ""
                  "release-checks"
                  (V.singleton (Outpath Nothing "/nix/store/ddd-checks"))
              ]
      parseResultsBS sample `shouldBe` Right expected

    it "returns Left on malformed lines" do
      parseResultsBS "broken_line_without_outpath\n" `shouldSatisfy` isLeft

  describe "splitAttrPathComponents" do
    it "handles quoted dotted attribute components and escapes" do
      splitAttrPathComponents "python313Packages.foo.x86_64-linux"
        `shouldBe` ["python313Packages", "foo", "x86_64-linux"]
      splitAttrPathComponents "\"with.dot\".x86_64-linux"
        `shouldBe` ["with.dot", "x86_64-linux"]
      splitAttrPathComponents "a.\"b\\\"c.d\".e"
        `shouldBe` ["a", "b\"c.d", "e"]

  describe "normPosixPath" do
    it "normalizes slashes, dot, and parent segments" do
      normPosixPath "/a/b/../c//./d/" `shouldBe` "/a/c/d"
      normPosixPath "/../../x" `shouldBe` "/x"
      normPosixPath "a/b/../c" `shouldBe` "a/c"
      normPosixPath "." `shouldBe` "."

  describe "parseGitDiffRawZ & parseGitUntrackedZ" do
    it "parses M/A/D/T and symlink modes cleanly" do
      let raw =
            BS.intercalate
              "\0"
              [ ":100644 100644 1111111 2222222 M",
                "pkgs/by-name/sa/salt/package.nix",
                ":120000 120000 1111111 2222222 M",
                "pkgs/link.nix",
                ":000000 100644 0000000 3333333 A",
                "pkgs/new file.nix",
                ":100644 000000 4444444 0000000 D",
                "pkgs/old.nix",
                ":100644 120000 4444444 5555555 T",
                "pkgs/typechange.nix",
                ""
              ]
      parseGitDiffRawZ raw
        `shouldBe` Right
          [ GitChange ChangeModified "pkgs/by-name/sa/salt/package.nix" False,
            GitChange ChangeModified "pkgs/link.nix" True,
            GitChange ChangeAdded "pkgs/new file.nix" False,
            GitChange ChangeDeleted "pkgs/old.nix" False,
            GitChange ChangeTypeChanged "pkgs/typechange.nix" True
          ]

    it "rejects submodule changes and unsupported status codes for safe fallback" do
      let submod = ":160000 160000 1111111 2222222 M\0sub/mod\0"
          unmerged = ":100644 100644 1111111 2222222 U\0conflict.nix\0"
      parseGitDiffRawZ submod `shouldSatisfy` isLeft
      parseGitDiffRawZ unmerged `shouldSatisfy` isLeft

    it "parses NUL-delimited untracked files as ChangeAdded" do
      parseGitUntrackedZ "a/b.nix\0c d.nix\0"
        `shouldBe` [ GitChange ChangeAdded "a/b.nix" False,
                     GitChange ChangeAdded "c d.nix" False
                   ]

  describe "buildChunkPlan" do
    it "isolates release-checks and nixosTests/tested and produces a total disjoint range partition" do
      let cfg =
            defaultIncrementalConfig
              { icMinTopLevelAttrs = 1,
                icTargetTopChunks = 4,
                icMinAttrsPerTopChunk = 1,
                icMinSubSetAttrs = 3,
                icPythonSubChunks = 2,
                icHaskellSubChunks = 2
              }
          tops = ["a", "b", "c", "d", "e", "f", "g", "h", "nixosTests", "python313Packages", "release-checks", "tested"]
          subs = M.fromList [("python313Packages", ["p1", "p2", "p3", "p4"])]
          plan = buildChunkPlan cfg tops subs
          topRanges = [c | c <- plan, csKind c == ChunkTopRange]
          pyRanges = [c | c <- plan, csKind c == ChunkSubRange]
      map csId (filter csAlwaysDirty plan) `shouldBe` ["c00_release_checks"]
      filter (not . csTrace) plan `shouldSatisfy` (\xs -> map csId xs == ["c00_release_checks"])
      length topRanges `shouldBe` 4
      case topRanges of
        (firstTop : restTop) -> do
          csLo firstTop `shouldBe` ""
          csHi (reverse topRanges !! 0) `shouldBe` ""
          zipWith (\a b -> csHi a == csLo b) topRanges restTop `shouldBe` replicate 3 True
        [] -> expectationFailure "expected non-empty topRanges"
      case pyRanges of
        [p0, p1] -> do
          csLo p0 `shouldBe` ""
          csHi p0 `shouldBe` csLo p1
          csHi p1 `shouldBe` ""
        _ -> expectationFailure ("expected 2 pyRanges, got " <> show (length pyRanges))

  describe "parseStraceLog" do
    it "extracts openat/openat2, getdents64, ENOENT, readlinkat, unfinished/resumed, and -y symlink targets" do
      withSystemTempDirectory "strace-parse-spec" $ \tmpDir -> do
        let repo = tmpDir </> "repo"
            traceFile = tmpDir </> "strace.log"
        createDirectoryIfMissing True (repo </> "pkgs/sub")
        T.writeFile (repo </> "pkgs/a.nix") "\"a\""
        T.writeFile (repo </> "pkgs/real.nix") "\"r\""
        createSymbolicLink "real.nix" (repo </> "pkgs/sym.nix")
        let r = BS8.pack repo
            logLines =
              BS8.unlines
                [ "101 openat2(AT_FDCWD, \"" <> r <> "/pkgs/a.nix\", {flags=O_RDONLY|O_CLOEXEC}, 24) = 5<" <> r <> "/pkgs/a.nix>",
                  "101 openat(AT_FDCWD, \"" <> r <> "/pkgs/sym.nix\", O_RDONLY) = 6<" <> r <> "/pkgs/real.nix>",
                  "101 getdents64(7<" <> r <> "/pkgs/sub>, 0x123, 32768) = 128",
                  "101 newfstatat(AT_FDCWD, \"" <> r <> "/pkgs/missing.nix\", <unfinished ...>",
                  "101 <... newfstatat resumed>0x456, 0) = -1 ENOENT (No such file or directory)",
                  "101 newfstatat(AT_FDCWD, \"" <> r <> "/pkgs/exists_only.nix\", {st_mode=S_IFREG}, 0) = 0",
                  "101 readlinkat(AT_FDCWD, \"" <> r <> "/pkgs/sym.nix\", \"real.nix\", 4096) = 8"
                ]
        BS.writeFile traceFile logLines
        parseStraceLog traceFile r r `shouldThrow` anyIOException
        BS.writeFile traceFile (logLines <> "101 openat(AT_FDCWD, <unfinished ...>\n101 +++ exited with 0 +++\n")
        parseStraceLog traceFile r r `shouldThrow` anyIOException
        BS.writeFile traceFile (logLines <> "101 +++ exited with 0 +++\n")
        deps <- parseStraceLog traceFile r r
        cdContentOpens deps `shouldBe` S.fromList ["pkgs/a.nix", "pkgs/sym.nix", "pkgs/real.nix"]
        cdDirReads deps `shouldBe` S.fromList ["pkgs/sub"]
        cdStatMissing deps `shouldBe` S.fromList ["pkgs/missing.nix"]
        cdStatOnlyExisting deps `shouldBe` S.fromList ["pkgs/exists_only.nix"]
        cdSymlinkReads deps `shouldBe` S.fromList ["pkgs/sym.nix"]

  describe "computeDirtyChunks & shouldFallbackToFull" do
    it "applies sound M/A/D/T rules without false M dir_reads invalidation and enforces fallback thresholds" do
      let mkSpec cid alwaysDirty =
            ChunkSpec cid ChunkTopRange Nothing "" "" [] [] alwaysDirty (not alwaysDirty)
          chunks =
            [ mkSpec "c00" True,
              mkSpec "c01" False,
              mkSpec "c02" False,
              mkSpec "c03" False,
              mkSpec "c04" False
            ]
          metas =
            [ ChunkMeta "c00" 1 5000 True False "digest",
              ChunkMeta "c01" 100 13000 False True "digest",
              ChunkMeta "c02" 100 13000 False True "digest",
              ChunkMeta "c03" 100 13000 False True "digest",
              ChunkMeta "c04" 100 13000 False True "digest"
            ]
          idx =
            InvertedIndex
              (IndexManifest 2 "deadbeef" "/repo" "hash" chunks metas [])
              ( DepTables
                  (M.fromList [("pkgs/a.nix", [1])])
                  (M.fromList [("pkgs", [1, 2, 3, 4]), ("pkgs/sub", [2])])
                  (M.fromList [("pkgs/opt.nix", [3])])
                  (M.fromList [("pkgs/flag.nix", [4])])
                  (M.fromList [("pkgs/link.nix", [2])])
              )
          existsInBase p = pure (p `elem` ["pkgs", "pkgs/sub", "pkgs/a.nix"])
          dirExistsNow p = pure (p `elem` ["pkgs"])
      -- M on pkgs/a.nix must NOT dirty chunks 2,3,4 via dir_reads["pkgs"]!
      dM <- computeDirtyChunks existsInBase dirExistsNow idx [GitChange ChangeModified "pkgs/a.nix" False]
      dM `shouldBe` S.fromList [0, 1]
      -- A in existing subdir pkgs/sub dirties ONLY chunk 2 (+ c00)
      dASub <- computeDirtyChunks existsInBase dirExistsNow idx [GitChange ChangeAdded "pkgs/sub/new.patch" False]
      dASub `shouldBe` S.fromList [0, 2]
      -- A on stat_missing pkgs/opt.nix dirties chunk 3 (stat_missing) + all chunks reading pkgs
      dAOpt <- computeDirtyChunks existsInBase dirExistsNow idx [GitChange ChangeAdded "pkgs/opt.nix" False]
      dAOpt `shouldBe` S.fromList [0, 1, 2, 3, 4]
      -- D on stat_only_existing pkgs/flag.nix dirties chunk 4 + dir_reads["pkgs"]
      dDel <- computeDirtyChunks existsInBase dirExistsNow idx [GitChange ChangeDeleted "pkgs/flag.nix" False]
      dDel `shouldBe` S.fromList [0, 1, 2, 3, 4]
      -- Fallback thresholds: 1/4 pkg chunks = 0.25 <= 0.45 (no fallback); 3/4 = 0.75 > 0.45 (fallback)
      shouldFallbackToFull defaultIncrementalConfig idx (S.fromList [0, 1]) `shouldBe` False
      shouldFallbackToFull defaultIncrementalConfig idx (S.fromList [0, 1, 2, 3]) `shouldBe` True

  describe "end-to-end incremental outpaths soundness (real nix-env + strace)" do
    it "matches unsplit nix-env across leaf edit, eval-time conditional, cancellation, cross-chunk alias, NAR dir, A/D/ENOENT, symlinks, fatal abort, and fallbacks" do
      hasTools <- checkExternalEvalTools
      if not hasTools
        then pure ()
        else withSystemTempDirectory "outpaths-inc-spec" $ \tmpDir -> do
          let repoDir = tmpDir </> "repo"
              cacheDir = tmpDir </> "cache"
              testCfg =
                defaultIncrementalConfig
                  { icMinTopLevelAttrs = 1,
                    icTargetTopChunks = 4,
                    icMinAttrsPerTopChunk = 1,
                    icMinSubSetAttrs = 100,
                    icMaxWorkers = 2,
                    icMaxDirtyFraction = 1.0,
                    icMaxEstWallMs = 600000
                  }
          setupSyntheticFixture repoDir
          withTestEnv tmpDir cacheDir $
            withCurrentDirectory repoDir $ do
              baseRev <- expectRight =<< runExceptT Git.headRev
              -- Ground truth unsplit eval on baseline
              truthBase <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
              withTempFile (repoDir </> ".version-suffix") "ignored\n" $ do
                dirty <- runExceptT (currentOutpathSetWithConfig testCfg)
                dirty `shouldSatisfy` isLeft
              -- Build incremental baseline index via currentOutpathSetWithConfig
              incBase <- expectRight =<< runExceptT (currentOutpathSetWithConfig testCfg)
              incBase `shouldBe` truthBase
              -- Confirm incremental index was actually created
              doesFileExist (indexDirPath (cacheDir </> "outpath") repoDir baseRev </> "COMPLETE")
                `shouldReturn` True

              -- Ignored files can still change a Nix pathExists result.
              withRestoredFile (repoDir </> "pkgs/pkgC.nix") "\"2.0\"\n" $
                withTempFile (repoDir </> ".version-suffix") "update\n" $ do
                  truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                  inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                  inc `shouldBe` truth
                  V.toList (packageRebuilds (S.difference incBase inc)) `shouldContain` ["nixosTests.simple-vm"]

              -- No file events reveal this change. Disabling reuse must skip the warm index.
              withVar "TEST_FORCE_VM_CHANGE" "yes" $
                withVar "NIXPKGS_UPDATE_DISABLE_INCREMENTAL" "1" $
                  withRestoredFile (repoDir </> "pkgs/pkgC.nix") "\"2.0\"\n" $ do
                    truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                    inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                    inc `shouldBe` truth
                    V.toList (packageRebuilds (S.difference incBase inc)) `shouldContain` ["nixosTests.simple-vm"]

              -- Empty directories affect both pathExists and NAR hashing.
              let generated = repoDir </> "pkgs/dirsrc/generated"
              bracket (createDirectoryIfMissing True generated) (const (removeDirectory generated)) $ \_ ->
                withRestoredFile (repoDir </> "pkgs/pkgC.nix") "\"2.0\"\n" $ do
                  truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                  inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                  inc `shouldBe` truth
                  let rebuilt = V.toList (packageRebuilds (S.difference incBase inc))
                  forM_ ["nixosTests.simple-vm", "pkgDirSrc"] $ \pkg -> rebuilt `shouldContain` [pkg]

              -- A truncated clean chunk must trigger the unsplit fallback.
              let vmChunk = indexDirPath (cacheDir </> "outpath") repoDir baseRev </> "chunks/c01_nixos_and_tested.out"
              withRestoredFile vmChunk "" $
                withRestoredFile (repoDir </> "pkgs/pkgC.nix") "\"2.0\"\n" $ do
                  truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                  inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                  inc `shouldBe` truth

              -- 1. Leaf M edit (pkgA): exact parity & rebuild count
              withRestoredFile (repoDir </> "pkgs/pkgA.nix") "\"2.0\"\n" $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                inc `shouldBe` truth
                let diffSet = S.difference incBase inc
                S.member "pkgA" (S.fromList (V.toList (packageRebuilds diffSet))) `shouldBe` True
                S.member "revdepA" (S.fromList (V.toList (packageRebuilds diffSet))) `shouldBe` True

              -- 2. Eval-time conditional (zero .drv edge at baseline!)
              withRestoredFile (repoDir </> "pkgs/pkgD.nix") "{ ver = \"1.0\"; extraFlag = true; }\n" $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                inc `shouldBe` truth
                let rebuilt = S.fromList (V.toList (packageRebuilds (S.difference incBase inc)))
                S.member "pkgCond" rebuilt `shouldBe` True

              -- 3. Cancellation counterexample (if vA == vB then "vm-compatible" else "vm-incompatible")
              withRestoredFile (repoDir </> "pkgs/pkgB.nix") "\"2.0\"\n" $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                inc `shouldBe` truth
                let rebuilt = S.fromList (V.toList (packageRebuilds (S.difference incBase inc)))
                S.member "nixosTests.simple-vm" rebuilt `shouldBe` True

              -- 4. Cross-chunk pointer-identical alias divergence (aaa_orig vs zzz_alias)
              -- At baseline aaa_orig and zzz_alias share the exact same derivation object -> nix-env deduplicates!
              let basePkgs = S.fromList (V.toList (packageRebuilds incBase))
              (S.member "aaa_orig" basePkgs && S.member "zzz_alias" basePkgs) `shouldBe` False
              -- When aaa_orig diverges from zzz_alias, BOTH must appear in edited set!
              withRestoredFile (repoDir </> "pkgs/alias_split.nix") "true\n" $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                inc `shouldBe` truth
                let editedPkgs = S.fromList (V.toList (packageRebuilds inc))
                S.member "aaa_orig" editedPkgs `shouldBe` True
                S.member "zzz_alias" editedPkgs `shouldBe` True

              -- 5. NAR-hashed directory file edit (src = ./pkgs/dirsrc)
              withRestoredFile (repoDir </> "pkgs/dirsrc/hello.txt") "changed-content\n" $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                inc `shouldBe` truth
                let rebuilt = S.fromList (V.toList (packageRebuilds (S.difference incBase inc)))
                S.member "pkgDirSrc" rebuilt `shouldBe` True

              -- 6a. Added untracked file in readDir subdir (dir_reads invalidation)
              withTempFile (repoDir </> "pkgs/dir_read/extra.nix") "\"added\"\n" $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                inc `shouldBe` truth
                let rebuilt = S.fromList (V.toList (packageRebuilds (S.difference incBase inc)))
                S.member "pkgReadDir" rebuilt `shouldBe` True

              -- 6b. Added file previously ENOENT (stat_missing invalidation via builtins.pathExists)
              withTempFile (repoDir </> "pkgs/opt_flag.nix") "true\n" $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                inc `shouldBe` truth
                let rebuilt = S.fromList (V.toList (packageRebuilds (S.difference incBase inc)))
                S.member "pkgOptFlag" rebuilt `shouldBe` True

              -- 6c. Deleted existing file (D event)
              withDeletedFile (repoDir </> "pkgs/dir_read/initial.nix") $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                inc `shouldBe` truth
                let rebuilt = S.fromList (V.toList (packageRebuilds (S.difference incBase inc)))
                S.member "pkgReadDir" rebuilt `shouldBe` True

              -- 7a. Symlink target content edit (strace -y resolved fd capture)
              withRestoredFile (repoDir </> "pkgs/link_target.nix") "\"symlink-v2\"\n" $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                inc `shouldBe` truth
                let rebuilt = S.fromList (V.toList (packageRebuilds (S.difference incBase inc)))
                S.member "pkgSymlink" rebuilt `shouldBe` True

              -- 7b. Symlink repointing (M on symlink itself)
              withRepointedSymlink (repoDir </> "pkgs/link.nix") "link_target_alt.nix" $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                inc `shouldBe` truth
                let rebuilt = S.fromList (V.toList (packageRebuilds (S.difference incBase inc)))
                S.member "pkgSymlink" rebuilt `shouldBe` True

              -- 8. Fatal unknown-meta abort propagation (must fail with Left, never swallow!)
              withRestoredFile (repoDir </> "pkgs/bad_meta.nix") "true\n" $ do
                res <- runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                case res of
                  Right _ -> expectationFailure "Expected fatal unknown-meta abort to fail"
                  Left err -> T.unpack err `shouldContain` "unknown-meta fatal probe"

              -- 9a. Hybrid fallback when dirty fraction > threshold (0.01)
              let fallbackCfg = testCfg {icMaxDirtyFraction = 0.01}
              withRestoredFile (repoDir </> "pkgs/pkgA.nix") "\"3.0\"\n" $ do
                truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig fallbackCfg baseRev)
                inc `shouldBe` truth

              -- 9b. Fallback when strace is unavailable (fresh cache dir)
              let cacheNoStrace = tmpDir </> "cache-no-strace"
                  noStraceCfg = testCfg {icStraceExe = Just "/nonexistent/strace"}
              withTestEnv tmpDir cacheNoStrace $ do
                baseNoStrace <- expectRight =<< runExceptT (currentOutpathSetWithConfig noStraceCfg)
                baseNoStrace `shouldBe` truthBase
                doesFileExist (indexDirPath (cacheNoStrace </> "outpath") repoDir baseRev </> "COMPLETE")
                  `shouldReturn` False

              -- 9c. Fallback when incremental index is corrupted/truncated
              let manifestFile = indexDirPath (cacheDir </> "outpath") repoDir baseRev </> "manifest.json"
              withRestoredFile manifestFile "{truncated-json" $ do
                withRestoredFile (repoDir </> "pkgs/pkgA.nix") "\"4.0\"\n" $ do
                  truth <- expectRight =<< runExceptT (evalUnsplitRaw repoDir cacheDir)
                  inc <- expectRight =<< runExceptT (currentOutpathSetSinceWithConfig testCfg baseRev)
                  inc `shouldBe` truth

expectRight :: (Show e) => Either e a -> IO a
expectRight (Right a) = pure a
expectRight (Left e) = fail ("Unexpected Left: " <> show e)

withVar :: String -> String -> IO a -> IO a
withVar name value action =
  bracket (lookupEnv name <* setEnv name value) (maybe (unsetEnv name) (setEnv name)) (const action)

withTestEnv :: FilePath -> FilePath -> IO a -> IO a
withTestEnv tmpDir cacheDir action = do
  let vars =
        [ ("CACHE_DIRECTORY", cacheDir),
          ("HOME", tmpDir </> "home"),
          ("NIX_REMOTE", "dummy://"),
          ("NIX_PATH", ""),
          ("NIX_CONFIG", "substituters =\nmax-jobs = 0\nallow-import-from-derivation = false\nflake-registry ="),
          ("GIT_CONFIG_NOSYSTEM", "1")
        ]
  createDirectoryIfMissing True (tmpDir </> "home")
  createDirectoryIfMissing True cacheDir
  oldVars <- mapM (\(k, _) -> (\v -> (k, v)) <$> lookupEnv k) vars
  bracket
    (mapM_ (uncurry setEnv) vars)
    (\() -> mapM_ restoreVar oldVars)
    (\() -> action)
  where
    restoreVar (k, Just v) = setEnv k v
    restoreVar (k, Nothing) = unsetEnv k

evalUnsplitRaw :: FilePath -> FilePath -> ExceptT Text IO (Set ResultLine)
evalUnsplitRaw _repoDir _cacheDir =
  currentOutpathSetSinceWithConfig (defaultIncrementalConfig {icMinTopLevelAttrs = maxBound}) "nonexistent-rev-for-full-eval"

withRestoredFile :: FilePath -> Text -> IO a -> IO a
withRestoredFile fp newContent action = do
  old <- T.readFile fp
  bracket
    (T.writeFile fp newContent)
    (\() -> T.writeFile fp old)
    (\() -> action)

withTempFile :: FilePath -> Text -> IO a -> IO a
withTempFile fp content action =
  bracket
    (T.writeFile fp content)
    (\() -> removeFile fp)
    (\() -> action)

withDeletedFile :: FilePath -> IO a -> IO a
withDeletedFile fp action = do
  old <- BS.readFile fp
  bracket
    (removeFile fp)
    (\() -> BS.writeFile fp old)
    (\() -> action)

withRepointedSymlink :: FilePath -> FilePath -> IO a -> IO a
withRepointedSymlink linkPath newTarget action =
  bracket
    (removeFile linkPath >> createSymbolicLink newTarget linkPath)
    (\() -> removeFile linkPath >> createSymbolicLink "link_target.nix" linkPath)
    (\() -> action)

setupSyntheticFixture :: FilePath -> IO ()
setupSyntheticFixture repo = do
  createDirectoryIfMissing True (repo </> "lib")
  createDirectoryIfMissing True (repo </> "pkgs/top-level")
  createDirectoryIfMissing True (repo </> "pkgs/dirsrc")
  createDirectoryIfMissing True (repo </> "pkgs/dir_read")
  createDirectoryIfMissing True (repo </> "nixos")

  T.writeFile
    (repo </> "lib/default.nix")
    "{\n  mapAttrs = builtins.mapAttrs;\n  isAttrs = builtins.isAttrs;\n}\n"

  T.writeFile (repo </> ".gitignore") ".version-suffix\n"
  T.writeFile (repo </> "pkgs/pkgA.nix") "\"1.0\"\n"
  T.writeFile (repo </> "pkgs/pkgB.nix") "\"1.0\"\n"
  T.writeFile (repo </> "pkgs/pkgC.nix") "\"1.0\"\n"
  T.writeFile (repo </> "pkgs/pkgD.nix") "{ ver = \"1.0\"; extraFlag = false; }\n"
  T.writeFile (repo </> "pkgs/alias_split.nix") "false\n"
  T.writeFile (repo </> "pkgs/bad_meta.nix") "false\n"
  T.writeFile (repo </> "pkgs/dirsrc/hello.txt") "initial-content\n"
  T.writeFile (repo </> "pkgs/dir_read/initial.nix") "\"ok\"\n"
  T.writeFile (repo </> "pkgs/link_target.nix") "\"symlink-v1\"\n"
  T.writeFile (repo </> "pkgs/link_target_alt.nix") "\"symlink-alt\"\n"
  createSymbolicLink "link_target.nix" (repo </> "pkgs/link.nix")

  T.writeFile
    (repo </> "pkgs/top-level/release.nix")
    $ T.unlines
      [ "{ supportedSystems ? [ \"x86_64-linux\" ], nixpkgsArgs ? {} }:",
        "let",
        "  handleEvalIssue = nixpkgsArgs.config.handleEvalIssue or (_: _: true);",
        "  mk = name: derivation {",
        "    inherit name;",
        "    system = \"x86_64-linux\";",
        "    builder = \"/nonexistent\";",
        "    outputs = [ \"out\" \"doc\" ];",
        "  };",
        "  mkWithSrc = name: src: derivation {",
        "    inherit name src;",
        "    system = \"x86_64-linux\";",
        "    builder = \"/nonexistent\";",
        "  };",
        "  job = drv: { x86_64-linux = drv; };",
        "  sharedDrv = mk \"shared-alias-1.0\";",
        "  splitAlias = import ../alias_split.nix;",
        "  badMeta = import ../bad_meta.nix;",
        "  vA = import ../pkgA.nix;",
        "  vC = import ../pkgC.nix;",
        "  dD = import ../pkgD.nix;",
        "  dirEntries = builtins.concatStringsSep \"-\" (builtins.attrNames (builtins.readDir ../dir_read));",
        "  hasOpt = builtins.pathExists ../opt_flag.nix;",
        "  vSym = import ../link.nix;",
        "in {",
        "  release-checks = mk \"release-checks-const\";",
        "  tested = job (mk \"tested-const\");",
        "  aaa_orig = job (if splitAlias then mk \"aaa-diverged-2.0\" else sharedDrv);",
        "  pkgA = job (if badMeta then handleEvalIssue \"unknown-meta\" \"unknown-meta fatal probe\" else mk (\"pkgA-\" + vA));",
        "  pkgC = job (mk (\"pkgC-\" + vC));",
        "  pkgCond = job (mk (if dD.extraFlag then \"cond-enabled\" else \"cond-default\"));",
        "  pkgD = job (mk (\"pkgD-\" + dD.ver));",
        "  pkgDirSrc = job (mkWithSrc \"dirsrc-1.0\" ../dirsrc);",
        "  pkgOptFlag = job (mk (if hasOpt then \"opt-present\" else \"opt-absent\"));",
        "  pkgReadDir = job (mk (\"readdir-\" + dirEntries));",
        "  pkgSymlink = job (mk (\"symlink-\" + vSym));",
        "  revdepA = job (mk (\"revdepA-\" + vA));",
        "  \"with.dot\" = job (mk (\"with-dot-\" + vA));",
        "  zzz_alias = job sharedDrv;",
        "}"
      ]

  T.writeFile
    (repo </> "nixos/release.nix")
    $ T.unlines
      [ "{ supportedSystems ? [ \"x86_64-linux\" ] }:",
        "let",
        "  mk = name: derivation {",
        "    inherit name;",
        "    system = \"x86_64-linux\";",
        "    builder = \"/nonexistent\";",
        "  };",
        "  vA = import ../pkgs/pkgA.nix;",
        "  vB = if builtins.pathExists ../.version-suffix || builtins.pathExists ../pkgs/dirsrc/generated || builtins.getEnv \"TEST_FORCE_VM_CHANGE\" == \"yes\" then \"2\" else import ../pkgs/pkgB.nix;",
        "in {",
        "  tests.simple-container.x86_64-linux = mk \"container-const\";",
        "  tests.simple-vm.x86_64-linux = mk (if vA == vB then \"vm-compatible\" else \"vm-incompatible\");",
        "}"
      ]

  withCurrentDirectory repo $ do
    runProcess_ $ silently $ proc Tools.git ["init", "-qb", "master"]
    runProcess_ $ silently $ proc Tools.git ["config", "user.name", "test"]
    runProcess_ $ silently $ proc Tools.git ["config", "user.email", "test@example.invalid"]
    runProcess_ $ silently $ proc Tools.git ["add", "."]
    runProcess_ $ silently $ proc Tools.git ["commit", "-qm", "initial"]

checkExternalEvalTools :: IO Bool
checkExternalEvalTools = do
  mStrace <- findExecutable "strace"
  case mStrace of
    Nothing -> pure False
    Just straceExe -> do
      eStrace <- try @SomeException $ readProcess (proc straceExe ["-f", "-y", "-e", "trace=openat", "-o", "/dev/null", "true"])
      eNixEnv <- try @SomeException $ readProcess (proc (Tools.nix ++ "-env") ["--version"])
      eGit <- try @SomeException $ readProcess (proc Tools.git ["--version"])
      pure $
        case (eStrace, eNixEnv, eGit) of
          (Right (ExitSuccess, _, _), Right (ExitSuccess, _, _), Right (ExitSuccess, _, _)) -> True
          _ -> False
