{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Nix
  ( PreEval (..),
    PostEval (..),
    assertNewerVersion,
    assertOldVersionOn,
    build,
    decodePostEval,
    decodePreEval,
    emptyPostEval,
    evalPostMetadata,
    evalPreMetadata,
    fakeHashMatching,
    getAttr,
    getAttrString,
    getChangelog,
    getDerivationFile,
    getDescription,
    getHash,
    getHashFromBuild,
    getHomepage,
    getMaintainers,
    getPatches,
    getSrcUrl,
    hasPatchNamed,
    hasUpdateScript,
    lookupAttrPath,
    numberOfFetchers,
    numberOfHashes,
    positionToDerivationFile,
    postEvalApplyExpr,
    preEvalApplyExpr,
    resultLink,
    runUpdateScript,
    stripPositionLine,
    version,
  )
where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BSL
import Data.Char (isDigit)
import Data.Maybe (fromJust)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Git
import qualified NixpkgsUpdate.Tools as Tools
import OurPrelude
import System.Exit ()
import qualified System.Process.Typed as TP
import Utils (UpdateEnv (..), nixBuildOptions, nixCommonOptions, srcOrMain)
import Prelude hiding (log)

-- | Hermetic nixpkgs arguments for metadata `nix eval -f .` calls.
-- Matches the pure flake defaults (`config = {}`, `overlays = []`, so
-- `allowAliases = true`) without reading user `~/.config/nixpkgs/*` or
-- copying a dirty git worktree into the Nix store.
nixEvalOptions :: [String]
nixEvalOptions =
  [ "--arg",
    "config",
    "{}",
    "--arg",
    "overlays",
    "[ ]"
  ]

data PreEval = PreEval
  { preHasUpdateScript :: Bool,
    prePosition :: Maybe Text,
    preHash :: Maybe Text,
    preSrcUrl :: Maybe Text,
    preRev :: Maybe Text,
    preVersion :: Maybe Text
  }
  deriving (Eq, Show)

instance FromJSON PreEval where
  parseJSON = withObject "PreEval" $ \o ->
    PreEval
      <$> o .: "hasUpdateScript"
      <*> (fmap T.strip <$> o .:? "position")
      <*> (fmap T.strip <$> o .:? "hash")
      <*> (fmap T.strip <$> o .:? "srcUrl")
      <*> (fmap T.strip <$> o .:? "rev")
      <*> (fmap T.strip <$> o .:? "version")

data PostEval = PostEval
  { postHash :: Maybe Text,
    postSrcUrl :: Maybe Text,
    postRev :: Maybe Text,
    postVersion :: Maybe Text,
    postDescription :: Text,
    postHomepage :: Text,
    postChangelog :: Text,
    postMaintainers :: Text
  }
  deriving (Eq, Show)

instance FromJSON PostEval where
  parseJSON = withObject "PostEval" $ \o ->
    PostEval
      <$> (fmap T.strip <$> o .:? "hash")
      <*> (fmap T.strip <$> o .:? "srcUrl")
      <*> (fmap T.strip <$> o .:? "rev")
      <*> (fmap T.strip <$> o .:? "version")
      <*> (maybe "" T.strip <$> o .:? "description")
      <*> (maybe "" T.strip <$> o .:? "homepage")
      <*> (maybe "" T.strip <$> o .:? "changelog")
      <*> (maybe "" T.strip <$> o .:? "maintainers")

emptyPostEval :: PostEval
emptyPostEval = PostEval Nothing Nothing Nothing Nothing "" "" "" ""

decodePreEval :: BSL.ByteString -> Either Text PreEval
decodePreEval = first T.pack . Aeson.eitherDecode

decodePostEval :: BSL.ByteString -> Either Text PostEval
decodePostEval = first T.pack . Aeson.eitherDecode

-- | Strip a trailing ":<line>" suffix from a Nix `meta.position` string.
stripPositionLine :: Text -> Text
stripPositionLine pos =
  case T.breakOnEnd ":" pos of
    ("", _) -> pos
    (prefixWithColon, linePart)
      | not (T.null linePart) && T.all isDigit linePart ->
          T.dropEnd 1 prefixWithColon
      | otherwise -> pos

-- | Convert an absolute `meta.position` string into a path relative to
-- `nixpkgsDir`, matching `Nix.getDerivationFile`.
positionToDerivationFile :: FilePath -> Text -> Maybe Text
positionToDerivationFile npDir pos =
  T.stripPrefix (T.pack npDir <> "/") (stripPositionLine (T.strip pos))

-- Shared Nix helper prelude matching `nix eval --raw` string coercion and
-- `Utils.srcOrMain` (`p.src`, then `p.originalSrc`, then `p`) without
-- triggering uncatchable type errors or aborting sibling fields.
nixMetadataHelpers :: Text
nixMetadataHelpers =
  T.unlines
    [ "toRaw = v:",
      "  let ev = builtins.tryEval v; in",
      "  if !ev.success then null",
      "  else let x = ev.value; in",
      "    if builtins.isString x then x",
      "    else if builtins.isPath x then",
      "      let s = builtins.tryEval \"${x}\"; in if s.success then s.value else null",
      "    else if builtins.isAttrs x then",
      "      if x ? __toString then",
      "        let",
      "          fn = builtins.tryEval x.__toString;",
      "          res = if fn.success && builtins.isFunction fn.value then builtins.tryEval (fn.value x) else { success = false; };",
      "        in if res.success && builtins.isString res.value then res.value else null",
      "      else if x ? outPath then",
      "        let op = builtins.tryEval x.outPath; in if op.success && builtins.isString op.value then op.value else null",
      "      else null",
      "    else null;",
      "tryAttr = name: s:",
      "  let evS = builtins.tryEval s; in",
      "  if evS.success && builtins.isAttrs evS.value && builtins.hasAttr name evS.value",
      "  then builtins.tryEval (builtins.getAttr name evS.value)",
      "  else { success = false; };",
      "candidates =",
      "  let cSrc = tryAttr \"src\" p; cOrig = tryAttr \"originalSrc\" p; in",
      "  (if cSrc.success && builtins.isAttrs cSrc.value then [ cSrc.value ] else [ ])",
      "  ++ (if cOrig.success && builtins.isAttrs cOrig.value then [ cOrig.value ] else [ ])",
      "  ++ (if builtins.isAttrs p then [ p ] else [ ]);",
      "firstOf = getter:",
      "  let go = xs:",
      "    if xs == [ ] then null",
      "    else let v = getter (builtins.head xs); in if v != null then v else go (builtins.tail xs);",
      "  in go candidates;",
      "getHash = s:",
      "  let d = tryAttr \"drvAttrs\" s; in",
      "  if d.success then",
      "    let h = tryAttr \"outputHash\" d.value; in if h.success then toRaw h.value else null",
      "  else null;",
      "getSrcUrl = s:",
      "  let d = tryAttr \"drvAttrs\" s; in",
      "  if d.success then",
      "    let u = tryAttr \"urls\" d.value; in",
      "    if u.success && builtins.isList u.value && builtins.length u.value > 0",
      "    then toRaw (builtins.elemAt u.value 0)",
      "    else null",
      "  else null;",
      "getAttrStr = name: s:",
      "  let a = tryAttr name s; in if a.success then toRaw a.value else null;"
    ]

preEvalApplyExpr :: Text
preEvalApplyExpr =
  T.unlines
    [ "p: let",
      "  hasUpdateScript = builtins.hasAttr \"updateScript\" p;",
      nixMetadataHelpers,
      "  metaPos =",
      "    let m = tryAttr \"meta\" p; in",
      "    if m.success then",
      "      let pos = tryAttr \"position\" m.value; in",
      "      if pos.success && builtins.isString pos.value then pos.value else null",
      "    else null;",
      "in {",
      "  inherit hasUpdateScript;",
      "  position = metaPos;",
      "  hash = firstOf getHash;",
      "  srcUrl = firstOf getSrcUrl;",
      "  rev = firstOf (getAttrStr \"rev\");",
      "  version = firstOf (getAttrStr \"version\");",
      "}"
    ]

postEvalApplyExpr :: Text
postEvalApplyExpr =
  T.unlines
    [ "p: let",
      nixMetadataHelpers,
      "  metaStr = name:",
      "    let m = tryAttr \"meta\" p; in",
      "    if m.success then",
      "      let v = tryAttr name m.value; in if v.success then toRaw v.value else null",
      "    else null;",
      "  maintainers =",
      "    let",
      "      m = tryAttr \"meta\" p;",
      "      ms = if m.success then tryAttr \"maintainers\" m.value else { success = false; };",
      "      gh = x:",
      "        let g = tryAttr \"github\" x; in",
      "        if g.success && builtins.isString g.value && g.value != \"\" then \"@\" + g.value else null;",
      "    in",
      "    if ms.success && builtins.isList ms.value",
      "    then builtins.concatStringsSep \" \" (builtins.filter (x: x != null) (map gh ms.value))",
      "    else \"\";",
      "in {",
      "  hash = firstOf getHash;",
      "  srcUrl = firstOf getSrcUrl;",
      "  rev = firstOf (getAttrStr \"rev\");",
      "  version = firstOf (getAttrStr \"version\");",
      "  description = metaStr \"description\";",
      "  homepage = metaStr \"homepage\";",
      "  changelog = metaStr \"changelog\";",
      "  inherit maintainers;",
      "}"
    ]

nixEvalApply ::
  (MonadIO m) =>
  Text ->
  Text ->
  ExceptT Text m Text
nixEvalApply applyFunc attrPath =
  ourReadProcess_
    ( proc
        Tools.nix
        ( ["--extra-experimental-features", "nix-command", "eval", "-f", ".", T.unpack attrPath]
            <> nixEvalOptions
            <> ["--apply", T.unpack applyFunc]
        )
    )
    & fmapRT (fst >>> T.strip)

nixEvalApplyRaw ::
  (MonadIO m) =>
  Text ->
  Text ->
  ExceptT Text m Text
nixEvalApplyRaw applyFunc attrPath =
  ourReadProcess_
    ( proc
        Tools.nix
        ( ["--extra-experimental-features", "nix-command", "eval", "-f", ".", T.unpack attrPath]
            <> nixEvalOptions
            <> ["--raw", "--apply", T.unpack applyFunc]
        )
    )
    & fmapRT (fst >>> T.strip)

nixEvalApplyJson ::
  (MonadIO m) =>
  [String] ->
  (BSL.ByteString -> Either Text a) ->
  Text ->
  Text ->
  ExceptT Text m a
nixEvalApplyJson evalOpts decoder applyFunc attrPath = do
  (stdoutBS, _) <-
    readProcess_
      ( proc
          Tools.nix
          ( ["--extra-experimental-features", "nix-command", "eval", "-f", ".", T.unpack attrPath]
              <> evalOpts
              <> ["--json", "--apply", T.unpack applyFunc]
          )
      )
      & tryIOTextET
  hoistEither (decoder stdoutBS)

evalPreMetadata :: (MonadIO m) => Text -> ExceptT Text m PreEval
evalPreMetadata = nixEvalApplyJson nixEvalOptions decodePreEval preEvalApplyExpr

evalPostMetadata :: (MonadIO m) => Text -> ExceptT Text m PostEval
evalPostMetadata = nixEvalApplyJson nixEvalOptions decodePostEval postEvalApplyExpr

nixEvalExpr ::
  (MonadIO m) =>
  Text ->
  ExceptT Text m Text
nixEvalExpr expr =
  ourReadProcess_
    (proc Tools.nix (["--extra-experimental-features", "nix-command", "eval", "--expr", T.unpack expr]))
    & fmapRT (fst >>> T.strip)

-- Error if the "new version" is actually newer according to nix
assertNewerVersion :: (MonadIO m) => UpdateEnv -> ExceptT Text m ()
assertNewerVersion updateEnv = do
  versionComparison <-
    nixEvalExpr
      ( "(builtins.compareVersions \""
          <> newVersion updateEnv
          <> "\" \""
          <> oldVersion updateEnv
          <> "\")"
      )
  case versionComparison of
    "1" -> return ()
    a ->
      throwE
        ( newVersion updateEnv
            <> " is not newer than "
            <> oldVersion updateEnv
            <> " according to Nix; versionComparison: "
            <> a
            <> " "
        )

data AttrPathCheck = AttrPathCheck (Maybe Text) (Maybe Text) (Maybe Text)
  deriving (Eq)

instance FromJSON AttrPathCheck where
  parseJSON = withObject "AttrPathCheck" $ \o ->
    AttrPathCheck
      <$> (fmap T.strip <$> o .:? "name")
      <*> (fmap T.strip <$> o .:? "pname")
      <*> (fmap T.strip <$> o .:? "version")

evalAttrPathCheck :: (MonadIO m) => [String] -> Text -> ExceptT Text m AttrPathCheck
evalAttrPathCheck opts =
  nixEvalApplyJson
    opts
    (first T.pack . Aeson.eitherDecode)
    ( T.unlines
        [ "p: {",
          "  inherit (p) name;",
          "  pname = p.pname or null;",
          "  version = if p ? version && !builtins.isString p.version then throw \"invalid version\" else p.version or null;",
          "}"
        ]
    )

-- | Prefer a canonical attribute only when both name and version match.
-- nix-env parses the name part of a selector as a regular expression.
lookupAttrPath :: (MonadIO m) => UpdateEnv -> ExceptT Text m Text
lookupAttrPath updateEnv = do
  let pname = packageName updateEnv
      oldVer = oldVersion updateEnv
      expectedName = pname <> "-" <> oldVer
      matches (AttrPathCheck name declaredPname drvVersion) =
        (name == Just expectedName && maybe True (== oldVer) drvVersion)
          || (declaredPname == Just pname && drvVersion == Just oldVer)
      escape c
        | c `elem` ("\\.^$|?*+()[]{}" :: String) = T.pack ['\\', c]
        | otherwise = T.singleton c
      selector = T.concatMap escape pname <> "-" <> oldVer
  when (T.null pname || "-" `T.isPrefixOf` pname || T.null oldVer) $
    throwE "Invalid package name or version"
  let verify path canonical = do
        -- Metadata is read with aliases enabled. A conditional alias must
        -- not silently redirect a validated canonical path to another package.
        actual <- evalAttrPathCheck nixEvalOptions path
        unless (matches canonical && actual == canonical) $
          throwE ("Mismatched package at " <> path)
        pure path
  direct <- lift $ runExceptT $ evalAttrPathCheck nixCommonOptions pname
  case direct of
    Right check | matches check -> verify pname check
    _ -> do
      (out, _) <- ourReadProcess_ $ proc Tools.nixEnv (["-qa", T.unpack selector, "-f", ".", "--attr-path"] <> nixCommonOptions)
      let paths = Set.fromList [path | [path, name] <- map T.words (T.lines out), name == expectedName]
      case Set.toList paths of
        [path] -> evalAttrPathCheck nixCommonOptions path >>= verify path
        [] -> throwE ("No exact package match for " <> expectedName)
        _ -> throwE ("Ambiguous package match for " <> expectedName)

getDerivationFile :: (MonadIO m) => Text -> ExceptT Text m Text
getDerivationFile attrPath = do
  npDir <- liftIO $ Git.nixpkgsDir
  proc "env" ["EDITOR=echo", Tools.nix, "--extra-experimental-features", "nix-command", "edit", attrPath & T.unpack, "-f", "."]
    & ourReadProcess_
    & fmapRT (fst >>> T.strip >>> T.stripPrefix (T.pack npDir <> "/") >>> fromJust)

-- Get an attribute that can be evaluated off a derivation, as in:
-- getAttr "cargoHash" "ripgrep" -> 0lwz661rbm7kwkd6mallxym1pz8ynda5f03ynjfd16vrazy2dj21
getAttr :: (MonadIO m) => Text -> Text -> ExceptT Text m Text
getAttr attr = srcOrMain (nixEvalApply ("p: p." <> attr))

getAttrString :: (MonadIO m) => Text -> Text -> ExceptT Text m Text
getAttrString attr = srcOrMain (nixEvalApplyRaw ("p: p." <> attr))

getHash :: (MonadIO m) => Text -> ExceptT Text m Text
getHash = getAttrString "drvAttrs.outputHash"

getMaintainers :: (MonadIO m) => Text -> ExceptT Text m Text
getMaintainers =
  nixEvalApplyRaw "p: let gh = m : m.github or \"\"; nonempty = s: s != \"\"; addAt = s: \"@\"+s; in builtins.concatStringsSep \" \" (map addAt (builtins.filter nonempty (map gh p.meta.maintainers or [])))"

readNixBool :: (MonadIO m) => ExceptT Text m Text -> ExceptT Text m Bool
readNixBool t = do
  text <- t
  case text of
    "true" -> return True
    "false" -> return False
    a -> throwE ("Failed to read expected nix boolean " <> a <> " ")

getChangelog :: (MonadIO m) => Text -> ExceptT Text m Text
getChangelog = nixEvalApplyRaw "p: p.meta.changelog or \"\""

getDescription :: (MonadIO m) => Text -> ExceptT Text m Text
getDescription = nixEvalApplyRaw "p: p.meta.description or \"\""

getHomepage :: (MonadIO m) => Text -> ExceptT Text m Text
getHomepage = nixEvalApplyRaw "p: p.meta.homepage or \"\""

getSrcUrl :: (MonadIO m) => Text -> ExceptT Text m Text
getSrcUrl =
  srcOrMain
    (nixEvalApplyRaw "p: builtins.elemAt p.drvAttrs.urls 0")

buildCmd :: Text -> ProcessConfig () () ()
buildCmd attrPath =
  silently $ proc Tools.nixBuild (nixBuildOptions ++ ["-A", attrPath & T.unpack])

log :: Text -> ProcessConfig () () ()
log attrPath = proc Tools.nix (["--extra-experimental-features", "nix-command", "log", "-f", ".", attrPath & T.unpack] <> nixCommonOptions)

build :: (MonadIO m) => Text -> ExceptT Text m ()
build attrPath =
  (buildCmd attrPath & runProcess_ & tryIOTextET)
    <|> ( do
            _ <- buildFailedLog
            throwE "nix log failed trying to get build logs "
        )
  where
    buildFailedLog = do
      buildLog <-
        ourReadProcessInterleaved_ (log attrPath)
          & fmap (T.lines >>> reverse >>> take 30 >>> reverse >>> T.unlines)
      throwE ("nix build failed.\n" <> buildLog <> " ")

numberOfFetchers :: Text -> Int
numberOfFetchers derivationContents =
  countUp "fetchurl {" + countUp "fetchgit {" + countUp "fetchFromGitHub {"
  where
    countUp x = T.count x derivationContents

-- Sum the number of things that look like fixed-output derivation hashes
numberOfHashes :: Text -> Int
numberOfHashes derivationContents =
  sum $ map countUp ["sha256 =", "sha256=", "cargoHash =", "vendorHash =", "hash =", "npmDepsHash ="]
  where
    countUp x = T.count x derivationContents

assertOldVersionOn ::
  (MonadIO m) => UpdateEnv -> Text -> Text -> ExceptT Text m ()
assertOldVersionOn updateEnv branchName contents =
  tryAssert
    ("Old version " <> oldVersionPattern <> " not present in " <> branchName <> " derivation file with contents: " <> contents)
    (oldVersionPattern `T.isInfixOf` contents)
  where
    oldVersionPattern = oldVersion updateEnv <> "\""

resultLink :: (MonadIO m) => ExceptT Text m Text
resultLink =
  T.strip
    <$> ( ourReadProcessInterleaved_ "readlink ./result"
            <|> ourReadProcessInterleaved_ "readlink ./result-bin"
            <|> ourReadProcessInterleaved_ "readlink ./result-dev"
            <|> ourReadProcessInterleaved_ "readlink ./result-lib"
        )
    <|> throwE "Could not find result link. "

fakeHashMatching :: Text -> Text
fakeHashMatching oldHash =
  if "sha512-" `T.isPrefixOf` oldHash
    then "sha512-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=="
    else "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="

-- fixed-output derivation produced path '/nix/store/fg2hz90z5bc773gpsx4gfxn3l6fl66nw-source' with sha256 hash '0q1lsgc1621czrg49nmabq6am9sgxa9syxrwzlksqqr4dyzw4nmf' instead of the expected hash '0bp22mzkjy48gncj5vm9b7whzrggcbs5pd4cnb6k8jpl9j02dhdv'
getHashFromBuild :: (MonadIO m) => Text -> ExceptT Text m Text
getHashFromBuild =
  srcOrMain
    ( \attrPath -> do
        (exitCode, _, stderr) <- buildCmd attrPath & readProcess
        when (exitCode == ExitSuccess) $ throwE "build succeeded unexpectedly"
        let stdErrText = bytestringToText stderr
        let firstSplit = T.splitOn "got:    " stdErrText
        firstSplitSecondPart <-
          tryAt
            ("stderr did not split as expected full stderr was: \n" <> stdErrText)
            firstSplit
            1
        let secondSplit = T.splitOn "\n" firstSplitSecondPart
        tryHead
          ( "stderr did not split second part as expected full stderr was: \n"
              <> stdErrText
              <> "\nfirstSplitSecondPart:\n"
              <> firstSplitSecondPart
          )
          secondSplit
    )

version :: (MonadIO m) => ExceptT Text m Text
version = ourReadProcessInterleaved_ (proc Tools.nix ["--version"])

getPatches :: (MonadIO m) => Text -> ExceptT Text m Text
getPatches =
  nixEvalApply "p: map (patch: patch.name) p.patches"

hasPatchNamed :: (MonadIO m) => Text -> Text -> ExceptT Text m Bool
hasPatchNamed attrPath name = do
  ps <- getPatches attrPath
  return $ name `T.isInfixOf` ps

hasUpdateScript :: (MonadIO m) => Text -> ExceptT Text m Bool
hasUpdateScript attrPath = do
  nixEvalApply
    "p: builtins.hasAttr \"updateScript\" p"
    attrPath
    & readNixBool

runUpdateScript :: (MonadIO m) => Text -> ExceptT Text m (ExitCode, Text)
runUpdateScript attrPath = do
  let timeout = "30m" :: Text
  (exitCode, output) <-
    ourReadProcessInterleaved $
      TP.setStdin (TP.byteStringInput "\n") $
        proc Tools.timeout [T.unpack timeout, "env", "NIXPKGS_ALLOW_UNFREE=1", Tools.nixShell, "maintainers/scripts/update.nix", "--argstr", "package", T.unpack attrPath]
  case exitCode of
    ExitFailure 124 -> do
      return (exitCode, "updateScript for " <> attrPath <> " took longer than " <> timeout <> " and timed out. Other output: " <> output)
    _ -> do
      return (exitCode, output)
