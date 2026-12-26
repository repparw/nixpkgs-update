{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

module Rewrite
  ( Args (..),
    VendorHashOps (..),
    runAll,
    golangModuleVersion,
    updateVendorHash,
    rustCrateVersion,
    version,
    redirectedUrls,
  )
where

import Data.Char (isAlphaNum, isSpace)
import qualified Data.Text as T
import Data.Text.Encoding as T
import Data.Text.Encoding.Error as T
import Data.Text.IO as T
import qualified File
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types.Status (statusCode)
import qualified Nix
import OurPrelude
import System.Exit ()
import Utils (UpdateEnv (..))
import Prelude hiding (log)

{-
 This module contains rewrite functions that make some modification to the
 nix derivation. These are in the IO monad so that they can do things like
 re-run nix-build to recompute hashes, but morally they should just stick to
 editing the derivationFile for their one stated purpose.

 The return contract is:
 - If it makes a modification, it should return a simple message to attach to
   the pull request description to provide context or justification for code
   reviewers (e.g., a GitHub issue or RFC).
 - If it makes no modification, return None
 - If it throws an exception, nixpkgs-update will be aborted for the package and
   no other rewrite functions will run.

  TODO: Setup some unit tests for these!
-}
data Args = Args
  { updateEnv :: Utils.UpdateEnv,
    attrPath :: Text,
    derivationFile :: FilePath,
    derivationContents :: Text,
    hasUpdateScript :: Bool
  }

type Rewriter = (Text -> IO ()) -> Args -> ExceptT Text IO (Maybe Text)

type Plan = [(Text, Rewriter)]

plan :: Plan
plan =
  [ ("version", version),
    ("rustCrateVersion", rustCrateVersion),
    ("golangModuleVersion", golangModuleVersion),
    ("npmDepsVersion", npmDepsVersion),
    ("updateScript", updateScript)
    -- ("redirectedUrl", Rewrite.redirectedUrls)
  ]

runAll :: (Text -> IO ()) -> Args -> ExceptT Text IO [Text]
runAll log args = do
  msgs <- forM plan $ \(name, f) -> do
    let log' msg =
          if T.null name
            then log msg
            else log $ ("[" <> name <> "] ") <> msg
    lift $ log' "" -- Print initial empty message to signal start of rewriter
    f log' args
  return $ catMaybes msgs

--------------------------------------------------------------------------------
-- The canonical updater: updates the src attribute and recomputes the sha256
version :: (MonadIO m) => (Text -> m ()) -> Args -> ExceptT Text m (Maybe Text)
version log args@Args {..} = do
  if
    | Nix.numberOfFetchers derivationContents > 1 || Nix.numberOfHashes derivationContents > 1 -> do
        lift $ log "generic version rewriter does not support multiple hashes"
        return Nothing
    | hasUpdateScript -> do
        lift $ log "skipping because derivation has updateScript"
        return Nothing
    | otherwise -> do
        srcVersionFix args
        lift $ log "updated version and sha256"
        return $ Just "Version update"

--------------------------------------------------------------------------------
-- Redirect homepage when moved.
redirectedUrls :: (MonadIO m) => (Text -> m ()) -> Args -> ExceptT Text m (Maybe Text)
redirectedUrls log Args {..} = do
  homepage <- Nix.getHomepage attrPath
  response <- liftIO $ do
    manager <- HTTP.newManager HTTP.defaultManagerSettings
    request <- HTTP.parseRequest (T.unpack homepage)
    HTTP.httpLbs request manager
  let status = statusCode $ HTTP.responseStatus response
  if status `elem` [301, 308]
    then do
      lift $ log "Redirecting URL"
      let headers = HTTP.responseHeaders response
          location = lookup "Location" headers
      case location of
        Nothing -> do
          lift $ log "Server did not return a location"
          return Nothing
        Just ((T.decodeUtf8With T.lenientDecode) -> newHomepage) -> do
          _ <- File.replaceIO homepage newHomepage derivationFile
          lift $ log "Replaced homepage"
          return $
            Just $
              "Replaced homepage by "
                <> newHomepage
                <> " due http "
                <> (T.pack . show) status
    else do
      lift $ log "URL not redirected"
      return Nothing

--------------------------------------------------------------------------------
-- Rewrite Rust on rustPlatform.buildRustPackage
-- This is basically `version` above, but with a second pass to also update the
-- cargoHash vendor hash.
rustCrateVersion :: (MonadIO m) => (Text -> m ()) -> Args -> ExceptT Text m (Maybe Text)
rustCrateVersion log args@Args {..} = do
  if
    | (not (T.isInfixOf "cargoHash" derivationContents)) -> do
        lift $ log "No cargoHash found"
        return Nothing
    | hasUpdateScript -> do
        lift $ log "skipping because derivation has updateScript"
        return Nothing
    | otherwise -> do
        -- This starts the same way `version` does, minus the assert
        srcVersionFix args
        -- But then from there we need to do this a second time for the cargoHash!
        oldCargoHash <- Nix.getAttrString "cargoHash" attrPath
        let fakeHash = Nix.fakeHashMatching oldCargoHash
        _ <- lift $ File.replaceIO oldCargoHash fakeHash derivationFile
        newCargoHash <- Nix.getHashFromBuild attrPath
        when (oldCargoHash == newCargoHash) $ throwE ("cargo hashes equal; no update necessary: " <> oldCargoHash)
        lift . log $ "Replacing cargoHash with " <> newCargoHash
        _ <- lift $ File.replaceIO fakeHash newCargoHash derivationFile
        -- Ensure the package actually builds and passes its tests
        Nix.build attrPath
        lift $ log "Finished updating Crate version and replacing hashes"
        return $ Just "Rust version update"

data VendorHashOps m = VendorHashOps
  { getVendorHash :: ExceptT Text m Text,
    getVendorHashFromBuild :: ExceptT Text m Text,
    buildVendorPackage :: ExceptT Text m ()
  }

--------------------------------------------------------------------------------
-- Rewrite Golang packages with buildGoModule
-- This is basically `version` above, but with a second pass to also update the
-- vendorHash go vendor hash.
golangModuleVersion :: (MonadIO m) => (Text -> m ()) -> Args -> ExceptT Text m (Maybe Text)
golangModuleVersion log args@Args {..} = do
  if
    | not (T.isInfixOf "buildGo" derivationContents && T.isInfixOf "vendorHash" derivationContents) -> do
        lift $ log "Not a buildGoModule package with vendorHash"
        return Nothing
    | hasUpdateScript -> do
        lift $ log "skipping because derivation has updateScript"
        return Nothing
    | otherwise -> do
        -- This starts the same way `version` does, minus the assert
        srcVersionFix args
        -- But then from there we need to do this a second time for the vendorHash!
        -- Note that explicit `null` cannot be coerced to a string by nix eval --raw
        updateVendorHash
          VendorHashOps
            { getVendorHash = Nix.getPackageAttr "vendorHash" attrPath,
              getVendorHashFromBuild = Nix.getHashFromBuild attrPath,
              buildVendorPackage = Nix.build attrPath
            }
          log
          derivationFile
        return $ Just "Golang update"

updateVendorHash ::
  (MonadIO m) =>
  VendorHashOps m ->
  (Text -> m ()) ->
  FilePath ->
  ExceptT Text m ()
updateVendorHash VendorHashOps {..} log derivationFile = do
  oldVendorHash <- getVendorHash
  lift . log $ "Found old vendorHash = " <> oldVendorHash
  original <- liftIO $ T.readFile derivationFile
  if oldVendorHash == "null"
    then do
      ok <- lift $ runExceptT buildVendorPackage
      if isLeft ok
        then do
          liftIO $ T.writeFile derivationFile original
          newVendorHash <- probeFakeHash original oldVendorHash
          lift . log $ "Replaced vendorHash with " <> newVendorHash
          -- Ensure the package actually builds and passes its tests
          buildVendorPackage
        else lift . log $ "Set vendorHash to null"
    else do
      writeAndVerifyFakeHash original oldVendorHash
      hashResult <- lift $ runExceptT getVendorHashFromBuild
      case hashResult of
        Right newVendorHash -> do
          newContents <- replaceVendorHashExprE oldVendorHash (quoteHash newVendorHash) original
          liftIO $ T.writeFile derivationFile newContents
          lift . log $ "Replaced vendorHash with " <> newVendorHash
          -- Ensure the package actually builds and passes its tests
          buildVendorPackage
        Left hashErr -> do
          liftIO $ T.writeFile derivationFile original
          nullContents <- replaceVendorHashExprE oldVendorHash "null" original
          liftIO $ T.writeFile derivationFile nullContents
          nullBuildResult <- lift $ runExceptT buildVendorPackage
          case nullBuildResult of
            Right () -> lift . log $ "Set vendorHash to null"
            Left _ -> do
              liftIO $ T.writeFile derivationFile original
              throwE hashErr
  lift $ log "Finished updating vendorHash"
  where
    quoteHash h = "\"" <> h <> "\""
    replaceVendorHashExprE oldExpr newExpr contents =
      ExceptT . pure $ replaceVendorHashExpr oldExpr newExpr contents
    writeAndVerifyFakeHash original oldVendorHash = do
      let fakeHashExpr = quoteHash (Nix.fakeHashMatching oldVendorHash)
      fakeContents <- replaceVendorHashExprE oldVendorHash fakeHashExpr original
      liftIO $ T.writeFile derivationFile fakeContents
      verifiedResult <- lift $ runExceptT getVendorHash
      case verifiedResult of
        Left verifyErr -> do
          liftIO $ T.writeFile derivationFile original
          throwE ("Failed to verify fake vendorHash: " <> verifyErr)
        Right verifiedVendorHash
          | verifiedVendorHash /= fakeHashExpr -> do
              liftIO $ T.writeFile derivationFile original
              throwE
                ( "Writing fake vendorHash did not update package vendorHash: expected "
                    <> fakeHashExpr
                    <> ", got "
                    <> verifiedVendorHash
                )
          | otherwise -> return ()
    probeFakeHash original oldVendorHash = do
      writeAndVerifyFakeHash original oldVendorHash
      hashResult <- lift $ runExceptT getVendorHashFromBuild
      case hashResult of
        Right newVendorHash -> do
          newContents <- replaceVendorHashExprE oldVendorHash (quoteHash newVendorHash) original
          liftIO $ T.writeFile derivationFile newContents
          -- Note that on some small bumps, this may not actually change if go.sum did not
          return newVendorHash
        Left hashErr -> do
          liftIO $ T.writeFile derivationFile original
          throwE hashErr

data VendorHashCandidate
  = ResolvedMatch Int Int
  | UnresolvedCandidate

replaceVendorHashExpr :: Text -> Text -> Text -> Either Text Text
replaceVendorHashExpr oldExpr newExpr contents =
  case findCandidates 0 False False contents [] of
    [ResolvedMatch valueStart valueEnd] ->
      Right (T.take valueStart contents <> newExpr <> T.drop valueEnd contents)
    [] ->
      Left ("Could not find unambiguous vendorHash assignment matching " <> oldExpr)
    [UnresolvedCandidate] ->
      Left ("Could not resolve vendorHash assignment matching " <> oldExpr)
    _ ->
      Left ("Found multiple or unresolved vendorHash assignments matching " <> oldExpr)
  where
    isNixIdentChar c = isAlphaNum c || c == '_' || c == '\'' || c == '-'

    findCandidates idx prevWasIdent prevWasDot txt acc
      | T.null txt = reverse acc
      | "#" `T.isPrefixOf` txt =
          let (comment, rest) = T.break (== '\n') txt
           in findCandidates (idx + T.length comment) False prevWasDot rest acc
      | "/*" `T.isPrefixOf` txt =
          let (comment, rest) = T.breakOn "*/" (T.drop 2 txt)
           in if "*/" `T.isPrefixOf` rest
                then findCandidates (idx + 2 + T.length comment + 2) False prevWasDot (T.drop 2 rest) acc
                else reverse acc
      | not prevWasIdent,
        "''" `T.isPrefixOf` txt =
          let (idx', rest) = skipIndentedString (idx + 2) (T.drop 2 txt)
           in findCandidates idx' False False rest acc
      | "\"" `T.isPrefixOf` txt =
          let (idx', rest) = skipDoubleQuotedString (idx + 1) (T.drop 1 txt)
           in findCandidates idx' False False rest acc
      | not prevWasIdent,
        not prevWasDot,
        Just afterName <- matchVendorHashIdent txt =
          case matchVendorHashAssignment idx afterName of
            Just (valueStart, valueEnd, afterOld) ->
              findCandidates valueEnd False False afterOld (ResolvedMatch valueStart valueEnd : acc)
            Nothing ->
              let acc' =
                    if isAssignmentStart afterName
                      then UnresolvedCandidate : acc
                      else acc
               in findCandidates (idx + T.length "vendorHash") True False afterName acc'
      | Just (c, rest) <- T.uncons txt =
          let nextPrevWasDot = if isSpace c then prevWasDot else c == '.'
           in findCandidates (idx + 1) (isNixIdentChar c) nextPrevWasDot rest acc
      | otherwise = reverse acc

    matchVendorHashIdent txt = do
      afterName <- T.stripPrefix "vendorHash" txt
      case T.uncons afterName of
        Just (c, _) | isNixIdentChar c -> Nothing
        _ -> Just afterName

    matchVendorHashAssignment idx afterName = do
      let (ws1, afterWs1) = T.span isSpace afterName
      afterEq <- T.stripPrefix "=" afterWs1
      when ("=" `T.isPrefixOf` afterEq) Nothing
      let (ws2, afterWs2) = T.span isSpace afterEq
      afterOld <- T.stripPrefix oldExpr afterWs2
      let (_ws3, afterWs3) = T.span isSpace afterOld
      _ <- T.stripPrefix ";" afterWs3
      let valueStart = idx + T.length "vendorHash" + T.length ws1 + 1 + T.length ws2
          valueEnd = valueStart + T.length oldExpr
      Just (valueStart, valueEnd, afterOld)

    isAssignmentStart afterName =
      let afterTrivia = skipNixTrivia afterName
       in "=" `T.isPrefixOf` afterTrivia && not ("==" `T.isPrefixOf` afterTrivia)

    skipNixTrivia txt
      | "#" `T.isPrefixOf` txt =
          let (_, rest) = T.break (== '\n') txt
           in skipNixTrivia rest
      | "/*" `T.isPrefixOf` txt =
          let (_, rest) = T.breakOn "*/" (T.drop 2 txt)
           in if "*/" `T.isPrefixOf` rest
                then skipNixTrivia (T.drop 2 rest)
                else T.empty
      | Just (c, _) <- T.uncons txt,
        isSpace c =
          skipNixTrivia (T.dropWhile isSpace txt)
      | otherwise = txt

    skipDoubleQuotedString idx txt =
      case T.uncons txt of
        Nothing -> (idx, T.empty)
        Just ('\\', rest) ->
          case T.uncons rest of
            Just (_, rest') -> skipDoubleQuotedString (idx + 2) rest'
            Nothing -> (idx + 1, T.empty)
        Just ('"', rest) -> (idx + 1, rest)
        Just (_, rest) -> skipDoubleQuotedString (idx + 1) rest

    skipIndentedString idx txt =
      case T.stripPrefix "''" txt of
        Just rest ->
          case T.uncons rest of
            Just (c, rest')
              | c == '\'' || c == '$' -> skipIndentedString (idx + 3) rest'
              | c == '\\' ->
                  case T.uncons rest' of
                    Just (_, rest'') -> skipIndentedString (idx + 4) rest''
                    Nothing -> (idx + 3, T.empty)
            _ -> (idx + 2, rest)
        Nothing ->
          case T.uncons txt of
            Just (_, rest) -> skipIndentedString (idx + 1) rest
            Nothing -> (idx, T.empty)

--------------------------------------------------------------------------------
-- Rewrite NPM packages with buildNpmPackage
-- This is basically `version` above, but with a second pass to also update the
-- npmDepsHash vendor hash.
npmDepsVersion :: (MonadIO m) => (Text -> m ()) -> Args -> ExceptT Text m (Maybe Text)
npmDepsVersion log args@Args {..} = do
  if
    | not (T.isInfixOf "npmDepsHash" derivationContents) -> do
        lift $ log "No npmDepsHash"
        return Nothing
    | hasUpdateScript -> do
        lift $ log "skipping because derivation has updateScript"
        return Nothing
    | otherwise -> do
        -- This starts the same way `version` does, minus the assert
        srcVersionFix args
        -- But then from there we need to do this a second time for the cargoHash!
        oldDepsHash <- Nix.getAttrString "npmDepsHash" attrPath
        let fakeHash = Nix.fakeHashMatching oldDepsHash
        _ <- lift $ File.replaceIO oldDepsHash fakeHash derivationFile
        newDepsHash <- Nix.getHashFromBuild attrPath
        when (oldDepsHash == newDepsHash) $ throwE ("deps hashes equal; no update necessary: " <> oldDepsHash)
        lift . log $ "Replacing npmDepsHash with " <> newDepsHash
        _ <- lift $ File.replaceIO fakeHash newDepsHash derivationFile
        -- Ensure the package actually builds and passes its tests
        Nix.build attrPath
        lift $ log "Finished updating NPM deps version and replacing hashes"
        return $ Just "NPM version update"

--------------------------------------------------------------------------------

-- Calls passthru.updateScript
updateScript :: (MonadIO m) => (Text -> m ()) -> Args -> ExceptT Text m (Maybe Text)
updateScript log Args {..} = do
  if hasUpdateScript
    then do
      (exitCode, msg) <- Nix.runUpdateScript attrPath
      case exitCode of
        ExitSuccess -> do
          lift $ log "Success"
          lift $ log msg
          return $ Just "Ran passthru.UpdateScript"
        ExitFailure num -> do
          throwE $ "[updateScript] Failed with exit code " <> tshow num <> "\n" <> msg
    else do
      lift $ log "skipping because derivation has no updateScript"
      return Nothing

--------------------------------------------------------------------------------
-- Common helper functions and utilities
-- Helper to update version and src attributes, re-computing the sha256.
-- This is done by the generic version upgrader, but is also a sub-component of some of the others.
srcVersionFix :: (MonadIO m) => Args -> ExceptT Text m ()
srcVersionFix Args {..} = do
  let UpdateEnv {..} = updateEnv
  oldHash <- Nix.getHash attrPath
  _ <- lift $ File.replaceIO oldVersion newVersion derivationFile
  let fakeHash = Nix.fakeHashMatching oldHash
  _ <- lift $ File.replaceIO oldHash fakeHash derivationFile
  newHash <- Nix.getHashFromBuild attrPath
  when (oldHash == newHash) $ throwE "Hashes equal; no update necessary"
  _ <- lift $ File.replaceIO fakeHash newHash derivationFile
  return ()
