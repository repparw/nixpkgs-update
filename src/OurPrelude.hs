{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE PartialTypeSignatures #-}

module OurPrelude
  ( (>>>),
    (<|>),
    (<>),
    (</>),
    (<&>),
    (&),
    module Control.Error,
    module Control.Monad,
    module Control.Monad.Except,
    module Control.Monad.Trans.Class,
    module Control.Monad.IO.Class,
    module Data.Bifunctor,
    module System.Process.Typed,
    module Polysemy,
    module Polysemy.Error,
    ignoreExitCodeException,
    Set,
    Text,
    Vector,
    interpolate,
    tshow,
    tryIOTextET,
    whenM,
    ourReadProcess_,
    ourReadProcess_Sem,
    ourReadProcessInterleaved_,
    ourReadProcessInterleavedLastLines_,
    ourReadProcessInterleavedBS_,
    ourReadProcessInterleaved,
    ourReadProcessInterleavedSem,
    silently,
    bytestringToText,
  )
where

import Control.Applicative ((<|>))
import Control.Category ((>>>))
import Control.Error
import qualified Control.Exception
import Control.Monad
import Control.Monad.Except hiding (mapError)
import Control.Monad.IO.Class
import Control.Monad.Trans.Class
import Data.Bifunctor
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (toList)
import Data.Function ((&))
import Data.Functor ((<&>))
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Set (Set)
import Data.Text (Text, pack)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Encoding.Error as T
import Data.Vector (Vector)
import Language.Haskell.TH.Quote
import qualified NeatInterpolation
import Polysemy
import Polysemy.Error hiding (note, try, tryJust)
import qualified Process as P
import System.Exit
import System.FilePath ((</>))
import System.IO (Handle, hClose)
import qualified System.Posix.IO as PosixIO
import System.Process.Typed

interpolate :: QuasiQuoter
interpolate = NeatInterpolation.text

tshow :: (Show a) => a -> Text
tshow = show >>> pack

tryIOTextET :: (MonadIO m) => IO a -> ExceptT Text m a
tryIOTextET = syncIO >>> fmapLT tshow

whenM :: (Monad m) => m Bool -> m () -> m ()
whenM c a = c >>= \res -> when res a

bytestringToText :: BSL.ByteString -> Text
bytestringToText = BSL.toStrict >>> (T.decodeUtf8With T.lenientDecode)

ourReadProcessInterleavedBS_ ::
  (MonadIO m) =>
  ProcessConfig stdin stdoutIgnored stderrIgnored ->
  ExceptT Text m BSL.ByteString
ourReadProcessInterleavedBS_ = readProcessInterleaved_ >>> tryIOTextET

ourReadProcess_ ::
  (MonadIO m) =>
  ProcessConfig stdin stdout stderr ->
  ExceptT Text m (Text, Text)
ourReadProcess_ = readProcess_ >>> tryIOTextET >>> fmapRT (\(stdout, stderr) -> (bytestringToText stdout, bytestringToText stderr))

ourReadProcess_Sem ::
  (Members '[P.Process, Error Text] r) =>
  ProcessConfig stdin stdoutIgnored stderrIgnored ->
  Sem r (Text, Text)
ourReadProcess_Sem =
  P.read_ >>> mapError tshow >>> fmap (\(stdout, stderr) -> (bytestringToText stdout, bytestringToText stderr))

ourReadProcessInterleaved_ ::
  (MonadIO m) =>
  ProcessConfig stdin stdoutIgnored stderrIgnored ->
  ExceptT Text m Text
ourReadProcessInterleaved_ =
  readProcessInterleaved_ >>> tryIOTextET >>> fmapRT bytestringToText

data LastLinesState = LastLinesState
  { llsLines :: !(Seq BS.ByteString),
    llsPartial :: ![BS.ByteString]
  }

emptyLastLinesState :: LastLinesState
emptyLastLinesState = LastLinesState Seq.empty []

combinePartial :: [BS.ByteString] -> BS.ByteString -> BS.ByteString
combinePartial [] suffix = BS.copy suffix
combinePartial parts suffix
  | BS.null suffix = BS.concat (reverse parts)
  | otherwise = BS.concat (reverse (BS.copy suffix : parts))

pushLastLinesChunk :: Int -> LastLinesState -> BS.ByteString -> LastLinesState
pushLastLinesChunk maxLines state chunk
  | maxLines <= 0 || BS.null chunk = state
  | otherwise =
      case BS.elemIndexEnd 10 chunk of
        Nothing ->
          state {llsPartial = BS.copy chunk : llsPartial state}
        Just lastNl ->
          let after = BS.drop (lastNl + 1) chunk
              newPartial = if BS.null after then [] else [BS.copy after]
              before = BS.take lastNl chunk
              (newCount, newLines) = collectFromEnd 0 [] before
              newRing
                | newCount >= maxLines = Seq.fromList newLines
                | otherwise =
                    let existing = llsLines state
                        keep = maxLines - newCount
                        existingLen = Seq.length existing
                        kept =
                          if existingLen > keep
                            then Seq.drop (existingLen - keep) existing
                            else existing
                     in kept <> Seq.fromList newLines
           in LastLinesState newRing newPartial
  where
    collectFromEnd :: Int -> [BS.ByteString] -> BS.ByteString -> (Int, [BS.ByteString])
    collectFromEnd !count acc !remBytes =
      case BS.elemIndexEnd 10 remBytes of
        Just idx ->
          let !line = BS.copy (BS.drop (idx + 1) remBytes)
              !acc' = line : acc
              !count' = count + 1
           in if count' >= maxLines
                then (count', acc')
                else collectFromEnd count' acc' (BS.take idx remBytes)
        Nothing ->
          let !line = combinePartial (llsPartial state) remBytes
           in (count + 1, line : acc)

finalizeLastLines :: Int -> LastLinesState -> Seq BS.ByteString
finalizeLastLines maxLines state
  | maxLines <= 0 = Seq.empty
  | null (llsPartial state) = llsLines state
  | otherwise =
      let !finalLine = BS.concat (reverse (llsPartial state))
          existing = llsLines state
          existingLen = Seq.length existing
          kept =
            if existingLen >= maxLines
              then Seq.drop (existingLen - maxLines + 1) existing
              else existing
       in kept Seq.|> finalLine

withCloseOnExecPipe :: ((Handle, Handle) -> IO a) -> IO a
withCloseOnExecPipe =
  Control.Exception.bracket acquire release
  where
    acquire = Control.Exception.mask_ $ do
      (readFd, writeFd) <- PosixIO.createPipe
      ( do
          PosixIO.setFdOption readFd PosixIO.CloseOnExec True
          PosixIO.setFdOption writeFd PosixIO.CloseOnExec True
        )
        `Control.Exception.onException` do
          closeFdQuietly readFd
          closeFdQuietly writeFd
      readHandle <-
        PosixIO.fdToHandle readFd `Control.Exception.onException` do
          closeFdQuietly readFd
          closeFdQuietly writeFd
      writeHandle <-
        PosixIO.fdToHandle writeFd `Control.Exception.onException` do
          hClose readHandle
          closeFdQuietly writeFd
      pure (readHandle, writeHandle)
    release (readHandle, writeHandle) =
      hClose writeHandle `Control.Exception.finally` hClose readHandle
    closeFdQuietly fd =
      PosixIO.closeFd fd `Control.Exception.catch` \(_ :: Control.Exception.IOException) -> pure ()

readProcessInterleavedLastLinesIO ::
  Int ->
  ProcessConfig stdin stdoutIgnored stderrIgnored ->
  IO Text
readProcessInterleavedLastLinesIO maxLines pc =
  withCloseOnExecPipe $ \(readHandle, writeHandle) -> do
    let pc' =
          pc
            & setStdout (useHandleOpen writeHandle)
            & setStderr (useHandleOpen writeHandle)
    withProcessTerm pc' $ \p -> do
      hClose writeHandle
      finalState <- readLoop readHandle emptyLastLinesState
      ec <- waitExitCode p
      let retained = finalizeLastLines maxLines finalState
      case ec of
        ExitSuccess ->
          pure
            ( retained
                & toList
                & map (T.decodeUtf8With T.lenientDecode)
                & T.unlines
            )
        ExitFailure _ ->
          let retainedOut = BSL.fromChunks (map (`BS.snoc` 10) (toList retained))
           in Control.Exception.throwIO (ExitCodeException ec (silently pc) retainedOut BSL.empty)
  where
    chunkSize :: Int
    chunkSize = 64 * 1024

    readLoop :: Handle -> LastLinesState -> IO LastLinesState
    readLoop h !st = do
      chunk <- BS.hGetSome h chunkSize
      if BS.null chunk
        then pure st
        else readLoop h (pushLastLinesChunk maxLines st chunk)

ourReadProcessInterleavedLastLines_ ::
  (MonadIO m) =>
  Int ->
  ProcessConfig stdin stdoutIgnored stderrIgnored ->
  ExceptT Text m Text
ourReadProcessInterleavedLastLines_ maxLines pc =
  tryIOTextET (readProcessInterleavedLastLinesIO maxLines pc)

ourReadProcessInterleaved ::
  (MonadIO m) =>
  ProcessConfig stdin stdoutIgnored stderrIgnored ->
  ExceptT Text m (ExitCode, Text)
ourReadProcessInterleaved =
  readProcessInterleaved
    >>> tryIOTextET
    >>> fmapRT (\(a, b) -> (a, bytestringToText b))

ourReadProcessInterleavedSem ::
  (Members '[P.Process] r) =>
  ProcessConfig stdin stdoutIgnored stderrIgnored ->
  Sem r (ExitCode, Text)
ourReadProcessInterleavedSem =
  P.readInterleaved
    >>> fmap (\(a, b) -> (a, bytestringToText b))

silently :: ProcessConfig stdin stdout stderr -> ProcessConfig () () ()
silently = setStderr closed >>> setStdin closed >>> setStdout closed

ignoreExitCodeException :: IO () -> IO ()
ignoreExitCodeException a = Control.Exception.catch a (\(_e :: ExitCodeException) -> pure ())
