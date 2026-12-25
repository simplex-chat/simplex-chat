{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module Simplex.Chat.Picture
  ( Input (..),
    Limits (..),
    TimeLimit (..),
    pickedLimits,
    pickedWithin,
    othersLimits,
    previewLimits,
    Failure (..),
    ImageFormat (..),
    ImageHeader (..),
    uprightSize,
    Opened (..),
    ColourProfile (..),
    PixelFormat (..),
    PrepareBox (..),
    PrepareFormat (..),
    PrepareOutput (..),
    Frames,
    framesHeader,
    framesSize,
    framesAlpha,
    framesProfile,
    displayBox,
    shareBox,
    open,
    openHeader,
    nextFrame,
    closeFrames,
    prepare,
    prepareOne,
    maxDisplaySide,
    maxDecodeMemoryMB,
    CallKind (..),
    Session,
    withSession,
    withCallLimits,
    decrypting,
    peekHeader,
    statusFailure,
  )
where

import Control.Concurrent (rtsSupportsBoundThreads)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, withMVar)
import Control.Exception (SomeException, bracketOnError, try)
import Control.Monad (forM, forM_, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson.TH as JQ
import Data.Bifunctor (first)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Internal as BI
import qualified Data.ByteString.Unsafe as BU
import Data.Char (toLower)
import Data.Foldable (maximumBy)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Maybe (maybeToList)
import Data.Ord (comparing)
import Data.Word (Word32, Word64, Word8)
import Foreign (ForeignPtr, FunPtr, Ptr, allocaBytes, castPtr, castPtrToStablePtr, castStablePtrToPtr, copyBytes, deRefStablePtr, finalizeForeignPtr, freeStablePtr, newStablePtr, nullPtr, peek, peekByteOff, plusPtr, pokeByteOff, touchForeignPtr, with, withForeignPtr)
import qualified Foreign.Concurrent as FC
import Foreign.C.String (CString, peekCAString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Simplex.Chat.Util (chunkSize)
import Simplex.Messaging.Crypto.File (CryptoFile (..), CryptoFileArgs, CryptoFileHandle, FTCryptoError (..))
import qualified Simplex.Messaging.Crypto.File as CF
import Simplex.Messaging.Parsers (dropPrefix, enumJSON)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (Handle, IOMode (..), SeekMode (..), hClose, hGetBuf, hSeek, openBinaryFile, openBinaryTempFile)
import System.IO.Unsafe (unsafePerformIO)
import UnliftIO (hFileSize, tryIO)

#include "sandbox.h"

data Input = InputBytes ByteString | InputHandle Handle | InputFile FilePath | InputEncrypted FilePath CryptoFileArgs | InputReader Word64 ReadAt | InputDIB Input

type ReadAt = Word64 -> Ptr Word8 -> Int -> IO Bool

data Limits = Limits
  { maxPixels :: Int,
    maxFileBytes :: Int64,
    memoryMB :: Int,
    displayTime :: TimeLimit,
    prepareTime :: TimeLimit
  }
  deriving (Show)

data TimeLimit = TimeLimit {baseMs :: Double, msPerMegapixel :: Double, maxMs :: Double}
  deriving (Show)

pickedLimits :: Limits
pickedLimits = pickedWithin maxDecodeMemoryMB

pickedWithin :: Int -> Limits
pickedWithin memoryMB = Limits {maxPixels = 2 ^ (28 :: Int), maxFileBytes = fromIntegral memoryMB * 1048576, memoryMB, displayTime = slowPhones $ TimeLimit 2000 250 40000, prepareTime = slowPhones $ TimeLimit 4000 500 60000}

othersLimits :: Limits
othersLimits = Limits {maxPixels = maxDisplaySide * maxDisplaySide, maxFileBytes = 128 * 1048576, memoryMB = 128, displayTime = slowPhones $ TimeLimit 1000 150 5000, prepareTime = slowPhones $ TimeLimit 2000 300 10000}

previewLimits :: Limits
previewLimits = Limits {maxPixels = 2048 * 2048, maxFileBytes = 65536, memoryMB = 40, displayTime = slowPhones $ TimeLimit 50 0 50, prepareTime = slowPhones $ TimeLimit 50 0 50}

slowPhones :: TimeLimit -> TimeLimit
slowPhones (TimeLimit base perMegapixel maxTime) = TimeLimit (base * 1.5) (perMegapixel * 1.5) (maxTime * 1.5)

data Failure = FUnsupported | FUnknownFormat String | FTooLarge | FRefused String | FTransient String
  deriving (Eq, Show)

data ImageFormat = JPEG | PNG | WebP | GIF | BMP | TIFF
  deriving (Eq, Show)

data ImageHeader = ImageHeader
  { format :: ImageFormat,
    width :: Int,
    height :: Int,
    frameCount :: Int,
    loopCount :: Int,
    orientation :: Int
  }
  deriving (Eq, Show)

uprightSize :: ImageHeader -> (Int, Int)
uprightSize ImageHeader {width, height, orientation}
  | orientation >= 5 = (height, width)
  | otherwise = (width, height)

data Opened = OpenedStill | OpenedAnimation | OpenedFirstFrame | OpenedBeyondOthers
  deriving (Eq, Show)

data ColourProfile = CPNone | CPDisplayP3
  deriving (Eq, Show)

data PixelFormat = PremultipliedRGBA | PremultipliedBGRA
  deriving (Eq, Show)

data Frames = Frames
  { framesHeader :: ImageHeader,
    framesSize :: (Int, Int),
    framesAlpha :: Bool,
    framesProfile :: ColourProfile,
    framesStill :: Bool,
    framesSession :: MVar (Maybe Session),
    framesTimeoutMs :: Double,
    framesLimits :: Limits,
    framesCheck :: IO (Either Failure ())
  }

data PrepareFormat = PrepareAuto | PrepareJPEG | PreparePNG
  deriving (Eq, Show)

data PrepareOutput = PrepareFile PrepareFormat Int | PrepareDataUri Int
  deriving (Eq, Show)

data PrepareBox = HalvedWithin Int | FittedWithin Int
  deriving (Eq, Show)

data CallKind = CallDisplay | CallPrepare | CallHeader

data Sandbox

type Session = ForeignPtr Sandbox

displayBox :: PrepareBox
displayBox = HalvedWithin maxDisplaySide

shareBox :: PrepareBox
shareBox = FittedWithin 2000

open :: Limits -> Input -> (Int, Int) -> IO (Either Failure (Opened, Frames))
open limits input (boxWidth, boxHeight)
  | any (\side -> side < 1 || toInteger side > toInteger (maxBound :: Word32)) [boxWidth, boxHeight] = pure $ Left $ FRefused "invalid picture box"
  | otherwise = withSession CallDisplay limits input \session header fileBytes stepMs releaseInput framesCheck -> do
      let opened = openedAs fileBytes header
      (opened,) <$> startFrames session header stepMs (opened /= OpenedAnimation) releaseInput framesCheck
  where
    startFrames session framesHeader stepMs framesStill releaseInput framesCheck = do
      (alpha, profile, w, h) <- ExceptT $ withForeignPtr session \s -> allocaBytes #{size sandbox_frames} \frames -> runExceptT do
        status <- liftIO $ sandboxStart s (fromIntegral boxWidth) (fromIntegral boxHeight) (if framesStill then #{const PLAYBACK_STILL} else #{const PLAYBACK_ANIMATION}) (timeoutNs stepMs) frames
        checkStatus s status
        liftIO $
          (,,,)
            <$> (#{peek sandbox_frames, alpha} frames :: IO Word32)
            <*> (#{peek sandbox_frames, profile} frames :: IO Word32)
            <*> (#{peek sandbox_frames, width} frames :: IO Word32)
            <*> (#{peek sandbox_frames, height} frames :: IO Word32)
      unless framesStill $ ExceptT framesCheck >> liftIO releaseInput
      framesSession <- liftIO $ newMVar $ Just session
      pure
        Frames
          { framesHeader,
            framesSize = (fromIntegral w, fromIntegral h),
            framesAlpha = alpha /= 0,
            framesProfile = if profile == 1 then CPDisplayP3 else CPNone,
            framesStill,
            framesSession,
            framesTimeoutMs = stepMs,
            framesLimits = limits,
            framesCheck
          }

openHeader :: Limits -> Input -> IO (Either Failure (Opened, ImageHeader))
openHeader limits input = withSession CallHeader limits input \session header fileBytes _ _ _ ->
  (openedAs fileBytes header, header) <$ liftIO (finalizeForeignPtr session)

openedAs :: Int64 -> ImageHeader -> Opened
openedAs fileBytes ImageHeader {format, frameCount, width, height}
  | frameCount < 2 = OpenedStill
  | frameCount <= 1000 && max width height <= 4096 && pixels <= 1920 * 1920 && fileBytes <= 32 * 1048576 = OpenedAnimation
  | pixels > toInteger (maxPixels othersLimits) || fileBytes > maxFileBytes othersLimits || memory > toInteger (memoryMB othersLimits) * 1048576 = OpenedBeyondOthers
  | otherwise = OpenedFirstFrame
  where
    pixels = toInteger width * toInteger height
    memory = toInteger initialMemoryBytes + toInteger fileBytes + canvasBuffers * 4 * pixels
    canvasBuffers = if format == GIF then 1 else 2

nextFrame :: Frames -> PixelFormat -> Ptr Word8 -> Int -> Int -> IO (Either Failure Int)
nextFrame Frames {framesStill, framesSession, framesTimeoutMs, framesLimits, framesCheck} pixelFormat pixels rowBytes height = (if framesStill then oneLargeAtATime framesLimits else id) $ modifyMVar framesSession \case
  Nothing -> pure (Nothing, Left $ FRefused "image is closed")
  Just session -> do
    r <- withForeignPtr session \s -> with 0 \duration -> do
      status <- sandboxNext s (timeoutNs framesTimeoutMs) (pixelCode pixelFormat) pixels (fromIntegral rowBytes) (fromIntegral $ max 0 height) duration
      if status == 0 then Right . fromIntegral @Word32 <$> peek duration else Left . statusFailure status <$> statusMessage s status
    if framesStill
      then do
        checked <- either (pure . Left) (\duration -> (duration <$) <$> framesCheck) r
        (Nothing, checked) <$ finalizeForeignPtr session
      else pure (Just session, r)
  where
    pixelCode = \case
      PremultipliedRGBA -> #{const PIXELS_RGBA}
      PremultipliedBGRA -> #{const PIXELS_BGRA}

closeFrames :: Frames -> IO ()
closeFrames Frames {framesSession} = modifyMVar_ framesSession \session -> Nothing <$ mapM_ finalizeForeignPtr session

prepare :: Limits -> Input -> PrepareBox -> Bool -> (Opened -> [PrepareOutput]) -> IO (Either Failure (Opened, [Either String ByteString]))
prepare limits input box square outputs = withSession CallPrepare limits input \session header fileBytes stepMs _ check -> do
  let opened = openedAs fileBytes header
      requested = outputs opened
      count = length requested
  when (maxSide < 1 || toInteger maxSide > toInteger (maxBound :: Word32) || count < 1 || count > #{const SANDBOX_MAX_PREPARED} || any invalidOutput requested) $
    throwError $ FRefused "invalid prepare options"
  results <- ExceptT $ withForeignPtr session \s ->
    allocaBytes (#{size sandbox_prepare_request} * #{const SANDBOX_MAX_PREPARED}) \requests ->
      allocaBytes (#{size sandbox_prepared} * #{const SANDBOX_MAX_PREPARED}) \prepared -> runExceptT do
        liftIO $ forM_ (zip [0 ..] requested) \(i, output) -> pokeRequest (requests `plusPtr` (i * #{size sandbox_prepare_request})) output
        status <- liftIO $ sandboxPrepare s (fromIntegral maxSide) boxOptions (fromIntegral count) requests (timeoutNs stepMs) prepared
        checkStatus s status
        liftIO $ forM (zip [0 ..] requested) \(i, output) -> readPrepared output (prepared `plusPtr` (i * #{size sandbox_prepared}))
  ExceptT check
  liftIO $ finalizeForeignPtr session
  pure (opened, results)
  where
    (maxSide, fitted) = case box of
      HalvedWithin side -> (side, 0)
      FittedWithin side -> (side, #{const PREPARE_FITTED})
    boxOptions = fitted .|. if square then #{const PREPARE_SQUARE} else 0
    invalidOutput output = let maxSize = outputMaxSize output in maxSize < 1 || toInteger maxSize > toInteger (maxBound :: Word32)
    pokeRequest p output = do
      #{poke sandbox_prepare_request, request} p (requestCode output)
      #{poke sandbox_prepare_request, max_size} p (fromIntegral (outputMaxSize output) :: Word32)
    outputMaxSize = \case
      PrepareFile _ maxSize -> maxSize
      PrepareDataUri maxSize -> maxSize
    requestCode :: PrepareOutput -> Word32
    requestCode = \case
      PrepareFile PrepareAuto _ -> #{const PREPARE_AUTO}
      PrepareFile PrepareJPEG _ -> #{const PREPARE_JPEG}
      PrepareFile PreparePNG _ -> #{const PREPARE_PNG}
      PrepareDataUri _ -> #{const PREPARE_AUTO} .|. #{const PREPARE_DATA_URI}
    readPrepared :: PrepareOutput -> Ptr () -> IO (Either String ByteString)
    readPrepared output p = do
      bytes <- #{peek sandbox_prepared, bytes} p :: IO (Ptr Word8)
      if bytes == nullPtr
        then Left <$> peekCAString (p `plusPtr` #{offset sandbox_prepared, message})
        else do
          size <- #{peek sandbox_prepared, size} p :: IO Word32
          code <- #{peek sandbox_prepared, format} p :: IO Word32
          encoded <- B.packCStringLen (castPtr bytes, fromIntegral size)
          pure $ Right $ case output of
            PrepareFile {} -> encoded
            PrepareDataUri _ -> "data:image/" <> (if code == #{const FORMAT_PNG} then "png" else "jpg") <> ";base64," <> B64.encode encoded

prepareOne :: Limits -> Input -> Bool -> PrepareOutput -> IO (Either String ByteString)
prepareOne limits input square output =
  prepare limits input displayBox square (const [output]) >>= \case
    Right (_, [result]) -> pure result
    Right _ -> pure $ Left "invalid sandbox output"
    Left e -> pure $ Left $ failureText e

failureText :: Failure -> String
failureText = \case
  FUnsupported -> "unsupported image format"
  FUnknownFormat e -> e
  FTooLarge -> "image is too large"
  FRefused e -> e
  FTransient e -> e

withSession :: CallKind -> Limits -> Input -> (Session -> ImageHeader -> Int64 -> Double -> IO () -> IO (Either Failure ()) -> ExceptT Failure IO a) -> IO (Either Failure a)
withSession call limits@Limits {maxPixels} input action =
  withInput limits input \fileBytes openSandbox releaseInput check -> oneLargeAtATime limits $ withCallLimits call limits \l ->
    with nullPtr \sessionPtr -> allocaBytes #{size sandbox_header} \header ->
      bracketOnError (openSandbox l sessionPtr header >>= \status -> (status,) <$> (peek sessionPtr >>= \s -> FC.newForeignPtr s (sandboxClose s >> releaseInput))) (finalizeForeignPtr . snd) \(status, session) -> do
        r <- runExceptT do
          imageHeader@ImageHeader {width, height} <- ExceptT $ withForeignPtr session \s -> runExceptT $ checkStatus s status >> ExceptT (peekHeader header)
          let pixels = toInteger width * toInteger height
          when (pixels > toInteger maxPixels) $ throwError FTooLarge
          action session imageHeader fileBytes (msForPixels (callTime call limits) pixels) releaseInput check
        r <$ either (const $ finalizeForeignPtr session) (const $ pure ()) r

callTime :: CallKind -> Limits -> TimeLimit
callTime = \case
  CallPrepare -> prepareTime
  _ -> displayTime

msForPixels :: TimeLimit -> Integer -> Double
msForPixels TimeLimit {baseMs, msPerMegapixel, maxMs} pixels = min maxMs $ baseMs + msPerMegapixel * fromInteger pixels / 1000000

type Opener = Ptr () -> Ptr (Ptr Sandbox) -> Ptr () -> IO CInt

withInput :: Limits -> Input -> (Int64 -> Opener -> IO () -> IO (Either Failure ()) -> IO (Either Failure a)) -> IO (Either Failure a)
withInput limits@Limits {maxFileBytes} input action = case input of
  InputBytes bytes -> fromBytes bytes
  InputReader size readAt -> fromReader size readAt (pure ()) unchecked
  InputDIB dib -> withInput limits dib \fileBytes openSandbox ->
    action fileBytes \l session header -> #{poke sandbox_limits, input} l (#{const INPUT_DIB} :: Word32) >> openSandbox l session header
  InputHandle h -> fromHandle h $ pure ()
  InputFile path -> bracketOnError (openBinaryFile path ReadMode) hClose \h -> fromHandle h $ hClose h
  InputEncrypted path args ->
    let file = CryptoFile path $ Just args
     in bracketOnError (runExceptT $ CF.openFile file ReadMode) (mapM_ CF.closeFile) \case
          Left e -> pure $ Left $ FRefused $ show e
          Right h -> decrypting file h >>= either (\e -> Left e <$ CF.closeFile h) (\(size, readAt, check) -> fromReader size readAt (CF.closeFile h) check)
  where
    unchecked = pure $ Right ()
    fromHandle h close =
      tryIO (hFileSize h) >>= \case
        Right size -> fromReader (fromInteger size) (\offset destination n -> hSeek h AbsoluteSeek (toInteger offset) >> (== n) <$> hGetBuf h destination n) close unchecked
        Left _ -> withCopy limits h close fromHandle
    fromBytes bytes = within (fromIntegral $ B.length bytes) (pure ()) \fileBytes -> do
      let (buf, len) = BI.toForeignPtr0 bytes
      runOnce (touchForeignPtr buf) >>= \releaseInput -> action fileBytes (sandboxOpen (unsafeForeignPtrToPtr buf) (fromIntegral len)) releaseInput unchecked
    fromReader size readAt close check = within (fromIntegral size) close \fileBytes -> withReader size readAt close \openSandbox releaseInput -> action fileBytes openSandbox releaseInput check
    within fileBytes close run
      | fileBytes > maxFileBytes = Left FTooLarge <$ close
      | otherwise = run fileBytes

withCopy :: Limits -> Handle -> IO () -> (Handle -> IO () -> IO (Either Failure a)) -> IO (Either Failure a)
withCopy Limits {maxFileBytes} h close action = do
  dir <- getTemporaryDirectory
  bracketOnError (openBinaryTempFile dir "picture") remove \file@(_, copy) -> do
    copied <- copyTo copy 0
    close
    either (\e -> Left e <$ remove file) (\_ -> action copy $ remove file) copied
  where
    remove (path, copy) = hClose copy >> void (tryIO $ removeFile path)
    copyTo copy copied = do
      chunk <- B.hGetSome h chunkSize
      let total = copied + fromIntegral (B.length chunk)
      if
        | B.null chunk -> pure $ Right ()
        | total > maxFileBytes -> pure $ Left FTooLarge
        | otherwise -> B.hPut copy chunk >> copyTo copy total

decrypting :: CryptoFile -> CryptoFileHandle -> IO (Either Failure (Word64, ReadAt, IO (Either Failure ())))
decrypting file h = do
  fileSize <- CF.getFileContentsSize file
  if fileSize < 0
    then pure $ Left $ FRefused $ show FTCEInvalidFileSize
    else do
      let size = fromInteger fileSize
      initial <- CF.hGetPosn h
      stream <- newMVar (0, initial, M.empty)
      let readAt offset destination n = modifyMVar stream \(position, st, marks) -> do
            let (start, from) = latestState offset position st marks
            CF.hSetPosn from
            decrypt start (offset - start) skip marks >>= \case
              Nothing -> pure ((position, st, marks), False)
              Just marks' ->
                decrypt offset (fromIntegral n) (copyTo destination) marks' >>= \case
                  Nothing -> pure ((position, st, marks'), False)
                  Just marks'' -> (\advanced -> ((offset + fromIntegral n, advanced, marks''), True)) <$> CF.hGetPosn h
          check = modifyMVar stream \(position, st, marks) -> do
            let (start, from) = latestState size position st marks
            CF.hSetPosn from
            decrypt start (size - start) skip marks >>= \case
              Nothing -> pure ((position, st, marks), Left $ FRefused $ show FTCEInvalidFileSize)
              Just marks' -> ((position, st, marks'),) . first (FRefused . show) <$> runExceptT (CF.hGetTag h)
          latestState offset position st marks =
            maximumBy (comparing fst) $ (0, initial) :| [(position, st) | position <= offset] <> maybeToList (M.lookupLE offset marks)
      pure $ Right (size, readAt, check)
  where
    skip _ _ = pure ()
    copyTo destination at plain = BU.unsafeUseAsCStringLen plain \(p, len) -> copyBytes (destination `plusPtr` at) (castPtr p) len
    decrypt start count write marks = do
      let go done marks'
            | done >= count = pure $ Just marks'
            | otherwise = do
                let at = start + done
                    n = fromIntegral $ min (count - done) (chunkSize - at `mod` chunkSize)
                    end = at + fromIntegral n
                plain <- CF.hGet h n
                if B.length plain /= n
                  then pure Nothing
                  else do
                    write (fromIntegral done) plain
                    marks'' <- if end `mod` chunkSize == 0 then (\s -> M.insert end s marks') <$> CF.hGetPosn h else pure marks'
                    go (done + fromIntegral n) marks''
      go 0 marks

withReader :: Word64 -> ReadAt -> IO () -> (Opener -> IO () -> IO a) -> IO a
withReader size readAt close action
  | rtsSupportsBoundThreads =
      bracketOnError (newStablePtr readAt >>= \context -> (context,) <$> runOnce (freeStablePtr context >> close)) snd \(context, releaseInput) ->
        action (sandboxOpenReader sandboxReadInput (castStablePtrToPtr context) size) releaseInput
  | otherwise = runOnce close >>= action \_ _ _ -> pure (#{const SANDBOX_INVALID_ARGUMENT})

runOnce :: IO () -> IO (IO ())
runOnce act = (\pending -> modifyMVar_ pending (pure () <$)) <$> newMVar act

readInput :: ReadInput
readInput context offset destination size = do
  readAt <- deRefStablePtr (castPtrToStablePtr context) :: IO ReadAt
  either (const 1) (\ok -> if ok then 0 else 1) <$> try @SomeException (readAt offset destination $ fromIntegral size)

withCallLimits :: CallKind -> Limits -> (Ptr () -> IO a) -> IO a
withCallLimits call callLimits@Limits {memoryMB} action =
  allocaBytes #{size sandbox_limits} \limits -> do
    #{poke sandbox_limits, memory_limit} limits (fromIntegral memoryMB * 1048576 :: Word64)
    #{poke sandbox_limits, timeout_ns} limits (timeoutNs $ baseMs $ callTime call callLimits)
    #{poke sandbox_limits, call} limits $ case call of
      CallDisplay -> #{const CALL_DISPLAY} :: Word32
      CallPrepare -> #{const CALL_PREPARE}
      CallHeader -> #{const CALL_HEADER}
    #{poke sandbox_limits, input} limits (#{const INPUT_FILE} :: Word32)
    action limits

timeoutNs :: Double -> Word64
timeoutNs ms = round (max 0 ms * 1000000)

peekHeader :: Ptr () -> IO (Either Failure ImageHeader)
peekHeader header = do
  formatCode <- #{peek sandbox_header, format} header :: IO Word32
  width <- fromIntegral @Word32 <$> #{peek sandbox_header, width} header
  height <- fromIntegral @Word32 <$> #{peek sandbox_header, height} header
  frameCount <- fromIntegral @Word32 <$> #{peek sandbox_header, frames} header
  loopCount <- fromIntegral @Word32 <$> #{peek sandbox_header, loops} header
  orientation <- fromIntegral @Word32 <$> #{peek sandbox_header, orientation} header
  let imageHeader format = ImageHeader {format, width, height, frameCount, loopCount, orientation}
  pure $ case formatCode of
    #{const FORMAT_JPEG} -> Right $ imageHeader JPEG
    #{const FORMAT_PNG} -> Right $ imageHeader PNG
    #{const FORMAT_WEBP} -> Right $ imageHeader WebP
    #{const FORMAT_GIF} -> Right $ imageHeader GIF
    #{const FORMAT_BMP} -> Right $ imageHeader BMP
    #{const FORMAT_TIFF} -> Right $ imageHeader TIFF
    _ -> Left $ FRefused "invalid sandbox output"

checkStatus :: Ptr Sandbox -> CInt -> ExceptT Failure IO ()
checkStatus session status = when (status /= 0) $ liftIO (statusMessage session status) >>= throwError . statusFailure status

statusFailure :: CInt -> String -> Failure
statusFailure status message = case status of
  #{const SANDBOX_UNSUPPORTED} -> FUnsupported
  #{const SANDBOX_UNKNOWN_FORMAT} -> FUnknownFormat message
  #{const SANDBOX_MEMORY_LIMIT} -> FTooLarge
  #{const SANDBOX_OUT_OF_MEMORY} -> FTransient message
  #{const SANDBOX_SIGNAL_HANDLER} -> FTransient message
  #{const SANDBOX_INPUT} -> FTransient message
  _ -> FRefused message

statusMessage :: Ptr Sandbox -> CInt -> IO String
statusMessage session status = peekCAString =<< if session /= nullPtr then sandboxMessage session else sandboxStatusMessage status

largeCallLock :: MVar ()
largeCallLock = unsafePerformIO $ newMVar ()
{-# NOINLINE largeCallLock #-}

oneLargeAtATime :: Limits -> IO a -> IO a
oneLargeAtATime limits action
  | memoryMB limits > memoryMB othersLimits = withMVar largeCallLock $ const action
  | otherwise = action

maxDisplaySide :: Int
maxDisplaySide = #{const SANDBOX_DISPLAY_SIDE}

maxDecodeMemoryMB :: Int
#if defined(mobileBuild)
maxDecodeMemoryMB = 512
#else
maxDecodeMemoryMB = 1024
#endif

foreign import ccall unsafe "sandbox_initial_memory" initialMemoryBytes :: Word64

foreign import ccall safe "sandbox_open" sandboxOpen :: Ptr Word8 -> CSize -> Opener

type ReadInput = Ptr () -> Word64 -> Ptr Word8 -> Word32 -> IO CInt

foreign export ccall "media_sandbox_read_input" readInput :: ReadInput

foreign import ccall "&media_sandbox_read_input" sandboxReadInput :: FunPtr ReadInput

foreign import ccall safe "sandbox_open_reader" sandboxOpenReader :: FunPtr ReadInput -> Ptr () -> Word64 -> Opener

foreign import ccall safe "sandbox_prepare" sandboxPrepare :: Ptr Sandbox -> Word32 -> Word32 -> Word32 -> Ptr () -> Word64 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_start" sandboxStart :: Ptr Sandbox -> Word32 -> Word32 -> Word32 -> Word64 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_next" sandboxNext :: Ptr Sandbox -> Word64 -> Word32 -> Ptr Word8 -> CSize -> Word32 -> Ptr Word32 -> IO CInt

foreign import ccall "sandbox_close" sandboxClose :: Ptr Sandbox -> IO ()

foreign import ccall unsafe "sandbox_message" sandboxMessage :: Ptr Sandbox -> IO CString

foreign import ccall unsafe "sandbox_status_message" sandboxStatusMessage :: CInt -> IO CString

$(JQ.deriveFromJSON (enumJSON $ map toLower . dropPrefix "Prepare") ''PrepareFormat)
