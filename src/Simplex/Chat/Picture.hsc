{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module Simplex.Chat.Picture
  ( Input (..),
    Limits (..),
    pickedLimits,
    pickedWithin,
    othersLimits,
    Failure (..),
    ImageFormat (..),
    ImageHeader (..),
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
    nextFrame,
    closeFrames,
    prepare,
    prepareOne,
    bmpFileHeader,
    maxDisplaySide,
    maxDecodeMemoryMB,
    CallKind (..),
    Session,
    withSession,
    withCallLimits,
    peekHeader,
    statusFailure,
    sandboxNowNs,
  )
where

import Control.Concurrent (rtsSupportsBoundThreads)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, withMVar)
import Control.Exception (SomeException, bracket, bracketOnError, try)
import Control.Monad (forM, forM_, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson.TH as JQ
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as LB
import qualified Data.ByteString.Unsafe as BU
import Data.Char (toLower)
import Data.Int (Int64)
import Data.Word (Word32, Word64, Word8)
import Foreign (FinalizerPtr, ForeignPtr, FunPtr, Ptr, allocaBytes, castPtr, castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, finalizeForeignPtr, freeStablePtr, newForeignPtr, newStablePtr, nullPtr, peek, peekByteOff, plusPtr, pokeByteOff, with, withForeignPtr)
import Foreign.C.String (CString, peekCAString)
import Foreign.C.Types (CInt (..), CSize (..))
import Simplex.Messaging.Parsers (dropPrefix, enumJSON)
import System.IO (Handle, SeekMode (..), hGetBuf, hSeek)
import System.IO.Unsafe (unsafePerformIO)
import UnliftIO (hFileSize, tryIO)

#include "sandbox.h"

data Input = InputBytes ByteString | InputHandle Handle | InputReader Word64 ReadAt

type ReadAt = Word64 -> Ptr Word8 -> Int -> IO Bool

data Limits = Limits
  { maxPixels :: Int,
    maxFileBytes :: Int64,
    memoryMB :: Int,
    timeoutMs :: Int
  }
  deriving (Show)

pickedLimits :: Limits
pickedLimits = pickedWithin maxDecodeMemoryMB

pickedWithin :: Int -> Limits
pickedWithin memoryMB = Limits {maxPixels = 2 ^ (28 :: Int), maxFileBytes = fromIntegral memoryMB * 1048576, memoryMB, timeoutMs = 10000}

othersLimits :: Limits
othersLimits = Limits {maxPixels = maxDisplaySide * maxDisplaySide, maxFileBytes = 128 * 1048576, memoryMB = 128, timeoutMs = 10000}

data Failure = FUnsupported | FTooLarge | FRefused String | FTransient String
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
    framesTimeoutMs :: Int
  }

data PrepareFormat = PrepareAuto | PrepareJPEG | PreparePNG
  deriving (Eq, Show)

data PrepareOutput = PrepareFile PrepareFormat Int | PrepareDataUri Int
  deriving (Eq, Show)

data PrepareBox = HalvedWithin Int | FittedWithin Int
  deriving (Eq, Show)

data CallKind = CallDisplay | CallPrepare

data Sandbox

type Session = ForeignPtr Sandbox

displayBox :: PrepareBox
displayBox = HalvedWithin maxDisplaySide

shareBox :: PrepareBox
shareBox = FittedWithin 2000

open :: Limits -> Input -> (Int, Int) -> IO (Either Failure (Opened, Frames))
open limits input (boxWidth, boxHeight)
  | any (\side -> side < 1 || toInteger side > toInteger (maxBound :: Word32)) [boxWidth, boxHeight] = pure $ Left $ FRefused "invalid picture box"
  | otherwise = oneLargeAtATime limits $ withSession CallDisplay limits input \session header fileBytes stepMs -> do
      let opened = openedAs fileBytes header
      (opened,) <$> startFrames session header stepMs (opened /= OpenedAnimation)
  where
    startFrames session framesHeader stepMs framesStill = do
      (alpha, profile, w, h) <- ExceptT $ withForeignPtr session \s -> allocaBytes #{size sandbox_frames} \frames -> runExceptT do
        deadline <- liftIO $ deadlineAfter stepMs
        status <- liftIO $ sandboxStart s (fromIntegral boxWidth) (fromIntegral boxHeight) (if framesStill then #{const PLAYBACK_STILL} else #{const PLAYBACK_ANIMATION}) deadline frames
        checkStatus s status
        liftIO $
          (,,,)
            <$> (#{peek sandbox_frames, alpha} frames :: IO Word32)
            <*> (#{peek sandbox_frames, profile} frames :: IO Word32)
            <*> (#{peek sandbox_frames, width} frames :: IO Word32)
            <*> (#{peek sandbox_frames, height} frames :: IO Word32)
      framesSession <- liftIO $ newMVar $ Just session
      pure
        Frames
          { framesHeader,
            framesSize = (fromIntegral w, fromIntegral h),
            framesAlpha = alpha /= 0,
            framesProfile = if profile == 1 then CPDisplayP3 else CPNone,
            framesStill,
            framesSession,
            framesTimeoutMs = stepMs
          }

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

nextFrame :: Frames -> PixelFormat -> Ptr Word8 -> Int -> IO (Either String Int)
nextFrame Frames {framesStill, framesSession, framesTimeoutMs} pixelFormat pixels rowBytes = modifyMVar framesSession \case
  Nothing -> pure (Nothing, Left "image is closed")
  Just session -> do
    r <- withForeignPtr session \s -> with 0 \duration -> do
      deadline <- deadlineAfter framesTimeoutMs
      status <- sandboxNext s deadline (pixelCode pixelFormat) pixels (fromIntegral rowBytes) duration
      if status == 0 then Right . fromIntegral @Word32 <$> peek duration else Left <$> statusMessage s status
    if framesStill then (Nothing, r) <$ finalizeForeignPtr session else pure (Just session, r)
  where
    pixelCode = \case
      PremultipliedRGBA -> #{const PIXELS_RGBA}
      PremultipliedBGRA -> #{const PIXELS_BGRA}

closeFrames :: Frames -> IO ()
closeFrames Frames {framesSession} = modifyMVar_ framesSession \session -> Nothing <$ mapM_ finalizeForeignPtr session

prepare :: Limits -> Input -> PrepareBox -> Bool -> (Opened -> [PrepareOutput]) -> IO (Either Failure (Opened, [Either String ByteString]))
prepare limits input box square outputs = oneLargeAtATime limits $ withSession CallPrepare limits input \session header fileBytes stepMs -> do
  let opened = openedAs fileBytes header
      requested = outputs opened
      count = length requested
  when (maxSide < 1 || toInteger maxSide > toInteger (maxBound :: Word32) || count < 1 || count > #{const SANDBOX_MAX_PREPARED} || any invalidOutput requested) $
    throwError $ FRefused "invalid prepare options"
  results <- ExceptT $ withForeignPtr session \s ->
    allocaBytes (#{size sandbox_prepare_request} * #{const SANDBOX_MAX_PREPARED}) \requests ->
      allocaBytes (#{size sandbox_prepared} * #{const SANDBOX_MAX_PREPARED}) \prepared -> runExceptT do
        liftIO $ forM_ (zip [0 ..] requested) \(i, output) -> pokeRequest (requests `plusPtr` (i * #{size sandbox_prepare_request})) output
        deadline <- liftIO $ deadlineAfter stepMs
        status <- liftIO $ sandboxPrepare s (fromIntegral maxSide) boxOptions (fromIntegral count) requests deadline prepared
        checkStatus s status
        liftIO $ forM (zip [0 ..] requested) \(i, output) -> readPrepared output (prepared `plusPtr` (i * #{size sandbox_prepared}))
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
  FTooLarge -> "image is too large"
  FRefused e -> e
  FTransient e -> e

withSession :: CallKind -> Limits -> Input -> (Session -> ImageHeader -> Int64 -> Int -> ExceptT Failure IO a) -> IO (Either Failure a)
withSession call limits@Limits {maxPixels, timeoutMs} input action =
  withInput limits input \fileBytes openSandbox -> withCallLimits call limits \l ->
    with nullPtr \sessionPtr -> allocaBytes #{size sandbox_header} \header ->
      bracketOnError (openSandbox l sessionPtr header >>= \status -> (status,) <$> (peek sessionPtr >>= newForeignPtr sandboxCloseFinalizer)) (finalizeForeignPtr . snd) \(status, session) -> do
        r <- runExceptT do
          imageHeader@ImageHeader {width, height} <- ExceptT $ withForeignPtr session \s -> runExceptT $ checkStatus s status >> ExceptT (peekHeader header)
          let pixels = toInteger width * toInteger height
          when (pixels > toInteger maxPixels) $ throwError FTooLarge
          action session imageHeader fileBytes $ timeoutMs + fromInteger (nsPerPixel * pixels `div` 1000000)
        r <$ either (const $ finalizeForeignPtr session) (const $ pure ()) r
  where
    nsPerPixel = case call of
      CallDisplay -> 2000
      CallPrepare -> 50000

type Opener = Ptr () -> Ptr (Ptr Sandbox) -> Ptr () -> IO CInt

withInput :: Limits -> Input -> (Int64 -> Opener -> IO (Either Failure a)) -> IO (Either Failure a)
withInput Limits {maxFileBytes} input action = case input of
  InputBytes bytes -> fromBytes bytes
  InputReader size readAt -> fromReader size readAt
  InputHandle h ->
    tryIO (hFileSize h) >>= \case
      Right size -> fromReader (fromInteger size) \offset destination n -> hSeek h AbsoluteSeek (toInteger offset) >> (== n) <$> hGetBuf h destination n
      Left _ -> fromBytes . LB.toStrict =<< LB.hGet h (fromIntegral maxFileBytes + 1)
  where
    fromBytes bytes = within (fromIntegral $ B.length bytes) \fileBytes ->
      BU.unsafeUseAsCStringLen bytes \(buf, len) -> action fileBytes $ sandboxOpen (castPtr buf) (fromIntegral len)
    fromReader size readAt = within (fromIntegral size) \fileBytes -> withReader size readAt $ action fileBytes
    within fileBytes run
      | fileBytes > maxFileBytes = pure $ Left FTooLarge
      | otherwise = run fileBytes

withReader :: Word64 -> ReadAt -> (Opener -> IO a) -> IO a
withReader size readAt action
  | rtsSupportsBoundThreads = bracket (newStablePtr readAt) freeStablePtr \context -> action $ sandboxOpenReader sandboxReadInput (castStablePtrToPtr context) size
  | otherwise = action \_ _ _ -> pure (#{const SANDBOX_INVALID_ARGUMENT})

readInput :: ReadInput
readInput context offset destination size = do
  readAt <- deRefStablePtr (castPtrToStablePtr context) :: IO ReadAt
  either (const 1) (\ok -> if ok then 0 else 1) <$> try @SomeException (readAt offset destination $ fromIntegral size)

withCallLimits :: CallKind -> Limits -> (Ptr () -> IO a) -> IO a
withCallLimits call Limits {memoryMB, timeoutMs} action =
  allocaBytes #{size sandbox_limits} \limits -> do
    #{poke sandbox_limits, memory_limit} limits (fromIntegral memoryMB * 1048576 :: Word64)
    deadlineAfter timeoutMs >>= #{poke sandbox_limits, deadline_ns} limits
    #{poke sandbox_limits, call} limits $ case call of
      CallDisplay -> #{const CALL_DISPLAY} :: Word32
      CallPrepare -> #{const CALL_PREPARE}
    action limits

deadlineAfter :: Int -> IO Word64
deadlineAfter ms
  | ms > 0 = (+ fromIntegral ms * 1000000) <$> sandboxNowNs
  | otherwise = pure 0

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
  #{const SANDBOX_MEMORY_LIMIT} -> FTooLarge
  #{const SANDBOX_OUT_OF_MEMORY} -> FTransient message
  #{const SANDBOX_SIGNAL_HANDLER} -> FTransient message
  #{const SANDBOX_INPUT} -> FTransient message
  _ -> FRefused message

statusMessage :: Ptr Sandbox -> CInt -> IO String
statusMessage session status = peekCAString =<< if session /= nullPtr then sandboxMessage session else sandboxStatusMessage status

bmpFileHeader :: ByteString -> ByteString
bmpFileHeader dib = "BM" <> le32 (14 + toInteger (B.length dib)) <> le32 0 <> le32 (14 + infoSize + masks + entries * entrySize)
  where
    infoSize = unsigned 0 4
    core = infoSize == 12
    bitCount = if core then field 10 2 else field 14 2
    compression = field 16 4
    colours = field 32 4
    masks
      | infoSize == 40 && compression == 3 = 12
      | infoSize == 40 && compression == 6 = 16
      | otherwise = 0
    entries
      | colours == 0 && bitCount `elem` [1, 2, 4, 8] = 2 ^ bitCount
      | otherwise = colours
    entrySize = if core then 3 else 4
    field offset size
      | toInteger (offset + size) <= infoSize = unsigned offset size
      | otherwise = 0
    unsigned offset size = B.foldr' (\b n -> n * 256 + toInteger b) 0 $ B.take size $ B.drop offset dib
    le32 n = B.pack [fromInteger (min 0xFFFFFFFF n `div` 256 ^ i) | i <- [0 .. 3 :: Int]]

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

foreign import ccall unsafe "sandbox_now_ns" sandboxNowNs :: IO Word64

foreign import ccall unsafe "sandbox_initial_memory" initialMemoryBytes :: Word64

foreign import ccall safe "sandbox_open" sandboxOpen :: Ptr Word8 -> CSize -> Opener

type ReadInput = Ptr () -> Word64 -> Ptr Word8 -> Word32 -> IO CInt

foreign export ccall "media_sandbox_read_input" readInput :: ReadInput

foreign import ccall "&media_sandbox_read_input" sandboxReadInput :: FunPtr ReadInput

foreign import ccall safe "sandbox_open_reader" sandboxOpenReader :: FunPtr ReadInput -> Ptr () -> Word64 -> Opener

foreign import ccall safe "sandbox_prepare" sandboxPrepare :: Ptr Sandbox -> Word32 -> Word32 -> Word32 -> Ptr () -> Word64 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_start" sandboxStart :: Ptr Sandbox -> Word32 -> Word32 -> Word32 -> Word64 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_next" sandboxNext :: Ptr Sandbox -> Word64 -> Word32 -> Ptr Word8 -> CSize -> Ptr Word32 -> IO CInt

foreign import ccall "&sandbox_close" sandboxCloseFinalizer :: FinalizerPtr Sandbox

foreign import ccall unsafe "sandbox_message" sandboxMessage :: Ptr Sandbox -> IO CString

foreign import ccall unsafe "sandbox_status_message" sandboxStatusMessage :: CInt -> IO CString

$(JQ.deriveFromJSON (enumJSON $ map toLower . dropPrefix "Prepare") ''PrepareFormat)
