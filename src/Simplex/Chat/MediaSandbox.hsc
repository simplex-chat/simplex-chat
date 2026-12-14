{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module Simplex.Chat.MediaSandbox
  ( ImageFormat(..)
  , ImageHeader(..)
  , CallLimits(..)
  , defaultLimits
  , initialMemoryBytes
  , Failure(..)
  , DecodeOptions(..)
  , Metadata(..)
  , bmpFileHeader
  , InputReader(..)
  , Source(..)
  , handleInput
  , readImageHeader
  , readImageHeaderFrom
  , decodeImage
  , decodeImageFrom
  , Playback(..)
  , PixelFormat(..)
  , ColourProfile(..)
  , Frames
  , framesHeader
  , framesAlpha
  , framesProfile
  , framesPlayback
  , framesSize
  , openFrames
  , openFramesFrom
  , openFramesSource
  , nextFrame
  , rewindFrames
  , closeFrames
  , PrepareFormat(..)
  , PrepareOutput(..)
  , PrepareBox(..)
  , PrepareOptions(..)
  , PreparedFormat(..)
  , Prepared(..)
  , prepareImage
  , prepareImageFrom
  , prepareSource
  , loadSandboxByte
  , loadSandboxReplaced
  , spinSandbox
  , treeSandbox
  , growSandbox
  , trapAfterFailures
  , readSandboxHeader
  , readSandboxOutput
  , readSandboxStart
  , readSandboxFrame
  ) where

import Codec.Picture (DynamicImage(..), Image(..))
import Control.Concurrent (rtsSupportsBoundThreads)
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, withMVar)
import Control.Exception (SomeException, bracket, bracketOnError, try)
import Control.Monad (forM, forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import qualified Data.Vector.Storable as V
import qualified Data.Vector.Storable.Mutable as MV
import Data.Word (Word32, Word64, Word8)
import Foreign (FinalizerPtr, ForeignPtr, FunPtr, Ptr, allocaBytes, castPtr, castPtrToStablePtr, castStablePtrToPtr, copyBytes, deRefStablePtr, finalizeForeignPtr, freeStablePtr, newForeignPtr, newStablePtr, nullPtr, peek, peekByteOff, plusPtr, pokeByteOff, with, withForeignPtr)
import Foreign.C.String (CString, peekCAString)
import Foreign.C.Types (CInt(..), CSize(..))
import System.IO (Handle, SeekMode(..), hFileSize, hGetBuf, hSeek)

#include "sandbox.h"

data ImageFormat = JPEG | PNG | WebP | GIF | BMP | TIFF
  deriving (Eq, Show)

data ImageHeader = ImageHeader
  { format :: ImageFormat
  , width :: Int
  , height :: Int
  , frameCount :: Int
  , loopCount :: Int
  , orientation :: Int
  }
  deriving (Eq, Show)

data CallLimits = CallLimits
  { memoryLimitMB :: Int
  , timeoutMs :: Int
  , nsPerPixel :: Int
  }
  deriving (Eq, Show)

defaultLimits :: CallLimits
defaultLimits = CallLimits {memoryLimitMB = 256, timeoutMs = 10000, nsPerPixel = 0}

data Failure = FUnsupported | FTooLarge | FRefused String | FTransient String
  deriving (Eq, Show)

data DecodeOptions = DecodeOptions
  { limits :: CallLimits
  , maxPixels :: Int
  , box :: (Int, Int)
  }

data Metadata = Metadata
  { iccProfile :: Maybe ByteString
  , exif :: Maybe ByteString
  }
  deriving (Eq, Show)

data InputReader = InputReader
  { inputSize :: Word64
  , inputRead :: Word64 -> Ptr Word8 -> Int -> IO Bool
  }

data Source = Bytes ByteString | Reader InputReader

handleInput :: Handle -> IO InputReader
handleInput h = do
  size <- hFileSize h
  pure InputReader {inputSize = fromInteger size, inputRead = \offset destination n -> hSeek h AbsoluteSeek (toInteger offset) >> (== n) <$> hGetBuf h destination n}

withSource :: Source -> ((Ptr () -> Ptr (Ptr Sandbox) -> Ptr () -> IO CInt) -> IO a) -> IO a
withSource source action = case source of
  Bytes bytes -> BU.unsafeUseAsCStringLen bytes \(buf, len) -> action $ sandboxOpen (castPtr buf) (fromIntegral len)
  Reader _ | not rtsSupportsBoundThreads -> action \_ _ _ -> pure (#{const SANDBOX_INVALID_ARGUMENT})
  Reader input@InputReader {inputSize} -> bracket (newStablePtr input) freeStablePtr \context -> action $ sandboxOpenReader sandboxReadInput (castStablePtrToPtr context) inputSize

readInput :: ReadInput
readInput context offset destination size = do
  InputReader {inputRead} <- deRefStablePtr $ castPtrToStablePtr context
  either (const 1) (\ok -> if ok then 0 else 1) <$> try @SomeException (inputRead offset destination $ fromIntegral size)


data Playback = Still | Animation
  deriving (Eq, Show)

data PixelFormat = PremultipliedRGBA | PremultipliedBGRA
  deriving (Eq, Show)

data ColourProfile = CPNone | CPDisplayP3
  deriving (Eq, Show)

data Frames = Frames
  { framesHeader :: ImageHeader
  , framesAlpha :: Bool
  , framesProfile :: ColourProfile
  , framesPlayback :: Playback
  , framesSize :: (Int, Int)
  , framesSession :: MVar (Maybe (ForeignPtr Sandbox))
  , framesTimeoutMs :: Int
  }

readImageHeader :: CallLimits -> ByteString -> IO (Either Failure ImageHeader)
readImageHeader limits = headerSource limits . Bytes

readImageHeaderFrom :: CallLimits -> InputReader -> IO (Either Failure ImageHeader)
readImageHeaderFrom limits = headerSource limits . Reader

headerSource :: CallLimits -> Source -> IO (Either Failure ImageHeader)
headerSource limits source =
  withSource source \open -> withLimits #{const CALL_DISPLAY} limits \l ->
    with nullPtr \sessionPtr -> allocaBytes #{size sandbox_header} \header ->
      bracket (open l sessionPtr header) (const $ peek sessionPtr >>= sandboxClose) \status -> do
        session <- peek sessionPtr
        runExceptT $ checkStatus session status >> ExceptT (readHeader header)

decodeImage :: DecodeOptions -> ByteString -> IO (Either Failure (ImageHeader, DynamicImage, Metadata))
decodeImage options = decodeSource options . Bytes

decodeImageFrom :: DecodeOptions -> InputReader -> IO (Either Failure (ImageHeader, DynamicImage, Metadata))
decodeImageFrom options = decodeSource options . Reader

decodeSource :: DecodeOptions -> Source -> IO (Either Failure (ImageHeader, DynamicImage, Metadata))
decodeSource DecodeOptions {limits, maxPixels, box} source =
  withSource source \open -> withLimits #{const CALL_DISPLAY} limits \l ->
    with nullPtr \sessionPtr -> allocaBytes #{size sandbox_header} \header ->
      bracket (open l sessionPtr header) (const $ peek sessionPtr >>= sandboxClose) \status -> do
        session <- peek sessionPtr
        runExceptT do
          (imageHeader, stepMs) <- checkedHeader limits maxPixels session status header
          (boxWidth, boxHeight) <- boxSides box
          ExceptT $ allocaBytes #{size sandbox_image} \image -> runExceptT do
            deadline <- liftIO $ deadlineAfter stepMs
            decodeStatus <- liftIO $ sandboxDecode session boxWidth boxHeight deadline image
            checkStatus session decodeStatus
            ExceptT $ readImage imageHeader image

checkedHeader :: CallLimits -> Int -> Ptr Sandbox -> CInt -> Ptr () -> ExceptT Failure IO (ImageHeader, Int)
checkedHeader CallLimits {timeoutMs, nsPerPixel} maxPixels session status header = do
  checkStatus session status
  imageHeader@ImageHeader {width, height} <- ExceptT $ readHeader header
  let pixels = toInteger width * toInteger height
  when (pixels > toInteger maxPixels) $ throwError FTooLarge
  pure (imageHeader, timeoutMs + fromInteger (toInteger nsPerPixel * pixels `div` 1000000))

boxSides :: (Int, Int) -> ExceptT Failure IO (Word32, Word32)
boxSides (boxWidth, boxHeight)
  | any (\side -> side < 1 || toInteger side > toInteger (maxBound :: Word32)) [boxWidth, boxHeight] = throwError $ FRefused "invalid decode options"
  | otherwise = pure (fromIntegral boxWidth, fromIntegral boxHeight)

openFrames :: DecodeOptions -> (ImageHeader -> Playback) -> ByteString -> IO (Either Failure Frames)
openFrames options playback = openFramesSource options playback . Bytes

openFramesFrom :: DecodeOptions -> (ImageHeader -> Playback) -> InputReader -> IO (Either Failure Frames)
openFramesFrom options playback = openFramesSource options playback . Reader

openFramesSource :: DecodeOptions -> (ImageHeader -> Playback) -> Source -> IO (Either Failure Frames)
openFramesSource DecodeOptions {limits, maxPixels, box} playback source =
  withSource source \openSession -> withLimits #{const CALL_DISPLAY} limits \l ->
    with nullPtr \sessionPtr -> allocaBytes #{size sandbox_header} \header ->
      bracketOnError (open sessionPtr =<< openSession l sessionPtr header) (finalizeForeignPtr . snd) \(status, session) ->
        withForeignPtr session (runExceptT . start session status header) >>= either (\e -> Left e <$ finalizeForeignPtr session) (pure . Right)
  where
    open sessionPtr status = (status,) <$> (peek sessionPtr >>= newForeignPtr sandboxCloseFinalizer)
    start session status header s = do
      (imageHeader, stepMs) <- checkedHeader limits maxPixels s status header
      (boxWidth, boxHeight) <- boxSides box
      let framesPlayback = playback imageHeader
      ExceptT $ allocaBytes #{size sandbox_frames} \frames -> runExceptT do
        deadline <- liftIO $ deadlineAfter stepMs
        startStatus <- liftIO $ sandboxStart s boxWidth boxHeight (playbackCode framesPlayback) deadline frames
        checkStatus s startStatus
        alpha <- liftIO (#{peek sandbox_frames, alpha} frames :: IO Word32)
        profile <- liftIO (#{peek sandbox_frames, profile} frames :: IO Word32)
        width <- liftIO (#{peek sandbox_frames, width} frames :: IO Word32)
        height <- liftIO (#{peek sandbox_frames, height} frames :: IO Word32)
        framesSession <- liftIO $ newMVar (Just session)
        pure
          Frames
            { framesHeader = imageHeader
            , framesAlpha = alpha /= 0
            , framesProfile = if profile == 1 then CPDisplayP3 else CPNone
            , framesPlayback
            , framesSize = (fromIntegral width, fromIntegral height)
            , framesSession
            , framesTimeoutMs = stepMs
            }
    playbackCode = \case
      Still -> #{const PLAYBACK_STILL}
      Animation -> #{const PLAYBACK_ANIMATION}

nextFrame :: Frames -> PixelFormat -> Ptr Word8 -> Int -> IO (Either String Int)
nextFrame Frames {framesSession, framesTimeoutMs} pixelFormat pixels rowBytes = withMVar framesSession \case
  Nothing -> pure $ Left "image is closed"
  Just session -> withForeignPtr session \s -> with 0 \duration -> do
    deadline <- deadlineAfter framesTimeoutMs
    status <- sandboxNext s deadline (pixelCode pixelFormat) pixels (fromIntegral rowBytes) duration
    if status == 0 then Right . fromIntegral @Word32 <$> peek duration else Left <$> statusMessage s status
  where
    pixelCode = \case
      PremultipliedRGBA -> #{const PIXELS_RGBA}
      PremultipliedBGRA -> #{const PIXELS_BGRA}

rewindFrames :: Frames -> IO ()
rewindFrames Frames {framesSession} = withMVar framesSession $ mapM_ (`withForeignPtr` sandboxRewind)

closeFrames :: Frames -> IO ()
closeFrames Frames {framesSession} = modifyMVar_ framesSession \session -> Nothing <$ mapM_ finalizeForeignPtr session

data PrepareFormat = PrepareAuto | PrepareJPEG | PreparePNG
  deriving (Eq, Show)

data PrepareOutput = PrepareFile PrepareFormat Int | PrepareDataUri Int
  deriving (Eq, Show)

data PreparedFormat = PreparedJPEG | PreparedPNG
  deriving (Eq, Show)

data PrepareBox = HalvedWithin Int | FittedWithin Int
  deriving (Eq, Show)

data PrepareOptions = PrepareOptions
  { prepareLimits :: CallLimits
  , prepareMaxPixels :: Int
  , prepareBox :: PrepareBox
  , prepareSquare :: Bool
  , prepareOutputs :: ImageHeader -> [PrepareOutput]
  }

data Prepared = Prepared
  { preparedFormat :: PreparedFormat
  , preparedBytes :: ByteString
  }
  deriving (Eq, Show)

prepareImage :: PrepareOptions -> ByteString -> IO (Either Failure (ImageHeader, [Either String Prepared]))
prepareImage options = prepareSource options . Bytes

prepareImageFrom :: PrepareOptions -> InputReader -> IO (Either Failure (ImageHeader, [Either String Prepared]))
prepareImageFrom options = prepareSource options . Reader

prepareSource :: PrepareOptions -> Source -> IO (Either Failure (ImageHeader, [Either String Prepared]))
prepareSource PrepareOptions {prepareLimits, prepareMaxPixels, prepareBox, prepareSquare, prepareOutputs} source =
  withSource source \open -> withLimits #{const CALL_PREPARE} prepareLimits \l ->
    with nullPtr \sessionPtr -> allocaBytes #{size sandbox_header} \header ->
      allocaBytes (#{size sandbox_prepare_request} * #{const SANDBOX_MAX_PREPARED}) \requests ->
        allocaBytes (#{size sandbox_prepared} * #{const SANDBOX_MAX_PREPARED}) \prepared ->
          bracket (open l sessionPtr header) (const $ peek sessionPtr >>= sandboxClose) \status -> do
            session <- peek sessionPtr
            runExceptT do
              when (maxSide < 1 || toInteger maxSide > toInteger (maxBound :: Word32)) $ throwError $ FRefused "invalid prepare options"
              (imageHeader, stepMs) <- checkedHeader prepareLimits prepareMaxPixels session status header
              let outputs = prepareOutputs imageHeader
                  count = length outputs
              when (count < 1 || count > #{const SANDBOX_MAX_PREPARED} || any invalidOutput outputs) $ throwError $ FRefused "invalid prepare options"
              liftIO $ forM_ (zip [0 ..] outputs) \(i, output) -> pokeRequest (requests `plusPtr` (i * #{size sandbox_prepare_request})) output
              deadline <- liftIO $ deadlineAfter stepMs
              prepareStatus <- liftIO $ sandboxPrepare session (fromIntegral maxSide) boxOptions (fromIntegral count) requests deadline prepared
              checkStatus session prepareStatus
              liftIO $ (imageHeader,) <$> forM [0 .. count - 1] \i -> readPrepared (prepared `plusPtr` (i * #{size sandbox_prepared}))
  where
    (maxSide, fitted) = case prepareBox of
      HalvedWithin side -> (side, 0)
      FittedWithin side -> (side, #{const PREPARE_FITTED})
    boxOptions = fitted .|. if prepareSquare then #{const PREPARE_SQUARE} else 0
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
    readPrepared :: Ptr () -> IO (Either String Prepared)
    readPrepared p = do
      bytes <- #{peek sandbox_prepared, bytes} p :: IO (Ptr Word8)
      if bytes == nullPtr
        then Left <$> peekCAString (p `plusPtr` #{offset sandbox_prepared, message})
        else do
          size <- #{peek sandbox_prepared, size} p :: IO Word32
          code <- #{peek sandbox_prepared, format} p :: IO Word32
          Right . Prepared (if code == #{const FORMAT_PNG} then PreparedPNG else PreparedJPEG) <$> B.packCStringLen (castPtr bytes, fromIntegral size)

readHeader :: Ptr () -> IO (Either Failure ImageHeader)
readHeader header = do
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

readImage :: ImageHeader -> Ptr () -> IO (Either Failure (ImageHeader, DynamicImage, Metadata))
readImage header image = do
  width <- fromIntegral @Word32 <$> #{peek sandbox_image, width} image
  height <- fromIntegral @Word32 <$> #{peek sandbox_image, height} image
  pixels <- #{peek sandbox_image, pixels} image
  layout <- #{peek sandbox_image, layout} image :: IO Word32
  icc <- peekBytes image #{peek sandbox_image, icc} #{peek sandbox_image, icc_size}
  tiff <- peekBytes image #{peek sandbox_image, exif} #{peek sandbox_image, exif_size}
  let pixelLayout = case layout of
        #{const LAYOUT_Y8} -> Right (1, ImageY8 . Image width height)
        #{const LAYOUT_RGB8} -> Right (3, ImageRGB8 . Image width height)
        #{const LAYOUT_RGBA8} -> Right (4, ImageRGBA8 . Image width height)
        #{const LAYOUT_CMYK8} -> Right (4, ImageCMYK8 . Image width height)
        _ -> Left $ FRefused "invalid sandbox output"
      metadata = imageMetadata icc tiff
  forM pixelLayout \(channels, dynamic) -> do
    let pixelBytes = width * height * channels
    samples <- MV.unsafeNew pixelBytes
    MV.unsafeWith samples \destination -> copyBytes destination pixels pixelBytes
    (header,,metadata) . dynamic <$> V.unsafeFreeze samples

peekBytes :: Ptr () -> (Ptr () -> IO (Ptr Word8)) -> (Ptr () -> IO Word32) -> IO (Maybe ByteString)
peekBytes record peekAddress peekSize = do
  address <- peekAddress record
  size <- peekSize record
  if address == nullPtr
    then pure Nothing
    else Just <$> B.packCStringLen (castPtr address, fromIntegral size)

imageMetadata :: Maybe ByteString -> Maybe ByteString -> Metadata
imageMetadata icc tiff = Metadata {iccProfile = icc, exif = tiff}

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
statusMessage session status
  | session /= nullPtr = sandboxMessage session >>= peekCAString
  | otherwise = pure $ case status of
      #{const SANDBOX_INVALID_ARGUMENT} -> "invalid argument"
      #{const SANDBOX_INPUT} -> "input read error"
      _ -> "out of memory"

withLimits :: Word32 -> CallLimits -> (Ptr () -> IO a) -> IO a
withLimits call CallLimits {memoryLimitMB, timeoutMs} action =
  allocaBytes #{size sandbox_limits} \limits -> do
    #{poke sandbox_limits, memory_limit} limits (fromIntegral memoryLimitMB * 1048576 :: Word64)
    deadlineAfter timeoutMs >>= #{poke sandbox_limits, deadline_ns} limits
    #{poke sandbox_limits, call} limits call
    action limits

deadlineAfter :: Int -> IO Word64
deadlineAfter timeoutMs
  | timeoutMs > 0 = (+ fromIntegral timeoutMs * 1000000) <$> sandboxNowNs
  | otherwise = pure 0

testCall :: CallLimits -> (Ptr () -> CString -> IO CInt) -> IO (Either Failure ())
testCall limits call = withLimits #{const CALL_DISPLAY} limits \l -> allocaBytes #{const SANDBOX_MESSAGE_SIZE} \message -> do
  status <- call l message
  if status == 0 then pure (Right ()) else Left . statusFailure status <$> peekCAString message

loadSandboxByte :: CallLimits -> Word32 -> IO (Either Failure Word32)
loadSandboxByte limits address = with 0 \value -> do
  r <- testCall limits \l message -> sandboxLoad l address value message
  traverse (const $ peek value) r

loadSandboxReplaced :: CallLimits -> Word32 -> IO (Either Failure ())
loadSandboxReplaced limits replaced = testCall limits \l message -> sandboxLoadReplaced l replaced message

spinSandbox :: CallLimits -> IO (Either Failure ())
spinSandbox limits = testCall limits sandboxSpin

treeSandbox :: CallLimits -> Word32 -> IO (Either Failure Word32)
treeSandbox limits depth = with 0 \value -> do
  r <- testCall limits \l message -> sandboxTree l depth value message
  traverse (const $ peek value) r

growSandbox :: CallLimits -> Word32 -> IO (Either Failure Word32)
growSandbox limits iterations = with 0 \pages -> do
  r <- testCall limits \l message -> sandboxGrow l iterations pages message
  traverse (const $ peek pages) r

trapAfterFailures :: CallLimits -> ByteString -> IO (Either Failure ())
trapAfterFailures limits bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxTrapAfterFailures l (castPtr buf) (fromIntegral len) message

readSandboxHeader :: CallLimits -> Word32 -> ByteString -> IO (Either Failure ImageHeader)
readSandboxHeader limits address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) -> allocaBytes #{size sandbox_header} \header -> do
  r <- testCall limits \l message -> sandboxReadHeader l address (castPtr buf) (fromIntegral len) header message
  either (pure . Left) (const $ readHeader header) r

readSandboxOutput :: CallLimits -> Word32 -> Word32 -> (Word32, Word32) -> Word32 -> ByteString -> IO (Either Failure ())
readSandboxOutput limits size format (width, height) address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxReadOutput l size format width height address (castPtr buf) (fromIntegral len) message

readSandboxStart :: CallLimits -> (Word32, Word32) -> Word32 -> ByteString -> IO (Either Failure ())
readSandboxStart limits (width, height) address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxReadStart l width height address (castPtr buf) (fromIntegral len) message

readSandboxFrame :: CallLimits -> (Word32, Word32) -> Word32 -> ByteString -> IO (Either Failure ())
readSandboxFrame limits (width, height) address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxReadFrame l width height address (castPtr buf) (fromIntegral len) message

data Sandbox

foreign import ccall unsafe "sandbox_now_ns" sandboxNowNs :: IO Word64

foreign import ccall unsafe "sandbox_initial_memory" initialMemoryBytes :: Word64

foreign import ccall safe "sandbox_open" sandboxOpen :: Ptr Word8 -> CSize -> Ptr () -> Ptr (Ptr Sandbox) -> Ptr () -> IO CInt

type ReadInput = Ptr () -> Word64 -> Ptr Word8 -> Word32 -> IO CInt

foreign export ccall "media_sandbox_read_input" readInput :: ReadInput

foreign import ccall "&media_sandbox_read_input" sandboxReadInput :: FunPtr ReadInput

foreign import ccall safe "sandbox_open_reader" sandboxOpenReader :: FunPtr ReadInput -> Ptr () -> Word64 -> Ptr () -> Ptr (Ptr Sandbox) -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_decode" sandboxDecode :: Ptr Sandbox -> Word32 -> Word32 -> Word64 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_prepare" sandboxPrepare :: Ptr Sandbox -> Word32 -> Word32 -> Word32 -> Ptr () -> Word64 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_start" sandboxStart :: Ptr Sandbox -> Word32 -> Word32 -> Word32 -> Word64 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_next" sandboxNext :: Ptr Sandbox -> Word64 -> Word32 -> Ptr Word8 -> CSize -> Ptr Word32 -> IO CInt

foreign import ccall unsafe "sandbox_rewind" sandboxRewind :: Ptr Sandbox -> IO ()

foreign import ccall safe "sandbox_close" sandboxClose :: Ptr Sandbox -> IO ()

foreign import ccall "&sandbox_close" sandboxCloseFinalizer :: FinalizerPtr Sandbox

foreign import ccall unsafe "sandbox_message" sandboxMessage :: Ptr Sandbox -> IO CString

foreign import ccall safe "sandbox_load" sandboxLoad :: Ptr () -> Word32 -> Ptr Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_load_replaced" sandboxLoadReplaced :: Ptr () -> Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_spin" sandboxSpin :: Ptr () -> CString -> IO CInt

foreign import ccall safe "sandbox_tree" sandboxTree :: Ptr () -> Word32 -> Ptr Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_grow" sandboxGrow :: Ptr () -> Word32 -> Ptr Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_trap_after_failures" sandboxTrapAfterFailures :: Ptr () -> Ptr Word8 -> CSize -> CString -> IO CInt

foreign import ccall safe "sandbox_read_header" sandboxReadHeader :: Ptr () -> Word32 -> Ptr Word8 -> Word32 -> Ptr () -> CString -> IO CInt

foreign import ccall safe "sandbox_read_output" sandboxReadOutput :: Ptr () -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Ptr Word8 -> Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_read_start" sandboxReadStart :: Ptr () -> Word32 -> Word32 -> Word32 -> Ptr Word8 -> Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_read_frame" sandboxReadFrame :: Ptr () -> Word32 -> Word32 -> Word32 -> Ptr Word8 -> Word32 -> CString -> IO CInt
