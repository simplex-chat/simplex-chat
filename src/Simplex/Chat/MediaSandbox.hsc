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
  , Limits(..)
  , defaultLimits
  , DecodeOptions(..)
  , Metadata(..)
  , jpegExif
  , bmpFromDib
  , Input(..)
  , handleInput
  , readImageHeader
  , readImageHeaderFrom
  , decodeImage
  , decodeImageFrom
  , Playback(..)
  , PixelFormat(..)
  , Frames
  , framesHeader
  , framesAlpha
  , framesMetadata
  , framesPlayback
  , framesSize
  , openFrames
  , openFramesFrom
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
  , loadSandboxByte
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
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import Data.Maybe (listToMaybe)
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
  }
  deriving (Eq, Show)

data Limits = Limits
  { memoryLimitMB :: Int
  , timeoutMs :: Int
  }
  deriving (Eq, Show)

defaultLimits :: Limits
defaultLimits = Limits {memoryLimitMB = 256, timeoutMs = 10000}

data DecodeOptions = DecodeOptions
  { limits :: Limits
  , maxPixels :: Int
  , outputSize :: ImageHeader -> Either String (Int, Int)
  }

data Metadata = Metadata
  { iccProfile :: Maybe ByteString
  , exif :: Maybe ByteString
  }
  deriving (Eq, Show)

data Input = Input
  { inputSize :: Word64
  , inputRead :: Word64 -> Ptr Word8 -> Int -> IO Bool
  }

data Source = Bytes ByteString | Reader Input

handleInput :: Handle -> IO Input
handleInput h = do
  size <- hFileSize h
  pure Input {inputSize = fromInteger size, inputRead = \offset destination n -> hSeek h AbsoluteSeek (toInteger offset) >> (== n) <$> hGetBuf h destination n}

withSource :: Source -> ((Ptr () -> Ptr (Ptr Sandbox) -> Ptr () -> IO CInt) -> IO a) -> IO a
withSource source action = case source of
  Bytes bytes -> BU.unsafeUseAsCStringLen bytes \(buf, len) -> action $ sandboxOpen (castPtr buf) (fromIntegral len)
  Reader _ | not rtsSupportsBoundThreads -> action \_ _ _ -> pure (#{const SANDBOX_INVALID_ARGUMENT})
  Reader input@Input {inputSize} -> bracket (newStablePtr input) freeStablePtr \context -> action $ sandboxOpenReader sandboxReadInput (castStablePtrToPtr context) inputSize

readInput :: ReadInput
readInput context offset destination size = do
  Input {inputRead} <- deRefStablePtr $ castPtrToStablePtr context
  either (const 1) (\ok -> if ok then 0 else 1) <$> try @SomeException (inputRead offset destination $ fromIntegral size)


data Playback = Still | Animation
  deriving (Eq, Show)

data PixelFormat = PremultipliedRGBA | PremultipliedBGRA
  deriving (Eq, Show)

data Frames = Frames
  { framesHeader :: ImageHeader
  , framesAlpha :: Bool
  , framesMetadata :: Metadata
  , framesPlayback :: Playback
  , framesSize :: (Int, Int)
  , framesSession :: MVar (Maybe (ForeignPtr Sandbox))
  , framesTimeoutMs :: Int
  }

readImageHeader :: Limits -> ByteString -> IO (Either String ImageHeader)
readImageHeader limits = headerSource limits . Bytes

readImageHeaderFrom :: Limits -> Input -> IO (Either String ImageHeader)
readImageHeaderFrom limits = headerSource limits . Reader

headerSource :: Limits -> Source -> IO (Either String ImageHeader)
headerSource limits source =
  withSource source \open -> withLimits limits \l ->
    with nullPtr \sessionPtr -> allocaBytes #{size sandbox_header} \header ->
      bracket (open l sessionPtr header) (const $ peek sessionPtr >>= sandboxClose) \status -> do
        session <- peek sessionPtr
        runExceptT $ checkStatus session status >> ExceptT (readHeader header)

decodeImage :: DecodeOptions -> ByteString -> IO (Either String (ImageHeader, DynamicImage, Metadata))
decodeImage options = decodeSource options . Bytes

decodeImageFrom :: DecodeOptions -> Input -> IO (Either String (ImageHeader, DynamicImage, Metadata))
decodeImageFrom options = decodeSource options . Reader

decodeSource :: DecodeOptions -> Source -> IO (Either String (ImageHeader, DynamicImage, Metadata))
decodeSource DecodeOptions {limits, maxPixels, outputSize} source =
  withSource source \open -> withLimits limits \l ->
    with nullPtr \sessionPtr -> allocaBytes #{size sandbox_header} \header ->
      bracket (open l sessionPtr header) (const $ peek sessionPtr >>= sandboxClose) \status -> do
        session <- peek sessionPtr
        runExceptT do
          (imageHeader, (width', height')) <- checkedHeader maxPixels outputSize session status header
          ExceptT $ allocaBytes #{size sandbox_image} \image -> runExceptT do
            decodeStatus <- liftIO $ sandboxDecode session (fromIntegral width') (fromIntegral height') image
            checkStatus session decodeStatus
            ExceptT $ readImage imageHeader (width', height') image

checkedHeader :: Int -> (ImageHeader -> Either String (Int, Int)) -> Ptr Sandbox -> CInt -> Ptr () -> ExceptT String IO (ImageHeader, (Int, Int))
checkedHeader maxPixels outputSize session status header = do
  checkStatus session status
  imageHeader@ImageHeader {width, height} <- liftIO (readHeader header) >>= liftEither
  when (toInteger width * toInteger height > toInteger maxPixels) $ throwError "image is too large"
  size@(width', height') <- liftEither $ outputSize imageHeader
  when (width' < 1 || width' > width || height' < 1 || height' > height) $ throwError "invalid decode options"
  pure (imageHeader, size)

openFrames :: DecodeOptions -> (ImageHeader -> Playback) -> ByteString -> IO (Either String Frames)
openFrames options playback = openFramesSource options playback . Bytes

openFramesFrom :: DecodeOptions -> (ImageHeader -> Playback) -> Input -> IO (Either String Frames)
openFramesFrom options playback = openFramesSource options playback . Reader

openFramesSource :: DecodeOptions -> (ImageHeader -> Playback) -> Source -> IO (Either String Frames)
openFramesSource DecodeOptions {limits, maxPixels, outputSize} playback source =
  withSource source \openSession -> withLimits limits \l ->
    with nullPtr \sessionPtr -> allocaBytes #{size sandbox_header} \header ->
      bracketOnError (open sessionPtr =<< openSession l sessionPtr header) (finalizeForeignPtr . snd) \(status, session) ->
        withForeignPtr session (runExceptT . start session status header) >>= either (\e -> Left e <$ finalizeForeignPtr session) (pure . Right)
  where
    open sessionPtr status = (status,) <$> (peek sessionPtr >>= newForeignPtr sandboxCloseFinalizer)
    start session status header s = do
      (imageHeader, framesSize@(width', height')) <- checkedHeader maxPixels outputSize s status header
      let framesPlayback = playback imageHeader
      ExceptT $ allocaBytes #{size sandbox_frames} \frames -> runExceptT do
        deadline <- liftIO $ deadlineAfter (timeoutMs limits)
        startStatus <- liftIO $ sandboxStart s (fromIntegral width') (fromIntegral height') (playbackCode framesPlayback) deadline frames
        checkStatus s startStatus
        alpha <- liftIO (#{peek sandbox_frames, alpha} frames :: IO Word32)
        icc <- liftIO $ peekBytes frames #{peek sandbox_frames, icc} #{peek sandbox_frames, icc_size}
        tiff <- liftIO $ peekBytes frames #{peek sandbox_frames, exif} #{peek sandbox_frames, exif_size}
        framesSession <- liftIO $ newMVar (Just session)
        pure
          Frames
            { framesHeader = imageHeader
            , framesAlpha = alpha /= 0
            , framesMetadata = imageMetadata icc tiff
            , framesPlayback
            , framesSize
            , framesSession
            , framesTimeoutMs = timeoutMs limits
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
  { prepareLimits :: Limits
  , prepareMaxPixels :: Int
  , prepareBox :: PrepareBox
  , prepareSquare :: Bool
  , prepareOutputs :: [PrepareOutput]
  }

data Prepared = Prepared
  { preparedFormat :: PreparedFormat
  , preparedBytes :: ByteString
  }
  deriving (Eq, Show)

prepareImage :: PrepareOptions -> ByteString -> IO (Either String [Either String Prepared])
prepareImage options = prepareSource options . Bytes

prepareImageFrom :: PrepareOptions -> Input -> IO (Either String [Either String Prepared])
prepareImageFrom options = prepareSource options . Reader

prepareSource :: PrepareOptions -> Source -> IO (Either String [Either String Prepared])
prepareSource PrepareOptions {prepareLimits, prepareMaxPixels, prepareBox, prepareSquare, prepareOutputs} source =
  withSource source \open -> withLimits prepareLimits \l ->
    with nullPtr \sessionPtr -> allocaBytes #{size sandbox_header} \header ->
      allocaBytes (#{size sandbox_prepare_request} * #{const SANDBOX_MAX_PREPARED}) \requests ->
        allocaBytes (#{size sandbox_prepared} * #{const SANDBOX_MAX_PREPARED}) \prepared ->
          bracket (open l sessionPtr header) (const $ peek sessionPtr >>= sandboxClose) \status -> do
            session <- peek sessionPtr
            runExceptT do
              when (count < 1 || count > #{const SANDBOX_MAX_PREPARED} || maxSide < 1 || toInteger maxSide > toInteger (maxBound :: Word32) || any invalidOutput prepareOutputs) $ throwError "invalid prepare options"
              _ <- checkedHeader prepareMaxPixels (\ImageHeader {width, height} -> Right (width, height)) session status header
              liftIO $ forM_ (zip [0 ..] prepareOutputs) \(i, output) -> pokeRequest (requests `plusPtr` (i * #{size sandbox_prepare_request})) output
              deadline <- liftIO $ deadlineAfter (timeoutMs prepareLimits)
              prepareStatus <- liftIO $ sandboxPrepare session (fromIntegral maxSide) boxOptions (fromIntegral count) requests deadline prepared
              checkStatus session prepareStatus
              liftIO $ forM [0 .. count - 1] \i -> readPrepared (prepared `plusPtr` (i * #{size sandbox_prepared}))
  where
    count = length prepareOutputs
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

readHeader :: Ptr () -> IO (Either String ImageHeader)
readHeader header = do
  formatCode <- #{peek sandbox_header, format} header :: IO Word32
  width <- fromIntegral @Word32 <$> #{peek sandbox_header, width} header
  height <- fromIntegral @Word32 <$> #{peek sandbox_header, height} header
  frameCount <- fromIntegral @Word32 <$> #{peek sandbox_header, frames} header
  loopCount <- fromIntegral @Word32 <$> #{peek sandbox_header, loops} header
  let imageHeader format = ImageHeader {format, width, height, frameCount, loopCount}
  pure $ case formatCode of
    #{const FORMAT_JPEG} -> Right $ imageHeader JPEG
    #{const FORMAT_PNG} -> Right $ imageHeader PNG
    #{const FORMAT_WEBP} -> Right $ imageHeader WebP
    #{const FORMAT_GIF} -> Right $ imageHeader GIF
    #{const FORMAT_BMP} -> Right $ imageHeader BMP
    #{const FORMAT_TIFF} -> Right $ imageHeader TIFF
    _ -> Left "invalid sandbox output"

readImage :: ImageHeader -> (Int, Int) -> Ptr () -> IO (Either String (ImageHeader, DynamicImage, Metadata))
readImage header (width, height) image = do
  pixels <- #{peek sandbox_image, pixels} image
  layout <- #{peek sandbox_image, layout} image :: IO Word32
  icc <- peekBytes image #{peek sandbox_image, icc} #{peek sandbox_image, icc_size}
  tiff <- peekBytes image #{peek sandbox_image, exif} #{peek sandbox_image, exif_size}
  let pixelLayout = case layout of
        #{const LAYOUT_Y8} -> Right (1, ImageY8 . Image width height)
        #{const LAYOUT_RGB8} -> Right (3, ImageRGB8 . Image width height)
        #{const LAYOUT_RGBA8} -> Right (4, ImageRGBA8 . Image width height)
        #{const LAYOUT_CMYK8} -> Right (4, ImageCMYK8 . Image width height)
        _ -> Left "invalid sandbox output"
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

jpegExif :: ByteString -> Maybe ByteString
jpegExif input = listToMaybe [B.drop 6 segment | (0xE1, segment) <- jpegSegments $ B.drop 2 input, "Exif\0\0" `B.isPrefixOf` segment]

jpegSegments :: ByteString -> [(Word8, ByteString)]
jpegSegments s
  | B.length s < 4 || B.index s 0 /= 0xFF || marker == 0xDA = []
  | otherwise = (marker, B.take (len - 2) $ B.drop 4 s) : jpegSegments (B.drop (2 + len) s)
  where
    marker = B.index s 1
    len = fromIntegral (B.index s 2) * 256 + fromIntegral (B.index s 3)

bmpFromDib :: ByteString -> ByteString
bmpFromDib dib = "BM" <> le32 (14 + toInteger (B.length dib)) <> le32 0 <> le32 (14 + infoSize + masks + entries * entrySize) <> dib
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

checkStatus :: Ptr Sandbox -> CInt -> ExceptT String IO ()
checkStatus session status = when (status /= 0) $ liftIO (statusMessage session status) >>= throwError

statusMessage :: Ptr Sandbox -> CInt -> IO String
statusMessage session status
  | session /= nullPtr = sandboxMessage session >>= peekCAString
  | otherwise = pure $ case status of
      #{const SANDBOX_INVALID_ARGUMENT} -> "invalid argument"
      #{const SANDBOX_INPUT} -> "input read error"
      _ -> "out of memory"

withLimits :: Limits -> (Ptr () -> IO a) -> IO a
withLimits Limits {memoryLimitMB, timeoutMs} action =
  allocaBytes #{size sandbox_limits} \limits -> do
    #{poke sandbox_limits, memory_limit} limits (fromIntegral memoryLimitMB * 1048576 :: Word64)
    deadlineAfter timeoutMs >>= #{poke sandbox_limits, deadline_ns} limits
    action limits

deadlineAfter :: Int -> IO Word64
deadlineAfter timeoutMs
  | timeoutMs > 0 = (+ fromIntegral timeoutMs * 1000000) <$> sandboxNowNs
  | otherwise = pure 0

testCall :: Limits -> (Ptr () -> CString -> IO CInt) -> IO (Either String ())
testCall limits call = withLimits limits \l -> allocaBytes #{const SANDBOX_MESSAGE_SIZE} \message -> do
  status <- call l message
  if status == 0 then pure (Right ()) else Left <$> peekCAString message

loadSandboxByte :: Limits -> Word32 -> IO (Either String Word32)
loadSandboxByte limits address = with 0 \value -> do
  r <- testCall limits \l message -> sandboxLoad l address value message
  traverse (const $ peek value) r

spinSandbox :: Limits -> IO (Either String ())
spinSandbox limits = testCall limits sandboxSpin

treeSandbox :: Limits -> Word32 -> IO (Either String Word32)
treeSandbox limits depth = with 0 \value -> do
  r <- testCall limits \l message -> sandboxTree l depth value message
  traverse (const $ peek value) r

growSandbox :: Limits -> Word32 -> IO (Either String Word32)
growSandbox limits iterations = with 0 \pages -> do
  r <- testCall limits \l message -> sandboxGrow l iterations pages message
  traverse (const $ peek pages) r

trapAfterFailures :: Limits -> ByteString -> IO (Either String ())
trapAfterFailures limits bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxTrapAfterFailures l (castPtr buf) (fromIntegral len) message

readSandboxHeader :: Limits -> Word32 -> ByteString -> IO (Either String ImageHeader)
readSandboxHeader limits address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) -> allocaBytes #{size sandbox_header} \header -> do
  r <- testCall limits \l message -> sandboxReadHeader l address (castPtr buf) (fromIntegral len) header message
  either (pure . Left) (const $ readHeader header) r

readSandboxOutput :: Limits -> Word32 -> Word32 -> (Word32, Word32) -> Word32 -> ByteString -> IO (Either String ())
readSandboxOutput limits size format (width, height) address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxReadOutput l size format width height address (castPtr buf) (fromIntegral len) message

readSandboxStart :: Limits -> Word32 -> Word32 -> ByteString -> IO (Either String ())
readSandboxStart limits size address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxReadStart l size address (castPtr buf) (fromIntegral len) message

readSandboxFrame :: Limits -> (Word32, Word32) -> Word32 -> ByteString -> IO (Either String ())
readSandboxFrame limits (width, height) address bytes = BU.unsafeUseAsCStringLen bytes \(buf, len) ->
  testCall limits \l message -> sandboxReadFrame l width height address (castPtr buf) (fromIntegral len) message

data Sandbox

foreign import ccall unsafe "sandbox_now_ns" sandboxNowNs :: IO Word64

foreign import ccall safe "sandbox_open" sandboxOpen :: Ptr Word8 -> CSize -> Ptr () -> Ptr (Ptr Sandbox) -> Ptr () -> IO CInt

type ReadInput = Ptr () -> Word64 -> Ptr Word8 -> Word32 -> IO CInt

foreign export ccall "media_sandbox_read_input" readInput :: ReadInput

foreign import ccall "&media_sandbox_read_input" sandboxReadInput :: FunPtr ReadInput

foreign import ccall safe "sandbox_open_reader" sandboxOpenReader :: FunPtr ReadInput -> Ptr () -> Word64 -> Ptr () -> Ptr (Ptr Sandbox) -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_decode" sandboxDecode :: Ptr Sandbox -> Word32 -> Word32 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_prepare" sandboxPrepare :: Ptr Sandbox -> Word32 -> Word32 -> Word32 -> Ptr () -> Word64 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_start" sandboxStart :: Ptr Sandbox -> Word32 -> Word32 -> Word32 -> Word64 -> Ptr () -> IO CInt

foreign import ccall safe "sandbox_next" sandboxNext :: Ptr Sandbox -> Word64 -> Word32 -> Ptr Word8 -> CSize -> Ptr Word32 -> IO CInt

foreign import ccall unsafe "sandbox_rewind" sandboxRewind :: Ptr Sandbox -> IO ()

foreign import ccall safe "sandbox_close" sandboxClose :: Ptr Sandbox -> IO ()

foreign import ccall "&sandbox_close" sandboxCloseFinalizer :: FinalizerPtr Sandbox

foreign import ccall unsafe "sandbox_message" sandboxMessage :: Ptr Sandbox -> IO CString

foreign import ccall safe "sandbox_load" sandboxLoad :: Ptr () -> Word32 -> Ptr Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_spin" sandboxSpin :: Ptr () -> CString -> IO CInt

foreign import ccall safe "sandbox_tree" sandboxTree :: Ptr () -> Word32 -> Ptr Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_grow" sandboxGrow :: Ptr () -> Word32 -> Ptr Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_trap_after_failures" sandboxTrapAfterFailures :: Ptr () -> Ptr Word8 -> CSize -> CString -> IO CInt

foreign import ccall safe "sandbox_read_header" sandboxReadHeader :: Ptr () -> Word32 -> Ptr Word8 -> Word32 -> Ptr () -> CString -> IO CInt

foreign import ccall safe "sandbox_read_output" sandboxReadOutput :: Ptr () -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Ptr Word8 -> Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_read_start" sandboxReadStart :: Ptr () -> Word32 -> Word32 -> Ptr Word8 -> Word32 -> CString -> IO CInt

foreign import ccall safe "sandbox_read_frame" sandboxReadFrame :: Ptr () -> Word32 -> Word32 -> Word32 -> Ptr Word8 -> Word32 -> CString -> IO CInt
