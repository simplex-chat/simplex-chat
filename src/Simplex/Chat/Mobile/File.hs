{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Simplex.Chat.Mobile.File
  ( cChatWriteFile,
    cChatReadFile,
    cChatEncryptFile,
    cChatDecryptFile,
    cChatResizeImageUri,
    cChatResizeImage,
    cChatResizeImageFileUri,
    cChatResizeImageFile,
    cChatResizeImageFdUri,
    cChatResizeImageFd,
    cChatImagePrepare,
    cChatImagePrepareFd,
    cChatImageOpenFile,
    cChatImageOpenPickedFile,
    cChatImageOpenDataUri,
    cChatImageNextFrame,
    cChatImageClose,
    cChatImageBmpHeader,
    DisplayImage,
    ImageInfo (..),
    OpenedImage (..),
    WriteFileResult (..),
    ReadFileResult (..),
    PreparedImageResult (..),
    chatWriteFile,
    chatReadFile,
  )
where

import qualified Codec.Picture.Sandbox as Sandbox
import Control.Monad
import Control.Monad.Except
import Control.Monad.IO.Class
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import qualified Data.Attoparsec.ByteString.Char8 as A
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64.Lazy as LB64
import qualified Data.ByteString.Lazy as LB
import qualified Data.ByteString.Lazy.Char8 as LB'
import Data.Char (chr)
import Data.Either (fromLeft)
import Data.Functor ((<&>))
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Foreign.C
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr
import Foreign.StablePtr
import Foreign.Storable (Storable (..))
import GHC.IO.Handle.FD (fdToHandle)
import Simplex.Chat.Controller (ChatController (..))
import Simplex.Chat.Image (ColourProfile (..), DisplayImage (..), ImageFormat (..), ImageInfo (..), ImageLimits (..), PrepareBox (..), PreparedOutput (..), ShownFrames (..), closeDisplayImage, maxDecodeMemoryMB, openDisplayImage, openPickedImage, pickedImageLimits, prepareImage, prepareImageFrom, preparedOne, receivedImageLimits, sandboxDecodable, tiffCameraRaw, tiffSignature, writeDisplayFrame)
import Simplex.Chat.Mobile.Shared
import Simplex.Chat.Util (chunkSize, encryptFile)
import Simplex.Messaging.Crypto.File (CryptoFile (..), CryptoFileArgs (..), CryptoFileHandle, FTCryptoError (..))
import qualified Simplex.Messaging.Crypto.File as CF
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Parsers (base64P, dropPrefix, parseAll, sumTypeJSON)
import Simplex.Messaging.Util (catchAll)
import System.IO (SeekMode (..), hSeek)
import System.Posix.Internals (c_close)
import UnliftIO (Handle, IOMode (..), atomically, bracket, hClose, hFileSize, onException, tryIO, withBinaryFile, withFile)

data WriteFileResult
  = WFResult {cryptoArgs :: CryptoFileArgs}
  | WFError {writeError :: String}

$(JQ.deriveToJSON (sumTypeJSON $ dropPrefix "WF") ''WriteFileResult)

data PreparedImageResult
  = PIResult {preparedImage :: String, preparedPreview :: String}
  | PIError {prepareError :: String}
  deriving (Eq, Show)

$(JQ.deriveToJSON (sumTypeJSON $ dropPrefix "PI") ''PreparedImageResult)

cChatWriteFile :: StablePtr ChatController -> CString -> Ptr Word8 -> CInt -> IO CJSONString
cChatWriteFile cc cPath ptr len = do
  c <- deRefStablePtr cc
  path <- peekCString cPath
  s <- getByteString ptr len
  r <- chatWriteFile c path s
  newCStringFromLazyBS $ J.encode r

chatWriteFile :: ChatController -> FilePath -> ByteString -> IO WriteFileResult
chatWriteFile ChatController {random} path s = do
  cfArgs <- atomically $ CF.randomArgs random
  let file = CryptoFile path $ Just cfArgs
  either WFError (\_ -> WFResult cfArgs)
    <$> runCatchExceptT (withExceptT show $ CF.writeFile file $ LB.fromStrict s)

data ReadFileResult
  = RFResult {fileSize :: Int}
  | RFError {readError :: String}

cChatReadFile :: CString -> CString -> CString -> IO (Ptr Word8)
cChatReadFile cPath cKey cNonce = do
  path <- peekCString cPath
  key <- B.packCString cKey
  nonce <- B.packCString cNonce
  chatReadFile path key nonce >>= \case
    Left e -> castPtr <$> newCString (chr 1 : e)
    Right s -> do
      let len = fromIntegral $ LB.length s
      ptr <- mallocBytes $ len + 5
      poke ptr (0 :: Word8)
      pokeByteOff ptr 1 (fromIntegral len :: Word32)
      putLazyByteString (ptr `plusPtr` 5) s
      pure ptr

chatReadFile :: FilePath -> ByteString -> ByteString -> IO (Either String LB.ByteString)
chatReadFile path keyStr nonceStr = runCatchExceptT $ do
  key <- liftEither $ strDecode keyStr
  nonce <- liftEither $ strDecode nonceStr
  let file = CryptoFile path $ Just $ CFArgs key nonce
  withExceptT show $ CF.readFile file

cChatEncryptFile :: StablePtr ChatController -> CString -> CString -> IO CJSONString
cChatEncryptFile cc cFromPath cToPath = do
  c <- deRefStablePtr cc
  fromPath <- peekCString cFromPath
  toPath <- peekCString cToPath
  r <- chatEncryptFile c fromPath toPath
  newCAString . LB'.unpack $ J.encode r

chatEncryptFile :: ChatController -> FilePath -> FilePath -> IO WriteFileResult
chatEncryptFile ChatController {random} fromPath toPath =
  either WFError WFResult <$> runCatchExceptT encrypt
  where
    encrypt = do
      cfArgs <- atomically $ CF.randomArgs random
      encryptFile fromPath toPath cfArgs
      pure cfArgs

cChatDecryptFile :: CString -> CString -> CString -> CString -> IO CString
cChatDecryptFile cFromPath cKey cNonce cToPath = do
  fromPath <- peekCString cFromPath
  key <- B.packCString cKey
  nonce <- B.packCString cNonce
  toPath <- peekCString cToPath
  r <- chatDecryptFile fromPath key nonce toPath
  newCAString r

chatDecryptFile :: FilePath -> ByteString -> ByteString -> FilePath -> IO String
chatDecryptFile fromPath keyStr nonceStr toPath = fromLeft "" <$> runCatchExceptT decrypt
  where
    decrypt = do
      key <- liftEither $ strDecode keyStr
      nonce <- liftEither $ strDecode nonceStr
      let fromFile = CryptoFile fromPath $ Just $ CFArgs key nonce
      size <- liftIO $ CF.getFileContentsSize fromFile
      withExceptT show $
        CF.withFile fromFile ReadMode $ \r -> withFile toPath WriteMode $ \w -> do
          decryptChunks r w size
          CF.hGetTag r
    decryptChunks :: CryptoFileHandle -> Handle -> Integer -> ExceptT FTCryptoError IO ()
    decryptChunks r w !size = do
      let chSize = min size chunkSize
          chSize' = fromIntegral chSize
          size' = size - chSize
      ch <- liftIO $ CF.hGet r chSize'
      when (B.length ch /= chSize') $ throwError $ FTCEFileIOError "encrypting file: unexpected EOF"
      liftIO $ B.hPut w ch
      when (size' > 0) $ decryptChunks r w size'

cChatResizeImageUri :: Ptr Word8 -> CInt -> CInt -> IO CString
cChatResizeImageUri ptr len = cResizeImageUri $ bytesSource $ getByteString ptr len

cChatResizeImage :: Ptr Word8 -> CInt -> CInt -> CInt -> IO CString
cChatResizeImage ptr len = cResizeImageData $ bytesSource $ getByteString ptr len

cChatResizeImageFileUri :: CString -> CInt -> IO CString
cChatResizeImageFileUri = cResizeImageUri . pathSource

cChatResizeImageFile :: CString -> CInt -> CInt -> IO CString
cChatResizeImageFile = cResizeImageData . pathSource

cChatResizeImageFdUri :: CInt -> CInt -> IO CString
cChatResizeImageFdUri = cResizeImageUri . fdSource

cChatResizeImageFd :: CInt -> CInt -> CInt -> IO CString
cChatResizeImageFd = cResizeImageData . fdSource

type ImageSource = ImageLimits -> PrepareBox -> [PreparedOutput] -> IO (Either String [Either String LB.ByteString])

bytesSource :: IO ByteString -> ImageSource
bytesSource input limits box outputs = prepareImage limits box False outputs =<< input

pathSource :: CString -> ImageSource
pathSource cPath limits box outputs = do
  path <- peekCString cPath
  withBinaryFile path ReadMode $ prepareFromHandle limits box outputs

fdSource :: CInt -> ImageSource
fdSource fd limits box outputs = bracket (fdToHandle fd `onException` c_close fd) hClose $ prepareFromHandle limits box outputs

prepareFromHandle :: ImageLimits -> PrepareBox -> [PreparedOutput] -> Handle -> IO (Either String [Either String LB.ByteString])
prepareFromHandle limits box outputs h =
  tryIO (hFileSize h) >>= \case
    Right size
      | size > fromIntegral maxDecodeMemoryMB * 1048576 -> pure $ Left "image file is too large"
      | otherwise -> do
          start <- B.hGet h 12
          if
            | tiffSignature start -> do
                directory <- tiffFirstDirectory h start size
                if
                  | tiffCameraRaw start directory -> pure unsupported
                  | size > fromIntegral (memoryLimitMB limits) * 1048576 -> pure $ Left "image file is too large"
                  | otherwise -> prepareFrom
            | sandboxDecodable start -> prepareFrom
            | otherwise -> pure unsupported
    Left _ -> prepareImage limits box False outputs =<< hGetImage maxDecodeMemoryMB h
  where
    unsupported = Left "unsupported image format"
    prepareFrom = prepareImageFrom limits box False outputs =<< Sandbox.handleInput h

tiffFirstDirectory :: Handle -> ByteString -> Integer -> IO ByteString
tiffFirstDirectory h start size
  | offset < 8 || offset + 2 > size = pure header
  | otherwise = do
      hSeek h AbsoluteSeek offset
      count <- B.hGet h 2
      ((header <> count) <>) <$> B.hGet h (12 * fromInteger (number count))
  where
    littleEndian = "II" `B.isPrefixOf` start
    number = B.foldl' (\n b -> n * 256 + toInteger b) 0 . (if littleEndian then B.reverse else id)
    offset = number $ B.take 4 $ B.drop 4 start
    header = B.take 4 start <> (if littleEndian then "\8\0\0\0" else "\0\0\0\8")

hGetImage :: Int -> Handle -> IO ByteString
hGetImage limitMB h =
  tryIO (hFileSize h) >>= \case
    Right size
      | size > fromIntegral maxSize -> tooLarge
      | otherwise -> B.hGet h $ fromIntegral size
    Left _ -> do
      s <- LB.hGet h $ maxSize + 1
      if LB.length s > fromIntegral maxSize then tooLarge else pure $ LB.toStrict s
  where
    maxSize = limitMB * 1048576
    tooLarge = fail "image file is too large"

cResizeImageUri :: ImageSource -> CInt -> IO CString
cResizeImageUri source maxSize = cResizeImage id (PreparedDataUri $ fromIntegral maxSize) source

cResizeImageData :: ImageSource -> CInt -> CInt -> IO CString
cResizeImageData source maxSize png = cResizeImage LB64.encode (PreparedBytes format $ fromIntegral maxSize) source
  where
    format = case compare png 0 of
      LT -> Nothing
      EQ -> Just IFJpeg
      GT -> Just IFPng

cChatImagePrepare :: CString -> CInt -> CInt -> CInt -> CInt -> IO CJSONString
cChatImagePrepare = cPrepareImage . pathSource

cChatImagePrepareFd :: CInt -> CInt -> CInt -> CInt -> CInt -> IO CJSONString
cChatImagePrepareFd = cPrepareImage . fdSource

cPrepareImage :: ImageSource -> CInt -> CInt -> CInt -> CInt -> IO CJSONString
cPrepareImage source share maxSize previewMaxSize memoryMB = do
  r <- runCatchExceptT $ ExceptT $ source limits box outputs <&> \case
    Right [Right img, Right uri] -> Right $ PIResult (LB'.unpack $ LB64.encode img) (LB'.unpack uri)
    Right rs -> Left $ fromLeft "invalid prepared image" $ sequence_ rs
    Left e -> Left e
  newCStringFromLazyBS $ J.encode $ either PIError id r
  where
    limits = pickedImageLimits {memoryLimitMB = if memoryMB > 0 then min maxDecodeMemoryMB (fromIntegral memoryMB) else maxDecodeMemoryMB}
    box = if share /= 0 then ShareBox else DisplayBox
    outputs = [PreparedBytes Nothing (fromIntegral maxSize), PreparedDataUri (fromIntegral previewMaxSize)]

cResizeImage :: (LB.ByteString -> LB.ByteString) -> PreparedOutput -> ImageSource -> IO CString
cResizeImage encode output source = do
  r <- runCatchExceptT $ ExceptT $ preparedOne <$> source pickedImageLimits DisplayBox [output]
  newCStringFromLazyBS $ either (const "") encode r

data OpenedImage = OIOpened ImageInfo | OIUnsupported | OIRefused
  deriving (Eq, Show)

instance Storable OpenedImage where
  sizeOf _ = 28
  alignment _ = 4
  peek p =
    field 20 >>= \case
      0 -> opened AllFrames
      1 -> pure OIUnsupported
      3 -> opened FirstFrame
      4 -> opened FirstFrameBeyondReceivedLimits
      _ -> pure OIRefused
    where
      opened shown = fmap OIOpened $ ImageInfo <$> field 0 <*> field 4 <*> field 8 <*> field 12 <*> ((/= 0) <$> field 16) <*> (profile <$> field 24) <*> pure shown
      field :: Int -> IO Int
      field offset = fromIntegral <$> (peekByteOff p offset :: IO Int32)
      profile = \case
        1 -> CPDisplayP3
        _ -> CPNone
  poke p image = zipWithM_ (\offset v -> pokeByteOff p offset (fromIntegral v :: Int32)) [0, 4 ..] $ case image of
    OIOpened ImageInfo {frameWidth, frameHeight, frameCount, loopCount, hasAlpha, frameProfile, shownFrames} -> [frameWidth, frameHeight, frameCount, loopCount, fromEnum hasAlpha, shownCode shownFrames, profileCode frameProfile]
    OIUnsupported -> [0, 0, 0, 0, 0, 1, 0]
    OIRefused -> [0, 0, 0, 0, 0, 2, 0]
    where
      shownCode = \case
        AllFrames -> 0
        FirstFrame -> 3
        FirstFrameBeyondReceivedLimits -> 4
      profileCode = \case
        CPNone -> 0
        CPDisplayP3 -> 1

cChatImageOpenFile :: CString -> CString -> CString -> CInt -> CInt -> Ptr OpenedImage -> IO (StablePtr DisplayImage)
cChatImageOpenFile cPath cKey cNonce = cOpenImage (openDisplayImage receivedImageLimits) $ do
  path <- liftIO $ peekCString cPath
  keys <- liftIO $ (,) <$> maybePeek B.packCString cKey <*> maybePeek B.packCString cNonce
  fileArgs <- liftEither $ case keys of
    (Nothing, Nothing) -> Right Nothing
    (Just key, Just nonce) -> Just <$> (CFArgs <$> strDecode key <*> strDecode nonce)
    _ -> Left "file key or nonce missing"
  readImageFile receivedImageLimits $ CryptoFile path fileArgs

cChatImageOpenPickedFile :: CString -> CInt -> CInt -> Ptr OpenedImage -> IO (StablePtr DisplayImage)
cChatImageOpenPickedFile cPath = cOpenImage openPickedImage $ readImageFile pickedImageLimits . CF.plain =<< liftIO (peekCString cPath)

cChatImageOpenDataUri :: CString -> CInt -> CInt -> Ptr OpenedImage -> IO (StablePtr DisplayImage)
cChatImageOpenDataUri cUri = cOpenImage (openDisplayImage receivedImageLimits) $ liftEither . parseAll dataUriP =<< liftIO (B.packCString cUri)
  where
    dataUriP = "data:image/" *> A.takeTill (== ';') *> ";base64," *> base64P

readImageFile :: ImageLimits -> CryptoFile -> ExceptT String IO ByteString
readImageFile limits = \case
  CryptoFile path Nothing -> liftIO $ withBinaryFile path ReadMode $ hGetImage $ memoryLimitMB limits
  file -> do
    size <- liftIO $ CF.getFileContentsSize file
    when (size > fromIntegral (memoryLimitMB limits) * 1048576) $ throwError "image file is too large"
    LB.toStrict <$> withExceptT show (CF.readFile file)

cOpenImage :: ((Int, Int) -> ByteString -> IO (Either String DisplayImage)) -> ExceptT String IO ByteString -> CInt -> CInt -> Ptr OpenedImage -> IO (StablePtr DisplayImage)
cOpenImage openImage input maxWidth maxHeight info =
  runCatchExceptT open >>= \case
    Right (Just image) -> do
      poke info $ OIOpened $ displayInfo image
      newStablePtr image
    Right Nothing -> notOpened OIUnsupported
    Left _ -> notOpened OIRefused
  where
    notOpened status = castPtrToStablePtr nullPtr <$ poke info status
    open = do
      when (maxWidth < 1 || maxHeight < 1) $ throwError "invalid image size"
      s <- input
      if sandboxDecodable s
        then Just <$> ExceptT (openImage (fromIntegral maxWidth, fromIntegral maxHeight) s)
        else pure Nothing

cChatImageNextFrame :: StablePtr DisplayImage -> Ptr Word8 -> CInt -> CInt -> IO CInt
cChatImageNextFrame image pixels rowBytes format
  | noImage image = pure (-1)
  | otherwise = case pixelFormat format of
      Just inFormat -> do
        displayImage <- deRefStablePtr image
        either (const (-1)) fromIntegral <$> runCatchExceptT (ExceptT $ writeDisplayFrame displayImage inFormat pixels $ fromIntegral rowBytes)
      Nothing -> pure (-1)

pixelFormat :: CInt -> Maybe Sandbox.PixelFormat
pixelFormat = \case
  0 -> Just Sandbox.PremultipliedRGBA
  1 -> Just Sandbox.PremultipliedBGRA
  _ -> Nothing

cChatImageClose :: StablePtr DisplayImage -> IO ()
cChatImageClose image = unless (noImage image) $ do
  closeDisplayImage =<< deRefStablePtr image
  freeStablePtr image

noImage :: StablePtr DisplayImage -> Bool
noImage = (== nullPtr) . castStablePtrToPtr

cChatImageBmpHeader :: Ptr Word8 -> CInt -> Ptr Word8 -> IO ()
cChatImageBmpHeader dib len header = putByteString header . B.take 14 . Sandbox.bmpFromDib =<< getByteString dib len

runCatchExceptT :: ExceptT String IO a -> IO (Either String a)
runCatchExceptT action = runExceptT action `catchAll` (pure . Left . show)

$(JQ.deriveToJSON (sumTypeJSON $ dropPrefix "RF") ''ReadFileResult)
