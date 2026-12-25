{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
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
    cChatPrepareImage,
    cChatImageOpen,
    cChatImageNextFrame,
    cChatImageClose,
    cChatSetTempDirectory,
    PreparedPicture (..),
    WriteFileResult (..),
    ReadFileResult (..),
    chatWriteFile,
    chatReadFile,
  )
where

import Control.Monad
import Control.Monad.Except
import Control.Monad.IO.Class
import qualified Data.Aeson as J
import qualified Data.Aeson.TH as JQ
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as LB
import qualified Data.ByteString.Lazy.Char8 as LB'
import Data.Char (chr)
import Data.Either (fromLeft)
import Data.Text (Text)
import Data.Text.Encoding (decodeLatin1)
import Data.Word (Word32, Word8)
import Foreign.C
import Foreign.Marshal.Alloc (mallocBytes)
import Foreign.Ptr
import Foreign.StablePtr
import Foreign.Storable (poke, pokeByteOff, pokeElemOff)
import GHC.IO.Handle.FD (fdToHandle)
import Simplex.Chat (defaultChatConfig)
import Simplex.Chat.Controller (ChatConfig (..), ChatController (..))
import Simplex.Chat.Library.Internal (filePrefix, mediaLimits)
import Simplex.Chat.Mobile.Shared
import Simplex.Chat.Picture
import Simplex.Chat.Util (chunkSize, encryptFile)
import Simplex.Messaging.Crypto.File (CryptoFile (..), CryptoFileArgs (..), CryptoFileHandle, FTCryptoError (..))
import qualified Simplex.Messaging.Crypto.File as CF
import Simplex.Messaging.Encoding.String
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, sumTypeJSON)
import Simplex.Messaging.Util (catchAll, catchAll_)
import System.Environment (setEnv)
import System.Posix.Internals (c_close)
import UnliftIO (Handle, IOMode (..), atomically, bracket, hClose, onException, withBinaryFile, withFile)

data WriteFileResult
  = WFResult {cryptoArgs :: CryptoFileArgs}
  | WFError {writeError :: String}

$(JQ.deriveToJSON (sumTypeJSON $ dropPrefix "WF") ''WriteFileResult)

data PreparedPicture
  = PPPrepared {picture :: Maybe Text, preview :: Text}
  | PPAnimation {preview :: Text}
  | PPAnimationBeyondOthers {preview :: Text}
  | PPUnsupported
  | PPUnknownFormat
  | PPTooLarge
  | PPRefused {refusal :: String}
  | PPTransient {failure :: String}
  deriving (Eq, Show)

$(JQ.deriveToJSON (sumTypeJSON $ dropPrefix "PP") ''PreparedPicture)

data PrepareImageOptions = PrepareImageOptions
  { picked :: Bool,
    square :: Bool,
    picture :: Maybe PictureOptions,
    previewMaxSize :: Int,
    shareMemoryMB :: Maybe Int,
    dib :: Maybe Bool
  }

data PictureOptions = PictureOptions
  { maxSize :: Int,
    format :: PrepareFormat
  }

$(JQ.deriveFromJSON defaultJSON ''PictureOptions)

$(JQ.deriveFromJSON defaultJSON ''PrepareImageOptions)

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
cChatResizeImageUri ptr len = cResizeImageUri $ getByteString ptr len

cChatResizeImage :: Ptr Word8 -> CInt -> CInt -> CInt -> IO CString
cChatResizeImage ptr len = cResizeImageData $ getByteString ptr len

readFilePath :: CString -> (Input -> IO a) -> IO a
readFilePath cPath action = do
  path <- peekCString cPath
  withBinaryFile path ReadMode $ action . InputHandle

readFd :: CInt -> (Input -> IO a) -> IO a
readFd fd action = bracket (fdToHandle fd `onException` c_close fd) hClose $ action . InputHandle

cResizeImageUri :: IO ByteString -> CInt -> IO CString
cResizeImageUri input maxSize = cResizeImage id (PrepareDataUri $ fromIntegral maxSize) input

cResizeImageData :: IO ByteString -> CInt -> CInt -> IO CString
cResizeImageData input maxSize png = cResizeImage B64.encode (PrepareFile (prepareFormat png) $ fromIntegral maxSize) input

prepareFormat :: CInt -> PrepareFormat
prepareFormat png = case compare png 0 of
  LT -> PrepareAuto
  EQ -> PrepareJPEG
  GT -> PreparePNG

cResizeImage :: (ByteString -> ByteString) -> PrepareOutput -> IO ByteString -> IO CString
cResizeImage encode output input = do
  r <- runCatchExceptT $ ExceptT $ input >>= \bytes -> prepareOne pickedLimits (InputBytes bytes) False output
  newCStringFromBS $ either (const "") encode r

cChatPrepareImage :: CString -> CInt -> CString -> IO CJSONString
cChatPrepareImage cPath fd cOptions = do
  options <- J.eitherDecodeStrict' <$> B.packCString cOptions
  r <-
    withInput (\input -> either (pure . Left . FRefused . ("invalid options: " <>)) (prepareWith input) options)
      `catchAll` (pure . Left . FTransient . show)
  newCStringFromLazyBS $ J.encode $ preparedPicture r
  where
    withInput = if cPath == nullPtr then readFd fd else readFilePath cPath
    prepareWith input PrepareImageOptions {picked, square, picture, previewMaxSize, shareMemoryMB, dib} = prepare limits (if dib == Just True then InputDIB input else input) box square outputs
      where
        limits
          | not picked = othersLimits
          | otherwise = maybe pickedLimits (\mb -> pickedWithin $ min 4096 $ max 0 $ mb - 16) shareMemoryMB
        box = maybe displayBox (const shareBox) shareMemoryMB
        outputs = \case
          OpenedStill | Just PictureOptions {maxSize = size, format = fileFormat} <- picture -> [PrepareFile fileFormat size, previewOutput]
          _ -> [previewOutput]
        previewOutput = PrepareDataUri previewMaxSize
    preparedPicture = \case
      Right (OpenedStill, [Right file, Right uri]) -> PPPrepared {picture = Just $ decodeLatin1 $ B64.encode file, preview = decodeLatin1 uri}
      Right (OpenedStill, [Right uri]) -> PPPrepared {picture = Nothing, preview = decodeLatin1 uri}
      Right (OpenedBeyondOthers, [Right uri]) -> PPAnimationBeyondOthers {preview = decodeLatin1 uri}
      Right (_, [Right uri]) -> PPAnimation {preview = decodeLatin1 uri}
      Right (_, results) -> PPRefused {refusal = fromLeft "invalid sandbox output" $ sequence results}
      Left FUnsupported -> PPUnsupported
      Left (FUnknownFormat _) -> PPUnknownFormat
      Left FTooLarge -> PPTooLarge
      Left (FRefused e) -> PPRefused {refusal = e}
      Left (FTransient e) -> PPTransient {failure = e}

data PictureOrigin = OthersPicture | OwnPicture | OthersPreview

pictureOrigin :: CInt -> Maybe PictureOrigin
pictureOrigin = \case
  0 -> Just OthersPicture
  1 -> Just OwnPicture
  2 -> Just OthersPreview
  _ -> Nothing

cChatImageOpen :: CString -> CString -> CString -> CInt -> CInt -> CInt -> Ptr CInt -> IO (Ptr ())
cChatImageOpen cSource cKey cNonce cOrigin maxWidth maxHeight info = case pictureOrigin cOrigin of
  Just origin -> imageOpen origin cSource cKey cNonce maxWidth maxHeight info
  Nothing -> nullPtr <$ zipWithM_ (pokeElemOff info) [0 ..] [2, 0, 0, 0, 0, 0, 0]

imageOpen :: PictureOrigin -> CString -> CString -> CString -> CInt -> CInt -> Ptr CInt -> IO (Ptr ())
imageOpen origin cSource cKey cNonce maxWidth maxHeight info
  | maxWidth == 0 && maxHeight == 0 =
      openSource (openHeader limits . InputBytes) openFileHeader >>= \case
        Right (opened, header@ImageHeader {frameCount, loopCount}) -> do
          let (width, height) = uprightSize header
          nullPtr <$ pokeInfo [openedStatus opened, width, height, frameCount, loopCount, 0, 0]
        Left e -> nullPtr <$ pokeInfo [failureStatus e, 0, 0, 0, 0, 0, 0]
  | otherwise =
      openSource (openFrames . InputBytes) (openFrames . fileInput) >>= \case
        Right (opened, frames) -> do
          let (width, height) = framesSize frames
              ImageHeader {frameCount, loopCount} = framesHeader frames
          pokeInfo [openedStatus opened, width, height, frameCount, loopCount, fromEnum $ framesAlpha frames, fromEnum $ framesProfile frames == CPDisplayP3]
          castStablePtrToPtr <$> newStablePtr frames
        Left e -> nullPtr <$ pokeInfo [failureStatus e, 0, 0, 0, 0, 0, 0]
  where
    pokeInfo = zipWithM_ (pokeElemOff info) [0 ..] . map fromIntegral
    box = (fromIntegral maxWidth, fromIntegral maxHeight)
    limits = case origin of
      OthersPicture -> othersLimits
      OwnPicture -> pickedLimits
      OthersPreview -> previewLimits
    openFileHeader file = filePrefix file >>= either (pure . Left . FRefused . show) (openHeader limits {displayTime = displayTime fileMediaLimits} . InputBytes)
      where
        fileMediaLimits = mediaLimits $ fileMediaTimeoutMs defaultChatConfig
    openFrames input = open limits input box
    fileInput (CryptoFile path cfArgs) = maybe (InputFile path) (InputEncrypted path) cfArgs
    openSource :: (ByteString -> IO (Either Failure a)) -> (CryptoFile -> IO (Either Failure a)) -> IO (Either Failure a)
    openSource openBytes openFile = (openFrom openBytes openFile =<< B.packCString cSource) `catchAll` (pure . Left . FTransient . show)
    openFrom openBytes openFile source
      | "data:image/" `B.isPrefixOf` source = case B.breakSubstring ";base64," source of
          (_, encoded) | not (B.null encoded) -> either (pure . Left . FRefused) openBytes $ B64.decode $ B.drop 8 encoded
          _ -> pure $ Left $ FRefused "invalid data URI"
      | cKey == nullPtr && cNonce == nullPtr = openFile . CF.plain =<< peekCString cSource
      | cKey == nullPtr || cNonce == nullPtr = pure $ Left $ FRefused "invalid file key"
      | otherwise = openEncrypted openFile =<< peekCString cSource
    openEncrypted openFile path = do
      key <- B.packCString cKey
      nonce <- B.packCString cNonce
      either (pure . Left . FRefused) (openFile . CryptoFile path . Just) $ CFArgs <$> strDecode key <*> strDecode nonce
    openedStatus = \case
      OpenedStill -> 0
      OpenedAnimation -> 4
      OpenedFirstFrame -> 3
      OpenedBeyondOthers -> 3 :: Int
    failureStatus = \case
      FUnsupported -> 1
      FUnknownFormat _ -> 1
      FTransient _ -> 5
      _ -> 2

cChatImageNextFrame :: Ptr () -> Ptr Word8 -> CInt -> CInt -> CInt -> IO CInt
cChatImageNextFrame image pixels rowBytes height bgra = do
  frames <- deRefStablePtr $ castPtrToStablePtr image
  r <-
    nextFrame frames (if bgra /= 0 then PremultipliedBGRA else PremultipliedRGBA) pixels (fromIntegral rowBytes) (fromIntegral height)
      `catchAll` (pure . Left . FTransient . show)
  pure $ either failureCode fromIntegral r
  where
    failureCode = \case
      FTransient _ -> -2
      _ -> -1

cChatImageClose :: Ptr () -> IO ()
cChatImageClose image = do
  let frames = castPtrToStablePtr image
  (closeFrames =<< deRefStablePtr frames) `catchAll_` pure ()
  freeStablePtr frames

cChatSetTempDirectory :: CString -> IO ()
cChatSetTempDirectory cPath = setEnv "TMPDIR" =<< peekCString cPath

runCatchExceptT :: ExceptT String IO a -> IO (Either String a)
runCatchExceptT action = runExceptT action `catchAll` (pure . Left . show)

$(JQ.deriveToJSON (sumTypeJSON $ dropPrefix "RF") ''ReadFileResult)
