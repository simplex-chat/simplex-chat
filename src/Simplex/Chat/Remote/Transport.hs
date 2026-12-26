{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Simplex.Chat.Remote.Transport where

import Control.Monad
import Control.Monad.Except
import qualified Data.ByteArray as BA
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.ByteString.Builder (Builder, byteString)
import qualified Data.ByteString.Lazy as LB
import Data.Word (Word32)
import Simplex.Chat.Remote.Types
import Simplex.Chat.Util (chunkSize)
import Simplex.FileTransfer.Description (FileDigest (..))
import Simplex.FileTransfer.Transport (ReceiveFileError (..), receiveSbFile)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.File (CryptoFile, CryptoFileHandle, FTCryptoError (..))
import qualified Simplex.Messaging.Crypto.File as CF
import qualified Simplex.Messaging.Crypto.Lazy as LC
import Simplex.Messaging.Encoding
import Simplex.Messaging.Util (liftError, liftError', liftEitherWith)
import Simplex.RemoteControl.Types (RCErrorType (..))
import UnliftIO

type EncryptedFile = ((CryptoFileHandle, Word32), LC.SbState)

prepareEncryptedFile :: C.SbKeyNonce -> (CryptoFileHandle, Word32) -> ExceptT RemoteProtocolError IO EncryptedFile
prepareEncryptedFile (sk, nonce) f = do
  sbState <- liftEitherWith (const $ PRERemoteControl RCEEncrypt) $ LC.sbInit sk nonce
  pure (f, sbState)

sendEncryptedFile :: EncryptedFile -> (Builder -> IO ()) -> IO ()
sendEncryptedFile ((h, sz), sbState) send = do
  send $ byteString $ smpEncode ('\x01', sz + fromIntegral C.authTagSize)
  either throwIO pure <=< runExceptT $ do
    sbState' <- sendChunks sbState $ toInteger sz
    CF.hGetTag h
    liftIO $ send $ byteString $ BA.convert $ LC.sbAuth sbState'
  where
    sendChunks :: LC.SbState -> Integer -> ExceptT FTCryptoError IO LC.SbState
    sendChunks sb size
      | size == 0 = pure sb
      | otherwise = do
          let chSize = min size chunkSize
              chSize' = fromIntegral chSize
          ch <- liftIO $ CF.hGet h chSize'
          when (B.length ch /= chSize') $ throwError $ FTCEFileIOError "sending file: unexpected EOF"
          let (encCh, sb') = LC.sbEncryptChunk sb ch
          liftIO $ send $ byteString encCh
          sendChunks sb' $ size - chSize

receiveEncryptedFile :: C.SbKeyNonce -> (Int -> IO ByteString) -> Word32 -> FileDigest -> FilePath -> ExceptT RemoteProtocolError IO ()
receiveEncryptedFile (sk, nonce) getChunk fileSize fileDigest toPath = do
  c <- liftIO $ getChunk 1
  unless (c == "\x01") $ throwError RPENoFile
  size <- liftError' RPEInvalidBody $ smpDecode <$> getChunk 4
  unless (size == fileSize + fromIntegral C.authTagSize) $ throwError RPEFileSize
  sbState <- liftEitherWith (const $ PRERemoteControl RCEDecrypt) $ LC.sbInit sk nonce
  liftError' fErr $ withFile toPath WriteMode $ \h -> receiveSbFile getChunk h sbState fileSize
  digest <- liftIO $ LC.sha512Hash <$> LB.readFile toPath
  unless (FileDigest digest == fileDigest) $ throwError RPEFileDigest
  where
    fErr RFESize = RPEFileSize
    fErr RFECrypto = PRERemoteControl RCEDecrypt

getFileInfo :: CryptoFile -> ExceptT RemoteProtocolError IO (Word32, FileDigest)
getFileInfo cf = do
  fileDigest <- liftError (const $ PRERemoteControl RCEDecrypt) $ FileDigest . LC.sha512Hash <$> CF.readFile cf
  fileSize' <- liftIO $ CF.getFileContentsSize cf
  when (fileSize' > toInteger (maxBound :: Word32)) $ throwError RPEFileSize
  pure (fromInteger fileSize', fileDigest)
