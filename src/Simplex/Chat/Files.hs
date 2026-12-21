{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}

module Simplex.Chat.Files where

import Data.Char (GeneralCategory (..), generalCategory, isAscii, toLower)
import Data.List.NonEmpty (NonEmpty (..))
import Simplex.Chat.Controller
import Simplex.Chat.Protocol (MsgContent, mediaFileExtensions)
import Simplex.Messaging.Util (ifM)
import System.FilePath (combine, makeValid, splitExtensions, takeExtension, takeFileName, (<.>))
import UnliftIO.Directory (doesDirectoryExist, doesFileExist, getHomeDirectory, getTemporaryDirectory)

safeFileNameStr :: String -> String
safeFileNameStr = notDots . map safeChar . makeValid . takeFileName
  where
    notDots n = if n == "." || n == ".." then "_" else n
    safeChar c
      | generalCategory c `elem` [Control, Format, LineSeparator, ParagraphSeparator] && c /= '\x200C' && c /= '\x200D' = '_'
      | otherwise = c

mediaFileName :: MsgContent -> String -> String
mediaFileName mc name = maybe name ensureExtension $ mediaFileExtensions mc
  where
    ensureExtension exts@(ext :| _)
      | all isAscii nameExt && map toLower nameExt `elem` exts = name
      | otherwise = name <.> ext
    nameExt = takeExtension name

-- | The file name is sanitized, so the combined path cannot escape the folder.
uniqueCombine :: FilePath -> String -> IO FilePath
uniqueCombine fPath fName = tryCombine (0 :: Int)
  where
    tryCombine n =
      let (name, ext) = splitExtensions $ safeFileNameStr fName
          suffix = if n == 0 then "" else "_" <> show n
          f = fPath `combine` (name <> suffix <> ext)
       in ifM (doesFileExist f) (tryCombine $ n + 1) (pure f)

getChatTempDirectory :: CM' FilePath
getChatTempDirectory = chatReadVar' tempDirectory >>= maybe getTemporaryDirectory pure

getDefaultFilesFolder :: CM' FilePath
getDefaultFilesFolder = do
  dir <- (`combine` "Downloads") <$> getHomeDirectory
  ifM (doesDirectoryExist dir) (pure dir) getChatTempDirectory
