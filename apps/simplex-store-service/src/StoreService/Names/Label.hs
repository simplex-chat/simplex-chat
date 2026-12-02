{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Names.Label
  ( LabelError (..),
    validLabel,
    plainLabel,
  )
where

import Data.Char (isAsciiLower, isDigit)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Simplex.Chat.Badges.Code (nameLength)
import Simplex.Messaging.Encoding.String (StrEncoding (..))
import Simplex.Messaging.SimplexName (SimplexDomain (..), SimplexTLD)

data LabelError = LELength | LEChars
  deriving (Eq, Show)

validLabel :: SimplexTLD -> Text -> Either LabelError Text
validLabel tld label
  | isNothing (nameLength $ T.length label) = Left LELength
  | otherwise = case strDecode (encodeUtf8 $ label <> decodeLatin1 (strEncode tld)) of
      Right SimplexDomain {domain, subDomain = []} | domain == label -> Right label
      _ -> Left LEChars

plainLabel :: Text -> Bool
plainLabel = all (\part -> not (T.null part) && T.all (\c -> isAsciiLower c || isDigit c) part) . T.splitOn "-"
