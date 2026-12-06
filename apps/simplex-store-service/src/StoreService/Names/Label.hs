{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module StoreService.Names.Label
  ( LabelError (..),
    validLabel,
    isClientLabel,
    domainText,
  )
where

import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Simplex.Chat.Badges.Code (nameLength)
import Simplex.Messaging.Encoding.String (StrEncoding (..))
import Simplex.Messaging.SimplexName (SimplexDomain (..), SimplexTLD)
import StoreService.Names.Registration (tldLabel)

data LabelError = LELength | LEChars
  deriving (Eq, Show)

validLabel :: SimplexTLD -> Text -> Either LabelError Text
validLabel tld label
  | isNothing (nameLength $ T.length label) = Left LELength
  | isClientLabel tld label = Right label
  | otherwise = Left LEChars

isClientLabel :: SimplexTLD -> Text -> Bool
isClientLabel tld label = case strDecode (encodeUtf8 $ label <> decodeLatin1 (strEncode tld)) of
  Right SimplexDomain {domain, subDomain = []} -> domain == label
  _ -> False

domainText :: SimplexTLD -> Text -> Text
domainText tld label = label <> "." <> tldLabel tld
