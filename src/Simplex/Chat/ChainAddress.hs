{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Simplex.Chat.ChainAddress
  ( ChainAddress (..),
    ChainCurrency (..),
    UnknownCurrency (..),
    bareAddress,
    hyperlinkLabel,
    isChainScheme,
    uriAddress,
  )
where

import Control.Applicative (optional, (<|>))
import Control.Monad (guard, join, mfilter, void, when, (<=<))
import qualified Data.Aeson.TH as JQ
import Data.Attoparsec.ByteString.Char8 (Parser)
import qualified Data.Attoparsec.ByteString.Char8 as A
import Data.Bifunctor (first)
import Data.Bits (bit, shiftL, shiftR, testBit, xor, (.&.), (.|.))
import qualified Data.ByteString as BW
import qualified Data.ByteString.Base64.URL as B64U
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.Char (chr, digitToInt, isAlphaNum, isAscii, isDigit, isHexDigit, isLower, isUpper, toLower, toUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.Int (Int64)
import Data.Ix (inRange)
import Data.List (elemIndex, foldl', unfoldr)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes, isJust, isNothing, maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word64)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Encoding.String (StrEncoding (..))
import Simplex.Messaging.Eth.Address (Address)
import Simplex.Messaging.Parsers (defaultJSON, dropPrefix, enumJSON, parseAll, sumTypeJSON)
import Simplex.Messaging.Util (eitherToMaybe, safeDecodeUtf8, tshow, (<$$>), (<$?>))
import qualified URI.ByteString as U

data ChainAddress = ChainAddress
  { currency :: ChainCurrency,
    address :: Text,
    walletUri :: Text
  }
  deriving (Eq, Show)

data ChainCurrency
  = CYSymbol {symbol :: Text, amount :: Maybe Text}
  | CYTicker {ticker :: Text, chainName :: Maybe Text, amount :: Maybe Text}
  | CYUnknown {unknown :: UnknownCurrency}
  deriving (Eq, Show)

data UnknownCurrency = UCChain | UCToken | UCChainAndToken
  deriving (Eq, Show)

hyperlinkLabel :: Text -> Text -> ChainAddress -> Either String (Maybe Text)
hyperlinkLabel t l ChainAddress {address, walletUri}
  | t == l = Right Nothing
  | hasOtherAddress addresses t = Left "other address in hyperlink text"
  | otherwise = Right $ mfilter (not . hasAddress addresses) (Just t)
  where
    addresses = address :| filter (addressLike . encodeUtf8) (T.split (not . isAsciiAlphaNum) walletUri)

bareAddress :: ByteString -> Maybe (Maybe ChainAddress)
bareAddress w =
  guard (B.length w >= 14)
    *> A.choice
      [ link "bitcoin" (bitcoin Nothing) <$$> bitcoinAddress w,
        (\(a, amount) -> link "lightning" (lightning amount) a) <$$> lightningAddress w,
        link "monero" (coin "XMR") <$$> monero w,
        link "zcash" (coin "ZEC") . fst <$$> zcashAddress w,
        link "litecoin" (coin "LTC") <$$> (segwit "ltc" w <|> base58Check ["L", "M"] ["\48", "\50"] w),
        link "dogecoin" (coin "DOGE") <$$> dogecoin w,
        link "bitcoincash" (coin "BCH") <$$> cashAddr w,
        link "ethereum" (CYUnknown UCChain) <$$> (evm w <* guard (not $ singleCase $ B.drop 2 w)),
        link "flux" (coin "FLUX") <$$> sapling "za" w
      ]
    <* guard (B.all isAsciiAlphaNum w)
  where
    link scheme currency address = ChainAddress currency address $ safeDecodeUtf8 $ scheme <> ":" <> w
    coin ticker = CYTicker ticker Nothing Nothing

uriAddress :: U.URI -> Either String ChainAddress
uriAddress uri@U.URI {uriScheme = U.Scheme s} = maybe (Left "unknown scheme") ($ uri) $ schemeAddress $ B.map toLower s

isChainScheme :: ByteString -> Bool
isChainScheme = isJust . schemeAddress . B.map toLower

schemeAddress :: ByteString -> Maybe (U.URI -> Either String ChainAddress)
schemeAddress = \case
  "bitcoin" -> Just bitcoinUri
  "lightning" -> Just lightningUri
  "ethereum" -> Just ethereumUri
  "monero" -> Just moneroUri
  "zcash" -> Just zcashUri
  "litecoin" -> Just $ coinUri "LTC" (\w -> segwit "ltc" w <|> base58Check ["L", "M", "3"] ["\48", "\50", "\5"] w)
  "dogecoin" -> Just $ coinUri "DOGE" dogecoin
  "bitcoincash" -> Just $ coinUri "BCH" cashAddr
  "solana" -> Just solanaUri
  "flux" -> Just fluxUri
  "zel" -> Just zelUri
  _ -> Nothing

bitcoinUri :: U.URI -> Either String ChainAddress
bitcoinUri uri = do
  path <- addressPart uri
  query <- queryParams (bip21Keys <> ["lightning", "lno"]) uri
  ($ normalizedUri uri path query) <$> parseAll (optional (addressP bitcoinAddress) >>= (`bitcoinLink` query)) path

lightningUri :: U.URI -> Either String ChainAddress
lightningUri uri = do
  path <- addressPart uri
  query <- queryParams [] uri
  ($ normalizedUri uri path query) <$> parseAll (addressP (\w -> lightningAddress w <|> (,Nothing) <$$> offer w) >>= lightningLink) path

ethereumUri :: U.URI -> Either String ChainAddress
ethereumUri uri = do
  path <- addressPart uri
  query <- queryParams ["value", "address", "uint256"] uri
  ($ normalizedUri uri path query) <$> parseAll (ethereumP query) path

moneroUri :: U.URI -> Either String ChainAddress
moneroUri uri = do
  path <- addressPart uri
  query <- queryParams ["tx_amount", "recipient_name", "tx_description"] uri
  ($ normalizedUri uri path query) <$> parseAll (addressP monero >>= (`moneroLink` query)) path

zcashUri :: U.URI -> Either String ChainAddress
zcashUri uri = do
  path <- addressPart uri
  query <- queryParams zip321Keys uri
  ($ normalizedUri uri path query) <$> parseAll (optional (addressP zcashAddress) >>= \a -> zip321Link "ZEC" zcashAddress a query) path

coinUri :: Text -> (ByteString -> Maybe (Maybe Text)) -> U.URI -> Either String ChainAddress
coinUri ticker coinAddress uri = do
  path <- addressPart uri
  query <- queryParams bip21Keys uri
  ($ normalizedUri uri path query) <$> parseAll (addressP coinAddress >>= \a -> coinLink ticker a query) path

solanaUri :: U.URI -> Either String ChainAddress
solanaUri uri = do
  path <- addressPart uri
  query <- queryParams ["amount", "spl-token", "label", "message", "memo"] uri
  ($ normalizedUri uri path query) <$> parseAll (addressP solanaKey >>= (`solanaLink` query)) path

fluxUri :: U.URI -> Either String ChainAddress
fluxUri uri = do
  path <- addressPart uri
  query <- queryParams fluxKeys uri
  ($ normalizedUri uri path query) <$> parseAll (optional (addressP fluxAddress) >>= (`fluxLink` query)) path

zelUri :: U.URI -> Either String ChainAddress
zelUri uri = do
  path <- addressPart uri
  query <- queryParams fluxKeys uri
  ($ normalizedUri uri path query) <$> parseAll (optional (addressP fluxAddress) >>= (`zelLink` query)) path

bip21Keys :: [ByteString]
bip21Keys = ["amount", "label", "message"]

zip321Keys :: [ByteString]
zip321Keys = bip21Keys <> ["address", "memo"]

fluxKeys :: [ByteString]
fluxKeys = zip321Keys <> ["action", "coin", "callback"]

addressPart :: U.URI -> Either String ByteString
addressPart U.URI {uriAuthority, uriPath, uriFragment = Nothing} = case uriAuthority of
  Nothing -> Right uriPath
  Just (U.Authority Nothing (U.Host host) Nothing) | B.null uriPath -> Right host
  _ -> Left "user info, port or path after the address"
addressPart _ = Left "URI fragment"

queryParams :: [ByteString] -> U.URI -> Either String U.Query
queryParams keys U.URI {uriQuery = U.Query q} = do
  query <- traverse (\(k, v) -> (,v) <$> knownKey k) q
  let oneValueKeys = [k | (k, _) <- query, k `elem` keys, k `notElem` ["lightning", "lno"]]
  when (nubOrd oneValueKeys /= oneValueKeys) $ Left "repeated parameter"
  pure $ U.Query query
  where
    knownKey k
      | "req-" `B.isPrefixOf` lowerKey = Left "required parameter"
      | lowerKey `elem` keys = Right lowerKey
      | otherwise = Right k
      where
        lowerKey = B.map toLower k

normalizedUri :: U.URI -> ByteString -> U.Query -> Text
normalizedUri U.URI {uriScheme = U.Scheme s} path query = safeDecodeUtf8 $ U.serializeURIRef' $ U.URI (U.Scheme $ B.map toLower s) Nothing path query Nothing

param :: Parser a -> ByteString -> U.Query -> Parser (Maybe a)
param p key (U.Query q) = traverse (either fail pure . parseAll p) (lookup key q)

params :: Parser a -> ByteString -> U.Query -> Parser [a]
params p key (U.Query q) = traverse (either fail pure . parseAll p) [v | (k, v) <- q, k == key]

textParam :: ByteString -> U.Query -> Parser (Maybe Text)
textParam key query = join <$> param uriTextP key query

chainLink :: ChainCurrency -> NonEmpty Text -> [Maybe Text] -> Parser (Text -> ChainAddress)
chainLink currency addresses@(address :| _) texts
  | any (hasOtherAddress addresses) (catMaybes texts) = fail "other address in label or message"
  | otherwise = pure $ ChainAddress currency address

bitcoinLink :: Maybe Text -> U.Query -> Parser (Text -> ChainAddress)
bitcoinLink address query = do
  instructions <- (<>) <$> params (addressP lightningAddress) "lightning" query <*> params ((,Nothing) <$> addressP offer) "lno" query
  case (address, instructions) of
    (Just a, _) -> bip21Link bitcoin (a :| map fst instructions) [] query
    (Nothing, (a, invoiceAmount) : more) -> bip21Link (lightning . (<|> invoiceAmount)) (a :| map fst more) [] query
    (Nothing, []) -> fail "no address"

bitcoin :: Maybe Text -> ChainCurrency
bitcoin = CYSymbol "₿"

lightning :: Maybe Text -> ChainCurrency
lightning = CYSymbol "ϟ"

coinLink :: Text -> Text -> U.Query -> Parser (Text -> ChainAddress)
coinLink ticker address = bip21Link (CYTicker ticker Nothing) (address :| []) []

bip21Link :: (Maybe Text -> ChainCurrency) -> NonEmpty Text -> [Maybe Text] -> U.Query -> Parser (Text -> ChainAddress)
bip21Link currency addresses texts query = do
  amount <- param (amountP 8) "amount" query
  label <- textParam "label" query
  message <- textParam "message" query
  chainLink (currency amount) addresses (label : message : texts)

lightningLink :: (Text, Maybe Text) -> Parser (Text -> ChainAddress)
lightningLink (address, amount) = chainLink (lightning amount) (address :| []) []

ethereumP :: U.Query -> Parser (Text -> ChainAddress)
ethereumP query = do
  target <- optional (A.string "pay-") *> addressP evm
  chain <- (>>= (`lookup` evmChains)) <$> optional (A.char '@' *> chainIdP)
  link <- transferLink <$ A.string "/transfer" <|> pure valueLink
  link target chain query
  where
    chainIdP = mfilter (inRange (1, toInteger (maxBound :: Int64))) A.decimal

valueLink :: Text -> Maybe ChainInfo -> U.Query -> Parser (Text -> ChainAddress)
valueLink address chain query = do
  value <- param evmIntegerP "value" query
  let currency = maybe (CYUnknown UCChain) (\ChainInfo {chainName, coin} -> CYTicker coin chainName $ decimalText 18 <$> value) chain
  chainLink currency (address :| []) []

transferLink :: Text -> Maybe ChainInfo -> U.Query -> Parser (Text -> ChainAddress)
transferLink token chain query@(U.Query q) = do
  guard $ isNothing $ lookup "value" q
  address <- maybe (fail "no address") pure =<< param (addressP evm) "address" query
  units <- param evmIntegerP "uint256" query
  let currency = case chain of
        Just ChainInfo {chainName, tokens} -> maybe (CYUnknown UCToken) (\ChainToken {ticker, decimals} -> CYTicker ticker chainName $ decimalText decimals <$> units) $ lookup token tokens
        Nothing -> CYUnknown UCChainAndToken
  chainLink currency (address :| [token]) []

moneroLink :: Text -> U.Query -> Parser (Text -> ChainAddress)
moneroLink address query@(U.Query q) = do
  guard $ all (B.notElem ';' . snd) q
  amount <- param (amountP 12) "tx_amount" query
  label <- textParam "recipient_name" query
  message <- textParam "tx_description" query
  chainLink (CYTicker "XMR" Nothing amount) (address :| []) [label, message]

zip321Link :: Text -> (ByteString -> Maybe (Maybe (Text, Bool))) -> Maybe (Text, Bool) -> U.Query -> Parser (Text -> ChainAddress)
zip321Link ticker coinAddress path query@(U.Query q) = do
  guard $ not $ any (B.elem '.' . fst) q
  (address, shielded) <- oneAddress =<< param (addressP coinAddress) "address" query
  memo <- param memoP "memo" query
  guard $ shielded || isNothing memo
  bip21Link (CYTicker ticker Nothing) (address :| []) [join memo] query
  where
    oneAddress addressParam = case (path, addressParam) of
      (Just a, Nothing) -> pure a
      (Nothing, Just a) -> pure a
      _ -> fail "one address required"

fluxLink :: Maybe (Text, Bool) -> U.Query -> Parser (Text -> ChainAddress)
fluxLink path query@(U.Query q) = do
  _ <- param (A.stringCI "pay") "action" query
  guard $ isNothing $ lookup "callback" q
  _ <- param (mfilter (`elem` ["flux", "zelcash", "zel"]) $ B.map toLower <$> A.takeByteString) "coin" query
  zip321Link "FLUX" fluxAddress path query

zelLink :: Maybe (Text, Bool) -> U.Query -> Parser (Text -> ChainAddress)
zelLink path query@(U.Query q) = do
  guard $ isJust path || isJust (lookup "coin" q)
  fluxLink path query

solanaLink :: Text -> U.Query -> Parser (Text -> ChainAddress)
solanaLink address query = do
  mint <- param (addressP solanaKey) "spl-token" query
  currency <- case mint of
    Nothing -> CYTicker "SOL" Nothing <$> amountWith 9
    Just m -> maybe (CYUnknown UCToken <$ amountWith maxBound) (\ChainToken {ticker, decimals} -> CYTicker ticker (Just "Solana") <$> amountWith decimals) $ lookup m solanaTokens
  label <- textParam "label" query
  message <- textParam "message" query
  memo <- textParam "memo" query
  chainLink currency (address :| maybeToList mint) [label, message, memo]
  where
    amountWith places = param (amountP places) "amount" query

addressP :: (ByteString -> Maybe (Maybe a)) -> Parser a
addressP form = maybe (fail "invalid address") pure . join . form =<< A.takeWhile1 isAsciiAlphaNum

bitcoinAddress :: ByteString -> Maybe (Maybe Text)
bitcoinAddress w = segwit "bc" w <|> base58Check ["1", "3"] ["\0", "\5"] w

lightningAddress :: ByteString -> Maybe (Maybe (Text, Maybe Text))
lightningAddress w = invoice w <|> (,Nothing) <$$> lnurl w

zcashAddress :: ByteString -> Maybe (Maybe (Text, Bool))
zcashAddress w = (,False) <$$> transparent w <|> (,True) <$$> (sapling "zs" w <|> unified w)

fluxAddress :: ByteString -> Maybe (Maybe (Text, Bool))
fluxAddress w = (,False) <$$> transparent w <|> (,True) <$$> sapling "za" w

segwit :: ByteString -> ByteString -> Maybe (Maybe Text)
segwit hrp = oneCaseForm [hrp <> "1"] (inRange (14, 90)) (segwitAddress hrp)

transparent :: ByteString -> Maybe (Maybe Text)
transparent = base58Check ["t1", "t3"] ["\x1c\xb8", "\x1c\xbd"]

dogecoin :: ByteString -> Maybe (Maybe Text)
dogecoin = base58Check ["D", "9", "A"] ["\30", "\22"]

base58Check :: [ByteString] -> [ByteString] -> ByteString -> Maybe (Maybe Text)
base58Check prefixes versions = wordForm prefixes (inRange (25, 36)) (base58CheckAddress versions)

invoice :: ByteString -> Maybe (Maybe (Text, Maybe Text))
invoice = oneCaseForm ["lnbc"] (>= 37) invoiceAddress

lnurl :: ByteString -> Maybe (Maybe Text)
lnurl = oneCaseForm ["lnurl1"] (>= 14) lnurlAddress

offer :: ByteString -> Maybe (Maybe Text)
offer = oneCaseForm ["lno1"] (>= 14) offerAddress

monero :: ByteString -> Maybe (Maybe Text)
monero w = wordForm ["4", "8"] (== 95) (moneroAddress ["\18", "\42"]) w <|> wordForm ["4"] (== 106) (moneroAddress ["\19"]) w

sapling :: ByteString -> ByteString -> Maybe (Maybe Text)
sapling hrp = oneCaseForm [hrp <> "1"] (== 78) (bech32Address hrp bech32Const (== 43))

unified :: ByteString -> Maybe (Maybe Text)
unified = oneCaseForm ["u1"] (>= 14) (bech32Address "u" bech32mConst (> 0))

cashAddr :: ByteString -> Maybe (Maybe Text)
cashAddr = oneCaseForm ["q", "p"] (== 42) cashAddress

evm :: ByteString -> Maybe (Maybe Text)
evm w = wordForm ["0x"] (== 42) evmAddress w <* guard (B.all isHexDigit $ B.drop 2 w)

solanaKey :: ByteString -> Maybe (Maybe Text)
solanaKey w = solanaAddress w <$ guard (inRange (32, 44) (B.length w) && B.all (`B.elem` base58Chars) w)

wordForm :: [ByteString] -> (Int -> Bool) -> (ByteString -> a) -> ByteString -> Maybe a
wordForm prefixes validLength validate w = validate w <$ guard (any (`B.isPrefixOf` w) prefixes && validLength (B.length w))

oneCaseForm :: [ByteString] -> (Int -> Bool) -> (ByteString -> a) -> ByteString -> Maybe a
oneCaseForm prefixes validLength validate w = wordForm (prefixes <> map (B.map toUpper) prefixes) validLength validate w <* guard (singleCase w)

addressLike :: ByteString -> Bool
addressLike w = isJust $ void (bareAddress w) <|> void (solanaKey w) <|> void (evm w) <|> void (offer w)

hasOtherAddress :: NonEmpty Text -> Text -> Bool
hasOtherAddress addresses = any otherAddress . T.split (not . isAsciiAlphaNum)
  where
    otherAddress w = addressLike (encodeUtf8 w) && T.toLower w `notElem` fmap T.toLower addresses

hasAddress :: NonEmpty Text -> Text -> Bool
hasAddress addresses t = any ((`T.isInfixOf` T.toLower t) . T.toLower) addresses

data ChainInfo = ChainInfo {chainName :: Maybe Text, coin :: Text, tokens :: [(Text, ChainToken)]}

data ChainToken = ChainToken {ticker :: Text, decimals :: Int}

evmChains :: [(Integer, ChainInfo)]
evmChains =
  [ (1, ChainInfo Nothing "ETH" [usdt "0xdAC17F958D2ee523a2206206994597C13D831ec7" 6, usdc "0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48" 6]),
    (10, ChainInfo (Just "OP Mainnet") "ETH" [usdt "0x94b008aA00579c1307B0EF2c499aD98a8ce58e58" 6, usdc "0x0b2C639c533813f4Aa9D7837CAf62653d097Ff85" 6]),
    (56, ChainInfo (Just "BNB Smart Chain") "BNB" [usdt "0x55d398326f99059fF775485246999027B3197955" 18, usdc "0x8AC76a51cc950d9822D68b83fE1Ad97B32Cd580d" 18]),
    (137, ChainInfo (Just "Polygon") "POL" [usdt "0xc2132D05D31c914a87C6611C10748AEb04B58e8F" 6, usdc "0x3c499c542cEF5E3811e1192ce70d8cC03d5c3359" 6]),
    (8453, ChainInfo (Just "Base") "ETH" [usdt "0xfde4C96c8593536E31F229EA8f37b2ADa2699bb2" 6, usdc "0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913" 6]),
    (42161, ChainInfo (Just "Arbitrum One") "ETH" [usdt "0xFd086bC7CD5C481DCC9C85ebE478A1C0b69FCbb9" 6, usdc "0xaf88d065e77c8cC2239327C5EDb3A432268e5831" 6])
  ]
  where
    usdt contract = (contract,) . ChainToken "USDT"
    usdc contract = (contract,) . ChainToken "USDC"

solanaTokens :: [(Text, ChainToken)]
solanaTokens =
  [ ("Es9vMFrzaCERmJfrF4H2FYD4KCoNkY11McCe8BenwNYB", ChainToken "USDT" 6),
    ("EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v", ChainToken "USDC" 6)
  ]

segwitAddress :: ByteString -> ByteString -> Maybe Text
segwitAddress hrp s = do
  (hrp', residue, values) <- bech32 s
  (version, program5) <- BW.uncons values
  program <- fromBase32 program5
  let size = B.length program
  lowerText s
    <$ guard
      ( hrp' == hrp
          && version <= 16
          && inRange (2, 40) size
          && residue == (if version == 0 then bech32Const else bech32mConst)
          && (version /= 0 || size == 20 || size == 32)
      )

bech32Address :: ByteString -> Word64 -> (Int -> Bool) -> ByteString -> Maybe Text
bech32Address hrp constant validLength s = do
  (hrp', residue, values) <- bech32 s
  bytes <- fromBase32 values
  lowerText s <$ guard (hrp' == hrp && residue == constant && validLength (B.length bytes))

invoiceAddress :: ByteString -> Maybe (Text, Maybe Text)
invoiceAddress s = do
  (hrp, residue, values) <- bech32 s
  invoiceAmount <- eitherToMaybe $ parseAll invoiceAmountP hrp
  (lowerText s, invoiceAmount) <$ guard (residue == bech32Const && B.length values >= 7 + 104)

invoiceAmountP :: Parser (Maybe Text)
invoiceAmountP = A.string "lnbc" *> optional (A.takeWhile1 isDigit >>= btcAmountP)
  where
    btcAmountP digits = (`decimalText` digitsInteger digits) <$> A.option 0 (A.anyChar >>= multiplier)
      where
        multiplier = \case
          'm' -> pure 3
          'u' -> pure 6
          'n' -> pure 9
          'p' | "0" `B.isSuffixOf` digits -> pure 12
          _ -> fail "invoice amount multiplier"

lnurlAddress :: ByteString -> Maybe Text
lnurlAddress s = do
  (hrp, residue, values) <- bech32 s
  guard $ hrp == "lnurl" && residue == bech32Const
  U.URI {uriScheme = U.Scheme scheme, uriAuthority = Just U.Authority {authorityHost = U.Host host}} <- eitherToMaybe . U.parseURI U.laxURIParserOptions =<< fromBase32 values
  lowerText s <$ guard (B.map toLower scheme == "https" || B.map toLower scheme == "http" && ".onion" `B.isSuffixOf` B.map toLower host)

offerAddress :: ByteString -> Maybe Text
offerAddress s = lowerText s <$ guard (B.all (`B.elem` bech32Chars) $ B.drop 4 $ B.map toLower s)

cashAddress :: ByteString -> Maybe Text
cashAddress s = do
  values <- decodeDigits bech32Table $ B.map toLower s
  payload <- fromBase32 $ B.take 34 values
  lowerText s
    <$ guard
      ( polymod 35 cashAddrGenerators (BW.map (.&. 31) "bitcoincash" <> "\0" <> values) == 1
          && B.length payload == 21
          && B.take 1 payload `elem` ["\0", "\8"]
      )

bech32 :: ByteString -> Maybe (ByteString, Word64, ByteString)
bech32 s = do
  hrp <- B.stripSuffix "1" hrpAndSeparator
  values <- decodeDigits bech32Table dataPart
  guard $ B.length values >= 6
  pure (hrp, polymod 25 bech32Generators (expandedHrp hrp <> values), B.take (B.length values - 6) values)
  where
    (hrpAndSeparator, dataPart) = B.breakEnd (== '1') $ B.map toLower s
    expandedHrp hrp = BW.map (`shiftR` 5) hrp <> "\0" <> BW.map (.&. 31) hrp

bech32Chars :: ByteString
bech32Chars = "qpzry9x8gf2tvdw0s3jn54khce6mua7l"

bech32Table :: ByteString
bech32Table = digitTable bech32Chars

bech32Const :: Word64
bech32Const = 1

bech32mConst :: Word64
bech32mConst = 0x2bc830a3

bech32Generators :: VU.Vector Word64
bech32Generators = generatorTable [0x3b6a57b2, 0x26508e6d, 0x1ea119fa, 0x3d4233dd, 0x2a1462b3]

cashAddrGenerators :: VU.Vector Word64
cashAddrGenerators = generatorTable [0x98f2bc8e61, 0x79b76d99e2, 0xf33e5fb3c4, 0xae2eabe2a8, 0x1e4f43e470]

generatorTable :: [Word64] -> VU.Vector Word64
generatorTable generators = VU.generate 32 $ \bits -> foldl' xor 0 [g | (i, g) <- zip [0 ..] generators, testBit bits i]

polymod :: Int -> VU.Vector Word64 -> ByteString -> Word64
polymod top generators = BW.foldl' step 1
  where
    step c v = (c .&. mask) `shiftL` 5 `xor` fromIntegral v `xor` generators VU.! fromIntegral (c `shiftR` top)
    mask = bit top - 1

fromBase32 :: ByteString -> Maybe ByteString
fromBase32 values = BW.pack (reverse bytes) <$ guard (pending < 5 && rest == 0)
  where
    (rest, pending, bytes) = BW.foldl' regroup (0 :: Word64, 0 :: Int, []) values
    regroup (acc, n, out) v
      | n >= 3 = (acc' .&. (bit (n - 3) - 1), n - 3, fromIntegral (acc' `shiftR` (n - 3)) : out)
      | otherwise = (acc', n + 5, out)
      where
        acc' = acc `shiftL` 5 .|. fromIntegral v

base58CheckAddress :: [ByteString] -> ByteString -> Maybe Text
base58CheckAddress versions s = do
  bytes <- base58Decode s
  let (payload, check) = B.splitAt (B.length bytes - 4) bytes
  safeDecodeUtf8 s <$ guard (check == B.take 4 (C.sha256Hash $ C.sha256Hash payload) && any (\v -> B.length payload == B.length v + 20 && v `B.isPrefixOf` payload) versions)

moneroAddress :: [ByteString] -> ByteString -> Maybe Text
moneroAddress networks s = do
  bytes <- mconcat <$> traverse moneroBlock (unfoldr (\b -> B.splitAt 11 b <$ guard (not $ B.null b)) s)
  let (payload, check) = B.splitAt (B.length bytes - 4) bytes
  safeDecodeUtf8 s <$ guard (check == B.take 4 (C.keccak256 payload) && B.take 1 payload `elem` networks)
  where
    moneroBlock block = do
      size <- elemIndex (B.length block) [0, 2, 3, 5, 6, 7, 9, 10, 11]
      n <- base58Integer block
      integerBytes size n <$ guard (n < 256 ^ size)

solanaAddress :: ByteString -> Maybe Text
solanaAddress s = safeDecodeUtf8 s <$ guard ((B.length <$> base58Decode s) == Just 32)

evmAddress :: ByteString -> Maybe Text
evmAddress s = safeDecodeUtf8 . strEncode <$> eitherToMaybe (strDecode s :: Either String Address)

base58Decode :: ByteString -> Maybe ByteString
base58Decode s = (\n -> B.replicate (B.length $ B.takeWhile (== '1') s) '\0' <> integerBytes (byteLength n) n) <$> base58Integer s
  where
    byteLength = length . takeWhile (> 0) . iterate (`shiftR` 8)

base58Integer :: ByteString -> Maybe Integer
base58Integer = fmap (BW.foldl' (\n d -> n * 58 + toInteger d) 0) . decodeDigits base58Table

base58Chars :: ByteString
base58Chars = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz"

base58Table :: ByteString
base58Table = digitTable base58Chars

digitTable :: ByteString -> ByteString
digitTable chars = BW.pack [maybe 255 fromIntegral (B.elemIndex (chr i) chars) | i <- [0 .. 255]]

decodeDigits :: ByteString -> ByteString -> Maybe ByteString
decodeDigits table s = values <$ guard (BW.notElem 255 values)
  where
    values = BW.map (BW.index table . fromIntegral) s

integerBytes :: Int -> Integer -> ByteString
integerBytes size n = BW.pack [fromInteger $ n `shiftR` (8 * i) .&. 255 | i <- [size - 1, size - 2 .. 0]]

amountP :: Int -> Parser Text
amountP places = safeDecodeUtf8 . fst <$> A.match (A.takeWhile1 isDigit *> optional (A.char '.' *> mfilter ((<= places) . B.length) (A.takeWhile1 isDigit)))

evmIntegerP :: Parser Integer
evmIntegerP = do
  (digits, places) <- mfilter (inRange (1, 78) . B.length . fst) $ (\whole fraction -> (whole <> fraction, B.length fraction)) <$> A.takeWhile isDigit <*> A.option "" (A.char '.' *> A.takeWhile1 isDigit)
  power <- A.option 0 $ A.satisfy (\c -> c == 'e' || c == 'E') *> (fromInteger . digitsInteger <$> mfilter ((<= 2) . B.length) (A.takeWhile1 isDigit))
  let (n, remainder) = (digitsInteger digits * 10 ^ max 0 (power - places)) `quotRem` (10 ^ max 0 (places - power))
  n <$ guard (remainder == 0 && n < 2 ^ (256 :: Int))

uriTextP :: Parser (Maybe Text)
uriTextP = (fmap nonEmptyText . first show . decodeUtf8') <$?> A.takeByteString

memoP :: Parser (Maybe Text)
memoP = (nonEmptyText <=< eitherToMaybe . decodeUtf8') <$> mfilter ((<= 512) . B.length) (B64U.decodeUnpadded <$?> A.takeByteString)

decimalText :: Int -> Integer -> Text
decimalText places n = case T.dropWhileEnd (== '0') $ T.justifyRight places '0' $ tshow fraction of
  "" -> tshow whole
  digits -> tshow whole <> "." <> digits
  where
    (whole, fraction) = n `quotRem` (10 ^ places)

digitsInteger :: ByteString -> Integer
digitsInteger = B.foldl' (\n c -> n * 10 + toInteger (digitToInt c)) 0

nonEmptyText :: Text -> Maybe Text
nonEmptyText = mfilter (not . T.null) . Just

singleCase :: ByteString -> Bool
singleCase s = not (B.any isUpper s && B.any isLower s)

lowerText :: ByteString -> Text
lowerText = safeDecodeUtf8 . B.map toLower

isAsciiAlphaNum :: Char -> Bool
isAsciiAlphaNum c = isAscii c && isAlphaNum c

$(JQ.deriveJSON (enumJSON $ dropPrefix "UC") ''UnknownCurrency)

$(JQ.deriveJSON (sumTypeJSON $ dropPrefix "CY") ''ChainCurrency)

$(JQ.deriveJSON defaultJSON ''ChainAddress)
