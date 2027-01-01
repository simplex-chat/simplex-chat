{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Bots.StoreService.NamesSignatureTests (namesSignatureTests) where

import Bots.StoreService.WebTests (lengthOf)
import ChatTests.Utils (writeFixture)
import Control.Monad (forM, forM_)
import Crypto.Error (eitherCryptoError)
import qualified Crypto.PubKey.Ed25519 as Ed25519
import Data.Aeson ((.=))
import qualified Data.Aeson as J
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Either (isLeft)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1, encodeUtf8)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word64)
import Simplex.Chat.Badges.Code (nameLengthInt)
import Simplex.Messaging.Crypto (keccak256, sha256Hash)
import qualified Simplex.Messaging.Crypto as C
import Simplex.Messaging.Crypto.Secp256k1 (RecoverableSignature (..))
import Simplex.Messaging.Encoding (EncList (..), smpEncodeBytes)
import Simplex.Messaging.Encoding.String (StrEncoding (..), TextEncoding (..), strEncodeBytes)
import Simplex.Messaging.Eth.Address (Address, recoverAddress)
import Simplex.Messaging.SimplexName (LabelHash (..), SimplexTLD (..), labelHash)
import Simplex.Messaging.SystemTime (RoundedSystemTime (..), SystemSeconds)
import StoreService.Names.Abi (AbiError (..), AbiValue (..), abiBytes, abiTuple, decodeAddress, decodeBool, decodeBytes, decodeBytes32, decodeLabels, decodeString, decodeUint256, uint256)
import StoreService.Names.Chain (Hex32 (..))
import StoreService.Names.Phases (RegistrationId (..))
import StoreService.Names.Registration
import StoreService.Names.Signatures (RequestKeyBinding)
import StoreService.Names.Signatures hiding (RequestKeyBinding (..))
import Test.Hspec

namesSignatureTests :: Spec
namesSignatureTests = describe "StoreService names: signatures" $ do
  -- expected values are viem 2.57.5's for the fixtures below, the webapp's wallet (BIP-39 entropy 6f2d1c9a4b7e3f80d15a2c6e9b04f7a3, account 0)
  -- and the SimplexSponsor, SimplexController, SimplexResolver and SimplexPriceOracle ABIs of ens-contracts PR #36 at 23892cc,
  -- with RegisterName of ens-contracts PR #51, merged as ebf7698
  describe "EIP-712" $ do
    it "commits to a registration with one contact link" $
      makeCommitment dynamis `shouldBe` commitment
    it "hashes the RegisterName type as the sponsor's REGISTER_TYPEHASH" $
      keccak256 registerNameType `shouldBe` hx "0x799a78e785584cefb5f76cae6faf2327553af45ef5da9491d690f7d4b851e444"
    it "hashes RegisterName" $
      registerIntentDigest (sponsorDomain chainId sponsor) dynamis maxDisputeDays 0 (RoundedSystemTime 1800000000) `shouldBe` hx "0x6e2dce655c34df0e1009fa20673a51c5fb81347127b850fab6db9813dba5429c"
    it "commits to a registration with its records cleared first, and hashes its RegisterName" $ do
      makeCommitment cleared `shouldBe` h32 "0x43de2796e55e38b630e658cab21d2daefd6608112fdca59f0836a01a9761ad8b"
      registerIntentDigest (sponsorDomain chainId sponsor) cleared maxDisputeDays 0 (RoundedSystemTime 1800000000) `shouldBe` hx "0x73100e644ffdaf81edcd87bbf712b0f9ecef1aad03ba34bcac6414c5fed2114e"
    it "hashes SetText" $
      setTextDigest (resolverDomain chainId resolver) (namehash TLDSimplex "dynamis") LKContact "https://x" 3 (RoundedSystemTime 99) `shouldBe` hx "0xa62d4320889eed3713462d725dc298cd96885572b8e6b424e93a205a96b96fb5"
  describe "EIP-191 messages" $ do
    -- the contract's Appendix C, which the webapp computed with viem; the page's tests read them from the recorded vectors
    forM_ messageVectors $ \(what, _, _, built, text, digest, signature) -> it ("signs " <> what) $ testMessage built text digest signature
    it "records the vectors the names page's tests read" testVectorsFixture
  describe "request keys" $
    it "checks the page's bindings and signed request, and records them for the names page's tests" testRequestVectors
  describe "signature format" $ do
    it "refuses a high s, though recovery accepts it" testHighS
    it "refuses v other than 27 or 28" $
      forM_ ["00", "01", "1d"] $ \v -> parseSignature (T.dropEnd 2 orderSignature <> v) `shouldBe` Left "Failed reading: Failed reading: signature: v is not 27 or 28"
    it "refuses uppercase hex, no 0x and a wrong length" $ do
      let badForm = Left "Failed reading: signature: expected 0x and 130 lowercase hex digits"
      parseSignature ("0x" <> T.toUpper (T.drop 2 orderSignature)) `shouldBe` badForm
      parseSignature (T.drop 2 orderSignature) `shouldSatisfy` isLeft
      parseSignature (T.dropEnd 2 orderSignature) `shouldBe` badForm
      parseSignature (orderSignature <> "00") `shouldBe` badForm
  describe "addresses" $ do
    it "accepts the EIP-55 form in orders" $
      parseChecksumAddress ownerText `shouldBe` Right owner
    it "refuses a letter in the wrong case and one-case hex in orders" $ do
      parseChecksumAddress "0x014F9c09CcEeDEF1B713110d04D3a07d5B5D9b73" `shouldBe` Left ADChecksum
      parseChecksumAddress ownerLower `shouldBe` Left ADChecksum
      parseChecksumAddress ownerUpper `shouldBe` Left ADChecksum
    it "accepts any case in find" $
      forM_ [ownerText, ownerLower, ownerUpper, "0x014F9c09CcEeDEF1B713110d04D3a07d5B5D9b73"] $ \a ->
        parseAnyCaseAddress a `shouldBe` Right owner
    it "refuses what is not an address" $
      forM_ ["014f9c09cceedef1b713110d04d3a07d5b5d9b73", "0X014f9c09cceedef1b713110d04d3a07d5b5d9b73", T.dropEnd 1 ownerLower, ownerLower <> "0", "0x014f9c09cceedef1b713110d04d3a07d5b5d9b7g"] $ \a -> do
        parseAnyCaseAddress a `shouldBe` Left ADFormat
        parseChecksumAddress a `shouldBe` Left ADFormat
  describe "ABI return data" $ do
    it "decodes each type as viem encodes it" $ do
      decodeUint256 (hx "00000000000000000000000000000000000000018ee90ff6c373e0ee4e3f0ad2") `shouldBe` Right 123456789012345678901234567890
      decodeAddress (hx "000000000000000000000000014f9c09cceedef1b713110d04d3a07d5b5d9b73") `shouldBe` Right owner
      decodeBool (hx "0000000000000000000000000000000000000000000000000000000000000001") `shouldBe` Right True
      decodeBool (B.replicate 32 0) `shouldBe` Right False
      decodeBytes32 (hx "833cc73a7eae1ddee67ec8845ec3d39799406c7bc87fab7c504a7e0ab5cb89bb") `shouldBe` Right node
      decodeString retString `shouldBe` Right "https://smp8.simplex.im/a#contact"
      decodeString (hx "00000000000000000000000000000000000000000000000000000000000000200000000000000000000000000000000000000000000000000000000000000000") `shouldBe` Right ""
      decodeBytes (hx "0000000000000000000000000000000000000000000000000000000000000020000000000000000000000000000000000000000000000000000000000000010410f13a8c833cc73a7eae1ddee67ec8845ec3d39799406c7bc87fab7c504a7e0ab5cb89bb000000000000000000000000000000000000000000000000000000000000006000000000000000000000000000000000000000000000000000000000000000a0000000000000000000000000000000000000000000000000000000000000000f73696d706c65782e636f6e746163740000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000002168747470733a2f2f736d70382e73696d706c65782e696d2f6123636f6e746163740000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000") `shouldBe` Right (hx "10f13a8c833cc73a7eae1ddee67ec8845ec3d39799406c7bc87fab7c504a7e0ab5cb89bb000000000000000000000000000000000000000000000000000000000000006000000000000000000000000000000000000000000000000000000000000000a0000000000000000000000000000000000000000000000000000000000000000f73696d706c65782e636f6e746163740000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000002168747470733a2f2f736d70382e73696d706c65782e696d2f6123636f6e7461637400000000000000000000000000000000000000000000000000000000000000")
    it "refuses data that does not hold the type" $ do
      decodeUint256 (B.replicate 31 0) `shouldBe` Left AEShort
      decodeAddress (B.singleton 1 <> B.drop 1 (hx "000000000000000000000000014f9c09cceedef1b713110d04d3a07d5b5d9b73")) `shouldBe` Left AENotAddress
      decodeBool (uint256 (2 :: Int)) `shouldBe` Left AENotBool
      decodeString (uint256 (4096 :: Int) <> B.drop 32 retString) `shouldBe` Left AEOffset
      decodeString (B.take 80 retString) `shouldBe` Left AEShort
      decodeString (abiTuple [Dynamic $ abiBytes "\xff"]) `shouldBe` Left AENotUtf8
    it "pairs the bytes32[] and string[] of a subname registrar's children, as viem encodes them, and refuses arrays of different lengths" $ do
      decodeLabels (hx "000000000000000000000000000000000000000000000000000000000000004000000000000000000000000000000000000000000000000000000000000000a0000000000000000000000000000000000000000000000000000000000000000295b5b9fbb0d3def5b5033d13f74f6c14f8a5b404b26a9082bbaffd77a3a90ea69513447e2d376aacd434727887590dd448cda8f2d30c4ace903d31fe209f8ad8000000000000000000000000000000000000000000000000000000000000000200000000000000000000000000000000000000000000000000000000000000400000000000000000000000000000000000000000000000000000000000000080000000000000000000000000000000000000000000000000000000000000000473686f70000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000005636166c3a9000000000000000000000000000000000000000000000000000000")
        `shouldBe` Right [(hx "95b5b9fbb0d3def5b5033d13f74f6c14f8a5b404b26a9082bbaffd77a3a90ea6", "shop"), (hx "9513447e2d376aacd434727887590dd448cda8f2d30c4ace903d31fe209f8ad8", "café")]
      decodeLabels (abiTuple [Dynamic (uint256 (0 :: Int)), Dynamic (uint256 (0 :: Int))]) `shouldBe` Right []
      decodeLabels (hx "00000000000000000000000000000000000000000000000000000000000000400000000000000000000000000000000000000000000000000000000000000080000000000000000000000000000000000000000000000000000000000000000195b5b9fbb0d3def5b5033d13f74f6c14f8a5b404b26a9082bbaffd77a3a90ea6000000000000000000000000000000000000000000000000000000000000000200000000000000000000000000000000000000000000000000000000000000400000000000000000000000000000000000000000000000000000000000000080000000000000000000000000000000000000000000000000000000000000000473686f70000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000005636166c3a9000000000000000000000000000000000000000000000000000000")
        `shouldBe` Left AEOffset

testMessage :: ByteString -> ByteString -> Text -> Text -> IO ()
testMessage msg expected digest signature = do
  msg `shouldBe` expected
  personalDigest msg `shouldBe` hx digest
  sig <- either (fail . show) pure $ parseSignature signature
  recoverAddress sig (personalDigest msg) `shouldReturn` Right owner

messageVectors :: [(String, Text, Maybe OrderFields, ByteString, ByteString, Text, Text)]
messageVectors =
  [ ( "an order with the general terms' hash",
      "order",
      Just termsOrder,
      orderMessage termsOrder termsTimestamp,
      "simplex.domains order 0xbcc46b7948ff6be55bc3ff4db5bc4be16638f29e818a89244dae11caaed7c9c6 11 69292800 0x5e62a4cb7da596cb38169a6a552b5f69db2acee279b53be6693a78e03c3dfaa5 0x22709445157a2a1f7cb7e284e3ccf6c7ebc3b4d857002af452853c4a65907fe2 67b989cccc7ae150142daa4029304c7b7e78ab0a4ccebeba2ec1ef8a30f8147e 1792828800",
      "0x2687afde089cba36f420243154bfdd22fe44e8f07c8cfee652bd61cd6d9271fe",
      "0x9fb22e344357679a4deffdd3d75d6bfb6be860e4d2d307661445812dc4e134c051b726fc8ae16aaf4df17c615b2eeac4e10953524691b186bff2e6b68268d0b31b"
    ),
    ( "an order with the community terms' hash",
      "order",
      Just communityOrder,
      orderMessage communityOrder termsTimestamp,
      "simplex.domains order 0xbcc46b7948ff6be55bc3ff4db5bc4be16638f29e818a89244dae11caaed7c9c6 11 69292800 0x5e62a4cb7da596cb38169a6a552b5f69db2acee279b53be6693a78e03c3dfaa5 0x22709445157a2a1f7cb7e284e3ccf6c7ebc3b4d857002af452853c4a65907fe2 community/bbc52157d9b12f23af62ae8a7eacf2ea11e7db311fa2ed5bd48ea9ba01f77c4d 1792828800",
      "0x456ec129e7612ef629f004f3beaf82a58ebf01d59cc7c4e2616e01a72ca01c65",
      "0x11ade94c79f14bdfde60b23f60f217206b7fd6b29504a2e3020eaef5dabbf24c39330b92099ce6564c36c0a2e484c91a5a9cfa341285a05a169bafbb1dfd1cb01c"
    ),
    ( "find with the owner in lowercase",
      "find",
      Nothing,
      findMessage owner timestamp,
      "simplex.domains find 0x014f9c09cceedef1b713110d04d3a07d5b5d9b73 1792574100",
      "0x08a989fbf0457984c062b44d7237be9c7948f2cf23d48410609777a09b515646",
      "0xfa0908260c3f21c8e47bd37e2c3cf3bd6bc62966591ab1a2c4e31695646548f47d2e79b34413be27b4b07330682de642f48a8f5e641449d7d79728eeb4ab14da1c"
    ),
    ( "a name selected for an order with the general terms' hash",
      "name",
      Just termsOrder,
      selectionMessage registrationId termsOrder termsTimestamp,
      "simplex.domains name t2Jk8RmQ4vXw9NcP3yLb6g 0xbcc46b7948ff6be55bc3ff4db5bc4be16638f29e818a89244dae11caaed7c9c6 11 69292800 0x5e62a4cb7da596cb38169a6a552b5f69db2acee279b53be6693a78e03c3dfaa5 0x22709445157a2a1f7cb7e284e3ccf6c7ebc3b4d857002af452853c4a65907fe2 67b989cccc7ae150142daa4029304c7b7e78ab0a4ccebeba2ec1ef8a30f8147e 1792828800",
      "0x9545b17da4a1fcc96d66f53b8358629c5987ec2a67d16e44f4e0a298194dc0e9",
      "0xa1ae312f7178440aaf5a04789d7ed388af7215624b214ea7aa98d43209f0c98e10b64a1c553053e88c3ecd6d21769d34ff9b6a3485e04e2d23bd4b0faabb1dc01c"
    ),
    ( "a name selected for an order with the community terms' hash",
      "name",
      Just communityOrder,
      selectionMessage registrationId communityOrder termsTimestamp,
      "simplex.domains name t2Jk8RmQ4vXw9NcP3yLb6g 0xbcc46b7948ff6be55bc3ff4db5bc4be16638f29e818a89244dae11caaed7c9c6 11 69292800 0x5e62a4cb7da596cb38169a6a552b5f69db2acee279b53be6693a78e03c3dfaa5 0x22709445157a2a1f7cb7e284e3ccf6c7ebc3b4d857002af452853c4a65907fe2 community/bbc52157d9b12f23af62ae8a7eacf2ea11e7db311fa2ed5bd48ea9ba01f77c4d 1792828800",
      "0x5a798c69de346efc5ede90d1b4ff30854ab0eb326539ba9b60eddea1ab08005f",
      "0xdd8794dd1c65c8e11955127408e44cd63cfc8d4b7050d5fee05b65d5abfb8a3b62f6648c2a337183adc822d129b2aba3030c8812cf87b7e969c690fb160a805f1c"
    )
  ]

testVectorsFixture :: IO ()
testVectorsFixture =
  writeFixture "store-service/rest-api/vectors-signatures" $
    J.object
      [ "owner" .= ownerText,
        "order"
          .= J.object
            [ "label" .= ("alicebakery" :: Text),
              "labelHash" .= Hex32 lh,
              "length" .= nameLengthInt (ofLength termsOrder),
              "duration" .= ofDuration termsOrder,
              "commitment" .= ofCommitment termsOrder,
              "sealed" .= ofSealed termsOrder,
              "sealedHash" .= Hex32 (sha256Hash $ encodeUtf8 $ ofSealed termsOrder),
              "resolver" .= resolver,
              "registrationId" .= ("t2Jk8RmQ4vXw9NcP3yLb6g" :: Text),
              "timestamp" .= termsTimestamp
            ],
        "findTimestamp" .= timestamp,
        "messages"
          .= [ J.object ["kind" .= kind, "terms" .= (textEncode . ofAgreedTerms <$> fields), "text" .= decodeLatin1 text, "digest" .= digest, "signature" .= signature]
               | (_, kind, fields, _, text, digest, signature) <- messageVectors
             ],
        "registerName" .= registerNameVector dynamis maxDisputeDays,
        "registerNameCode" .= registerNameVector dynamis codeDisputeDays,
        "registerNameCleared" .= registerNameVector cleared maxDisputeDays,
        "setText"
          .= J.object
            [ "chainId" .= chainId,
              "resolver" .= resolver,
              "label" .= ("dynamis" :: Text),
              "key" .= textEncode LKContact,
              "value" .= ("https://x" :: Text),
              "nonce" .= (3 :: Int),
              "deadline" .= (99 :: Int),
              "digest" .= Hex32 (setTextDigest (resolverDomain chainId resolver) (namehash TLDSimplex "dynamis") LKContact "https://x" 3 (RoundedSystemTime 99))
            ]
      ]
  where
    LabelHash lh = ofLabelHash termsOrder
    registerNameVector r days =
      J.object
        [ "chainId" .= chainId,
          "sponsor" .= sponsor,
          "label" .= rLabel r,
          "owner" .= rOwner r,
          "duration" .= rDuration r,
          "secret" .= rSecret r,
          "resolver" .= rResolver r,
          "contact" .= rContactLink r,
          "channel" .= rChannelLink r,
          "commitment" .= makeCommitment r,
          "disputeDays" .= days,
          "nonce" .= (0 :: Int),
          "deadline" .= (1800000000 :: Word64),
          "digest" .= Hex32 (registerIntentDigest (sponsorDomain chainId sponsor) r days 0 (RoundedSystemTime 1800000000))
        ]

testRequestVectors :: IO ()
testRequestVectors = do
  sk <- either (fail . show) pure $ eitherCryptoError $ Ed25519.secretKey $ B.replicate 32 0x22
  let pk = C.PrivateKeyEd25519 sk
      key = C.publicKey pk
      now = posixSecondsToUTCTime $ fromIntegral timestamp
  bindings <- forM bindingVectors $ \(scope, fields, digest, signature, text) -> do
    smpEncodeBytes (owner, key, EncList scope, roundedSeconds bindingExpires) `shouldBe` hx fields
    personalDigest ("SimpleX names binding" <> hx fields) `shouldBe` hx digest
    binding <- either fail pure (strDecode $ encodeUtf8 text :: Either String RequestKeyBinding)
    smpEncodeBytes binding `shouldBe` hx fields <> hx signature
    decodeLatin1 (strEncodeBytes binding) `shouldBe` text
    checkBinding now NCTFind binding `shouldReturn` Right owner
    pure $ J.object ["scope" .= map textEncode scope, "fields" .= fields, "digest" .= digest, "signature" .= signature, "text" .= text]
  forM_ (drop 1 bindingVectors) $ \(_, _, _, _, text) ->
    either fail (checkBinding now NCTCancel) (strDecode $ encodeUtf8 text) `shouldReturn` Left "the binding's scope excludes the command"
  requestMessage requestSession "/api/names" (encodeUtf8 requestBody) `shouldBe` hx requestSigned
  let signature = C.sign' pk $ hx requestSigned
  decodeLatin1 (strEncodeBytes signature) `shouldBe` requestSignature
  C.verify' key signature (hx requestSigned) `shouldBe` True
  writeFixture "store-service/rest-api/vectors-requests" $
    J.object
      [ "owner" .= ownerText,
        "requestKey" .= ("0x" <> T.replicate 32 "22"),
        "expires" .= roundedSeconds bindingExpires,
        "bindings" .= bindings,
        "request"
          .= J.object
            [ "session" .= decodeLatin1 (strEncodeBytes requestSession),
              "path" .= ("/api/names" :: Text),
              "body" .= requestBody,
              "signed" .= requestSigned,
              "signature" .= requestSignature
            ]
      ]

bindingVectors :: [([NameCommandTag], Text, Text, Text, Text)]
bindingVectors =
  [ ( [],
      "0x014f9c09cceedef1b713110d04d3a07d5b5d9b732c302a300506032b6570032100a09aa5f47a6759802ff955f8dc2d2a14a5c99d23be97f864127ff9383455a4f000000000006ad890a4",
      "0x8ed94b6a933e89a2db5c2d597f16c4a4a16d54f331e2bd43c9c6c5b9bc30c016",
      "0x899ef42b42bb6ce436ce8c3995c4b01ec8b825a36faf7f1c8301583754fce46c150ae9b35939875e72d069be94ef9c1783cb09a50056f2f0ea7a7ab83dadccc11b",
      "AU-cCczu3vG3ExENBNOgfVtdm3MsMCowBQYDK2VwAyEAoJql9HpnWYAv-VX43C0qFKXJnSO-l_hkEn_5ODRVpPAAAAAAAGrYkKSJnvQrQrts5DbOjDmVxLAeyLglo2-vfxyDAVg3VPzkbBUK6bNZOYdectBpvpTvnBeDywmlAFby8Op6erg9rczBGw=="
    ),
    ( [NCTOrder, NCTFind],
      "0x014f9c09cceedef1b713110d04d3a07d5b5d9b732c302a300506032b6570032100a09aa5f47a6759802ff955f8dc2d2a14a5c99d23be97f864127ff9383455a4f002056f726465720466696e64000000006ad890a4",
      "0xd82a1b2671c982c5aa04cfb66c83e11d06e82f36889dec99132fa048d796f232",
      "0x83367c9b448c4f79f10baaf04f954a1f7c0ce55197e3e2e929dfa17f427aef8557efed55179d542eb3d77ec62c2c7f920188857ee202c291be0bf7125477be471b",
      "AU-cCczu3vG3ExENBNOgfVtdm3MsMCowBQYDK2VwAyEAoJql9HpnWYAv-VX43C0qFKXJnSO-l_hkEn_5ODRVpPACBW9yZGVyBGZpbmQAAAAAatiQpIM2fJtEjE958Quq8E-VSh98DOVRl-Pi6SnfoX9Ceu-FV-_tVRedVC6z137GLCx_kgGIhX7iAsKRvgv3ElR3vkcb"
    )
  ]

bindingExpires :: SystemSeconds
bindingExpires = RoundedSystemTime 1792577700

requestSession :: ByteString
requestSession = B.replicate 32 0x33

requestBody :: Text
requestBody = "{\"binding\":\"AU-cCczu3vG3ExENBNOgfVtdm3MsMCowBQYDK2VwAyEAoJql9HpnWYAv-VX43C0qFKXJnSO-l_hkEn_5ODRVpPAAAAAAAGrYkKSJnvQrQrts5DbOjDmVxLAeyLglo2-vfxyDAVg3VPzkbBUK6bNZOYdectBpvpTvnBeDywmlAFby8Op6erg9rczBGw==\",\"command\":{\"type\":\"find\"}}"

requestSigned :: Text
requestSigned = "0x53696d706c6558206e616d6573207265717565737420333333333333333333333333333333333333333333333333333333333333333304504f53540a2f6170692f6e616d657300e47b2262696e64696e67223a2241552d6343637a75337647334578454e424e4f67665674646d334d734d436f77425159444b325677417945416f4a716c3948706e575941762d56583433433071464b584a6e534f2d6c5f686b456e5f354f4452567050414141414141414772596b4b534a6e765172517274733544624f6a446d56784c4165794c676c6f322d76667879444156673356507a6b6242554b36624e5a4f59646563744270767054766e42654479776d6c41466279384f70366572673972637a4247773d3d222c22636f6d6d616e64223a7b2274797065223a2266696e64227d7d"

requestSignature :: Text
requestSignature = "6uxA2f7x7jJ-W6BLRGoEjWMabPJdEz0ZgeZvfRVuXx6NlF87Ek6Bf4UXDaPVc3H7vs8cnqPTLjAMZHz4__bVCw=="

testHighS :: IO ()
testHighS = do
  parseSignature highS `shouldBe` Left "Failed reading: signature: s is not in the lower half of the group order"
  let (rsR, (rsS, v)) = B.splitAt 32 <$> B.splitAt 32 (hx highS)
  recoverAddress RecoverableSignature {rsR, rsS, rsRecId = B.head v - 27} (personalDigest $ orderMessage termsOrder termsTimestamp)
    `shouldReturn` Right owner
  where
    -- the order vector's signature with s replaced by n - s and v flipped
    highS = "0x9fb22e344357679a4deffdd3d75d6bfb6be860e4d2d307661445812dc4e134c0ae48d903751e9550b20e839ea4d11539d9a5899468b6eeb4ffdf77d64dcd708e1c"

-- fixtures

dynamis :: Registration
dynamis =
  Registration
    { rLabel = "dynamis",
      rTLD = TLDSimplex,
      rOwner = owner,
      rDuration = duration,
      rSecret = Hex32 $ B.replicate 32 0x11,
      rResolver = resolver,
      rClearRecords = False,
      rContactLink = Just "https://smp8.simplex.im/a#contact",
      rChannelLink = Nothing
    }

cleared :: Registration
cleared = dynamis {rClearRecords = True}

-- Appendix C's derived inputs: alicebakery with no links, its commitment as the webapp builds it, and a new seal under the fixture seed and a zero IV
termsOrder :: OrderFields
termsOrder =
  OrderFields
    { ofLabelHash = labelHash "alicebakery",
      ofLength = lengthOf 11,
      ofDuration = 69292800,
      ofCommitment = h32 "0x5e62a4cb7da596cb38169a6a552b5f69db2acee279b53be6693a78e03c3dfaa5",
      ofSealed = "AAAAAAAAAAAAAAAACWgxqMk-UKfpra_Zh6vc4KNBR6SX1WYpGb4COoWCCbM0bisYCH14WLzghp8hqi_-KyXSi4qf_DAdP_M4bFetD0s",
      ofAgreedTerms = AgreedTerms {communityName = False, termsHash = h32 "0x67b989cccc7ae150142daa4029304c7b7e78ab0a4ccebeba2ec1ef8a30f8147e"}
    }

communityOrder :: OrderFields
communityOrder = termsOrder {ofAgreedTerms = AgreedTerms {communityName = True, termsHash = h32 "0xbbc52157d9b12f23af62ae8a7eacf2ea11e7db311fa2ed5bd48ea9ba01f77c4d"}}

commitment :: Commitment
commitment = h32 "0x9cf04ddef2eedfb02e6e7ba58f879c0636c584b6acc67ffe9f97a06bfb016ac1"

node :: ByteString
node = hx "0x833cc73a7eae1ddee67ec8845ec3d39799406c7bc87fab7c504a7e0ab5cb89bb"

-- 21 October 2026 09:15 UTC
timestamp :: Word64
timestamp = 1792574100

-- 24 October 2026 08:00 UTC
termsTimestamp :: Word64
termsTimestamp = 1792828800

-- 2 years of 365 days and the free days until 1 January 2027
duration :: Word64
duration = 69259500

registrationId :: RegistrationId
registrationId = RegistrationId "t2Jk8RmQ4vXw9NcP3yLb6g"

orderSignature :: Text
orderSignature = "0x9fb22e344357679a4deffdd3d75d6bfb6be860e4d2d307661445812dc4e134c051b726fc8ae16aaf4df17c615b2eeac4e10953524691b186bff2e6b68268d0b31b"

retString :: ByteString
retString = hx "0000000000000000000000000000000000000000000000000000000000000020000000000000000000000000000000000000000000000000000000000000002168747470733a2f2f736d70382e73696d706c65782e696d2f6123636f6e7461637400000000000000000000000000000000000000000000000000000000000000"

owner :: Address
owner = either error id $ strDecode $ encodeUtf8 ownerText

ownerText, ownerLower, ownerUpper :: Text
ownerText = "0x014f9c09CcEeDEF1B713110d04D3a07d5B5D9b73"
ownerLower = T.toLower ownerText
ownerUpper = "0x" <> T.toUpper (T.drop 2 ownerText)

sponsor, resolver :: Address
sponsor = either error id $ strDecode "0x9a676e781a523b5d0c0e43731313a708cb607508"
resolver = either error id $ strDecode "0x2279b7a0a67db372996a5fab50d91eaa73d2ebe6"

chainId :: Word64
chainId = 31337

hx :: Text -> ByteString
hx t = either error id $ convertFromBase Base16 $ encodeUtf8 $ fromMaybe t $ T.stripPrefix "0x" t

h32 :: Text -> Hex32
h32 = either error id . strDecode . encodeUtf8
