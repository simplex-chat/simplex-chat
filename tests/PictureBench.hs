{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Codec.Picture (DynamicImage, Image (..), Pixel8, PixelCMYK8, PixelRGB8 (..), PixelRGBA8 (..), generateImage)
import Codec.Picture.JPEGTurbo (encodeRGB)
import Codec.Picture.Jpg (encodeDirectJpegAtQualityWithMetadata, encodeJpegAtQuality)
import Codec.Picture.Png (encodePng)
import Codec.Picture.Types (convertImage)
import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, replicateM, replicateM_, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Bits (shiftR, xor, (.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Base64.Lazy as LB64
import qualified Data.ByteString.Lazy as LB
import Data.List (intercalate, sort)
import qualified Data.Vector.Storable as VS
import qualified Data.Vector.Storable.Mutable as VSM
import Foreign (Ptr, Word8, allocaArray, allocaBytes, free, nullPtr, peekArray, peekByteOff)
import Foreign.C (CInt (..), CLong, withCString)
import GHC.Clock (getMonotonicTime)
import Simplex.Chat.Image (ColourProfile, decodeResizable, imageFormat, resizeImage, resizeImageDataUri)
import Simplex.Chat.Mobile.File (cChatImageClose, cChatImageNextFrame, cChatImageOpen, cChatPrepareImage)
import Simplex.Chat.Picture (Failure, ImageHeader (ImageHeader), Input (..), Limits, PixelFormat (..), PrepareFormat (..), PrepareOutput (..), closeFrames, displayBox, framesSize, nextFrame, open, openHeader, pickedLimits, prepare, prepareOne, previewLimits)
import System.Exit (exitFailure)
import System.Directory (createDirectoryIfMissing, getFileSize, getTemporaryDirectory, listDirectory)
import System.Environment (getArgs, getExecutablePath)
import System.FilePath (takeBaseName, (</>))
import System.Info (arch, os)
import System.Process (readProcess)
import Text.Printf (printf)

foreign import ccall unsafe "getrusage" c_getrusage :: CInt -> Ptr Word8 -> IO CInt

data Workload = Workload {picture :: String, file :: FilePath}

main :: IO ()
main =
  getArgs >>= \case
    ["--memory", variant, path] -> peakAfter variant path >>= print
    ["--quality", corpus, out] -> quality corpus out
    ["--previews", corpus, report] -> previews corpus report
    [report] -> benchmark report
    _ -> benchmark "picture-bench.md"

benchmark :: FilePath -> IO ()
benchmark report = do
  dir <- (</> "picture-bench") <$> getTemporaryDirectory
  createDirectoryIfMissing True dir
  workloads <- generated dir
  base <- childPeak "none" ""
  rows <- forM workloads $ \w@Workload {file} -> do
    replicateM_ warmups $ masterSend file >> branchSend file
    sends <- replicateM rounds $ (,) <$> timed (masterSend file) <*> timed (branchSend file)
    displays <- replicateM rounds $ timed (branchShow file)
    [masterPeak, branchPeak] <- mapM (`childPeak` file) ["master", "branch"]
    row w (map fst sends) (map snd sends) displays masterPeak branchPeak
  shownRows <- forM shownOnly $ \Workload {picture, file} -> do
    replicateM_ warmups $ branchShow file
    displays <- replicateM rounds $ timed (branchShow file)
    size <- getFileSize file
    pure $ printf "| %s, %.1f MB | %s |" picture (fromIntegral size / 1e6 :: Double) (spread displays)
  let table =
        [ "### Picture benchmark, " <> os <> " " <> arch,
          "",
          printf "%d rounds after %d warm-up rounds; times in ms, median (min to max); peak RSS of a process in MiB, %s without a picture." rounds warmups (mib base),
          "",
          "| Picture | Master's send | Branch's send | Branch / master | Master's peak | Branch's peak | Branch's show |",
          "|---|---|---|---|---|---|---|"
        ]
          <> rows
          <> ["", "| Picture that master cannot decode | Branch's show |", "|---|---|"]
          <> shownRows
  writeFile report $ unlines table
  putStr $ unlines table

rounds, warmups :: Int
rounds = 7
warmups = 2

quality :: FilePath -> FilePath -> IO ()
quality corpus out = do
  names <- sort <$> listDirectory corpus
  rows <- fmap concat $ forM names \source -> do
    input <- B.readFile $ corpus </> source
    let name = takeBaseName source
    createDirectoryIfMissing True $ out </> name
    fmap concat $ forM qualityOutputs \(kind, output) -> forM [("master", masterOutput), ("branch", branchOutput)] \(pipeline, prepared) ->
      prepared input output >>= \case
        Left e -> pure $ intercalate "\t" [name, pipeline, kind, "", "", e]
        Right bytes -> case encodedBytes bytes of
          Left e -> pure $ intercalate "\t" [name, pipeline, kind, "", show (B.length bytes), e]
          Right encoded -> do
            let path = out </> name </> pipeline <> "-" <> kind <> (if "\x89PNG" `B.isPrefixOf` encoded then ".png" else ".jpg")
            B.writeFile path encoded
            pure $ intercalate "\t" [name, pipeline, kind, path, show (B.length bytes), ""]
  writeFile (out </> "outputs.tsv") $ unlines rows
  sends <- forM names \source -> do
    let path = corpus </> source
    times <- forM [masterSend, branchSend] \send -> either (const Nothing) Just <$> tryIO (timed $ send path)
    peaks <- forM ["master", "branch"] \variant -> either (const Nothing) Just <$> tryIO (childPeak variant path)
    shown <- either (const Nothing) (Just . median) <$> tryIO (replicateM 3 $ timed $ branchShow path)
    pure $ intercalate "\t" $ takeBaseName source : map (maybe "" (printf "%.0f")) times <> map (maybe "" mib) peaks <> [maybe "" (printf "%.0f") shown]
  writeFile (out </> "sends.tsv") $ unlines sends
  where
    tryIO :: IO a -> IO (Either IOException a)
    tryIO = try
    encodedBytes bytes
      | "data:image/" `B.isPrefixOf` bytes = B64.decode $ B.drop 1 $ snd $ B.breakSubstring "," bytes
      | otherwise = Right bytes

qualityOutputs :: [(String, PrepareOutput)]
qualityOutputs = [("largest", PrepareFile PrepareAuto 67108864), ("image", PrepareFile PrepareAuto 261120), ("preview", PrepareDataUri 14000)]

masterOutput :: B.ByteString -> PrepareOutput -> IO (Either String B.ByteString)
masterOutput input output = runExceptT $ do
  (img, profile) <- ExceptT $ decodeResizable input
  fmap LB.toStrict $ ExceptT $ case output of
    PrepareDataUri maxSize -> resizeImageDataUri (fromIntegral maxSize) img profile
    PrepareFile _ maxSize -> resizeImage (imageFormat img) (fromIntegral maxSize) img profile

branchOutput :: B.ByteString -> PrepareOutput -> IO (Either String B.ByteString)
branchOutput input = prepareOne pickedLimits (InputBytes input) False

generated :: FilePath -> IO [Workload]
generated dir = do
  progressive <- encodeRGB 90 Nothing $ photo 4032 3024
  let pictures =
        [ ("photo, baseline JPEG", LB.toStrict $ encodeJpegAtQuality 92 $ convertImage $ photo 4320 4320),
          ("photo, CMYK JPEG with a CMYK profile", withCmykProfile $ LB.toStrict $ encodeDirectJpegAtQualityWithMetadata 92 mempty (convertImage (photo 4320 4320) :: Image PixelCMYK8)),
          ("photo, progressive JPEG", progressive),
          ("screenshot, PNG", LB.toStrict $ encodePng $ screenshot 5120 2880),
          ("transparent, PNG", LB.toStrict $ encodePng $ transparent 2000 2000)
        ]
  written <- forM (zip [1 :: Int ..] pictures) $ \(i, (name, bytes)) -> do
    let path = dir </> show i
    B.writeFile path bytes
    pure Workload {picture = name, file = path}
  pure $ written <> [Workload name ("tests/fixtures" </> name) | name <- ["test.jpg", "logo-large-rgba.png", "preview-issue1.png"]]

withCmykProfile :: B.ByteString -> B.ByteString
withCmykProfile jpeg = B.take 2 jpeg <> "\xFF\xE2" <> be 2 (16 + B.length profile) <> "ICC_PROFILE\0\1\1" <> profile <> B.drop 2 jpeg
  where
    profile = be 4 (144 + B.length a2b) <> be 4 0 <> be 4 0x02100000 <> "prtrCMYKXYZ " <> B.replicate 12 0 <> "acsp" <> B.replicate 28 0 <> foldMap (be 4) [0xF6D6, 0x10000, 0xD32D] <> B.replicate 48 0 <> be 4 1 <> "A2B0" <> be 4 144 <> be 4 (B.length a2b) <> a2b
    a2b = "mft2" <> be 4 0 <> B.pack [4, 3, 9, 0] <> foldMap (be 4) [0x10000, 0, 0, 0, 0x10000, 0, 0, 0, 0x10000] <> be 2 2 <> be 2 2 <> foldMap (be 2) (concat (replicate 4 [0, 65535]) <> grid <> concat (replicate 3 [0, 65535]))
    grid = [round (65535 * white * (1 - ink / 8) * (1 - k / 8)) | c <- steps, m <- steps, y <- steps, k <- steps, (white, ink) <- [(0.9642, c), (1, m), (0.8249, y)]]
    steps = [0 .. 8] :: [Double]
    be :: Int -> Int -> B.ByteString
    be n v = B.pack [fromIntegral (v `shiftR` (8 * i)) | i <- [n - 1, n - 2 .. 0]]

previews :: FilePath -> FilePath -> IO ()
previews corpus report = do
  names <- sort <$> listDirectory corpus
  corpusRows <- forM names \source -> previewRow (takeBaseName source) =<< B.readFile (corpus </> source)
  generatedRows <- forM generatedPreviewSources $ uncurry previewRow
  let rows = corpusRows <> generatedRows
      refused = [name | (name, False, _) <- rows]
      table =
        [ "### Previews within previewLimits, " <> os <> " " <> arch,
          "",
          printf "Each picture prepared as a send with picked limits (its preview within 14000 characters), then its preview opened as received with previewLimits, %d rounds; times in ms, median (max), or the first failure and its time; open is the probe and the start, frame and open in a box of 4320 x 4320." previewRounds,
          "",
          "| Picture | Preview | Header read | Open | Frame |",
          "|---|---|---|---|---|"
        ]
          <> [cells | (_, _, cells) <- rows]
          <> ["", printf "%d previews, %d refused: %s" (length rows) (length refused) (intercalate ", " refused)]
  writeFile report $ unlines table
  putStr $ unlines table
  unless (null refused) exitFailure

previewRounds :: Int
previewRounds = 3

previewRow :: String -> B.ByteString -> IO (String, Bool, String)
previewRow name input =
  prepare pickedLimits (InputBytes input) displayBox False (const [PrepareDataUri 14000]) >>= \case
    Right (_, [Right uri]) -> do
      let preview = either (const B.empty) id $ B64.decode $ B.drop 1 $ snd $ B.breakSubstring "," uri
      headers <- replicateM previewRounds $ called $ openHeader previewLimits (InputBytes preview)
      size <- either (const "no header") (\(_, ImageHeader _ w h _ _ _) -> printf "%d x %d" w h) <$> openHeader previewLimits (InputBytes preview)
      shown <- replicateM previewRounds $ displayedIn previewLimits (InputBytes preview)
      let frames = concatMap snd shown
          passed = all (either (const False) (const True) . snd) (headers <> map fst shown <> frames) && length frames == previewRounds
      pure (name, passed, printf "| %s | %s, %d characters, %d bytes | %s | %s | %s |" name (size :: String) (B.length uri) (B.length preview) (cellOf headers) (cellOf $ map fst shown) (cellOf frames))
    Right (_, [Left e]) -> pure (name, False, printf "| %s | not prepared: %s |" name e)
    Right _ -> pure (name, False, printf "| %s | not prepared as one preview |" name)
    Left e -> pure (name, False, printf "| %s | not prepared: %s |" name (show e))

displayedIn :: Limits -> Input -> IO ((Double, Either Failure ()), [(Double, Either Failure ())])
displayedIn limits input = do
  start <- getMonotonicTime
  r <- open limits input (4320, 4320)
  end <- getMonotonicTime
  let opened = ((end - start) * 1000, () <$ r)
  case r of
    Left _ -> pure (opened, [])
    Right (_, frames) -> do
      let (fw, fh) = framesSize frames
      shownFrame <- allocaBytes (fw * fh * 4) \pixels -> called $ nextFrame frames PremultipliedRGBA pixels (fw * 4) fh
      closeFrames frames
      pure (opened, [shownFrame])

called :: IO (Either Failure a) -> IO (Double, Either Failure ())
called action = do
  start <- getMonotonicTime
  r <- action
  end <- getMonotonicTime
  pure ((end - start) * 1000, () <$ r)

cellOf :: [(Double, Either Failure ())] -> String
cellOf calls = case [(ms, e) | (ms, Left e) <- calls] of
  (ms, e) : _ -> printf "%s after %.1f" (show e) ms
  []
    | null calls -> "-"
    | otherwise -> let ts = map fst calls in printf "%.1f (%.1f)" (median ts) (maximum ts)

generatedPreviewSources :: [(String, B.ByteString)]
generatedPreviewSources =
  [ ("flat 4320 x 4320 PNG", LB.toStrict $ encodePng $ generateImage (\_ _ -> PixelRGB8 40 120 200) 4320 4320),
    ("gradient 4320 x 4320 PNG", LB.toStrict $ encodePng $ generateImage (\x y -> PixelRGB8 (fromIntegral $ x `div` 17) (fromIntegral $ y `div` 17) 128) 4320 4320),
    ("screenshot 5120 x 2880 PNG", LB.toStrict $ encodePng $ screenshot 5120 2880),
    ("screenshot 1179 x 2556 PNG", LB.toStrict $ encodePng $ androidScreenshot 1179 2556),
    ("transparent 2000 x 2000 PNG", LB.toStrict $ encodePng $ transparent 2000 2000),
    ("photo 4032 x 3024 JPEG", LB.toStrict $ encodeJpegAtQuality 90 $ convertImage $ ellipses 4032 3024),
    ("photo 4320 x 4320 JPEG", LB.toStrict $ encodeJpegAtQuality 92 $ convertImage $ photo 4320 4320)
  ]

ellipses :: Int -> Int -> Image PixelRGB8
ellipses w h = Image w h $ VS.create do
  v <- VSM.generate (w * h * 3) \i -> let (p, c) = i `divMod` 3 in gradient c (p `mod` w) (p `div` w)
  forM_ [0 .. 399 :: Int] \k -> do
    let r i = hash k i .&. 0xFFFF
        (ex, ey, ew, eh) = (r 1 `mod` w, r 2 `mod` h, 40 + r 3 `mod` 360, 40 + r 4 `mod` 360)
        inside x y = sq ((fromIntegral x + 0.5 - fromIntegral ex) / fromIntegral ew * 2 - 1) + sq ((fromIntegral y + 0.5 - fromIntegral ey) / fromIntegral eh * 2 - 1) <= (1 :: Double)
    forM_ [ey .. min (h - 1) (ey + eh - 1)] \y -> forM_ [ex .. min (w - 1) (ex + ew - 1)] \x ->
      when (inside x y) $ forM_ [0 .. 2] \c -> VSM.write v ((y * w + x) * 3 + c) (fromIntegral $ r (5 + c))
  pure v
  where
    sq a = a * a
    gradient c x y =
      let t = fromIntegral (x * w + y * h) / fromIntegral (w * w + h * h) :: Double
          (from, to) = [(40, 230), (90, 180), (160, 90)] !! c
       in round $ fromIntegral from + t * fromIntegral (to - from :: Int)

androidScreenshot :: Int -> Int -> Image PixelRGBA8
androidScreenshot w h = generateImage pixel w h
  where
    pixel x y
      | y >= 40 && (y - 40) `mod` 48 < 18 && x >= 30 && (x - 30) `mod` 37 < 24 && x - (x - 30) `mod` 37 < w - 200 = PixelRGBA8 68 68 68 255
      | otherwise = PixelRGBA8 255 255 255 255

shownOnly :: [Workload]
shownOnly = [Workload "lossless WebP, 2048 x 396" "cbits/media-sandbox/libwebp/webp_js/test_webp_wasm.webp"]

photo :: Int -> Int -> Image PixelRGB8
photo w h = generateImage pixel w h
  where
    pixel x y =
      let n = noise x y
          t = 40 * (((x `div` 211) + 3 * (y `div` 157)) `mod` 5)
       in PixelRGB8 (level $ x * 200 `div` w + t + n) (level $ y * 200 `div` h + 2 * t `div` 3 + n) (level $ (x + y) * 120 `div` (w + h) + 160 - t + n)

screenshot :: Int -> Int -> Image PixelRGB8
screenshot = generateImage pixel
  where
    pixel x y
      | y `mod` 360 < 72 = PixelRGB8 236 239 244
      | y `mod` 24 < 14 && x `mod` 640 < 520 && hash (x `div` 3) (y `div` 3) .&. 3 == 0 = PixelRGB8 30 32 36
      | (x `div` 640) `mod` 3 == 1 = PixelRGB8 247 248 250
      | otherwise = PixelRGB8 255 255 255

transparent :: Int -> Int -> Image PixelRGBA8
transparent w h = generateImage pixel w h
  where
    pixel x y =
      let PixelRGB8 r g b = generatedPixel x y
       in PixelRGBA8 r g b (level $ x * 255 `div` w)
    generatedPixel x y = let n = noise x y in PixelRGB8 (level $ 60 + n) (level $ y * 255 `div` h + n) (level $ 200 + n)

noise :: Int -> Int -> Int
noise x y = hash x y .&. 31 - 16

hash :: Int -> Int -> Int
hash x y = let z = (x * 73856093) `xor` (y * 19349663) in ((z `xor` (z `shiftR` 13)) * 1274126177) `shiftR` 20

level :: Int -> Pixel8
level = fromIntegral . max 0 . min 255

masterSend :: FilePath -> IO Int
masterSend path = do
  fileBytes <- masterResize $ \img -> resizeImage (imageFormat img) 261120 img
  preview <- masterResize $ resizeImageDataUri 14000
  pure $ fromIntegral $ LB.length (LB64.encode fileBytes) + LB.length preview
  where
    masterResize :: (DynamicImage -> ColourProfile -> IO (Either String LB.ByteString)) -> IO LB.ByteString
    masterResize resize = runExceptT (ExceptT . uncurry resize =<< ExceptT (decodeResizable =<< B.readFile path)) >>= either (fail . ((path <> ": ") <>)) pure

branchSend :: FilePath -> IO Int
branchSend path = withCString path $ \cPath -> do
  json <- withCString "{\"picked\":true,\"square\":false,\"picture\":{\"maxSize\":261120,\"format\":\"auto\"},\"previewMaxSize\":14000}" $ cChatPrepareImage cPath (-1)
  s <- B.packCString json
  free json
  unless ("\"prepared\"" `B.isInfixOf` s) $ fail $ path <> ": " <> show s
  pure $ B.length s

branchShow :: FilePath -> IO Int
branchShow path = withCString path $ \cPath -> allocaArray 7 $ \info -> do
  image <- cChatImageOpen cPath nullPtr nullPtr 0 1080 1920 info
  status : w : h : _ <- map fromIntegral <$> peekArray 3 info
  when (image == nullPtr || status /= (0 :: Int)) $ fail $ path <> ": status " <> show status
  duration <- allocaBytes (w * h * 4) $ \pixels -> cChatImageNextFrame image pixels (fromIntegral $ w * 4) (fromIntegral h) 0
  cChatImageClose image
  when (duration < 0) $ fail $ path <> ": no frame"
  pure $ w * h

timed :: IO Int -> IO Double
timed action = do
  start <- getMonotonicTime
  n <- action
  end <- n `seq` getMonotonicTime
  pure $ (end - start) * 1000

peakAfter :: String -> FilePath -> IO Integer
peakAfter variant path = do
  case variant of
    "master" -> () <$ masterSend path
    "branch" -> () <$ branchSend path
    _ -> pure ()
  if os == "linux"
    then do
      status <- readFile "/proc/self/status"
      case [kb | ["VmHWM:", kb, "kB"] <- map words $ lines status] of
        kb : _ -> pure $ read kb * 1024
        [] -> fail "no VmHWM in /proc/self/status"
    else allocaBytes 256 $ \usage -> do
      _ <- c_getrusage 0 usage
      toInteger <$> (peekByteOff usage 32 :: IO CLong)

childPeak :: String -> FilePath -> IO Integer
childPeak variant path = do
  exe <- getExecutablePath
  read <$> readProcess exe ["--memory", variant, path] ""

row :: Workload -> [Double] -> [Double] -> [Double] -> Integer -> Integer -> IO String
row Workload {picture, file} masters branches displays masterPeak branchPeak = do
  size <- getFileSize file
  pure $
    printf
      "| %s, %.1f MB | %s | %s | %.2f | %s | %s | %s |"
      picture
      (fromIntegral size / 1e6 :: Double)
      (spread masters)
      (spread branches)
      (median branches / median masters)
      (mib masterPeak)
      (mib branchPeak)
      (spread displays)

spread :: [Double] -> String
spread ts = printf "%.0f (%.0f to %.0f)" (median ts) (minimum ts) (maximum ts)

median :: [Double] -> Double
median ts = sort ts !! (length ts `div` 2)

mib :: Integer -> String
mib n = printf "%.0f" (fromIntegral n / 1048576 :: Double)
