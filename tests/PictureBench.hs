{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Codec.Picture (DynamicImage, Image, Pixel8, PixelRGB8 (..), PixelRGBA8 (..), generateImage)
import Codec.Picture.JPEGTurbo (encodeRGB)
import Codec.Picture.Jpg (encodeJpegAtQuality)
import Codec.Picture.Png (encodePng)
import Codec.Picture.Types (convertImage)
import Control.Exception (IOException, try)
import Control.Monad (forM, replicateM, replicateM_, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Bits (shiftR, xor, (.&.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Base64.Lazy as LB64
import qualified Data.ByteString.Lazy as LB
import Data.List (intercalate, sort)
import Foreign (Ptr, Word8, allocaArray, allocaBytes, free, nullPtr, peekArray, peekByteOff)
import Foreign.C (CInt (..), CLong, withCString)
import GHC.Clock (getMonotonicTime)
import Simplex.Chat.Image (ColourProfile, decodeResizable, imageFormat, resizeImage, resizeImageDataUri)
import Simplex.Chat.Mobile.File (cChatImageClose, cChatImageNextFrame, cChatImageOpen, cChatPrepareImage)
import Simplex.Chat.Picture (Input (..), PrepareFormat (..), PrepareOutput (..), pickedLimits, prepareOne)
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
          ("photo, progressive JPEG", progressive),
          ("screenshot, PNG", LB.toStrict $ encodePng $ screenshot 5120 2880),
          ("transparent, PNG", LB.toStrict $ encodePng $ transparent 2000 2000)
        ]
  written <- forM (zip [1 :: Int ..] pictures) $ \(i, (name, bytes)) -> do
    let path = dir </> show i
    B.writeFile path bytes
    pure Workload {picture = name, file = path}
  pure $ written <> [Workload name ("tests/fixtures" </> name) | name <- ["test.jpg", "logo-large-rgba.png", "preview-issue1.png"]]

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
