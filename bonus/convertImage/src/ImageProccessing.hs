{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- ImageProccessing.hs
--}

module ImageProccessing (load, save, invertColors) where
import Codec.Picture

load :: FilePath -> IO (Either String (Image PixelRGB8))
load path =
    readImage path >>= \res ->
        return $ case res of
            Left err -> Left err
            Right img -> Right (convertRGB8 img)

save :: FilePath -> Image PixelRGB8 -> IO (Either String ())
save path img = savePngImage path (ImageRGB8 img) >> return (Right ())

invertColors :: Image PixelRGB8 -> Image PixelRGB8
invertColors img = pixelMap invertPixel img
    where
        invertPixel (PixelRGB8 r g b) = PixelRGB8 (255 - r) (255 - g) (255 - b)