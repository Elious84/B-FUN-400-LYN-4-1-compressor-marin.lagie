{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Main
-}

import System.Environment (getArgs)
import ArgsParser (parseArgs, defaultArgStruct, ArgStruct(..))
import ImageProccessing (load)
import Codec.Picture (Image, pixelAt, imageWidth, imageHeight, PixelRGB8(..))

main :: IO ()
main = do
    args <- getArgs
    let parsedArgs = parseArgs defaultArgStruct args
    processImage parsedArgs

processImage :: ArgStruct -> IO ()
processImage args =
    let inputFile = input args
        outputFile = out args
    in load inputFile >>= \imageResult ->
        case imageResult of
            Left err -> putStrLn $ "Error loading image: " ++ err
            Right img -> processAndSaveImage img outputFile

processAndSaveImage :: Image PixelRGB8 -> FilePath -> IO ()
processAndSaveImage img outputFile =
    let width = imageWidth img
        height = imageHeight img
        pixels = [(x, y, pixelAt img x y) | y <- [0 .. height - 1],
            x <- [0 .. width - 1]]
        formattedPixels = unlines $ map formatPixel pixels
    in writeFile outputFile formattedPixels >> putStrLn ("Pixels written to "
        ++ outputFile)

formatPixel :: (Int, Int, PixelRGB8) -> String
formatPixel (x, y, PixelRGB8 r g b) =
    "(" ++ show x ++ "," ++ show y ++ ") (" ++ show r ++ "," ++ show g ++ ","
        ++ show b ++ ")"