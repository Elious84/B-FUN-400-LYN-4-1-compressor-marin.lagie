{--
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Main.hs
--}

import System.Environment (getArgs)
import Text.Read (readMaybe)
import Lib (ArgStruct (..))

parseArgs :: [String] -> Either
parseArgs [] = Left

kmeans :: RGB -> RGB -> Double
kmeans (x, y, z) (x1, y1, z1) = sqrt (fromIntegral ((x - x1 :: Int)^2 + (y - y1 :: Int)^2 + (z - z1 :: Int)^2))

main :: IO ()
main = do
    args <- getArgs
    -- case args of
    --     [arg1, arg2] -> case (parseArgs arg1, parseArgs arg2) of
    --         (Just rgb1, Just rgb2) -> putStrLn $ "La distance entre les deux points est de " ++ show (kmeans rgb1 rgb2)
    --         _ -> putStrLn "Erreur : Veuillez fournir deux tuples de trois entiers sous la forme (x,y,z)."
    --     _ -> putStrLn "Erreur :
    --           Veuillez fournir deux arguments sous la forme (x,y,z)."