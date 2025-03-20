{--
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Main.hs
--}

import System.Random (newStdGen)
import Cluster (createCluster)
import ImageParser (parseImage)

main :: IO ()
main = do
    seed <- newStdGen
    content <- readFile "pixels/subjectExemple.in"
    case parseImage content (createCluster 2 seed) seed of
        Left err -> putStrLn $ "Error: " ++ show err
        Right clusters -> print clusters