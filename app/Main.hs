{--
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Main.hs
--}

import System.Environment (getArgs)
import System.Random (newStdGen)
import Text.Read (readMaybe)
import Lib (Color(..))
import Cluster (createCluster)

-- parseArgs :: String -> Maybe (Int, Int, Int)
-- parseArgs s = case words (map (\c -> if c == ',' || c == '(' || c == ')' 
--     then ' ' else c) s) of
--     [a, b, c] -> (,,) <$> readMaybe a <*> readMaybe b <*> readMaybe c
--     _ -> Nothing

kmeans :: Color -> Color -> Double
kmeans c1 c2 = sqrt (fromIntegral (
    ((r c1) - (r c2)) ^ (2 :: Int) + 
    ((g c1) - (g c2)) ^ (2 :: Int) + 
    ((b c1) - (b c2)) ^ (2 :: Int)))

main :: IO ()
main = do
    args <- getArgs
    case args of
        [arg] -> case readMaybe arg :: Maybe Int of
            Just n -> do
                seed <- newStdGen
                print $ createCluster n seed
            Nothing -> putStrLn "Erreur : Veuillez fournir un entier valide comme argument."
        _ -> putStrLn "Erreur : Veuillez fournir exactement un argument (un entier)."