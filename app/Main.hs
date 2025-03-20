{--
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Main.hs
--}

import System.Random (newStdGen)
import Cluster (createValidatedClusters)
import ImageParser (parseImage)

-- parseArgs :: String -> Maybe (Int, Int, Int)
-- parseArgs s = case words (map (\c -> if c == ',' || c == '(' || c == ')' 
--     then ' ' else c) s) of
--     [a, b, c] -> (,,) <$> readMaybe a <*> readMaybe b <*> readMaybe c
--     _ -> Nothing

main :: IO ()
main = do
    seed <- newStdGen
    content <- readFile "pixels/subjectExemple.in"
    case parseImage content $ createValidatedClusters 2 seed of
        Left err -> putStrLn $ "Error: " ++ show err
        Right clusters -> print clusters