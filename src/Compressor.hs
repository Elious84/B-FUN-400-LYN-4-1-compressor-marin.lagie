{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Compressor.hs
--}

module Compressor (kmeans) where

import Lib (Color(..))

kmeans :: Color -> Color -> Double
kmeans c1 c2 = sqrt (fromIntegral (
    ((r c1) - (r c2)) ^ (2 :: Int) + 
    ((g c1) - (g c2)) ^ (2 :: Int) + 
    ((b c1) - (b c2)) ^ (2 :: Int)))
