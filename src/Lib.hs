{--
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Lib.hs
--}

module Lib (
    Clusters,
    ArgStruct(..),
    Cluster(..),
    Color(..),
    Pixel(..),
    File,
    Pixels) where

type Position = (Int, Int)
type Number = Int
type Limit = Double
type File = String
type Pixels = [Pixel]
type Clusters = [Cluster]

data ArgStruct = ArgStruct {
    nb :: Maybe Number,
    limit :: Maybe Limit,
    file :: Maybe File
}

data Color = Color {
    r :: Int,
    g :: Int,
    b :: Int
} deriving (Eq)

instance Show Color where
    show (Color r1 g1 b1) = show (r1, g1, b1)

data Pixel = Pixel {
    pColor :: Color,
    pPos :: Position
} deriving (Eq)

instance Show Pixel where
    show (Pixel color pos) = show pos ++ " " ++ show color

data Cluster = Cluster {
    cColor :: Color,
    cPixels :: Pixels
} deriving (Eq)

instance Show Cluster where
    show (Cluster color pixels) = "--\n" ++ show color ++ "\n-\n" ++ 
        concatMap (\a -> show a ++ "\n") pixels
