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
    Pos(..),
    Pixel(..),
    File,
    Pixels) where

type Position = (Int, Int)
type Number = Int
type Limit = Float
type File = String
type Pixels = [Pixel]
type Clusters = [Cluster]

data ArgStruct = ArgStruct {
    nb :: Number,
    limit :: Limit,
    file :: File
}

data Pos = Pos {
    x :: Int,
    y :: Int
}

data Color = Color {
    r :: Int,
    g :: Int,
    b :: Int
}

instance Show Color where
    show (Color r g b) = show (r, g, b)

data Pixel = Pixel {
    pColor :: Color,
    pPos :: Position
}

instance Show Pixel where
    show (Pixel color pos) = show pos ++ " " ++ show color ++ "\n"

data Cluster = Cluster {
    cColor :: Color,
    cPixels :: Pixels
}

instance Show Cluster where
    show (Cluster color pixels) = "--\n" ++ show color ++ "\n-\n" ++ 
        concatMap (\a -> show a ++ "\n") pixels