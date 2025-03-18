{--
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Lib.hs
--}

module Lib (
    Color,
    ArgStruct(..),
    Pixel) where

type Color = (Int, Int, Int)
type Pos = (Int, Int)
type N = Int
type L = Float
type F = [String]

data ArgStruct = ArgStruct {
    nb :: N,
    limit :: L,
    file :: F
}

data Pos = Pos {
    x :: Int,
    y :: Int
}

data Pixel = Pixel {
    pColor :: Color,
    pPos :: Pos
}
