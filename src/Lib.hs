{--
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Lib.hs
--}

module Lib (RGB, ArgStruct(..)) where

type RGB = (Int, Int, Int)
type N = Int
type L = Float
type F = [String]

data ArgStruct = ArgStruct {
    nb :: N,
    limit :: L,
    file :: F
}