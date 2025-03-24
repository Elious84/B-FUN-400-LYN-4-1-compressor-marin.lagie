{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- ArgsParser.hs
--}

module ArgsParser (parseArgs, defaultArgStruct, ArgStruct(..)) where

data ArgStruct = ArgStruct {
    input :: String,
    out :: String
}

defaultArgStruct :: ArgStruct
defaultArgStruct = ArgStruct {input = "", out = ""}

parseArgs :: ArgStruct -> [String] -> ArgStruct
parseArgs c ("-i":x:xs) = parseArgs c {input = x} xs
parseArgs c ("-o":x:xs) = parseArgs c {out = x} xs
parseArgs c _ = c