{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- ArgsParser.hs
--}

module ArgsParser (parseArgs, checkArgs, defaultArgStruct) where

import Text.Read (readMaybe)
import Lib (ArgStruct(..))
import Error (ExceptionType(..), checkNumber, checkDouble, exitError)
import Control.Exception (try, IOException)

defaultArgStruct :: ArgStruct
defaultArgStruct = ArgStruct {nb = Nothing, limit = Nothing, file = Nothing}

checkArgs :: ArgStruct -> Either ExceptionType ArgStruct
checkArgs c = do
    _ <- checkNumber (nb c)
    _ <- checkDouble (limit c)
    case file c of
        
        Nothing -> Left (FileError "missing value.")
        Just _ -> Right c

parseArgs :: ArgStruct -> [String] -> IO ArgStruct
parseArgs c ("-n":x:xs) = parseArgs c {nb = readMaybe x :: Maybe Int} xs
parseArgs c ("-l":x:xs) = parseArgs c {limit = readMaybe x :: Maybe Double} xs
parseArgs c ("-f":x:xs) = do
    result <- try (readFile x) :: IO (Either IOException String)
    case result of
        Left _ -> putStrLn "Error: File does not exist." >> exitError
        Right content -> parseArgs c {file = Just content} xs
parseArgs c _ = return c