{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- ArgsParser.hs
--}

module ArgsParser (parseArgs) where

import Text.Read (readMaybe)
import Lib (ArgStruct(..))
import Error(ExceptionType(..),
    checkNumber,
    checkFloat)

parseArgs :: [String] -> IO (Either ExceptionType ArgStruct)
parseArgs [] = return $ Left (SizeError "must have 6 args")
parseArgs args
    | length args `mod` 2 == 1 = return $ Left (SizeError "missing value.")
    | otherwise = do
        let parsedNb = getInt "-n" args
        let parsedLimit = getFloat "-l" args
        parsedFile <- getFile "-f" args
        case (parsedNb, parsedLimit, parsedFile) of
            (Right n, Right l, Right f) -> return $ Right (ArgStruct n l f)
            (Left err, _, _) -> return $ Left err
            (_, Left err, _) -> return $ Left err
            (_, _, Left err) -> return $ Left err

getInt :: String -> [String] -> Either ExceptionType Int
getInt _ [] = Left (NumError "key not found.")
getInt _ [_] = Left (NumError "missing value.")
getInt str (x : y : yn) = if str == x then checkNumber (readMaybe y)
    else getInt str yn

getFloat :: String -> [String] -> Either ExceptionType Float
getFloat _ [] = Left (ConvError "key not found.")
getFloat _ [_] = Left (ConvError "missing value.")
getFloat str (x : y : yn) = if str == x then checkFloat (readMaybe y)
    else getFloat str yn

getFile :: String -> [String] -> IO (Either ExceptionType String)
getFile _ [_] = return $ Left (FileError "missing value.")
getFile str (x : y : yn)
    | str == x = do
        content <- readFile y
        return $ Right content
    | otherwise = getFile str yn
getFile _ [] = return $ Left (FileError "key not found.")