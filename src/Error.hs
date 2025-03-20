{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Error.hs
--}

module Error (ExceptionType (..),
    handleError,
    checkNumber,
    checkDouble,
    exitError) where

import Control.Exception
import System.Exit (ExitCode (ExitFailure), exitWith)

data ExceptionType = ArgError String
    | SizeError String
    | NumError String
    | ConvError String
    | FileError String
    | RGBError String
    deriving Show

instance Exception ExceptionType

checkNumber :: Maybe Int -> Either ExceptionType Int
checkNumber Nothing = Left (ArgError "must be Int.")
checkNumber (Just x) = if x < 0
    then Left (ArgError "must be positive.")
    else Right x

checkDouble :: Maybe Double -> Either ExceptionType Double
checkDouble Nothing = Left (ConvError "must be a Double.")
checkDouble (Just x)
    | x <= 0    = Left (ConvError "must be strictly positive.")
    | otherwise = Right x

exitError :: IO a
exitError = exitWith (ExitFailure 84)

handleError :: ExceptionType -> IO()
handleError (ArgError s) = putStrLn ("Invalid argument: " ++ s) >> exitError
handleError (SizeError s) = putStrLn ("Invalid size: " ++ s) >> exitError
handleError (NumError s) = putStrLn ("Invalid number: " ++ s) >> exitError
handleError (ConvError s) = putStrLn ("Invalid convergence: " ++ s) >>
    exitError
handleError (FileError s) = putStrLn ("Invalid file: " ++ s) >> exitError
handleError (RGBError s) = putStrLn ("Invalid rgb: " ++ s) >> exitError
