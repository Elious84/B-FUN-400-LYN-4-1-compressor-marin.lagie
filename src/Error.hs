{-- 
-- EPITECH PROJECT, 2024
-- B-FUN-400-LYN-4-1-compressor-marin.lagie
-- File description:
-- Error.hs
--}

module Error (ExceptionType (..), handleError) where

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

exitError :: IO()
exitError = exitWith (ExitFailure 84)

handleError :: ExceptionType -> IO()
handleError (ArgError s) = putStrLn ("Invalid argument: " ++ s) >> exitError
handleError (SizeError s) = putStrLn ("Invalid size: " ++ s) >> exitError
handleError (NumError s) = putStrLn ("Invalid number: " ++ s) >> exitError
handleError (ConvError s) = putStrLn ("Invalid convergence: " ++ s) >>
    exitError
handleError (FileError s) = putStrLn ("Invalid file: " ++ s) >> exitError
handleError (RGBError s) = putStrLn ("Invalid rgb: " ++ s) >> exitError
