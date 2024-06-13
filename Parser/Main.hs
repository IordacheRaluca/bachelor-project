module Main where

import AplicareReguli
import Syntax
import Compute
import Unificare
import qualified Data.Map as Map
import System.Environment (getArgs)

-- Functia principală care citește argumentele din linia de comandă și decide modul de funcționare
main :: IO ()
main = do
    args <- getArgs
    case args of
        [filePath] -> do
            input <- readFile filePath
            let input' = filter (`notElem` "()") input
                expr = parseExprFromList initialVarTable initialAppTable (words input')
                debug = False
            putStrLn $ "Aplicarea regulilor pe: " ++ printExpr expr
            applyRulesRecursive debug expr initialRulesTable
------------------------------------------- debug -------------------------------------------
        [filePath, "--debug"] -> do
            input <- readFile filePath
            let input' = filter (`notElem` "()") input
                expr = parseExprFromList initialVarTable initialAppTable (words input')
                debug = True
            putStrLn "Tabelul de reguli este:"
            printRulesTable initialRulesTable
            putStrLn $ "Aplicarea regulilor pe: " ++ printExpr expr
            applyRulesRecursive debug expr initialRulesTable
        _ -> putStrLn "Argumente necunoscute!"