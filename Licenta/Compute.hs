module Compute where

import Syntax
    ( initialAppTable, AppTable, Sort(SortFunction, Nat) )
import Data.Map (Map)
import qualified Data.Map as Map

data Expr = Var String 
          | App String [Expr]
    deriving (Show, Eq)

type VarTable = Map String Sort

-- Tabelul de variabile
initialVarTable :: VarTable
initialVarTable = Map.fromList
    [("n", Nat), 
     ("m", Nat)
    ]

type Rule = (Expr, Expr)
type RulesTable = Map String Rule

-- Tabelul de reguli
initialRulesTable :: RulesTable
initialRulesTable = Map.fromList
    [("succplusn", (parseExprFromList initialVarTable initialAppTable ["plus", "succ", "m", "n"], parseExprFromList initialVarTable initialAppTable ["succ", "plus", "m", "n"])), 
     ("zeroplusn", (parseExprFromList initialVarTable initialAppTable ["plus", "zero", "n"], parseExprFromList initialVarTable initialAppTable ["n"]))
    ]

-- Functia de parsare a unei liste de simboluri intr-o expresie de tip Expr
parseExprFromList :: VarTable -> AppTable -> [String] -> Expr
parseExprFromList varTable appTable tokens = fst $ parse tokens
    where
        parse :: [String] -> (Expr, [String])
        parse [] = error "Unexpected end of tokens"
        parse (t : ts)
            | isVar t = (Var t, ts)
            | otherwise = let (args, remainingTokens) = parseArgs (getArity t) ts
                          in (App t args, remainingTokens)

        isVar :: String -> Bool
        isVar s = Map.member s varTable

        getArity :: String -> Int
        getArity s = case Map.lookup s appTable of
            Just (SortFunction args _) -> length args
            _ -> 0

        parseArgs :: Int -> [String] -> ([Expr], [String])
        parseArgs 0 ts = ([], ts)
        parseArgs n ts = let (arg, ts') = parse ts
                             (args, ts'') = parseArgs (n - 1) ts'
                         in (arg : args, ts'')

