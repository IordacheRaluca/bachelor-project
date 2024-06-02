module Syntax where

import Data.Map (Map)
import qualified Data.Map as Map

-- Define the Sort type
data Sort = Nat
          | List
          | SortFunction [Sort] Sort
    deriving (Show, Eq)

-- Type alias for the symbol table
type SymbolTable = Map String Sort

-- Initial empty symbol table
initialSymbolTable :: SymbolTable
initialSymbolTable = Map.empty

-- Add entries to the symbol table based on the input specifications
initialSymbolTableWithEntries :: SymbolTable
initialSymbolTableWithEntries = Map.fromList
    [("n", Nat), 
     ("m", Nat), 
     ("plus", SortFunction [Nat,Nat] Nat), 
     ("succ", SortFunction [Nat] Nat), 
     ("zero", Nat), 
     ("cons", SortFunction [Nat,List] List), 
     ("nil", List)
    ]

-- Define the expression and rule types
data Expr = Var String 
          | App String [Expr]
    deriving (Show, Eq)

type RulesTable = Map String ([String], [String])

-- Initial empty rules table
initialRulesTable :: RulesTable
initialRulesTable = Map.empty

initialRulesTableWithEntries :: RulesTable
initialRulesTableWithEntries = Map.fromList
    [("succplusn", (["plus", "succ", "m", "n"], ["succ", "plus", "m", "n"])), 
     ("zeroplusn", (["plus", "zero", "n"], ["n"]))
    ]


