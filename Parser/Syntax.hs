module Syntax where

import Data.Map (Map)
import qualified Data.Map as Map

data Sort = Nat
          | List
          | SortFunction [Sort] Sort
    deriving (Show, Eq)

type AppTable = Map String Sort

-- Tabelul de aplicatii
initialAppTable :: AppTable
initialAppTable = Map.fromList
    [("plus", SortFunction [Nat,Nat] Nat), 
     ("succ", SortFunction [Nat] Nat), 
     ("zero", Nat), 
     ("cons", SortFunction [Nat,List] List), 
     ("nil", List)
    ]

