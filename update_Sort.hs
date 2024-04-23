import Data.List (intercalate)
import Data.Map (Map)
import Data.Map qualified as Map
import Text.Read (readMaybe)

data Expr = Var String          -- Variabile
          | App String [Expr]  -- Aplicatii de functii
    deriving (Show, Eq)

data Sort = Nat
          | List 
          | SortFunction [Sort] Sort
    deriving (Show, Eq)

-- Tipul de date pentru tabelul de simboluri
type SymbolTable = Map String Sort

-- Nu sunt sigura daca asa ar trebui sa elimin ghilimelele
cons :: String
cons = "cons"

nil :: String
nil = "nil"

x :: String
x = "x"

plus :: String
plus = "+"

zero :: String
zero = "0"

unu :: String
unu = "1"

doi :: String
doi = "2"

trei :: String
trei = "3"

initialSymbolTable :: SymbolTable
initialSymbolTable = Map.empty

-- adaug manual simboluri in tabel
customSymbolTable :: SymbolTable
customSymbolTable =
    Map.fromList
        [   ("+", SortFunction [Nat, Nat] Nat),
            ("-", SortFunction [Nat, Nat] Nat),
            ("/", SortFunction [Nat, Nat] Nat),
            ("*", SortFunction [Nat, Nat] Nat),
            ("cons", SortFunction [Nat, List] List),
            ("nil", List),
            ("x", Nat),
            ("y", Nat),
            ("z", Nat)
        ]

-- Functie care adauga nr intregi in tabelul de simboluri cu tipul Nat
addIntegersToSymbolTable :: Expr -> SymbolTable -> SymbolTable
addIntegersToSymbolTable (App f arg) symTable
    | null arg = 
        case readMaybe f :: Maybe Integer of
            Just num -> Map.insert (show num) Nat symTable
            Nothing  -> symTable
    | otherwise = foldr addIfInteger symTable arg
    where
        addIfInteger :: Expr -> SymbolTable -> SymbolTable
        addIfInteger (App f' []) table = 
            case readMaybe f' :: Maybe Integer of
                Just num -> Map.insert (show num) Nat table
                Nothing  -> table
        addIfInteger _ table = table


-- Functia care primeste o expresie si verifica daca este corecta sau nu in ceea ce priveste tipul Sort al elementelor
isTermCorrect :: Expr -> SymbolTable -> Bool
isTermCorrect (Var _) _ = True
isTermCorrect (App f [arg1, arg2]) symTable =
    case Map.lookup f symTable of
        Just (SortFunction [sort1, sort2] resultSort) ->
            case (Map.lookup (exprToString arg1) symTable, Map.lookup (exprToString arg2) symTable) of
                (Just sort1', Just sort2') -> sort1' == sort1 && sort2' == sort2
                _ -> False
        _ -> False

-- converteste o expresie intr-un string
exprToString :: Expr -> String
exprToString (Var x) = x
exprToString (App f args)
    | null args = f
    | otherwise = f ++ "(" ++ intercalate ", " (map exprToString args) ++ ")"

main :: IO ()
main = do
    let expr1 = App plus [Var x, App unu []]
    let updatedSymbolTable1 = addIntegersToSymbolTable expr1 customSymbolTable

    let expr2 = App plus [ App cons [App doi [], App nil []], App doi []]
    let updatedSymbolTable2 = addIntegersToSymbolTable expr2 updatedSymbolTable1

    let expr3 = App cons [App trei [], App nil []]
    let updatedSymbolTable3 = addIntegersToSymbolTable expr3 updatedSymbolTable2
    
    print updatedSymbolTable3
    
    putStr "Expr1 is correct: "
    print $ isTermCorrect expr1 updatedSymbolTable1 -- True
    putStr "Expr2 is correct: "
    print $ isTermCorrect expr2 updatedSymbolTable2 -- False
    putStr "Expr3 is correct: "
    print $ isTermCorrect expr3 updatedSymbolTable3 -- True
