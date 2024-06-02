
import Control.Applicative ((<|>))
import Data.Char (isAlpha, isSpace)
import Data.List (intercalate)
import System.IO
import Debug.Trace (trace)

data Sort = Nat
          | List
          | SortFunction [Sort] Sort
  deriving (Show, Eq)

type Rule = (String, ([String], [String]))

data Expr = Var String -- Variabile si Numere
          | App String [Expr] -- Aplicatii de functii
  deriving (Show, Eq)

data Token = DECL 
           | COLON 
           | ARROW 
           | SEMICOLON 
           | SORT 
           | SORT_NAME String 
           | SYMBOL String 
           | VAR 
           | RULE 
           | RESULT 
           | LBRACKET 
           | RBRACKET 
           | LPAREN 
           | RPAREN
  deriving (Show, Eq)

-- Lexer function to convert a string into tokens
lexer :: String -> [Token]
lexer [] = []
lexer ('d' : 'e' : 'c' : 'l' : ' ' : xs) = DECL : lexer xs
lexer (':' : xs) = COLON : lexer xs
lexer ('-' : '>' : xs) = ARROW : lexer xs
lexer (';' : xs) = SEMICOLON : lexer xs
lexer ('s' : 'o' : 'r' : 't' : ' ' : xs) = SORT : lexer xs
lexer ('v' : 'a' : 'r' : ' ' : xs) = VAR : lexer xs
lexer ('r' : 'u' : 'l' : 'e' : ' ' : xs) = RULE : lexer xs
lexer ('=' : '>' : xs) = RESULT : lexer xs
lexer ('[' : xs) = LBRACKET : lexer xs
lexer (']' : xs) = RBRACKET : lexer xs
lexer ('(' : xs) = LPAREN : lexer xs
lexer (')' : xs) = RPAREN : lexer xs
lexer (x : xs)
  | isSpace x = lexer xs
  | isAlpha x = lexWord (x : xs)
  | otherwise = lexer xs

lexWord :: String -> [Token]
lexWord xs =
  let (word, rest) = span isAlpha xs
   in case word of
        "Nat" -> SORT_NAME "Nat" : lexer rest
        "List" -> SORT_NAME "List" : lexer rest
        _ -> SYMBOL word : lexer rest

-- Parser functions to build the symbol table from tokens
parseSort :: [Token] -> Maybe (Sort, [Token])
parseSort (SORT_NAME "Nat" : tokens) = Just (Nat, tokens)
parseSort (SORT_NAME "List" : tokens) = Just (List, tokens)
parseSort tokens = parseFunction tokens <|> Nothing

parseSymbol :: [Token] -> Maybe (String, [Token])
parseSymbol (SYMBOL s : tokens) = Just (s, tokens)
parseSymbol _ = Nothing

lastMay :: [a] -> Maybe a
lastMay [] = Nothing
lastMay [x] = Just x
lastMay (_ : xs) = lastMay xs

parseFunction :: [Token] -> Maybe (Sort, [Token])
parseFunction tokens = do
  (argSorts, rest) <- parseArgsSort tokens
  case argSorts of
    [] -> Nothing
    argSorts' -> case lastMay argSorts' of
      Just retSort -> return (SortFunction (init argSorts') retSort, rest)
      Nothing -> Nothing

parseArgsSort :: [Token] -> Maybe ([Sort], [Token])
parseArgsSort tokens = go tokens []
  where
    go ts acc = case parseSort ts of
      Just (sort, ARROW : rest) -> go rest (sort : acc)
      Just (sort, rest) -> Just (reverse (sort : acc), rest)
      Nothing -> Nothing

-- Parser function for declarations
parseDecl :: [Token] -> Maybe ((String, Sort), [Token])
parseDecl (DECL : SYMBOL name : COLON : tokens) =
  case parseSort tokens of
    Just (sort, SEMICOLON : rest) -> Just ((name, sort), rest)
    _ -> case parseFunction tokens of
      Just (sortFunc, SEMICOLON : rest) -> Just ((name, sortFunc), rest)
      _ -> Nothing
parseDecl _ = Nothing

-- Parser functions for variables and rules
parseVar :: [Token] -> Maybe ((String, Sort), [Token])
parseVar (VAR : SYMBOL name : COLON : tokens) =
  case parseSort tokens of
    Just (sort, SEMICOLON : rest) -> Just ((name, sort), rest)
    _ -> Nothing
parseVar _ = Nothing

parseRule :: [Token] -> Maybe (Rule, [Token])
parseRule (RULE : LBRACKET : SYMBOL ruleName : RBRACKET : COLON : tokens) =
  case parseExprList tokens of
    Just (lhs, RESULT : rest) ->
      case parseExprList rest of
        Just (rhs, SEMICOLON : tokensRest) -> Just ((ruleName, (lhs, rhs)), tokensRest)
        _ -> Nothing
    _ -> Nothing
parseRule _ = Nothing

parseExprList :: [Token] -> Maybe ([String], [Token])
parseExprList tokens = go tokens []
  where
    go :: [Token] -> [String] -> Maybe ([String], [Token])
    go (SYMBOL s : rest) acc = go rest (acc ++ [s])
    go (LPAREN : rest) acc =
      case parseParens rest of
        Just (parsed, rest') -> go rest' (acc ++ parsed)
        Nothing -> Nothing
    go tokens acc = Just (acc, tokens)

    parseParens :: [Token] -> Maybe ([String], [Token])
    parseParens tokens =
      case parseExprList tokens of
        Just (exprList, RPAREN : rest) -> Just (exprList, rest)
        _ -> Nothing

-- Collect sorts from tokens
collectSorts :: [Token] -> [String]
collectSorts [] = []
collectSorts (SORT : SORT_NAME name : rest) = name : collectSorts rest
collectSorts (_ : rest) = collectSorts rest

processTokens :: [Token] -> ([(String, Sort)], [Rule]) -> ([(String, Sort)], [Rule])
processTokens [] (vars, rules) = (vars, rules)
processTokens tokens (vars, rules) =
  case parseDecl tokens of
    Just (entry, rest) -> processTokens rest (entry : vars, rules)
    Nothing -> case parseVar tokens of
      Just (var, rest) -> processTokens rest (var : vars, rules)
      Nothing -> case parseRule tokens of
        Just (rule, rest) -> processTokens rest (vars, rule : rules)
        Nothing -> processTokens (tail tokens) (vars, rules)

generateHaskellCode :: [(String, Sort)] -> [Rule] -> [String] -> String
generateHaskellCode entries rules sorts =
  unlines
    [ "module Syntax where",
      "",
      "import Data.Map (Map)",
      "import qualified Data.Map as Map",
      "",
      "-- Define the Sort type",
      "data Sort = " ++ intercalate "\n          | " sortDefinitions,
      "          | SortFunction [Sort] Sort",
      "    deriving (Show, Eq)",
      "",
      "-- Type alias for the symbol table",
      "type SymbolTable = Map String Sort",
      "",
      "-- Initial empty symbol table",
      "initialSymbolTable :: SymbolTable",
      "initialSymbolTable = Map.empty",
      "",
      "-- Add entries to the symbol table based on the input specifications",
      "initialSymbolTableWithEntries :: SymbolTable",
      "initialSymbolTableWithEntries = Map.fromList",
      "    [" ++ intercalate ", \n     " (map showEntry entries) ++ "\n    ]",
      "",
      "-- Define the expression and rule types",
      "data Expr = Var String ",
      "          | App String [Expr]",
      "    deriving (Show, Eq)",
      "",
      "type RulesTable = Map String ([String], [String])",
      "",
      "-- Initial empty rules table",
      "initialRulesTable :: RulesTable",
      "initialRulesTable = Map.empty",
      "",
      "initialRulesTableWithEntries :: RulesTable",
      "initialRulesTableWithEntries = Map.fromList",
      "    [" ++ intercalate ", \n     " (map showRule rules) ++ "\n    ]",
      "",
      ""
    ]
  where
    sortDefinitions = map toSortDefinition sorts
    toSortDefinition "Nat" = "Nat"
    toSortDefinition "List" = "List"
    toSortDefinition s = "SortFunction [" ++ s ++ "] Sort"

    showEntry (name, sort) = "(" ++ show name ++ ", " ++ show sort ++ ")"
    showRule (name, (args, res)) = "(" ++ show name ++ ", ([" ++ intercalate ", " (map show args) ++ "], [" ++ intercalate ", " (map show res) ++ "]))"

main :: IO ()
main = do
  -- Read the input file
  contents <- readFile "input.txt"

  -- Lex the content
  let tokens = lexer contents

  -- Collect sorts
  let sorts = collectSorts tokens

  -- Process the tokens and generate the entries and rules
  let (entries, rules) = processTokens tokens ([], [])

  -- Generate the Haskell code
  let haskellCode = generateHaskellCode entries rules sorts

  -- Write the Haskell code to the output file
  writeFile "Syntax.hs" haskellCode

