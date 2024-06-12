import Control.Applicative ((<|>))
import Data.Char (isAlpha, isSpace)
import Data.List (drop, dropWhile, intercalate, isInfixOf, isPrefixOf, partition, takeWhile)
import Data.Maybe (fromJust)
import Debug.Trace (trace)

data Sort = Nat
          | List
          | SortFunction [Sort] Sort
    deriving (Show, Eq)

type Rule = (String, ([String], [String]))

data Expr = Var String
          | App String [Expr]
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

-- Functia ce transfroma un string in token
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

-- Funcța de parsare pentru a construi tabelul de simboluri din token-uri
parseSort :: [Token] -> Maybe (Sort, [Token])
parseSort (SORT_NAME "Nat" : tokens) = Just (Nat, tokens)
parseSort (SORT_NAME "List" : tokens) = Just (List, tokens)
parseSort tokens = parseFunction tokens <|> Nothing

-- Functii de parsare pentru functii/aplicatii (plus, succ etc.)
parseFunction :: [Token] -> Maybe (Sort, [Token])
parseFunction tokens = do
    (argSorts, rest) <- parseArgsSort tokens
    case argSorts of
        [] -> Nothing
        argSorts' -> case lastMay argSorts' of
            Just retSort -> return (SortFunction (init argSorts') retSort, rest)
            Nothing -> Nothing
    where
        -- Extrage ultimul element
        lastMay :: [a] -> Maybe a
        lastMay [] = Nothing
        lastMay [x] = Just x
        lastMay (_ : xs) = lastMay xs

parseArgsSort :: [Token] -> Maybe ([Sort], [Token])
parseArgsSort tokens = go tokens []
    where
        go ts acc = case parseSort ts of
            Just (sort, ARROW : rest) -> go rest (sort : acc)
            Just (sort, rest) -> Just (reverse (sort : acc), rest)
            Nothing -> Nothing

-- Funcție ce construiește o listă de șiruri de caractere dintr-o listă de token-uri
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

-- Colecteaza sort-urile dintr-o lista de token-uri
collectSorts :: [Token] -> [String]
collectSorts [] = []
collectSorts (SORT : SORT_NAME name : rest) = name : collectSorts rest
collectSorts (_ : rest) = collectSorts rest

-- Functie de parsare pentru declaratii
parseDecl :: [Token] -> Maybe ((String, Sort), [Token])
parseDecl (DECL : SYMBOL name : COLON : tokens) =
  case parseSort tokens of
    Just (sort, SEMICOLON : rest) -> Just ((name, sort), rest)
    _ -> case parseFunction tokens of
      Just (sortFunc, SEMICOLON : rest) -> Just ((name, sortFunc), rest)
      _ -> Nothing
parseDecl _ = Nothing

-- Functie de parsare pentru variabile
parseVar :: [Token] -> Maybe ((String, Sort), [Token])
parseVar (VAR : SYMBOL name : COLON : tokens) =
  case parseSort tokens of
    Just (sort, SEMICOLON : rest) -> Just ((name, sort), rest)
    _ -> Nothing
parseVar _ = Nothing

-- Functie de parsare pentru reguli
parseRule :: [Token] -> Maybe (Rule, [Token])
parseRule (RULE : LBRACKET : SYMBOL ruleName : RBRACKET : COLON : tokens) =
  case parseExprList tokens of
    Just (lhs, RESULT : rest) ->
      case parseExprList rest of
        Just (rhs, SEMICOLON : tokensRest) -> Just ((ruleName, (lhs, rhs)), tokensRest)
        _ -> Nothing
    _ -> Nothing
parseRule _ = Nothing

-- Proceseaza toate token-urile folosind functiile annterioare
processTokens :: [Token] -> ([(String, Sort)], [(String, Sort)], [Rule]) -> ([(String, Sort)], [(String, Sort)], [Rule])
processTokens [] (decls, vars, rules) = (decls, vars, rules)
processTokens tokens (decls, vars, rules) =
    case parseDecl tokens of
        Just (entry, rest) -> processTokens rest (entry : decls, vars, rules)
        Nothing -> case parseVar tokens of
            Just (var, rest) -> processTokens rest (decls, var : vars, rules)
            Nothing -> case parseRule tokens of
                Just (rule, rest) -> processTokens rest (decls, vars, rule : rules)
                Nothing -> processTokens (tail tokens) (decls, vars, rules)

generateSyntaxModule :: [(String, Sort)] -> [String] -> String
generateSyntaxModule entries sorts =
    unlines
        [ "module Syntax where",
        "",
        "import Data.Map (Map)",
        "import qualified Data.Map as Map",
        "",
        "data Sort = " ++ intercalate "\n          | " sortDefinitions,
        "          | SortFunction [Sort] Sort",
        "    deriving (Show, Eq)",
        "",
        "type AppTable = Map String Sort",
        "",
        "-- Tabelul de aplicatii",
        "initialAppTable :: AppTable",
        "initialAppTable = Map.fromList",
        "    [" ++ intercalate ", \n     " (map showEntry entries) ++ "\n    ]",
        ""
        ]
    where
        sortDefinitions = map toSortDefinition sorts
        toSortDefinition "Nat" = "Nat"
        toSortDefinition "List" = "List"

        showEntry (name, sort) = "(" ++ show name ++ ", " ++ show sort ++ ")"

generateComputeModule :: [(String, Sort)] -> [(String, ([String], [String]))] -> String
generateComputeModule entries rules =
    unlines
        [ "module Compute where",
        "",
        "import Syntax",
        "import Data.Map (Map)",
        "import qualified Data.Map as Map",
        "",
        "data Expr = Var String ",
        "          | App String [Expr]",
        "    deriving (Show, Eq)",
        "",
        "type VarTable = Map String Sort",
        "",
        "-- Tabelul de variabile",
        "initialVarTable :: VarTable",
        "initialVarTable = Map.fromList",
        "    [" ++ intercalate ", \n     " (map showEntry entries) ++ "\n    ]",
        "",
        "type Rule = (Expr, Expr)",
        "type RulesTable = Map String Rule",
        "",
        "-- Tabelul de reguli",
        "initialRulesTable :: RulesTable",
        "initialRulesTable = Map.fromList",
        "    [" ++ intercalate ", \n     " (map showRule rules) ++ "\n    ]",
        "",
        "-- Functia de parsare a unei liste de simboluri intr-o expresie de tip Expr",
        "parseExprFromList :: VarTable -> AppTable -> [String] -> Expr",
        "parseExprFromList varTable appTable tokens = fst $ parse tokens",
        "    where",
        "        parse :: [String] -> (Expr, [String])",
        "        parse [] = error \"Unexpected end of tokens\"",
        "        parse (t : ts)",
        "            | isVar t = (Var t, ts)",
        "            | otherwise = let (args, remainingTokens) = parseArgs (getArity t) ts",
        "                          in (App t args, remainingTokens)",
        "",
        "        isVar :: String -> Bool",
        "        isVar s = Map.member s varTable",
        "",
        "        getArity :: String -> Int",
        "        getArity s = case Map.lookup s appTable of",
        "            Just (SortFunction args _) -> length args",
        "            _ -> 0",
        "",
        "        parseArgs :: Int -> [String] -> ([Expr], [String])",
        "        parseArgs 0 ts = ([], ts)",
        "        parseArgs n ts = let (arg, ts') = parse ts",
        "                             (args, ts'') = parseArgs (n - 1) ts'",
        "                         in (arg : args, ts'')",
        ""
        ]
    where
        showEntry (name, sort) = "(" ++ show name ++ ", " ++ show sort ++ ")"
        showRule (name, (args, res)) = "(" ++ show name ++ ", (parseExprFromList initialVarTable initialAppTable [" ++ intercalate ", " (map show args) ++ "], parseExprFromList initialVarTable initialAppTable [" ++ intercalate ", " (map show res) ++ "]))"

-- Extrage expresia pe care vrem sa lucram 
rewrite :: String -> String
rewrite input =
  let searchStr = "rewrite using COMPUTE:"
      rest = dropWhile (not . isInfixOf searchStr) (lines input)
   in case rest of
        [] -> ""
        (line : _) -> let afterSearchStr = drop 1 (dropWhile (/= ':') line)
                          trimmed = dropWhile (== ' ') afterSearchStr
                          untilSemicolon = takeWhile (/= ';') trimmed
                      in untilSemicolon

main :: IO ()
main = do
    contents <- readFile "input.txt"
    let tokens = lexer contents
        sorts = collectSorts tokens
        (appEntries, varEntries, rulesEntries) = processTokens tokens ([], [], [])
        moduleSyntax = generateSyntaxModule appEntries sorts
    writeFile "Syntax.hs" moduleSyntax

    let moduleCompute = generateComputeModule varEntries rulesEntries
    writeFile "Compute.hs" moduleCompute

    let rewritten = rewrite contents
    writeFile "ruleToRewrite.txt" (filter (`notElem` "()") rewritten)



-- trebuie sa obtin urmatoarele:
-- result: succ (succ (succ zero))
-- rule name trace: succplusn, succplusn, zeroplusn
-- intermmediary terms: plus (succ (succ zero)) (succ zero), succ (plus (succ zero) (succ zero)), succ (succ (plus zero (succ zero))), succ (succ (succ zero))

