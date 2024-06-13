module AplicareReguli where
import Compute
import Syntax
import Unificare
import qualified Data.Map as Map
import Data.Char (isSpace)
import Data.List (intercalate)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)

-- Definirea structurilor pentru Zipper
data Context = Top
    | AppLeft String [Expr] Context [Expr]
    | AppRight String Expr [Expr] Context [Expr]
    deriving (Show)

type Zipper = (Expr, Context)

-- Functii pentru navigarea si modificarea Zipper
goDown :: Zipper -> Maybe Zipper
goDown (App f (arg : args), ctx) = Just (arg, AppLeft f [] ctx args)
goDown _ = Nothing

goRight :: Zipper -> Maybe Zipper
goRight (expr, AppLeft f ls ctx (r : rs)) = Just (r, AppRight f expr ls ctx rs)
goRight _ = Nothing

goUp :: Zipper -> Maybe Zipper
goUp (expr, AppLeft f ls ctx rs) = Just (App f (reverse ls ++ (expr : rs)), ctx)
goUp (expr, AppRight f l ls ctx rs) = Just (App f (reverse ls ++ (l : expr : rs)), ctx)
goUp _ = Nothing

topMost :: Zipper -> Zipper
topMost (expr, Top) = (expr, Top)
topMost z = case goUp z of
    Just z' -> topMost z'
    Nothing -> z

modify :: (Expr -> Expr) -> Zipper -> Zipper
modify f (expr, ctx) = (f expr, ctx)

zipperExpr :: Expr -> Zipper
zipperExpr expr = (expr, Top)

-- Functia care afiseaza tabelul de reguli
printRulesTable :: RulesTable -> IO ()
printRulesTable rulesTable = do
    putStrLn "---------------------"
    mapM_ printRuleEntry (Map.toList rulesTable)
    putStrLn "---------------------"

-- Functia care afiseaza o regula din tabelul de reguli
printRuleEntry :: (String, (Expr, Expr)) -> IO ()
printRuleEntry (name, (lhs, rhs)) = do
    putStrLn $ "Regula " ++ name ++ ": " ++ printExpr lhs ++ " => " ++ printExpr rhs

-- Functia care tranforma o expresie intr-un string usor de citit
printExpr :: Expr -> String
printExpr s = prettyPrint (removeSpaceBeforeClose (prettyPrintExpr s))
    where
    prettyPrintExpr :: Expr -> String
    prettyPrintExpr (Var x) = x
    prettyPrintExpr (App f args)
        | not (null args) = f ++ " " ++ unwords (map (\arg -> " (" ++ prettyPrintExpr arg ++ ")") args)
        | null args       = f ++ " " ++ unwords (map prettyPrintExpr args)
    
    -- Functia care elimina spatiile urmate de ')'
    removeSpaceBeforeClose :: String -> String
    removeSpaceBeforeClose [] = []
    removeSpaceBeforeClose [x] = [x]
    removeSpaceBeforeClose (x : y : xs)
        | x == ' ' && y == ')' = y : removeSpaceBeforeClose xs
        | otherwise = x : removeSpaceBeforeClose (y : xs)

    -- Functii ce sterge parantezele in plus
    prettyPrint :: String -> String
    prettyPrint = unwords . map removeRedundantParens . words
    
    removeRedundantParens :: String -> String
    removeRedundantParens s
        | length s >= 3 && head s == '(' && last s == ')' && not (any isSpace (tail (init s))) = tail (init (filter (/= ' ') s))
        | otherwise = s

-- Functia de aplicare a substitutiilor asupra unei expresii
applySubstitution :: [(Expr, Expr)] -> Expr -> Expr
applySubstitution subs expr = case expr of
    Var x -> case findSubstitution (Var x) subs of
        Just e -> e
        Nothing -> Var x
    App f args -> App f (map (applySubstitution subs) args)

findSubstitution :: Expr -> [(Expr, Expr)] -> Maybe Expr
findSubstitution _ [] = Nothing
findSubstitution key ((k, v) : rest) = if key == k then Just v else findSubstitution key rest

-- Functia care aplica regulile pe o expresie pana cand nu mai este posibil
applyRulesRecursive :: Bool -> Expr -> RulesTable -> IO ()
applyRulesRecursive debug expr rulesTable = do
    newExpr <- applyRulesRecursive' debug expr rulesTable
    if newExpr == expr
        then putStrLn $ "Expresia finala este:   " ++ printExpr expr ++ "\n"
        else applyRulesRecursive debug newExpr rulesTable

-- Functia recursiva care aplica regulile pe expresie
applyRulesRecursive' :: Bool -> Expr -> RulesTable -> IO Expr
applyRulesRecursive' debug expr rulesTable = do
    result <- applyRules debug (zipperExpr expr) rulesTable
    case result of
        Just newExpr -> applyRulesRecursive' debug newExpr rulesTable
        Nothing -> return expr

-- Functiile care aplica regulile de mai multe ori pana cand nu mai este posibil
applyRules :: Bool -> Zipper -> RulesTable -> IO (Maybe Expr)
applyRules debug z rulesTable = do
    result <- applyRules' debug z rulesTable
    case result of
        Just newZipper -> return (Just (fst (topMost newZipper)))
        Nothing -> return Nothing

applyRules' :: Bool -> Zipper -> RulesTable -> IO (Maybe Zipper)
applyRules' debug z rulesTable = case chooseCorrectRule (fst z) rulesTable of
    Just (ruleName, (lhs, rhs)) -> do
        case unification (fst z) lhs of
            Just sigma -> do
                if debug then do
                    putStrLn $ "Regula " ++ ruleName ++ ":   " ++ printExpr lhs ++ " => " ++ printExpr rhs
                    putStrLn $ "Substitutia sigma:    " ++ prettyPrintSubstitution sigma
                    let newExpr = applySubstitution sigma rhs
                    putStrLn $ "Expresia rezultata: " ++ printExpr newExpr ++ "\n"
                    return (Just (modify (const newExpr) z))
                else do
                    let newExpr = applySubstitution sigma rhs
                    return (Just (modify (const newExpr) z))
            Nothing -> continue z
    Nothing -> continue z
    where
        continue z' = case goDown z' of
            Just downZ -> do
                result <- applyRules' debug downZ rulesTable
                case result of
                    Just _ -> return result
                    Nothing -> case goRight z' of
                        Just rightZ -> applyRules' debug rightZ rulesTable
                        Nothing -> return Nothing
            Nothing -> case goRight z' of
                Just rightZ -> applyRules' debug rightZ rulesTable
                Nothing -> return Nothing

-- Functia care alege regula potrivita care poate fi aplicata pe expresia data
chooseCorrectRule :: Expr -> RulesTable -> Maybe (String, (Expr, Expr))
chooseCorrectRule expr rulesTable = listToMaybe $ mapMaybe checkRule $ Map.toList rulesTable
    where
        checkRule :: (String, (Expr, Expr)) -> Maybe (String, (Expr, Expr))
        checkRule (ruleName, (lhs, rhs)) = if matchExpr lhs expr then Just (ruleName, (lhs, rhs)) else Nothing

        matchExpr :: Expr -> Expr -> Bool
        matchExpr (Var _) _ = True
        matchExpr (App f1 args1) (App f2 args2) = f1 == f2 && all (uncurry matchExpr) (zip args1 args2)
        matchExpr _ _ = False

-- Functia care afiseaza substitutiile intr-un format lizibil
prettyPrintSubstitution :: [(Expr, Expr)] -> String
prettyPrintSubstitution sigma = intercalate "\n                      " $ map prettyPrintSubst sigma
    where
        prettyPrintSubst (var, repl) = printExpr var ++ " := " ++ printExpr repl
