module AplicareReguli where
import Compute
import Syntax
import Unificare
import qualified Data.Map as Map
import Data.List (intercalate)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Control.Monad (zipWithM)

-- Funcția care afișează tabelul de reguli
printRulesTable :: RulesTable -> IO ()
printRulesTable rulesTable = do
    putStrLn "---------------------"
    mapM_ printRuleEntry (Map.toList rulesTable)
    putStrLn "---------------------"

-- Funcția care afișează o regula din tabelul de reguli
printRuleEntry :: (String, (Expr, Expr)) -> IO ()
printRuleEntry (name, (lhs, rhs)) = do
    putStrLn $ "Regula " ++ name ++ ": " ++ prettyPrintExpr lhs ++ " => " ++ prettyPrintExpr rhs

-- Funcția care afișează frumos o expresie
prettyPrintExpr :: Expr -> String
prettyPrintExpr (Var x) = "Var " ++ x
prettyPrintExpr (App f args) = "App " ++ f ++ " [" ++ intercalate ", " (map prettyPrintExpr args) ++ "]"

-- Funcția de aplicare a substituțiilor asupra unei expresi
applySubstitution :: [(Expr, Expr)] -> Expr -> Expr
applySubstitution subs expr = case expr of
    Var x -> case findSubstitution (Var x) subs of
        Just e -> e
        Nothing -> Var x
    App f args -> App f (map (applySubstitution subs) args)


findSubstitution :: Expr -> [(Expr, Expr)] -> Maybe Expr
findSubstitution _ [] = Nothing
findSubstitution key ((k, v) : rest) = if key == k then Just v else findSubstitution key rest

{--
-- Am adaugat functia pentru ca nu vedea ca am pus deriving Eq la data Expr din Compute
-- Functie care verifica daca doua expresii sunt egale
compareExpressions :: Expr -> Expr -> Bool
compareExpressions (Var x) (Var y) = x == y
compareExpressions (App f1 args1) (App f2 args2) =
  f1 == f2 && length args1 == length args2 && all (uncurry compareExpressions) (zip args1 args2)
compareExpressions _ _ = False
--}

main :: IO ()
main = do

    input <- readFile "ruleToRewrite.txt"
    let varTable = initialVarTable
        appTable = initialAppTable
        rulesTable = initialRulesTable
        rule = words input
        expr = parseExprFromList varTable appTable rule

    putStrLn $ "Expresia este: " ++ prettyPrintExpr expr
    putStrLn "Tablelul de reguli este: "
    printRulesTable initialRulesTable
    -- Unificarea expresiei cu fiecare regulă
    applyRulesRecursive expr initialRulesTable

-- Funcția care aplică regulile pe o expresie până când nu mai este posibil
applyRulesRecursive :: Expr -> RulesTable -> IO ()
applyRulesRecursive expr rulesTable = do
    putStrLn $ "Aplicarea regulilor pe: " ++ prettyPrintExpr expr
    newExpr <- applyRulesRecursive' expr rulesTable
    if newExpr == expr
        then putStrLn "Nu s-au mai gasit alte reguli aplicabile."
        else applyRulesRecursive newExpr rulesTable

-- Funcția recursivă care aplică regulile pe expresie
applyRulesRecursive' :: Expr -> RulesTable -> IO Expr
applyRulesRecursive' expr rulesTable = do
    result <- applyRules expr rulesTable
    case result of
        Just newExpr -> applyRulesRecursive' newExpr rulesTable
        Nothing -> return expr

-- Funcția care aplică regulile de mai multe ori până când nu mai este posibil
applyRules :: Expr -> RulesTable -> IO (Maybe Expr)
applyRules expr rulesTable =
    case chooseCorrectRule expr rulesTable of
        Just (ruleName, (lhs, rhs)) -> do
            case unification expr lhs of
                Just sigma -> do
                    putStrLn $ "Regula " ++ ruleName ++ ":       " ++ prettyPrintExpr lhs ++ " => " ++ prettyPrintExpr rhs
                    putStrLn $ "Substitutia sigma: " ++ prettyPrintSubstitution sigma
                    let newExpr = applySubstitution sigma rhs
                    putStrLn $ "Expresia rezultata: " ++ prettyPrintExpr newExpr
                    return (Just newExpr)
                Nothing -> return Nothing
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

-- Funcția care afișează substituțiile într-un format lizibil
prettyPrintSubstitution :: [(Expr, Expr)] -> String
prettyPrintSubstitution sigma = intercalate ", \n                   " $ map prettyPrintSubst sigma
    where
        prettyPrintSubst (var, repl) = prettyPrintExpr var ++ " := " ++ prettyPrintExpr repl
