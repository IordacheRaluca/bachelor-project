import Data.List (intercalate)


data Expr = Nr Int              -- Valori numerice
          | Var String          -- Variabile
          | App String [Expr]   -- Aplicatii de functii
    deriving (Show, Eq) 


-- t3 = f(a, b)
t3 :: Expr
t3 = App "f" [Var "a", Var "b"]
-- t4 = f(c, d)
t4 :: Expr
t4 = App "f" [Var "c", Var "d"]

-- t5 = m(a, b)
t5 :: Expr
t5 = App "m" [Var "a", Var "b"]
-- t6 = n(c, d)
t6 :: Expr
t6 = App "n" [Var "c", Var "d"]

-- t7 = f(h(2), y)
t7 :: Expr
t7 = App "f" [App "h" [Nr 2], Var "y"]
-- t8 = f(g(x), 3)
t8 :: Expr
t8 = App "f" [App "g" [Var "x"], Nr 3]

-- t9  = f(h(4), y)
t9 :: Expr
t9 = App "f" [App "h" [Nr 4], Var "y"]
-- t10 = f(h(x), 5)
t10 :: Expr
t10 = App "f" [App "h" [Var "x"], Nr 5]

-- t11 = f(y, h(6))
t11 :: Expr
t11 = App "f" [Var "y", App "h" [Nr 6]]
-- t12 = f(g(x), z)
t12 :: Expr
t12 = App "f" [App "g" [Var "x"], Var "z"]


unification :: Expr -> Expr -> Maybe [(Expr, Expr)]
unification (Var x) (Var y) 
    | x /= y = Just [(Var x, Var y)]
    | otherwise = Just []
unification (Nr x) (Var y) = Just [(Var y, Nr x)]
unification (Var x) (Nr y) = Just [(Var x, Nr y)]
unification (Var x) (App f2 args2) = Just [(Var x, App f2 args2)]
unification (Nr x) (App f2 args2) = Just [(App f2 args2, Nr x)]
unification (App f1 args1) (Var y) = Just [(Var y, App f1 args1)]
unification (App f1 args1) (Nr y) = Just [(App f1 args1, Nr y)]
unification (App f1 args1) (App f2 args2) 
    | f1 == f2 && length args1 == length args2 = unificationList args1 args2
    | otherwise = Nothing
unification _ _ = Nothing

unification1 :: Expr -> Expr -> Maybe [(Expr, Expr)]
unification1 (Var x) (Var y)
    | x /= y = Just [(Var x, Var y)]
    | otherwise = Just []
unification1 (Nr x) (Var y) = Just [(Var y, Nr x)]
unification1 (Var x) (Nr y) = Just [(Var x, Nr y)]
unification1 (Var x) (App f2 args2) = Just [(Var x, App f2 args2)]
unification1 (Nr x) (App f2 args2) = Just [(App f2 args2, Nr x)]
unification1 (App f1 args1) (Var y) = Just [(Var y, App f1 args1)]
unification1 (App f1 args1) (Nr y) = Just [(App f1 args1, Nr y)]
unification1 (App f1 args1) (App f2 args2)
    | f1 == f2 && length args1 == length args2 = unificationList args1 args2
    | f1 /= f2 = Just [(App f1 args1, App f2 args2)]
    | otherwise = Nothing
unification1 _ _ = Nothing

unificationList :: [Expr] -> [Expr] -> Maybe [(Expr, Expr)]
unificationList [] [] = Just []
unificationList (a1 : args1) (a2 : args2) = do
    subst1 <- unification1 a1 a2
    subst2 <- unificationList args1 args2
    Just (subst1 ++ subst2)
unificationList _ _ = Nothing

printSubstitution :: Maybe [(Expr, Expr)] -> IO () 
printSubstitution (Nothing) = putStrLn "Nu este posibila!"
printSubstitution (Just args) = do
    putStr "{"
    printTuples args
    putStrLn "}"

printTuples :: [(Expr, Expr)] -> IO ()
printTuples [] = putStr ""
printTuples [(a, b)] = do
    putStr (printExpr a ++ " = " ++ printExpr b)
printTuples ((a, b):args) = do
    putStr (printExpr a ++ " = " ++ printExpr b ++ ", ")
    printTuples args
 
printExpr :: Expr -> String
printExpr (Var x) = x
printExpr (Nr x) = show x
printExpr (App f args) = f ++ "(" ++ printArg args ++ ")"

printArg :: [Expr] -> String
printArg args = intercalate ", " (map printExpr args)

main :: IO ()
main = do
    putStr "Termenul 3 este: "
    print (printExpr t3)
    putStr "Termenul 4 este: "
    print (printExpr t4)
    putStr "Sigma = "
    printSubstitution $ unification t3 t4
    putStrLn " "
    
    putStr "Termenul 5 este: "
    print (printExpr t5)
    putStr "Termenul 6 este: "
    print (printExpr t6)
    putStr "Sigma = "
    printSubstitution $ unification t5 t6
    putStrLn " "

    putStr "Termenul 7 este: "
    print (printExpr t7)
    putStr "Termenul 8 este: "
    print (printExpr t8)
    putStr "Sigma = "
    printSubstitution $ unification t7 t8
    putStrLn " "

    putStr "Termenul 9 este:  "
    print (printExpr t9)
    putStr "Termenul 10 este: "
    print (printExpr t10)
    putStr "Sigma = "
    printSubstitution $ unification t9 t10
    putStrLn " "
    
    putStr "Termenul 11 este: "
    print (printExpr t11)
    putStr "Termenul 12 este: "
    print (printExpr t12)
    putStr "Sigma = "
    printSubstitution $ unification t11 t12
    putStrLn " "
    

