{-# OPTIONS_GHC -Wno-overlapping-patterns #-}
module Unification where

import Compute
import Data.List (intercalate)

unification :: Expr -> Expr -> Maybe [(Expr, Expr)]
unification (Var x) (Var y)
  | x /= y = Just [(Var x, Var y)]
  | otherwise = Just []
unification (Var x) (App f2 args2) = Just [(Var x, App f2 args2)]
unification (App f1 args1) (Var y) = Just [(Var y, App f1 args1)]
unification (App f1 args1) (App f2 args2)
  | f1 == f2 && length args1 == length args2 = unificationList args1 args2
  | otherwise = Nothing
unification _ _ = Nothing

unificationList :: [Expr] -> [Expr] -> Maybe [(Expr, Expr)]
unificationList [] [] = Just []
unificationList (a1 : args1) (a2 : args2) = do
  subst1 <- unification1 a1 a2
  subst2 <- unificationList args1 args2
  Just (subst1 ++ subst2)
unificationList _ _ = Nothing

unification1 :: Expr -> Expr -> Maybe [(Expr, Expr)]
unification1 (Var x) (Var y)
  | x /= y = Just [(Var x, Var y)]
  | otherwise = Just []
unification1 (Var x) (App f2 args2) = Just [(Var x, App f2 args2)]
unification1 (App f1 args1) (Var y) = Just [(Var y, App f1 args1)]
unification1 (App f1 args1) (App f2 args2)
  | f1 == f2 && length args1 == length args2 = unificationList args1 args2
  | f1 /= f2 = Just [(App f1 args1, App f2 args2)]
  | otherwise = Nothing
unification1 _ _ = Nothing
