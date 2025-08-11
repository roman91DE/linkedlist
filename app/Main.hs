{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use second" #-}
{-# HLINT ignore "Use first" #-}

{-|
Module: Main
Description: Custom linked list implementation with fold operations

This module implements a custom List data type with various operations
including left/right folds, map, partition, reverse, and intercalate.
Demonstrates functional programming concepts and fold-based implementations.
-}

module Main where

data List a = Empty | Cons a (List a)
  deriving (Show)

fromBuiltin :: [a] -> List a
fromBuiltin = foldr Cons Empty

toString :: (Show a) => List a -> String
toString Empty = "[]"
toString nonEmpty = "[" <> toString' nonEmpty <> "]"
  where
    toString' :: (Show a) => List a -> String
    toString' Empty = undefined
    toString' (Cons h Empty) = show h
    toString' (Cons h t) = show h <> "," <> toString' t

foldLeft :: (b -> a -> b) -> b -> List a -> b
foldLeft _ acc Empty = acc
foldLeft f acc (Cons h t) =
  let newAcc = f acc h
   in foldLeft f newAcc t

foldRight :: (a -> b -> b) -> b -> List a -> b
foldRight _ acc Empty = acc
foldRight f acc (Cons h t) =
  let suspended = f h
   in suspended (foldRight f acc t)

mapFunc :: (a -> b) -> List a -> List b
mapFunc _ Empty = Empty
mapFunc f (Cons h t) = Cons (f h) (mapFunc f t)

partitionByPredicate :: (a -> Bool) -> List a -> (List a, List a)
partitionByPredicate _ Empty = (Empty, Empty)
partitionByPredicate p xs = foldRight f (Empty, Empty) xs
  where
    f x acc
      | p x = (Cons x (fst acc), snd acc)
      | otherwise = (fst acc, Cons x (snd acc))

reverseList :: List a -> List a
reverseList Empty = Empty
reverseList xs = foldLeft f Empty xs
  where
    f acc x = Cons x acc

intercalateSep :: a -> List a -> List a
intercalateSep sep = foldRight f Empty
  where
    f x acc = case acc of
      Empty -> Cons x Empty
      _ -> Cons x (Cons sep acc)



l :: List Integer
l = fromBuiltin [2 ^ n | n <- [1 .. 10] :: [Integer]]

main :: IO ()
main = do
  print l
  print $ toString l
  print $ foldLeft (+) 0 l
  print $ foldRight (+) 0 l
  print $ toString $ fst $ partitionByPredicate (> 10) l
  print $ toString $ snd $ partitionByPredicate (> 10) l
  print $ toString $ reverseList l
  print $ toString $ intercalateSep 42 l