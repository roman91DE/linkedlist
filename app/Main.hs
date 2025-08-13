{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use second" #-}
{-# HLINT ignore "Use first" #-}
{-# LANGUAGE InstanceSigs #-}

-- |
-- Module: Main
-- Description: Custom linked list implementation with fold operations
--
-- This module implements a custom List data type with various operations
-- including left/right folds, map, partition, reverse, and intercalate.
-- Demonstrates functional programming concepts and fold-based implementations.
module Main where

data List a = Empty | Cons a (List a)

instance (Show a) => Show (List a) where
  show :: Show a => List a -> String
  show = toString

instance (Eq a) => Eq (List a) where
  (==) :: Eq a => List a -> List a -> Bool
  Empty == Empty = True
  Empty == _ = False
  _ == Empty = False
  (h1 `Cons` t1) == (h2 `Cons` t2) = h1 == h2 && t1 == t2

fromBuiltin :: [a] -> List a
fromBuiltin = foldr Cons Empty

toString :: (Show a) => List a -> String
toString Empty = "[]"
toString nonEmpty = "[" <> toString' nonEmpty <> "]"
  where
    toString' :: (Show a) => List a -> String
    toString' Empty = undefined
    toString' (h `Cons` Empty) = show h
    toString' (h `Cons` t) = show h <> "," <> toString' t

foldLeft :: (b -> a -> b) -> b -> List a -> b
foldLeft _ acc Empty = acc
foldLeft f acc (h `Cons` t) =
  let newAcc = f acc h
   in foldLeft f newAcc t

foldRight :: (a -> b -> b) -> b -> List a -> b
foldRight _ acc Empty = acc
foldRight f acc (h `Cons` t) =
  let suspended = f h
   in suspended (foldRight f acc t)

mapFunc :: (a -> b) -> List a -> List b
mapFunc _ Empty = Empty
mapFunc f (h `Cons` t) = f h `Cons` mapFunc f t

partitionByPredicate :: (a -> Bool) -> List a -> (List a, List a)
partitionByPredicate _ Empty = (Empty, Empty)
partitionByPredicate p xs = foldRight f (Empty, Empty) xs
  where
    f x acc
      | p x = (x `Cons` fst acc, snd acc)
      | otherwise = (fst acc, x `Cons` snd acc)

reverseList :: List a -> List a
reverseList Empty = Empty
reverseList xs = foldLeft f Empty xs
  where
    f acc x = x `Cons` acc

intersperseSep :: a -> List a -> List a
intersperseSep sep = foldRight f Empty
  where
    f x acc = case acc of
      Empty -> x `Cons` Empty
      _ -> x `Cons` (sep `Cons` acc)

getHead :: List a -> Maybe a
getHead Empty = Nothing
getHead (x `Cons` _) = Just x

zipLists :: (a -> b -> c) -> List a -> List b -> List c
zipLists _ Empty _ = Empty
zipLists _ _ Empty = Empty
zipLists f (h `Cons` t) (h' `Cons` t') = f h h' `Cons` zipLists f t t'

getLength :: List a -> Integer
getLength =
  let f _ acc = acc + 1
   in foldRight f 0

iloc :: Integer -> List a -> Maybe a
iloc _ Empty = Nothing
iloc idx (h `Cons` t)
  | idx < 0 = Nothing
  | idx == 0 = Just h
  | otherwise = iloc (idx - 1) t

appendList :: List a -> List a -> List a
appendList Empty l2 = l2
appendList l1 Empty = l1
appendList (h `Cons` t) second = h `Cons` appendList t second

removeDups :: (Eq a) => List a -> List a
removeDups Empty = Empty
removeDups lst@(_ `Cons` Empty) = lst
removeDups lst = helper lst Nothing
  where
    helper :: (Eq a) => List a -> Maybe a -> List a
    helper Empty _ = Empty
    helper (h `Cons` t) buffer = case buffer of
      Nothing -> h `Cons` helper t (Just h)
      Just b ->
        if b == h
          then helper t (Just b)
          else h `Cons` helper t (Just h)

l :: List Integer
l = fromBuiltin [2 ^ n | n <- [1 .. 10] :: [Integer]]


main :: IO ()
main = do
  print l
  print $ l
  print $ foldLeft (+) 0 l
  print $ foldRight (+) 0 l
  print $ fst $ partitionByPredicate (> 10) l
  print $ snd $ partitionByPredicate (> 10) l
  print $ reverseList l
  print $ intersperseSep 42 l