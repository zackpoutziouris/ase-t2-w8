module Polymorphism where

-- Don't import the 'fst', 'head', 'length' and 'last'
-- functions from the standard library, so that
-- we can redefine them in this file without
-- name clashes.
import Prelude hiding (fst, head, length, last)


intList :: [Int]
intList = [1, 2, 3, 4, 5]
     
doubleList :: [Double]
doubleList = [1.1, 2.2, 3.3, 4.4, 5.5]

aPair :: (Int, Char)
aPair = (3, 'C')

fst :: (a,b) -> a
fst (leftElement, rightElement) = leftElement

head :: [a] -> a
head (firstElement : restOfList) = firstElement

length :: [a] -> Int
length [] = 0
length (_ : restOfList) = 1 + length restOfList

tail :: [a] -> [a]
tail (x : xs) = xs

last :: [a] -> a
last (x : []) = x
last (x : xs) = last xs

safeHead :: [a] -> Maybe a
safeHead [] = Nothing
safeHead (firstElement : restOfList) =  Just firstElement

safeTail :: [a] -> Maybe [a]
safeTail [] = Nothing
safeTail (x : xs) = Just xs

safeLast :: [a] -> Maybe a
safeLast [] = Nothing
safeLast (x : []) = Just x
safeLast (x : xs) = safeLast xs

safeIndex :: [a] -> Int -> Maybe a
safeIndex [] indexNum = Nothing 
safeIndex (x : xs) 0 = Just x 
safeIndex (x : xs) n = 
    if n < 0 
        then Nothing
    else 
        safeIndex xs (n-1)
