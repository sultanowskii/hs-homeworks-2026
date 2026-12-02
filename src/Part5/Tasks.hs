module Part5.Tasks where

import Util(notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f acc [] = acc
myFoldl f acc (h:l) = myFoldl f (f acc h) l

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f acc [] = acc
myFoldr f acc (h:l) = f h (myFoldr f acc l)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f lst = myFoldr (\el acc -> f el : acc) [] lst

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f lst = myFoldr (\el acc -> f el ++ acc) [] lst

myConcat :: [[a]] -> [a]
myConcat lst = myConcatMap id lst

myReverse :: [a] -> [a]
myReverse lst = myFoldl (\acc el -> el : acc) [] lst

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p lst = myFoldr (\el acc -> if p el then el : acc else acc) [] lst

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p lst = myFoldr (\el (sat, unsat) -> if p el then (el : sat, unsat) else (sat, el : unsat)) ([], []) lst
