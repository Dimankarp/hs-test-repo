module Part5.Tasks where

import Util(notImplementedYet)
import Part4.Tasks (ReverseList(REmpty))

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl f b [] = b  
myFoldl f b (h:t) = myFoldl f (f b h) t

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr f b [] = b
myFoldr f b (h:t) = f h $ myFoldr f b t

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f l = myFoldr (\el b -> f el : b) [] l

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f l =  myFoldr ((++) . f) [] l

myConcat :: [[a]] -> [a]
myConcat l = myFoldr (++) [] l 

myReverse :: [a] -> [a]
myReverse l = myFoldl (flip (:)) [] l

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p l = myFoldr (\x b -> if p x then x : b else b) [] l 

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p l = myFoldr (\x (t, f) -> if p x then (x : t, f) else (t, x : f)) ([], []) l 

