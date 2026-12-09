module Part3.Tasks where

import Util (notImplementedYet)
import Data.List (find, sort, group, groupBy)
import Data.Char (digitToInt)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = f n : (finc f $ n + 1) 

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : (ff f $ f x) 
-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq l = snd $ foldl' max (0, 0) groups
    where groups = map (\x -> (length x, digitToInt $ head x)) $ group $ sort $ concat $ map show l

-- Тяжело без хэшсетов...
uniqHelper :: Eq t => [t] -> [t] -> [t]
uniqHelper cur (h:t) = if find ( == h) cur /= Nothing
    then uniqHelper cur t 
    else uniqHelper newCur t  
        where newCur = concat [cur, [h]]
uniqHelper cur [] = cur
-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq l = uniqHelper [] l

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f l = map (\ts -> (fst $ head ts, map snd ts)) $ groupBy (\x y -> fst x == fst y) $ map (\x -> (f x, x)) l
