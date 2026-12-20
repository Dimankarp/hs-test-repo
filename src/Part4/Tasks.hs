module Part4.Tasks where

import Util(notImplementedYet)
import Data.List

-- Перевёрнутый связный список -- хранит ссылку не на последующию, а на предыдущую ячейку
data ReverseList a = REmpty | (ReverseList a) :< a
infixl 5 :<

-- Функция-пример, делает из перевёрнутого списка обычный список
-- Использовать rlistToList в реализации классов запрещено =)
rlistToList :: ReverseList a -> [a]
rlistToList lst =
    reverse (reversed lst)
    where reversed REmpty = []
          reversed (init :< last) = last : reversed init

-- Реализуйте обратное преобразование
listToRlist :: [a] -> ReverseList a
listToRlist l = helper l REmpty  
    where helper [] rever = rever
          helper (h:t) rever = helper t (rever :< h)  

-- Реализуйте все представленные ниже классы (см. тесты)
instance Show a => Show (ReverseList a) where
    showsPrec d l = showParen (d > 5) $ showString "[" . showString (joinRev l) . showString "]" 
        where 
            joinRev (REmpty :< el) = show el
            joinRev REmpty = ""
            joinRev (h :< el) = joinRev h ++ "," ++ show el
    show l = showsPrec 0 l ""
instance Eq a => Eq (ReverseList a) where
    (==) REmpty REmpty = True
    (==) REmpty (h :< l) = False
    (==) (h :< l) REmpty = False
    (==) (h1 :< l1) (h2 :< l2) = l1 == l2 && h1 == h2

    (/=) x y = not $ (==) x y


instance Semigroup (ReverseList a) where
    (<>) a REmpty = a
    (<>) a ( h:< l) = a <> h :< l

    
instance Monoid (ReverseList a) where
    mempty = REmpty


instance Functor ReverseList where
    fmap f REmpty = REmpty
    fmap f (h :< l) = fmap f h :< f l

instance Applicative ReverseList where
  pure a = REmpty :< a
  (<*>) REmpty a = REmpty
  (<*>) a REmpty = REmpty
  (<*>) (fh:<fl) l = (fh <*> l) <> (fl <$> l)   
    
instance Monad ReverseList where
  (>>=) REmpty f = REmpty
  (>>=) (h:<l) f = (h >>= f) <> (f l)

