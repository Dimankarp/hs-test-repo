module Part7.Tests where

import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Part7.Parser


instance Arbitrary a => Arbitrary (Parser a) where
  arbitrary = Parser <$> arbitrary

equalParser p1 p2 s = runParser p1 s === runParser p2 s

prop_functor ::
  Blind (Parser Int) ->
  Fun Int Int ->
  Fun Int Int ->
  String ->
  Property
prop_functor (Blind p) (Fn f) (Fn g) s =
  (equalParser (fmap id p) (id p) s)
    .&&. (equalParser (fmap (f . g) p) (fmap f $ fmap g p) s)


prop_applicative ::
  Blind (Parser Int) ->
  Fun Int Int ->
  Fun Int Int ->
  String ->
  Property
prop_applicative (Blind p) (Fn f) (Fn g) s =
  (equalParser (pure id <*> p) p s) .&&.
  (equalParser (pure (.) <*> f <*> g <*> p) p s)    

-- Identity:
-- `pure`   `id`   `<*>`  v = v
-- Composition:
-- `pure`  (.)  `<*>`  u  `<*>`  v  `<*>`  w = u  `<*>`  (v  `<*>`  w)
-- Homomorphism:
-- `pure`  f  `<*>`   `pure`  x =  `pure`  (f x)
-- Interchange:
-- u  `<*>`   `pure`  y =  `pure`  ( `$`  y)  `<*>`  u