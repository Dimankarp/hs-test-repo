{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Part7.Parser where

import Control.Applicative (Alternative (..))
import Data.Char (isSpace)

{-
Парсер представляет из себя функцию из входной строки в один из двух вариантов
1. Остаток строки после разбора и сам результат разбора
2. Строковую ошибку
-}
newtype Parser a = Parser {runParser :: String -> Either String (String, a)}

instance Functor Parser where
  fmap f p = Parser {runParser = (fmap (\(rest, val) -> (rest, f val))) . p.runParser}

instance Applicative Parser where
  pure val = Parser {runParser = (\s -> Right (s, val))}
  (<*>) :: Parser (a -> b) -> Parser a -> Parser b
  (<*>) Parser {runParser = f} Parser {runParser = a} =
    Parser
      { runParser = \s ->
          do
            (rest, func) <- f s
            (rest2, val) <- a rest
            pure (rest2, func val)
      }

instance Alternative Parser where
  (<|>) Parser {runParser = a} Parser {runParser = b} =
    Parser
      { runParser =
          ( \s -> case a s of
              Left _ -> b s
              Right res -> Right res
          )
      }
  empty = Parser {runParser = \s -> Left ""}

instance Monad Parser where
  (>>=) Parser {runParser = a} f =
    Parser
      { runParser =
          \s -> do
            (rest, val) <- a s
            (f val).runParser rest
      }

instance MonadFail Parser where
  fail msg = Parser $ \_ -> Left msg

-- | Проверяет что входная строка закончилась, иначе - ошибка
eofP :: Parser ()
eofP =
  Parser
    { runParser = \s -> case s of
        [] -> Right ([], ())
        _ -> Left "String is not empty"
    }

-- | Пытается прочитать заданный символ, если не получилось - ошибка
charP :: Char -> Parser ()
charP c =
  Parser
    { runParser = \s -> case s of
        (x : xs) | x == c -> Right (xs, ())
        _ -> Left $ "Failed to read char " ++ [c]
    }

-- | Пытается прочитать любой символ, если не получилось - ошибка
anyCharP :: Parser Char
anyCharP =
  Parser
    { runParser = \s -> case s of
        (x : xs) -> Right (xs, x)
        [] -> Left "String is empty"
    }

-- | Пытается прочитать заданную строку, если не получилось - ошибка
stringP :: String -> Parser ()
stringP s = foldr (\c acc -> (flip const) <$> charP c <*> acc) (pure ()) s

-- | Парсит 0 и больше раз `p` разделенный `sepP`.
sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sepP = sepBy1 p sepP <|> pure []

-- | Парсит 1 и больше раз `p` разделенный `sepP`.
sepBy1 :: Parser a -> Parser b -> Parser [a]
sepBy1 p sepP = (:) <$> p <*> ((sepP *> sepBy1 p sepP) <|> pure [])

-- | Парсит p, если не получилось возвращает дефолтное значение
optional :: a -> Parser a -> Parser a
optional def p = p <|> pure def

enclosed :: Parser a -> Char -> Char -> Parser a
enclosed p l r = charP l *> p <* charP r

stringUntil :: (Char -> Bool) -> Parser String
stringUntil p =
  Parser {runParser = \s -> helper s ""}
  where
    helper rest@(c : xs) acc
      | p c = helper xs (c : acc)
      | otherwise = Right (rest, reverse acc)
    helper [] acc = Right ([], reverse acc)

satisfy :: (Char -> Bool) -> Parser Char
satisfy p =
  Parser
    { runParser = \s -> case s of
        (x : xs) | p x -> Right (xs, x)
        _ -> Left "Predicate failed"
    }

spaces :: Parser String
spaces = stringUntil isSpace

token :: Parser a -> Parser a
token p = p <* spaces

symbol :: String -> Parser ()
symbol s = token (stringP s)

-- | Взято из гугла, как быть с левосторонней рекурсией
chainl1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainl1 p op = p >>= rest
  where
    rest x =
      ( do
          f <- op
          y <- p
          rest (f x y)
      )
        <|> pure x