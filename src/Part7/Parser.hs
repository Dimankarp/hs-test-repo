{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Part7.Parser where

import Control.Applicative (Alternative (..))
import Util (notImplementedYet)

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
