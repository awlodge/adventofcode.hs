{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

module Helpers.Parse
  ( Parse (..),
    parse,
    Parser (..),
    parseAll,
    satisfy,
    char,
    digit,
    string,
    sepBy,
    sepWords,
    sepLines,
  )
where

import Control.Applicative (Alternative (empty, some, (<|>)), many)
import qualified Data.Bifunctor
import Data.Char (isDigit, isSpace)
import Data.Maybe (fromMaybe)

class Parse a where
  {-# MINIMAL parser | tryParse #-}
  parser :: Parser a
  parser = Parser (fmap (,"") . tryParse)
  tryParse :: String -> Maybe a
  tryParse = parseAll parser

parse :: (Parse a) => String -> a
parse = fromMaybe (error "Parse failed") . parseAll parser

newtype Parser a = Parser {runParser :: String -> Maybe (a, String)}

parseAll :: Parser a -> String -> Maybe a
parseAll p s = case runParser (p <* many (satisfy isSpace)) s of
  Just (x, "") -> Just x
  _ -> Nothing

instance Functor Parser where
  fmap f (Parser p) = Parser (fmap (Data.Bifunctor.first f) . p)

instance Applicative Parser where
  pure x = Parser (\input -> Just (x, input))
  Parser p <*> Parser q = Parser $ \input -> do
    (f, rest) <- p input
    (x, rest') <- q rest
    pure (f x, rest')

instance Monad Parser where
  Parser p >>= f = Parser $ \input -> do
    (x, rest) <- p input
    runParser (f x) rest

instance Alternative Parser where
  empty = Parser (const Nothing)
  Parser p <|> Parser q = Parser $ \input -> p input <|> q input

satisfy :: (Char -> Bool) -> Parser Char
satisfy ok = Parser $ \case
  (x : xs) | ok x -> Just (x, xs)
  _ -> Nothing

char :: Char -> Parser Char
char c = satisfy (== c)

digit :: Parser Char
digit = satisfy isDigit

signed :: (Read a, Num a) => Parser a
signed = sign <*> (read <$> some digit)
  where
    sign = negate <$ char '-' <|> id <$ char '+' <|> pure id

instance Parse Integer where
  parser = signed

instance Parse Int where
  parser = signed

instance Parse Char where
  parser = satisfy (const True)

string :: String -> Parser String
string = traverse char

sepBy :: Parser a -> Parser b -> Parser [a]
sepBy p sep = ((:) <$> p <*> many (sep *> p)) <|> pure []

sepWords :: Parser a -> Parser [a]
sepWords p = p `sepBy` some (satisfy isSpace)

sepLines :: Parser a -> Parser [a]
sepLines p = p `sepBy` char '\n'