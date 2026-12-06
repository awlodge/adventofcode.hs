{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

module Helpers.Parse (Parse (..), parse, Parser (..), parseAll, char, digit, string) where

import Control.Applicative (Alternative (empty, (<|>)), many)
import qualified Data.Bifunctor
import Data.Char
import Data.Maybe (fromMaybe, listToMaybe)

class Parse a where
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

instance Parse Integer where
  parser = Parser (listToMaybe . reads)

string :: String -> Parser String
string = traverse char
