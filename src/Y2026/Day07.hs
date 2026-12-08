{-# LANGUAGE TypeFamilies #-}

module Y2026.Day07 (runner) where

import Control.Applicative (Alternative ((<|>)), some)
import Data.Char (isAsciiUpper)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ratio (denominator, numerator)
import Helpers.Grid (Point (Point), midpoint, project, (<+>), (<->))
import Helpers.Parse (Parse (parser), satisfy, sepLines, string)
import Helpers.Runner (DayRunner, Run (Answer1, Answer2, rPart1, rPart2), mkRunner)

runner :: DayRunner
runner = mkRunner @Instructions

instance Run Instructions where
  type Answer1 Instructions = Point
  type Answer2 Instructions = Point
  rPart1 = solveFor (Location "SHOVEL")
  rPart2 = solveFor (Location "X")

newtype Location = Location String deriving (Show, Eq, Ord)

instance Parse Location where
  parser = Location <$> some (satisfy isAsciiUpper)

type PointMap = Map Location Point

data Constraint
  = Offset Location Point Location -- l = a + p
  | Mid Location Location Location -- l = midpoint a b
  deriving (Show, Eq)

data Instruction = Known Location Point | Constraint Constraint deriving (Show, Eq)

instance Parse Instruction where
  parser = do
    l <- parser <* string " is "
    Known l <$> (string "at " *> parser)
      <|> Constraint <$> (Mid l <$> (string "between " *> parser) <*> (string " and " *> parser))
      <|> Constraint <$> (Offset l <$> parser <*> (string " from " *> parser))

data Instructions = Instructions PointMap [Constraint] deriving (Show, Eq)

instance Parse Instructions where
  parser = toInstructions <$> sepLines parser

toInstructions :: [Instruction] -> Instructions
toInstructions instructions = Instructions knownPoints constraints
  where
    knownPoints = Map.fromList [(l, p) | Known l p <- instructions]
    constraints = cs ++ sameMidpoints cs
      where
        cs = [c | Constraint c <- instructions]

sameMidpoints :: [Constraint] -> [Constraint]
sameMidpoints cs =
  concat [zipWith (\x y -> Offset x (Point 0 0) y) ls (drop 1 ls) | ls <- Map.elems groups]
  where
    groups = Map.fromListWith (++) [(endpoints a b, [l]) | Mid l a b <- cs]
    endpoints a b = (min a b, max a b)

-- c·X + (kx, ky), where X is the unknown point
data Expr = Expr Rational Rational Rational deriving (Show, Eq)

constE :: Point -> Expr
constE (Point x y) = Expr 0 (fromIntegral x) (fromIntegral y)

varE :: Expr
varE = Expr 1 0 0

addE, subE :: Expr -> Expr -> Expr
addE (Expr c x y) (Expr c' x' y') = Expr (c + c') (x + x') (y + y')
subE (Expr c x y) (Expr c' x' y') = Expr (c - c') (x - x') (y - y')

scaleE :: Rational -> Expr -> Expr
scaleE s (Expr c x y) = Expr (s * c) (s * x) (s * y)

midE :: Expr -> Expr -> Expr
midE a b = scaleE (1 / 2) (addE a b)

-- Two expressions for the same location: if they depend on X differently,
-- that's an equation we can solve for X (Left). Otherwise, nothing new (Right []).
check :: Expr -> Expr -> Either Point [(Location, Expr)]
check (Expr c1 x1 y1) (Expr c2 x2 y2)
  | c1 == c2 = Right []
  | otherwise = Left (Point (toInt ((x2 - x1) / d)) (toInt ((y2 - y1) / d)))
  where
    d = c1 - c2
    toInt r
      | denominator r == 1 = fromInteger (numerator r)
      | otherwise = error ("X is not on the grid: " ++ show r)

deriveE :: Map Location Expr -> Constraint -> Either Point [(Location, Expr)]
deriveE known (Offset l p a) =
  case (Map.lookup l known, Map.lookup a known) of
    (Nothing, Just ea) -> Right [(l, addE ea (constE p))]
    (Just el, Nothing) -> Right [(a, subE el (constE p))]
    (Just el, Just ea) -> check el (addE ea (constE p))
    _ -> Right []
deriveE known (Mid l a b) =
  case (Map.lookup l known, Map.lookup a known, Map.lookup b known) of
    (Nothing, Just ea, Just eb) -> Right [(l, midE ea eb)]
    (Just el, Nothing, Just eb) -> Right [(a, subE (scaleE 2 el) eb)]
    (Just el, Just ea, Nothing) -> Right [(b, subE (scaleE 2 el) ea)]
    (Just el, Just ea, Just eb) -> check el (midE ea eb)
    _ -> Right []

solveFor :: Location -> Instructions -> Point
solveFor x (Instructions known cs)
  | Just p <- Map.lookup x known = p
  | otherwise = go (Map.insert x varE (Map.map constE known))
  where
    go exprs = case concat <$> traverse (deriveE exprs) cs of
      Left p -> p
      Right [] -> error ("Could not determine " ++ show x)
      Right new -> go (Map.union exprs (Map.fromList new))