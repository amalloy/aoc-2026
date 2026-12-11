{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}

module Main where

import Control.Arrow ((&&&))
import Control.Monad (guard)
import qualified Data.Map.Strict as M

data Trace = Vertical | Horizontal | F | Seven | L | J
  deriving (Show, Eq, Enum, Bounded)
data Cell = Obstruction | Damaged | Known Trace
  deriving (Show, Eq)

data Connectedness = Connected | Blocked
  deriving (Show, Eq, Ord, Enum, Bounded)
type Constraint = Maybe Connectedness

data Pair a = Pair a a
  deriving (Eq, Ord, Show, Foldable, Functor)
type Coord = Pair Int
type Delta a = a
instance Applicative Pair where
  pure x = Pair x x
  Pair fx fy <*> Pair x y = Pair (fx x) (fy y)

type Board = M.Map Coord Cell
type Input = Board

north, south, east, west :: Delta Coord
north = Pair (-1) 0
south = Pair 1 0
east = Pair 0 1
west = Pair 0 (-1)
directions :: [Delta Coord]
directions = [north, south, east, west]
connections :: Trace -> Pair (Delta Coord)
connections = \case
  Vertical -> Pair north south
  Horizontal -> Pair east west
  F -> Pair east south
  Seven -> Pair west south
  L -> Pair north east
  J -> Pair north west

trace :: [Delta Coord] -> (Delta Coord -> [Delta Coord] -> Bool) -> Trace
trace dirs match = head $ do
  t <- [minBound..maxBound]
  let cs = connections t
  guard $ all (`match` dirs) cs
  pure t

infer :: M.Map Coord Cell -> Coord -> Cell -> Cell
infer g c Damaged = let constraints = M.fromListWith (<>) $ do
                          d <- directions
                          let c' = liftA2 (+) c d
                              imply s = [(s, [d])]
                          case M.lookup c' g of
                            Nothing -> imply Blocked
                            Just Damaged -> []
                            Just Obstruction -> imply Blocked
                            Just (Known t) | (fmap negate d) `elem` (connections t) -> imply Connected
                                           | otherwise -> imply Blocked
                        solutions = M.filter ((== 2) . length) constraints
                    in case M.assocs solutions of
                         ((connectedness, dirs):_) -> Known . trace dirs $ case connectedness of
                           Connected -> elem
                           Blocked -> notElem
                         _ -> Damaged
infer _ _ x = x

fixPoint :: Eq a => (a -> a) -> a -> a
fixPoint f x | x == x' = x
             | otherwise = fixPoint f x'
  where x' = f x

step :: M.Map Coord Cell -> M.Map Coord Cell
step g = M.mapWithKey (infer g) g

cost :: Coord -> Cell -> Int
cost (Pair y x) (Known t) = factor * case t of
  Vertical -> 2
  Horizontal -> 3
  F -> 5
  Seven -> 7
  L -> 11
  J -> 13
  where factor = y + 1 + (1000 * x)
cost _ _ = 0

part1 :: Input -> Int
part1 = sum . map (uncurry cost) . M.assocs . fixPoint step

part2 :: Input -> ()
part2 = const ()

prepare :: String -> Input
prepare s = M.fromList $ do
  (y, row) <- zip [0..] $ lines s
  (x, c) <- zip [0..] row
  pure (Pair y x, case c of
           '#' -> Obstruction
           '.' -> Damaged
           t -> Known $ case t of
             '|' -> Vertical
             '-' -> Horizontal
             'F' -> F
             '7' -> Seven
             'L' -> L
             'J' -> J
             x -> error [x])

main :: IO ()
main = print . (part1 &&& part2) . prepare =<< readFile "input.txt"
