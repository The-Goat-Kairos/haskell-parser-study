{-# LANGUAGE FlexibleContexts #-}

module Day3 (run) where

import           Text.Parser.Combinators.Char
import           Text.Parser.Error.SimpleError (SimpleError (..), getMessages,
                                                printError)
import           Text.Parser.Types             (Parser (..))
import           Text.Parser.Stream            (eof)

import           Control.Applicative
import           Control.Monad.Identity        (Identity)
import           Text.Parser.Combinators.Combinators (sepBy1)
import           Text.Parser.Util              (parseFile)

import           Data.Set                      (Set)
import qualified Data.Set                      as Set


type P a = Parser String (SimpleError String) Identity a

type Coord = (Int, Int)          -- (row, col)
type Grid  = Set Coord           -- only the positions that contain '#'
type Vec   = (Int, Int)

parseGrid :: P Grid
parseGrid = do
  rows <- sepBy1 (some $ char '.' <|> char '#') endOfLine
  pure $ Set.fromList
    [ (r, c) | (r, row) <- zip [0..] rows
                , (c, cell) <- zip [0..] row
                , cell == '#'
    ]

--- Part 2

getVec :: Coord -> Coord -> Vec
getVec (r1, c1) (r2, c2) = (r1-r2, c1-c2)

getPos :: Coord -> Vec -> Coord
getPos (r, c) (dr, dc) = (r+dr, c+dc)

rot90  :: (Num a, Num b) => (b, a) -> (a, b)
rot90 (dx, dy) = (-dy, dx)

rot90' :: (Num a, Num b) => (b, a) -> (a, b)
rot90' (dx, dy) = (dy, -dx)

-- list comprehension go brrrrrrrrrrrrrrrrrrrrrr
countAllSquares :: Grid -> Int
countAllSquares trees = Set.size $ Set.fromList
    [ Set.fromList [a, b, c, d]
    | a <- Set.toList trees
    , b <- Set.toList trees
    , a < b
    , let v = getVec b a
    , v /= (0, 0) -- a /= b
    , let candidates = [rot90 v, rot90' v]
    , w <- candidates
    , let c = getPos a w
          d = getPos b w
    , c `Set.member` trees
    , d `Set.member` trees
    ]

--- Part 1

-- given a coordinate and a size return all corners
squareCorners :: Coord -> Int -> [Coord]
squareCorners (r, c) size =
  [ (r,      c+size)
  , (r+size, c)
  , (r+size, c+size)
  ]

-- All possible squares that have the given coordinate as their top-left corner
possibleSquaresFrom :: Coord -> Int -> Int -> [ [Coord] ]
possibleSquaresFrom (r, c) maxRow maxCol =
  [ squareCorners (r, c) s
  | s <- [1 .. min (maxRow - r) (maxCol - c)]
  ]

countSquares :: Grid -> Int
countSquares trees
  | Set.null trees = 0
  | otherwise      =
      let maxRow = maximum (map fst (Set.toList trees))
          maxCol = maximum (map snd (Set.toList trees))
      in length
           [ ()
           | topLeft <- Set.toList trees
           , corners  <- possibleSquaresFrom topLeft maxRow maxCol
           , all (`Set.member` trees) corners
           ]

run :: IO ()
run = do
  result <- parseFile (parseGrid <* eof) "./app/input3"
  -- print result
  case result of
    Left e  -> putStrLn $ printError $ getMessages e
    Right g -> do
        putStrLn $ "[PART 1] Number of squares: " ++ show (countSquares g)
        putStrLn $ "[PART 2] Number of total squares: " ++ show (countAllSquares g)
