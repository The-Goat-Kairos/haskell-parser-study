{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies     #-}

module Day10 (run) where

import           Text.Parser.Combinators.Char
import           Text.Parser.Error.SimpleError       (SimpleError (..),
                                                      getMessages, printError)
import           Text.Parser.Stream                  (eof)
import           Text.Parser.Types                   (Parser (..))
import           Text.Parser.Util                    (parseFile)

import           Control.Applicative                 (Alternative (some, many), optional)
import           Control.Monad.Identity              (Identity)
import           Data.Map.Strict                     (Map)
import qualified Data.Map.Strict                     as Map
import           Data.Maybe                          (mapMaybe)
import           Data.Sequence                       (ViewL (..), (|>), viewl)
import qualified Data.Sequence                       as Seq
import           Data.Set                            (notMember)
import           Data.List                           (foldl')
import qualified Data.Set                            as Set
import           Linear.V2                           (V2 (..))
import           Text.Parser.Combinators.Combinators (sepBy1)

type P a = Parser String (SimpleError String) Identity a
type Coord = V2 Int
type Grid = Map Coord Char

parseCell :: P Char
parseCell = oneOf "#.@S"

parseGrid :: P Grid
parseGrid = do
  rows <- some (some parseCell <* endOfLine)
  pure $ Map.fromList
    [ (V2 r c, ch)
    | (r, row) <- zip [0..] rows
    , (c, ch)  <- zip [0..] row
    ]

parseInput :: P [Grid]
parseInput = sepBy1 parseGrid endOfLine

neighbours4 :: Coord -> [Coord]
neighbours4 (V2 r c) =
  [ V2 (r-1) c, V2 (r+1) c, V2 r (c-1), V2 r (c+1) ]

dirs :: [V2 Int]
dirs = [V2 (-1) 0, V2 1 0, V2 0 (-1), V2 0 1]

isWalkable :: Grid -> Coord -> Bool
isWalkable g p = case Map.lookup p g of
  Just '#' -> False
  Just _   -> True
  Nothing  -> False

findRobotsAndShelters :: Grid -> ([Coord], [Coord])
findRobotsAndShelters g =
    let rs = [p | (p, '@') <- Map.toList g]
        ss = [p | (p, 'S') <- Map.toList g]
    in (rs, ss)

bfsToShelter :: Grid -> Coord -> Maybe Int
bfsToShelter grid start = go (Seq.singleton (start, 0)) (Set.singleton start)
  where
    go queue visited =
      case viewl queue of
        EmptyL -> Nothing
        (pos, dist) :< rest
          | grid Map.! pos == 'S' -> Just dist
          | otherwise ->
              let next =
                    [ n
                    | n <- neighbours4 pos
                    , isWalkable grid n
                    , n `notMember` visited
                    ]
                  visited' = foldr Set.insert visited next
                  queue'   = foldl' (|>) rest [(n, dist+1) | n <- next]
              in go queue' visited'

regionCost :: Grid -> Int
regionCost g =
    let (robots, _) = findRobotsAndShelters g
     in sum $ mapMaybe (bfsToShelter g) robots

run :: IO ()
run = do
  result <- parseFile (parseInput <* optional (many endOfLine) <* eof) "./app/input10"
  -- result <- parseFile (parseGrid <* eof) "./app/input10"
  case result of
    Left e  -> putStrLn $ printError $ getMessages e
    Right grids -> do
        print grids
        let costs  = map regionCost grids
            answer = product costs
        putStrLn $ "Per region: " ++ show costs
        putStrLn $ "[PART 1] " ++ show answer
