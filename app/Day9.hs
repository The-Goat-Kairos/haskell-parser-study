{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies     #-}

module Day9 (run) where

import           Text.Parser.Combinators.Char
import           Text.Parser.Error.SimpleError (SimpleError (..), getMessages,
                                                printError)
import           Text.Parser.Stream            (eof)
import           Text.Parser.Types             (Parser (..))
import           Text.Parser.Util              (parseFile)

import           Control.Applicative           (Alternative (many, some),
                                                optional)
import           Control.Monad                 (msum)
import           Control.Monad.Identity        (Identity)
import           Data.List                     (foldl')
import           Data.Map.Strict               (Map)
import qualified Data.Map.Strict               as Map
import           Linear.V2                     (V2 (..))

type P a = Parser String (SimpleError String) Identity a

type Coord = V2 Int
type Grid  = Map Coord Char

north, south, east, west :: V2 Int
north = V2 (-1)  0
south = V2   1   0
east  = V2   0   1
west  = V2   0 (-1)

opposite :: V2 Int -> V2 Int
opposite (V2 dr dc) = V2 (-dr) (-dc)

connections :: Char -> [V2 Int]
connections '|' = [north, south]
connections '-' = [east,  west]
connections 'F' = [south, east]
connections '7' = [south, west]
connections 'L' = [north, east]
connections 'J' = [north, west]
connections _   = []

parseGrid :: P Grid
parseGrid = do
  rows <- many (some (oneOf "#.|-F7LJ") <* optional endOfLine)
  pure $ Map.fromList
    [ (V2 r c, ch)
    | (r, row) <- zip [0..] rows
    , (c, ch)  <- zip [0..] row
    ]

neighbour :: Grid -> Coord -> V2 Int -> Maybe Char
neighbour g pos dir = Map.lookup (pos + dir) g -- get character direction from given coord

-- Does the neighbour in this direction already force a connection toward us?
connectsTowardUs :: Grid -> Coord -> V2 Int -> Bool
connectsTowardUs g pos dir =
  case neighbour g pos dir of
    Just ch -> opposite dir `elem` connections ch
    Nothing -> False -- off-board

-- A shape is legal at pos if both of its required directions
-- are either already connected or still open and the two
-- opposite directions are not forced to connect
legal :: Grid -> Coord -> Char -> Bool
legal g pos shape =
  let dirs     = connections shape
      required = all (\d -> connectsTowardUs g pos d
                         || neighbour g pos d == Just '.') dirs
      forbidden = not
           (any
              (connectsTowardUs g pos)
              (filter (`notElem` dirs) [north, east, south, west]))
  in length dirs == 2 && required && forbidden

possible :: Grid -> Coord -> [Char]
possible g pos = filter (legal g pos) "|-F7LJ"

deduceOnce :: Grid -> Grid
deduceOnce g =
  Map.foldlWithKey' step g g
  where
    step acc pos '.' =
      case possible g pos of
        [s] -> Map.insert pos s acc
        _   -> acc
    step acc _ _ = acc

deduce :: Grid -> Grid
deduce = until (\g -> deduceOnce g == g) deduceOnce


--------

baseTime :: Char -> Integer
baseTime '|' = 2
baseTime '-' = 3
baseTime 'F' = 5
baseTime '7' = 7
baseTime 'L' = 11
baseTime 'J' = 13
baseTime _   = 0

positionFactor :: Coord -> Integer
positionFactor (V2 r c) = 1 + fromIntegral r + 1000 * fromIntegral c

totalTime :: Grid -> Integer
totalTime g =
  sum [ baseTime ch * positionFactor pos | (pos, ch) <- Map.toList g ]


prettyPrint :: Grid -> IO ()
prettyPrint g
  | Map.null g = pure ()
  | otherwise = putStr (unlines rows)
  where
    coords = Map.keys g
    xs = [x | V2 x _ <- coords]
    ys = [y | V2 _ y <- coords]
    minX = minimum xs
    minY = minimum ys
    maxX = maximum xs
    maxY = maximum ys
    rows =
      [ [Map.findWithDefault ' ' (V2 x y) g | x <- [minX .. maxX]]
      | y <- [minY .. maxY]
      ]

-- union find
type UF = Map Coord Coord

-- find union representative #comrade
find :: UF -> Coord -> (Coord, UF)
find uf x =
    case Map.lookup x uf of
      Just p
        | p /= x -> let (r, uf') = find uf p in (r, Map.insert x r uf' )
      _ -> (x, uf)

-- Union two sets together
union :: UF -> Coord -> Coord -> UF
union uf a b =
    let (ra, uf1) = find uf a
        (rb, uf2) = find uf1 b
    in if ra == rb then uf2 else Map.insert ra rb uf2

remaining :: Grid -> [Coord]
remaining g = [pos | (pos, '.') <- Map.toList g]

-- Neighbors this shape would connect to:
-- either an unfilled cell, or an existing pipe that connects back to us.
joinableNeighbours :: Grid -> Coord -> Char -> [Coord]
joinableNeighbours g pos shape =
  [ n
  | dir <- connections shape
  , let n = pos + dir
  , Map.lookup n g == Just '.' || connectsTowardUs g pos dir
  ]

-- Try to fill one cell returning the updated grid and UF
place :: Grid -> UF -> Coord -> Char -> Maybe (Grid, UF)
place g uf pos shape
  | not (legal g pos shape) = Nothing
  | otherwise =
      let g' = Map.insert pos shape g
          uf' = foldl' (`union` pos) uf
                       (joinableNeighbours g pos shape)
      in Just (g', uf')

search :: [Coord] -> Grid -> UF -> Maybe Grid
search [] g _ = Just g
search (p:ps) g uf = msum
    [ do (g', uf') <- place g uf p shape
         search ps g' uf'
    | shape <- possible g p
    ]

initialUF :: Grid -> UF
initialUF g = foldl' addConnections singletonUF (Map.toList g)
  where
    singletonUF = Map.fromList
      [ (pos, pos)
      | (pos, ch) <- Map.toList g
      , ch /= '#'
      ]

    addConnections uf (pos, ch)
      | ch == '.' = uf
      | otherwise =
          foldl' (connectIfReciprocal pos) uf (connections ch)

    connectIfReciprocal pos uf dir =
      let neighbourPos = pos + dir
      in case Map.lookup neighbourPos g of
           Just neighbourChar
             | opposite dir `elem` connections neighbourChar ->
                 union uf pos neighbourPos
           _ -> uf

part2 :: Grid -> Maybe Grid
part2 g =
  search (remaining g) g (initialUF g)


run :: IO ()
run = do
  result <- parseFile (parseGrid <* optional (many endOfLine) <* eof) "./app/input9"
  case result of
    Left e  -> putStrLn $ printError $ getMessages e
    Right grid -> do
        let grid' = deduce grid

        putStrLn "Old grid: "
        prettyPrint grid
        putStrLn "New grid: "
        prettyPrint grid'

        putStrLn $ "[PART 1] " ++ show (totalTime grid')

        case part2 grid' of
            Nothing -> error "No solution found fuck"
            Just g2 -> do
                prettyPrint g2
                putStrLn $ "[PART 2] " ++ show (totalTime g2)
