{-# LANGUAGE FlexibleContexts #-}

module Day2 (run) where

import           Text.Parser.Combinators.Char
import           Text.Parser.Error.SimpleError (SimpleError (..), getMessages,
                                                printError)
import           Text.Parser.Types             (Parser (..))

import           Control.Applicative
import           Control.Monad.Identity        (Identity)
import qualified Data.Map                      as Map
import           Text.Parser.Util              (runPure)
import Data.Foldable (maximumBy)
import Data.Ord (comparing)

type P a = Parser String (SimpleError String) Identity a

data Color = R | O | Y | G | B | V deriving (Show, Eq, Enum, Bounded, Ord)

parseColor :: P Color
parseColor = do
    colour <- notChar '\n'
    pure $ case colour of
             'r' -> R
             'o' -> O
             'y' -> Y
             'g' -> G
             'b' -> B
             'v' -> V
             _   -> error "This shouldn't happen"

parseColours :: P [Color]
parseColours = many parseColor

distance :: Int -> Color -> Int
distance cur target =
  let d = (fromEnum target - cur) `mod` 6
  in if d == 0 then 6 else d

allColors :: [Color]
allColors = [R, O, Y, G, B, V]

bestMove :: Int -> Map.Map Color Int -> Maybe (Color, Int, Map.Map Color Int)
bestMove cur counts =
  case [(c, distance cur c) | c <- allColors, Map.findWithDefault 0 c counts > 0] of
    []    -> Nothing
    opts  ->
      let (chosen, dist) = maximumBy (comparing snd) opts
          counts'        = Map.adjust (subtract 1) chosen counts
      in Just (chosen, dist, counts')

-- Compute the maximum total distance by always taking the best jump
maxTotalSteps :: [Color] -> Int
maxTotalSteps colors = go 0 (Map.fromListWith (+) [(c,1) | c <- colors])
  where
    go _ counts | Map.null counts || all (==0) (Map.elems counts) = 0
    go pos counts =
      case bestMove pos counts of
        Nothing               -> 0
        Just (_, dist, counts') ->
          dist + go ((pos + dist) `mod` 6) counts'


run :: IO ()
run = do
    contents <- readFile "./app/input2"
    let result = runPure parseColours contents

    case result of
        Left e -> do
             putStrLn $ printError $ getMessages e

        Right (output, _) -> do
            putStrLn $ "Parsed " ++ show (length output) ++ " colours"
            let total = maxTotalSteps output
            putStrLn $ "Maximum distance: " ++ show total
