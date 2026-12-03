{-# LANGUAGE FlexibleContexts #-}

module Day2 (run) where

import           Text.Parser.Combinators.Char
import           Text.Parser.Error.SimpleError (SimpleError (..), getMessages,
                                                printError)
import           Text.Parser.Types             (Parser (..))

import           Control.Applicative
import           Control.Monad.Identity        (Identity)
import           Data.Foldable                 (maximumBy)
import qualified Data.Map                      as Map
import           Data.Ord                      (comparing)
import           Text.Parser.Util              (runPure)

type P a = Parser String (SimpleError String) Identity a

data Color = R | O | Y | G | B | V
    deriving (Show, Eq, Enum, Bounded, Ord)

parseColor :: P Color
parseColor = (R <$ char 'r')
         <|> (O <$ char 'o')
         <|> (Y <$ char 'y')
         <|> (G <$ char 'g')
         <|> (B <$ char 'b')
         <|> (V <$ char 'v')

parseColours :: P [Color]
parseColours = some parseColor

distance :: Int -> Color -> Int
distance cur target =
  let d = (fromEnum target - cur) `mod` 6
  in if d == 0 then 6 else d

allColors :: [Color]
allColors = [minBound..maxBound]

-- get the best move from a list of possible moves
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
maxTotalSteps colors = go 0 (Map.fromListWith (+) [(c,1) | c <- colors]) -- collect the counts of each letter
  where
    go _ counts
      | Map.null counts || all (==0) (Map.elems counts) = 0 -- if no colours then 0 steps
    go pos counts =
      case bestMove pos counts of -- For every color get the best move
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
