{-# LANGUAGE FlexibleContexts #-}

module Day1old (run) where

import Text.Parser.Combinators.Char
import Text.Parser.Error.SimpleError (SimpleError (..), printError)
import Text.Parser.Stream
import Text.Parser.Types             (Parser (..))
import Text.Parser.Util              (printParsed)

import Control.Applicative

type P a = Parser String (SimpleError String) IO a

number :: P Int
number = read <$> some digit

data Move = L Int | R Int
    deriving (Show)

move :: P Move
move = printParsed $ do
    direction <- char 'L' <|> char 'R'
    n         <- number
    pure $ case direction of
      'L' -> L n
      'R' -> R n
      _   -> error "Impossible"

parseMove :: String -> IO (Either (SimpleError String) Move)
parseMove line = do
    result <- runParser (move <* eof) line
    pure $ case result of
        Left  err   -> Left err
        Right (m,_) -> Right m

applyMove :: Int -> Move -> (Int, Int)
applyMove dial (L n) = let distanceToZero = if dial == 0 then 100 else dial
                           hits =
                                if n < distanceToZero
                                then 0
                                else 1 + (n - distanceToZero) `div` 100
                        in ((dial - n) `mod` 100, hits)
applyMove dial (R n) = let distanceToZero = if dial == 0 then 100 else 100 - dial
                           hits =
                                if n < distanceToZero
                                then 0
                                else 1 + (n - distanceToZero) `div` 100
                        in ((dial + n) `mod` 100, hits)

runDial :: [Move] -> (Int, Int)
runDial = go 50 0
    where
        go dial count [] = (dial, count)
        go dial count (m:ms) =
            let (newDial, hitZero) = applyMove dial m
                newCount = count + hitZero
            in go newDial newCount ms


run :: IO ()
run = do
    contents <- readFile "./app/input1old"
    let input = lines contents
    parsed <- mapM parseMove input

    case sequence parsed of
      Left (SimpleError err) ->
          putStrLn $ "Parse error: " ++ printError err
      Right moves -> do
          putStrLn $ "Parsed " ++ show (length moves) ++ " moves"
          print moves
          let (final, zeros) = runDial moves
          putStrLn $ "Final dial: " ++ show final
          putStrLn $ "Final count: " ++ show zeros
