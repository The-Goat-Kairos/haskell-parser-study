{-# LANGUAGE FlexibleContexts #-}

module Day8 (run) where

import Text.Parser.Combinators.Char
import Text.Parser.Error.SimpleError       (SimpleError (..), getMessages,
                                            printError)
import Text.Parser.Types                   (Parser (..))
import Text.Parser.Util                    (parseFile)

import Control.Applicative                 (Alternative (some))
import Control.Monad.Identity              (Identity)
import GHC.Num                             (integerToInt)

type P a = Parser String (SimpleError String) Identity a

data Settings = Settings String Int Int deriving (Show)

settings :: P Settings
settings = do
    _ <- string "Seed: "
    seed <- some lower <* endOfLine
    _ <- string "Password start: "
    start <- number <* endOfLine
    _ <- string "Password length: "
    len <- number <* endOfLine
    pure $ Settings seed (integerToInt start) (integerToInt len)

correctChar :: String -> Int -> Char
correctChar s i
  | i <= length s = s !! (i - 1)
correctChar s i =
  let len = length s
      positionAppended = i - len -- positionAppended in the fictional string after the seed
                                 -- len of 1, 2, 3, 4, ...
                                 -- sum is k + (k+1)/2
      start = ceiling (sqrt (2 * fromIntegral positionAppended + 0.25) - 0.5 :: Double)
      remainder = (start * (start + 1) `div` 2) - positionAppended
   in correctChar s (start + remainder)

solve1 :: Settings -> String
solve1 (Settings seed start len) = map (correctChar seed) [start..start + len - 1]

solve2 :: Settings -> String
solve2 (Settings seed start len) = map (correctChar seed . (+ 100000000000000)) [start..start + len - 1]

run :: IO ()
run = do
    result <- parseFile settings "./app/input8"

    case result of
        Left e  -> putStrLn $ printError $ getMessages e
        Right parsedSettings -> do
            putStrLn $ "[DAY 1] Password: " ++ solve1 parsedSettings
            putStrLn $ "[DAY 2] Password: " ++ solve2 parsedSettings
