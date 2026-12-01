{-# LANGUAGE FlexibleContexts #-}

module Day1 (run) where

import qualified Data.Map                            as Map
import           Text.Parser.Combinators.Char
import           Text.Parser.Error.SimpleError       (SimpleError (..),
                                                      getMessages, printError)
import           Text.Parser.Types                   (Parser (..))

import           Control.Applicative
import           Control.Monad.Identity              (Identity)
import           Data.List                           (sortOn)
import           Text.Parser.Combinators.Combinators (sepBy1)
import           Text.Parser.Util                    (runPure)

type P a = Parser String (SimpleError String) Identity a


crateId :: P Int
crateId = read <$> some digit

parseCrateId :: P [Int]
parseCrateId = sepBy1 crateId newLine

top3MostCommon :: [Int] -> [(Int, Int)]
top3MostCommon xs =
    take 3
        . sortOn snd
        . Map.toList
        $ Map.fromListWith (+) [(x, 1) | x <- xs]

run :: IO ()
run = do
    contents <- readFile "./app/input1"
    let result = runPure parseCrateId contents

    case result of
        Left err -> do
              putStrLn "Parse error:"
              putStrLn $ printError $ getMessages err

        Right (nums, remaining) -> do
          putStrLn $ "Parsed " ++ show (length nums) ++ " numbers"
          putStrLn $ "Remaining: " ++ show remaining

          let top = top3MostCommon nums
          putStrLn "Top 3 most common numbers:"
          mapM_ (\(n, count) -> putStrLn $ show n ++ " appears " ++ show count ++ " times") top
          let answer = foldr ((*) . fst) 1 top
          putStrLn $ "Answer: " ++ show answer

    putStrLn "test"
