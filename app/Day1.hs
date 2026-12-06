{-# LANGUAGE FlexibleContexts #-}

module Day1 (run) where

import qualified Data.Map                            as Map
import           Text.Parser.Combinators.Char
import           Text.Parser.Error.SimpleError       (SimpleError (..),
                                                      getMessages, printError)
import           Text.Parser.Types                   (Parser (..))

import           Control.Applicative
import           Control.Monad.Trans                 (MonadIO (liftIO))
import           Data.List                           (sortOn)
import           Text.Parser.Combinators.Combinators (sepBy1)
import           Text.Parser.Util                    (runIO)

type P a = Parser String (SimpleError String) IO a


crateId :: P Int
crateId = do
    n <- read <$> some digit
    liftIO $ putStrLn ("Parsed: " ++ show n)
    pure n

parseCrateId :: P [Int]
parseCrateId = sepBy1 crateId endOfLine

top3MostCommon :: [Int] -> [(Int, Int)]
top3MostCommon xs =
    take 3
        . sortOn snd
        . Map.toList
        $ Map.fromListWith (+) [(x, 1) | x <- xs]

run :: IO ()
run = do
    contents <- readFile "./app/input1"
    result <- runIO parseCrateId contents

    case result of
        Left err -> do
            putStrLn "Parse error:"
            putStrLn $ printError $ getMessages err

        Right (nums, _) -> do
            putStrLn $ "Parsed " ++ show (length nums) ++ " numbers"

            let top = top3MostCommon nums
            putStrLn "Top 3 most common numbers:"
            mapM_ (\(n, count) ->
                putStrLn $ show n ++ " appears " ++ show count ++ " times"
                ) top

            let answer = foldr ((*) . fst) 1 top
            putStrLn $ "Answer: " ++ show answer
