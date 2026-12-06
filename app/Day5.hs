{-# LANGUAGE FlexibleContexts #-}

module Day5 (run) where

import           Text.Parser.Combinators.Char
import           Text.Parser.Combinators.Combinators (between, sepBy1)
import           Text.Parser.Error.SimpleError       (SimpleError (..),
                                                      getMessages, printError)
import           Text.Parser.Stream                  (satisfy)
import           Text.Parser.Types                   (Parser (..))
import           Text.Parser.Util                    (parseFile)

import           Control.Applicative                 (Alternative (some), (<|>))
import           Control.Monad.Identity              (Identity)
import           Data.List                           (isPrefixOf)
import           Data.Set                            (Set)
import qualified Data.Set                            as Set
import           Numeric                             (showOct)

type P a = Parser String (SimpleError String) Identity a

data Button
    = Append  Integer
    | Mul     Integer
    | Div     Integer
    | Replace Integer Integer
    | Oct
    | Bksp
    deriving (Show, Eq)

parseButton :: P Button
parseButton = between (char '[') (char ']') $
            (Oct  <$ string "oct")
        <|> (Bksp <$ string "bksp")
        <|> (Mul  <$> (char '*' *> number))
        <|> (Div  <$> (char '/' *> number))
        <|> (do a <- number
                _ <- string "->"
                Replace a <$> number)
        <|> (Append <$> number) -- I DIDNT REALIZE THIS HAD TO BE LAST I SPENT SO LONG DEBUGGING AAAAAAAAAAAAAAAAAAAAAAA

parseButtons :: P [Button]
parseButtons = sepBy1 parseButton (some endOfLine)

replaceAll :: String -> String -> String -> String
replaceAll old new = go
    where
        go [] = []
        go xs
          | old `isPrefixOf` xs = new ++ go (drop (length old) xs)
          | otherwise           = head xs : go (tail xs)

apply :: Button -> Integer -> Integer
apply (Append a) v
  | v == 0            = a
  | otherwise         = read (show v ++ show a)
apply (Mul a) v       = v * a
apply (Div a) v       = v `div` a
apply (Replace a b) v =
    let sa = show a
        sb = show b
        s  = show v
     in read (replaceAll sa sb s)
apply Oct v           = read (showOct v "")
apply Bksp v          = v `div` 10


-- Day 1
reachablePart1 :: [Button] -> Set Integer
reachablePart1 buttons = go 0 (Set.singleton 0)
    where
        go :: Int -> Set Integer -> Set Integer
        go 3 s = s
        go n s =
            let next = Set.unions [ Set.map (apply b) s | b <- buttons ]
             in go (n+1) (Set.union s next)

-- Day 2
reachablePart2 :: [Button] -> Set Integer
reachablePart2 buttons = go (Set.singleton 0) (Set.singleton 0)
    where
        go seen frontier
          | Set.null frontier = seen
          | otherwise = go (Set.union seen new) new
              where
                  candidates = Set.fromList
                      [ v'
                      | v <- Set.toList frontier
                      , b <- buttons
                      , let v' = apply b v
                      , v' <= 9999
                      ]
                  new  = candidates Set.\\ seen -- Get the difference between all candidates and the previously seen ones

run :: IO ()
run = do
    result <- parseFile parseButtons "./app/input5"

    case result of
        Left e  -> putStrLn $ printError $ getMessages e
        Right buttons -> do
            let nums  = reachablePart1 buttons
                total = sum (Set.toList nums)
            putStrLn $ "[PART 1] " ++ show total

            let nums'  = reachablePart2 buttons
                total' = sum (Set.toList nums')
            putStrLn $ "[PART 2] " ++ show total'
