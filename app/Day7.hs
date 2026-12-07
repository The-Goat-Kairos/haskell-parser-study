{-# LANGUAGE FlexibleContexts #-}

module Day7 (run) where

import Text.Parser.Combinators.Char
import Text.Parser.Error.SimpleError       (SimpleError (..), getMessages,
                                            printError)
import Text.Parser.Types                   (Parser (..))
import Text.Parser.Util                    (parseFile)

import Control.Applicative                 (Alternative (some), optional, (<|>))
import Control.Monad.Identity              (Identity)
import Text.Parser.Combinators.Combinators (sepBy1)
import Text.Parser.Stream                  (eof)

type P a = Parser String (SimpleError String) Identity a

newtype Name = Name String
    deriving (Eq, Show, Ord)

data Pos = Pos
    { px :: Integer
    , py :: Integer
    } deriving (Eq, Show)

addPos :: Pos -> Pos -> Pos
addPos (Pos x1 y1) (Pos x2 y2) = Pos (x1+x2) (y1+y2)

midPoint :: Pos -> Pos -> Pos
midPoint (Pos x1 y1) (Pos x2 y2) =
    Pos ((x1+x2) `div` 2) ((y1+y2) `div` 2) -- or, more fun: turn Pos into a Num that should be fineeee

data Statement
    = At      Name Pos -- Name is at
    | From    Name Integer Integer Name -- Name is dx dy from Name
    | Between Name Name Name -- Name is between Name1 and Name2
    deriving (Show)

parseName :: P Name
parseName = Name <$> some upper

parseSigned :: P Integer
parseSigned = do
    sign <- optional (char '+' <|> char '-')
    n    <- number
    pure $ case sign of
             Just '-' -> negate n
             _        -> n

parsePos :: P Pos
parsePos = Pos <$> parseSigned <* char ',' <*> parseSigned

parseStatement :: P Statement
parseStatement =
            tryAt
        <|> tryFrom
        <|> tryBetween
        where
            tryAt = do
                n <- parseName
                _ <- string " is at "
                At n <$> parsePos
            tryFrom = do
                n <- parseName
                _ <- string " is "
                dx <- parseSigned
                _ <- char ','
                dy <- parseSigned
                _ <- string " from "
                From n dx dy <$> parseName
            tryBetween = do
                n <- parseName
                _ <- string " is between "
                a <- parseName
                _ <- string " and "
                Between n a <$> parseName

parseInput :: P [Statement]
parseInput = sepBy1 parseStatement endOfLine

run :: IO ()
run = do
    result <- parseFile parseInput "./app/input7"

    case result of
        Left e  -> putStrLn $ printError $ getMessages e
        Right output -> do
            print output
