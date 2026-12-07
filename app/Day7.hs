{-# LANGUAGE FlexibleContexts #-}

module Day7 (run) where

import           Text.Parser.Combinators.Char
import           Text.Parser.Combinators.Combinators (sepBy1)
import           Text.Parser.Error.SimpleError       (SimpleError (..),
                                                      getMessages, printError)
import           Text.Parser.Types                   (Parser (..))
import           Text.Parser.Util                    (parseFile)

import           Control.Applicative                 (Alternative (some),
                                                      optional, (<|>))
import           Control.Monad.Identity              (Identity)
import           Data.List                           (foldl')
import           Data.Map                            (Map)
import qualified Data.Map                            as Map

type P a = Parser String (SimpleError String) Identity a

newtype Name = Name String
    deriving (Eq, Show, Ord)

data Pos = Pos
    { px :: !Integer
    , py :: !Integer
    } deriving (Eq, Show)

addPos :: Pos -> Pos -> Pos
addPos (Pos x1 y1) (Pos x2 y2) = Pos (x1+x2) (y1+y2) -- would be more fun as infix....

midPoint :: Pos -> Pos -> Pos
midPoint (Pos x1 y1) (Pos x2 y2) =
    Pos ((x1+x2) `div` 2) ((y1+y2) `div` 2) -- would be more fun as infix....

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
parseStatement = tryAt <|> tryFrom <|> tryBetween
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


tryResolve :: Map Name Pos -> Statement -> Map Name Pos
tryResolve _ (At n p) = Map.singleton n p
tryResolve known (From n dx dy other) =
    case Map.lookup other known of
      Just base -> Map.singleton n (addPos base (Pos dx dy))
      Nothing   -> mempty
tryResolve known (Between n a b) =
    case (Map.lookup a known, Map.lookup b known) of
      (Just pa, Just pb) -> Map.singleton n (midPoint pa pb)
      _                  -> mempty

improve :: [Statement] -> Map Name Pos -> Map Name Pos
improve stmts known =
    known <> foldMap (tryResolve known) stmts

resolveAll :: [Statement] -> Map Name Pos
resolveAll stmts =
    foldl' (\known _ -> improve stmts known) Map.empty [1 .. length stmts]


run :: IO ()
run = do
    result <- parseFile parseInput "./app/input7"

    case result of
        Left e  -> putStrLn $ printError $ getMessages e
        Right statements -> do
            let known = resolveAll statements
                shovel = Map.lookup (Name "SHOVEL") known
                giantX = Map.lookup (Name "X") known
            case shovel of
              Nothing -> putStrLn "What"
              Just (Pos x y) ->
                  putStrLn $ "SHOVEL is at " ++ show x ++ "," ++ show y
            case giantX of
              Nothing -> putStrLn "What??"
              Just (Pos x y) ->
                  putStrLn $ "X is at " ++ show x ++ "," ++ show y
