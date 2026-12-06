{-# LANGUAGE FlexibleContexts #-}

module Day4 (run) where

import qualified Data.Map                            as Map
import           Data.List                     (nub, find)
import           Text.Parser.Combinators.Char
import           Text.Parser.Error.SimpleError (SimpleError (..), getMessages,
                                                printError)
import           Text.Parser.Types             (Parser (..))

import           Control.Applicative
import           Control.Monad.Identity        (Identity)
import           Text.Parser.Combinators.Combinators (sepBy1)
import           Text.Parser.Util              (parseFile)
import Data.Maybe (fromJust)

type P a = Parser String (SimpleError String) Identity a

data Color = Red | Orange | Yellow | Green | Blue | Violet | Question
    deriving (Show, Eq, Ord)

parseBarcode :: P Color
parseBarcode = (Red      <$ char 'r')
           <|> (Orange   <$ char 'o')
           <|> (Yellow   <$ char 'y')
           <|> (Green    <$ char 'g')
           <|> (Blue     <$ char 'b')
           <|> (Violet   <$ char 'v')
           <|> (Question <$ char '?')

parseBarcodesDay1 :: P [[Color]]
parseBarcodesDay1 = sepBy1 (some parseBarcode) endOfLine

parseBarcodesDay2  :: P [[Color]]
parseBarcodesDay2  = sepBy1 (some (parseBarcode <* optional newLine)) endOfLine

compatible :: [Color] -> Int -> Bool
compatible barcode k =
    -- For each residue, collect the concrete colours that appear
    let groups = Map.fromListWith (++)
               [ (i `mod` k, [c])            -- return their index mod k and the list of colours
               | (i, c) <- zip [0..] barcode -- index it
               , c /= Question               -- ignore questions
               ]
    in all (\cs -> length (nub cs) <= 1) (Map.elems groups) -- get their elements ignoring duplicates and check

-- Shortest possible instruction length for one barcode
minInstructions :: [Color] -> Int
minInstructions barcode =
    fromJust $ find (compatible barcode) [1..length barcode]


run :: IO ()
run = do
    result <- parseFile parseBarcodesDay1 "./app/input4"
    result' <- parseFile parseBarcodesDay2 "./app/input4"

    case result of
        Left e  -> putStrLn $ printError $ getMessages e
        Right barcodes -> do
            let minima = map minInstructions barcodes
            putStrLn $ "[PART 1] " ++ show (sum minima)

    case result' of
        Left e  -> putStrLn $ printError $ getMessages e
        Right barcodes -> do
            let minima = map minInstructions barcodes
            putStrLn $ "[PART 2] " ++ show (sum minima)
