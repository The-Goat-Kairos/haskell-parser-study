{-# LANGUAGE FlexibleContexts #-}

module Text.Parser.Combinators.Char where

import Control.Applicative           (many, (<|>), Alternative (some))
import Data.Char                     (isAlpha, isAlphaNum, isDigit, isLower,
                                      isSpace, isUpper, isHexDigit, isOctDigit, digitToInt)
import Text.Parser.Error.SimpleError
import Text.Parser.Stream
import Text.Parser.Types

char :: (Monad m, ParseError e String) => Char -> Parser String e m Char
char = token

string :: (Monad m, ParseError e String) => String -> Parser String e m String
string = tokens

space :: (Monad m, ParseError e String, Monoid e) => Parser String e m Char
space = satisfy isSpace <|> char '\t'

spaces :: (Monad m, Monoid e, ParseError e String) => Parser String e m String
spaces = many space

newLine :: (Monad m, ParseError e String) => Parser String e m Char
newLine = char '\n'

carriageReturn :: (Monad m, ParseError e String) => Parser String e m Char
carriageReturn = char '\r' *> char '\n'

endOfLine :: (Monad m, Monoid e, ParseError e String) => Parser String e m Char
endOfLine = newLine <|> carriageReturn

tab :: (Monad m, ParseError e String) => Parser String e m Char
tab = char '\t'

upper :: (Monad m, ParseError e String) => Parser String e m Char
upper = satisfy isUpper

lower :: (Monad m, ParseError e String) => Parser String e m Char
lower = satisfy isLower

alphaNum :: (Monad m, ParseError e String) => Parser String e m Char
alphaNum = satisfy isAlphaNum

letter :: (Monad m, ParseError e String) => Parser String e m Char
letter = satisfy isAlpha

digit :: (Monad m, ParseError e String) => Parser String e m Char
digit = satisfy isDigit

digitInt :: (Monad m, ParseError e String) => Parser String e m Int
digitInt = digitToInt <$> digit

number :: (Monad m, Monoid e, ParseError e String) => Parser String e m Integer
number = read <$> some digit

hexDigit :: (Monad m, ParseError e String) => Parser String e m Char
hexDigit = satisfy isHexDigit

octDigit :: (Monad m, ParseError e String) => Parser String e m Char
octDigit = satisfy isOctDigit

anyChar :: (Monad m, ParseError e String) => Parser String e m Char
anyChar = satisfy (const True)


oneOf :: (Monad m, ParseError e String) => [Char] -> Parser String e m Char
oneOf cs = satisfy (`elem` cs)


notChar :: (Monad m, ParseError e String) => Char -> Parser String e m Char
notChar c = satisfy (/= c)

noneOf :: (Monad m, ParseError e String) => [Char] -> Parser String e m Char
noneOf cs = satisfy (`notElem` cs)
