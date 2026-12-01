{-# LANGUAGE FlexibleContexts #-}

module Text.Parser.Combinators.Char where

import Control.Applicative           (many, (<|>))
import Data.Char                     (isAlpha, isAlphaNum, isDigit, isLower,
                                      isSpace, isUpper, isHexDigit, isOctDigit)
import Text.Parser.Error.SimpleError
import Text.Parser.Stream
import Text.Parser.Types

char :: (Monad m, ParseError e String) => Char -> Parser String e m Char
char = token

string :: (Monad m, ParseError e String) => String -> Parser String e m String
string = tokens

space :: (Monad m, ParseError e String) => Parser String e m Char
space = satisfy isSpace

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

hexdigit :: (Monad m, ParseError e String) => Parser String e m Char
hexdigit = satisfy isHexDigit

octdigit :: (Monad m, ParseError e String) => Parser String e m Char
octdigit = satisfy isOctDigit

anyChar :: (Monad m, ParseError e String) => Parser String e m Char
anyChar = satisfy (const True)

oneOf :: (Monad m, ParseError e String) => [Char] -> Parser String e m Char
oneOf cs = satisfy (`elem` cs)

noneOf :: (Monad m, ParseError e String) => [Char] -> Parser String e m Char
noneOf cs = satisfy (`notElem` cs)
