{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE FlexibleInstances     #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Text.Parser.Error.SimpleError
  ( module Text.Parser.Error.Class
  , SimpleError(..)
  , printError
  , getMessages
  ) where

import Text.Parser.Error.Class
import Text.Parser.Stream      (Stream)
import Data.List (intercalate)

newtype SimpleError s = SimpleError [String]
  deriving (Show, Eq)

instance Stream s => ParseError (SimpleError s) s where
  unexpectedEOF _ =
    SimpleError ["unexpected end of input"]

  expectedEOF _ =
    SimpleError ["expected end of input"]

  unexpectedToken t _ =
    SimpleError ["unexpected token: " ++ show t]

instance Semigroup (SimpleError s) where
  SimpleError e1 <> SimpleError e2 =
    SimpleError (e1 <> e2)

instance Monoid (SimpleError s) where
  mempty = SimpleError []


printError :: [String] -> String
printError = intercalate "\n"

getMessages :: SimpleError s -> [String]
getMessages (SimpleError msgs) = msgs
