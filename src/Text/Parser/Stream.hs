{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies      #-}

module Text.Parser.Stream
    ( Stream(..)
    , take1
    , satisfy
    , token
    , tokens
    , eof
    ) where

import Data.Kind               (Type)
import Text.Parser.Error.Class
import Text.Parser.Types

class Stream s where
    type Token s :: Type

    uncons :: s -> Maybe (Token s, s)

    streamLength :: s -> Int
    streamLength = const 0

instance Stream [a] where
    type Token [a] = a
    uncons []     = Nothing
    uncons (x:xs) = Just (x, xs)
    streamLength = length

take1 :: (Stream s, Monad m, ParseError e s) => Parser s e m (Token s)
take1 = Parser $ \s ->
    case uncons s of
        Nothing      -> pure $ Left $ unexpectedEOF s
        Just (t, s') -> pure $ Right (t, s')

satisfy :: (Stream s, Monad m, ParseError e s, Show (Token s))
        => (Token s -> Bool) -> Parser s e m (Token s)
satisfy p = Parser $ \s ->
    case uncons s of
        Nothing -> pure $ Left $ unexpectedEOF s
        Just (t, s')
            | p t       -> pure $ Right (t, s')
            | otherwise -> pure $ Left $ unexpectedToken t s

token :: (Stream s, Eq (Token s), Monad m, ParseError e s, Show (Token s))
      => Token s -> Parser s e m (Token s)
token t = satisfy (== t)

tokens :: (Stream s, Eq (Token s), Monad m, ParseError e s, Show (Token s))
       => [Token s] -> Parser s e m [Token s]
tokens = traverse token

eof :: (Stream s, Monad m, ParseError e s) => Parser s e m ()
eof = Parser $ \s ->
    case uncons s of
        Nothing -> pure $ Right ((), s)
        Just _  -> pure $ Left $ expectedEOF s
