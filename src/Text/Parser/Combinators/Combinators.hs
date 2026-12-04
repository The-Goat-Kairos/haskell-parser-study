module Text.Parser.Combinators.Combinators where

import Control.Applicative
import Text.Parser.Types

-- Parse zero or more p values separated by sep
sepBy  :: Alternative f => f a -> f sep -> f [a]
sepBy p sep = sepBy1 p sep <|> pure []

-- Parse one or more p values separated by sep
sepBy1 :: Alternative f => f a -> f sep -> f [a]
sepBy1 p sep = liftA2 (:) p (many (sep *> p))

-- Parses an opening parser, then p, then a closing parser
between :: Applicative f => f open -> f close -> f a -> f a
between open close p = open *> p <* close

choice :: (Foldable t, Alternative f) => t (f a) -> f a
choice = asum

lookAhead :: Monad m => Parser s e m a -> Parser s e m a
lookAhead (Parser p) = Parser $ \s -> do
    r <- p s
    pure $ case r of
        Left e       -> Left e
        Right (a, _) -> Right (a, s)

try :: Parser s e m a -> Parser s e m a
try = id

skip :: Monad m => Parser s e m a -> Parser s e m ()
skip (Parser p) = Parser $ \s -> do
    result <- p s
    pure $ case result of
             Left e        -> Left e
             Right (_, s') -> Right ((), s')

