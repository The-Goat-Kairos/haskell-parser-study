{-# LANGUAGE FlexibleContexts      #-}
{-# LANGUAGE InstanceSigs          #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE UndecidableInstances  #-}

module Text.Parser.Types
    ( Parser(..)
    ) where

import Control.Applicative     (Alternative (..))
import Control.Monad           (MonadPlus, mplus, mzero)
import Data.Bifunctor          (first)
import Text.Parser.Error.Class

import Control.Monad.Trans     (MonadTrans (..), MonadIO (..))

newtype Parser s e m a = Parser { runParser :: s -> m (Either e (a, s)) }

instance (Monad m) => Functor (Parser s e m) where
    fmap f (Parser p) = Parser $ \s -> do
        fmap (fmap (first f)) (p s)
  -- fmap f (Parser p) = Parser $ \s -> do
  --   result <- p s
  --   pure $ case result of
  --       Left e -> Left e
  --       Right (a, s') -> Right (f a, s')

instance (Monad m) => Applicative (Parser s e m) where
    pure a = Parser $ \s -> pure (Right (a, s))

    Parser pf <*> Parser pa = Parser $ \s -> do
        r1 <- pf s
        case r1 of
            Left e          -> pure (Left e)
            Right (f, s')   -> do
                r2 <- pa s'
                pure $ case r2 of
                    Left e         -> Left e
                    Right (a, s'') -> Right (f a, s'')

instance (Monad m) => Monad (Parser s e m) where
    return = pure
    Parser p >>= f = Parser $ \s -> do
        r <- p s
        case r of
            Left e        -> pure (Left e)
            Right (a, s') -> runParser (f a) s'

instance (Monad m, Monoid e) => Alternative (Parser s e m) where
    empty :: Parser s e m a
    empty = Parser $ \_ -> pure (Left mempty)

    (<|>) :: Parser s e m a -> Parser s e m a -> Parser s e m a
    Parser p1 <|> Parser p2 = Parser $ \s -> do
        result1 <- p1 s
        case result1 of
          Right success -> pure $ Right success
          Left e1 -> do
              result2 <- p2 s
              pure $ case result2 of
                  Right success -> Right success
                  Left e2       -> Left (e1 <> e2)

-- I feel like this is dogshit lmao
instance (Monad m, Monoid e, ParseError e String) => MonadFail (Parser s e m) where
    fail str = Parser $ \_ -> pure $ Left (unexpectedEOF str)

instance (Monad m, Monoid e) => MonadPlus (Parser s e m) where
    mzero = empty
    mplus = (<|>)

instance MonadTrans (Parser s e) where
    lift action = Parser $ \s -> do
        a <- action
        pure (Right (a, s))

instance MonadIO m => MonadIO (Parser s e m) where
    liftIO = lift . liftIO
