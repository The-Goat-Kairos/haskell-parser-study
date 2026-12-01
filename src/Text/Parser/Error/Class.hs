{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}

module Text.Parser.Error.Class
  ( ParseError(..)
  ) where

class ParseError e s | e -> s where
  unexpectedEOF   :: s -> e
  expectedEOF     :: s -> e
  unexpectedToken :: Show t => t -> s -> e
