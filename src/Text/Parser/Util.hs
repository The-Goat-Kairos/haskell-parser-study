module Text.Parser.Util where

import Control.Monad.Identity        (Identity, runIdentity)
import Text.Parser.Error.SimpleError
import Text.Parser.Types

runPure :: Parser s e Identity a -> s -> Either e (a, s)
runPure p = runIdentity . runParser p

runIO :: Parser s e IO a -> s -> IO (Either e (a, s))
runIO = runParser

parseFile ::
    Parser String (SimpleError String) Identity a
 -> FilePath
 -> IO (Either (SimpleError String) a)
parseFile p path = do
  contents <- readFile path
  pure $ case runPure p contents of
    Left e       -> Left e
    Right (a, _) -> Right a
