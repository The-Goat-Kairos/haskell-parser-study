module Text.Parser.Util where

import Control.Monad.Identity        (Identity, runIdentity)
import Text.Parser.Error.SimpleError
import Text.Parser.Stream
import Text.Parser.Types

runPure :: Parser s e Identity a -> s -> Either e (a, s)
runPure p = runIdentity . runParser p

runIO :: Parser s e IO a -> s -> IO (Either e (a, s))
runIO = runParser

parseAll :: (Stream s, Monad m, ParseError e s)
         => Parser s e m a -> s -> m (Either e a)
parseAll p s = do
  r <- runParser (p <* eof) s
  pure $ case r of
    Left e       -> Left e
    Right (a, _) -> Right a

printParsed :: Show a => Parser s e IO a -> Parser s e IO a
printParsed (Parser parser) = Parser $ \s -> do
    result <- parser s
    case result of
      Left err -> pure $ Left err
      Right (value, rest) -> do
          putStrLn $ "Parsed: " ++ show value
          pure $ Right (value, rest)

parseFile ::
    Parser String (SimpleError String) Identity a
 -> FilePath
 -> IO (Either (SimpleError String) a)
parseFile p path = do
  contents <- readFile path
  pure $ case runPure p contents of
    Left e       -> Left e
    Right (a, _) -> Right a
