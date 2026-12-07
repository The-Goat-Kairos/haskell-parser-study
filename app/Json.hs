{-# LANGUAGE FlexibleContexts #-}

module Json where
import Text.Parser.Types (Parser)
import Text.Parser.Error.SimpleError (SimpleError)
import Text.Parser.Combinators.Char (string)

import Control.Monad.Identity (Identity)
import Control.Applicative

type P a = Parser String (SimpleError String) Identity a

data JsonValue
    = JsonNull
    | JsonBool   Bool
    | JsonNumber Integer
    | JsonString String
    | JsonList   [JsonValue]
    | JsonObject (String, JsonValue)
    deriving (Show, Eq)

jsonNull :: P JsonValue
jsonNull = JsonNull <$ string "null"

jsonBool :: P JsonValue
jsonBool = jsonTrue <|> jsonFalse
    where
        jsonTrue = JsonBool True <$ string "true"
        jsonFalse = JsonBool False <$ string "false"

json :: P JsonValue
json = jsonNull

run :: IO ()
run = do
    putStrLn "Hello!"
