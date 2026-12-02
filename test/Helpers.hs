-- | Pomocné funkce sdílené testy.
module Helpers
  ( typeOf
  , typeOfPure
  , typeErrorOf
  , runAll
  , evalLast
  , parseStripped
  ) where

import Data.Maybe (isNothing)

import MiniML.Eval (prettyValue)
import MiniML.Infer (TypeError)
import MiniML.Interpreter
import MiniML.Parser (parseExpr)
import MiniML.Syntax (Expr, stripLoc)
import MiniML.Types (prettyScheme)

-- | Odvozený typ výrazu v prostředí se standardní knihovnou.
typeOf :: String -> Either Error String
typeOf src = prettyScheme <$> typeOfSource newSession src

-- | Odvozený typ výrazu v prázdném prostředí.
typeOfPure :: String -> Either Error String
typeOfPure src = prettyScheme <$> typeOfSource emptySession src

typeErrorOf :: String -> Maybe TypeError
typeErrorOf src = case typeOfSource newSession src of
  Left (ErrType err) -> Just err
  _ -> Nothing

-- | Spustí program a vrátí vypsané hodnoty výrazů na nejvyšší úrovni.
runAll :: String -> Either Error [String]
runAll src = case resultError result of
  Just err -> Left err
  Nothing -> Right [prettyValue (outputValue o) | o <- resultOutputs result, isNothing (outputName o)]
  where
    result = runSource "<test>" src newSession

-- | Hodnota posledního výrazu programu.
evalLast :: String -> Either Error String
evalLast src = runAll src >>= lastValue
  where
    lastValue vs = case reverse vs of
      v : _ -> Right v
      [] -> Left (ErrParse "the program has no top-level expression")

parseStripped :: String -> Either String Expr
parseStripped src = stripLoc <$> parseExpr "<test>" src
