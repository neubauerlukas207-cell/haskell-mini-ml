-- | Spojení parseru, typové kontroly a vyhodnocovače + výpis chyb.
module MiniML.Interpreter
  ( Session
  , Error (..)
  , Output (..)
  , RunResult (..)
  , emptySession
  , newSession
  , runSource
  , checkSource
  , typeOfSource
  , sessionBindings
  , renderError
  ) where

import Data.Bifunctor (first)
import qualified Data.Map as Map

import MiniML.Eval
import MiniML.Infer
import MiniML.Parser
import MiniML.Stdlib
import MiniML.Syntax
import MiniML.Types

-- | Stav interpretu: typy a hodnoty definovaných jmen.
data Session = Session
  { sessionTypes :: TypeEnv
  , sessionValues :: Env
  }

data Error
  = ErrParse String
  | ErrType TypeError
  | ErrRuntime RuntimeError
  deriving (Eq, Show)

-- | Výsledek jedné položky programu.
data Output = Output
  { outputName :: Maybe Name
  -- ^ jméno u deklarace, 'Nothing' u výrazu
  , outputScheme :: Scheme
  , outputValue :: Value
  }

data RunResult = RunResult
  { resultOutputs :: [Output]
  -- ^ výstupy položek vyhodnocených před případnou chybou
  , resultError :: Maybe Error
  , resultSession :: Session
  -- ^ při chybě původní session
  }

emptySession :: Session
emptySession = Session emptyTypeEnv Map.empty

-- | Session s načtenou standardní knihovnou.
newSession :: Session
newSession = case runSource stdlibName stdlibSource emptySession of
  RunResult _ Nothing sess -> sess
  RunResult _ (Just err) _ -> error ("the standard library failed to load: " ++ show err)

-- | Celý program se nejdřív typově zkontroluje a teprve potom vyhodnotí.
runSource :: FilePath -> String -> Session -> RunResult
runSource file src sess = case checkProgram file src sess of
  Left err -> RunResult [] (Just err) sess
  Right (prog, tenv, schemes) ->
    let (outs, failure, venv) = evalItems (sessionValues sess) (zip prog schemes)
     in case failure of
          Nothing -> RunResult outs Nothing (Session tenv venv)
          Just err -> RunResult outs (Just (ErrRuntime err)) sess

-- | Jen typová kontrola: jméno (u deklarací) a typ každé položky.
checkSource :: FilePath -> String -> Session -> Either Error [(Maybe Name, Scheme)]
checkSource file src sess = do
  (prog, _, schemes) <- checkProgram file src sess
  pure (zip (map itemName prog) schemes)

-- | Typ výrazu (příkaz @:type@ v REPL).
typeOfSource :: Session -> String -> Either Error Scheme
typeOfSource sess src = do
  e <- first ErrParse (parseExpr "<repl>" src)
  first ErrType (inferExpr (sessionTypes sess) e)

sessionBindings :: Session -> [(Name, Scheme)]
sessionBindings = Map.toList . sessionTypes

checkProgram :: FilePath -> String -> Session -> Either Error (Program, TypeEnv, [Scheme])
checkProgram file src sess = do
  prog <- first ErrParse (parseProgram file src)
  (tenv, schemes) <- first ErrType (checkItems (sessionTypes sess) prog)
  pure (prog, tenv, schemes)

checkItems :: TypeEnv -> [TopItem] -> Either TypeError (TypeEnv, [Scheme])
checkItems env [] = Right (env, [])
checkItems env (item : rest) = do
  (env', sc) <- inferTop env item
  (envFinal, scs) <- checkItems env' rest
  pure (envFinal, sc : scs)

-- | Vyhodnocuje položky postupně; výstupy vznikají líně, takže se
-- vypíšou i ty, které předcházejí běhové chybě.
evalItems :: Env -> [(TopItem, Scheme)] -> ([Output], Maybe RuntimeError, Env)
evalItems env [] = ([], Nothing, env)
evalItems env ((item, sc) : rest) = case evalTop env item of
  Left err -> ([], Just err, env)
  Right (env', v) ->
    let (outs, failure, envFinal) = evalItems env' rest
     in (Output (itemName item) sc v : outs, failure, envFinal)

itemName :: TopItem -> Maybe Name
itemName item = case item of
  TopLet _ x _ -> Just x
  TopLetRec _ x _ -> Just x
  TopExpr _ -> Nothing

-- | Chyba ve formátu @soubor:řádek:sloupec: zpráva@ s výřezem zdroje.
renderError :: FilePath -> String -> Error -> String
renderError file src err = case err of
  ErrParse msg -> msg
  ErrType te -> located (typeErrorLoc te) ("type error: " ++ typeErrorMessage te)
  ErrRuntime re -> located (runtimeErrorLoc re) ("runtime error: " ++ runtimeErrorMessage re)
  where
    located l = formatAt (sourceOf (locFile l)) l
    sourceOf f
      | f == file = Just src
      | f == stdlibName = Just stdlibSource
      | otherwise = Nothing

formatAt :: Maybe String -> Loc -> String -> String
formatAt source (Loc file ln col) msg = unlines (header : excerpt)
  where
    header = file ++ ":" ++ show ln ++ ":" ++ show col ++ ": " ++ msg
    gutter = replicate (length (show ln)) ' '
    excerpt = case source >>= nthLine of
      Nothing -> []
      Just text ->
        [ gutter ++ " |"
        , show ln ++ " | " ++ text
        , gutter ++ " | " ++ replicate (col - 1) ' ' ++ "^"
        ]
    nthLine s = case drop (ln - 1) (lines s) of
      text : _ | ln >= 1 -> Just text
      _ -> Nothing
