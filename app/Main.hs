-- | Příkazová řádka: spuštění souboru, typová kontrola a REPL.
module Main (main) where

import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe, isNothing)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hFlush, hPutStr, hPutStrLn, hSetEncoding, isEOF, stderr, stdin, stdout)

import MiniML.Eval (prettyValue)
import MiniML.Interpreter
import MiniML.Types (prettyScheme)

main :: IO ()
main = do
  setLocaleEncoding utf8
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
  args <- getArgs
  case args of
    [] -> repl
    ["--help"] -> putStr usage
    ["check", file] -> checkFile file
    ["run", file] -> runFile file
    [file] -> runFile file
    _ -> hPutStr stderr usage >> exitFailure

usage :: String
usage =
  unlines
    [ "usage: mini-ml               start the REPL"
    , "       mini-ml FILE.ml       run a program, print values of top-level expressions"
    , "       mini-ml check FILE.ml type-check a program, print the type of every item"
    ]

runFile :: FilePath -> IO ()
runFile file = do
  src <- readFile file
  let result = runSource file src newSession
  mapM_ (putStrLn . prettyValue . outputValue) (filter (isNothing . outputName) (resultOutputs result))
  mapM_ (failWith file src) (resultError result)

checkFile :: FilePath -> IO ()
checkFile file = do
  src <- readFile file
  case checkSource file src newSession of
    Left err -> failWith file src err
    Right items -> mapM_ (\(name, sc) -> putStrLn (fromMaybe "-" name ++ " : " ++ prettyScheme sc)) items

failWith :: FilePath -> String -> Error -> IO ()
failWith file src err = hPutStr stderr (renderError file src err) >> exitFailure

-- REPL ------------------------------------------------------------------

replFile :: FilePath
replFile = "<repl>"

repl :: IO ()
repl = do
  putStrLn "Mini-ML  (:help for commands, :quit to exit)"
  loop newSession

loop :: Session -> IO ()
loop sess = do
  putStr "ml> "
  hFlush stdout
  done <- isEOF
  if done then putStrLn "" else getLine >>= command sess

command :: Session -> String -> IO ()
command sess input = case break isSpace (trim input) of
  ("", _) -> loop sess
  (cmd, rest)
    | cmd `elem` [":q", ":quit"] -> pure ()
    | cmd `elem` [":t", ":type"] -> do
        case typeOfSource sess rest of
          Left err -> hPutStr stderr (renderError replFile rest err)
          Right sc -> putStrLn (trim rest ++ " : " ++ prettyScheme sc)
        loop sess
    | cmd `elem` [":h", ":help"] -> putStr replHelp >> loop sess
    | cmd == ":env" -> do
        mapM_ (\(name, sc) -> putStrLn (name ++ " : " ++ prettyScheme sc)) (sessionBindings sess)
        loop sess
    | take 1 cmd == ":" -> hPutStrLn stderr ("unknown command " ++ cmd) >> loop sess
    | otherwise -> evalLine sess input >>= loop

evalLine :: Session -> String -> IO Session
evalLine sess input = do
  let result = runSource replFile input sess
  mapM_ (putStrLn . describe) (resultOutputs result)
  case resultError result of
    Nothing -> pure (resultSession result)
    Just err -> hPutStr stderr (renderError replFile input err) >> pure sess
  where
    describe (Output name sc v) =
      maybe "-" ("val " ++) name ++ " : " ++ prettyScheme sc ++ " = " ++ prettyValue v

replHelp :: String
replHelp =
  unlines
    [ "  let x = e          define a value (let rec f x = ... for recursion)"
    , "  e                  evaluate an expression"
    , "  :type e, :t e      show the inferred type of an expression"
    , "  :env               list all definitions with their types"
    , "  :quit, :q          exit"
    ]

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
