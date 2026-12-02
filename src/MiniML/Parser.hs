-- | Parser jazyka Mini-ML postavený na megaparsecu.
--
-- Priorita operátorů (od nejnižší):
--
-- > ||            (zprava)
-- > &&            (zprava)
-- > == <> < <= > >=   (neasociativní)
-- > :: @          (zprava)
-- > + -           (zleva)
-- > * / mod       (zleva)
-- > unární -
-- > aplikace funkce
--
-- Konstrukce @let@, @fun@, @if@ a @match@ sahají co nejdál doprava.
module MiniML.Parser
  ( parseProgram
  , parseExpr
  ) where

import Control.Applicative (empty, many, optional, some, (<|>))
import Control.Monad (void)
import Control.Monad.Combinators.Expr (Operator (..), makeExprParser)
import Data.Bifunctor (first)
import Data.Void (Void)
import Text.Megaparsec
  ( Parsec
  , SourcePos (..)
  , between
  , choice
  , eof
  , errorBundlePretty
  , getSourcePos
  , notFollowedBy
  , oneOf
  , option
  , runParser
  , sepBy
  , sepBy1
  , try
  , unPos
  , (<?>)
  )
import Text.Megaparsec.Char (alphaNumChar, char, letterChar, space1, string)
import qualified Text.Megaparsec.Char.Lexer as L

import MiniML.Syntax

type Parser = Parsec Void String

-- | Celý program: posloupnost deklarací @let@ a výrazů oddělených @;;@.
parseProgram :: FilePath -> String -> Either String Program
parseProgram = runP (sc *> many topItem <* eof)

-- | Jeden výraz (např. pro @:type@ v REPL).
parseExpr :: FilePath -> String -> Either String Expr
parseExpr = runP (sc *> expr <* eof)

runP :: Parser a -> FilePath -> String -> Either String a
runP p file src = first errorBundlePretty (runParser p file src)

-- Lexikální část --------------------------------------------------------

sc :: Parser ()
sc = L.space space1 empty (L.skipBlockCommentNested "(*" "*)")

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

sym :: String -> Parser ()
sym s = void (L.symbol sc s)

loc :: Parser Loc
loc = toLoc <$> getSourcePos
  where
    toLoc p = Loc (sourceName p) (unPos (sourceLine p)) (unPos (sourceColumn p))

identChar :: Parser Char
identChar = alphaNumChar <|> char '_' <|> char '\''

keywords :: [String]
keywords = ["let", "rec", "in", "fun", "if", "then", "else", "match", "with", "true", "false", "mod"]

keyword :: String -> Parser ()
keyword w = lexeme (try (string w *> notFollowedBy identChar)) <?> show w

-- | Identifikátor, který není klíčové slovo ani samotné @_@. Kontrola
-- proběhne před konzumací vstupu, takže chyba ukazuje na začátek slova.
identifier :: Parser Name
identifier = lexeme (try (notFollowedBy reserved *> raw)) <?> "identifier"
  where
    raw = (:) <$> (letterChar <|> char '_') <*> many identChar
    reserved = choice [try (string w *> notFollowedBy identChar) | w <- "_" : keywords]

opChars :: String
opChars = "+-*/<>=:@|&"

-- | Operátor, za kterým nesmí následovat další operátorový znak
-- (aby se @<@ nezaměnilo s @<=@ nebo @|@ s @||@).
operator :: String -> Parser ()
operator o = lexeme (try (string o *> notFollowedBy (oneOf opChars))) <?> show o

-- Program -------------------------------------------------------------

topItem :: Parser TopItem
topItem = (topLet <|> TopExpr <$> expr) <* optional (sym ";;")

-- | @let x = e@ je deklarace, @let x = e in body@ je obyčejný výraz.
topLet :: Parser TopItem
topLet = do
  l <- loc
  keyword "let"
  (isRec, name, rhs) <- binding
  body <- optional (keyword "in" *> expr)
  pure $ case body of
    Just b -> TopExpr (mkLet l isRec name rhs b)
    Nothing
      | isRec -> TopLetRec l name rhs
      | otherwise -> TopLet l name rhs

-- Výrazy ----------------------------------------------------------------

expr :: Parser Expr
expr = choice [letExpr, funExpr, ifExpr, matchExpr, opExpr] <?> "expression"

letExpr :: Parser Expr
letExpr = do
  l <- loc
  keyword "let"
  (isRec, name, rhs) <- binding
  keyword "in"
  mkLet l isRec name rhs <$> expr

mkLet :: Loc -> Bool -> Name -> Expr -> Expr -> Expr
mkLet l isRec = if isRec then ELetRec l else ELet l

-- | @[rec] f x y = e@; parametry se převedou na vnořené lambdy.
binding :: Parser (Bool, Name, Expr)
binding = do
  isRec <- option False (True <$ keyword "rec")
  name <- identifier
  params <- many param
  operator "="
  rhs <- expr
  pure (isRec, name, mkLams params rhs)

param :: Parser (Loc, Name)
param = (,) <$> loc <*> ("_" <$ keyword "_" <|> identifier)

mkLams :: [(Loc, Name)] -> Expr -> Expr
mkLams params body = foldr (uncurry ELam) body params

funExpr :: Parser Expr
funExpr = do
  keyword "fun"
  params <- some param
  operator "->"
  mkLams params <$> expr

ifExpr :: Parser Expr
ifExpr = do
  l <- loc
  keyword "if"
  c <- expr
  keyword "then"
  t <- expr
  keyword "else"
  EIf l c t <$> expr

matchExpr :: Parser Expr
matchExpr = do
  l <- loc
  keyword "match"
  scrut <- expr
  keyword "with"
  void (optional (operator "|"))
  EMatch l scrut <$> (alt `sepBy1` operator "|")
  where
    alt = do
      al <- loc
      pat <- patternP
      operator "->"
      Alt al pat <$> expr

opExpr :: Parser Expr
opExpr = makeExprParser appExpr operatorTable

operatorTable :: [[Operator Parser Expr]]
operatorTable =
  [ [Prefix negation]
  , [InfixL (binary "*" Mul), InfixL (binary "/" Div), InfixL (binaryKw "mod" Mod)]
  , [InfixL (binary "+" Add), InfixL (binary "-" Sub)]
  , [InfixR (binary "::" Cons), InfixR (binary "@" Append)]
  , [InfixN (binary s op) | (s, op) <- comparisons]
  , [InfixR (binary "&&" And)]
  , [InfixR (binary "||" Or)]
  ]
  where
    comparisons =
      [("==", Equal), ("<>", NotEqual), ("<=", LessEq), (">=", GreaterEq), ("<", Less), (">", Greater)]

binary :: String -> BinOp -> Parser (Expr -> Expr -> Expr)
binary s op = do
  l <- loc
  operator s
  pure (EBinOp l op)

binaryKw :: String -> BinOp -> Parser (Expr -> Expr -> Expr)
binaryKw w op = do
  l <- loc
  keyword w
  pure (EBinOp l op)

negation :: Parser (Expr -> Expr)
negation = do
  l <- loc
  operator "-"
  pure (negateExpr l)

-- | @-3@ je záporný literál, @-e@ je zkratka za @0 - e@.
negateExpr :: Loc -> Expr -> Expr
negateExpr l (ELit _ (LInt n)) = ELit l (LInt (negate n))
negateExpr l e = EBinOp l Sub (ELit l (LInt 0)) e

-- | Aplikace je posloupnost atomů: @f x y@ = @(f x) y@.
appExpr :: Parser Expr
appExpr = do
  f <- atom
  args <- many atom
  pure (foldl (\acc a -> EApp (exprLoc acc) acc a) f args)

atom :: Parser Expr
atom =
  choice
    [ intLit
    , boolLit "true" True
    , boolLit "false" False
    , EVar <$> loc <*> identifier
    , listLit
    , parenExpr
    ]

intLit :: Parser Expr
intLit = do
  l <- loc
  n <- lexeme (L.decimal <* notFollowedBy identChar)
  pure (ELit l (LInt n))

boolLit :: String -> Bool -> Parser Expr
boolLit w b = do
  l <- loc
  keyword w
  pure (ELit l (LBool b))

-- | @[a; b; c]@ je zkratka za @a :: b :: c :: []@.
listLit :: Parser Expr
listLit = do
  l <- loc
  items <- between (sym "[") (sym "]") (expr `sepBy` sym ";")
  pure (foldr (\e acc -> EBinOp (exprLoc e) Cons e acc) (ENil l) items)

-- | Závorky nebo dvojice @(a, b)@.
parenExpr :: Parser Expr
parenExpr = do
  l <- loc
  sym "("
  e1 <- expr
  e2 <- optional (sym "," *> expr)
  sym ")"
  pure (maybe e1 (EPair l e1) e2)

-- Vzory ---------------------------------------------------------------

patternP :: Parser Pattern
patternP = do
  p <- patAtom
  option p (PCons p <$> (operator "::" *> patternP))

patAtom :: Parser Pattern
patAtom =
  choice
    [ PWild <$ keyword "_"
    , PLit (LBool True) <$ keyword "true"
    , PLit (LBool False) <$ keyword "false"
    , PVar <$> identifier
    , PLit . LInt <$> lexeme (L.signed (pure ()) L.decimal <* notFollowedBy identChar)
    , foldr PCons PNil <$> between (sym "[") (sym "]") (patternP `sepBy` sym ";")
    , parenPattern
    ]
    <?> "pattern"

parenPattern :: Parser Pattern
parenPattern = do
  sym "("
  p1 <- patternP
  p2 <- optional (sym "," *> patternP)
  sym ")"
  pure (maybe p1 (PPair p1) p2)
