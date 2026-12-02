module ParserSpec (spec) where

import Data.Either (isLeft)
import Data.List (isInfixOf)
import Test.Hspec

import Helpers (parseStripped)
import MiniML.Parser (parseExpr, parseProgram)
import MiniML.Syntax

v :: Name -> Expr
v = EVar noLoc

int :: Integer -> Expr
int = ELit noLoc . LInt

bin :: BinOp -> Expr -> Expr -> Expr
bin = EBinOp noLoc

app :: Expr -> Expr -> Expr
app = EApp noLoc

nil :: Expr
nil = ENil noLoc

parseErrorOf :: String -> String
parseErrorOf src = either id (const "") (parseExpr "<test>" src)

spec :: Spec
spec = do
  describe "operator precedence" $ do
    it "multiplication binds tighter than addition" $
      parseStripped "1 + 2 * 3" `shouldBe` Right (bin Add (int 1) (bin Mul (int 2) (int 3)))

    it "subtraction is left-associative" $
      parseStripped "10 - 3 - 2" `shouldBe` Right (bin Sub (bin Sub (int 10) (int 3)) (int 2))

    it "application binds tighter than any operator" $
      parseStripped "f x y + g 1" `shouldBe` Right (bin Add (app (app (v "f") (v "x")) (v "y")) (app (v "g") (int 1)))

    it ":: is right-associative and below +" $
      parseStripped "1 + 1 :: xs" `shouldBe` Right (bin Cons (bin Add (int 1) (int 1)) (v "xs"))

    it "&& binds tighter than ||" $
      parseStripped "a || b && c" `shouldBe` Right (bin Or (v "a") (bin And (v "b") (v "c")))

    it "comparisons are non-associative" $
      parseStripped "1 < 2 < 3" `shouldSatisfy` isLeft

    it "<= is not read as < followed by =" $
      parseStripped "a <= b" `shouldBe` Right (bin LessEq (v "a") (v "b"))

  describe "literals and sugar" $ do
    it "desugars list literals to cons cells" $
      parseStripped "[1; 2; 3]" `shouldBe` parseStripped "1 :: 2 :: 3 :: []"

    it "parses the empty list" $
      parseStripped "[]" `shouldBe` Right nil

    it "folds unary minus on literals into negative literals" $ do
      parseStripped "-3" `shouldBe` Right (int (-3))
      parseStripped "f (-1)" `shouldBe` Right (app (v "f") (int (-1)))
      parseStripped "2 - -1" `shouldBe` Right (bin Sub (int 2) (int (-1)))

    it "treats unary minus on other expressions as 0 - e" $
      parseStripped "- x" `shouldBe` Right (bin Sub (int 0) (v "x"))

    it "parses pairs" $
      parseStripped "(1, true)" `shouldBe` Right (EPair noLoc (int 1) (ELit noLoc (LBool True)))

    it "desugars function definitions with parameters to lambdas" $
      parseStripped "let f x y = x in f"
        `shouldBe` Right (ELet noLoc "f" (ELam noLoc "x" (ELam noLoc "y" (v "x"))) (v "f"))

    it "allows _ as a lambda parameter" $
      parseStripped "fun _ -> 1" `shouldBe` Right (ELam noLoc "_" (int 1))

  describe "match" $ do
    it "parses alternatives with nested patterns (leading | optional)" $
      parseStripped "match xs with [] -> 0 | x :: (y, _) :: _ -> x"
        `shouldBe` Right
          ( EMatch
              noLoc
              (v "xs")
              [ Alt noLoc PNil (int 0)
              , Alt noLoc (PCons (PVar "x") (PCons (PPair (PVar "y") PWild) PWild)) (v "x")
              ]
          )

    it "parses list and negative literal patterns" $
      parseStripped "match l with | [-1; true] -> 1"
        `shouldBe` Right (EMatch noLoc (v "l") [Alt noLoc (PCons (PLit (LInt (-1))) (PCons (PLit (LBool True)) PNil)) (int 1)])

  describe "lexical details" $ do
    it "skips nested comments" $
      parseStripped "(* a (* nested *) comment *) 1 (* end *)" `shouldBe` Right (int 1)

    it "does not accept keywords as identifiers" $
      parseStripped "let let = 1 in let" `shouldSatisfy` isLeft

    it "accepts primes and underscores in identifiers" $
      parseStripped "xs' _tmp" `shouldBe` Right (app (v "xs'") (v "_tmp"))

  describe "programs" $ do
    it "distinguishes declarations from let-expressions" $
      fmap (map stripItem) (parseProgram "<test>" "let x = 1\nlet y = 2 in y;;\nx")
        `shouldBe` Right [TopLet noLoc "x" (int 1), TopExpr (ELet noLoc "y" (int 2) (v "y")), TopExpr (v "x")]

    it "parses let rec declarations" $
      fmap (map stripItem) (parseProgram "<test>" "let rec f x = f x")
        `shouldBe` Right [TopLetRec noLoc "f" (ELam noLoc "x" (app (v "f") (v "x")))]

  describe "errors" $ do
    it "reports the position of a missing expression" $
      parseErrorOf "let x = in 1" `shouldSatisfy` ("<test>:1:9:" `isInfixOf`)

    it "reports an unexpected end of input" $
      parseErrorOf "1 +" `shouldSatisfy` ("<test>:1:4:" `isInfixOf`)

    it "reports the line of an error in a multi-line program" $
      either id (const "") (parseProgram "prog.ml" "let x = 1\nlet y = (2,\n")
        `shouldSatisfy` ("prog.ml:3:1:" `isInfixOf`)
  where
    stripItem item = case item of
      TopLet _ x e -> TopLet noLoc x (stripLoc e)
      TopLetRec _ x e -> TopLetRec noLoc x (stripLoc e)
      TopExpr e -> TopExpr (stripLoc e)
