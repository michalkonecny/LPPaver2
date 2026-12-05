{-# LANGUAGE NoRebindableSyntax #-}
{-# LANGUAGE OverloadedStrings #-}

module LPPaver2.ProblemText.ParseSpec (spec) where

import Data.Either (isLeft)
import Data.Maybe (isJust)
import BranchAndPrune.BranchAndPrune (Problem (..))
import Data.Text (Text)
import LPPaver2.ExampleProblems (LPPProblemWithParamSpec (..), ParamSpec (..))
import LPPaver2.ProblemText.Parse
import LPPaver2.RealConstraints
import MixedTypesNumPrelude qualified as M
import Test.Hspec
import Prelude

x, y, z :: Expr
x = exprVar "x"
y = exprVar "y"
z = exprVar "z"

num :: Rational -> Expr
num = exprLit

-- | Parse a formula text that is expected to be valid.
form :: Text -> Form
form text = case parseFormText text of
  Right f -> f
  Left d -> error ("unexpected parse error: " ++ show d)

-- | Parse an expression, by comparing it with 0.
exprOf :: Text -> Form
exprOf text = form (text <> " <= 0")

atZero :: Expr -> Form
atZero e = formComp CompLeq e (num 0)

-- | The diagnostics of a problem, as (severity, start line, start column, message).
diagnosticsOf :: [Diagnostic] -> [(Severity, Int, Int, String)]
diagnosticsOf = map (\d -> (d.severity, d.range.startLine, d.range.startColumn, d.message))

spec :: Spec
spec = do
  describe "parseFormText, numbers" $ do
    it "reads decimals exactly" $
      exprOf "0.1" `shouldBe` atZero (num (1 / 10))
    it "reads exponents exactly" $ do
      exprOf "1e-9" `shouldBe` atZero (num (1 / 1000000000))
      exprOf "2.5E3" `shouldBe` atZero (num 2500)
    it "folds a fraction of two numbers into one literal" $
      exprOf "3/2" `shouldBe` atZero (num (3 / 2))
    it "folds a minus in front of a number into the literal" $ do
      exprOf "-3/2" `shouldBe` atZero (num (-3 / 2))
      exprOf "(-2) * x" `shouldBe` atZero (expr2 OpTimes (num (-2)) x)
    it "does not fold other operations on numbers" $ do
      exprOf "2 * 3" `shouldBe` atZero (expr2 OpTimes (num 2) (num 3))
      exprOf "x * 1/3" `shouldBe` atZero (expr2 OpDivide (expr2 OpTimes x (num 1)) (num 3))
    it "reports a division by the number zero" $
      parseFormText "x / 0 <= 1" `shouldSatisfy` isLeft

  describe "parseFormText, precedence" $ do
    it "reads + and - as left-associative" $
      exprOf "x - y - z" `shouldBe` atZero (expr2 OpMinus (expr2 OpMinus x y) z)
    it "binds unary minus more loosely than *" $
      exprOf "-x * y" `shouldBe` atZero (expr1 OpNeg (expr2 OpTimes x y))
    it "accepts a unary minus after a binary one" $
      exprOf "x - -y" `shouldBe` atZero (expr2 OpMinus x (expr1 OpNeg y))
    it "binds and more tightly than or, and or more tightly than ==>" $
      form "x <= 1 or x <= 2 and y <= 3 ==> z <= 4"
        `shouldBe` (((x M.<= num 1) M.|| ((x M.<= num 2) M.&& (y M.<= num 3))) `formImpl` (z M.<= num 4))
    it "reads and, or and ==> as right-associative" $ do
      form "x <= 1 and y <= 2 and z <= 3" `shouldBe` ((x M.<= num 1) M.&& ((y M.<= num 2) M.&& (z M.<= num 3)))
      form "x <= 1 ==> y <= 2 ==> z <= 3" `shouldBe` ((x M.<= num 1) `formImpl` ((y M.<= num 2) `formImpl` (z M.<= num 3)))
    it "extends the else branch as far as possible" $
      form "if x <= 0 then y <= 0 else y <= 1 and z <= 1"
        `shouldBe` formIfThenElse (x M.<= num 0) (y M.<= num 0) ((y M.<= num 1) M.&& (z M.<= num 1))
    it "tells a parenthesised formula from a parenthesised expression" $ do
      form "(x <= y) and (x + 1) <= y" `shouldBe` ((x M.<= y) M.&& (expr2 OpPlus x (num 1) M.<= y))
      form "((x <= y))" `shouldBe` (x M.<= y)

  describe "parseFormText agrees with the DSL" $ do
    it "on the comparison operators" $ do
      form "x < y" `shouldBe` (x M.< y)
      form "x <= y" `shouldBe` (x M.<= y)
      form "x > y" `shouldBe` (x M.> y)
      form "x >= y" `shouldBe` (x M.>= y)
      form "x = y" `shouldBe` (x M.== y)
      form "x == y" `shouldBe` (x M.== y)
      form "x != y" `shouldBe` (x M./= y)
    it "on not, which flips a comparison" $ do
      form "not x <= y" `shouldBe` M.not (x M.<= y)
      form "not (x = y)" `shouldBe` M.not (x M.== y)
      form "not true" `shouldBe` M.not formTrue
    it "on the functions" $
      exprOf "sqrt(x) + sin(y) * cos(z)" `shouldBe` atZero (M.sqrt x M.+ M.sin y M.* M.cos z)
    it "on the Unicode spellings" $ do
      form "x ≤ y ∧ ¬ (y ≥ z) ∨ x ≠ z ⇒ x⋅y < z" `shouldBe` form "x <= y and not (y >= z) or x != z ==> x * y < z"
      form "x <= 1 && y <= z || false => true" `shouldBe` form "x <= 1 and y <= z or false ==> true"

  describe "parseFormText, syntax errors" $ do
    it "rejects chained comparisons" $
      parseFormText "x <= y <= z" `shouldSatisfy` isLeft
    it "rejects reserved words as variables" $
      parseFormText "in <= 1" `shouldSatisfy` isLeft
    it "rejects an expression that is not a formula" $
      parseFormText "x + 1" `shouldSatisfy` isLeft
    it "rejects an empty text" $
      parseFormText "  # just a comment\n" `shouldSatisfy` isLeft
    it "reports the line and column of the error" $
      case parseFormText "x <= 1 and\n  y <= * 2" of
        Left d -> do
          (d.range.startLine, d.range.startColumn) `shouldBe` (2, 8)
          d.range.startOffset `shouldBe` 18
        Right _ -> expectationFailure "expected a parse error"

  describe "parseBoxText" $ do
    it "makes the box of the variables to split, in their order, and the parameters" $
      case parseBoxText "y in [-1, 3/2]  # comment\nx ∈ [0, 0.25]\nparam eps = 0.1 in [0, 1]" of
        Right (box, params) -> do
          box.boxHash.unBoxHash `shouldBe` (mkBox [("y", (-1, 3 / 2)), ("x", (0, 1 / 4))]).boxHash.unBoxHash
          map (\p -> (p.paramName, p.defaultValue, p.minValue, p.maxValue)) params
            `shouldBe` [("eps", 1 / 10, 0, 1)]
        Left ds -> expectationFailure (show ds)
    it "rejects a division by zero in a bound" $
      isLeft (parseBoxText "x in [0, 1/0]") `shouldBe` True

  describe "parseProblemText" $ do
    let result boxText formText = parseProblemText boxText formText
    it "gives the problem when there are no errors" $ do
      let r = result "x in [0, 1]\nparam eps = 0.5 in [0, 1]" "x <= eps"
      r.boxDiagnostics `shouldBe` []
      r.formulaDiagnostics `shouldBe` []
      fmap (\p -> p.problem.constraint) r.problem `shouldBe` Just (x M.<= exprVar "eps")
    it "reports each use of an undeclared variable" $ do
      let r = result "x in [0, 1]" "x <= y and\ny >= 0"
      diagnosticsOf r.formulaDiagnostics
        `shouldBe` [ (SeverityError, 1, 6, "y is not declared in the box"),
                     (SeverityError, 2, 1, "y is not declared in the box")
                   ]
      isJust r.problem `shouldBe` False
    it "warns about a declared variable that the formula does not use, but still gives the problem" $ do
      let r = result "x in [0, 1]\ny in [0, 1]" "x <= 1"
      diagnosticsOf r.boxDiagnostics `shouldBe` [(SeverityWarning, 2, 1, "y does not occur in the formula")]
      isJust r.problem `shouldBe` True
    it "reports duplicate declarations and empty intervals" $ do
      let r = result "x in [0, 1]\nx in [2, 1]" "x <= 1"
      diagnosticsOf r.boxDiagnostics
        `shouldBe` [ (SeverityError, 2, 1, "x is declared more than once"),
                     (SeverityError, 2, 6, "the lower bound of x is greater than its upper bound")
                   ]
    it "warns about an interval of width zero" $
      diagnosticsOf (result "x in [1, 1]" "x <= 1").boxDiagnostics
        `shouldBe` [(SeverityWarning, 1, 6, "the interval of x has width zero")]
    it "reports a parameter default outside its range" $
      diagnosticsOf (result "x in [0, 1]\nparam p = 2 in [0, 1]" "x <= p").boxDiagnostics
        `shouldBe` [(SeverityError, 2, 11, "the default value of p is outside its range")]
    it "requires a variable to split" $ do
      let r = result "param p = 0 in [0, 1]" "p <= 1"
      map (.message) r.boxDiagnostics `shouldBe` ["declare at least one variable to split, such as: x in [0, 1]"]
      isJust r.problem `shouldBe` False
    it "reports a syntax error in either text without checking the other against it" $ do
      let r = result "x in [0, 1" "y <="
      map (.severity) r.boxDiagnostics `shouldBe` [SeverityError]
      map (.severity) r.formulaDiagnostics `shouldBe` [SeverityError]
      isJust r.problem `shouldBe` False

  describe "reservedWords" $
    it "are rejected as variable names in the box" $
      mapM_ (\w -> isLeft (parseBoxText (w <> " in [0, 1]")) `shouldBe` True) reservedWords
