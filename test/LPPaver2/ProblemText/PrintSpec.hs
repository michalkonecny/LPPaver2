{-# LANGUAGE NoRebindableSyntax #-}
{-# LANGUAGE OverloadedStrings #-}

module LPPaver2.ProblemText.PrintSpec (spec) where

import Control.Monad (forM_)
import Data.Map qualified as Map
import Data.Ratio ((%))
import BranchAndPrune.BranchAndPrune (Problem (..))
import Data.Text qualified as T
import LPPaver2.ExampleProblems (LPPProblemWithParamSpec (..), ParamSpec (..), exampleProblemsList)
import LPPaver2.ProblemText.Parse
import LPPaver2.ProblemText.Print
import LPPaver2.RealConstraints
import Test.Hspec
import Test.QuickCheck
import Prelude

-- | Whether an expression is a single literal.
isLiteral :: Expr -> Bool
isLiteral e = case Map.lookup e.root e.nodes of
  Just (ExprLit _) -> True
  _ -> False

genRational :: Gen Rational
genRational =
  oneof
    [ fromInteger <$> choose (-20, 20),
      (\n k -> n % (10 ^ k)) <$> choose (-100000, 100000) <*> choose (0 :: Int, 12),
      (\n k -> n % (2 ^ k)) <$> arbitrary <*> choose (0 :: Int, 40),
      (\n d -> n % getPositive d) <$> arbitrary <*> arbitrary
    ]

-- | Expressions the parser can produce: no negated number and no fraction of two numbers,
-- which the parser would fold, and no division by the number zero, which it rejects.
genExpr :: Int -> Gen Expr
genExpr size
  | size <= 0 = leaf
  | otherwise = frequency [(1, leaf), (2, unary), (4, binary)]
  where
    leaf = oneof [exprVar <$> elements ["x", "y", "z1", "eps'"], exprLit <$> genRational]
    sub = genExpr (size `div` 2)
    unary = do
      op <- elements [OpNeg, OpSqrt, OpSin, OpCos]
      e <- sub
      pure $ case op of
        OpNeg | isLiteral e -> expr1 OpSqrt e
        _ -> expr1 op e
    binary = do
      op <- elements [OpPlus, OpMinus, OpTimes, OpDivide]
      a <- sub
      b <- sub
      pure $ case op of
        OpDivide | isLiteral b -> expr2 OpTimes a b
        _ -> expr2 op a b

-- | Formulas the parser can produce: no negation applied directly to a comparison, which the parser would flip.
genForm :: Int -> Gen Form
genForm size
  | size <= 0 = leaf
  | otherwise = frequency [(2, leaf), (1, negation), (3, binary), (1, ifThenElse)]
  where
    leaf = frequency [(6, comparison), (1, pure formTrue), (1, pure formFalse)]
    comparison = formComp <$> elements [CompLe, CompLeq, CompEq, CompNeq] <*> genExpr 6 <*> genExpr 6
    sub = genForm (size `div` 2)
    negation = form1 ConnNeg <$> (sub `suchThat` (not . formIsComparison))
    binary = form2 <$> elements [ConnAnd, ConnOr, ConnImpl] <*> sub <*> sub
    ifThenElse = formIfThenElse <$> sub <*> sub <*> sub

spec :: Spec
spec = do
  describe "printBox and printForm" $
    forM_ exampleProblemsList $ \(name, exampleProblem) ->
      it ("print the example problem " ++ name ++ " so that it reads back with the same hashes") $ do
        let boxText = printBox exampleProblem.problem.scope exampleProblem.paramSpecs
            formText = printForm exampleProblem.problem.constraint
            result = parseProblemText boxText formText
        result.boxDiagnostics `shouldBe` []
        result.formulaDiagnostics `shouldBe` []
        case result.problem of
          Nothing -> expectationFailure "no problem"
          Just parsed -> do
            parsed.problem.scope.boxHash.unBoxHash `shouldBe` exampleProblem.problem.scope.boxHash.unBoxHash
            parsed.problem.constraint `shouldBe` exampleProblem.problem.constraint
            map paramSpecFields parsed.paramSpecs `shouldBe` map paramSpecFields exampleProblem.paramSpecs

  describe "printForm" $
    it "prints formulas so that they read back as the same formula" $
      property $
        forAll (sized genForm) $ \f ->
          let text = printForm f
           in counterexample (T.unpack text) $ parseFormText text === Right f

  describe "printRational" $ do
    it "prints numbers so that they read back exactly" $
      property $
        forAll genRational $ \q ->
          let text = "x <= " <> printRational q
           in counterexample (T.unpack text) $
                parseFormText text === Right (formComp CompLeq (exprVar "x") (exprLit q))
    it "prefers a decimal unless it is much longer than the fraction" $ do
      printRational (5 % 4) `shouldBe` "1.25"
      printRational (-3819831 % 4194304) `shouldBe` "-3819831/4194304"
      printRational (4498891 % 100000000000000) `shouldBe` "0.00000004498891"
      printRational (1 % 3) `shouldBe` "1/3"
      printRational (-7) `shouldBe` "-7"

  describe "printBox" $
    it "prints boxes with exactly representable bounds so that they read back with the same hash" $
      property $
        forAll genBounds $ \bounds ->
          let box = mkBox (zip ["x", "y", "z"] bounds)
              text = printBox box []
           in counterexample (T.unpack text) $
                fmap (\(b, _) -> b.boxHash.unBoxHash) (parseBoxText text) === Right box.boxHash.unBoxHash
  where
    paramSpecFields p = (p.paramName, p.defaultValue, p.minValue, p.maxValue)
    -- Bounds that mkBox represents exactly, like those of the example problems:
    -- dyadic, and close enough that the radius fits into the precision of the radius.
    genBounds = do
      n <- choose (1, 3)
      vectorOf n $ do
        a <- genDyadic
        b <- genDyadic
        pure (min a b, max a b)
    genDyadic = (\m k -> m % (2 ^ k)) <$> choose (-(2 ^ (20 :: Int)), 2 ^ (20 :: Int)) <*> choose (0 :: Int, 30)
