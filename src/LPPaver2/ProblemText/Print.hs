{-# LANGUAGE NoRebindableSyntax #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Printing problems in the syntax read by "LPPaver2.ProblemText.Parse".
--
-- Printing is exact: numbers are printed as integers, finite decimals or fractions,
-- and parsing the printed text gives back the same hashes.
-- This holds for the boxes made by 'mkBox' and for the formulas the parser can produce,
-- ie those without a negation of a number, a division of a number by a number,
-- or a @¬@ applied directly to a comparison, which the parser would fold or flip.
-- Every formula written with the DSL in "LPPaver2.ExampleProblems" is of this kind.
--
-- Shared subexpressions are printed in full each time they occur.
module LPPaver2.ProblemText.Print
  ( printBox,
    printForm,
    printExpr,
    printRational,
  )
where

import AERN2.MP qualified as MP
import Data.Map qualified as Map
import Data.Ratio (denominator, numerator)
import Data.Text (Text)
import Data.Text qualified as T
import LPPaver2.ExampleProblems (ParamSpec (..))
import LPPaver2.RealConstraints
import MixedTypesNumPrelude qualified as M
import Prelude

-- | The box text for a box and its parameters: one line for each variable to split, in split order,
-- then one line for each parameter.
--
-- The bounds printed are the exact endpoints of the box's intervals. 'mkBox' stores an interval
-- as a centre and a radius, rounding outwards, so these are the bounds the box was made from
-- only if they can be represented exactly, as for every example problem. Otherwise the printed
-- bounds are long fractions slightly outside the original ones, and reading them back
-- rounds outwards again.
--
-- Only the variables in the box's split order are printed, and an excluded region is ignored,
-- since neither can be written in the box text.
printBox :: Box -> [ParamSpec] -> Text
printBox box paramSpecs =
  T.unlines $
    [ T.pack v <> " in " <> printInterval (ballBounds ball)
      | v <- box.box_.splitOrder,
        Just ball <- [Map.lookup v box.box_.varDomains]
    ]
      ++ [ "param " <> T.pack spec.paramName <> " = " <> printRational spec.defaultValue <> " in " <> printInterval (spec.minValue, spec.maxValue)
           | spec <- paramSpecs
         ]
  where
    printInterval (l, u) = "[" <> printRational l <> ", " <> printRational u <> "]"
    ballBounds ball = (M.rational l, M.rational u)
      where
        (l, u) = MP.endpoints ball

-- | A rational number exactly, as an integer, a finite decimal or a fraction @p/q@.
-- A decimal is preferred unless it is more than 3 characters longer than the fraction,
-- so that @5/4@ is printed as @1.25@ but @1/1024@ stays a fraction.
-- Negative numbers start with @-@.
printRational :: Rational -> Text
printRational q
  | denominator q == 1 = tshow (numerator q)
  | otherwise = case finiteDecimal q of
      Just decimal | T.length decimal <= T.length fraction + 3 -> decimal
      _ -> fraction
  where
    fraction = tshow (numerator q) <> "/" <> tshow (denominator q)

-- | The decimal expansion of a rational number, if it is finite.
finiteDecimal :: Rational -> Maybe Text
finiteDecimal q
  | rest /= 1 = Nothing
  | otherwise = Just $ sign <> T.pack integerPart <> "." <> T.pack fractionalPart
  where
    d = denominator q
    (twos, afterTwos) = factorOut 2 d
    (fives, rest) = factorOut 5 afterTwos
    places = max twos fives
    scaled = abs (numerator q) * (10 ^ places `div` d)
    digits = padLeft (fromInteger places + 1) (show scaled)
    (integerPart, fractionalPart) = splitAt (length digits - fromInteger places) digits
    sign = if numerator q < 0 then "-" else ""
    padLeft n s = replicate (n - length s) '0' ++ s
    factorOut :: Integer -> Integer -> (Integer, Integer)
    factorOut p n
      | n `mod` p == 0 = let (k, m) = factorOut p (n `div` p) in (k + 1, m)
      | otherwise = (0, n)

tshow :: (Show a) => a -> Text
tshow = T.pack . show

------------------------------------------------
-- Expressions and formulas
------------------------------------------------

-- | A printed expression or formula with the precedence level of its outermost operator.
-- A lower level binds more tightly; 0 is an atom.
data Printed = Printed {text :: Text, level :: Int}

-- | The text, in parentheses if its level is above the given one.
atMost :: Int -> Printed -> Text
atMost maxLevel p
  | p.level <= maxLevel = p.text
  | otherwise = "(" <> p.text <> ")"

-- Expression levels:
-- 0 atoms; 1 @*@ and @/@ (left-associative); 2 unary @-@; 3 @+@ and @-@ (left-associative).
-- A unary @-@ binds more loosely than @*@, so @-x * y@ is @-(x * y)@.

printExpr :: Expr -> Text
printExpr e = (printExprH e.nodes e.root).text

printExprH :: ExprStore -> ExprHash -> Printed
printExprH store h =
  case Map.lookup h store of
    Nothing -> error "printExpr: a hash is missing from the store"
    Just node -> case node of
      ExprVar v -> Printed (T.pack v) 0
      ExprLit q -> printLiteral q
      ExprUnary OpNeg a -> Printed ("-" <> atMost 1 (sub a)) 2
      ExprUnary OpSqrt a -> function "sqrt" a
      ExprUnary OpSin a -> function "sin" a
      ExprUnary OpCos a -> function "cos" a
      ExprBinary OpPlus a b -> Printed (atMost 3 (sub a) <> " + " <> atMost 1 (sub b)) 3
      ExprBinary OpMinus a b -> Printed (atMost 3 (sub a) <> " - " <> atMost 1 (sub b)) 3
      ExprBinary OpTimes a b -> Printed (atMost 1 (sub a) <> " * " <> atMost 0 (sub b)) 1
      ExprBinary OpDivide a b -> Printed (atMost 1 (sub a) <> " / " <> atMost 0 (sub b)) 1
  where
    sub = printExprH store
    function name a = Printed (name <> "(" <> (sub a).text <> ")") 0

-- | A literal. A fraction @p/q@ reads back as a single literal, but has the level of a division.
-- A negative number is put in parentheses, so that it reads back as a single literal.
printLiteral :: Rational -> Printed
printLiteral q
  | q < 0 = Printed ("(" <> printed <> ")") 0
  | "/" `T.isInfixOf` printed = Printed printed 1
  | otherwise = Printed printed 0
  where
    printed = printRational q

-- Formula levels:
-- 0 atoms; 1 @not@; 2 @and@; 3 @or@; 4 @==>@ (all three right-associative); 5 @if then else@.

-- | The formula text. The operands of a top-level chain of @and@, @or@ or @==>@ go on separate lines.
printForm :: Form -> Text
printForm form =
  case Map.lookup form.root form.nodesF of
    Just (FormBinary conn a b) -> T.intercalate "\n" (chain conn a b)
    _ -> (printFormH form form.root).text
  where
    chain conn a b =
      atMost (connLevel conn - 1) (printFormH form a)
        : case Map.lookup b form.nodesF of
          Just (FormBinary conn2 a2 b2)
            | conn2 == conn -> prefixFirst (connText conn <> " ") (chain conn a2 b2)
          _ -> [connText conn <> " " <> atMost (connLevel conn) (printFormH form b)]
    prefixFirst prefix (line : rest) = (prefix <> line) : rest
    prefixFirst _ [] = []

connLevel :: BinaryConn -> Int
connLevel ConnAnd = 2
connLevel ConnOr = 3
connLevel ConnImpl = 4

connText :: BinaryConn -> Text
connText ConnAnd = "and"
connText ConnOr = "or"
connText ConnImpl = "==>"

compText :: BinaryComp -> Text
compText CompLe = "<"
compText CompLeq = "<="
compText CompEq = "="
compText CompNeq = "!="

printFormH :: Form -> FormHash -> Printed
printFormH form h =
  case Map.lookup h form.nodesF of
    Nothing -> error "printForm: a hash is missing from the store"
    Just node -> case node of
      FormComp comp a b -> Printed (expr a <> " " <> compText comp <> " " <> expr b) 0
      FormUnary ConnNeg a -> Printed ("not " <> atMost 1 (sub a)) 1
      FormBinary conn a b ->
        let l = connLevel conn
         in Printed (atMost (l - 1) (sub a) <> " " <> connText conn <> " " <> atMost l (sub b)) l
      FormIfThenElse c t e ->
        Printed ("if " <> (sub c).text <> " then " <> (sub t).text <> " else " <> (sub e).text) 5
      FormTrue -> Printed "true" 0
      FormFalse -> Printed "false" 0
  where
    sub = printFormH form
    expr eh = (printExprH form.nodesE eh).text
