{-# LANGUAGE NoRebindableSyntax #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Reading a problem from the two texts of the problem editor: a box text that declares
-- the variables and parameters, and a formula text.
--
-- The syntax is described in docs/problem-editor.md. In short:
--
-- > x in [0, 2]
-- > param eps = 0.1 in [0, 1]
--
-- > (x + eps <= y and y <= z) ==> x <= z
--
-- The formula is built with the same functions as the Haskell DSL in "LPPaver2.ExampleProblems",
-- so that a text and the DSL expression it spells give the same hashes. In particular:
--
-- * Numbers are read exactly, as rationals: @0.1@ is @1/10@.
-- * A @/@ between two numbers and a @-@ in front of a number are folded into one literal,
--   as Haskell folds them in the DSL. Nothing else is folded.
-- * @not@ flips a comparison, as the DSL's @not@ does, and @>@ and @>=@ swap their operands.
module LPPaver2.ProblemText.Parse
  ( Severity (..),
    SourceRange (..),
    Diagnostic (..),
    isError,
    wholeTextRange,
    ProblemTextResult (..),
    parseProblemText,
    parseBoxText,
    parseFormText,
    reservedWords,
  )
where

import BranchAndPrune.BranchAndPrune (Problem (..))
import Control.Monad (void, when)
import Data.Char (isAlpha, isAlphaNum, isDigit)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map qualified as Map
import Data.Ratio ((%))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void (Void)
import GHC.Generics (Generic)
import Data.Maybe (isJust, isNothing)
import LPPaver2.ExampleProblems (LPPProblemWithParamSpec (..), ParamSpec (..))
import LPPaver2.RealConstraints
import MixedTypesNumPrelude qualified as M
import Text.Megaparsec
import Text.Megaparsec.Char (char, char', space1, string)
import Text.Megaparsec.Char.Lexer qualified as L
import Prelude

------------------------------------------------
-- Diagnostics
------------------------------------------------

data Severity = SeverityError | SeverityWarning
  deriving (Eq, Show, Generic)

-- | A range of characters in a text, from start (inclusive) to end (exclusive).
--
-- Offsets count characters from 0. Lines and columns count from 1, and columns count characters.
data SourceRange = SourceRange
  { startOffset :: Int,
    endOffset :: Int,
    startLine :: Int,
    startColumn :: Int,
    endLine :: Int,
    endColumn :: Int
  }
  deriving (Eq, Show, Generic)

-- | An error or a warning about one of the two texts.
data Diagnostic = Diagnostic
  { severity :: Severity,
    range :: SourceRange,
    message :: String
  }
  deriving (Eq, Show, Generic)

isError :: Diagnostic -> Bool
isError d = d.severity == SeverityError

-- | The result of reading a problem from its box text and formula text.
data ProblemTextResult = ProblemTextResult
  { -- | errors and warnings about the box text
    boxDiagnostics :: [Diagnostic],
    -- | errors and warnings about the formula text
    formulaDiagnostics :: [Diagnostic],
    -- | the problem, present exactly when there are no errors (warnings are allowed)
    problem :: Maybe LPPProblemWithParamSpec
  }

-- | A range by character offsets, before it is converted to a 'SourceRange'.
type Span = (Int, Int)

toSourceRange :: Text -> Span -> SourceRange
toSourceRange text (start, end) =
  SourceRange
    { startOffset = start,
      endOffset = end,
      startLine = startL,
      startColumn = startC,
      endLine = endL,
      endColumn = endC
    }
  where
    (startL, startC) = lineColumn start
    (endL, endC) = lineColumn end
    lineStarts = 0 : [i + 1 | (i, c) <- zip [0 ..] (T.unpack text), c == '\n']
    lineColumn offset =
      (length before, offset - last (0 : before) + 1)
      where
        before = takeWhile (<= offset) lineStarts

-- | The range of a whole text, for a diagnostic about the text as a whole.
wholeTextRange :: Text -> SourceRange
wholeTextRange text = toSourceRange text (0, T.length text)

diagnostic :: Text -> Severity -> Span -> String -> Diagnostic
diagnostic text severity sp message =
  Diagnostic {severity, range = toSourceRange text sp, message}

-- | The first error of a failed parse, as a diagnostic.
bundleDiagnostic :: Text -> ParseErrorBundle Text Void -> Diagnostic
bundleDiagnostic text bundle =
  diagnostic text SeverityError (start, end) message
  where
    err = NE.head bundle.bundleErrors
    start = errorOffset err
    end = case err of
      TrivialError _ (Just (Tokens ts)) _ -> start + NE.length ts
      _ -> min (T.length text) (start + 1)
    message = List.intercalate "; " $ lines $ parseErrorTextPretty err

------------------------------------------------
-- Lexer
------------------------------------------------

type Parser = Parsec Void Text

-- | Words that cannot be used as variable names.
reservedWords :: [Text]
reservedWords = ["and", "or", "not", "if", "then", "else", "true", "false", "sqrt", "sin", "cos", "in", "param"]

-- | Whitespace and comments, which run from @#@ to the end of the line.
spaceConsumer :: Parser ()
spaceConsumer = L.space space1 (L.skipLineComment "#") empty

-- | Parse a token, skip the whitespace after it and return the token's span, without the whitespace.
spanned :: Parser a -> Parser (a, Span)
spanned p = do
  start <- getOffset
  a <- p
  end <- getOffset
  spaceConsumer
  pure (a, (start, end))

-- | One of the given spellings of an operator.
operator :: [Text] -> Parser ()
operator spellings = void $ spanned $ choice (map string spellings)

-- | An operator spelling that must not be followed by any of the given characters, eg @=@ but not @==>@.
operatorNotFollowedBy :: Text -> [Char] -> Parser ()
operatorNotFollowedBy spelling forbidden =
  void $ spanned $ try (string spelling <* notFollowedBy (oneOf forbidden))

isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

keywordRaw :: Text -> Parser ()
keywordRaw kw = try (void (string kw) <* notFollowedBy (satisfy isIdentChar))

keyword :: Text -> Parser ()
keyword kw = label (show (T.unpack kw)) $ void $ spanned $ keywordRaw kw

identifier :: Parser (Var, Span)
identifier = label "variable" $ do
  notFollowedBy (choice (map keywordRaw reservedWords))
  (name, sp) <- spanned $ T.cons <$> satisfy isIdentStart <*> takeWhileP Nothing isIdentChar
  pure (T.unpack name, sp)

-- | A non-negative number, read exactly: @12@, @0.25@, @1e-9@ or @2.5E3@.
numberRaw :: Parser Rational
numberRaw = label "number" $ do
  intDigits <- takeWhile1P (Just "digit") isDigit
  fracDigits <- option "" (try (char '.' *> takeWhile1P (Just "digit") isDigit))
  exponentStart <- getOffset
  ex <- option 0 (try (char' 'e' *> signed))
  when (abs ex > maxExponent) $
    parseError (FancyError exponentStart (Set.singleton (ErrorFail "the exponent is too large")))
  let mantissa = digitsValue (intDigits <> fracDigits)
      scale = toInteger (T.length fracDigits)
  pure $ (mantissa % (10 ^ scale)) * (10 ^^ ex)
  where
    signed = do
      sign <- option 1 ((1 <$ char '+') <|> ((-1) <$ char '-'))
      (sign *) <$> L.decimal
    digitsValue = T.foldl' (\acc d -> 10 * acc + toInteger (fromEnum d - fromEnum '0')) 0
    maxExponent = 1000 :: Integer

-- | A minus sign, also the Unicode one, which error messages do not list separately.
minusSign :: Parser ()
minusSign = label "'-'" $ operator ["-", "−"]

------------------------------------------------
-- Expressions
------------------------------------------------

-- | An expression together with its span and the variables in it, with their spans.
data PExpr = PExpr
  { expr :: Expr,
    exprSpan :: Span,
    exprVars :: [(Var, Span)]
  }

-- | The value of an expression that is a single literal.
literalValue :: Expr -> Maybe Rational
literalValue e = case Map.lookup e.root e.nodes of
  Just (ExprLit q) -> Just q
  _ -> Nothing

-- | additive level: @a + b@, @a - b@, left-associative
exprP :: Parser PExpr
exprP = negTermP >>= additiveRest
  where
    additiveRest acc =
      ( do
          op <- (OpPlus <$ operator ["+"]) <|> (OpMinus <$ minusSign)
          t <- negTermP
          binaryP op acc t >>= additiveRest
      )
        <|> pure acc

-- | @-a@, which binds more loosely than @*@ and @/@, so that @-x*y@ is @-(x*y)@
negTermP :: Parser PExpr
negTermP =
  ( do
      start <- getOffset
      minusSign
      t <- negTermP
      let e = case literalValue t.expr of
            Just q -> exprLit (negate q)
            Nothing -> expr1 OpNeg t.expr
      pure t {expr = e, exprSpan = (start, snd t.exprSpan)}
  )
    <|> termP

-- | multiplicative level: @a * b@, @a / b@, left-associative
termP :: Parser PExpr
termP = factorP >>= multiplicativeRest
  where
    multiplicativeRest acc =
      ( do
          op <- (OpTimes <$ operator ["*", "⋅", "·"]) <|> (OpDivide <$ operator ["/"])
          f <- factorP
          binaryP op acc f >>= multiplicativeRest
      )
        <|> pure acc

binaryP :: BinaryOp -> PExpr -> PExpr -> Parser PExpr
binaryP op a b = do
  e <- case (op, literalValue a.expr, literalValue b.expr) of
    (OpDivide, _, Just 0) ->
      parseError (FancyError (fst b.exprSpan) (Set.singleton (ErrorFail "division by zero")))
    (OpDivide, Just p, Just q) -> pure $ exprLit (p / q)
    _ -> pure $ expr2 op a.expr b.expr
  pure
    PExpr
      { expr = e,
        exprSpan = (fst a.exprSpan, snd b.exprSpan),
        exprVars = a.exprVars ++ b.exprVars
      }

factorP :: Parser PExpr
factorP = numberP <|> functionP <|> variableP <|> parenthesisedExprP
  where
    numberP = do
      (q, sp) <- spanned numberRaw
      pure PExpr {expr = exprLit q, exprSpan = sp, exprVars = []}
    functionP = do
      start <- getOffset
      op <- choice [OpSqrt <$ keyword "sqrt", OpSin <$ keyword "sin", OpCos <$ keyword "cos"]
      arg <- parenthesisedExprP
      pure arg {expr = expr1 op arg.expr, exprSpan = (start, snd arg.exprSpan)}
    variableP = do
      (v, sp) <- identifier
      pure PExpr {expr = exprVar v, exprSpan = sp, exprVars = [(v, sp)]}

parenthesisedExprP :: Parser PExpr
parenthesisedExprP = do
  start <- getOffset
  operator ["("]
  e <- exprP
  (_, (_, end)) <- spanned (char ')')
  pure e {exprSpan = (start, end)}

------------------------------------------------
-- Formulas
------------------------------------------------

-- | A formula together with the variables in it, with their spans.
data PForm = PForm
  { form :: Form,
    formVars :: [(Var, Span)]
  }

-- | The loosest level: @if F then F else F@, whose else branch extends as far as possible.
formulaP :: Parser PForm
formulaP = ifThenElseP <|> implicationP
  where
    ifThenElseP = do
      keyword "if"
      c <- formulaP
      keyword "then"
      t <- formulaP
      keyword "else"
      e <- formulaP
      pure
        PForm
          { form = formIfThenElse c.form t.form e.form,
            formVars = c.formVars ++ t.formVars ++ e.formVars
          }

-- | Combine two formulas with a binary connective.
connect :: BinaryConn -> PForm -> PForm -> PForm
connect conn a b = PForm {form = form2 conn a.form b.form, formVars = a.formVars ++ b.formVars}

-- | @A ==> B@, right-associative
implicationP :: Parser PForm
implicationP = do
  a <- disjunctionP
  (connect ConnImpl a <$> (implicationOperator *> implicationP)) <|> pure a
  where
    implicationOperator = label "==>" $ operator ["==>", "=>", "⇒"]

-- | @A or B@, right-associative
disjunctionP :: Parser PForm
disjunctionP = do
  a <- conjunctionP
  (connect ConnOr a <$> (orOperator *> disjunctionP)) <|> pure a
  where
    orOperator = keyword "or" <|> label "or" (operator ["||", "∨"])

-- | @A and B@, right-associative
conjunctionP :: Parser PForm
conjunctionP = do
  a <- negationP
  (connect ConnAnd a <$> (andOperator *> conjunctionP)) <|> pure a
  where
    andOperator = keyword "and" <|> label "and" (operator ["&&", "∧"])

-- | @not A@, which flips a comparison, as the DSL's @not@ does
negationP :: Parser PForm
negationP =
  ( do
      notOperator
      a <- negationP
      pure a {form = M.not a.form}
  )
    <|> atomP
  where
    notOperator = keyword "not" <|> label "not" (operator ["¬"])

atomP :: Parser PForm
atomP =
  (constant formTrue <$ keyword "true")
    <|> (constant formFalse <$ keyword "false")
    <|> try comparisonP
    <|> parenthesisedFormP
  where
    constant f = PForm {form = f, formVars = []}
    parenthesisedFormP = operator ["("] *> formulaP <* operator [")"]

-- | A comparison of two expressions. Comparisons cannot be chained.
comparisonP :: Parser PForm
comparisonP = do
  a <- exprP
  makeComparison <- comparisonOperator
  b <- exprP
  pure PForm {form = makeComparison a.expr b.expr, formVars = a.exprVars ++ b.exprVars}
  where
    comparisonOperator =
      label "comparison operator" $
        choice
          [ formComp CompLeq <$ operator ["<=", "≤"],
            formComp CompLe <$ operator ["<"],
            flip (formComp CompLeq) <$ operator [">=", "≥"],
            flip (formComp CompLe) <$ operator [">"],
            formComp CompEq <$ operatorNotFollowedBy "==" ">",
            formComp CompEq <$ operatorNotFollowedBy "=" "=>",
            formComp CompNeq <$ operator ["!=", "≠"]
          ]

------------------------------------------------
-- Boxes
------------------------------------------------

-- | A number in a declaration, with its span.
data Bound = Bound {value :: Rational, boundSpan :: Span}

data Declaration = Declaration
  { name :: Var,
    nameSpan :: Span,
    lower :: Bound,
    upper :: Bound,
    intervalSpan :: Span,
    -- | the default value, for a parameter
    paramDefault :: Maybe Bound
  }

-- | A signed number or fraction, such as @-3/2@ or @1e-3@.
boundP :: Parser Bound
boundP = label "number" $ do
  start <- getOffset
  sign <- option 1 ((-1) <$ char '-')
  numerator <- numberRaw
  denominatorStart <- getOffset
  maybeDenominator <- optional (char '/' *> numberRaw)
  end <- getOffset
  spaceConsumer
  value <- case maybeDenominator of
    Nothing -> pure (sign * numerator)
    Just 0 -> parseError (FancyError (denominatorStart + 1) (Set.singleton (ErrorFail "division by zero")))
    Just d -> pure (sign * numerator / d)
  pure Bound {value, boundSpan = (start, end)}

declarationP :: Parser Declaration
declarationP = paramDeclarationP <|> variableDeclarationP
  where
    variableDeclarationP = do
      (name, nameSpan) <- identifier
      inOperator
      (lower, upper, intervalSpan) <- intervalP
      pure Declaration {name, nameSpan, lower, upper, intervalSpan, paramDefault = Nothing}
    paramDeclarationP = do
      keyword "param"
      (name, nameSpan) <- identifier
      operator ["="]
      d <- boundP
      inOperator
      (lower, upper, intervalSpan) <- intervalP
      pure Declaration {name, nameSpan, lower, upper, intervalSpan, paramDefault = Just d}
    inOperator = keyword "in" <|> label "in" (operator ["∈"])
    intervalP = do
      start <- getOffset
      operator ["["]
      l <- boundP
      operator [","]
      u <- boundP
      (_, (_, end)) <- spanned (char ']')
      pure (l, u, (start, end))

------------------------------------------------
-- Checks and the whole problem
------------------------------------------------

parseDeclarations :: Text -> Either Diagnostic [Declaration]
parseDeclarations text =
  either (Left . bundleDiagnostic text) Right $
    runParser (spaceConsumer *> many declarationP <* eof) "box" text

parsePForm :: Text -> Either Diagnostic PForm
parsePForm text =
  either (Left . bundleDiagnostic text) Right $
    runParser (spaceConsumer *> formulaP <* eof) "formula" text

-- | Errors and warnings about the declarations themselves.
checkDeclarations :: Text -> [Declaration] -> [Diagnostic]
checkDeclarations text declarations =
  duplicates ++ concatMap checkDeclaration declarations ++ noVariables
  where
    duplicates =
      [ diagnostic text SeverityError d.nameSpan (d.name ++ " is declared more than once")
        | (i, d) <- zip [0 :: Int ..] declarations,
          any (\e -> e.name == d.name) (take i declarations)
      ]
    checkDeclaration d =
      case d.paramDefault of
        Nothing ->
          [ diagnostic text SeverityError d.intervalSpan ("the lower bound of " ++ d.name ++ " is greater than its upper bound")
            | d.lower.value > d.upper.value
          ]
            ++ [ diagnostic text SeverityWarning d.intervalSpan ("the interval of " ++ d.name ++ " has width zero")
                 | d.lower.value == d.upper.value
               ]
        Just defaultBound ->
          [ diagnostic text SeverityError d.intervalSpan ("the minimum of " ++ d.name ++ " is greater than its maximum")
            | d.lower.value > d.upper.value
          ]
            ++ [ diagnostic text SeverityError defaultBound.boundSpan ("the default value of " ++ d.name ++ " is outside its range")
                 | d.lower.value <= d.upper.value,
                   defaultBound.value < d.lower.value || defaultBound.value > d.upper.value
               ]
    noVariables =
      [ diagnostic text SeverityError (0, min 1 (T.length text)) "declare at least one variable to split, such as: x in [0, 1]"
        | all (\d -> isJust d.paramDefault) declarations
      ]

-- | The box of the variables to split, in the order they are declared.
-- Parameters are not part of the box; their values are added for each run.
declarationsBox :: [Declaration] -> Box
declarationsBox declarations =
  mkBox [(d.name, (d.lower.value, d.upper.value)) | d <- declarations, isNothing d.paramDefault]

declarationsParamSpecs :: [Declaration] -> [ParamSpec]
declarationsParamSpecs declarations =
  [ ParamSpec {paramName = d.name, defaultValue = defaultBound.value, minValue = d.lower.value, maxValue = d.upper.value}
    | d <- declarations,
      Just defaultBound <- [d.paramDefault]
  ]

-- | Read a box text on its own, giving the box and the parameter specifications.
parseBoxText :: Text -> Either [Diagnostic] (Box, [ParamSpec])
parseBoxText text =
  case parseDeclarations text of
    Left d -> Left [d]
    Right declarations
      | any isError diagnostics -> Left diagnostics
      | otherwise -> Right (declarationsBox declarations, declarationsParamSpecs declarations)
      where
        diagnostics = checkDeclarations text declarations

-- | Read a formula text on its own, without checking its variables.
parseFormText :: Text -> Either Diagnostic Form
parseFormText text = (.form) <$> parsePForm text

-- | Read a problem from its box text and formula text, checking that they fit together:
-- every variable of the formula must be declared, and every declared variable should occur in the formula.
parseProblemText :: Text -> Text -> ProblemTextResult
parseProblemText boxText formText =
  ProblemTextResult {boxDiagnostics, formulaDiagnostics, problem}
  where
    parsedDeclarations = parseDeclarations boxText
    parsedForm = parsePForm formText

    boxDiagnostics = case parsedDeclarations of
      Left d -> [d]
      Right declarations -> checkDeclarations boxText declarations ++ unusedWarnings declarations
    unusedWarnings declarations = case parsedForm of
      Left _ -> []
      Right pf ->
        [ diagnostic boxText SeverityWarning d.nameSpan (d.name ++ " does not occur in the formula")
          | d <- declarations,
            d.name `notElem` map fst pf.formVars
        ]

    formulaDiagnostics = case parsedForm of
      Left d -> [d]
      Right pf -> case parsedDeclarations of
        Left _ -> []
        Right declarations ->
          [ diagnostic formText SeverityError sp (v ++ " is not declared in the box")
            | (v, sp) <- pf.formVars,
              v `notElem` map (.name) declarations
          ]

    problem = case (parsedDeclarations, parsedForm) of
      (Right declarations, Right pf)
        | not (any isError (boxDiagnostics ++ formulaDiagnostics)) ->
            Just
              LPPProblemWithParamSpec
                { problem = Problem {scope = declarationsBox declarations, constraint = pf.form},
                  paramSpecs = declarationsParamSpecs declarations
                }
      _ -> Nothing
