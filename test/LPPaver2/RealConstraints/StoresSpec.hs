{-# LANGUAGE NoRebindableSyntax #-}

module LPPaver2.RealConstraints.StoresSpec (spec) where

import Data.Either (isLeft)
import Data.Map qualified as Map
import LPPaver2.RealConstraints
import Test.Hspec
import Prelude

x, y, z :: Expr
x = exprVar "x"
y = exprVar "y"
z = exprVar "z"

-- | Two formulas that share the comparison x <= y.
shared, formA, formB :: Form
shared = formComp CompLeq x y
formA = form2 ConnAnd shared (formComp CompLe (expr2 OpPlus x (exprLit 1)) z)
formB = form2 ConnOr shared (form1 ConnNeg formTrue)

exprStore :: ExprStore
exprStore = Map.unions [formA.nodesE, formB.nodesE]

formStore :: FormStore
formStore = Map.unions [formA.nodesF, formB.nodesF]

spec :: Spec
spec = do
  describe "formFromStores" $ do
    it "copies out exactly the nodes reachable from the root" $ do
      case formFromStores exprStore formStore formB.root of
        Left missing -> expectationFailure missing
        Right f -> do
          f `shouldBe` formB
          Map.keys f.nodesF `shouldBe` Map.keys formB.nodesF
          Map.size f.nodesE `shouldBe` 2 -- x and y only
    it "fails if a formula node is missing" $
      formFromStores exprStore (Map.delete shared.root formStore) formA.root `shouldSatisfy` isLeft
    it "fails if an expression node is missing" $
      formFromStores (Map.delete z.root exprStore) formStore formA.root `shouldSatisfy` isLeft

  describe "unionStoresChecked" $ do
    let store = Map.fromList [(1 :: Int, "a"), (2, "b")]
    it "adds new nodes and accepts equal nodes under the same key" $
      either (const Nothing) Just (unionStoresChecked (==) store (Map.fromList [(2, "b"), (3, "c")]))
        `shouldBe` Just (Map.fromList [(1, "a"), (2, "b"), (3, "c")])
    it "reports a different node under the same key" $
      case unionStoresChecked (==) store (Map.fromList [(2, "different"), (3, "c")]) of
        Left (StoreCollision k) -> k `shouldBe` 2
        Right _ -> expectationFailure "expected a collision"
