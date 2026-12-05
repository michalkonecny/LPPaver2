{-# LANGUAGE NoRebindableSyntax #-}

-- | Working with shared stores of expression, formula and box nodes, such as those the server keeps
-- for all the problems it has seen.
module LPPaver2.RealConstraints.Stores
  ( formFromStores,
    StoreCollision (..),
    unionStoresChecked,
  )
where

import Data.Map qualified as Map
import LPPaver2.RealConstraints.Expr
import LPPaver2.RealConstraints.Form
import Prelude

-- | The formula with the given root, with only the nodes reachable from the root copied out of the stores.
--
-- Solvers carry a formula's node maps with every step, so a formula must not carry whole shared stores.
-- Gives the first missing hash, as a string, if a node is not in the stores.
formFromStores :: ExprStore -> FormStore -> FormHash -> Either String Form
formFromStores exprStore formStore root = do
  (nodesF, exprRoots) <- collectForms Map.empty [] [root]
  nodesE <- collectExprs Map.empty exprRoots
  pure Form {nodesE, nodesF, root}
  where
    collectForms :: FormStore -> [ExprHash] -> [FormHash] -> Either String (FormStore, [ExprHash])
    collectForms found exprRoots [] = Right (found, exprRoots)
    collectForms found exprRoots (h : pending)
      | h `Map.member` found = collectForms found exprRoots pending
      | otherwise =
          case Map.lookup h formStore of
            Nothing -> Left ("formula node " ++ show h.unFormHash)
            Just node ->
              let found' = Map.insert h node found
               in case node of
                    FormComp {e1, e2} -> collectForms found' (e1 : e2 : exprRoots) pending
                    FormUnary {f1} -> collectForms found' exprRoots (f1 : pending)
                    FormBinary {f1, f2} -> collectForms found' exprRoots (f1 : f2 : pending)
                    FormIfThenElse {fc, ft, ff} -> collectForms found' exprRoots (fc : ft : ff : pending)
                    FormTrue -> collectForms found' exprRoots pending
                    FormFalse -> collectForms found' exprRoots pending

    collectExprs :: ExprStore -> [ExprHash] -> Either String ExprStore
    collectExprs found [] = Right found
    collectExprs found (h : pending)
      | h `Map.member` found = collectExprs found pending
      | otherwise =
          case Map.lookup h exprStore of
            Nothing -> Left ("expression node " ++ show h.unExprHash)
            Just node ->
              let found' = Map.insert h node found
               in case node of
                    ExprVar {} -> collectExprs found' pending
                    ExprLit {} -> collectExprs found' pending
                    ExprUnary {e1} -> collectExprs found' (e1 : pending)
                    ExprBinary {e1, e2} -> collectExprs found' (e1 : e2 : pending)

-- | Two different nodes under the same key, ie a hash collision.
newtype StoreCollision k = StoreCollision k

-- | The union of a store with new nodes, unless one of the new nodes differs from a stored node
-- with the same hash, according to the given comparison.
--
-- A plain 'Map.union' would keep the stored node, silently replacing the new one,
-- so that a problem identified by its hashes would no longer be the problem that was read.
-- This compares only the new nodes whose hashes are already stored, so it is cheap when the new nodes are few.
unionStoresChecked :: (Ord k) => (v -> v -> Bool) -> Map.Map k v -> Map.Map k v -> Either (StoreCollision k) (Map.Map k v)
unionStoresChecked same store newNodes =
  case [k | (k, (old, new)) <- Map.toList (Map.intersectionWith (,) store newNodes), not (same old new)] of
    (k : _) -> Left (StoreCollision k)
    [] -> Right (Map.union store newNodes)
