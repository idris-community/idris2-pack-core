module Graph

import Data.List.Quantifiers
import Data.SortedMap as SM
import Hedgehog
import Pack.DB.Tree

%default total

treeNs : Nat -> List Nat
treeNs Z     = []
treeNs (S k) = [0..k]

tree : Nat -> Graph Nat
tree n = SM.fromList $ map (\x => (x,treeNs x)) [0..n]

trees : Gen (Graph Nat)
trees = tree <$> nat (linear 0 10)

prop_tree : Property
prop_tree =
  property $ do
    g <- forAll trees
    biconnectedComponents g === []

prop_self : Property
prop_self =
  property $ do
    n <- forAll (nat $ linear 0 10)
    biconnectedComponents (SM.fromList [(n,[n])]) === [[n]]

prop_c2 : Property
prop_c2 =
  property $ do
    n <- forAll (nat $ linear 0 10)
    biconnectedComponents (SM.fromList [(n,[S n]),(S n, [n])]) === [[n,S n]]

c4 : Graph Nat
c4 = SM.fromList [(1,[2]),(2,[3]),(3,[4]),(4,[1,2])]

prop_c4 : Property
prop_c4 =
  property1 $
  biconnectedComponents c4 === [[1,2,3,4]]


export
props : Group
props =
  MkGroup "Pack.DB.Tree"
    [ ("prop_tree", prop_tree)
    , ("prop_self", prop_self)
    , ("prop_c2", prop_c2)
    , ("prop_c4", prop_c4)
    ]
