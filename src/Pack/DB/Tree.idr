module Pack.DB.Tree

import Data.Linear.Ref1
import Data.Linear.Traverse1
import Data.List
import Data.Maybe
import Data.Nat
import Data.SortedMap
import Idris.Package.Types
import Pack.DB.Types
import Pack.Package
import Syntax.T1

%default covering

--------------------------------------------------------------------------------
--         Graphs
--------------------------------------------------------------------------------

||| A dependency graph
public export
0 Graph : Type -> Type
Graph a = SortedMap a (List a)

||| Returns the graph with all edges inverted
export
invertGraph : Ord a => Graph a -> Graph a
invertGraph = foldl add empty . SortedMap.toList

  where
    ins : a -> Graph a -> a -> Graph a
    ins v g k = case lookup k g of
      Nothing => insert k [v] g
      Just vs => insert k (v::vs) g

    add : Graph a -> (a,List a) -> Graph a
    add g (k,vs) = foldl (ins k) g vs

export
dependencyGraph : SortedMap PkgName (ResolvedLib t) -> Graph PkgName
dependencyGraph = map dependencies

--------------------------------------------------------------------------------
--         Trees
--------------------------------------------------------------------------------

public export
record Tree a where
  constructor T
  label : a
  deps  : List (Tree a)

export
Functor Tree where
  map f (T l ds) = T (f l) (map f <$> ds)

export
filter : (a -> Bool) -> Tree a -> Maybe (Tree a)
filter f (T l ds) =
   if f l then Just $ T l (mapMaybe (filter f) ds) else Nothing

public export
0 TreeMap : Type -> Type
TreeMap a = SortedMap a (Tree a)

tree : Ord a => Ref s (TreeMap a) -> Graph a -> a -> F1 s (Tree a)
tree ref g k t =
 let cur # t := read1 ref t
     Nothing := lookup k cur | Just tr => tr # t
     ts # t  := traverse1 (tree ref g) (maybe [] id $ lookup k g) t
     _ # t   := write1 ref (insert k (T k ts) cur) t
  in T k ts # t

export
treeMap : Ord a => Graph a -> TreeMap a
treeMap g =
  run1 $ T1.do
   ref <- ref1 {a = TreeMap a} empty
   traverse1_ (ignore1 . tree ref g) (keys g)
   read1 ref

export %inline
childMap : SortedMap PkgName (ResolvedLib t) -> TreeMap PkgName
childMap = treeMap . dependencyGraph

export %inline
parentMap : SortedMap PkgName (ResolvedLib t) -> TreeMap PkgName
parentMap = treeMap . invertGraph . dependencyGraph

export
treeLookup : Ord a => a -> TreeMap a -> Tree a
treeLookup v = fromMaybe (T v []) . lookup v

--------------------------------------------------------------------------------
--          Pretty-printing Tree
--------------------------------------------------------------------------------

parameters {0 a     : Type}
           {auto ip : Interpolation a}
           (rev     : Bool)

  lst : String
  lst = if rev then "┌─" else "└─"

  append : Ref s (SnocList String) -> String -> F1' s
  append ref s = mod1 ref (:< s)

  children : Ref s (SnocList String) -> String -> List (Tree a) -> F1' s
  children ref _   []       t = () # t
  children ref pre [T l cs] t =
   let _ # t := append ref (pre ++ lst ++ "\{l}") t
    in children ref (pre ++ "  ") cs t

  children ref pre (T l cs :: xs) t =
   let _ # t := append ref (pre ++ "├─\{l}") t
       _ # t := children ref (pre ++ "│ ") cs t
    in children ref pre xs t

  export %inline
  prettyTree : Tree a -> String
  prettyTree (T l cs) =
    run1 $ T1.do
      ref <- ref1 [<"\{l}"]
      children ref "" cs
      ss  <- (<>> []) <$> read1 ref
      pure $ if rev then unlines (reverse ss) else unlines ss
