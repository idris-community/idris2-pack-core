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

export
neighbours : Graph a -> a -> List a
neighbours g k = fromMaybe [] $ lookup k g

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

--------------------------------------------------------------------------------
-- Biconnected Components (Cycles)
--------------------------------------------------------------------------------

record Depth where
  constructor D
  round : Nat
  depth : Nat

Eq Depth where
  D r1 d1 == D r2 d2 = r1 == r2 && d1 == d2

Ord Depth where
  compare (D r1 d1) (D r2 d2) =
    case r1 == r2 of
      True => compare d1 d2
      _    => GT

inc : Depth -> Depth
inc (D r d) = D r $ S d

0 Stack : Type -> Type -> Type
Stack s a = Ref s (SnocList a)

0 Comps : Type -> Type -> Type
Comps s a = Ref s (List (List a))

0 Depths : Type -> Type -> Type
Depths s a = Ref s (SortedMap a Depth)

getDepth : Depths s a -> a -> F1 s (Maybe Depth)
getDepth r k t =
 let m # t := read1 r t
  in lookup k m # t

setDepth : Depths s a -> a -> Depth -> F1' s
setDepth r k v t = mod1 r (insert k v) t

pop : Stack s k -> F1' s
pop s = mod1 s $ \case (sx:<x) => sx; [<] => [<]

extractComp : Eq a => a -> Stack s a -> Comps s a -> F1' s
extractComp n sk cs t =
  let st # t    := read1 sk t
      (cmp,rem) := go [] st
      _ # t     := mod1 cs (cmp::) t
   in write1 sk rem t

  where
    go : List a -> SnocList a -> (List a, SnocList a)
    go ys (sx:<x) = if n == x then (x::ys, sx) else go (x::ys) sx
    go ys [<]     = (ys,[<]) -- this should not happen

parameters {0 s,a    : Type}
           {auto ord : Ord a}
           (g        : Graph a)
           (ds       : Depths s a)
           (sk       : Stack s a)
           (cs       : Comps s a)

    covering sc : a -> Depth -> F1 s Depth

    covering scs : List a -> Depth -> F1 s Depth
    scs []      dpt t = dpt # t
    scs (x::xs) dpt t =
      let r2 # t := sc x dpt t
          r3 # t := scs xs dpt t
       in min r2 r3 # t

    sc n dpt t =
      let Nothing # t := getDepth ds n t | Just res # t => res # t
          _       # t := setDepth ds n dpt t
          _       # t := mod1 sk (:<n) t
          dc      # t := scs (neighbours g n) (inc dpt) t
       in case compare dc dpt of
            LT => dc # t
            EQ => let _ # t := extractComp n sk cs t in dc # t
            GT => let _ # t := Tree.pop sk t in dpt # t

    go : List a -> Nat -> F1 s (List $ List a)
    go []      d t = read1 cs t
    go (n::ns) d t =
      let Nothing # t := getDepth ds n t | _ # t => go ns (S d) t
          _       # t := assert_total $ sc n (D d 0) t
       in go ns (S d) t

||| Extracts the biconnected components (cycles)
||| of a graph (Hopcroft/Tarjan algorithm).
export
biconnectedComponents : Ord a => Graph a -> List (List a)
biconnectedComponents g =
  run1 $ \t =>
   let cs # t := ref1 {a = List $ List a} [] t
       sk # t := ref1 {a = SnocList a} [<] t
       ds # t := ref1 {a = SortedMap a Depth} empty t
     in go g ds sk cs (keys g) 0 t
