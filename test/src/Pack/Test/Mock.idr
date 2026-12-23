module Pack.Test.Mock

import public Control.Monad.MCancel
import public Data.Linear.ELift1
import public Data.Linear.Ref1
import public Pack.Logging

%default total

public export
record MockST s where
  [noHints]
  constructor MS
  logs  : Ref s (SnocList String)
  stdin : Ref s String

public export
record Mock es a where
  constructor M
  run : {0 s : _} -> MockST s -> E1 s es a

bindImpl : Mock es a -> (a -> Mock es b) -> Mock es b
bindImpl (M g) f =
  M $ \m,t => case g m t of
    E x t => E x t
    R v t => run (f v) m t

export
MErr Mock where
  fail x          = M $ \_ => E x
  succeed v       = M $ \_ => R v
  bind            = bindImpl
  attempt x       = M $ \m,t => pattempt (run x m t)
  mapImpl f act   = M $ \m,t => mapERes f (act.run m t)
  appImpl ff fv   = bindImpl ff (`mapImpl` fv)

export
MCancel Mock where
  canceled          = pure ()
  uncancelable body = body id
  onCancel fa _     = fa

export
Logging Mock where
  putLogMsg s = M $ \m => f1ToE1 $ mod1 m.logs (:<s)

export
Prompt Mock where
  prompt = M $ \m => f1ToE1 $ read1 m.stdin

public export
record Res es a where
  constructor R
  logs : List String
  res  : Result es a

export
All Show es => Show a => Show (Res es a) where
  showPrec p (R ls r) = showCon p "R" (showArg ls ++ showArg r)

export
All Eq es => Eq a => Eq (Res es a) where
  R l1 r1 == R l2 r2 = l1 == l2 && r1 == r2

export
mock : Mock es a -> Res es a
mock act =
  run1 $ \t =>
   let lref # t := ref1 {a = SnocList String} [<] t
       iref # t := ref1 {a = String} "yes" t
       res  # t := toResult (Mock.run act (MS lref iref) t)
       ls   # t := read1 lref t
    in R (ls <>> []) res # t

export %inline
mock' : Mock [] a -> Res [] a
mock' = mock
