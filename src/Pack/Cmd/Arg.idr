module Pack.Cmd.Arg

import public Pack.Cmd.Environment
import Data.String
import System.Escape

%default total

--------------------------------------------------------------------------------
--          CmdArg
--------------------------------------------------------------------------------

||| A command line argument of a call to the system shell.
public export
data CmdArg : Type where

  ||| Escapable alternative represents a string that should be understood as a
  ||| single argument disregarding its contents, i.e. the whole string should
  ||| be passed as an argument even if it contains spaces or characters that
  ||| are normally understood specially by shell.
  Escapable : String -> CmdArg

  ||| No escape alternative represents a raw string that is used "as is" at the
  ||| shell call, thus allowing to pass commands to the shell itself.
  ||| Be aware that spaces inside these strings would form several actual
  ||| arguments and quotation marks and backslash symbols may interfere with
  ||| escaping of other arguments.
  NoEscape : String -> CmdArg

||| Implementation that allows any type implementing `Interpolation` interface
||| to be used as an escapable command line argument.
export %inline
Interpolation a => Cast a CmdArg where
  cast = Escapable . interpolate

||| A list of command line arguments.
|||
||| This type is meant to look syntacitcally as a simple list, however
||| containing possibly values of different types which can form a command
||| line argument.
|||
||| For example, a call to some command with redirection may look like this:
||| `sys ["echo", "a", NoEscape ">", file]`,
||| when, say, `file` is a value of type `File Abs`.
public export
data CmdArgList : Type where
  Nil  : CmdArgList
  (::) : Cast a CmdArg => a -> CmdArgList -> CmdArgList

cmdArgList : CmdArgList -> List CmdArg
cmdArgList []      = []
cmdArgList (x::xs) = cast x :: cmdArgList xs

||| Converts a list of command line arguments to a single string
||| while putting spaces between arguments and escaping appropriate ones.
|||
||| For example, call `escapeCmd ["echo", "&&", NoEscape "&&", "echo", "yes"]`
||| would return a string equivalent to the literal
||| `#""echo" "&&" && "echo" "yes""#`.
export
escapeCmd : CmdArgList -> String
escapeCmd = unwords . map manageArg . cmdArgList
  where
    manageArg : CmdArg -> String
    manageArg $ Escapable s = escapeArg s
    manageArg $ NoEscape s  = s

export
Eq CmdArgList where (==) = (==) `on` escapeCmd

export
Show CmdArgList where
  showPrec p c = showParens (p >= App) (escapeCmd c)

namespace CmdArg

  ||| Concatenate two command line arguments into one.
  |||
  ||| This operation respects meaning of the contents of each argument,
  ||| whether they should be escaped or not.
  ||| This allows, say, to form an argument which partially contains something
  ||| escapable and partially contains a special shell argument, for example
  ||| `sys ["cp", "-r", Escapable "\{dirName}/" ++ NoEscape "*", dest]` would
  ||| list files with shell's `*` even if `dirName` contains spaces.
  export
  (++) : CmdArg -> CmdArg -> CmdArg
  Escapable x ++ Escapable y = Escapable $ x ++ y
  Escapable x ++ NoEscape y  = NoEscape $ escapeArg x ++ y
  NoEscape x  ++ Escapable y = NoEscape $ x ++ escapeArg y
  NoEscape x  ++ NoEscape y  = NoEscape $ x ++ y

namespace CmdArgList

  ||| Concatenation operation for command line argument lists.
  export
  (++) : CmdArgList -> CmdArgList -> CmdArgList
  []      ++ ys = ys
  (x::xs) ++ ys = x :: xs ++ ys

  export
  Semigroup CmdArgList where
    (<+>) = (++)

  export
  Monoid CmdArgList where
    neutral = []

  ||| Specialised version of `concatMap` from `Foldable` for `CmdArgList`,
  ||| since `CmdArgList` cannot implement `Foldable`.
  export
  concatMap : Monoid m => (CmdArg -> m) -> CmdArgList -> m
  concatMap f []      = neutral
  concatMap f (x::xs) = f (cast x) <+> concatMap f xs

  ||| Function that forms a command line arguments list from a raw list of
  ||| strings, treating each string as a single escapable argument.
  export
  fromStrList : List String -> CmdArgList
  fromStrList = foldr (\x, xs => x::xs) Nil

--------------------------------------------------------------------------------
--          System Commands
--------------------------------------------------------------------------------

||| Display a list of variable-value pairs in the format
||| `VAR1="val1" VAR2="val2"`.
export
dispEnv : List EnvVar -> String
dispEnv = unwords . map interpolate

||| Prefix a list of command-line arguments with some set environment
||| variables
export
cmdWithEnv : CmdArgList -> List EnvVar -> CmdArgList
cmdWithEnv cmd []  = cmd
cmdWithEnv cmd env = NoEscape (dispEnv env) :: cmd
