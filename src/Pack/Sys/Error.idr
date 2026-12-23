module Pack.Sys.Error

import Derive.Prelude
import Pack.Logging
import System.File
import public Pack.Sys.Arg

%default total
%language ElabReflection

||| Errors that can occur when running pack programs.
public export
data SysErr : Type where
  ||| Failed to get the path of the current directory.
  NoCurDir   : SysErr

  ||| Failed to create temporary directory
  NoTmpDir  : SysErr

  ||| Failed to read the given file
  ReadFile   : (path : File Abs) -> (err : FileError) -> SysErr

  ||| Failed to write to the given file
  WriteFile  : (path : File Abs) -> (err : FileError) -> SysErr

  ||| Failed to read the content of a directory
  DirEntries : (path : Path Abs) -> (err : FileError) -> SysErr

  ||| Error when running the given system command
  Sys        : (cmd : CmdArgList) -> (err : Int) -> SysErr

  ||| Error when changing into the given directory
  ChangeDir  : (path : Path Abs) -> SysErr

%runElab derive "FileError" [Show,Eq]
%runElab derive "SysErr" [Show,Eq]

||| Convenience implementation for printing file errors in string
||| interpolation
export
Interpolation FileError where interpolate = show

||| Prints an error that occured during program execution.
export
Interpolation SysErr where
  interpolate NoCurDir = "Failed to get the current directory."

  interpolate NoTmpDir =
    """
    Failed to create temporary directory.
    Please check directory `PACK_DIR` and make sure to remove
    all `.tmpXY` directories you no longer need.
    """

  interpolate (ReadFile path err) =
    "Error when reading file \{quote path}: \{err}."


  interpolate (WriteFile path err) =
    "Error when writing to file \{quote path}: \{err}."

  interpolate (DirEntries path err) =
    "Error when reading directory \{quote path}: \{err}."

  interpolate (Sys cmd err) =
    """
    Error when executing system command.
    Command: \{escapeCmd cmd}
    Error code: \{show err}
    """

  interpolate (ChangeDir path) =
    "Failed to change to directory \{quote path}."
