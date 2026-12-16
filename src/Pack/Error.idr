module Pack.Error

import Data.FilePath
import Data.FilePath.File
import Data.List
import System.File

%default total

--------------------------------------------------------------------------------
--          Errors
--------------------------------------------------------------------------------

||| Error during marshalling from TOML to an Idris type.
public export
data TOMLErr : Type where
  ||| A mandatory key/value pair in a toml file is
  ||| missing
  MissingKey : (path : List String) -> TOMLErr

  ||| A value in a toml file has the wrong type
  WrongType : (path  : List String) -> (type  : String) -> TOMLErr

tomlPath : List String -> String
tomlPath = concat . intersperse "."

printTOMLErr : TOMLErr -> String
printTOMLErr (MissingKey path) = "Missing toml key: \{tomlPath path}."
printTOMLErr (WrongType path type) =
  "Wrong type at \{tomlPath path}. Expect \{type}."

||| Prefix the given TOML key to an error message. This allows us to
||| specify exactly where in a TOML structure things went wrong.
export
prefixKey : (key : String) -> Either TOMLErr a -> Either TOMLErr a
prefixKey k = mapFst $ \case
  MissingKey p => MissingKey (k :: p)
  WrongType p t => WrongType (k :: p) t

||| Errors that can occur when running pack programs.
public export
data PackErr : Type where
  ||| Failed to get the path of the current directory.
  NoCurDir   : PackErr

  ||| Failed to get package directory path
  NoPackDir  : PackErr

  ||| Failed to create temporary directory
  NoTmpDir  : PackErr

  ||| Failed to create the given directory
  MkDir      : (path : Path Abs) -> (err : FileError) -> PackErr

  ||| Failed to read the given file
  ReadFile   : (path : File Abs) -> (err : FileError) -> PackErr

  ||| Failed to write to the given file
  WriteFile  : (path : File Abs) -> (err : FileError) -> PackErr

  ||| Failed to read the content of a directory
  DirEntries : (path : Path Abs) -> (err : FileError) -> PackErr

  ||| Error when running the given system command
  Sys        : (cmd : CmdArgList) -> (err : Int) -> PackErr

  ||| Error when changing into the given directory
  ChangeDir  : (path : Path Abs) -> PackErr

  ||| The given package is not in the package data base
  UnknownPkg : (name : PkgName) -> PackErr

  ||| Not enough data has been given for this package
  IncompletePkg : (name : PkgName) -> PackErr

  ||| The given package is not a local package
  NotLocalPkg : (name : PkgName) -> PackErr

  ||| The given package is trying to be installed on
  ||| an incompatible machine type.
  InstallOnIncompatibleMachinePkg : (mt : MachineType) -> (name : PkgName) -> PackErr

  ||| The given package is not an applicatio
  ||| (No executable name set in the `.ipkg` file)
  NoApp      : (rep : PkgName) -> PackErr

  ||| The given package is not an application
  ||| (No executable name set in the `.ipkg` file)
  NoAppIpkg  : (path : File Abs) -> PackErr

  ||| An erroneous package description in a package DB file
  InvalidPackageDesc : (s : String) -> PackErr

  ||| The package database is empty (no header)
  EmptyPkgDB : PackErr

  ||| Invalid package database header
  InvalidDBHeader : (s : String) -> PackErr

  ||| Invalid package database header
  InvalidDBName : (s : String) -> PackErr

  ||| Invalid package type
  InvalidPkgType : (s : String) -> PackErr

  ||| Invalid package version
  InvalidPkgVersion : (s : String) -> PackErr

  ||| Invalid log level
  InvalidLogLevel : (s : String) -> PackErr

  ||| Failed to parse an .ipkg file
  InvalidIpkgFile  : (path : File Abs) -> PackErr

  ||| Invalid file path body
  InvalidBody  : (s : String) -> PackErr

  ||| Failed to parse a file path
  NoFilePath : (str : String) -> PackErr

  ||| The given core package (base, contrib, etc.)
  ||| is missing from the Idris installation.
  MissingCorePackage :
       (name    : PkgName)
    -> (version : PkgVersion)
    -> (commit  : Commit)
    -> PackErr

  ||| Unknown command line argument
  UnknownArg : (arg : String) -> PackErr

  ||| Invalid command line arguments (in micropack)
  InvalidArgs : (args : List String) -> PackErr

  ||| Erroneous command line argument
  ErroneousArg : (err : String) -> PackErr

  ||| Trying to run zero or more than one local package
  ||| (or something that isn't a local package).
  BuildMany : List Body -> PackErr

  ||| Unknown pack command
  UnknownCommand : String -> (usage : String) -> PackErr

  ||| Unknown pack command
  InvalidCmdArgs :
       (cmd   : String)
    -> (args  : List String)
    -> (usage : String)
    -> PackErr

  ||| Trying to clone a repository into an existing
  ||| directory.
  DirExists : Path Abs -> PackErr

  ||| Error in a toml file.
  TOMLFile :  (file : File Abs) -> (err : TOMLErr) -> PackErr

  ||| Error in a toml file.
  TOMLParse : (err : String) -> PackErr

  ||| Number of failures when building packages.
  BuildFailures : Nat -> PackErr

  ||| User tried to manually install the pack application
  ManualInstallPackApp : PackErr

  ||| User aborted installation of a lib/app with custom build hooks.
  SafetyAbort : PackErr

  CyclicDeps : List PkgName -> PackErr

||| Prints an error that occured during program execution.
export
printErr : PackErr -> String
printErr NoCurDir = "Failed to get current directory."

printErr NoPackDir = """
  Failed to figure out package directory.
  This means, that neither environment variable \"PACK_DIR\"
  nor environment varaible \"HOME\" was set.
  """

printErr NoTmpDir = """
  Failed to create temporary directory.
  Please check directory `PACK_DIR` and make sure to remove
  all `.tmpXY` directories you no longer need.
  """

printErr (MkDir path err) =
  "Error when creating directory \{quote path}: \{err}."

printErr (ReadFile path err) =
  "Error when reading file \{quote path}: \{err}."

printErr (WriteFile path err) =
  "Error when writing to file \{quote path}: \{err}."

printErr (DirEntries path err) =
  "Error when reading directory \{quote path}: \{err}."

printErr (Sys cmd err) = """
  Error when executing system command.
  Command: \{escapeCmd cmd}
  Error code: \{show err}
  """

printErr (ChangeDir path) =
  "Failed to change to directory \{quote path}."

printErr (InvalidPackageDesc s) = """
  Invalid package description: \{quote s}.
  This should be of the format \"name,url,commit hash,ipkg file\".
  """

printErr (InvalidDBHeader s) = """
  Invalid data base header: \{quote s}.
  This should be of the format \"idris2 commit hash,idris2 version\".
  """

printErr (InvalidDBName s) = """
  Invalid data collection name: \{quote s}.
  This should be a non-empty string without path separators.
  """

printErr (InvalidBody s) = "Invalid file path body: \{quote s}."

printErr (InvalidPkgType s) = """
  Invalid package type: \{quote s}.
  Valid types are `lib` and `bin`.
  """

printErr (InvalidPkgVersion s) = "Invalid package version: \{quote s}."

printErr (InvalidLogLevel s) = """
  Invalid log level: \{quote s}. Valid values are
  \{joinBy "\n" $ ("- " ++) . fst <$> logLevels}
  """

printErr (UnknownPkg name) = "Unknown package: \{name}"

printErr (IncompletePkg name) = "Incomplete data for custom package: \{name}"

printErr (NotLocalPkg name) = "Not a local package: \{name}"

printErr (InstallOnIncompatibleMachinePkg mt name) = """
  Trying to install the following package on
  an incompatible machine type (\{mt}): \{name}
  """

printErr (NoApp rep) = "Package \{rep} is not an application"

printErr (NoAppIpkg p) = "Package \{p} is not an application"

printErr EmptyPkgDB = "Empty package data base"

printErr (InvalidIpkgFile path) =
  "Failed to parse .ipkg file: \{path}"

printErr (MissingCorePackage nm v c) =
  "Core package \{quote nm} missing for Idris2 version \{v} (commit: \{c})"

printErr (UnknownArg arg) = "Unknown command line arg: \{arg}"

printErr (InvalidArgs args) = "Invalid command line args: \{unwords args}"

printErr (ErroneousArg err) = err

printErr (UnknownCommand cmd usage) =
  """
  Unknown command: "\{cmd}"

  \{usage}
  """

printErr (InvalidCmdArgs cmd args usage) =
  """
  Invalid argument(s) for command `\{cmd}`.

  \{usage}
  """

printErr (BuildMany []) = "No local `.ipkg` files found."
printErr (BuildMany fs@(_::_)) = """
  Ambiguous `.ipkg` files:
  \{joinBy "\n" $ ("- " ++) . interpolate <$> fs}
  Please choose only one.
  """

printErr (NoFilePath s) = "Not a file path : \{s}"

printErr (DirExists path) = """
  Failed to clone Git repository into \{path}.
  Directory already exists.
  """

printErr (TOMLFile file err) =
  "Error in file \{file}: \{printTOMLErr err}."

printErr (TOMLParse err) = err

printErr (BuildFailures 1) = "1 package failed to build."

printErr (BuildFailures n) = "\{show n} packages failed to build."

printErr ManualInstallPackApp = """
  You are not supposed to manually install or remove the pack
  application. In order to update pack to the latest version on
  GitHub, run `pack update`.

  Note: If you didn't run `pack install-app pack` or a similar
  operation, "pack" might be listed as an auto-install application
  in one of your pack.toml files. Please remove it from there.
  """

printErr (CyclicDeps ps) =
 let cycle = fastConcat $ intersperse " -> " (map value ps)
  in """
     Dependency cylce detected:
     \{cycle}
     """

printErr SafetyAbort = "Aborted."

||| Tries to convert a string to a `DBName` by first converting
||| it to a valid file path body.
export
readDBName : String -> Either PackErr DBName
readDBName s = case Body.parse s of
  Just b  => Right $ MkDBName b
  Nothing => Left (InvalidDBName s)

||| Tries to convert a string to a file path body.
export
readBody : String -> Either PackErr Body
readBody s = case Body.parse s of
  Just b  => Right b
  Nothing => Left (InvalidBody s)

||| Tries to convert a string to a package type.
export
readPkgType : String -> Either PackErr PkgType
readPkgType "lib" = Right PLib
readPkgType "bin" = Right PApp
readPkgType "app" = Right PApp
readPkgType s     = Left (InvalidPkgType s)

||| Tries to convert a string representing a relative or absolute
||| file path. This uses `toAbsPath` internally, so it is somewhat
||| tolerant w.r.t. to dubious file paths. It fails, however, if the
||| given path does not contain at least one file path body.
export
readAbsFile : (curdir : Path Abs) -> String -> Either PackErr (File Abs)
readAbsFile cd s = case split $ toAbsPath cd (fromString s) of
  Just (p,b) => Right $ MkF p b
  Nothing    => Left (NoFilePath s)

export
readLogLevel : String -> Either PackErr LogLevel
readLogLevel str = maybeToEither (InvalidLogLevel str) $ lookup str logLevels
