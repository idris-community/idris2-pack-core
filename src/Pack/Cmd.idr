module Pack.Cmd

import Data.String
import System
import System.File
import System.Escape
import public Pack.Cmd.Environment
import public Pack.Logging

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

cmdWithEnv : CmdArgList -> List EnvVar -> CmdArgList
cmdWithEnv cmd []  = cmd
cmdWithEnv cmd env = NoEscape (dispEnv env) :: cmd

-- lineBufferedCmd : Env => CmdArgList -> CmdArgList
-- lineBufferedCmd args = lineBufferingCmd %search ++ args

public export
record SysErr where
  constructor SE
  cmd  : CmdArgList
  code : Nat

public export
interface Prompt m => Run m where
  ||| Tries to run a system command while logging its output.
  covering
  sysAndLog : Has SysErr es => LogRef => LogLevel -> CmdArgList -> m es ()

  ||| Tries to run a system command returning its output
  covering
  sysRun : Has SysErr es => CmdArgList -> m es String

  ||| True if the given path exists in the file system
  rawExists : String -> m es Bool

logCmdOutput :
     {auto ref : LogRef}
  -> (lvl : LogLevel)
  -> (msg : String)
  -> IO ()
logCmdOutput lvl msg =
  when (msg /= "" && lvl >= ref.level) $ putStr (logMessage lvl msg [])

export
Run (Elin World) where
  -- TODO: line buffering
  sysAndLog lvl cmd = do
    n <- liftIO $ runProcessingOutput (logCmdOutput lvl) (escapeCmd cmd)
    case n of
      0 => pure ()
      _ => throw (SE cmd $ cast n)

  sysRun cmd = do
    (s,0) <- liftIO $ run (escapeCmd cmd) | (_,n) => throw (SE cmd $ cast n)
    pure s

  rawExists = exists

parameters {auto irun : Run m}
           {auto herr : Has SysErr es}
           {auto ref  : LogRef}

  ||| Checks if a file at the given location exists.
  export %inline
  exists : (dir : Path Abs) -> m es Bool
  exists = rawExists . interpolate

  ||| Checks if a file at the given location exists.
  export %inline
  fileExists : (f : File Abs) -> m es Bool
  fileExists = rawExists . interpolate

  ||| Checks if a file at the given location is missing.
  export
  missing : (dir : Path Abs) -> m es Bool
  missing = map not . exists

  ||| Checks if a file at the given location is missing.
  export
  fileMissing : (f : File Abs) -> m es Bool
  fileMissing = map not . fileExists

  ||| Tries to run a system command.
  covering export %inline
  sys : (cmd : CmdArgList) -> m es ()
  sys = sysAndLog Silence

  ||| Tries to run a system command prefixed with the given
  ||| environment variables.
  ||| of the command listed in the error message. This is a
  ||| deliberate choice to declutter Idris output in case of a
  ||| failed build. If the environment should be included in the
  ||| error message, just prefix `cmd` accordingly and use `sys`.
  covering export %inline
  sysWithEnv : CmdArgList -> List EnvVar -> m es ()
  sysWithEnv cmd env = sys (cmdWithEnv cmd env)

  export covering %inline
  sysWithEnvAndLog : LogLevel -> CmdArgList -> List EnvVar -> m es ()
  sysWithEnvAndLog lvl cmd env = sysAndLog lvl (cmdWithEnv cmd env)

  ||| Tries to run a system command prefixed with the given
  ||| environment variables returning its output.
  |||
  ||| Note: In case of an error, the environment will not be part
  ||| of the command listed in the error message. This is a
  ||| deliberate choice to declutter Idris output in case of a
  ||| failed build. If the environment should be included in the
  ||| error message, just prefix `cmd` accordingly and use `sys`.
  export covering
  sysRunWithEnv : CmdArgList -> List EnvVar -> m es String
  sysRunWithEnv cmd env =
    handleError SysErr (throw . SE cmd . code) $ sysRun (cmdWithEnv cmd env)

  ||| Tries to create a director (including parent directories)
  export
  mkDir : (dir : Path Abs) -> m es ()
  mkDir (PAbs _ [<]) = pure ()
  mkDir d            = sys ["mkdir", "-p", d]

  ||| Creates a parent directory of a (file) path
  export
  mkParentDir : (p : Path Abs) -> m es ()
  mkParentDir p = whenJust (parentDir p) mkDir

  ||| Forcefully deletes a directory with all its content
  export
  rmDir : (dir : Path Abs) -> m es ()
  rmDir dir = when !(exists dir) $ sys ["rm", "-rf", dir]

--------------------------------------------------------------------------------
--         Working with Directories
--------------------------------------------------------------------------------
--
-- ||| Returns the current directory's path.
-- export
-- curDir : HasIO io => EitherT PackErr io (Path Abs)
-- curDir = do
--   Just s <- currentDir | Nothing => throwE NoCurDir
--   case the FilePath (fromString s) of
--     FP (PAbs u sx) => pure (PAbs u sx)
--     FP (PRel _)    => throwE NoCurDir
--
-- ||| Changes the working directory
-- export
-- chgDir : HasIO io => (dir : Path Abs) -> EitherT PackErr io ()
-- chgDir dir = do
--   True <- changeDir "\{dir}" | False => throwE (ChangeDir dir)
--   pure ()
--
-- ||| Runs an action in the given directory, changing back
-- ||| to the current directory afterwards.
-- export
-- inDir :
--      {auto _ : HasIO io}
--   -> (dir : Path Abs)
--   -> (act : Path Abs -> EitherT PackErr io a)
--   -> EitherT PackErr io a
-- inDir dir act =
--   curDir >>= \cur => finally (chgDir cur) (chgDir dir >> act dir)
--
-- ||| Returns the names of entries in a directory
-- export
-- entries :
--      {auto _ : HasIO io}
--   -> (dir : Path Abs)
--   -> EitherT PackErr io (List Body)
-- entries dir = do
--   ss <- eitherIO (DirEntries dir) (listDir "\{dir}")
--   pure (mapMaybe parse ss)
--
-- ||| Returns the names of toml files in a directory
-- export
-- tomlFiles :  {auto _ : HasIO io}
--   -> (dir : Path Abs)
--   -> EitherT PackErr io (List Body)
-- tomlFiles dir = filter isTomlBody <$> entries dir
--
-- ||| Returns the names of toml files in a directory
-- export
-- htmlFiles :  {auto _ : HasIO io}
--   -> (dir : Path Abs)
--   -> EitherT PackErr io (List Body)
-- htmlFiles dir = filter isHtmlBody <$> entries dir
--
-- ||| Returns the names of entries in the current directory
-- export
-- currentEntries : HasIO io => EitherT PackErr io (List Body)
-- currentEntries = curDir >>= entries
--
-- ||| Copy a directory.
-- export
-- copyDir : HasIO io => (from,to : Path Abs) -> EitherT PackErr io ()
-- copyDir from to = do
--   mkParentDir to
--   sys ["cp", "-r", from, to]
--
-- ||| Copy a whole directory into the given parent directory.
-- export
-- copyDirInto : HasIO io => (from,parent : Path Abs) -> EitherT PackErr io ()
-- copyDirInto from parent = do
--   mkDir parent
--   sys ["cp", "-r", from, "\{parent}/"]
--
-- ||| Tries to find the first file, the body of which returns `True` for
-- ||| the given predicate.
-- export
-- findInParentDirs :  {auto _ : HasIO io}
--   -> (Body -> Bool)
--   -> Path Abs
--   -> EitherT PackErr io (Maybe (File Abs))
-- findInParentDirs p (PAbs d sb) = go sb
--   where go : SnocList Body -> EitherT PackErr io (Maybe (File Abs))
--         go [<]       = pure Nothing
--         go (sb :< b) =
--           let dir := PAbs d (sb :< b)
--            in do
--              (h :: _) <- filter p <$> entries dir | Nil => go sb
--              pure $ Just (MkF dir h)
--
-- ||| Tries to find the first file, the body of which return `True` for
-- ||| the given predicate, in each parent directory.
-- ||| Will stop the aggregation at the first encountered `PermissionDenied`.
-- export
-- findInAllParentDirs :  {auto _ : HasIO io}
--   -> (Body -> Bool)
--   -> Path Abs
--   -> EitherT PackErr io (List (File Abs))
-- findInAllParentDirs p = go []
--
--   where
--     go : List (File Abs) -> Path Abs -> EitherT PackErr io (List (File Abs))
--     go presentRes currD = do
--       Just af <-
--         catchE
--           (findInParentDirs p currD)
--           (handlePermissionDenied presentRes)
--         | Nothing => pure presentRes
--       let nextRes := af::presentRes
--       case parentDir $ parent af of
--         Just parentD => go nextRes $ assert_smaller currD parentD
--         Nothing      => pure nextRes
--
--       where
--         -- If we get a PermissionDenied FileError when some `pack.toml` where
--         -- already found, then we simply pretend that `findInParentDirs`
--         -- couldn't find anything above. Otherwise we forward the error.
--         -- (See github #386)
--         handlePermissionDenied :
--              (presentRes : List (File Abs))
--           -> PackErr
--           -> EitherT PackErr io (Maybe (File Abs))
--         handlePermissionDenied (_::_) (DirEntries path PermissionDenied) =
--           pure Nothing
--         handlePermissionDenied _ err = throwE err
--
-- mkTmpDir : HasIO io => (pd : PackDirs) => EitherT PackErr io TmpDir
-- mkTmpDir = go 100 0
--
--   where
--     go : Nat -> Nat -> EitherT PackErr io TmpDir
--     go 0     _ = throwE NoTmpDir
--     go (S k) n =
--       let Just body := Body.parse ".tmp\{show n}" | Nothing => go k (S n)
--           dir       := pd.cache /> body
--        in do
--          False <- exists dir | True => go k (S n)
--          when (n > 50) $
--            warn {ref = MkLogRef Info}
--              """
--              Too many temporary directories. Please remove all `.tmpXY`
--              directories in `\{pd.cache}` or run `pack gc` to let pack
--              clean them up.
--              """
--          mkDir dir
--          pure (TD dir)
--
-- export
-- withTmpDir :
--      {auto _ : HasIO io}
--   -> {auto _ : PackDirs}
--   -> (TmpDir => EitherT PackErr io a)
--   -> EitherT PackErr io a
-- withTmpDir f = do
--   td <- mkTmpDir
--   finally (rmDir tmpDir) f
--
--   --------------------------------------------------------------------------------
--   --         File Access
--   --------------------------------------------------------------------------------
--
-- ||| Delete a file.
-- export
-- rmFile : HasIO io => (f : File Abs) -> EitherT PackErr io ()
-- rmFile f = when !(fileExists f) $ sys ["rm", f]
--
-- ||| Tries to read the content of a file
-- export covering
-- read : HasIO io => File Abs -> EitherT PackErr io String
-- read fn = eitherIO (ReadFile fn) (readFile "\{fn}")
--
-- ||| Reads the content of a file if it exists, otherwise
-- ||| returns the given alternative string.
-- export covering
-- readIfExists :  {auto _ : HasIO io}
--   -> (file : File Abs)
--   -> (alt  : String)
--   -> EitherT PackErr io String
-- readIfExists file alt = do
--   True <- fileExists file | False => pure alt
--   read file
--
-- ||| Tries to write a string to a file.
-- ||| The file's parent directory is created if
-- ||| it does not yet exist.
-- export covering
-- write : HasIO io => File Abs -> String -> EitherT PackErr io ()
-- write file str = do
--   mkDir file.parent
--   eitherIO (WriteFile file) (writeFile "\{file}" str)
--
-- ||| Creates a symbolic link from one path to another,
-- ||| remove a link at path `to` if there already is one.
-- export
-- link : HasIO io => (from : Path Abs) -> (to : File Abs) -> EitherT PackErr io ()
-- link from to = do
--   rmFile to
--   mkDir to.parent
--   sys ["ln", "-s", from, to]
--
-- ||| Copy a file.
-- export
-- copyFile : HasIO io => (from,to : File Abs) -> EitherT PackErr io ()
-- copyFile from to = do
--   mkDir to.parent
--   sys ["cp", from, to]
--
-- ||| Patch a file
-- export
-- patch :  {auto _ : HasIO io}
--   -> (original : File Abs)
--   -> (patch    : File Abs)
--   -> EitherT PackErr io ()
-- patch o p = sys ["patch", o, p]
