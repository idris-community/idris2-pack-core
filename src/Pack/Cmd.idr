module Pack.Cmd

import Data.String
import System
import System.Directory
import System.File
import System.Escape
import public Pack.Cmd.Arg
import public Pack.Logging

%default total

-- lineBufferedCmd : Env => CmdArgList -> CmdArgList
-- lineBufferedCmd args = lineBufferingCmd %search ++ args

public export
data SysErr : Type where
  CmdErr    : CmdArgList -> (code : Nat) -> SysErr
  NoCurDir  : SysErr
  ChangeDir : String -> SysErr

setCmd : CmdArgList -> SysErr -> SysErr
setCmd args (CmdErr _ c) = CmdErr args c
setCmd _    x            = x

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

  ||| Returns the path of the current directory (if any)
  rawCurDir : m es (Maybe String)

  ||| Changes the current directory to the given path
  rawChgDir : Has SysErr es => String -> m es ()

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
      _ => throw (CmdErr cmd $ cast n)

  sysRun cmd = do
    (s,0) <- liftIO $ run (escapeCmd cmd) | (_,n) => throw (CmdErr cmd $ cast n)
    pure s

  rawExists = exists

  rawCurDir = liftIO currentDir

  rawChgDir s =
    liftIO (changeDir s) >>= \b => when (not b) (throw $ ChangeDir s)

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
    handleError SysErr (throw . setCmd cmd) $ sysRun (cmdWithEnv cmd env)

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

  ||| Returns the current directory's path.
  export
  curDir : m es (Path Abs)
  curDir = do
    Just s <- rawCurDir | Nothing => throw NoCurDir
    case the FilePath (fromString s) of
      FP (PAbs u sx) => pure (PAbs u sx)
      FP (PRel _)    => throw NoCurDir

  ||| Changes the working directory
  export %inline
  chgDir : (dir : Path Abs) -> m es ()
  chgDir = rawChgDir . interpolate

  ||| Runs an action in the given directory, changing back
  ||| to the current directory afterwards.
  export
  inDir : (dir : Path Abs) -> (act : Path Abs -> m es a) -> m es a
  inDir dir act =
    curDir >>= \cur => guarantee (chgDir dir >> act dir) (dropErrs $ chgDir cur)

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
