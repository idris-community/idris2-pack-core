module Pack.Sys

import Data.String
import Pack.TOML
import System.Directory
import System.Escape
import Text.ILex
import Text.ParseError
import public Pack.Sys.Interface

%default total

setCmd : CmdArgList -> SysErr -> SysErr
setCmd args (Sys _ c) = Sys args c
setCmd _    x         = x

parameters {auto irun : Sys m}
           {auto herr : Has SysErr es}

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
  sys = sysAndLog {ref = MkLogRef Silence,lbuf = LB []} Info

  ||| Tries to run a system command prefixed with the given
  ||| environment variables.
  ||| of the command listed in the error message. This is a
  ||| deliberate choice to declutter Idris output in case of a
  ||| failed build. If the environment should be included in the
  ||| error message, just prefix `cmd` accordingly and use `sys`.
  covering export %inline
  sysWithEnv : CmdArgList -> List EnvVar -> m es ()
  sysWithEnv cmd env = sys (cmdWithEnv cmd env)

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

  ||| Runs an action in the given directory, changing back
  ||| to the current directory afterwards.
  export
  inDir : (dir : Path Abs) -> (act : Path Abs -> m es a) -> m es a
  inDir dir act = do
    cur <- curDir
    guarantee (chgDir dir >> act dir) (dropErrs $ chgDir {es = [SysErr]} cur)

  ||| Returns the names of entries in a directory
  export
  entries : (dir : Path Abs) -> m es (List Body)
  entries dir = mapMaybe parse <$> rawEntries dir

  ||| Returns the names of toml files in a directory
  export
  tomlFiles : (dir : Path Abs) -> m es (List Body)
  tomlFiles dir = filter isTomlBody <$> entries dir

  ||| Returns the names of toml files in a directory
  export
  htmlFiles : (dir : Path Abs) -> m es (List Body)
  htmlFiles dir = filter isHtmlBody <$> entries dir

  ||| Returns the names of entries in the current directory
  export
  currentEntries : m es (List Body)
  currentEntries = curDir >>= entries

  ||| Copy a directory.
  export covering
  copyDir : (from,to : Path Abs) -> m es ()
  copyDir from to = mkParentDir to >> sys ["cp", "-r", from, to]

  ||| Copy a whole directory into the given parent directory.
  export covering
  copyDirInto : (from,parent : Path Abs) -> m es ()
  copyDirInto from p = mkDir p >> sys ["cp", "-r", from, "\{p}/"]

  ||| Tries to find the first file, the body of which returns `True` for
  ||| the given predicate.
  export
  findInParentDirs : (Body -> Bool) -> Path Abs -> m es (Maybe $ File Abs)
  findInParentDirs p (PAbs d sb) = go sb
    where
      go : SnocList Body -> m es (Maybe $ File Abs)
      go [<]       = pure Nothing
      go (sb :< b) =
        let dir := PAbs d (sb :< b)
         in do
           Just h <- find p <$> entries dir | Nothing => go sb
           pure $ Just (MkF dir h)

  ||| Tries to find the first file, the body of which return `True` for
  ||| the given predicate, in each parent directory.
  ||| Will stop the aggregation at the first encountered `PermissionDenied`.
  export
  findAllInParentDirs : (Body -> Bool) -> Path Abs -> m es (List $ File Abs)
  findAllInParentDirs p = go []

    where
      ctch : List a -> SysErr -> m es (Maybe b)
      ctch (_::_) (DirEntries _ PermissionDenied) = pure Nothing
      ctch _      x                               = throw x

      go : List (File Abs) -> Path Abs -> m es (List $ File Abs)
      go r dir = do
        Just af <- handleError _ (ctch r) (findInParentDirs p dir) | _ => pure r
        case parentDir $ parent af of
          Just pdir => go (af::r) $ assert_smaller dir pdir
          Nothing   => pure (af::r)

  mkTmpDir : (pd : PackDirs) => m es TmpDir
  mkTmpDir = go 100 0

    where
      go : Nat -> Nat -> m es TmpDir
      go 0     _ = throw NoTmpDir
      go (S k) n =
        let Just body := Body.parse ".tmp\{show n}" | Nothing => go k (S n)
            dir       := pd.cache /> body
         in do
           False <- exists dir | True => go k (S n)
           when (n > 50) $
             warn {ref = MkLogRef Info}
               """
               Too many temporary directories. Please remove all `.tmpXY`
               directories in `\{pd.cache}` or run `pack gc` to let pack
               clean them up.
               """
           mkDir dir
           pure (TD dir)

  export
  withTmpDir : PackDirs => (TmpDir => m es a) -> m es a
  withTmpDir f = do
    td <- mkTmpDir
    guarantee f (dropErrs $ rmDir tmpDir)

--------------------------------------------------------------------------------
--         File Access
--------------------------------------------------------------------------------

  ||| Delete a file.
  export
  rmFile : (f : File Abs) -> m es ()
  rmFile f = when !(fileExists f) $ sys ["rm", f]

  ||| Reads the content of a file if it exists, otherwise
  ||| returns the given alternative string.
  export covering
  readIfExists : (file : File Abs) -> (alt : String) -> m es String
  readIfExists file alt = do
    True <- fileExists file | False => pure alt
    read file

  ||| Tries to write a string to a file.
  ||| The file's parent directory is created if
  ||| it does not yet exist.
  export covering
  write : File Abs -> String -> m es ()
  write file str = do
    mkDir file.parent
    rawWriteFile file str

  ||| Creates a symbolic link from one path to another,
  ||| remove a link at path `to` if there already is one.
  export
  link : (from : Path Abs) -> (to : File Abs) -> m es ()
  link from to = do
    rmFile to
    mkDir to.parent
    sys ["ln", "-s", from, to]

  ||| Copy a file.
  export
  copyFile : (from,to : File Abs) -> m es ()
  copyFile from to = do
    mkDir to.parent
    sys ["cp", from, to]

  ||| Patch a file
  export
  patch : (original, patch : File Abs) -> m es ()
  patch o p = sys ["patch", o, p]

--------------------------------------------------------------------------------
--          Reading a TOML File
--------------------------------------------------------------------------------

  ||| Reads a file and converts its content to a TOML value.
  export covering
  readTOML :  Has TOMLErr es => File Abs -> m es TomlValue
  readTOML file = do
    str <- read file
    case parseString toml (FileSrc "\{file}") str of
      Right v => pure (TTbl v)
      Left x  => throw $ TOMLParse "\{x}"

  ||| Reads a file, converts its content to a TOML value, and
  ||| extracts an Idris value from this.
  export covering
  readFromTOML : Has TOMLErr es => (0 a : Type) -> FromTOML a => File Abs
    -> m es a
  readFromTOML _ file = readTOML file >>= injectEither . fromTOML file

  ||| Reads a file, converts its content to a TOML value, and
  ||| extracts an Idris value from this.
  export covering
  readOptionalFromTOML :
       {auto h : Has TOMLErr es}
    -> (0 a : Type)
    -> {auto _ : FromTOML a}
    -> File Abs
    -> m es a
  readOptionalFromTOML a f =
    fileExists f >>= \case
      True  => readFromTOML a f
      False => injectEither $ fromTOML f (TTbl empty)

parameters {auto irun : Sys m}
           {auto herr : Has SysErr es}
           {auto ref  : LogRef}

  ||| Like `sysWithEnv` but logs the commands output to stdout
  ||| using the given log level.
  export covering %inline
  sysWithEnvAndLog :
       {auto lbuf : LineBufferingCmd}
    -> LogLevel
    -> CmdArgList
    -> List EnvVar
    -> m es ()
  sysWithEnvAndLog lvl cmd env = sysAndLog lvl (cmdWithEnv cmd env)
