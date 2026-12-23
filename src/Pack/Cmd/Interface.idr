module Pack.Cmd.Interface

import public Pack.Cmd.Error
import public Pack.Logging
import System
import System.Directory
import System.File

%default total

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

  ||| Changes the working directory
  chgDir : Has SysErr es => Path Abs -> m es ()

  ||| Lists the entries in the given directory
  rawEntries : Has SysErr es => Path Abs -> m es (List String)

  ||| Returns the content found at the given file path
  covering
  read : Has SysErr es => File Abs -> m es String

  ||| Writes a string to the file at the given file path
  rawWriteFile : Has SysErr es => File Abs -> String -> m es ()

--------------------------------------------------------------------------------
-- Implementation
--------------------------------------------------------------------------------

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
  sysAndLog lvl cmd =
    liftIO (runProcessingOutput (logCmdOutput lvl) $ escapeCmd cmd) >>= \case
      0 => pure ()
      n => throw (Sys cmd $ cast n)

  sysRun cmd =
    liftIO (run $ escapeCmd cmd) >>= \case
      (s,0) => pure s
      (_,n) => throw (Sys cmd $ cast n)

  rawExists = exists

  rawCurDir = liftIO currentDir

  chgDir s =
    liftIO (changeDir $ interpolate s) >>= \case
      False => throw $ ChangeDir s
      True  => pure ()

  rawEntries s =
    liftIO (listDir $ interpolate s) >>= \case
      Left x   => throw (DirEntries s x)
      Right ss => pure ss

  read s =
    liftIO (readFile $ interpolate s) >>= \case
      Left x  => throw (ReadFile s x)
      Right s => pure s

  rawWriteFile s c =
    liftIO (writeFile "\{s}" c) >>= \case
      Left x   => throw (WriteFile s x)
      Right () => pure ()
