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

  ||| Changes the current directory to the given path
  rawChgDir : Has SysErr es => String -> m es ()

  ||| Changes the current directory to the given path
  rawEntries : Has SysErr es => String -> m es (List String)

  ||| Changes the current directory to the given path
  covering
  rawReadFile : Has SysErr es => String -> m es String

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

  rawChgDir s =
    liftIO (changeDir s) >>= \case
      False => throw $ ChangeDir s
      True  => pure ()

  rawEntries s =
    liftIO (listDir s) >>= \case
      Left x   => throw (DirEntries s x)
      Right ss => pure ss

  rawReadFile s =
    liftIO (readFile s) >>= \case
      Left x  => throw (ReadFile s x)
      Right s => pure s
