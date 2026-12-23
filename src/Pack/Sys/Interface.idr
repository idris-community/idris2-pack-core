module Pack.Sys.Interface

import public Pack.Sys.Error
import public Pack.Logging
import System
import System.Directory
import System.File

%default total

--------------------------------------------------------------------------------
-- Line Buffering
--------------------------------------------------------------------------------

||| A wrapper for a command list of a shell command which allows to do
||| line buffering.
public export
record LineBufferingCmd where
  [noHints]
  constructor LB
  lineBufferingCmd : CmdArgList

Variants : List (String, CmdArgList)
Variants =
  [ ("stdbuf",  ["-oL"])
  , ("gstdbuf", ["-oL"])
  ]

silence : CmdArg
silence = NoEscape "> /dev/null 2> /dev/null"

||| Verifies if one of the commands listed in `variants`
||| is installed and working as expected.
|||
||| If this fails, no line buffering is used.
export
getLineBufferingCmd : HasIO io => io LineBufferingCmd
getLineBufferingCmd = findCmd Variants

  where
    findCmd : List (String, CmdArgList) -> io LineBufferingCmd
    findCmd [] = pure $ LB []
    findCmd ((c, as)::r) = do
      0 <- system $ escapeCmd ["type", c, silence]       | _ => findCmd r
      0 <- system $ escapeCmd [ c, "-oL", "ls", silence] | _ => findCmd r
      pure $ LB $ c::as

--------------------------------------------------------------------------------
-- Interface
--------------------------------------------------------------------------------

public export
interface Prompt m => Sys m where
  ||| Tries to run a system command while logging its output.
  covering
  sysAndLog :
       {auto hase : Has SysErr es}
    -> {auto ref  : LogRef}
    -> {auto lbuf : LineBufferingCmd}
    -> LogLevel
    -> CmdArgList
    -> m es ()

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
lineBufferedCmd : LineBufferingCmd => CmdArgList -> CmdArgList
lineBufferedCmd @{lb} args = lb.lineBufferingCmd ++ args

export
Sys (Elin World) where
  sysAndLog lvl cmd =
   let c := escapeCmd $ lineBufferedCmd cmd
    in liftIO (runProcessingOutput (logCmdOutput lvl) c) >>= \case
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
