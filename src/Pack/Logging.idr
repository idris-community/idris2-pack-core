module Pack.Logging

import public Control.Monad.Elin
import Data.String
import Derive.Prelude

%default total
%language ElabReflection

||| This puts a value in quotes during interpolation.
|||
||| Note: If the interpolated string contains additional quote
||| characters, these will *not* be escaped.
export
quote : Interpolation a => a -> String
quote v = "\"\{v}\""

||| Interface for writing a logging string
public export
interface MCancel m => Logging m where
  constructor MkLogging
  putLogMsg : String -> m es ()

||| Interface for getting an answer for a prompt
public export
interface Logging m => Prompt m where
  constructor MkPrompt
  prompt : m es String

export %inline
Logging (Elin World) where putLogMsg = putStr

export %inline
Prompt (Elin World) where prompt = map trim getLine

--------------------------------------------------------------------------------
--          Logging
--------------------------------------------------------------------------------

||| Level used during logging.
public export
data LogLevel : Type where
  [noHints]
  Debug   : LogLevel
  Build   : LogLevel
  Info    : LogLevel
  Cache   : LogLevel
  Warning : LogLevel
  Silence : LogLevel

%runElab derive "LogLevel" [Show,Eq,Ord]

export
Interpolation LogLevel where
  interpolate Debug   = "debug"
  interpolate Build   = "build"
  interpolate Info    = "info"
  interpolate Cache   = "cache"
  interpolate Warning = "warning"
  interpolate Silence = ""

export
logLevels : List (String, LogLevel)
logLevels =
  [ ("debug"  , Debug  )
  , ("build"  , Build  )
  , ("info"   , Info   )
  , ("cache"  , Cache  )
  , ("warning", Warning)
  , ("silence", Silence)
  ]

||| Reference `LogLevel` to be used as an auto implicit
public export
record LogRef where
  [noHints]
  constructor MkLogRef
  level : LogLevel

||| Assembles a (possibly multi-line) log message from a
||| log level and one or more log messages.
export
logMessage :
     {auto _ : Interpolation logLevel}
  -> (lvl : logLevel)
  -> (msg : String)
  -> (msgs : List String)
  -> String
logMessage lvl msg msgs =
  let prefx      := "[ \{lvl} ] "
      baseIndent := replicate (length prefx) ' '
      fst        := multiline prefx baseIndent msg
      rem        := msgs >>= multiline "\{baseIndent}- " "\{baseIndent}  "
   in unlines $ fst ++ rem

  where
    multiline : (fstPrefix, restPrefix, msg : String) -> List String
    multiline fstPrefix restPrefix msg =
      let s::ss := lines msg | [] => [fstPrefix]
       in "\{fstPrefix}\{s}" :: map (\s => "\{restPrefix}\{s}") ss

printLogMessage :
     {auto _ : Logging m}
  -> {auto _ : Interpolation logLevel}
  -> (lvl : logLevel)
  -> (msg : String)
  -> (msgs : List String)
  -> m es ()
printLogMessage lvl msg msgs = putLogMsg (logMessage lvl msg msgs)

parameters {auto lg  : Logging m}
           {auto ref : LogRef}

  ||| Logs a message to stdout if the log level is greater than or equal
  ||| than the reference level `ref`.
  ||| If the given string contains newlines, all lines are printed indented
  ||| to the beginning of the first one.
  export
  log : (lvl : LogLevel) -> (msg : Lazy String) -> m es ()
  log lvl msg = when (lvl >= ref.level) $ printLogMessage lvl msg []

  ||| Logs an idented list of values to stdout if the given log level
  ||| is greater than or equal than the (auto-implicit) reference level `ref`.
  ||| If messages list is empty, no log message is printed.
  |||
  ||| `inlineSingle` parameter being set to `True` makes a single element of
  ||| the given list to be printed at the same line as the main message.
  |||
  ||| Note: Most of the time `ref` is automatically being extracted from
  ||| a value of type `Pack.Config.Types.Config` in scope.
  export
  logMany :
       {default False inlineSingle : Bool}
    -> (lvl  : LogLevel)
    -> (msg  : Lazy String)
    -> (msgs : Lazy (List String))
    -> m es ()
  logMany lvl msg msgs =
    when (lvl >= ref.level && not (null msgs)) $
      case (inlineSingle, force msgs) of
        (True, [x] ) => printLogMessage lvl "\{msg} \{x}" []
        (_   , msgs) => printLogMessage lvl msg msgs

  ||| Alias for `log ref Debug`.
  |||
  ||| Note: Most of the time `ref` is automatically being extracted from
  ||| a value of type `Pack.Config.Types.Config` in scope.
  export %inline
  debug : (msg  : Lazy String) -> m es ()
  debug = log Debug

  ||| Alias for `log ref Info`.
  |||
  ||| Note: Most of the time `ref` is automatically being extracted from
  ||| a value of type `Pack.Config.Types.Config` in scope.
  export %inline
  info : (msg  : Lazy String) -> m es ()
  info = log Info

  ||| Alias for `log ref Cache`.
  |||
  ||| Note: Most of the time `ref` is automatically being extracted from
  ||| a value of type `Pack.Config.Types.Config` in scope.
  export %inline
  cache : (msg  : Lazy String) -> m es ()
  cache = log Cache

  ||| Alias for `log ref Warning`.
  |||
  ||| Note: Most of the time `ref` is automatically being extracted from
  ||| a value of type `Pack.Config.Types.Config` in scope.
  export %inline
  warn : (msg  : Lazy String) -> m es ()
  warn = log Warning

--------------------------------------------------------------------------------
-- Confirmation
--------------------------------------------------------------------------------

public export
data ConfirmResult = Yes | No | Unknown

%runElab derive "ConfirmResult" [Show,Eq,Ord]

||| Converts a string into a `ConfirmResult`, ignoring case.
||| Recognises `"y"` or `"yes"` as `Yes`, `"n"` or `"no"` as `No`.
||| An empty string defaults to `No`. Any other input is treated as `Unknown`.
export
parseConfirmResult : String -> ConfirmResult
parseConfirmResult x = case toLower x of
  "y"   => Yes
  "yes" => Yes
  "n"   => No
  "no"  => No
  ""    => No -- Default
  _     => Unknown

||| Constructs a prompt message for a confirmation dialog.
export
confirmMessage : String -> String
confirmMessage msg =
  if isLong
     then "\{msg}\n\n\{continueMessage}"
     else "\{msg} \{continueMessage}"
  where
    isLong : Bool
    isLong = length msg > 80 || isInfixOf "\n\n" msg

    continueMessage : String
    continueMessage = "Continue (yes/*no)?"

||| Error thrown when an action is aborted by the user.
public export
data ConfirmErr = Aborted

%runElab derive "ConfirmErr" [Show,Eq,Ord]

||| Utility alias for `Has ConfirmErr`
public export
0 Confirm : List Type -> Type
Confirm = Has ConfirmErr

||| Executes an action that returns a `ConfirmResult` and ensures
||| that it is confirmed by the user. If not, throws `SafetyAbort`.
export
mustConfirm : MErr m => Confirm es => m es ConfirmResult -> m es ()
mustConfirm action =
  action >>= \case
    Yes => pure ()
    _   => throw Aborted

parameters {auto pmt : Prompt m}
           (lvl      : LogLevel)

  ||| Logs a message to stdout and reads an reply from stdin.
  ||| This uses the given log level but makes sure the message is always
  ||| printed no matter the current log level preferences.
  export %inline
  promptLvl : (msg : String) -> m es String
  promptLvl msg = log {ref = MkLogRef lvl} lvl msg >> prompt

  ||| Requests confirmation from the user with the specified message and
  ||| parses a reply from stdin as `Yes` or `No`.
  |||
  ||| This uses the given log level but makes sure the message is always
  ||| printed no matter the current log level preferences.
  export %inline
  confirm : (msg : String) -> m es ConfirmResult
  confirm msg = map parseConfirmResult $ promptLvl $ confirmMessage msg

  ||| Requests confirmation from the user with the specified message and
  ||| If the reply is not `Yes`, aborts with `SafetyAbort`.
  |||
  ||| This uses the given log level but makes sure the message is always
  ||| printed no matter the current log level preferences.
  export %inline
  confirmOrAbort : Confirm es => (msg : String) -> m es ()
  confirmOrAbort = mustConfirm . confirm

  ||| Logs an indented list of values to stdout and reads a reply from stdin.
  |||
  ||| This uses the given log level but makes sure the message is always
  ||| printed no matter the current log level preferences.
  export %inline
  promptMany : (msg : String) -> (msgs : List String) -> m es String
  promptMany msg msgs = logMany {ref = MkLogRef lvl} lvl msg msgs >> prompt

  ||| Logs an indented list of values to stdout and requests confirmation
  ||| from the user and parses a reply from stdin as `Yes` or `No`.
  |||
  ||| This uses the given log level but makes sure the message is always
  ||| printed no matter the current log level preferences.
  export %inline
  confirmMany : (msg : String) -> (msgs : List String) -> m es ConfirmResult
  confirmMany msg =
    map parseConfirmResult . promptMany (confirmMessage msg)

  ||| Logs an indented list of values to stdout and requests confirmation
  ||| from the user. If the reply is not `Yes`, aborts with `SafetyAbort`.
  |||
  ||| This uses the given log level but makes sure the message is always
  ||| printed no matter the current log level preferences.
  export %inline
  confirmManyOrAbort : Confirm es => (msg : String) -> (msgs : List String) -> m es ()
  confirmManyOrAbort msg = mustConfirm . confirmMany msg
