module Pack.TOML

import Data.SortedMap as M
import Idris.Package.Types
import Pack.DB.Types
import Pack.Logging
import Pack.Package
import public Text.TOML

%default total

--------------------------------------------------------------------------------
-- Error Type
--------------------------------------------------------------------------------

||| Error during marshalling from TOML to an Idris type.
public export
data TOMLErr : Type where
  ||| A mandatory key/value pair in a toml file is
  ||| missing
  MissingKey : File Abs -> (path : List String) -> TOMLErr

  ||| A value in a toml file has the wrong type
  WrongType : File Abs -> (path : List String) -> (type : String) -> TOMLErr

  ||| Error when parsing a TOML file.
  TOMLParse : (err : String) -> TOMLErr

tomlPath : List String -> String
tomlPath = concat . intersperse "."

export
Interpolation TOMLErr where
  interpolate (MissingKey f path) =
    """
    Error in file \{f}:
    Missing toml key: \{tomlPath path}.
    """

  interpolate (WrongType f path type) =
    """
    Error in file \{f}:
    Wrong type at \{tomlPath path}. Expect \{type}.
    """

  interpolate (TOMLParse x) = x

||| Prefix the given TOML key to an error message. This allows us to
||| specify exactly where in a TOML structure things went wrong.
export
prefixKey : (key : String) -> TOMLErr -> TOMLErr
prefixKey k (MissingKey f p)  = MissingKey f (k :: p)
prefixKey k (WrongType f p t) = WrongType f (k :: p) t
prefixKey k (TOMLParse x)     = TOMLParse x

--------------------------------------------------------------------------------
--          Interface
--------------------------------------------------------------------------------

||| Interface for using a pack data type as a key
||| in a TOML table.
public export
interface Ord a => TOMLKey a where
  ||| Tries to convert a key to a value of type `a`
  fromKey : File Abs -> (k : String) -> Either TOMLErr a

export
TOMLKey DBName where
  fromKey f s = case Body.parse s of
    Just b  => Right $ MkDBName b
    Nothing => Left $ WrongType f [] "collection name"

export
TOMLKey PkgName where fromKey _ = Right . MkPkgName

export
TOMLKey String where fromKey _ = Right

||| Interface for converting a TOML value to a pack
||| data type. We pass the TOML file's absolute path
||| as an additional argument, since this allows us to
||| convert relative paths listed in the TOML file
||| (for instance, the path to a local package) to absolute ones.
public export
interface FromTOML a where
  ||| Tries to convert a `TomlValue` to a value of type `a`.
  fromTOML : File Abs -> (val  : TomlValue) -> Either TOMLErr a

--------------------------------------------------------------------------------
--          Utilities
--------------------------------------------------------------------------------

||| Read a value of type `b` by reading a value of
||| type `a` and converting it with the given function.
export
tmap : FromTOML a => (a -> b) -> File Abs -> TomlValue -> Either TOMLErr b
tmap f p = map f . fromTOML p

||| Read a value of type `b` by refining a value of
||| type `a`.
export
trefine :
     {auto _ : FromTOML a}
  -> (File Abs -> a -> Either TOMLErr b)
  -> File Abs
  -> TomlValue
  -> Either TOMLErr b
trefine f p v = fromTOML p v >>= f p

||| Try to extract a value from a toml `TomlValue`.
|||
||| @ get   : Tries to convert the value found at the given `path` to a values of
|||           the result type.
||| @ path  : Dot-separated path to the value we'd like to read.
||| @ deflt : Optional default value to use if there is not entry
|||           at the given `path`. Note: This will not be used if there
|||           is an entry at `path`. In this case, the value found will
|||           always be handed over to `get`, resulting in a failure if
|||           it can't be properly converted.
||| @ value : The TOML value we start with.
export
valAt' :
     (fp   : File Abs)
  -> (get  : TomlValue -> Either TOMLErr a)
  -> (path : String)
  -> (dflt : Maybe a)
  -> (val  : TomlValue)
  -> Either TOMLErr a
valAt' fp get path dflt = go (forget $ split ('.' ==) path)

  where
    go : List String -> TomlValue -> Either TOMLErr a
    go []        v        = get v
    go (x :: xs) (TTbl y) = case lookup x y of
      Nothing => case dflt of
        Nothing => Left $ MissingKey fp [x]
        Just a  => Right a
      Just v2 => mapFst (prefixKey x) $ go xs v2
    go _ _                = Left $ WrongType fp [] "Table"

||| Extract and convert a mandatory value from a TOML
||| value. The `path` string can contain several dot-separated
||| key names. See also `valAt'`.
export %inline
valAt :
     {auto _ : FromTOML a}
  -> (path : String)
  -> File Abs
  -> (val : TomlValue)
  -> Either TOMLErr a
valAt path f = valAt' f (fromTOML f) path Nothing

||| Extract and convert an optional value from a TOML
||| value. The `path` string can contain several dot-separated
||| key names. See also `valAt'`.
export %inline
optValAt :
     {auto _ : FromTOML a}
  -> (path : String)
  -> File Abs
  -> (dflt : a)
  -> (val  : TomlValue)
  -> Either TOMLErr a
optValAt path f = valAt' f (fromTOML f) path . Just

||| Extract and convert an optional value from a TOML
||| value. The `path` string can contain several dot-separated
||| key names. See also `valAt'`.
export
maybeValAt' :
     (fp   : File Abs)
  -> (f    : TomlValue -> Either TOMLErr a)
  -> (path : String)
  -> (val  : TomlValue)
  -> Either TOMLErr (Maybe a)
maybeValAt' fp f path = valAt' fp (map Just . f) path (Just Nothing)

||| Extract and convert an optional value from a TOML
||| value. The `path` string can contain several dot-separated
||| key names. See also `valAt'`.
export %inline
maybeValAt :
     {auto _ : FromTOML a}
  -> (path : String)
  -> File Abs
  -> (val  : TomlValue)
  -> Either TOMLErr (Maybe a)
maybeValAt p f = maybeValAt' f (fromTOML f) p

--------------------------------------------------------------------------------
--          Implementations
--------------------------------------------------------------------------------

export
FromTOML String where
  fromTOML _ (TStr s) = Right s
  fromTOML f _        = Left $ WrongType f [] "String"

export
FromTOML PkgName where fromTOML = tmap MkPkgName

export
FromTOML URL where fromTOML = tmap MkURL

export
FromTOML Branch where fromTOML = tmap MkBranch

export
FromTOML Commit where fromTOML = tmap MkCommit

export
FromTOML FilePath where fromTOML = tmap fromString

toRelPath : File Abs -> FilePath -> Either TOMLErr (Path Rel)
toRelPath _ (FP $ PRel sx)  = Right (PRel sx)
toRelPath f (FP $ PAbs _ _) = Left (WrongType f [] "Relative Path")

toRelFile : File Abs -> FilePath -> Either TOMLErr (File Rel)
toRelFile _ (FP $ PRel (sx :< x)) = Right (MkF (PRel sx) x)
toRelFile f _                     = Left (WrongType f [] "relative file path")

export %inline
FromTOML (Path Rel) where fromTOML = trefine toRelPath

toLogLevel : File Abs -> String -> Either TOMLErr LogLevel
toLogLevel f s = case lookup s logLevels of
  Just lvl => Right lvl
  Nothing  => Left (WrongType f [] "log level")

export %inline
FromTOML LogLevel where fromTOML = trefine toLogLevel

export %inline
FromTOML (File Rel) where fromTOML = trefine toRelFile

export %inline
FromTOML DBName where fromTOML = trefine fromKey

export
FromTOML Bool where
  fromTOML _ (TBool b) = Right b
  fromTOML f _         = Left $ WrongType f [] "Bool"

export
FromTOML a => FromTOML (List a) where
  fromTOML f (TArr vs) = traverse (fromTOML f) vs
  fromTOML f _         = Left $ WrongType f [] "Array"

readVersion : File Abs -> String -> Either TOMLErr PkgVersion
readVersion f s = case traverse parsePositive $ split ('.' ==) s of
  Just ns => Right $ MkPkgVersion ns
  Nothing => Left $ WrongType f [] "Package Version"

export
FromTOML PkgVersion where
  fromTOML = trefine readVersion

keyVal :
     {auto _ : TOMLKey k}
  -> File Abs
  -> (File Abs -> TomlValue -> Either TOMLErr v)
  -> (String,TomlValue)
  -> Either TOMLErr (k,v)
keyVal fp f (x,y) =
  mapFst (prefixKey x) [| MkPair (fromKey fp x) (f fp y) |]

export
TOMLKey k => FromTOML v => FromTOML (SortedMap k v) where
  fromTOML f (TTbl m) = M.fromList <$> traverse (keyVal f fromTOML) (M.toList m)
  fromTOML f _        = Left $ WrongType f [] "Table"

export
FromTOML (Path Abs) where
  fromTOML f v = toAbsPath f.parent <$> fromTOML f v

export
FromTOML (File Abs) where
  fromTOML f v = toAbsFile f.parent <$> fromTOML f v

toMachineType : File Abs -> String -> Either TOMLErr MachineType
toMachineType _ "ubuntu" = Right Ubuntu
toMachineType _ "macos"  = Right MacOS
toMachineType f _        = Left (WrongType f [] "machine type")

export
FromTOML MachineType where fromTOML = trefine toMachineType
