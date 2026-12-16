module Pack.Path

import Data.FilePath
import Data.FilePath.File
import Idris.Package.Types

%default total

----------------------------------------------------------------------------------
----          Paths
----------------------------------------------------------------------------------

||| Returns the second path, relative to the first one
||| For instance, `relativeTo /foo/bar/baz /foo/quux` will return
||| `../../quux`.
export
relativeTo : (origin, target : Path Abs) -> Path Rel
relativeTo (PAbs _ sx) (PAbs _ sy) = PRel $ go (sx <>> []) (sy <>> [])

  where
    go : (o,t : List Body) -> SnocList Body
    go [>]       t  = Lin <>< t
    go xs        [] = Lin <>< xs $> ".."
    go (x :: xs) (y :: ys) = case x == y of
      True  => go xs ys
      False => Lin <>< (((x :: xs) $> "..") ++ (y :: ys))

||| True if the given file path body ends on `.ipkg`
export
isIpkgBody : Body -> Bool
isIpkgBody = (Just "ipkg" ==) . extension

||| True if the given file path body ends on `.toml`
export
isTomlBody : Body -> Bool
isTomlBody = (Just "toml" ==) . extension

||| True if the given file path body ends on `.html`
export
isHtmlBody : Body -> Bool
isHtmlBody = (Just "html" ==) . extension

toRelPath : String -> Path Rel
toRelPath s = case the FilePath (fromString s) of
  FP (PAbs _ sx) => PRel sx
  FP (PRel sx)   => PRel sx

||| Converts a `FilePath` - which might hold a relative
||| or an absolute path - to an absolute path by interpreting
||| a relative path being relative to the given parent directory.
export
toAbsPath : (parent : Path Abs) -> FilePath -> Path Abs
toAbsPath parent (FP $ PAbs d sx) = PAbs d sx
toAbsPath parent (FP $ PRel sx) = parent </> PRel sx

||| Parses a string, converting it to either a relative
||| or absolute path and using `toAbsPath` to convert the result
||| to an absolute path.
export
parse : String -> (parentDir : Path Abs) -> Path Abs
parse s parentDir = toAbsPath parentDir (fromString s)

export %inline
Cast String (Path Rel) where
  cast = toRelPath

export infixl 5 <//>

||| More flexible version of `</>` (path concatenation).
export %inline
(<//>) : Cast a (Path Rel) => Path t -> a -> Path t
p <//> v = p </> cast v

export infixl 5 //>

||| More flexible version of `//>`
||| (appending a file path body to an absolute path)
export %inline
(//>) : Cast a Body => Path t -> a -> Path t
p //> v = p /> cast v

export infixl 8 <->

||| Concatenate two file path bodies with a hyphen inbetween.
export
(<->) : Cast a Body => Cast b Body => a -> b -> Body
x <-> y = the Body (cast x) <+> "-" <+> cast y

||| Convert a package version to a file path body.
export
Cast PkgVersion Body where
  cast = fromMaybe "0" . parse . show

||| Convert a package version to a file path body.
export
Cast (Maybe PkgVersion) Body where
  cast Nothing  = "0"
  cast (Just v) = cast v

||| Convert a relative file path to an absolute one by appending
||| it to the given parent directory.
export %inline
toAbsFile : Path Abs -> File Rel -> File Abs
toAbsFile parentDir (MkF p f) = MkF (parentDir </> p) f

export
Cast (File t) (Path t) where cast = toPath

----------------------------------------------------------------------------------
----          CurDir, PackDir, and TmpDir
----------------------------------------------------------------------------------

||| The directory where package collections, global user settings,
||| and cached `.ipkg` files are stored.
public export
record PackDirs where
  [noHints]
  constructor PD

  ||| Directory with user settings.
  |||
  ||| Depending on what environment variables are set, this defaults to
  ||| (in decreasing order of priority):
  |||
  ||| * `PACK_USER_DIR`
  ||| * `$XDG_CONFIG_HOME/pack`
  ||| * `$HOME/.config/pack`
  user    : Path Abs

  ||| Directory with application state (installed compiler and libraries).
  |||
  ||| Depending on what environment variables are set, this defaults to
  ||| (in decreasing order of priority):
  |||
  ||| * `PACK_STATE_DIR`
  ||| * `$XDG_STATE_HOME/pack`
  ||| * `$HOME/.local/state/pack`
  state   : Path Abs

  ||| Directory with cached data such as cached `.ipkg` files, git repos,
  ||| and temporary files used during installation of libs.
  |||
  ||| Depending on what environment variables are set, this defaults to
  ||| (in decreasing order of priority):
  |||
  ||| * `PACK_CACHE_DIR`
  ||| * `$XDG_CACHE_HOME/pack`
  ||| * `$HOME/.cache/pack`
  cache   : Path Abs

  ||| Directory where executables will be installed.
  |||
  ||| Depending on what environment variables are set, this defaults to
  ||| (in decreasing order of priority):
  |||
  ||| * `PACK_BIN_DIR`
  ||| * `$HOME/.local/bin`
  bin     : Path Abs

||| The directory from which the pack application was invoked.
public export
data CurDir : Type where
  [noHints]
  CD : (dir : Path Abs) -> CurDir

export %inline
Interpolation CurDir where
  interpolate (CD dir) = interpolate dir

||| Use this when you need access to the current directory's path with
||| only a value of type `CurDir` in scope.
export %inline
curDir : (cd : CurDir) => Path Abs
curDir {cd = CD dir} = dir

||| The directory where temporary files and git repos will be
||| kept.
public export
data TmpDir : Type where
  [noHints]
  TD : (dir : Path Abs) -> TmpDir

export %inline
Interpolation TmpDir where
  interpolate (TD dir) = interpolate dir

||| Use this when you need access to the `PACK_DIR` path with
||| only a value of type `PackDir` in scope.
export %inline
tmpDir : (td : TmpDir) => Path Abs
tmpDir {td = TD dir} = dir


