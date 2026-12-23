module Pack.Git

import public Pack.Cmd
import public Pack.Git.Consts
import public Pack.Package
import Data.String

%default total

splitTags : String -> List (Commit, Body)
splitTags = go [<] . filter ("" /=) . forget . split isSpace
  where
    go : SnocList (Commit,Body) -> List String -> List (Commit,Body)
    go sp (c::b::rem) =
     let Just bdy := Body.parse "\{substr 10 14 b}.toml" | Nothing => go sp rem
      in go (sp:< (fromString c, bdy)) rem
    go sp _ = sp <>> []

||| (Temporary) Directory to use for a Git project.
export %inline
gitTmpDir : TmpDir => (pkg : PkgName) -> Path Abs
gitTmpDir pkg = tmpDir <//> pkg

||| Cached directory to use for a Git project.
export %inline
gitCacheDir : (pd : PackDirs) => (url : URL) -> Path Abs
gitCacheDir url = pd.cache <//> "git" <//> url

parameters {auto irun : Run m}
           {auto herr : Has SysErr es}

  ||| Clones a Git repository to the given destination
  cloneRemote : (url : URL) -> (dest : Path Abs) -> m es ()
  cloneRemote url dest = sys [NoEscape "git clone --depth 1 -q", url, dest]

  ||| Creates a shared clone of a cached local git clone
  cloneShared : PackDirs => TmpDir => URL -> PkgName -> m es ()
  cloneShared url pkg =
    let cache := gitCacheDir url
        tmp   := gitTmpDir pkg
     in sys [NoEscape "git clone --shared -q", cache, tmp]

  ||| Fetch the given commit from upstream
  fetch : Commit -> m es ()
  fetch commit = sys [NoEscape "git fetch -q origin", commit]

  ||| Checkout to the given commit
  export
  checkout : Commit -> m es ()
  checkout commit = sys [NoEscape "git checkout -q", commit]

  ||| Query a Git repo for the latest commit of the main branch.
  export covering
  gitLatest : URL -> Branch -> m es Commit
  gitLatest url b =
    MkCommit . fst . break isSpace <$> sysRun ["git", "ls-remote", url, b]

  ||| Query a Git repo for the name of the lexicographically latest tag
  ||| and its commit hash.
  |||
  ||| We use this to extract the name of the latest nightly from the pack
  ||| collection.
  export covering
  gitTags : URL -> m es (List (Commit, Body))
  gitTags u =
    splitTags <$> sysRun [NoEscape "git ls-remote --sort=-refname -t --refs", u]

  ||| Clone a git repository into `dir`, switch to the
  ||| given commit and run the given action.
  export
  withGit :
       {auto _     : TmpDir}
    -> {auto _     : PackDirs}
    -> (pkg        : PkgName)
    -> (url        : URL)
    -> (commit     : Commit)
    -> (forceFetch : Bool)
    -> (act        : Path Abs -> m es a)
    -> m es a
  withGit pkg url commit forceFetch act =
    let cache := gitCacheDir url
        tmp   := gitTmpDir pkg
        fact := \d => fetch commit >> checkout commit >> act d

     in do
       False <- exists tmp | _ => inDir tmp $ if forceFetch then fact else act

       -- clone a Git repo if it's not already cached
       when !(missing cache) $ do
         mkParentDir cache
         cloneRemote url cache

       -- fetch the required commit
       inDir cache $ \_ => fetch commit

       mkParentDir tmp

       cloneShared url pkg
       inDir tmp fact
