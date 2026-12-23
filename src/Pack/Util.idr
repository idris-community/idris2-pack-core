module Pack.Util

%default total

||| This puts a value in quotes during interpolation.
|||
||| Note: If the interpolated string contains additional quote
||| characters, these will *not* be escaped.
export
quote : Interpolation a => a -> String
quote v = "\"\{v}\""
