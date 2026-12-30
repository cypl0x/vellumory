import Vellumory.Native

/-!
# What no one else may read, and no one may find afterwards

Passwords and decrypted copies pass between programs through files. They lie
in a directory of the user's own and go when the work ends, also when a signal
ends the program, as stopping it from Emacs does.
-/

namespace Vellumory

open System (FilePath)

/-- Run ACTION; should a signal end the program in it, PATHS are removed. -/
def guarding (paths : Array String) (action : IO α) : IO α := do
  for path in paths do Native.guard path
  try action finally for path in paths do Native.unguard path

/-- A directory for ACTION with the files NAMES in it, which hold what no one
    else may read: gone afterwards, also when a signal ends the program. -/
def withSecretDir (names : Array String) (action : FilePath → IO α) : IO α :=
  IO.FS.withTempDir fun dir =>
    guarding (names.map (fun (name : String) => (dir / name).toString) |>.push dir.toString) (action dir)

end Vellumory
