
namespace Vellumory.Shell

/-- An executable and literal arguments, never a string parsed by a shell. -/
structure Command where
  program : String
  args : Array String := #[]
  deriving Repr, BEq

/-- Embedded shell-script DSL. Arguments are ordinary Lean expressions;
    spaces, dollar signs, newlines and semicolons remain literal argument data. -/
syntax "command% " term:max " [" term,* "]" : term
macro_rules
  | `(command% $program [$args,*]) =>
      `(({ program := $program, args := #[$args,*] } : Vellumory.Shell.Command))

structure Context where
  cwd : Option System.FilePath := none
  env : Array (String × Option String) := #[]
  deriving Inhabited

abbrev Script := ReaderT Context IO

def Command.spawnArgs (command : Command) (context : Context) : IO.Process.SpawnArgs :=
  { cmd := command.program, args := command.args, cwd := context.cwd, env := context.env }

def capture (command : Command) : Script IO.Process.Output := do
  if command.program.isEmpty || command.program.contains '\x00'
      || command.args.any (·.contains '\x00') then
    throw <| IO.userError "Executable and arguments must be NUL-free"
  IO.Process.output (command.spawnArgs (← read))

def checked (command : Command) : Script IO.Process.Output := do
  let output ← capture command
  unless output.exitCode == 0 do
    throw <| IO.userError s!"{command.program} exited {output.exitCode}: {output.stderr}"
  return output

def inDirectory (path : System.FilePath) (script : Script α) : Script α :=
  withReader (fun c => { c with cwd := some path }) script

def withEnv (name value : String) (script : Script α) : Script α :=
  withReader (fun c => { c with env := c.env.push (name, some value) }) script

/-- Run SCRIPT with NAME removed from the environment. -/
def withoutEnv (name : String) (script : Script α) : Script α :=
  withReader (fun c => { c with env := c.env.push (name, none) }) script

def run (script : Script α) : IO α := script.run {}

/-- Directories programs are installed in on a Mac, which are not on the PATH
    of an Emacs started from the Finder or the Dock: Homebrew's and MacPorts'. -/
def usualDirectories : List System.FilePath :=
  ["/opt/homebrew/bin", "/usr/local/bin", "/opt/local/bin"]

/-- Where PROGRAM is: a path that exists as it is. Otherwise, by the name it
    ends in: in OWN, the directory of the tools beside the worker; its bare name
    when a directory of PATH has it, as the system finds it there; in USUAL. -/
def search (program : String) (own : Option System.FilePath) (path usual : List System.FilePath) :
    IO (Option String) := do
  let given : System.FilePath := program
  if given.isAbsolute && (← given.pathExists) then return some program
  let name := given.fileName.getD program
  if let some directory := own then
    if ← (directory / name).pathExists then return some (directory / name).toString
  for directory in path do
    if ← (directory / name).pathExists then return some name
  for directory in usual do
    if ← (directory / name).pathExists then return some (directory / name).toString
  return none

/-- Where PROGRAM is, if anywhere. A worker built by Nix knows its tools' store
    paths; the prebuilt archives, off the store, have qpdf in `tools`, beside
    the directory of the program that runs (on Linux that is the loader in
    `lib`, on macOS the worker in `bin`). -/
def locate? (program : String) : IO (Option String) := do
  let own := (← IO.appPath).parent.bind (·.parent) |>.map (· / "tools")
  search program own (System.SearchPath.parse ((← IO.getEnv "PATH").getD "")) usualDirectories

/-- Where PROGRAM is; an error that says what to do when it is nowhere. -/
def locate (program : String) : IO String := do
  match ← locate? program with
  | some found => return found
  | none =>
    let name := (System.FilePath.mk program).fileName.getD program
    throw <| IO.userError
      s!"This needs {name}, which was not found. Install it; M-x vellumory-doctor lists the programs Vellumory uses"

/-- Pure boundary property only: not a theorem about the OS process API. -/
theorem arguments_preserved (c : Command) (ctx : Context) :
    (c.spawnArgs ctx).args = c.args := rfl

end Vellumory.Shell
