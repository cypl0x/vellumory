import Lean

/- Bootstrap uses only the Lean standard library, before the CLI dependency is
   prepared. It is also the Nix builder, avoiding a project shell build phase. -/

open System

partial def copyTree (source destination : FilePath) : IO Unit := do
  IO.FS.createDirAll destination
  for entry in ← source.readDir do
    if [".git", ".lake", "target", "vendor"].contains entry.fileName || entry.fileName.endsWith ".elc" then continue
    let target := destination / entry.fileName
    if ← entry.path.isDir then
      copyTree entry.path target
    else
      IO.FS.writeBinFile target (← IO.FS.readBinFile entry.path)

def requiredEnv (name : String) : IO String := do
  match ← IO.getEnv name with
  | some value => return value
  | none => throw <| IO.userError s!"Missing {name}; use nix develop"

def checked (cmd : String) (args : Array String) (cwd : FilePath) : IO Unit := do
  let result ← IO.Process.output { cmd, args, cwd := some cwd }
  IO.print result.stdout
  IO.eprint result.stderr
  unless result.exitCode == 0 do
    throw <| IO.userError s!"{cmd} failed with exit {result.exitCode}"

/-- Like `checked`, and a warning on standard error fails the step too: the
    manual must build cleanly. A missing program is named with its package. -/
def clean (cmd : String) (args : Array String) (cwd : FilePath) (package : String) : IO Unit := do
  let result ← try IO.Process.output { cmd, args, cwd := some cwd }
    catch e => throw <| IO.userError s!"{cmd} could not run ({e}); it comes with {package}"
  IO.print result.stdout
  IO.eprint result.stderr
  unless result.exitCode == 0 do
    throw <| IO.userError s!"{cmd} failed with exit {result.exitCode}"
  if (result.stderr.toLower.splitOn "warning").length > 1 then
    throw <| IO.userError s!"{cmd} warned; the manual must build without warnings"

/-- One check of `lint`: it fails on a non-zero exit and, when SILENT (the tool
    prints nothing when clean), on any output too. Either way a line says how
    it went, so nothing passes unseen; a missing program is named with its
    package. -/
def lintStep (name cmd : String) (args : Array String) (package : String) (silent := true) : IO Bool := do
  -- A spawn forks first: unflushed output would be written twice.
  (← IO.getStdout).flush
  let result ← try IO.Process.output { cmd, args, cwd := some (← IO.currentDir), env := #[("NO_COLOR", some "1")] }
    catch e => do
      IO.println s!"✗ {name}: {cmd} could not run ({e}); it comes with {package}"
      return false
  let output := (result.stdout ++ result.stderr).trimAscii.toString
  if result.exitCode == 0 && (!silent || output.isEmpty) then
    IO.println s!"✓ {name}"
    return true
  IO.println s!"✗ {name} (exit {result.exitCode})"
  unless output.isEmpty do IO.println output
  return false

/-- The Emacs Lisp files of the package, the generated autoloads aside. -/
def lispFiles : IO (Array String) := do
  let files ← System.FilePath.readDir "lisp"
  return (files.filterMap fun entry =>
    if entry.fileName.endsWith ".el" && entry.fileName != "vellumory-autoloads.el" then
      some s!"lisp/{entry.fileName}" else none).qsort (· < ·)

/-- Org files that are documentation: the README, the manual and the notes. -/
def orgFiles : IO (Array String) := do
  let docs ← System.FilePath.readDir "docs"
  return #["README.org", "doom/tools/vellumory/README.org"] ++
    ((docs.filterMap fun entry => if entry.fileName.endsWith ".org" then some s!"docs/{entry.fileName}" else none).qsort (· < ·))

/-- The version in lakefile.lean, which the others follow. -/
def packageVersion : IO String := do
  let line := ((← IO.FS.readFile "lakefile.lean").splitOn "\n").find? (·.startsWith "  version := v!\"")
  match line.map (·.splitOn "\"") with
  | some (_ :: version :: _) => return version
  | _ => throw <| IO.userError "lakefile.lean names no version"

/-- Where the version is written, with the text it is written in. -/
def versionPlaces (version : String) : List (String × String) := [
  ("Main.lean", s!"vellumory NOOP; [\"{version}\"]"),
  ("flake.nix", s!"version = \"{version}\";"),
  ("flake.nix", s!"name = \"vellumory-{version}\";"),
  ("lisp/vellumory.el", s!";; Version: {version}\n"),
  ("lisp/vellumory-download.el", s!"(defconst vellumory-version \"{version}\""),
  ("README.org", s!"vellumory-{version}-x86_64-linux.tar.xz"),
  ("docs/vellumory.org", s!"This manual is for Vellumory, version {version},")]

/-- All of them name the version of lakefile.lean: a release takes it from
    there, and a worker of another version than its Lisp is told to be old. -/
def lintVersions : IO Bool := do
  let version ← packageVersion
  let wrong ← (versionPlaces version).filterM fun (file, text) =>
    return ((← IO.FS.readFile file).splitOn text).length < 2
  if wrong.isEmpty then IO.println s!"✓ versions ({version} everywhere)"
  else
    IO.println "✗ versions"
    for (file, text) in wrong do IO.println s!"{file}: {text.trimAscii} is missing"
  return wrong.isEmpty

/-- Every linter over the sources; any finding fails. -/
def lintAll : IO Bool := do
  let lisp ← lispFiles
  let org ← orgFiles
  let evil := (← IO.getEnv "VELLUMORY_EVIL_LISP").getD "."
  let packageLint := (← IO.getEnv "VELLUMORY_PACKAGE_LINT_LISP").getD "."
  IO.FS.createDirAll "target/elc"
  let emacs (name : String) (args : Array String) (silent := true) :=
    lintStep name "emacs" (#["--batch", "-Q", "-L", "lisp", "-L", evil] ++ args) "GNU Emacs" silent
  let quoted (files : Array String) := " ".intercalate (files.map (fun f => (repr f).pretty)).toList
  -- Each check runs once and reports; all run, whatever fails before.
  let mut ok ← lintVersions
  -- Warnings are errors; the compiled files go to target/elc.
  ok := (← emacs "byte-compile (warnings are errors)" (#["--eval",
    "(setq byte-compile-error-on-warn t byte-compile-dest-file-function (lambda (f) (expand-file-name (concat (file-name-base f) \".elc\") \"target/elc/\")))",
    "-f", "batch-byte-compile"] ++ lisp)) && ok
  ok := (← emacs "checkdoc" #["--eval",
    s!"(progn (require 'checkdoc) (dolist (file (list {quoted lisp})) (checkdoc-file file)))"]) && ok
  ok := (← emacs "package-lint" #["-L", packageLint, "--eval",
    "(progn (require 'package-lint) (setq package-lint-main-file \"lisp/vellumory.el\") (package-lint-batch-and-exit))",
    "lisp/vellumory.el"] (silent := false)) && ok
  ok := (← emacs "org-lint" #["--eval",
    s!"(progn (require 'org-lint) (dolist (file (list {quoted org})) (with-current-buffer (find-file-noselect file) (dolist (report (org-lint)) (princ (format \"%s:%s: %s\\n\" file (aref (cadr report) 0) (aref (cadr report) 2)))))))"]) && ok
  ok := (← lintStep "typos (spelling)" "typos" #[] "typos") && ok
  ok := (← lintStep "vale (prose)" "vale" (#["--no-wrap", "--minAlertLevel=warning"] ++ org) "vale" (silent := false)) && ok
  ok := (← lintStep "nixfmt" "nixfmt" #["--check", "flake.nix"] "nixfmt") && ok
  ok := (← lintStep "statix" "statix" #["check", "."] "statix") && ok
  ok := (← lintStep "deadnix" "deadnix" #["--fail", "flake.nix"] "deadnix") && ok
  ok := (← lintStep "actionlint" "actionlint" #[] "actionlint") && ok
  ok := (← lintStep "zizmor (workflow security)" "zizmor"
    #["--offline", "--min-severity=low", ".github/workflows"] "zizmor" (silent := false)) && ok
  return ok

/-! ## Prebuilt archives

The worker the Nix build made and tested, with the libraries it was built
with beside it, so that it runs outside Nix. Linux: the libraries and Nix's
loader, which a launcher runs the worker with; nothing of the system's glibc
is used, so any x86_64 Linux will do. macOS: the libraries renamed to be found
beside the worker, everything signed again. -/

/-- What CMD prints for ARGS, which must succeed. -/
def outputOf (cmd : String) (args : Array String) : IO String := do
  let result ← IO.Process.output { cmd, args }
  unless result.exitCode == 0 do
    throw <| IO.userError s!"{cmd} failed with exit {result.exitCode}: {result.stderr.trimAscii}"
  return result.stdout

def runnable : IO.FileRight := {
  user := { read := true, write := true, execution := true }
  group := { read := true, execution := true }
  other := { read := true, execution := true } }

/-- Copy SOURCE (following links) to TARGET, runnable. -/
def copyRunnable (source target : FilePath) : IO Unit := do
  IO.FS.writeBinFile target (← IO.FS.readBinFile source)
  IO.setAccessRights target runnable

/-- The package of a store path, `mupdf-1.27.2` for /nix/store/HASH-mupdf-1.27.2/lib/.... -/
def storePackage (path : String) : String :=
  match (path.drop "/nix/store/".length).toString.splitOn "/" with
  | entry :: _ => (entry.drop 33).toString
  | [] => path

/-- Linux: the libraries WORKER loads, as (NAME, FILE), listed by its own
    loader (the one a Nix build names), and that loader. -/
def bundleLinux (package output : FilePath) : IO (Array (String × String)) := do
  for dir in ["bin", "lib", "libexec"] do IO.FS.createDirAll (output / dir)
  let worker := output / "libexec/vellumory"
  copyRunnable (package / "bin/vellumory") worker
  let loader := (← outputOf "patchelf" #["--print-interpreter", worker.toString]).trimAscii.toString
  let mut copied := #[]
  for line in (← outputOf loader #["--list", worker.toString]).splitOn "\n" do
    match line.trimAscii.toString.splitOn " => " with
    | [name, rest] =>
      let file := ((rest.splitOn " (").head!).trimAscii.toString
      -- The loader lists itself too, by its path.
      unless name.startsWith "/" || !file.startsWith "/" do
        copyRunnable file (output / "lib" / name)
        checked "patchelf" #["--remove-rpath", (output / "lib" / name).toString] output
        copied := copied.push (name, file)
    | _ => pure ()
  let loaderName := (FilePath.mk loader).fileName.getD "ld-linux-x86-64.so.2"
  copyRunnable loader (output / "lib" / loaderName)
  copied := copied.push (loaderName, loader)
  checked "patchelf" #["--remove-rpath", worker.toString] output
  -- Without its symbol table (1.9 of 5.6 MiB): a crash report names no
  -- functions, which the Nix package, unstripped, still does.
  checked "strip" #["-s", worker.toString] output
  let launcher := output / "bin/vellumory"
  IO.FS.writeFile launcher <| "#!/bin/sh\n" ++
    "# Vellumory's worker, run by the loader it was built with and with its libraries,\n" ++
    "# beside it: it needs nothing of the system but a Linux kernel and this shell.\n" ++
    "here=$(dirname \"$(readlink -f \"$0\")\")\n" ++
    s!"exec \"$here/../lib/{loaderName}\" --library-path \"$here/../lib\" --argv0 \"$0\" " ++
    "\"$here/../libexec/vellumory\" \"$@\"\n"
  IO.setAccessRights launcher runnable
  return copied

/-- The store libraries FILE links, by `otool -L` (its own name among them;
    the first line, FILE and a colon, is not one). -/
def darwinLinks (file : String) : IO (Array String) := do
  return (((← outputOf "otool" #["-L", file]).splitOn "\n").drop 1).toArray.filterMap fun line =>
    let path := ((line.trimAscii.toString.splitOn " (").head!)
    if path.startsWith "/nix/store/" then some path else none

/-- macOS: the worker in bin, every store library it links (and they link)
    in lib, found there by their run path, and every file signed again. -/
def bundleDarwin (package output : FilePath) : IO (Array (String × String)) := do
  for dir in ["bin", "lib"] do IO.FS.createDirAll (output / dir)
  let worker := output / "bin/vellumory"
  copyRunnable (package / "bin/vellumory") worker
  let mut pending ← darwinLinks worker.toString
  let mut found : Array String := #[]
  while !pending.isEmpty do
    let next := pending.back!
    pending := pending.pop
    unless found.contains next do
      found := found.push next
      pending := pending ++ (← darwinLinks next)
  let named := found.map fun path => ((FilePath.mk path).fileName.getD path, path)
  let changes := named.foldl (fun args (name, path) => args ++ #["-change", path, s!"@rpath/{name}"]) #[]
  for (name, path) in named do
    let target := output / "lib" / name
    copyRunnable path target
    checked "install_name_tool" (#["-id", s!"@rpath/{name}"] ++ changes ++ #[target.toString]) output
  checked "install_name_tool" (changes ++ #[worker.toString]) output
  -- Run paths into the store go; the one beside the worker comes.
  let commands := (← outputOf "otool" #["-l", worker.toString]).splitOn "\n"
  for line in commands do
    match line.trimAscii.toString.splitOn " " with
    | "path" :: path :: _ => if path.startsWith "/nix/store/" then
        checked "install_name_tool" #["-delete_rpath", path, worker.toString] output
    | _ => pure ()
  checked "install_name_tool" #["-add_rpath", "@executable_path/../lib", worker.toString] output
  checked "strip" #[worker.toString] output
  -- Every file changed lost its signature, which Apple silicon requires.
  for (name, _) in named do
    checked "codesign" #["--force", "--sign", "-", (output / "lib" / name).toString] output
  checked "codesign" #["--force", "--sign", "-", worker.toString] output
  return named

/-- An archive's directory OUTPUT from PACKAGE, the Nix build's output; LABEL
    names the version, revision and system. -/
def bundle (package output : FilePath) (label : String) : IO Unit := do
  let source ← IO.currentDir
  -- Absolute: the tools below run in OUTPUT, where a relative path means another file.
  let package := if package.isAbsolute then package else source / package
  let output := if output.isAbsolute then output else source / output
  if ← output.pathExists then IO.FS.removeDirAll output
  copyTree (package / "share") (output / "share")
  let copied ← if System.Platform.isOSX then bundleDarwin package output else bundleLinux package output
  for license in ["LICENSE", "LICENSE-AGPL"] do
    IO.FS.writeBinFile (output / license) (← IO.FS.readBinFile (source / license))
  let lock ← IO.ofExcept (Lean.Json.parse (← IO.FS.readFile (source / "flake.lock")))
  let nixpkgs := (lock.getObjValD "nodes" |>.getObjValD "nixpkgs" |>.getObjValD "locked"
    |>.getObjValAs? String "rev").toOption.getD "(see flake.lock)"
  let worker := if System.Platform.isOSX then "bin/vellumory" else "bin/vellumory (libexec/vellumory, run by its loader)"
  IO.FS.writeFile (output / "README.txt") <| s!"Vellumory {label}, prebuilt.\n\n" ++
    s!"{worker}\n  the worker Emacs runs, and the command line tool\n" ++
    "share/emacs/site-lisp/vellumory\n  the Emacs Lisp package, its autoloads and the Info manual\n" ++
    "lib\n  the libraries the worker was built with (THIRD-PARTY.txt)\n\n" ++
    "Try it, in this directory:\n\n" ++
    "  emacs -Q -L share/emacs/site-lisp/vellumory -l vellumory-autoloads \\\n" ++
    "        --eval '(vellumory-install)' some.pdf\n\n" ++
    "To keep using it, compile the Lisp once with your Emacs; it scrolls\n" ++
    "more smoothly then:\n\n" ++
    "  emacs -Q --batch -L share/emacs/site-lisp/vellumory \\\n" ++
    "        -f batch-byte-compile share/emacs/site-lisp/vellumory/*.el\n\n" ++
    "The Lisp finds the worker beside it.  With the Lisp installed another way\n" ++
    "(Doom, straight.el, package-vc), set vellumory-program to bin/vellumory here.\n" ++
    "Edits need qpdf, validation veraPDF, OCR ocrmypdf, found on PATH;\n" ++
    "M-x vellumory-doctor says what it finds.\n\n" ++
    (if System.Platform.isOSX then
      "macOS keeps a program downloaded by a browser from running until it is\n" ++
      "cleared (the archive is signed ad hoc, not notarized):\n\n" ++
      "  xattr -dr com.apple.quarantine .\n\n" else "") ++
    "https://github.com/cypl0x/vellumory\n"
  let lines := copied.map fun (name, path) => s!"{name}  {storePackage path}"
  IO.FS.writeFile (output / "THIRD-PARTY.txt") <|
    "The worker links these libraries as nixpkgs builds them, their run paths\n" ++
    "into the Nix store removed " ++
    s!"(nixpkgs {nixpkgs}, https://github.com/NixOS/nixpkgs/tree/{nixpkgs},\n" ++
    "where each package's sources and licence are named).  The worker itself is\n" ++
    "AGPL-3.0-or-later (LICENSE-AGPL), as MuPDF is; the Emacs Lisp is\n" ++
    "GPL-3.0-or-later (LICENSE).  Its source is the repository at the release's tag.\n\n" ++
    "\n".intercalate lines.toList ++ "\n"

/-- dist/vellumory-VERSION-SYSTEM.tar.xz from PACKAGE, the Nix build's output.
    The same commit gives the same bytes, whoever packs it and when: the Nix
    build repeats bit for bit, and the archive's names are sorted, their time
    the commit's, their owner nobody in particular. So a release's archive can
    be made again and compared. -/
def archive (package : FilePath) (system : String) : IO Unit := do
  let git (args : Array String) : IO String := return (← outputOf "git" args).trimAscii.toString
  let version ← packageVersion
  let name := s!"vellumory-{version}-{system}"
  let dist := (← IO.currentDir) / "dist"
  bundle package (dist / name) s!"{version} ({← git #["rev-parse", "--short=10", "HEAD"]}), {system}"
  let time ← git #["log", "-1", "--format=%ct", "HEAD"]
  checked "tar" #["--sort=name", s!"--mtime=@{time}", "--owner=0", "--group=0", "--numeric-owner",
    "--mode=u+rw,go+rX,go-w", "--format=gnu", "-cf", s!"{name}.tar", name] dist
  checked "xz" #["--force", "--threads=1", "-6", s!"{name}.tar"] dist
  IO.println s!"dist/{name}.tar.xz"

def lakeArgs : IO (Array String) := do
  return #["--reconfigure", "-KmupdfInclude=" ++ (← requiredEnv "VELLUMORY_MUPDF_INCLUDE"),
           "-KmupdfLib=" ++ (← requiredEnv "VELLUMORY_MUPDF_LIB"),
           "-KopensslInclude=" ++ (← requiredEnv "VELLUMORY_OPENSSL_INCLUDE"),
           "-KopensslLib=" ++ (← requiredEnv "VELLUMORY_OPENSSL_LIB"),
           "-KsynctexInclude=" ++ (← requiredEnv "VELLUMORY_SYNCTEX_INCLUDE"),
           "-KsynctexLib=" ++ (← requiredEnv "VELLUMORY_SYNCTEX_LIB"),
           "-KexempiInclude=" ++ (← requiredEnv "VELLUMORY_EXEMPI_INCLUDE"),
           "-KexempiLib=" ++ (← requiredEnv "VELLUMORY_EXEMPI_LIB")]

def main (args : List String) : IO UInt32 := do
  try
    match args with
    | ["prepare", cli] => copyTree cli "vendor/Cli"
    | ["prepare"] => copyTree (← requiredEnv "VELLUMORY_CLI_SRC") "vendor/Cli"
    | ["lint"] =>
      unless ← lintAll do
        (← IO.getStdout).flush
        throw <| IO.userError "lint found problems (✗ above)"
    | ["autoloads"] =>
      -- Generated, not committed (package managers make their own), and
      -- checked by ERT; packagers without package.el (nix trivialBuild, Doom
      -- unstraightened) load it explicitly.
      checked "emacs" #["--batch", "-Q", "--eval",
        "(loaddefs-generate \"lisp\" (expand-file-name \"lisp/vellumory-autoloads.el\") (list \"vellumory-autoloads.el\") nil nil t)"]
        (← IO.currentDir)
    | ["manual"] =>
      -- docs/vellumory.org is the manual's source. Org's Texinfo exporter
      -- writes docs/vellumory.texi (generated and committed; the autoloads
      -- are generated and not committed), and makeinfo builds target/vellumory.info from it, which proves
      -- the Texinfo valid. Warnings from either fail the build.
      let cwd ← IO.currentDir
      clean "emacs" #["--batch", "-Q", "--eval",
        "(progn (require 'ox-texinfo) (with-current-buffer (find-file-noselect \"docs/vellumory.org\") (org-texinfo-export-to-texinfo)))"]
        cwd "GNU Emacs"
      IO.FS.createDirAll (cwd / "target")
      clean "makeinfo" #["--no-split", "-o", "target/vellumory.info", "docs/vellumory.texi"] cwd "GNU Texinfo"
    | ["bundle", package, output, label] => bundle package output label
    | ["archive", package, system] => archive package system
    | ["social"] =>
      -- The repository's social preview (Settings, General), from docs/social.svg,
      -- in the font of the pictures only, then losslessly optimized.
      let cwd ← IO.currentDir
      let fonts ← requiredEnv "VELLUMORY_PICTURE_FONTS"
      let result ← IO.Process.output {
        cmd := "rsvg-convert"
        args := #["--width", "1280", "--height", "640", "--output", "target/social.png", "docs/social.svg"]
        cwd := some cwd
        env := #[("FONTCONFIG_FILE", some fonts)] }
      IO.eprint result.stderr
      unless result.exitCode == 0 do throw <| IO.userError s!"rsvg-convert failed with exit {result.exitCode}"
      checked "oxipng" #["--quiet", "--opt", "max", "--strip", "safe", "--out", "docs/screenshots/social.png",
        "target/social.png"] cwd
    | "lake" :: rest => checked "lake" ((← lakeArgs) ++ rest.toArray) (← IO.currentDir)
    | ["nix"] =>
      let cwd ← IO.currentDir
      let work := cwd / "source"
      copyTree (← requiredEnv "src") work
      copyTree (← requiredEnv "VELLUMORY_CLI_SRC") (work / "vendor/Cli")
      let tool (name key : String) : IO String := do
        return s!"def {name} : String := {repr (← requiredEnv key)}\n"
      IO.FS.writeFile (work / "Vellumory/Tools.lean") <|
        "namespace Vellumory.Tools\n" ++ (← tool "qpdf" "VELLUMORY_QPDF") ++
        (← tool "verapdf" "VELLUMORY_VERAPDF") ++ (← tool "ocrmypdf" "VELLUMORY_OCRMYPDF") ++
        (← tool "fixQdf" "VELLUMORY_FIX_QDF") ++
        "end Vellumory.Tools\n"
      -- The autoloads are generated (they are not committed) before the tests,
      -- which load them as the packages do.
      checked "emacs" #["--batch", "-Q", "--eval",
        "(loaddefs-generate \"lisp\" (expand-file-name \"lisp/vellumory-autoloads.el\") (list \"vellumory-autoloads.el\") nil nil t)"] work
      let options ← lakeArgs
      checked "lake" (options ++ #["build", "vellumory", "vellumoryTests"]) work
      checked "lake" (options ++ #["test"]) work
      checked "lake" (options ++ #["env", "lean", "ProofAudit.lean"]) work
      checked "lake" (options ++ #["env", "lean", "--run", "scripts/Review.lean", "test", "emacs"]) work
      let output := FilePath.mk (← requiredEnv "out")
      IO.FS.createDirAll (output / "bin")
      let executable := output / "bin/vellumory"
      IO.FS.writeBinFile executable (← IO.FS.readBinFile (work / ".lake/build/bin/vellumory"))
      IO.setAccessRights executable {
        user := { read := true, write := true, execution := true }
        group := { read := true, execution := true }
        other := { read := true, execution := true }
      }
      -- The manual is built beside the Lisp, where `vellumory-info' looks first.
      copyTree (work / "lisp") (output / "share/emacs/site-lisp/vellumory")
      checked "makeinfo" #["--no-split", "-o", (output / "share/emacs/site-lisp/vellumory/vellumory.info").toString,
        "docs/vellumory.texi"] work
      -- And where Info looks by default, for profiles that put share/info on its path.
      IO.FS.createDirAll (output / "share/info")
      IO.FS.writeBinFile (output / "share/info/vellumory.info")
        (← IO.FS.readBinFile (output / "share/emacs/site-lisp/vellumory/vellumory.info"))
    | _ => throw <| IO.userError "Usage: lean --run scripts/Build.lean prepare [CLI_SOURCE]"
    return 0
  catch e =>
    IO.eprintln e
    return 1
