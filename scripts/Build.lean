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
  -- The benchmark leaves compiled files in lisp/: never check against older ones.
  ok := (← emacs "byte-compile (warnings are errors)" (#["--eval",
    "(setq load-prefer-newer t byte-compile-error-on-warn t byte-compile-dest-file-function (lambda (f) (expand-file-name (concat (file-name-base f) \".elc\") \"target/elc/\")))",
    "-f", "batch-byte-compile"] ++ lisp)) && ok
  -- And each file in an Emacs of its own, as native compilation does it in a
  -- user's Emacs: there what an earlier file defined is not known, and the
  -- warnings come up in a window while reading.
  IO.FS.createDirAll "target/elc-alone"
  let mut alone := true
  for file in lisp do
    let out ← IO.Process.output { cmd := "emacs", args := #["--batch", "-Q", "-L", "lisp", "-L", evil, "--eval",
      "(setq load-prefer-newer t byte-compile-error-on-warn t byte-compile-dest-file-function (lambda (f) (expand-file-name (concat (file-name-base f) \".elc\") \"target/elc-alone/\")))",
      "-f", "batch-byte-compile", file] }
    unless out.exitCode == 0 do
      alone := false
      IO.eprintln out.stderr.trimAscii
  IO.println s!"{if alone then "✓" else "✗"} byte-compile, each file alone"
  ok := alone && ok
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

/-- The programs every edit needs, qpdf and its fix-qdf, that WORKER was built
    and tested with, as it says itself. -/
def editTools (worker : FilePath) : IO (List FilePath) := do
  let child ← IO.Process.spawn { cmd := worker.toString, args := #["serve"], stdin := .piped, stdout := .piped }
  let (stdin, child) ← child.takeStdin
  stdin.putStrLn "{\"id\":1,\"method\":\"hello\",\"params\":{}}"
  stdin.flush
  let answer ← child.stdout.getLine
  -- The worker ends when its input does; until here it was held open.
  let _ := stdin
  let hello ← IO.ofExcept (Lean.Json.parse answer)
  let qpdf ← IO.ofExcept <| hello.getObjVal? "result" >>= (·.getObjVal? "tools") >>= (·.getObjValAs? String "qpdf")
  let path : FilePath := qpdf
  unless path.isAbsolute do throw <| IO.userError s!"{worker} names no qpdf of its own ({qpdf})"
  return [path, path.withFileName "fix-qdf"]

/-- Whether FILE, of a store path, can serve programs built with OTHER: both are
    of the C library, or both of the compiler's runtime, and FILE's is the same
    version or newer. These two keep old programs running on new versions, not
    the reverse. The worker is linked by Lean's own, newer, toolchain, and MuPDF
    runs on its runtime too. -/
def servesToo (file other : String) : Bool :=
  let numbers (path : String) : List Nat :=
    ((storePackage path).splitToList fun c => !c.isDigit).filterMap String.toNat?
  let family (name : String) := (storePackage file).startsWith name && (storePackage other).startsWith name
  (family "glibc-" || family "gcc-") && !(numbers file < numbers other)

/-- Linux: the worker in bin and the TOOLS in tools, each a launcher of the
    program in libexec; in lib the libraries they load, listed by their own
    loader (the one a Nix build names), and that loader. The answer names each
    library, and each tool, with its file in the store. -/
def bundleLinux (package output : FilePath) (tools : List FilePath) : IO (Array (String × String)) := do
  for dir in ["bin", "tools", "lib", "libexec"] do IO.FS.createDirAll (output / dir)
  let mut copied : Array (String × String) := #[]
  for (source, dir) in (package / "bin/vellumory", "bin") :: tools.map (·, "tools") do
    let name := source.fileName.getD "vellumory"
    let program := output / "libexec" / name
    copyRunnable source program
    let loader := (← outputOf "patchelf" #["--print-interpreter", program.toString]).trimAscii.toString
    let loaderName := (FilePath.mk loader).fileName.getD "ld-linux-x86-64.so.2"
    let mut needed := #[(loaderName, loader)]
    for line in (← outputOf loader #["--list", program.toString]).splitOn "\n" do
      match line.trimAscii.toString.splitOn " => " with
      | [name, rest] =>
        let file := ((rest.splitOn " (").head!).trimAscii.toString
        -- The loader lists itself too, by its path.
        unless name.startsWith "/" || !file.startsWith "/" do needed := needed.push (name, file)
      | _ => pure ()
    for (library, file) in needed do
      match copied.find? (·.1 == library) with
      | some (_, other) =>
        -- One directory holds one library of a name, the worker's.
        unless other == file || servesToo other file do
          throw <| IO.userError s!"Two different {library}: {other} and {file}"
      | none =>
        copyRunnable file (output / "lib" / library)
        unless library == loaderName do
          checked "patchelf" #["--remove-rpath", (output / "lib" / library).toString] output
        copied := copied.push (library, file)
    checked "patchelf" #["--remove-rpath", program.toString] output
    -- Without its symbol table (1.9 of the worker's 5.6 MiB): a crash report
    -- names no functions, which the Nix package, unstripped, still does.
    checked "strip" #["-s", program.toString] output
    let launcher := output / dir / name
    IO.FS.writeFile launcher <| "#!/bin/sh\n" ++
      s!"# {name}, run by the loader it was built with and with its libraries, beside\n" ++
      "# it: it needs nothing of the system but a Linux kernel and this shell.\n" ++
      "here=$(dirname \"$(readlink -f \"$0\")\")\n" ++
      s!"exec \"$here/../lib/{loaderName}\" --library-path \"$here/../lib\" --argv0 \"$0\" " ++
      s!"\"$here/../libexec/{name}\" \"$@\"\n"
    IO.setAccessRights launcher runnable
    if dir == "tools" then copied := copied.push (s!"tools/{name}", source.toString)
  return copied

/-- The store libraries FILE links, by `otool -L` (its own name among them;
    the first line, FILE and a colon, is not one). -/
def darwinLinks (file : String) : IO (Array String) := do
  return (((← outputOf "otool" #["-L", file]).splitOn "\n").drop 1).toArray.filterMap fun line =>
    let path := ((line.trimAscii.toString.splitOn " (").head!)
    if path.startsWith "/nix/store/" then some path else none

/-- Each of the store libraries PATHS with the name it has in one directory:
    its own, or, when another library has that already, its package's before
    it. The worker and qpdf were built with different OpenSSLs, say, and each
    needs its own. A macOS program names every library it links by its path,
    so any name serves. -/
def libraryNames (paths : Array String) : Array (String × String) :=
  paths.foldl (init := #[]) fun named path =>
    let name := (FilePath.mk path).fileName.getD path
    named.push (if named.any (·.1 == name) then s!"{storePackage path}-{name}" else name, path)

/-- macOS: the worker in bin and the TOOLS in tools, every store library they
    link (and those link) in lib, found there by their run path, and every
    file signed again. The answer names each library, and each tool, with its
    file in the store. -/
def bundleDarwin (package output : FilePath) (tools : List FilePath) : IO (Array (String × String)) := do
  for dir in ["bin", "tools", "lib"] do IO.FS.createDirAll (output / dir)
  let carried := tools.map fun tool => (s!"tools/{tool.fileName.getD "tool"}", tool)
  let programs := (("bin/vellumory", package / "bin/vellumory") :: carried).map fun (name, source) =>
    (output / name, source)
  let mut pending := #[]
  for (program, source) in programs do
    copyRunnable source program
    pending := pending ++ (← darwinLinks program.toString)
  let mut found : Array String := #[]
  while !pending.isEmpty do
    let next := pending.back!
    pending := pending.pop
    unless found.contains next do
      found := found.push next
      pending := pending ++ (← darwinLinks next)
  let named := libraryNames found
  for (name, path) in named do
    if let some (_, other) := named.find? fun (other, file) => other == name && file != path then
      throw <| IO.userError s!"Two different {name}: {path} and {other}"
  let changes := named.foldl (fun args (name, path) => args ++ #["-change", path, s!"@rpath/{name}"]) #[]
  for (name, path) in named do
    let target := output / "lib" / name
    copyRunnable path target
    checked "install_name_tool" (#["-id", s!"@rpath/{name}"] ++ changes ++ #[target.toString]) output
  for (program, _) in programs do
    checked "install_name_tool" (changes ++ #[program.toString]) output
    -- Run paths into the store go; the one beside the program comes.
    let commands := (← outputOf "otool" #["-l", program.toString]).splitOn "\n"
    for line in commands do
      match line.trimAscii.toString.splitOn " " with
      | "path" :: path :: _ => if path.startsWith "/nix/store/" then
          checked "install_name_tool" #["-delete_rpath", path, program.toString] output
      | _ => pure ()
    checked "install_name_tool" #["-add_rpath", "@executable_path/../lib", program.toString] output
    checked "strip" #[program.toString] output
  -- Every file changed lost its signature, which Apple silicon requires.
  for (name, _) in named do
    checked "codesign" #["--force", "--sign", "-", (output / "lib" / name).toString] output
  for (program, _) in programs do
    checked "codesign" #["--force", "--sign", "-", program.toString] output
  return named ++ (carried.map fun (name, source) => (name, source.toString)).toArray

/-- An archive's directory OUTPUT from PACKAGE, the Nix build's output; LABEL
    names the version, revision and system. -/
def bundle (package output : FilePath) (label : String) : IO Unit := do
  let source ← IO.currentDir
  -- Absolute: the tools below run in OUTPUT, where a relative path means another file.
  let package := if package.isAbsolute then package else source / package
  let output := if output.isAbsolute then output else source / output
  if ← output.pathExists then IO.FS.removeDirAll output
  copyTree (package / "share") (output / "share")
  let tools ← editTools (package / "bin/vellumory")
  let copied ← if System.Platform.isOSX then bundleDarwin package output tools else bundleLinux package output tools
  for license in ["LICENSE", "LICENSE-AGPL"] do
    IO.FS.writeBinFile (output / license) (← IO.FS.readBinFile (source / license))
  let lock ← IO.ofExcept (Lean.Json.parse (← IO.FS.readFile (source / "flake.lock")))
  let nixpkgs := (lock.getObjValD "nodes" |>.getObjValD "nixpkgs" |>.getObjValD "locked"
    |>.getObjValAs? String "rev").toOption.getD "(see flake.lock)"
  let worker := if System.Platform.isOSX then "bin/vellumory" else "bin/vellumory (libexec/vellumory, run by its loader)"
  IO.FS.writeFile (output / "README.txt") <| s!"Vellumory {label}, prebuilt.\n\n" ++
    s!"{worker}\n  the worker Emacs runs, and the command line tool\n" ++
    "share/emacs/site-lisp/vellumory\n  the Emacs Lisp package, its autoloads and the Info manual\n" ++
    "tools\n  qpdf and its fix-qdf, which carry out the edits\n" ++
    "lib\n  the libraries these were built with (THIRD-PARTY.txt)\n\n" ++
    "Try it, in this directory:\n\n" ++
    "  emacs -Q -L share/emacs/site-lisp/vellumory -l vellumory-autoloads \\\n" ++
    "        --eval '(vellumory-install)' some.pdf\n\n" ++
    "To keep using it, compile the Lisp once with your Emacs; it scrolls\n" ++
    "more smoothly then:\n\n" ++
    "  emacs -Q --batch -L share/emacs/site-lisp/vellumory \\\n" ++
    "        -f batch-byte-compile share/emacs/site-lisp/vellumory/*.el\n\n" ++
    "The Lisp finds the worker beside it.  With the Lisp installed another way\n" ++
    "(Doom, straight.el, package-vc), set vellumory-program to bin/vellumory here.\n" ++
    "Validation needs veraPDF and OCR ocrmypdf, found on PATH;\n" ++
    "M-x vellumory-doctor says what it finds.\n\n" ++
    (if System.Platform.isOSX then
      "macOS keeps a program downloaded by a browser from running until it is\n" ++
      "cleared (the archive is signed ad hoc, not notarized):\n\n" ++
      "  xattr -dr com.apple.quarantine .\n\n" else "") ++
    "https://github.com/cypl0x/vellumory\n"
  let lines := copied.map fun (name, path) => s!"{name}  {storePackage path}"
  IO.FS.writeFile (output / "THIRD-PARTY.txt") <|
    "The worker and the tools link these libraries as nixpkgs builds them, and the\n" ++
    "tools are its programs, their run paths into the Nix store removed " ++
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

/-- Org's ~code~ and =verbatim= as Markdown's: a mark that opens or closes a
    word, not one within it (the ~ of a home directory, an = between words). -/
def markdownCode (text : String) : String := Id.run do
  let chars := text.toList.toArray
  let mut out := ""
  for i in [0:chars.size] do
    let c := chars[i]!
    if c == '~' || c == '=' then
      let before := if i == 0 then ' ' else chars[i - 1]!
      let after := if i + 1 < chars.size then chars[i + 1]! else ' '
      let opens := (before.isWhitespace || before == '(' || before == '"') && !after.isWhitespace
      let closes := !before.isWhitespace && (after.isWhitespace || ".,;:)!?\"".contains after)
      out := out.push (if opens || closes then '`' else c)
    else out := out.push c
  return out

/-- What NEWS.org says of VERSION, as Markdown: a release's notes. A release
    without them is refused. -/
def releaseNotes (version : String) : IO String := do
  let sections := (← IO.FS.readFile "NEWS.org").splitOn "\n* "
  let some own := sections.find? fun s => s.startsWith s!"{version} " || s.startsWith s!"{version}\n"
    | throw <| IO.userError s!"NEWS.org has no section {version}"
  let body := "\n".intercalate ((own.splitOn "\n").drop 1)
  if body.trimAscii.isEmpty then throw <| IO.userError s!"NEWS.org says nothing of {version}"
  return (markdownCode body).trimAscii.toString ++ "\n"

/-- A new user's Emacs gets the archive in SOURCE (a directory), or the
    published one when that is `released`, and opens a document with its
    worker: tests/download.el. Its home is empty and its PATH the system's,
    with tar, xz and the core utilities (which NixOS has not in /usr/bin), so
    nothing else of this shell is found. -/
def archiveCheck (source : String) : IO Unit := do
  let cwd ← IO.currentDir
  let home := cwd / "target" / "archive-check"
  if ← home.pathExists then IO.FS.removeDirAll home
  IO.FS.createDirAll home
  let place (tool : String) : IO String := do
    let path := (← outputOf "which" #[tool]).trimAscii.toString
    return ((FilePath.mk path).parent.getD "/").toString
  let path := ":".intercalate [← place "tar", ← place "xz", ← place "readlink", "/usr/bin", "/bin"]
  let emacs := (← outputOf "which" #["emacs"]).trimAscii.toString
  checked "env" #["-i", s!"HOME={home}", s!"XDG_DATA_HOME={home}/data", s!"XDG_CACHE_HOME={home}/cache",
    s!"PATH={path}", "LANG=C.UTF-8", emacs, "-Q", "--batch", "-l", "tests/download.el",
    "tests/fixtures/one-page.pdf", source] cwd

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
    | ["notes"] =>
      -- dist/notes.md: the release's notes, from NEWS.org's section of this version.
      IO.FS.createDirAll "dist"
      IO.FS.writeFile "dist/notes.md" (← releaseNotes (← packageVersion))
    | ["archive-check", source] => archiveCheck source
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
