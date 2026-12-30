import Cli
import Vellumory.Pdf
import Vellumory.Geometry
import Vellumory.Worker
import Vellumory.Edit
import Vellumory.TextLayer
import Vellumory.Validate
import Vellumory.Features
import Vellumory.DocDiff
import Vellumory.Preflight

open Cli Vellumory

def checkPdf (p : Parsed) : IO UInt32 := do
  let report ← Edit.withUnpacked (p.positionalArg! "file" |>.as! String) (Pdf.checkWithQpdf ·)
  IO.print report.stdout
  IO.eprint report.stderr
  IO.eprintln "Evidence: external qpdf structural check; not a Lean proof of PDF conformance."
  return report.exitCode

def planClip (p : Parsed) : IO UInt32 := do
  let height := p.positionalArg! "height" |>.as! Nat
  let top := p.positionalArg! "top" |>.as! Nat
  let bottom := p.positionalArg! "bottom" |>.as! Nat
  if top > bottom then throw <| IO.userError "top must not exceed bottom"
  let band := clipBand height ⟨0, height⟩ ⟨top, bottom⟩
  IO.println <| Json.compress <| Json.mkObj
    [("start", toJson band.start), ("stop", toJson band.stop)]
  return 0

def checkCmd : Cmd := `[Cli|
  check VIA checkPdf;
  "Check PDF structure with qpdf. Preserve its exit codes and warnings."
  ARGS:
    file : String; "PDF file to inspect without modifying it."
]

def clipCmd : Cmd := `[Cli|
  clip VIA planClip;
  "Plan a clipped raster interval using the proved integer geometry."
  ARGS:
    height : Nat; "Page height in raster pixels."
    top : Nat; "Viewport top (inclusive)."
    bottom : Nat; "Viewport bottom (exclusive)."
]

def runWorker (_ : Parsed) : IO UInt32 := Worker.serve

def serveCmd : Cmd := `[Cli|
  serve VIA runWorker;
  "Serve the asynchronous Emacs PDF protocol over JSON lines on stdio."
]

/-- Print JSON on success; report errors as JSON on stderr with exit 1. -/
def jsonCommand (action : IO Json) : IO UInt32 := do
  try
    IO.println (← action).compress
    return 0
  catch e =>
    IO.eprintln (Json.mkObj [("error", .str e.toString)]).compress
    return 1

def fileArg (p : Parsed) : System.FilePath := p.positionalArg! "file" |>.as! String

/-- A flag's text, if it was given. -/
def flagText (p : Parsed) (name : String) : Option String := (p.flag? name).map (·.as! String)

/-- The document's password from standard input, if --password-stdin says so:
    a command line can be read by every user of the machine. -/
def passwordInput (p : Parsed) : IO String := do
  unless p.hasFlag "password-stdin" do return ""
  return (← (← IO.getStdin).readToEnd).dropEndWhile (· == '\n') |>.toString

/-- The document a command names, opened. -/
def openFile (p : Parsed) : IO Native.Document := do
  Native.openDocumentAs (← IO.FS.readBinFile (fileArg p)) (fileArg p).toString (← passwordInput p)

def runEdit (p : Parsed) : IO UInt32 := jsonCommand do
  -- "-": read the operation from standard input, so secrets never appear in argv.
  let text := p.positionalArg! "operation" |>.as! String
  let text ← if text == "-" then (← IO.getStdin).readToEnd else pure text
  let json ← IO.ofExcept (Json.parse text)
  let op ← IO.ofExcept (Edit.Operation.fromJson json)
  Edit.apply (← Edit.Store.default) (fileArg p) op ((json.getObjValAs? String "password").toOption.getD "")
    ((json.getObjValAs? String "state").toOption.getD "")

def editCmd : Cmd := `[Cli|
  edit VIA runEdit;
  "Apply a recorded, reversible edit. The file is replaced atomically; every state stays in the store."
  ARGS:
    file : String; "Document to edit."
    operation : String; "JSON operation, e.g. {\"op\":\"rotate\",\"pages\":[1],\"degrees\":90}, or - to read it from standard input. \"password\" in it opens a document that needs one; \"state\", a SHA-256 hash, refuses the edit if the document is another one by now."
]

/-- An array of options, not options of this program's own. -/
def runQpdfReport (p : Parsed) : IO UInt32 := jsonCommand do
  let options ← IO.ofExcept (Json.parse (p.positionalArg! "options" |>.as! String))
  let options ← IO.ofExcept (fromJson? options : Except String (Array String))
  Edit.qpdfReport (fileArg p).toString (← passwordInput p) options

def qpdfCmd : Cmd := `[Cli|
  qpdf VIA runQpdfReport;
  "What qpdf reports about a document, as JSON: its exit status and its text. The document stays as it is."
  FLAGS:
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Document."
    options : String; "JSON array of qpdf's reporting options, e.g. [\"--show-linearization\"]."
]

def runQpdfOptions (_ : Parsed) : IO UInt32 := jsonCommand Edit.qpdfOptions
def runCell (p : Parsed) : IO UInt32 := do
  let cell ← Native.cell (p.positionalArg! "terminal" |>.as! String)
  IO.println s!"{cell >>> 16} {cell &&& 0xffff}"
  return 0

def cellCmd : Cmd := `[Cli|
  cell VIA runCell;
  "Print the width and height in pixels of a cell of a terminal; 0 0 if it does not say."
  ARGS:
    terminal : String; "The terminal's device, as tty prints it"
]

def qpdfOptionsCmd : Cmd := `[Cli|
  "qpdf-options" VIA runQpdfOptions;
  "List qpdf's options as JSON, each with what it does, whether it reports, and whether an edit takes it."
]

def runUndo (p : Parsed) : IO UInt32 := jsonCommand do Edit.undo (← Edit.Store.default) (fileArg p)
def runRedo (p : Parsed) : IO UInt32 := jsonCommand do Edit.redo (← Edit.Store.default) (fileArg p)
def runHistory (p : Parsed) : IO UInt32 := jsonCommand do Edit.history (← Edit.Store.default) (fileArg p)
def runCheckout (p : Parsed) : IO UInt32 := jsonCommand do
  Edit.checkout (← Edit.Store.default) (fileArg p) (p.positionalArg! "state" |>.as! Nat)
def runSnapshot (p : Parsed) : IO UInt32 := jsonCommand do
  let path ← Edit.snapshot (← Edit.Store.default) (fileArg p) (p.positionalArg! "state" |>.as! Nat)
  return .mkObj [("path", .str path.toString)]

def undoCmd : Cmd := `[Cli|
  undo VIA runUndo; "Restore the state before the last edit (a stored snapshot)."
  ARGS:
    file : String; "Document."
]
def redoCmd : Cmd := `[Cli|
  redo VIA runRedo; "Return to the most recent state after the current one."
  ARGS:
    file : String; "Document."
]
def historyCmd : Cmd := `[Cli|
  history VIA runHistory; "Print the document's branching history as JSON."
  ARGS:
    file : String; "Document."
]
def checkoutCmd : Cmd := `[Cli|
  checkout VIA runCheckout; "Make any recorded state current; nothing is discarded."
  ARGS:
    file : String; "Document."
    state : Nat; "Index of the state in the history."
]
def snapshotCmd : Cmd := `[Cli|
  snapshot VIA runSnapshot; "Print the store path of a recorded state without changing the file."
  ARGS:
    file : String; "Document."
    state : Nat; "Index of the state in the history."
]

def runStore (_ : Parsed) : IO UInt32 := jsonCommand do Edit.report (← Edit.Store.default)
def runForget (p : Parsed) : IO UInt32 := jsonCommand do
  Edit.forget (← Edit.Store.default) (p.variableArgsAs! String)
def runRestore (p : Parsed) : IO UInt32 := jsonCommand do
  Edit.restore (← Edit.Store.default) (p.variableArgsAs! String)
def runPrune (p : Parsed) : IO UInt32 := jsonCommand do
  Edit.prune (← Edit.Store.default) (p.hasFlag "dry-run")

def storeCmd : Cmd := `[Cli|
  store VIA runStore; "Print what the store holds, per document, and what pruning would free, as JSON."
]
def forgetCmd : Cmd := `[Cli|
  forget VIA runForget; "Set whole histories aside. Their snapshots stay until the next prune; restore undoes it."
  ARGS:
    ...ids : String; "Ids of histories, as store prints them."
]
def restoreCmd : Cmd := `[Cli|
  restore VIA runRestore; "Put forgotten histories back."
  ARGS:
    ...ids : String; "Ids of forgotten histories, as store prints them."
]
def pruneCmd : Cmd := `[Cli|
  prune VIA runPrune; "Delete the forgotten histories and every snapshot no kept history names. Not undoable."
  FLAGS:
    n, "dry-run"; "Only say what would be deleted."
]

def runText (p : Parsed) : IO UInt32 := do
  let doc ← openFile p
  let count := (← Native.pageSizes doc).size
  for page in [0:count] do
    IO.print (← Native.pageText doc page.toUInt32)
    if page + 1 < count then IO.print "\x0c"
  return 0
def textCmd : Cmd := `[Cli|
  text VIA runText; "Print the text of every page; pages are separated by form feeds."
  FLAGS:
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Document."
]

def runInfo (p : Parsed) : IO UInt32 := do
  let doc ← openFile p
  -- With the number of signatures, as the worker's own `info` has it: a batch
  -- edit asks before it invalidates them.
  let info ← IO.ofExcept (Json.parse (← Native.info doc))
  IO.println (info.setObjVal! "signed" (toJson (← Native.signedCount doc).toNat)).compress
  return 0
def infoCmd : Cmd := `[Cli|
  info VIA runInfo; "Print format, structure, metadata, fonts, images and attachments as JSON."
  FLAGS:
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Document."
]

/-- One page as a raster, for a preview such as Org's: rendered once into the
    persistent cache under its content address (the document's hash, the
    page, the width, the engine), then found there; its path is printed. -/
def runRender (p : Parsed) : IO UInt32 := jsonCommand do
  let file := fileArg p
  let page := p.positionalArg! "page" |>.as! Nat
  let width := p.positionalArg! "width" |>.as! Nat
  if page == 0 then throw <| IO.userError "Pages count from 1"
  if width == 0 || width > 4096 then throw <| IO.userError "The width is 1 to 4096 pixels"
  let bytes ← IO.FS.readBinFile file
  let key ← Native.sha256
    s!"preview {← Native.version} {← Native.sha256 bytes} {Worker.documentKind file.toString} {page} {width}".toUTF8
  let dir := (← Worker.xdgDirectory "XDG_CACHE_HOME" ".cache") / "vellumory" / "rasters" / (key.take 2).toString
  let path := dir / (key ++ ".ppm")
  unless ← path.pathExists do
    let doc ← Native.openDocumentAs bytes file.toString ""
    let sizes ← Native.pageSizes doc
    let some (w, h) := sizes[page - 1]?
      | throw <| IO.userError s!"There is no page {page}: the document has {sizes.size}"
    let height := (h * width.toFloat / w).ceil.toUInt64.toUInt32
    Worker.privateDirectory dir
    let _ ← Native.renderTimed doc (← Native.Cookie.new) (page - 1).toUInt32 width.toUInt32 0 0
      width.toUInt32 height (file := some path)
  return Json.mkObj [("path", toJson path.toString), ("page", toJson page), ("width", toJson width)]
def renderCmd : Cmd := `[Cli|
  render VIA runRender; "Render one page WIDTH pixels wide into the cache and print its path as JSON."
  ARGS:
    file : String; "Document."
    page : Nat; "Page, counted from 1."
    width : Nat; "Width in pixels."
]

def runPreflight (p : Parsed) : IO UInt32 := do
  let doc ← openFile p
  let info ← IO.ofExcept (Json.parse (← Native.info doc))
  let findings := (← Preflight.check doc) ++ (← Preflight.linearization (fileArg p).toString info)
  IO.println (toJson findings).compress
  return 0
def preflightCmd : Cmd := `[Cli|
  preflight VIA runPreflight; "Check beyond veraPDF: broken links and contents, earlier versions inside, weak encryption, scripts, unembedded fonts, page boxes."
  FLAGS:
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Document."
]

def runDiff (p : Parsed) : IO UInt32 := jsonCommand do
  DocDiff.compare (p.positionalArg! "old" |>.as! String) (p.positionalArg! "new" |>.as! String) (← passwordInput p)
def diffCmd : Cmd := `[Cli|
  diff VIA runDiff; "Compare two versions: aligned pages, changed words with positions, structure."
  FLAGS:
    "password-stdin"; "Read the password that opens either version from standard input."
  ARGS:
    old : String; "Earlier version."
    new : String; "Later version."
]

def runSynctex (p : Parsed) : IO UInt32 := jsonCommand do
  let column := (p.flag? "column").map (·.as! Nat) |>.getD 0
  let boxes ← Native.synctexForward (fileArg p).toString (p.positionalArg! "source" |>.as! String)
    (p.positionalArg! "line" |>.as! Nat).toUInt32 column.toUInt32
  return .mkObj [("boxes", toJson boxes)]
def synctexCmd : Cmd := `[Cli|
  synctex VIA runSynctex; "Where a source line appears in the PDF (SyncTeX forward search)."
  FLAGS:
    c, column : Nat; "Source column (default 0: the whole line)."
  ARGS:
    file : String; "PDF next to its .synctex.gz."
    source : String; "TeX source file."
    line : Nat; "One-based source line."
]
def runSynctexBack (p : Parsed) : IO UInt32 := jsonCommand do
  let x := (p.positionalArg! "x" |>.as! String).toNat?.getD 0
  let y := (p.positionalArg! "y" |>.as! String).toNat?.getD 0
  let sources ← Native.synctexBackward (fileArg p).toString (p.positionalArg! "page" |>.as! Nat).toUInt32
    x.toFloat y.toFloat
  return .mkObj [("sources", toJson sources)]
def synctexBackCmd : Cmd := `[Cli|
  synctexback VIA runSynctexBack; "Which source produced a point on a page (SyncTeX backward search)."
  ARGS:
    file : String; "PDF next to its .synctex.gz."
    page : Nat; "One-based page."
    x : String; "Points from the left edge."
    y : String; "Points from the top edge."
]

def runQdf (p : Parsed) : IO UInt32 := jsonCommand do
  let bytes ← IO.FS.readBinFile (fileArg p)
  let hash ← Native.sha256 bytes
  let password ← passwordInput p
  let write := fun (target : String) => Edit.withUnpacked (fileArg p).toString fun file =>
    Edit.withPassword password fun access => Edit.runQpdf <|
      #[file, target, "--qdf", "--object-streams=disable", "--decode-level=generalized", "--static-id"] ++ access
  if let some output := flagText p "output" then
    write (Edit.pathArg output)
    return .mkObj [("path", .str output), ("hash", .str hash)]
  -- The cache keeps nothing readable of a document that needs a password.
  unless password.isEmpty do throw <| IO.userError "with a password, --output must name the file to write"
  let root ← Worker.xdgDirectory "XDG_CACHE_HOME" ".cache"
  let dir := root / "vellumory" / "qdf"
  let path := dir / (hash ++ ".qdf.pdf")
  if ← path.pathExists then Worker.cacheUsed path
  else
    -- The whole document, decoded: its owner's alone, as the document may be.
    Worker.privateDirectory (root / "vellumory")
    Worker.privateDirectory dir
    let temporary := dir / s!"{hash}.{← IO.rand 0 0x7fffffff}.pending"
    try
      write temporary.toString
      IO.FS.rename temporary path
    finally
      if ← temporary.pathExists then IO.FS.removeFile temporary
    try Worker.trimCache dir path catch _ => pure ()
  return .mkObj [("path", .str path.toString), ("hash", .str hash)]
def qdfCmd : Cmd := `[Cli|
  qdf VIA runQdf; "Write an editable QDF rendering (normalized, uncompressed) to the cache; print its path."
  FLAGS:
    output : String; "Write it to this file instead of the cache."
    "password-stdin"; "Read the password that opens the document from standard input; needs --output."
  ARGS:
    file : String; "Document."
]

def runValidate (p : Parsed) : IO UInt32 := jsonCommand do
  let flavour := (flagText p "flavour").getD "0"
  let password ← passwordInput p
  Edit.withUnpacked (fileArg p).toString
    (Validate.run · flavour (profile := flagText p "profile") (policy := flagText p "policy") (password := password)
      (passed := p.hasFlag "passed") (maxFailures := (p.flag? "max-failures").map (·.as! Nat))
      (defaultFlavour := flagText p "default-flavour") (logs := p.hasFlag "logs"))
def validateCmd : Cmd := `[Cli|
  validate VIA runValidate;
  "Validate PDF/A, PDF/UA or WTPDF conformance with veraPDF; print normalized JSON."
  FLAGS:
    f, flavour : String; "0 (detect from metadata), 1a 1b 2a 2b 2u 3a 3b 3u 4 4e 4f ua1 ua2 wt1r wt1a."
    profile : String; "A validation profile of your own (veraPDF's XML format), instead of a flavour."
    policy : String; "Rules of your own about the document, in Schematron (.sch) or XSLT (.xsl)."
    passed; "Report the rules the document keeps too, not only those it fails."
    logs; "Report what veraPDF's parser noted of the file too."
    "max-failures" : Nat; "Stop after this many failed checks; the counts are then of what was checked."
    "default-flavour" : String; "What to check a document against that claims no standard (veraPDF: 1b)."
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Document."
]

def runFeatures (p : Parsed) : IO UInt32 := jsonCommand do
  let only := ((flagText p "only").getD "").splitOn "," |>.filter (!·.isEmpty)
  let password ← passwordInput p
  Edit.withUnpacked (fileArg p).toString (Features.run · only password)
def featuresCmd : Cmd := `[Cli|
  features VIA runFeatures;
  "List what a document is made of with veraPDF: fonts, images, colour spaces, profiles, annotations and more, as JSON."
  FLAGS:
    only : String; "Kinds to list, separated by commas, such as font,imageXobject; without it, all."
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Document."
]

def runForm (p : Parsed) : IO UInt32 := jsonCommand do
  let doc ← openFile p
  return .mkObj [("fields", ← IO.ofExcept (Json.parse (← Native.formFields doc)))]
def formCmd : Cmd := `[Cli|
  form VIA runForm; "List form fields: name, type, value, choices; fill them with edit fill-form."
  FLAGS:
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Document."
]

def runSignatures (p : Parsed) : IO UInt32 := jsonCommand do
  let doc ← openFile p
  return .mkObj [("signatures", ← IO.ofExcept (Json.parse (← Native.signatures doc)))]
def signaturesCmd : Cmd := `[Cli|
  signatures VIA runSignatures; "Verify digital signatures: integrity of the signed bytes, trust of the signer."
  FLAGS:
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Document."
]

def runAnnotations (p : Parsed) : IO UInt32 := jsonCommand do
  let doc ← openFile p
  let mut pages : Array Json := #[]
  for page in [0:(← Native.pageSizes doc).size] do
    let list ← IO.ofExcept (Json.parse (← Native.annotations doc page.toUInt32))
    for annotation in (match list with | .arr a => a | _ => #[]) do
      pages := pages.push (annotation.setObjVal! "page" (Vellumory.toJson (page + 1)))
  return .mkObj [("annotations", .arr pages)]
def annotationsCmd : Cmd := `[Cli|
  annotations VIA runAnnotations; "List annotations (not links or form fields) with their pages, as JSON."
  FLAGS:
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Document."
]

def runBatchValidate (p : Parsed) : IO UInt32 := jsonCommand do
  let flavour := (flagText p "flavour").getD "0"
  let files := p.variableArgsAs! String
  return .mkObj [("results", .arr (← Validate.runMany files flavour
    (profile := flagText p "profile") (policy := flagText p "policy")
    (maxFailures := (p.flag? "max-failures").map (·.as! Nat)) (defaultFlavour := flagText p "default-flavour")))]
def batchValidateCmd : Cmd := `[Cli|
  "batch-validate" VIA runBatchValidate;
  "Validate many documents in one veraPDF run; print one normalized result per file."
  FLAGS:
    f, flavour : String; "As for validate; 0 detects each file's claim."
    profile : String; "As for validate."
    policy : String; "As for validate."
    "max-failures" : Nat; "As for validate, for each file."
    "default-flavour" : String; "As for validate."
  ARGS:
    ...files : String; "Documents."
]

def runExtract (p : Parsed) : IO UInt32 := jsonCommand do
  let output := p.positionalArg! "output" |>.as! String
  let password ← passwordInput p
  Edit.writeNew (← Edit.Store.default) output (p.hasFlag "overwrite") "replaced by extracted pages" fun new =>
    Edit.withUnpacked (fileArg p).toString fun file =>
      Edit.runQpdfLike file password #[Edit.pathArg file, "--pages", "--file=.",
        s!"--range={p.positionalArg! "pages" |>.as! String}", "--", new]
  return .mkObj [("output", .str output)]
def extractCmd : Cmd := `[Cli|
  extract VIA runExtract; "Write selected pages to a new document, keeping outlines, tags and encryption."
  FLAGS:
    overwrite; "Replace OUTPUT if it exists; a PDF keeps its former state in its history."
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Source document (unchanged)."
    pages : String; "qpdf page range, e.g. 1-3,7,r1 or 1-z:odd."
    output : String; "New document."
]

def runSplit (p : Parsed) : IO UInt32 := jsonCommand do
  let every := p.positionalArg! "every" |>.as! Nat
  let output := p.positionalArg! "pattern" |>.as! String
  let password ← passwordInput p
  let pattern := System.FilePath.mk output
  let directory := pattern.parent.getD "."
  let some name := pattern.fileName | throw <| IO.userError "no name to give the parts"
  if (directory.toString.splitOn "%d").length > 1 then throw <| IO.userError "%d belongs in the name, not in the directory"
  -- Written aside first: which names qpdf gives is known afterwards.
  let aside := directory / s!".vellumory-{← Edit.nonce}"
  IO.FS.createDir aside
  try
    Edit.withUnpacked (fileArg p).toString fun file =>
      Edit.runQpdfLike file password #[s!"--split-pages={max 1 every}", Edit.pathArg file,
        Edit.pathArg (aside / name).toString]
    let names := ((← aside.readDir).map (·.fileName)).qsort (· < ·)
    let there ← names.filterM fun (part : String) => (directory / part).pathExists
    if !there.isEmpty && !p.hasFlag "overwrite" then
      throw <| IO.userError s!"{", ".intercalate (there.toList.take 3)}{if there.size > 3 then "…" else ""} \
        {if there.size == 1 then "exists" else "exist"} already (--overwrite replaces it)"
    let store ← Edit.Store.default
    for part in names do
      Edit.writeNew store (directory / part) (p.hasFlag "overwrite") "replaced by a part of a split document" fun new =>
        IO.FS.rename (aside / part) new
    return .mkObj [("pattern", .str output), ("files", toJson (names.map fun (part : String) => (directory / part).toString))]
  finally
    IO.FS.removeDirAll aside
def splitCmd : Cmd := `[Cli|
  split VIA runSplit; "Split into documents of N pages; %d in the pattern becomes the page range."
  FLAGS:
    overwrite; "Replace parts that exist; a PDF keeps its former state in its history."
    "password-stdin"; "Read the password that opens the document from standard input."
  ARGS:
    file : String; "Source document (unchanged)."
    every : Nat; "Pages per output document."
    pattern : String; "Output name, e.g. out/part-%d.pdf."
]

def runMerge (p : Parsed) : IO UInt32 := jsonCommand do
  let output := p.positionalArg! "output" |>.as! String
  let inputs := p.variableArgsAs! String
  if inputs.isEmpty then throw <| IO.userError "no input documents"
  -- --file=: a name such as 2-3 given positionally would be a page range.
  Edit.writeNew (← Edit.Store.default) output (p.hasFlag "overwrite") "replaced by a merged document" fun new =>
    Edit.withAllUnpacked inputs.toList fun files => do
      let files := files.toArray
      Edit.runQpdfLike files[0]! "" (#[Edit.pathArg files[0]!, "--pages", "--file=."] ++
        (files.extract 1 files.size).map ("--file=" ++ ·) ++ #["--", new])
  return .mkObj [("output", .str output), ("inputs", toJson inputs)]
/-- The text of a DjVu file for its conversion: ddjvu writes images only. -/
def runTextLayer (p : Parsed) : IO UInt32 := jsonCommand do
  let pages ← TextLayer.apply (p.positionalArg! "source" |>.as! String) (fileArg p)
  return .mkObj [("pages", toJson pages)]
/-- Lines {"done":…,"pages":…} while it runs, then the result. -/
def runDjvu (p : Parsed) : IO UInt32 := jsonCommand do
  let stdout ← IO.getStdout
  let (pages, text) ← TextLayer.convert (p.positionalArg! "source" |>.as! String) (fileArg p) fun done pages => do
    stdout.putStrLn (Json.mkObj [("done", toJson done), ("pages", toJson pages)]).compress
    stdout.flush
  return .mkObj [("pages", toJson pages), ("text", toJson text)]
def djvuCmd : Cmd := `[Cli|
  djvu VIA runDjvu;
  "Convert a DjVu file to PDF with its text, on several cores at once (needs DjVuLibre and qpdf)."
  ARGS:
    source : String; "The DjVu file."
    file : String; "The PDF to write."
]
def textLayerCmd : Cmd := `[Cli|
  "text-layer" VIA runTextLayer;
  "Give a PDF converted from a DjVu file that file's text, invisibly, for search and selection."
  ARGS:
    source : String; "The DjVu file."
    file : String; "Its conversion, changed in place."
]

def mergeCmd : Cmd := `[Cli|
  merge VIA runMerge; "Concatenate documents; document-level data comes from the first."
  FLAGS:
    overwrite; "Replace OUTPUT if it exists, also if it is one of the documents; a PDF keeps its former state in its history."
  ARGS:
    output : String; "New document."
    ...inputs : String; "Documents to concatenate, in order."
]

/-- Compose a virtual document (pdf-tools' .vpdf): parts read as JSON from
    standard input, [{"file", "first", "last", "region"}] (pages one-based, last 0
    the last page, region left top right bottom as fractions), into the cache under
    a key of the parts and every source's content, so an unchanged composition is
    reused and a changed source composes anew. Prints the path and each part's
    place in it. -/
def runCompose (_ : Parsed) : IO UInt32 := jsonCommand do
  let parts ← match ← IO.ofExcept (Json.parse (← (← IO.getStdin).readToEnd)) with
    | .arr parts => pure parts
    | _ => throw <| IO.userError "the parts are a JSON array"
  if parts.isEmpty then throw <| IO.userError "no pages to compose"
  let named ← parts.mapM fun part => do IO.ofExcept (part.getObjValAs? String "file")
  let paths ← named.mapM fun (name : String) => do
    try return (← IO.FS.realPath name).toString catch _ => throw <| IO.userError s!"{name} cannot be read"
  let unique := paths.toList.eraseDups
  Edit.withAllUnpacked unique fun plains => do
  let plain := Std.HashMap.ofList (unique.zip plains)
  let mut files : Array String := #[]
  let mut numbers : Array Float := #[]
  let mut key := "vellumory-virtual-1\n"
  let mut known : Std.HashMap String (String × Nat) := {}
  let mut placed : Array Json := #[]
  let mut start := 0
  for part in parts, file in paths, name in named do
    unless known.contains file do
      let bytes ← IO.FS.readBinFile (plain.getD file file)
      let count ← try pure (← Native.pageSizes (← Native.openDocument bytes "")).size
        catch e => throw <| IO.userError s!"{name} cannot be read: {e}"
      known := known.insert file (← Native.sha256 bytes, count)
    let (digest, count) := known.getD file ("", 0)
    let first := (part.getObjValAs? Nat "first").toOption.getD 1
    let last := match (part.getObjValAs? Nat "last").toOption.getD 0 with | 0 => count | n => n
    unless 1 ≤ first && first ≤ last && last ≤ count do
      throw <| IO.userError s!"pages {first}–{last} are not within the {count} of {name}"
    let region := (part.getObjValAs? (Array Float) "region").toOption.getD #[-1, 0, 0, 0]
    unless region.size == 4 do throw <| IO.userError "a region is four fractions: left top right bottom"
    files := files.push (plain.getD file file)
    numbers := numbers ++ #[first.toFloat, last.toFloat] ++ region
    key := key ++ s!"{digest} {first} {last} {region}\n"
    placed := placed.push (.mkObj [("file", .str file), ("first", toJson first), ("last", toJson last),
      ("start", toJson start)])
    start := start + (last - first + 1)
  let dir := (← Worker.xdgDirectory "XDG_CACHE_HOME" ".cache") / "vellumory" / "virtual"
  Worker.privateDirectory dir
  let out := dir / s!"{← Native.sha256 key.toUTF8}.pdf"
  let cached ← out.pathExists
  if cached then Worker.cacheUsed out
  else
    let _ ← Native.compose files ⟨numbers⟩ out.toString
    try Worker.trimCache dir out catch _ => pure ()
  return .mkObj [("path", .str out.toString), ("pages", toJson start), ("cached", .bool cached),
    ("parts", .arr placed)]
def composeCmd : Cmd := `[Cli|
  compose VIA runCompose; "Compose pages of several documents into one, cached (pdf-tools' virtual PDFs)."
]

def rootCmd : Cmd := `[Cli|
  vellumory NOOP; ["0.1.9"]
  "Lean PDF tooling. Native shell DSL, generated CLI, explicit proof boundaries."
  SUBCOMMANDS:
    checkCmd;
    clipCmd;
    serveCmd;
    editCmd;
    undoCmd;
    redoCmd;
    historyCmd;
    checkoutCmd;
    snapshotCmd;
    storeCmd;
    forgetCmd;
    restoreCmd;
    pruneCmd;
    textCmd;
    infoCmd;
    renderCmd;
    preflightCmd;
    qpdfCmd;
    qpdfOptionsCmd;
    cellCmd;
    validateCmd;
    batchValidateCmd;
    featuresCmd;
    annotationsCmd;
    signaturesCmd;
    formCmd;
    qdfCmd;
    diffCmd;
    synctexCmd;
    synctexBackCmd;
    extractCmd;
    splitCmd;
    mergeCmd;
    djvuCmd;
    textLayerCmd;
    composeCmd
]

def main (args : List String) : IO UInt32 := do
  try
    return ← rootCmd.validate (if args.isEmpty then ["--help"] else args)
  catch e =>
    IO.eprintln s!"vellumory: {e}"
    return (1 : UInt32)
