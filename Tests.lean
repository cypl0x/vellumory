import Vellumory.Pdf
import Vellumory.Geometry
import Vellumory.Native
import Vellumory.Worker
import Vellumory.Fixtures
import Vellumory.Scheduler
import Vellumory.Edit
import Vellumory.TextLayer
import Vellumory.Validate
import Vellumory.Features
import Vellumory.DocDiff
import Vellumory.Metadata
import Vellumory.Preflight

open Vellumory

def ensure (condition : Bool) (message : String) : IO Unit :=
  unless condition do throw <| IO.userError message

/-- Like `IO.FS.withTempDir`, but removing the directory never replaces the
    body's own error: when a test fails with a worker still running, the worker
    deletes its strips while the directory is removed (macOS CI saw that ENOENT
    instead of the failure). One retry after a pause, then the directory stays. -/
def withScratchDir (body : System.FilePath → IO α) : IO α := do
  let dir ← IO.FS.createTempDir
  try body dir
  finally
    try IO.FS.removeDirAll dir
    catch _ =>
      IO.sleep 300
      try IO.FS.removeDirAll dir catch _ => pure ()

/-- Pixel bytes of a binary PPM (after the third header newline). -/
def ppmPixels (ppm : ByteArray) : ByteArray := Id.run do
  let mut lines := 0
  let mut i := 0
  while lines < 3 && i < ppm.size do
    if ppm[i]! == 10 then lines := lines + 1
    i := i + 1
  return ppm.extract i ppm.size

def testJson : IO Unit := do
  let parse (s : String) := (Json.parse s).toOption
  ensure (parse "{\"a\":[1,2.5,-3e2,true,false,null,\"x\"]}" == some (Json.mkObj [("a", .arr #[.num 1,
    .num 2.5, .num (-300), .bool true, .bool false, .null, .str "x"])])) "basic document"
  ensure (parse " \n\t[ ]\r " == some (.arr #[])) "whitespace and empty array"
  ensure (parse "\"\\u00e9\\ud83d\\ude00\\n\\\"\\\\\\/\"" == some (.str "é😀\n\"\\/"))
    "escapes and surrogate pairs"
  for bad in ["", "[1,]", "{\"a\" 1}", "01x", "1.", "1e", "-", "\"\\ud800\"", "\"\\udc00\"", "[1] 2",
      "nul", "\"a\nb\"", "{\"a\":1,}", String.join (List.replicate 600 "["), "\"\\x\""] do
    ensure (parse bad).isNone s!"accepted invalid JSON: {bad.take 20}"
  ensure ((parse "{\"k\":1,\"k\":2}").bind (fun j => (j.getObjValAs? Nat "k").toOption) == some 2)
    "duplicate keys: last wins"
  ensure ((Json.str "a\"b\\c\n\x01λ").compress == "\"a\\\"b\\\\c\\n\\u0001λ\"") "string escaping"
  ensure ((Json.num (0.0 / 0.0)).compress == "null") "non-finite numbers"
  ensure ((toJson (9007199254740991 : Nat)).compress == "9007199254740991") "exact 2^53-1"
  ensure ((toJson (595.275574 : Float)).compress == "595.275574") "fractional precision"
  -- Long runs of digits: read in time linear in their length, their value kept.
  let long := String.ofList (List.replicate 2000000 '3')
  ensure (parse s!"0.{long}" == some (.num (1.0 / 3.0))) "a fraction of two million digits is a third"
  ensure (parse s!"1.5{String.ofList (List.replicate 1000 '0')}e2" == some (.num 150)) "trailing zeros and an exponent"
  ensure ((parse long).isNone && (parse s!"1e{long}").isNone) "an integer or exponent of two million digits is refused"
  ensure (parse s!"1{String.ofList (List.replicate 300 '0')}" == some (.num 1e300)) "a 301-digit integer in range"
  ensure ((fromJson? (.num 2.5) : Except String Nat).toOption.isNone) "fractional is not Nat"
  ensure ((fromJson? (.num (-1)) : Except String Nat).toOption.isNone) "negative is not Nat"
  ensure (((Json.mkObj [("a", .null)]).getObjValAs? (Option Nat) "b").toOption == some none)
    "missing optional field"
  -- Round trips: printing then parsing yields the same value.
  let samples : List Json := [.null, .bool true, .num 0, .num (-17), .num 123456789,
    .str "", .str "tab\tquote\"λ😀", .arr #[.arr #[], .mkObj []],
    .mkObj [("x", .num 1.5), ("nested", .mkObj [("y", .arr #[.str "z", .null])])]]
  for sample in samples do
    ensure (parse sample.compress == some sample) s!"round trip: {sample.compress}"
    ensure (!sample.compress.contains '\n') "compact rendering contains a newline"
  IO.println "PASS JSON grammar, escapes, numbers, limits and round trips"

/-- A gzip-compressed document is edited packed: valid gzip each time, its own
    bytes back on undo, and a damaged one refused and left alone. -/
def testEditPacked : IO Unit := do
  withScratchDir fun dir => do
    let store : Edit.Store := { root := dir / "store" }
    let file := dir / "doc.pdf.gz"
    let plain := Fixtures.reader.toUTF8
    let original ← Native.gzip plain
    ensure (Native.isGzip original && !Native.isGzip plain) "gzip recognized"
    ensure ((← Native.gunzip original) == plain) "gzip round trip"
    ensure ((← Native.gunzip (← Native.gzip .empty)).isEmpty) "gzip of nothing"
    IO.FS.writeBinFile file original
    let _ ← Edit.apply store file (.select #[2])
    let edited ← IO.FS.readBinFile file
    let sizes ← Native.pageSizes (← Native.openDocument (← Native.gunzip edited) "")
    ensure (sizes.size == 1) "the edit reached the packed document"
    let _ ← Edit.undo store file
    ensure ((← IO.FS.readBinFile file) == original) "undo gives the packed bytes back"
    let _ ← Edit.redo store file
    ensure ((← IO.FS.readBinFile file) == edited) "redo too"
    ensure (← (dir / "store" / "tmp").readDir).isEmpty "no unpacked copy stays"
    -- Cut short, and with a changed sum.
    for bad in #[original.extract 0 (original.size - 30), original.set! (original.size - 6) 0x55] do
      IO.FS.writeBinFile file bad
      let refused ← try let _ ← Edit.apply store file (.select #[2]); pure false catch _ => pure true
      ensure (refused && (← IO.FS.readBinFile file) == bad) "a damaged gzip file is refused and left alone"
    let refused ← try Edit.withUnpacked file.toString (fun _ => pure ()); pure false catch _ => pure true
    ensure refused "nor is it unpacked for a tool"
    IO.FS.writeBinFile file original
    let seen ← Edit.withUnpacked file.toString fun path => do
      ensure ((← IO.FS.readBinFile path) == plain) "a tool reads the unpacked document"
      return path
    ensure (!(← System.FilePath.pathExists seen) && seen.endsWith "doc.pdf") "and its copy is gone afterwards"
  IO.println "PASS gzip-compressed documents: edit, undo, redo, damaged files, copies for tools"

def testEdit : IO Unit := do
  withScratchDir fun dir => do
    let store : Edit.Store := { root := dir / "store" }
    let file := dir / "doc.pdf"
    let original := Fixtures.reader.toUTF8
    IO.FS.writeBinFile file original
    Native.setFileMode file.toString 0o640
    let pages (path : System.FilePath) : IO Nat := do
      return (← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile path) "")).size
    let headOf (j : Json) := (j.getObjValAs? Nat "head").toOption.getD 999
    let rotated ← Edit.apply store file (.rotate #[1] 90)
    ensure (headOf rotated == 1 && (← pages file) == 3) "rotate recorded"
    let sizes ← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile file) "")
    ensure (sizes[0]! == (792.0, 612.0)) "page 1 rotated to landscape"
    let selected ← Edit.apply store file (.select #[3, 1])
    ensure (headOf selected == 2 && (← pages file) == 2) "select recorded"
    ensure ((← Native.fileMode file.toString) == 0o640) "atomic replacement keeps permissions"
    ensure ((← Native.fileMode (store.historyFile (← Edit.historyKey file)).toString) == 0o600)
      "the store's own files are their owner's"
    ensure (← Native.copyOwner file.toString (store.historyFile (← Edit.historyKey file)).toString)
      "a file of the same owner and group has the owner copied"
    Native.syncPath file.toString
    Native.syncPath (file.parent.getD ".").toString
    ensure (← (do Native.syncPath (file.toString ++ ".absent"); pure false) <|> pure true)
      "a file that is not there is not said to be on the disk"
    ensure (Edit.pathArg "-n.pdf" == "./-n.pdf" && Edit.pathArg "n.pdf" == "n.pdf" && Edit.pathArg "/a/-n.pdf" == "/a/-n.pdf")
      "a relative name beginning with a hyphen is no option"
    -- Undo and redo move between exact stored states.
    let edited ← IO.FS.readBinFile file
    let _ ← Edit.undo store file
    ensure ((← pages file) == 3) "undo restores three pages"
    let _ ← Edit.redo store file
    ensure ((← IO.FS.readBinFile file) == edited) "redo restores identical bytes"
    -- Invalid edits leave everything untouched.
    let rejected ← try let _ ← Edit.apply store file (.select #[9]); pure false catch _ => pure true
    ensure (rejected && (← IO.FS.readBinFile file) == edited) "invalid edit rejected without change"
    let rejected ← try let _ ← Edit.apply store file (.rotate #[1] 45); pure false catch _ => pure true
    ensure rejected "non-right-angle rotation rejected"
    -- An external change becomes its own state before anything else happens.
    IO.FS.writeBinFile file (Fixtures.reader false).toUTF8
    let h ← Edit.history store file
    let nodes : Array Json := (h.getObjValAs? (Array Json) "nodes").toOption.getD #[]
    ensure (nodes.size == 4 && ((nodes[3]!.getObjVal? "operation").toOption.bind
      (fun o => (o.getObjValAs? String "op").toOption)) == some "external") "external change recorded"
    let _ ← Edit.undo store file
    ensure ((← IO.FS.readBinFile file) == edited) "undo of an external change"
    -- Branching: a new edit after undo keeps the other branch reachable.
    let _ ← Edit.apply store file (.select #[2])
    let _ ← Edit.checkout store file 0
    ensure ((← IO.FS.readBinFile file) == original) "checkout of the first state is byte-identical"
    let _ ← Edit.checkout store file 3
    ensure ((← IO.FS.readBinFile file) == (Fixtures.reader false).toUTF8) "checkout of the external branch"
    -- Applying an edit twice to identical input is deterministic: same object.
    let _ ← Edit.checkout store file 0
    let again ← Edit.apply store file (.rotate #[1] 90)
    ensure ((again.getObjVal? "node" >>= (·.getObjValAs? String "hash")).toOption ==
      (rotated.getObjVal? "node" >>= (·.getObjValAs? String "hash")).toOption) "deterministic edits"
    -- Lossless compression keeps every rendered pixel.
    let _ ← Edit.checkout store file 0
    let before ← Native.openDocument (← IO.FS.readBinFile file) ""
    let _ ← Edit.apply store file .compress
    let after ← Native.openDocument (← IO.FS.readBinFile file) ""
    for page in [0:3] do
      ensure ((← Native.render before page.toUInt32 300 0 100) == (← Native.render after page.toUInt32 300 0 100))
        s!"compression changed page {page + 1}"
    -- Zopfli's is smaller again and as lossless; a qpdf without it says so.
    let usual := (← IO.FS.readBinFile file).size
    let _ ← Edit.checkout store file 0
    let zopfli ← IO.Process.output { cmd := (← Shell.locate Tools.qpdf), args := #["--zopfli"] }
    if zopfli.exitCode == 0 then
      let _ ← Edit.apply store file .compressMore
      let small ← IO.FS.readBinFile file
      ensure (small.size < usual) s!"Zopfli: {small.size} bytes, usual {usual}"
      let after ← Native.openDocument small ""
      for page in [0:3] do
        ensure ((← Native.render before page.toUInt32 300 0 100) == (← Native.render after page.toUInt32 300 0 100))
          s!"Zopfli changed page {page + 1}"
    else
      let said ← try let _ ← Edit.apply store file .compressMore; pure "" catch e => pure (toString e)
      ensure ((said.splitOn "zopfli support is not enabled").length == 2) s!"a qpdf without Zopfli: {said}"
    -- Tampered snapshots are detected on restore, not silently written.
    let some hist := ← Edit.loadHistory store (← IO.FS.realPath file) | throw (IO.userError "no history")
    let victim := store.object hist.nodes[0]!.hash
    IO.FS.writeBinFile victim "tampered".toUTF8
    let caught ← try let _ ← Edit.checkout store file 0; pure false catch _ => pure true
    ensure caught "corrupt snapshot accepted"
    -- Malformed histories are rejected rather than trusted.
    let cyclic := "{\"path\":\"x\",\"head\":0,\"nodes\":[{\"hash\":\"a\",\"parent\":0,\"time\":0,\"label\":\"\"}]}"
    ensure ((Json.parse cyclic >>= History.fromJson).toOption.isNone) "cyclic history accepted"
    ensure (History.pagesText 1 == "1 page" && History.pagesText 3 == "3 pages") "page count label"
    ensure ((History.start "a.pdf" "h" 0 1).nodes[0]!.label == "opened (1 page)") "label of a one-page document"
  IO.println "PASS reversible edits, branching history, external changes, determinism, lossless compression, integrity"

/-- What ACTION is refused with; empty if it is not. -/
def refusalOf (action : IO α) : IO String := do
  try discard action; return "" catch e => return toString e

/-- New documents never replace one unasked, and one replaced can be had back;
    a version another program wrote during an edit stays the file. -/
def testEditKeepsWhatIsThere : IO Unit := do
  let app := ((← IO.appPath).parent.get! / "vellumory").toString
  withScratchDir fun dir => do
    let store : Edit.Store := { root := dir / "store" }
    let run (args : Array String) := Shell.run <| Shell.withEnv "VELLUMORY_STORE" store.root.toString <|
      Shell.inDirectory dir <| Shell.capture { program := app, args }
    let pages (name : String) : IO Nat := do
      return (← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile (dir / name)) "")).size
    let says (text part : String) := (text.splitOn part).length > 1
    IO.FS.writeFile (dir / "a.pdf") Fixtures.reader
    IO.FS.writeFile (dir / "b.pdf") Fixtures.reader
    let b ← IO.FS.readBinFile (dir / "b.pdf")
    let _ ← IO.Process.output { cmd := "ln", args := #["-s", "b.pdf", (dir / "link.pdf").toString] }
    -- Merged into one of its inputs, by its name or a link to it.
    for output in #["b.pdf", "link.pdf"] do
      let refused ← run #["merge", output, "a.pdf", "b.pdf"]
      ensure (refused.exitCode != 0 && says refused.stderr "exists already") s!"merge into {output}: {refused.stderr}"
      ensure ((← IO.FS.readBinFile (dir / "b.pdf")) == b) "a refused merge changes nothing"
    let merged ← run #["merge", "--overwrite", "link.pdf", "a.pdf", "b.pdf"]
    ensure (merged.exitCode == 0 && (← pages "b.pdf") == 6) s!"merged over an input: {merged.stderr}"
    ensure ((← (dir / "link.pdf").symlinkMetadata).type == .symlink) "the link stays one"
    discard <| Edit.undo store (dir / "b.pdf")
    ensure ((← IO.FS.readBinFile (dir / "b.pdf")) == b) "what was replaced comes back"
    -- Extracted and split pages.
    let refused ← run #["extract", "a.pdf", "1", "b.pdf"]
    ensure (refused.exitCode != 0 && (← IO.FS.readBinFile (dir / "b.pdf")) == b) "extract over a file"
    IO.FS.writeFile (dir / "p-2.pdf") "mine"
    let refused ← run #["split", "a.pdf", "1", "p-%d.pdf"]
    ensure (refused.exitCode != 0 && says refused.stderr "p-2.pdf") s!"split over a file: {refused.stderr}"
    ensure (!(← (dir / "p-1.pdf").pathExists) && (← IO.FS.readFile (dir / "p-2.pdf")) == "mine")
      "a refused split writes no part"
    let split ← run #["split", "--overwrite", "a.pdf", "1", "p-%d.pdf"]
    ensure (split.exitCode == 0 && (← pages "p-1.pdf") == 1 && (← pages "p-2.pdf") == 1) s!"split: {split.stderr}"
    let left := (← dir.readDir).filter (·.fileName.startsWith ".vellumory")
    ensure left.isEmpty s!"nothing is left beside the documents: {left.map (·.fileName)}"
    -- Another program's version, written between the check and the replacement.
    let file := dir / "a.pdf"
    discard <| Edit.apply store file (.rotate #[1] 90)
    let some h := ← Edit.loadHistory store (← IO.FS.realPath file) | throw (IO.userError "no history")
    IO.FS.writeFile file "theirs"
    let some next := h.undo | throw (IO.userError "nothing to undo")
    let refused ← refusalOf <| Edit.advance store (← IO.FS.realPath file) h next Fixtures.reader.toUTF8
    ensure (says refused "changed while") s!"a change meanwhile is noticed: {refused}"
    ensure ((← IO.FS.readFile file) == "theirs") "and is still the file"
    let some now := ← Edit.loadHistory store (← IO.FS.realPath file) | throw (IO.userError "no history")
    ensure (now.head == h.head) "the history says so too"
    -- Where names cannot be exchanged the file is looked at just before.
    IO.FS.writeFile file "ours"
    let hash ← Native.sha256 "ours".toUTF8
    Edit.atomicWrite file "new".toUTF8 (some hash)
    ensure ((← IO.FS.readFile file) == "new") "what is expected is replaced"
    -- A read-only file stays, a very long name does not matter.
    IO.FS.writeFile file Fixtures.reader
    Native.setFileMode file.toString 0o444
    if !(← Native.writable file.toString) then
      ensure (says (← refusalOf <| Edit.apply store file (.rotate #[1] 90)) "read-only") "a read-only file is not edited"
    let long := dir / (String.ofList (List.replicate 240 'n') ++ ".pdf")
    IO.FS.writeFile long Fixtures.reader
    discard <| Edit.apply store long (.rotate #[1] 90)
  IO.println "PASS new documents replace none unasked, a replaced one is in its history, another program's version is kept"

/-- An annotation is named by its object number, which qpdf's decrypted copy
    and every edit give anew. -/
def testEditAnnotationNumbers : IO Unit := do
  withScratchDir fun dir => do
    let note (name : String) (x : Nat) :=
      s!"<< /Type /Annot /Subtype /Text /Rect [{x} 100 {x + 20} 120] /Contents ({name}) >>"
    let page (annotations : String) := s!"<< /Type /Page /Parent 2 0 R /MediaBox [0 0 600 800] /Annots [{annotations}] >>"
    let tree := #["<< /Type /Catalog /Pages 2 0 R >>", "<< /Type /Pages /Kids [3 0 R] /Count 1 >>"]
    let original := dir / "original.pdf"
    let copy := dir / "copy.pdf"
    -- The same three notes, their objects in another order.
    IO.FS.writeFile original <| Fixtures.document <| tree ++
      #[page "4 0 R 5 0 R 6 0 R", note "one" 10, note "two" 40, note "three" 70]
    IO.FS.writeFile copy <| Fixtures.document <| tree ++
      #[page "6 0 R 4 0 R 5 0 R", note "two" 40, note "three" 70, note "one" 10]
    let op ← (Edit.Operation.annotationDelete 1 4).onCopy original.toString "" copy.toString
    ensure (op matches .annotationDelete 1 6) "the first note is object 6 of the copy"
    let op ← (Edit.Operation.annotationMove 1 6 1 1 0).onCopy original.toString "" copy.toString
    ensure (op matches .annotationMove 1 5 ..) "the third is object 5"
    ensure ((← refusalOf <| (Edit.Operation.annotationDelete 1 9).onCopy original.toString "" copy.toString) != "")
      "one that is not there is no other"
    -- An edit made for a document that is another one by now.
    let store : Edit.Store := { root := dir / "store" }
    let state ← Native.sha256 (← IO.FS.readBinFile original)
    discard <| Edit.apply store original (.annotationDelete 1 4) "" state
    let now ← IO.FS.readBinFile original
    let refused ← refusalOf <| Edit.apply store original (.annotationDelete 1 5) "" state
    ensure ((refused.splitOn "has changed").length == 2 && (← IO.FS.readBinFile original) == now)
      s!"an edit for a former state is refused: {refused}"
  IO.println "PASS annotations are found in decrypted copies, and edits for a former state refused"

/-- Secrets go with the program that holds them; what a repair of a damaged
    document loses is said; fields that were not edited stay whole. -/
def testEditSecretsAndDamage : IO Unit := do
  withScratchDir fun dir => do
    let secret := dir / "secret"
    for signal in #["-TERM", "-INT"] do
      let child ← IO.Process.spawn {
        cmd := (← IO.appPath).toString, args := #["--hold-secret", secret.toString], stdout := .piped, setsid := true }
      ensure ((← child.stdout.getLine) == "ready\n" && (← secret.pathExists)) "the secret is there"
      let _ ← IO.Process.output { cmd := "kill", args := #[signal, toString child.pid] }
      ensure ((← child.wait) != 0) "a signal ends the program"
      ensure (!(← secret.pathExists)) s!"{signal} leaves no secret"
    -- A directory with a password for another program, as a validation has.
    let child ← IO.Process.spawn {
      cmd := (← IO.appPath).toString, args := #["--hold-secret", "directory"], stdout := .piped, setsid := true }
    let held : System.FilePath := (← child.stdout.getLine).trimAscii.toString
    ensure (← (held / "arguments").pathExists) "the password is there"
    let _ ← IO.Process.output { cmd := "kill", args := #["-INT", toString child.pid] }
    discard child.wait
    ensure (!(← held.pathExists)) "a stopped validation leaves no password"
    ensure (Validate.cause "Dec 30, 2026 10:49:15 AM org.verapdf.X process\nWARNING: x.pdf is encrypted.\n" == "x.pdf is encrypted.")
      "veraPDF's log without its times"
    -- Killed outright, the next edit removes it.
    let store : Edit.Store := { root := dir / "store" }
    let file := dir / "doc.pdf"
    IO.FS.writeFile file Fixtures.reader
    Edit.privateDirectory (store.root / "tmp")
    let left := store.root / "tmp" / "plain-2147483646-5.pdf"
    IO.FS.writeFile left "decrypted"
    discard <| Edit.apply store file (.rotate #[1] 90)
    ensure (!(← left.pathExists)) "a killed edit's copy is removed"
    ensure (((← refusalOf <| Edit.apply store file (.encrypt "x\r" "own" "full" "all" true)).splitOn "line breaks").length == 2)
      "a password qpdf would read otherwise is refused"
    -- A page's object runs into the next one: qpdf drops the page's text.
    let text (words : String) := Fixtures.stream s!"BT /F1 24 Tf 30 150 Td ({words}) Tj ET\n"
    let page (contents : Nat) :=
      s!"<< /Type /Page /Parent 2 0 R /MediaBox [0 0 600 800] /Resources << /Font << /F1 9 0 R >> >> /Contents {contents} 0 R >>"
    let whole := Fixtures.document #["<< /Type /Catalog /Pages 2 0 R >>",
      "<< /Type /Pages /Kids [3 0 R 5 0 R 7 0 R] /Count 3 >>", page 4, text "First", page 6, text "Second", page 8, text "Third",
      "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"]
    let parts := whole.splitOn "(Second) Tj ET"
    ensure (parts.length == 2) "the fixture has the text once"
    let rest := "/Type /Page".intercalate (((parts[1]!).splitOn "/Type /Page").drop 1)
    IO.FS.writeFile file (parts[0]! ++ "(Second) Tj /Type /Page" ++ rest)
    let shown ← Native.openDocument (← IO.FS.readBinFile file) ""
    let result ← Edit.apply store file .compress
    let after ← Native.openDocument (← IO.FS.readBinFile file) ""
    let texts (doc : Native.Document) : IO (List String) := do
      (List.range (← Native.pageSizes doc).size).mapM fun i => Native.pageText doc i.toUInt32
    let label := ((result.getObjVal? "node").toOption.bind fun n => (n.getObjValAs? String "label").toOption).getD ""
    ensure ((← texts shown) != (← texts after)) "the fixture loses text"
    ensure ((label.splitOn "the document is damaged").length == 2) s!"and the edit says so: {label}"
    -- Two authors and a title in two languages are kept by an edit of the subject.
    let packet := "<x:xmpmeta xmlns:x=\"adobe:ns:meta/\"><rdf:RDF xmlns:rdf=\"http://www.w3.org/1999/02/22-rdf-syntax-ns#\">\
      <rdf:Description rdf:about=\"\" xmlns:dc=\"http://purl.org/dc/elements/1.1/\">\
      <dc:title><rdf:Alt><rdf:li xml:lang=\"x-default\">Trees</rdf:li><rdf:li xml:lang=\"de\">Bäume &amp; Äste</rdf:li></rdf:Alt></dc:title>\
      <dc:creator><rdf:Seq><rdf:li>Ann One</rdf:li><rdf:li>Bob Two</rdf:li></rdf:Seq></dc:creator>\
      </rdf:Description></rdf:RDF></x:xmpmeta>".toUTF8
    let updated ← Native.xmpUpdate packet #["=title", "=author", "subject"] #["Trees", "Ann One; Bob Two", "Botany"]
    let updated := (String.fromUTF8? updated).getD ""
    for kept in #[">Bäume &amp; Äste<", ">Trees<", ">Ann One<", ">Bob Two<", "Botany"] do
      ensure ((updated.splitOn kept).length == 2) s!"{kept} in the metadata: {updated.trimAscii}"
    let edited ← Native.xmpUpdate packet #["author"] #["Cy Three"]
    ensure ((((String.fromUTF8? edited).getD "").splitOn "Bob Two").length == 1) "an edited field is replaced"
  IO.println "PASS secrets go with a killed program, damage is told, metadata not edited are kept"

/-- Titles in every encoding PDF allows are read, and the NUL characters some
    programs pad them with are not shown. -/
def testStringEncodings : IO Unit := do
  -- PDFDocEncoding, UTF-16 with either byte order, UTF-8; the last two padded.
  let titles := #["5072E966616365208420", "FEFF76EE5F55002000C4", "FFFEEE76555F", "EFBBBFE79BAEE5BD95",
    "FEFF004B0061007000000000", "4B61700000"]
  let entries := titles.mapIdx fun i title =>
    let next := if i + 1 < titles.size then s!" /Next {i + 6} 0 R" else ""
    s!"<< /Title <{title}> /Parent 4 0 R /Dest [3 0 R /Fit]{next} >>"
  let file := Fixtures.document <| #[
    "<< /Type /Catalog /Pages 2 0 R /Outlines 4 0 R /PageLabels << /Nums [0 << /P <FEFF004100000000> >>] >> >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] >>",
    s!"<< /Type /Outlines /First 5 0 R /Last {titles.size + 4} 0 R /Count {titles.size} >>"] ++ entries
  let doc ← Native.openDocument file.toUTF8 ""
  let read := (← Native.outline doc).map (·.title)
  ensure (read == #["Préface — ", "目录 Ä", "目录", "目录", "Kap", "Kap"]) s!"titles by encoding: {read}"
  let labels ← Native.pageLabels doc
  ensure (labels == #["A"]) s!"a padded page label: {labels}"
  IO.println "PASS strings in every encoding, without padding"

/-- An outline nested ninety thousand levels deep (each entry the only child
    of the one before) is followed 256 levels, not a C frame for each level. -/
def testDeepOutline : IO Unit := do
  let levels := 90000
  let mut objects : Array String := #[
    "<< /Type /Catalog /Pages 2 0 R /Outlines 4 0 R >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] >>",
    "<< /Type /Outlines /First 5 0 R /Last 5 0 R /Count 1 >>"]
  for level in [0:levels] do
    let number := 5 + level
    let child := if level + 1 < levels then s!" /First {number + 1} 0 R /Last {number + 1} 0 R" else ""
    objects := objects.push s!"<< /Title (Level {level}) /Parent {number - 1} 0 R{child} /Dest [999999 0 R /Fit] >>"
  let doc ← Native.openDocument (Fixtures.document objects).toUTF8 ""
  let report ← IO.ofExcept (Json.parse (← Native.brokenDestinations doc))
  let titles := (report.getObjValAs? (Array String) "outline").toOption.getD #[]
  ensure (titles.size == 256 && titles[0]! == "Level 0")
    s!"the first 256 levels of a deep outline are checked: {titles.size}"
  IO.println "PASS an outline of ninety thousand levels is followed to a fixed depth"

/-- qpdf with options of one's own is an edit like any other: recorded, undone,
    checked; none of them has it write elsewhere or leaves a password in the
    history. An encrypted document stays encrypted. Reports write nothing. -/
def testOwnOptions : IO Unit := do
  withScratchDir fun dir => do
    let store : Edit.Store := { root := dir / "store" }
    let file := dir / "own.pdf"
    IO.FS.writeFile file Fixtures.reader
    let start ← IO.FS.readBinFile file
    let pages (password : String) : IO Nat := do
      return (← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile file) password)).size
    let label (result : Json) : String := ((result.getObjValD "node").getObjValAs? String "label").toOption.getD ""
    let result ← Edit.apply store file (.qpdf #["--pages", ".", "1-2", "--", "--linearize", "-coalesce-contents"])
    ensure ((← pages "") == 2 && label result == "qpdf --pages . 1-2 -- --linearize -coalesce-contents (2 pages)")
      s!"options taken: {label result}"
    let again ← IO.ofExcept (Edit.Operation.fromJson (Edit.Operation.toJson (.qpdf #["--qdf"])))
    ensure (again.label == "qpdf --qdf") "options read back from the history"
    let edited ← IO.FS.readBinFile file
    let _ ← Edit.undo store file
    ensure ((← IO.FS.readBinFile file) == start) "undone, byte for byte"
    let _ ← Edit.redo store file
    ensure ((← IO.FS.readBinFile file) == edited) "redone"
    let beside := dir / "stray.pdf"
    let names : IO (Array String) := return ((← dir.readDir).map (·.fileName)).qsort (· < ·)
    let there ← names
    for (options, why) in ([(#[], "no options"), (#["--replace-input"], "itself"), (#["-replace-input"], "itself"),
        (#["--split-pages=1"], "splitting"), (#["--json-output"], "itself"), (#["@options"], "from a file"),
        (#["--empty"], "itself"), (#["--encrypt", "hunter2", "hunter2", "256", "--"], "password"),
        (#["--pages", "b.pdf", "--password=hunter2", "--"], "password"), (#["--show-npages"], "reports"), (#["--version"], "no document"),
        (#["--linearize", s!"--linearize-pass1={beside}"], "another file"), (#["--user-password=hunter2"], "belongs to"),
        (#[beside.toString], "qpdf"), (#["--pages", ".", "1"], "qpdf"), (#["--no-such-option"], "qpdf")] :
        List (Array String × String)) do
      let said ← try let _ ← Edit.apply store file (.qpdf options); pure "" catch e => pure e.toString
      ensure ((said.splitOn why).length > 1 && (said.splitOn "hunter2").length == 1) s!"{options} refused: {said}"
    ensure ((← names) == there && (← IO.FS.readBinFile file) == edited) "what is refused writes nothing"
    ensure ((← (dir / "store" / "tmp").readDir).isEmpty) "nothing left behind"
    -- Encrypted: the same passwords, and what the options say of the bytes stands.
    let _ ← Edit.apply store file (.encrypt "open" "own" "full" "all" true)
    let _ ← Edit.apply store file (.qpdf #["--linearize", "--pages", ".", "1", "--"]) "open"
    ensure ((← pages "open") == 1 && (← Edit.isEncrypted file.toString)) "still encrypted"
    let report (options : Array String) : IO (Nat × String) := do
      let j ← Edit.qpdfReport file.toString "open" options
      return (← IO.ofExcept (j.getObjValAs? Nat "status"), ← IO.ofExcept (j.getObjValAs? String "text"))
    let before ← IO.FS.readBinFile file
    let there ← names
    let (status, text) ← report #["--check-linearization"]
    ensure (status == 0 && text.startsWith "own.pdf: no linearization errors") s!"still linearized: {text}"
    let (status, text) ← report #["--show-npages"]
    ensure (status == 0 && text == "1\n") s!"a report: {text}"
    for options in [#["--linearize"], #[beside.toString], #["--json", "--json-stream-data=file"], #["@options"]] do
      let refused ← try let _ ← report options; pure false catch _ => pure true
      ensure refused s!"{options} is no report"
    ensure ((← names) == there && (← IO.FS.readBinFile file) == before) "a report writes nothing"
    let .arr listed ← Edit.qpdfOptions | throw <| IO.userError "no list of options"
    let find (name key : String) := (listed.find? fun o => (o.getObjValAs? String "option").toOption == some name).bind
      fun o => (o.getObjValAs? Bool key).toOption
    ensure (listed.size > 100 && find "--linearize" "offered" == some true && find "--check" "reports" == some true &&
      find "--encrypt" "offered" == some false) s!"qpdf's options: {listed.size}"
    -- Every option qpdf has that reports is known here, so none is taken for an edit.
    for name in Edit.reportingOptions do
      ensure ((find s!"--{name}" "reports") == some true) s!"qpdf has --{name}"
  IO.println "PASS qpdf with options of one's own: recorded, undone, refused where it writes elsewhere; encryption kept; reports"

/-- A large document is read from a nameless copy, so that its own file may be
    written anew in place meanwhile, as LaTeX does; nothing of it stays behind, and
    a confidential one never gets a copy. -/
def testSpooled : IO Unit := do
  IO.FS.withTempDir fun directory => do
    let file := directory / "large.pdf"
    let kept := directory / "rasters"
    IO.FS.createDirAll kept
    let large := Fixtures.document #[
      "<< /Type /Catalog /Pages 2 0 R >>",
      "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
      "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << /Font << /F1 4 0 R >> >> /Contents 5 0 R >>",
      "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>",
      Fixtures.stream "BT /F1 24 Tf 72 700 Td (Spooled) Tj ET",
      Fixtures.stream ("".pushn 'x' (5 * 1024 * 1024))]
    -- Linux names the files a process maps, deleted ones too.
    let maps : System.FilePath := "/proc/self/maps"
    let mapped : IO Bool := do
      return (← maps.pathExists) && ((← IO.FS.readFile maps).splitOn (kept / "open-").toString).length > 1
    for confidential in [true, false] do
      IO.FS.writeFile file large
      let params := Json.mkObj [("path", toJson file.toString), ("confidential", toJson confidential)]
      let (opened, answer) ← Worker.openFile params (sizes := some (kept / "sizes")) (runtime := directory)
      ensure (opened.hash == (← Native.sha256 large.toUTF8) &&
        (answer.getObjValAs? Nat "bytes").toOption == some large.utf8ByteSize) "hash and length of the copy"
      if ← maps.pathExists then
        ensure ((← mapped) == !confidential) s!"a copy is mapped unless confidential ({confidential})"
      let left := (← kept.readDir).filter (·.fileName.startsWith "open-")
      ensure left.isEmpty "the copy has no name"
      -- In place: the same file, cut to nothing and written anew.
      IO.FS.writeFile file "%PDF-1.7 being written"
      ensure (((← Native.pageText opened.doc 0).splitOn "Spooled").length > 1) "text after the file was cut"
      Native.forgetCaches opened.doc
      ensure (((← Native.pageText opened.doc 0).splitOn "Spooled").length > 1) "text after the caches were dropped"
  IO.println "PASS a large document is read from a nameless copy: its file cut in place, caches dropped, confidential in memory"

/-- The store gives space back in two steps: forgetting a history can be
    taken back, pruning deletes only what no kept history names. -/
def testStore : IO Unit := do
  -- A cache of derived files is trimmed oldest first; a hit makes a file new.
  withScratchDir fun dir => do
    let cache := dir / "cache"
    let hundred := ByteArray.mk (Array.replicate 100 0)
    IO.FS.createDirAll (cache / "h1")
    IO.FS.createDirAll (cache / "h2")
    IO.FS.writeBinFile (cache / "h1" / "used") hundred
    IO.sleep 1100
    IO.FS.writeBinFile (cache / "idle") hundred
    IO.sleep 1100
    Worker.cacheUsed (cache / "h1" / "used")
    IO.FS.writeBinFile (cache / "h2" / "written") hundred
    Worker.trimCache cache (cache / "h2" / "written") (bytes := some 250)
    ensure (!(← (cache / "idle").pathExists) && (← (cache / "h1" / "used").pathExists)
      && (← (cache / "h2" / "written").pathExists)) "the cache lost its least recently used file"
    Worker.trimCache cache (cache / "h2" / "written") (bytes := some 0)
    ensure (!(← (cache / "h1").pathExists) && (← (cache / "h2" / "written").pathExists))
      "the file just written stays, an emptied directory goes"
  withScratchDir fun dir => do
    let store : Edit.Store := { root := dir / "store" }
    let nat (j : Json) (key : String) := (j.getObjValAs? Nat key).toOption.getD 999
    let rows (j : Json) : Array Json := (j.getObjValAs? (Array Json) "histories").toOption.getD #[]
    let text (j : Json) (key : String) := (j.getObjValAs? String key).toOption.getD ""
    let flag (j : Json) (key : String) := (j.getObjVal? key).toOption == some (Json.bool true)
    -- Two documents that start with the same bytes: one shared snapshot.
    let one := dir / "one.pdf"
    let two := dir / "two.pdf"
    IO.FS.writeFile one Fixtures.reader
    IO.FS.writeFile two Fixtures.reader
    let _ ← Edit.apply store one (.rotate #[1] 90)
    let _ ← Edit.apply store one (.select #[3, 1])
    let _ ← Edit.apply store two (.rotate #[2] 180)
    let edited ← IO.FS.readBinFile one
    let before ← Edit.report store
    ensure (nat before "objects" == 4 && (rows before).size == 2) s!"report of two histories: {before.compress}"
    ensure (nat ((before.getObjVal? "reclaimable").toOption.getD .null) "bytes" == 0) "nothing to reclaim yet"
    let keyOne ← Edit.historyKey (← IO.FS.realPath one)
    let some row := (rows before).find? (text · "id" == keyOne) | throw (IO.userError "no row for one.pdf")
    ensure (nat row "states" == 3 && flag row "present" && !flag row "forgotten") "row of one.pdf"
    -- Its own snapshots are the two edits; the first state is shared.
    ensure (nat row "own" < nat row "bytes" && nat row "own" > 0) "shared snapshot counted as not its own"
    -- A dry run and a run with nothing forgotten delete nothing.
    -- What a killed edit left under tmp/ (a copy of the document, a password
    -- file) is counted by a dry run and removed by a prune.
    let left := store.root / "tmp" / "edit-1-2.pdf.password"
    IO.FS.writeFile left "secret\n"
    ensure (nat (← Edit.prune store (dry := true)) "leftovers" == 1 && (← left.pathExists)) "dry run kept the leftover"
    let nothing ← Edit.prune store
    ensure (nat nothing "objects" == 0 && nat nothing "histories" == 0) "prune of a store in use"
    ensure (nat nothing "leftovers" == 1 && !(← left.pathExists)) "prune removed what a killed edit left"
    -- Forgetting keeps every snapshot, and can be taken back.
    let _ ← Edit.forget store #[keyOne]
    let after ← Edit.report store
    ensure (nat after "objects" == 4 && nat ((after.getObjVal? "reclaimable").toOption.getD .null) "objects" == 2)
      s!"forgotten: two snapshots reclaimable: {after.compress}"
    ensure ((rows after).any fun r => text r "id" == keyOne && flag r "forgotten") "forgotten row"
    let dry ← Edit.prune store (dry := true)
    ensure (nat dry "objects" == 2 && nat dry "histories" == 1 && nat (← Edit.report store) "objects" == 4)
      "dry run deleted something"
    let _ ← Edit.restore store #[keyOne]
    let _ ← Edit.undo store one
    let _ ← Edit.redo store one
    ensure ((← IO.FS.readBinFile one) == edited) "restored history undoes and redoes"
    -- A document edited after it was forgotten has a newer history: restore refuses.
    let _ ← Edit.forget store #[keyOne]
    let _ ← Edit.apply store one (.rotate #[1] 90)
    let refused ← try let _ ← Edit.restore store #[keyOne]; pure false catch _ => pure true
    ensure refused "restore over a newer history"
    -- A second forgotten history of the same document keeps its own file.
    let again ← Edit.forget store #[keyOne]
    ensure (again.compress == (Json.mkObj [("forgotten", .arr #[.str s!"{keyOne}.1"])]).compress)
      s!"second forgotten history: {again.compress}"
    -- Pruning never runs past a history it cannot read.
    let keyTwo ← Edit.historyKey (← IO.FS.realPath two)
    let good ← IO.FS.readFile (store.historyFile keyTwo)
    IO.FS.writeFile (store.historyFile keyTwo) "{"
    let stopped ← try let _ ← Edit.prune store; pure false catch _ => pure true
    ensure (stopped && (← (store.root / "forgotten" / s!"{keyOne}.json").pathExists))
      "prune ran with an unreadable history"
    IO.FS.writeFile (store.historyFile keyTwo) good
    -- Nor while an edit holds the store.
    let busy ← Edit.withStoreLock store false do
      try let _ ← Edit.prune store; pure false catch _ => pure true
    ensure busy "prune ran during an edit"
    -- Pruning deletes what only the forgotten histories named.
    let current ← IO.FS.readBinFile one
    let pruned ← Edit.prune store
    ensure (nat pruned "histories" == 2 && nat pruned "objects" == 3) s!"pruned: {pruned.compress}"
    let last ← Edit.report store
    ensure (nat last "objects" == 2 && (rows last).size == 1) s!"after pruning: {last.compress}"
    ensure ((← IO.FS.readBinFile one) == current) "document untouched"
    -- The other document still reaches its first state, the shared snapshot.
    let _ ← Edit.checkout store two 0
    ensure ((← IO.FS.readBinFile two) == Fixtures.reader.toUTF8) "shared snapshot survived the prune"
    -- A document that is gone is reported as such.
    IO.FS.removeFile two
    ensure ((rows (← Edit.report store)).all fun r => !flag r "present") "missing document reported present"
  IO.println "PASS store report, forget and restore, prune: shared snapshots, dry run, unreadable history, busy store"

/-- A one-page PDF whose only content is a grayscale image of `pixels`: no text layer. -/
def scannedPdf (width height : Nat) (gray : ByteArray) : String := Id.run do
  let hexDigit (n : Nat) : Char := "0123456789abcdef".toList[n]!
  let mut hex := ""
  for b in gray do
    hex := (hex.push (hexDigit (b.toNat / 16))).push (hexDigit (b.toNat % 16))
  let data := hex ++ ">"
  return Fixtures.document #[
    "<< /Type /Catalog /Pages 2 0 R >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << /XObject << /Im0 4 0 R >> >> /Contents 5 0 R >>",
    s!"<< /Type /XObject /Subtype /Image /Width {width} /Height {height} /ColorSpace /DeviceGray /BitsPerComponent 8 /Filter /ASCIIHexDecode /Length {data.utf8ByteSize} >>\nstream\n{data}\nendstream",
    Fixtures.stream "q 612 0 0 792 0 0 cm /Im0 Do Q\n"]

def testValidateAndOcr : IO Unit := do
  ensure (Validate.contextPage "root/document[0]/pages[12](3 0 obj PDPage)/x" == some 12) "context page"
  ensure (Validate.contextPage "root/document[0]/metadata" == none) "context without page"
  let rule := fun (specification clause : String) (test : Nat) =>
    Json.mkObj [("specification", .str specification), ("clause", .str clause), ("testNumber", Vellumory.toJson test)]
  ensure (Validate.inOrder #[rule "B" "1" 1, rule "A" "6.1.10" 1, rule "A" "6.1.9" 2, rule "A" "6.1.9" 1, rule "A" "6.1" 7]
    == #[rule "A" "6.1" 7, rule "A" "6.1.9" 1, rule "A" "6.1.9" 2, rule "A" "6.1.10" 1, rule "B" "1" 1]) "rules by clause"
  withScratchDir fun dir => do
    let file := dir / "doc.pdf"
    IO.FS.writeFile file Fixtures.reader
    let report ← Validate.run file.toString "2b"
    ensure ((report.getObjValAs? Bool "compliant").toOption == some false) "fixture is not PDF/A-2b"
    let rules := (report.getObjValAs? (Array Json) "rules").toOption.getD #[]
    let clauses := rules.filterMap fun r => (r.getObjValAs? String "clause").toOption
    -- The fixture has no trailer ID and does not embed Helvetica.
    ensure (clauses.contains "6.1.3" && clauses.contains "6.2.11.4.1") s!"expected clauses, got {clauses}"
    ensure (rules.any fun r => ((r.getObjValAs? (Array Json) "checks").toOption.getD #[]).any fun c =>
      (c.getObjValAs? Nat "page").toOption == some 0) "checks carry page indices"
    -- With the rules it keeps: more rules, the failed ones the same.
    let every ← Validate.run file.toString "2b" (passed := true)
    let statuses := fun (j : Json) => ((j.getObjValAs? (Array Json) "rules").toOption.getD #[]).map fun r =>
      (r.getObjValAs? String "status").toOption.getD ""
    ensure (((statuses every).filter (· == "passed")).size == (every.getObjValAs? Nat "passed_rules").toOption.getD 0)
      s!"--passed lists every rule kept: {(statuses every).size} rules"
    ensure (((statuses every).filter (· != "passed")).size == (statuses report).size && !(statuses report).contains "passed")
      "the failed rules are the same with and without --passed"
    -- A PDF by any name: veraPDF alone reads only files called .pdf.
    let unnamed := dir / "document"
    IO.FS.writeBinFile unnamed (← IO.FS.readBinFile file)
    let other ← Validate.run unnamed.toString "2b"
    ensure ((other.getObjValAs? Nat "failed_checks").toOption == (report.getObjValAs? Nat "failed_checks").toOption)
      s!"a PDF not called .pdf is validated: {other.compress.take 200}"
    let many ← Validate.runMany #[unnamed.toString, file.toString] "2b"
    ensure (many.size == 2 && many.all fun row => (row.getObjValD "error").isNull)
      s!"and in a batch: {(toJson many).compress.take 300}"
    -- veraPDF's log is there when asked for, a list, and not otherwise.
    let logged ← Validate.run file.toString "2b" (logs := true)
    ensure ((logged.getObjValAs? (Array Json) "logs").toOption.isSome && (report.getObjValD "logs").isNull)
      s!"--addlogs: {(logged.getObjValD "logs").compress.take 200}"
    -- Stopping at the first failed check: fewer failed rules, and said.
    let stopped ← Validate.run file.toString "2b" (maxFailures := some 1)
    ensure ((stopped.getObjValAs? Nat "failed_checks").toOption == some 1 &&
        (stopped.getObjValAs? Nat "stopped_after").toOption == some 1 && report.getObjValD "stopped_after" == .null)
      s!"--maxfailures stops and says so: {stopped.compress.take 200}"
    -- A document that claims nothing is checked against the default one names.
    let other ← Validate.run file.toString "0" (defaultFlavour := some "2b")
    ensure (((other.getObjValAs? String "profile").toOption.getD "").startsWith "PDF/A-2b" &&
        other.getObjValD "assumed" == .bool true)
      s!"--defaultflavour: {(other.getObjValAs? String "profile").toOption}"
    let unknown ← try let _ ← Validate.run file.toString "0" (defaultFlavour := some "0"); pure false catch _ => pure true
    ensure unknown "a default flavour that is none is refused"
    let rejected ← try let _ ← Validate.run file.toString "9z"; pure false catch _ => pure true
    ensure rejected "unknown flavour accepted"
    -- A document that claims PDF/A-4f and PDF/UA-2 and then loses its language,
    -- which only the second asks for: not compliant, though its first claim holds.
    let some fixture ← IO.getEnv "VELLUMORY_PDFA4_FIXTURE"
      | throw <| IO.userError "VELLUMORY_PDFA4_FIXTURE is not set (nix develop provides it)"
    let claims := dir / "claims.pdf"
    IO.FS.writeBinFile claims (← IO.FS.readBinFile s!"{fixture}/doc.pdf")
    let compliant := fun (json : Json) => (json.getObjValAs? Bool "compliant").toOption
    let profiles := fun (json : Json) => (json.getObjValAs? (Array Json) "profiles").toOption.getD #[]
    let whole ← Validate.run claims.toString "0"
    ensure (compliant whole == some true && (profiles whole).size ≥ 2 && (profiles whole).all (compliant · == some true))
      s!"every claimed standard is checked: {whole.compress.take 300}"
    let _ ← Edit.apply { root := dir / "store-claims" } claims (.metadata #[] #["language"] "")
    for broken in #[← Validate.run claims.toString "0"] ++ (← Validate.runMany #[claims.toString] "0") do
      ensure (compliant broken == some false && compliant (profiles broken)[0]! == some true &&
        (profiles broken).any (compliant · == some false)) s!"one claim not met: {broken.compress.take 300}"
      ensure (((broken.getObjValAs? (Array Json) "rules").toOption.getD #[]).all fun rule =>
        (rule.getObjValAs? String "profile").toOption.any (!·.startsWith "PDF/A")) "each rule names its standard"
      ensure (broken.getObjValD "assumed" == .null) "what was claimed was not assumed"
    ensure ((← Validate.run file.toString "0").getObjValD "assumed" == .bool true) "nothing claimed is said"
    ensure (report.getObjValD "assumed" == .null) "what was asked for was not assumed"
    -- Rules of one's own: a policy about veraPDF's report, and a profile.
    let policy := dir / "house.sch"
    IO.FS.writeFile policy "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<sch:schema xmlns:sch=\"http://purl.oclc.org/dsdl/schematron\" queryBinding=\"xslt\">
<sch:pattern name=\"House\"><sch:rule context=\"/report/jobs/job/validationReport\">
<sch:assert test=\"@isCompliant='true' and count(details) &gt; 0\">Valid &amp; \"checked\",
  as &lt;we&gt; ask.</sch:assert>
<sch:report test=\"@profileName\">Has a profile.</sch:report>
</sch:rule></sch:pattern></sch:schema>"
    let checksOf := fun (report : Json) =>
      (((report.getObjValD "policy").getObjValAs? (Array Json) "checks").toOption.getD #[]).map fun c =>
        (((c.getObjValAs? String "status").toOption.getD ""), ((c.getObjValAs? String "message").toOption.getD ""))
    let expected := #[("failed", "Valid & \"checked\", as <we> ask."), ("passed", "Has a profile.")]
    let judged ← Validate.run file.toString "2b" (policy := some policy.toString)
    ensure (checksOf judged == expected) s!"policy checks: {checksOf judged}"
    let judgedRules := (judged.getObjValAs? (Array Json) "rules").toOption.getD #[]
    ensure (judgedRules == rules)
      s!"the validation is as without a policy:\n{(Json.arr judgedRules).compress}\n{(Json.arr rules).compress}"
    let twin := dir / "a & b.pdf"
    IO.FS.writeFile twin Fixtures.reader
    let both ← Validate.runMany #[file.toString, twin.toString] "2b" (policy := some policy.toString)
    ensure (both.size == 2 && both.all (checksOf · == expected)) s!"policy of each file: {both.map checksOf}"
    IO.FS.writeFile (dir / "broken.sch") "<sch:schema>"
    let refusal := fun (action : IO Json) => do
      try let _ ← action; pure "" catch e => pure (toString e)
    let broken ← refusal (Validate.run file.toString "2b" (policy := some (dir / "broken.sch").toString))
    ensure ((broken.splitOn "could not use the policy").length == 2) s!"a broken policy is named: {broken}"
    ensure (Validate.noReport "# Not enough memory\n" "" == some "# Not enough memory"
      && Validate.noReport "# Out\n" "Caused by: a prefix\n" == some "a prefix"
      && Validate.noReport "<?xml version=\"1.0\"?>\n<report>" "a warning" == none) "output that is no report is a refusal"
    let absent ← refusal (Validate.run file.toString "2b" (profile := some (dir / "none.xml").toString))
    ensure ((absent.splitOn "no such validation profile").length == 2) s!"a missing profile is named: {absent}"
    let unread ← refusal (Validate.run file.toString "2b" (profile := some (dir / "broken.sch").toString))
    ensure ((unread.splitOn "could not use the profile").length == 2) s!"a broken profile is named: {unread}"
    IO.FS.writeFile (dir / "own.xml") "<?xml version=\"1.0\" encoding=\"UTF-8\"?>
<profile xmlns=\"http://www.verapdf.org/ValidationProfile\" flavour=\"PDFA_2_B\">
<details creator=\"x\" created=\"2026-12-24T00:00:00.000+01:00\"><name>Own rules</name><description>x</description></details>
<hash></hash><rules><rule object=\"CosDocument\"><id specification=\"ISO_19005_2\" clause=\"9.1\" testNumber=\"1\"/>
<description>Few objects</description><test>nrIndirects &lt; 1</test>
<error><message>Too many objects</message><arguments/></error><references/></rule></rules><variables/></profile>"
    let own ← Validate.run file.toString "0" (profile := some (dir / "own.xml").toString)
    ensure ((own.getObjValAs? String "profile").toOption == some "Own rules" &&
      ((own.getObjValAs? (Array Json) "rules").toOption.getD #[]).size == 1) s!"a profile of one's own: {own.compress}"
    -- One veraPDF run for many files; one that cannot be opened still gets a row.
    let other := dir / "other.pdf"
    IO.FS.writeFile other Fixtures.reader
    let missing := (dir / "missing.pdf").toString
    let many ← Validate.runMany #[file.toString, other.toString, missing] "2b"
    ensure (many.size == 3) s!"one result per file: {many.size}"
    let fileOf := fun (r : Json) => (r.getObjValAs? String "file").toOption.getD ""
    ensure (many.any fun r => fileOf r == missing && (r.getObjValAs? String "error").isOk) "missing file reported"
    ensure ((many.filter fun r => (r.getObjValAs? Bool "compliant").toOption == some false).size == 2)
      "both fixtures judged in one run"
    -- OCR: an image-only page gains a text layer, as an undoable edit.
    let doc ← Native.openDocument Fixtures.reader.toUTF8 ""
    let (w, h) := (1020, 1320)
    let rgb := ppmPixels (← Native.render doc 0 w.toUInt32 0 h.toUInt32)
    let mut gray := ByteArray.empty
    for i in [0:w * h] do
      gray := gray.push ((rgb[3*i]!.toNat + rgb[3*i+1]!.toNat + rgb[3*i+2]!.toNat) / 3).toUInt8
    let scan := dir / "scan.pdf"
    IO.FS.writeFile scan (scannedPdf w h gray)
    let before ← Native.pageText (← Native.openDocument (← IO.FS.readBinFile scan) "") 0
    ensure (!(before.splitOn "Continuous").length > 1) "the scan must start without text"
    let store : Edit.Store := { root := dir / "store" }
    let ocr ← Edit.apply store scan (.ocr "eng" "skip")
    let label := ((ocr.getObjValAs? Json "node").toOption.bind (·.getObjValAs? String "label" |>.toOption)).getD ""
    let after ← Native.pageText (← Native.openDocument (← IO.FS.readBinFile scan) "") 0
    ensure ((after.splitOn "Continuous reading").length > 1 && (after.splitOn "raster strip").length > 1)
      s!"OCR text missing ({label}): {after.take 200}"
    -- A page tesseract gave up on comes back without text, and ocrmypdf
    -- succeeds; its log (ocrmypdf 17.11, --tesseract-timeout 0.01) names it.
    ensure (Edit.ocrSkipped "Starting processing with 3 workers concurrently\n    1 [tesseract] took too long \
      to OCR - skipping\n   12 [tesseract] took too long to OCR - skipping\nPostprocessing...\n" == #[1, 12])
      "pages tesseract gave up on"
    ensure (Edit.ocrSkipped "Parsing 1 pages with HocrParser\nPostprocessing...\n" == #[]) "no page given up on"
    let _ ← Edit.undo store scan
    ensure ((← IO.FS.readFile scan) == scannedPdf w h gray) "undo restores the scan byte for byte"
  IO.println "PASS veraPDF validation report, clauses, pages, batches; OCR text layer as an undoable edit"

/-- What a document is made of, from veraPDF's XML: every object of a kind,
    the reader's grammar, and files that cannot be read. -/
def testFeatures : IO Unit := do
  let read := Features.readXml
  let text (j : Json) := (j.getObjValAs? String "text").toOption
  let valueOf (j : Json) (k : String) := ((j.getObjValD "attributes").getObjValAs? String k).toOption
  let some sample := (read "<?xml version=\"1.0\"?>\n<!-- a <b> comment --><r>\n<a x=\"1 &gt; 0\" y='/>'>A &amp; B</a>\
      <a/><e z=\"q\"/>tail<c><![CDATA[1 < 2 && 3]]></c><!-- <x> --><d></d>\n</r>").toOption
    | throw <| IO.userError "the sample does not read"
  ensure ((Features.children sample "a").size == 2) "every element of one name is kept"
  let first := (Features.children sample "a")[0]!
  ensure (text first == some "A & B" && valueOf first "x" == some "1 > 0" && valueOf first "y" == some "/>")
    s!"entities, and signs of a tag inside a value: {first.compress}"
  ensure ((Features.children sample "e").size == 1 && (Features.children sample "d").size == 1)
    "an empty element, in both spellings"
  ensure (text (Features.children sample "c")[0]! == some "1 < 2 && 3") "a CDATA section"
  ensure (text sample == some "tail" && (Features.children sample "x").isEmpty) "text around, and no comment"
  for broken in ["", "no xml", "<a>", "<a></b>", "</a>", "<a><b></a>"] do
    ensure (read broken).toOption.isNone s!"accepted broken XML: {broken}"
  withScratchDir fun dir => do
    let file := dir / "doc & co.pdf"
    IO.FS.writeFile file Fixtures.reader
    let elements := fun (json : Json) => (json.getObjValAs? (Array Json) "features").toOption.getD #[]
    let named := fun (json : Json) (name : String) =>
      (elements json).filter fun e => (e.getObjValAs? String "name").toOption == some name
    let found ← Features.run file.toString
    let pages := (named found "pages")[0]?.map (Features.children · "page") |>.getD #[]
    ensure (pages.size == 3 && valueOf pages[2]! "orderNumber" == some "3") s!"three pages: {pages.size}"
    let only ← Features.run file.toString ["lowLevelInfo"]
    ensure ((elements only).size == 1 && (named only "lowLevelInfo").size == 1) "only the kind asked for"
    let some fixture ← IO.getEnv "VELLUMORY_PDFA4_FIXTURE"
      | throw <| IO.userError "VELLUMORY_PDFA4_FIXTURE is not set (nix develop provides it)"
    let archival ← Features.run s!"{fixture}/doc.pdf" ["font", "metadata", "outputIntent"]
    ensure ((archival.compress.splitOn "xmpmeta").length > 1 && (archival.compress.splitOn "outputIntent").length > 1)
      "the XMP packet and the output intent"
    let refusal := fun (action : IO Json) => do
      try let _ ← action; pure "" catch e => pure (toString e)
    ensure (((← refusal (Features.run file.toString ["fonts"])).splitOn "unknown kind").length == 2) "an unknown kind"
    IO.FS.writeFile (dir / "bad.pdf") "not a pdf"
    let bad ← refusal (Features.run (dir / "bad.pdf").toString)
    ensure ((bad.splitOn "could not read the file").length == 2) s!"no PDF: {bad}"
    let missing ← refusal (Features.run (dir / "none.pdf").toString)
    ensure (!missing.isEmpty) "a missing file"
    -- A document that needs a password, which is on no command line.
    let store : Edit.Store := { root := dir / "store" }
    let _ ← Edit.apply store file (.encrypt "open me" "own" "low" "none" false)
    let locked ← refusal (Features.run file.toString ["page"])
    ensure (!locked.isEmpty) "a locked document says so"
    ensure (((named (← Features.run file.toString ["page"] "open me") "pages")[0]?.map
      (Features.children · "page")).any (·.size == 3)) "its password opens it"
  IO.println "PASS what a document is made of: veraPDF's features, every object of a kind"

def testMetadata : IO Unit := do
  -- PDF dates ↔ XMP dates.
  let iso := Metadata.isoDate?
  ensure (iso "D:20261028054000+01'00'" == some "2026-10-28T05:40:00+01:00") "offset date"
  ensure (iso "D:20261028054000-05'30" == some "2026-10-28T05:40:00-05:30") "offset without closing quote"
  ensure (iso "D:19800101000000+00'00'" == some "1980-01-01T00:00:00Z") "zero offset is Z"
  ensure (iso "D:20261028054000Z" == some "2026-10-28T05:40:00Z") "Z"
  ensure (iso "D:202610280540" == some "2026-10-28T05:40") "no seconds"
  ensure (iso "D:2026" == some "2026-01-01" && iso "D:202610" == some "2026-10-01") "defaults"
  ensure (iso "junk" == none && iso "D:20x6" == none) "invalid PDF dates"
  let pdf := Metadata.pdfDate?
  ensure (pdf "2026-10-28T05:40:00+01:00" == some "D:20261028054000+01'00'") "ISO to PDF"
  ensure (pdf "2026-10-28T05:40Z" == some "D:20261028054000Z") "ISO without seconds"
  ensure (pdf "2026-10-28T05:40:00.125-03:00" == some "D:20261028054000-03'00'") "fractions dropped"
  ensure (pdf "2026-10-28" == some "D:20261028") "date only"
  ensure (pdf "2026-10-28T05" == none && pdf "28.10.2026" == none) "invalid ISO dates"
  for d in ["2026-10-28T05:40:00+01:00", "1999-12-31T23:59:59-08:00", "2026-01-02T03:04:05Z"] do
    ensure ((pdf d).bind iso == some d) s!"round trip {d}"
  ensure (Metadata.languageTag? "en-GB" && Metadata.languageTag? "zh-Hant-TW" && Metadata.languageTag? "de")
    "language tags"
  ensure (!Metadata.languageTag? "" && !Metadata.languageTag? "en_GB" && !Metadata.languageTag? "1en")
    "invalid language tags"
  let rejects := fun (set : Array (String × String)) (remove : Array String) (date : String) =>
    match Metadata.validate set remove date with | .error _ => true | .ok _ => false
  ensure (rejects #[] #[] "" && rejects #[("colour", "red")] #[] "" && rejects #[("title", "")] #[] "" &&
    rejects #[("language", "en GB")] #[] "" && rejects #[("display-title", "yes")] #[] "" &&
    rejects #[("title", "a")] #["title"] "" && rejects #[("title", "a")] #[] "yesterday") "validation"
  withScratchDir fun dir => do
    -- A document without Info dictionary or XMP packet.
    let doc := dir / "doc.pdf"
    IO.FS.writeFile doc Fixtures.reader
    let store : Edit.Store := { root := dir / "store" }
    let date := "2026-10-28T05:40:00+01:00"
    let edit : Edit.Operation := .metadata #[("title", "Größe — 東京"), ("author", "A. Person"),
      ("language", "de-DE"), ("display-title", "true"), ("keywords", "pdf, xmp")] #[] date
    let first ← Edit.apply store doc edit
    let infoOf := fun (file : System.FilePath) => do
      IO.ofExcept (Json.parse (← Native.info (← Native.openDocument (← IO.FS.readBinFile file) "")))
    let info ← infoOf doc
    let field := fun (j : Json) (k : String) => (j.getObjValAs? String k).toOption
    ensure (field info "title" == some "Größe — 東京" && field info "author" == some "A. Person" &&
      field info "keywords" == some "pdf, xmp" && field info "language" == some "de-DE" &&
      (info.getObjValAs? Bool "display_title").toOption == some true &&
      field info "modified" == some "D:20261028054000+01'00'") s!"Info and catalog: {info.compress.take 400}"
    let packet ← Metadata.packet doc.toString
    let xmp := fun (ns name : String) => Native.xmpProperty packet ns name
    ensure ((← xmp "http://ns.adobe.com/pdf/1.3/" "Keywords") == some "pdf, xmp" &&
      (← xmp "http://ns.adobe.com/xap/1.0/" "ModifyDate") == some date &&
      (← xmp "http://ns.adobe.com/xap/1.0/" "MetadataDate") == some date) "XMP mirrors Info"
    let text := String.fromUTF8! packet
    ensure ((text.splitOn "Größe — 東京").length == 2 && (text.splitOn "<rdf:li>de-DE</rdf:li>").length == 2 &&
      (text.splitOn "<rdf:li>A. Person</rdf:li>").length == 2) "dc:title, dc:language, dc:creator"
    -- Removal, then undo.
    let _ ← Edit.apply store doc (.metadata #[] #["keywords"] "")
    let info ← infoOf doc
    ensure (field info "keywords" == none && field info "title" == some "Größe — 東京") "keywords removed"
    ensure ((← Native.xmpProperty (← Metadata.packet doc.toString) "http://ns.adobe.com/pdf/1.3/" "Keywords")
      == none) "pdf:Keywords removed"
    let _ ← Edit.undo store doc
    ensure (field (← infoOf doc) "keywords" == some "pdf, xmp") "undo restores keywords"
    -- The same edit of the same bytes is the same object.
    let again := dir / "again.pdf"
    IO.FS.writeFile again Fixtures.reader
    let second ← Edit.apply { root := dir / "store2" } again edit
    let hashOf := fun (j : Json) => ((j.getObjValD "node").getObjValAs? String "hash").toOption
    ensure (hashOf first == hashOf second && (hashOf first).isSome) "deterministic metadata edit"
    -- PDF/UA-1: the title, language and title display failures are gone.
    let failing := fun (report : Json) =>
      ((report.getObjValAs? (Array Json) "rules").toOption.getD #[]).filterMap fun r => do
        return s!"{← (r.getObjValAs? String "clause").toOption}-{← (r.getObjValAs? Nat "test_number").toOption}"
    let original := dir / "original.pdf"
    IO.FS.writeFile original Fixtures.reader
    let before := failing (← Validate.run original.toString "ua1")
    let after := failing (← Validate.run doc.toString "ua1")
    for rule in ["7.1-8", "7.1-10", "7.2-34"] do
      ensure (before.contains rule && !after.contains rule) s!"PDF/UA rule {rule}: {before} → {after}"
    -- PDF/A: every edit keeps a conforming document conforming.
    for (part, flavour, ops) in [(2, "2b", #[edit, .rotate #[1] 90, .compress, .select #[1, 3], .setLabels #["1:r/1"]]),
        (1, "1b", #[edit, .compress, .rotate #[2] (-90)])] do
      let archival := dir / s!"pdfa-{part}.pdf"
      let made ← IO.Process.output {
        cmd := Tools.ocrmypdf
        args := #["--skip-text", "--output-type", s!"pdfa-{part}", "--quiet", original.toString, archival.toString] }
      ensure (made.exitCode == 0) s!"ocrmypdf PDF/A-{part}: {made.stderr}"
      let compliant := fun (file : System.FilePath) => do
        return ((← Validate.run file.toString flavour).getObjValAs? Bool "compliant").toOption == some true
      ensure (← compliant archival) s!"PDF/A-{flavour} fixture"
      for op in ops do
        let copy := dir / s!"pdfa-{part}-edit.pdf"
        IO.FS.writeBinFile copy (← IO.FS.readBinFile archival)
        let _ ← Edit.apply { root := dir / s!"store-a{part}" } copy op
        ensure (← compliant copy) s!"PDF/A-{flavour} after {op.label}"
        ensure ((← Metadata.pdfaPart copy.toString) == some part) s!"PDF/A-{part} claim kept by {op.label}"
    -- PDF 2.0 (PDF/A-4f, PDF/UA-2, tagged): metadata lives in XMP only; no Info
    -- dictionary may appear (ISO 19005-4 6.1.3).
    let some fixture ← IO.getEnv "VELLUMORY_PDFA4_FIXTURE"
      | throw <| IO.userError "VELLUMORY_PDFA4_FIXTURE is not set (nix develop provides it)"
    let modern := dir / "pdfa4.pdf"
    IO.FS.writeBinFile modern (← IO.FS.readBinFile s!"{fixture}/doc.pdf")
    let _ ← Edit.apply { root := dir / "store-a4" } modern
      (.metadata #[("title", "Renamed"), ("subject", "Testing")] #[] date)
    for flavour in ["4f", "ua2"] do
      ensure (((← Validate.run modern.toString flavour).getObjValAs? Bool "compliant").toOption == some true)
        s!"{flavour} after a metadata edit of a PDF 2.0 document"
    let info ← infoOf modern
    let fromXmp := ((info.getObjValAs? (Array String) "from_xmp").toOption.getD #[])
    ensure (field info "title" == some "Renamed" && field info "subject" == some "Testing" &&
      field info "author" == some "A. Person" && fromXmp.contains "title" && fromXmp.contains "subject")
      s!"PDF 2.0 metadata from XMP: {info.compress.take 300}"
    ensure ((← Metadata.pdfaPart modern.toString) == some 4) "PDF/A-4 claim kept"
  IO.println "PASS metadata: dates, Info/XMP/catalog consistency, removal, undo, determinism; PDF/UA rules fixed; PDF/A-1b, -2b, -4f kept; PDF 2.0 in XMP only"

/-- veraPDF's metadata fixer as an edit: nothing where the claim is true, the
    claim removed where it is false, and that undone. -/
def testRepairMetadata : IO Unit := do
  withScratchDir fun dir => do
    let some fixture ← IO.getEnv "VELLUMORY_PDFA4_FIXTURE"
      | throw <| IO.userError "VELLUMORY_PDFA4_FIXTURE is not set (nix develop provides it)"
    let store : Edit.Store := { root := dir / "store" }
    let changed := fun (j : Json) => (j.getObjValAs? Bool "changed").toOption
    let label := fun (j : Json) => ((j.getObjValD "node").getObjValAs? String "label").toOption.getD ""
    let valid := dir / "valid.pdf"
    IO.FS.writeBinFile valid (← IO.FS.readBinFile s!"{fixture}/doc.pdf")
    -- The fixture claims PDF/A-4f and PDF/UA-2: veraPDF wants one named.
    let several ← (Edit.apply store valid (.fixMetadata "0")).toBaseIO
    ensure (match several with | .error e => (toString e).startsWith "The document claims several standards (PDF/A-4f, " | .ok _ => false)
      "several claims and no flavour named: said"
    let untouched ← Edit.apply store valid (.fixMetadata "4f")
    ensure (changed untouched == some false && (← IO.FS.readBinFile valid) == (← IO.FS.readBinFile s!"{fixture}/doc.pdf"))
      s!"a true claim is left alone: {untouched.compress.take 200}"
    -- PDF/A-4 is PDF 2.0: a header that says 1.4 makes the claim false.
    let false_ := dir / "false.pdf"
    let made ← IO.Process.output { cmd := Tools.qpdf, args := #["--force-version=1.4", valid.toString, false_.toString] }
    ensure (made.exitCode == 0) s!"qpdf --force-version: {made.stderr}"
    ensure ((← Metadata.pdfaPart false_.toString) == some 4) "the false claim is there"
    let before ← IO.FS.readBinFile false_
    let repaired ← Edit.apply store false_ (.fixMetadata "4f")
    ensure (changed repaired == some true && (label repaired).startsWith "repair metadata with veraPDF (as 4f): Identification schema removed")
      s!"a false claim is removed and said: {repaired.compress.take 300}"
    ensure ((← Metadata.pdfaPart false_.toString) == none) "no claim afterwards"
    let _ ← Edit.undo store false_
    ensure ((← IO.FS.readBinFile false_) == before) "undo gives the document with its claim back"
    let refused ← (Edit.apply store valid (.fixMetadata "9z")).toBaseIO
    ensure (match refused with | .error e => (toString e).startsWith "unknown veraPDF flavour" | .ok _ => false)
      "an unknown flavour is refused"
  IO.println "PASS repair metadata: veraPDF's fixer leaves a true claim, removes a false one, undone"

def testAssociatedFiles : IO Unit := do
  withScratchDir fun dir => do
    let some fixture ← IO.getEnv "VELLUMORY_PDFA4_FIXTURE"
      | throw <| IO.userError "VELLUMORY_PDFA4_FIXTURE is not set (nix develop provides it)"
    let store : Edit.Store := { root := dir / "store" }
    let doc := dir / "a4.pdf"
    let source := dir / "doc.org"
    IO.FS.writeBinFile doc (← IO.FS.readBinFile s!"{fixture}/doc.pdf")
    let original ← IO.FS.readBinFile doc
    let attachment := fun (key : String) => do
      let info ← IO.ofExcept (Json.parse (← Native.info (← Native.openDocument (← IO.FS.readBinFile doc) "")))
      return ((info.getObjValAs? (Array Json) "attachments").toOption.getD #[]).find?
        (fun a => (a.getObjValAs? String "key").toOption == some key)
    let text := fun (j : Json) (k : String) => (j.getObjValAs? String k).toOption.getD ""
    -- Every embedded file stream in the file, reachable from anywhere: nothing
    -- replaced or removed may stay behind.
    let embedded := fun (_ : Unit) => do
      let out ← IO.Process.output {
        cmd := Tools.qpdf
        args := #["--json-output", "--json-key=qpdf", "--json-stream-data=none", doc.toString, "-"] }
      let objects := match (← IO.ofExcept (Json.parse out.stdout)).getObjValD "qpdf" with
        | .arr #[_, .obj objects] => objects
        | _ => #[]
      return (objects.filter fun (_, o) =>
        (((o.getObjValD "stream").getObjValD "dict").getObjValD "/Type") == .str "/EmbeddedFile").size
    let compliant := fun (flavour : String) => do
      return ((← Validate.run doc.toString flavour).getObjValAs? Bool "compliant").toOption == some true
    let before ← embedded ()
    IO.FS.writeFile source "* First version\n"
    let _ ← Edit.apply store doc (.attach source.toString "doc.org" "Org source" "Source")
    let some a ← attachment "doc.org" | throw (IO.userError "attachment missing")
    ensure (text a "relationship" == "Source" && text a "mimetype" == "text/x-org" &&
      (a.getObjValAs? Bool "associated").toOption == some true) s!"associated source: {a.compress}"
    ensure ((← embedded ()) == before + 1) "one embedded file added"
    -- The attachment's modification date is the file's, not the time of attaching.
    ensure (Metadata.pdfDateOfEpoch 0 == "D:19700101000000Z" &&
        Metadata.pdfDateOfEpoch 1580702706 == "D:20200203040506Z" &&
        Metadata.pdfDateOfEpoch 951782400 == "D:20000229000000Z" &&
        Metadata.pdfDateOfEpoch 1798761599 == "D:20261231235959Z")
      s!"PDF date of an epoch: {Metadata.pdfDateOfEpoch 1580702706}"
    let listed ← IO.Process.output { cmd := Tools.qpdf, args := #["--list-attachments", "--verbose", doc.toString] }
    let expected := Metadata.pdfDateOfEpoch (← source.metadata).modified.sec
    ensure ((listed.stdout.splitOn s!"modification date: {expected}").length > 1)
      s!"attachment's date {expected}: {listed.stdout}"
    -- Attached under another name than the file's: that name is the one viewers show.
    let _ ← Edit.apply store doc (.attach source.toString "renamed.org" "" "")
    let renamed ← IO.Process.output { cmd := Tools.qpdf, args := #["--list-attachments", "--verbose", doc.toString] }
    ensure ((renamed.stdout.splitOn "preferred name: renamed.org").length > 1 &&
        (renamed.stdout.splitOn "/UF -> renamed.org").length > 1)
      s!"attachment's file name: {renamed.stdout}"
    let _ ← Edit.apply store doc (.detach "renamed.org")
    -- Replaced (as an export does again): the first version leaves the file.
    IO.FS.writeFile source "* Second version\n"
    let _ ← Edit.apply store doc (.attach source.toString "doc.org" "Org source" "Source")
    ensure ((← embedded ()) == before + 1) "a replaced associated file stays inside the PDF"
    -- PDF/A-4f requires a relationship: attaching without one names it Unspecified.
    let _ ← Edit.apply store doc (.attach source.toString "notes.org" "" "")
    let some n ← attachment "notes.org" | throw (IO.userError "second attachment missing")
    ensure (text n "relationship" == "Unspecified") s!"PDF/A-4f default relationship: {n.compress}"
    for flavour in ["4f", "ua2"] do
      ensure (← compliant flavour) s!"{flavour} with associated files"
    -- Removed: gone from the file, with no null left in /AF.
    let _ ← Edit.apply store doc (.detach "doc.org")
    let _ ← Edit.apply store doc (.detach "notes.org")
    ensure ((← embedded ()) == before && (← attachment "doc.org").isNone) "removed associated files stay inside the PDF"
    for flavour in ["4f", "ua2"] do
      ensure (← compliant flavour) s!"{flavour} after removing associated files"
    for _ in [0:7] do let _ ← Edit.undo store doc
    ensure ((← IO.FS.readBinFile doc) == original) "undo restores the original bytes"
    let rejected := fun (op : Edit.Operation) => match op.validate 3 with | .error _ => true | .ok _ => false
    ensure (rejected (.attach source.toString "doc.org" "" "Origin")) "unknown relationship accepted"
    -- PDF/A-1 allows no attachments, PDF/A-2 only PDF/A ones: refused, not broken.
    let plain := dir / "plain.pdf"
    IO.FS.writeFile plain Fixtures.reader
    for part in [1, 2] do
      let archival := dir / s!"pdfa-{part}.pdf"
      let made ← IO.Process.output {
        cmd := Tools.ocrmypdf
        args := #["--skip-text", "--output-type", s!"pdfa-{part}", "--quiet", plain.toString, archival.toString] }
      ensure (made.exitCode == 0) s!"ocrmypdf PDF/A-{part}: {made.stderr}"
      let kept ← IO.FS.readBinFile archival
      let refused ← try
          let _ ← Edit.apply { root := dir / s!"store-a{part}" } archival (.attach source.toString "doc.org" "" "Source")
          pure false
        catch _ => pure true
      ensure (refused && (← IO.FS.readBinFile archival) == kept) s!"Org source attached to PDF/A-{part}"
    -- A PDF/A-2 attachment may go into a PDF/A-2 document.
    let _ ← Edit.apply { root := dir / "store-a2" } (dir / "pdfa-2.pdf")
      (.attach (dir / "pdfa-1.pdf").toString "earlier.pdf" "" "")
    ensure (((← Validate.run (dir / "pdfa-2.pdf").toString "2b").getObjValAs? Bool "compliant").toOption == some true)
      "PDF/A-2b with a PDF/A-1 attachment"
  IO.println "PASS associated files: relationship, MIME type, /AF; replaced and removed files leave nothing behind; PDF/A-4f and PDF/UA-2 kept; PDF/A-1 and -2 refuse non-PDF/A attachments"

/-- What qpdf offers for whole documents beyond its transformations: copying
    attachments and encryption, the size and quality of images, the version. -/
def testCopiesImagesVersion : IO Unit := do
  withScratchDir fun dir => do
    let some fixture ← IO.getEnv "VELLUMORY_PDFA4_FIXTURE"
      | throw <| IO.userError "VELLUMORY_PDFA4_FIXTURE is not set (nix develop provides it)"
    let store : Edit.Store := { root := dir / "store" }
    let fresh := fun (name : String) => do
      IO.FS.writeFile (dir / name) Fixtures.reader
      return dir / name
    let refusal := fun (path : System.FilePath) (op : Edit.Operation) (password : String) => do
      let kept ← IO.FS.readBinFile path
      let said ← try let _ ← Edit.apply store path op password; pure "" catch e => pure e.toString
      ensure (!said.isEmpty && (← IO.FS.readBinFile path) == kept) s!"{op.label} is refused and leaves the file"
      return said
    let says := fun (text part : String) => decide ((text.splitOn part).length > 1)
    let infoOf := fun (path : System.FilePath) (password : String) => do
      IO.ofExcept (Json.parse (← Native.info (← Native.openDocument (← IO.FS.readBinFile path) password)))
    let keys := fun (path : System.FilePath) => do
      return (((← infoOf path "").getObjValAs? (Array Json) "attachments").toOption.getD #[]).filterMap
        fun a => (a.getObjValAs? String "key").toOption
    -- Attachments, from a document that needs a password, twice: the second
    -- time their names are taken and get the name of the file they come from.
    let source ← fresh "source.pdf"
    let target ← fresh "target.pdf"
    let note := dir / "note.txt"
    IO.FS.writeFile note "A note\n"
    ensure (says (← refusal target (.copyAttachments source.toString "" "") "") "has no attachments") "nothing to copy"
    let _ ← Edit.apply store source (.attach note.toString "note.txt" "" "")
    let _ ← Edit.apply store source (.attach note.toString "data.txt" "" "Data")
    let _ ← Edit.apply store source (.encrypt "s3cret-user" "s3cret-owner" "low" "none" false true)
    let _ ← refusal target (.copyAttachments source.toString "wrong" "") ""
    let _ ← Edit.apply store target (.copyAttachments source.toString "s3cret-user" "")
    ensure ((← keys target).size == 2) s!"both copied: {← keys target}"
    let _ ← Edit.apply store target (.copyAttachments source.toString "s3cret-user" "")
    ensure ((← keys target).contains "source-note.txt" && (← keys target).size == 4)
      s!"copied again under other names: {← keys target}"
    let _ ← refusal target (.copyAttachments source.toString "s3cret-user" "source-") ""
    let associated := (((← infoOf target "").getObjValAs? (Array Json) "attachments").toOption.getD #[]).filter
      fun a => (a.getObjValAs? Bool "associated").toOption == some true
    ensure (associated.size == 2) s!"what named a relationship is associated: {associated.size}"
    -- Into PDF/A-4f, where each needs a relationship.
    let modern := dir / "a4.pdf"
    IO.FS.writeBinFile modern (← IO.FS.readBinFile s!"{fixture}/doc.pdf")
    let _ ← Edit.apply store modern (.copyAttachments source.toString "s3cret-user" "")
    ensure (((← Validate.run modern.toString "4f").getObjValAs? Bool "compliant").toOption == some true)
      "PDF/A-4f with copied attachments"
    ensure (says (← refusal modern (.setVersion "1.7") "") "PDF 2.0") "PDF/A-4 stays PDF 2.0"
    -- The encryption of another document: its password, permissions, and the
    -- metadata it leaves readable.
    let encryption := fun (path : System.FilePath) (password : String) => do
      let out ← IO.Process.output { cmd := Tools.qpdf, args := #[s!"--password={password}", "--show-encryption", path.toString] }
      return out.stdout
    let _ ← Edit.apply store target (.copyEncryption source.toString "s3cret-user")
    ensure ((← encryption target "s3cret-user") == (← encryption source "s3cret-user") &&
      says (← encryption target "s3cret-user") "R = 6") "encrypted as the other document"
    let readable := fun (path : System.FilePath) => do
      -- The encryption dictionary itself is never encrypted or compressed.
      let bytes ← IO.FS.readBinFile path
      return says (String.ofList (bytes.toList.map fun b => Char.ofNat b.toNat)) "/EncryptMetadata false"
    ensure ((← readable source) && (← readable target)) "the metadata stay readable"
    let bare ← fresh "bare.pdf"
    ensure (says (← refusal target (.copyEncryption bare.toString "") "s3cret-user") "is not encrypted")
      "copying no encryption does not remove any"
    -- A version the encryption is too new for: refused, neither ignored nor decrypted.
    ensure (says (← refusal target (.setVersion "1.4") "s3cret-user") "encryption") "too early for the encryption"
    let mut recorded := ""
    for entry in ← (dir / "store" / "history").readDir do recorded := recorded ++ (← IO.FS.readFile entry.path)
    ensure (!says recorded "s3cret") "no password in the history"
    ensure ((← (dir / "store" / "tmp").readDir).isEmpty) "no secret files left behind"
    -- The version, down and up, though the catalog names another one.
    let plain := dir / "version.pdf"
    IO.FS.writeFile plain (Fixtures.reader.replace "/Type /Catalog" "/Type /Catalog /Version /1.7")
    for version in ["1.4", "2.0", "1.0", "1.7"] do
      let _ ← Edit.apply store plain (.setVersion version)
      let said := ((← infoOf plain "").getObjValAs? String "version").toOption
      ensure (said == some version) s!"version {version}: {said}"
    ensure (match Edit.Operation.validate 3 (.setVersion "abc") with | .error _ => true | .ok _ => false)
      "a version that is none"
    -- Images: smaller with less quality, untouched below the smallest size.
    let image := dir / "image.pdf"
    let hex := "0123456789abcdef".toList.toArray
    let pixels := String.ofList <| (List.range (200 * 200)).flatMap fun i =>
      let value := (i % 200 + i / 200 + (i * 7919 % 13)) % 256
      [hex[value / 16]!, hex[value % 16]!]
    IO.FS.writeFile image s!"%PDF-1.4
1 0 obj <</Type /Catalog /Pages 2 0 R>> endobj
2 0 obj <</Type /Pages /Kids [3 0 R] /Count 1>> endobj
3 0 obj <</Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /Contents 4 0 R /Resources <</XObject <</I 5 0 R>>>>>> endobj
4 0 obj <</Length 26>> stream
200 0 0 200 0 0 cm /I Do
endstream endobj
5 0 obj <</Type /XObject /Subtype /Image /Width 200 /Height 200 /BitsPerComponent 8 /ColorSpace /DeviceGray /Filter /ASCIIHexDecode /Length {pixels.length}>> stream
{pixels}
endstream endobj
trailer <</Root 1 0 R /Size 6>>
startxref
0
%%EOF
"
    let sizeWith := fun (quality smallest : Nat) => do
      let copy := dir / s!"image-{quality}-{smallest}.pdf"
      IO.FS.writeBinFile copy (← IO.FS.readBinFile image)
      let _ ← Edit.apply store copy (.recompressImages quality smallest)
      let jpeg := says (← IO.Process.output
        { cmd := Tools.qpdf, args := #["--json", "--json-key=qpdf", "--json-stream-data=none", copy.toString] }).stdout
        "/DCTDecode"
      return ((← IO.FS.readBinFile copy).size, jpeg)
    let (low, lowJpeg) ← sizeWith 20 128
    let (high, highJpeg) ← sizeWith 90 128
    let (_, small) ← sizeWith 20 201
    ensure (lowJpeg && highJpeg && low < high) s!"quality 20: {low} bytes, 90: {high}"
    ensure (!small) "an image below the smallest size is left alone"
  IO.println "PASS copied attachments and encryption, readable metadata, image quality and size, PDF version; what would silently decrypt or do nothing is refused"

def testStampAndEncryption : IO Unit := do
  withScratchDir fun dir => do
    let store : Edit.Store := { root := dir / "store" }
    let doc := dir / "doc.pdf"
    let stamp := dir / "stamp.pdf"
    IO.FS.writeFile doc Fixtures.reader
    IO.FS.writeFile stamp Fixtures.reader
    let textOf := fun (page : Nat) (password : String) => do
      Native.pageText (← Native.openDocument (← IO.FS.readBinFile doc) password) page.toUInt32
    -- The stamp's first page is drawn on pages 2 and 3, over and then under.
    let _ ← Edit.apply store doc (.stamp stamp.toString false "2-z")
    ensure (((← textOf 1 "").splitOn "Vellumory / 1").length == 2 && ((← textOf 0 "").splitOn "Vellumory / 1").length == 2)
      "stamped onto pages 2-z only"
    let _ ← Edit.undo store doc
    let _ ← Edit.apply store doc (.stamp stamp.toString true "1")
    ensure (((← textOf 0 "").splitOn "Vellumory / 1").length == 3) "underlay on page 1"
    let _ ← Edit.undo store doc
    ensure ((← IO.FS.readFile doc) == Fixtures.reader) "undo restores the unstamped document"
    let rejected := fun (op : Edit.Operation) => match op.validate 3 with | .error _ => true | .ok _ => false
    ensure (rejected (.stamp stamp.toString false "all") && rejected (.stamp "" false "1-z")) "stamp validation"
    -- AES-256: the result opens only with the password; no password is recorded.
    let user := "s3cret-user"
    let owner := "s3cret-owner"
    let _ ← Edit.apply store doc (.encrypt user owner "low" "none" false)
    let locked ← (Native.openDocument (← IO.FS.readBinFile doc) "").toBaseIO
    ensure (match locked with | .error _ => true | .ok _ => false) "encrypted: no password, no document"
    ensure (((← textOf 0 user).splitOn "Continuous").length > 1) "the password to open opens it"
    let mut recorded := ""
    for entry in ← (dir / "store" / "history").readDir do
      recorded := recorded ++ (← IO.FS.readFile entry.path)
    ensure (!(recorded.splitOn "s3cret").length > 1) "no password in the history"
    ensure ((← (dir / "store" / "tmp").readDir).isEmpty) "no secret files left behind"
    ensure (rejected (.encrypt "a" "a" "full" "all" true) && rejected (.encrypt "a" "" "full" "all" true) &&
      rejected (.encrypt "a" "b" "some" "all" true)) "encryption validation"
    -- An encrypted document is edited like any other and stays as encrypted:
    -- with permissions only (as many published ones are), and with a password.
    let encryption := fun (file : System.FilePath) (password : String) => do
      let qpdf ← Shell.locate Tools.qpdf
      let out ← IO.Process.output
        { cmd := qpdf, args := #[s!"--password={password}", "--show-encryption", file.toString] }
      return out.stdout
    -- Single permissions, which qpdf's levels cannot say: annotations and
    -- forms, but no assembly.
    let single := dir / "single.pdf"
    IO.FS.writeFile single Fixtures.reader
    let _ ← Edit.apply store single (.encrypt "" owner "full" "form+annotate" true)
    let granted ← encryption single ""
    ensure ((granted.splitOn "modify forms: allowed").length == 2 &&
        (granted.splitOn "modify annotations: allowed").length == 2 &&
        (granted.splitOn "modify document assembly: not allowed").length == 2 &&
        (granted.splitOn "modify other: not allowed").length == 2) s!"single permissions: {granted}"
    ensure (rejected (.encrypt "a" "b" "full" "form+form" true) && rejected (.encrypt "a" "b" "full" "form+all" true) &&
      rejected (.encrypt "a" "b" "full" "" true)) "single permissions are checked"
    for (name, open_) in [("restricted.pdf", ""), ("locked.pdf", user)] do
      let file := dir / name
      IO.FS.writeFile file Fixtures.reader
      let _ ← Edit.apply store file (.encrypt open_ owner "low" "annotate" false)
      let before ← encryption file open_
      ensure ((before.splitOn "print high resolution: not allowed").length == 2) s!"{name}: restricted"
      let sizes := fun (path : System.FilePath) => do
        Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile path) open_)
      let operations : Array Edit.Operation := #[.rotate #[1] 90, .compress, .linearize,
        .annotate 1 "Text" #[] #[50, 50, 70, 70] #[1, 1, 0] "A note" "" 0, .metadata #[("title", "Locked")] #[] "",
        .stamp stamp.toString false "2-z", .attach stamp.toString "s.pdf" "" "", .select #[1, 2], .setLabels #["1:r"]]
      for op in operations do
        let start ← IO.FS.readBinFile file
        let _ ← Edit.apply store file op open_
        ensure ((← IO.FS.readBinFile file) != start) s!"{name}: {op.label} changed it"
        ensure ((← encryption file open_) == before && (← encryption file owner).length > 0)
          s!"{name}: encrypted as before after {op.label}"
        if op matches .linearize then
          let qpdf ← Shell.locate Tools.qpdf
          let checked ← IO.Process.output
            { cmd := qpdf, args := #[s!"--password={open_}", "--check-linearization", file.toString] }
          ensure (checked.exitCode == 0 && (checked.stdout.splitOn "no linearization errors").length == 2)
            s!"{name}: still linearized: {checked.stdout}{checked.stderr}"
        -- Undo gives back the very bytes, though encrypting anew gives others.
        let after ← IO.FS.readBinFile file
        let _ ← Edit.undo store file
        ensure ((← IO.FS.readBinFile file) == start) s!"{name}: {op.label} undone"
        let _ ← Edit.redo store file
        ensure ((← IO.FS.readBinFile file) == after) s!"{name}: {op.label} redone"
      ensure ((← sizes file).size == 2) s!"{name}: two pages kept"
      let _ ← Edit.apply store file (.transform "remove-restrictions") open_
      ensure (!(← Edit.isEncrypted file.toString)) s!"{name}: encryption removed on request"
      -- New documents made from it are encrypted as it is.
      let _ ← Edit.undo store file
      let part := dir / s!"part-{name}"
      Edit.runQpdfLike file.toString open_ #[file.toString, "--pages", "--file=.", "--range=1", "--", part.toString]
      ensure ((← sizes part).size == 1 && (← encryption part open_) == before) s!"{name}: an exported page"
      -- qpdf by itself would leave the parts of a split document unencrypted.
      Edit.runQpdfLike file.toString open_ #["--split-pages=1", file.toString, (dir / s!"%d-{name}").toString]
      for number in ["1", "2"] do
        let part := dir / s!"{number}-{name}"
        ensure ((← sizes part).size == 1 && (← encryption part open_) == before) s!"{name}: part {number} of a split"
      ensure ((← (dir / "store" / "tmp").readDir).isEmpty) s!"{name}: no readable copy left behind"
    let refused ← try let _ ← Edit.apply store (dir / "locked.pdf") (.rotate #[1] 90); pure false catch _ => pure true
    ensure refused "without its password a document is not edited"
    let mut kept := ""
    for entry in ← (dir / "store" / "history").readDir do
      kept := kept ++ (← IO.FS.readFile entry.path)
    ensure ((kept.splitOn "s3cret").length == 1) "no password in any history"
    -- Decryption with the password, then back through the history.
    let _ ← Edit.apply store doc (.decrypt user)
    ensure (((← textOf 0 "").splitOn "Continuous").length > 1) "decrypted"
    ensure ((← (dir / "store" / "tmp").readDir).isEmpty) "no password file left behind"
    let _ ← Edit.undo store doc
    let _ ← Edit.undo store doc
    ensure ((← IO.FS.readFile doc) == Fixtures.reader) "undo returns to the original bytes"
    -- A document that needs a password and has no history yet: the history
    -- starts without a page count, and decryption with the password works.
    let _ ← Edit.apply store doc (.encrypt user owner "low" "none" false)
    let fresh : Edit.Store := { root := dir / "store-fresh" }
    let enc := dir / "enc.pdf"
    IO.FS.writeBinFile enc (← IO.FS.readBinFile doc)
    let _ ← Edit.undo store doc
    let listed ← Edit.history fresh enc
    ensure ((listed.compress.splitOn "needs a password").length > 1) "history of a locked document"
    let _ ← Edit.apply fresh enc (.decrypt user)
    let opened ← (Native.openDocument (← IO.FS.readBinFile enc) "").toBaseIO
    ensure (match opened with | .ok _ => true | .error _ => false) "decrypted without an earlier history"
    -- A snapshot damaged on disk is not the input of the next edit: it is
    -- written again from the file, which stays whole and can be undone.
    let sound := dir / "sound.pdf"
    IO.FS.writeFile sound Fixtures.reader
    let _ ← Edit.apply fresh sound (.rotate #[1] 90)
    let head ← Native.sha256 (← IO.FS.readBinFile sound)
    IO.FS.writeFile (fresh.object head) "not a document"
    let _ ← Edit.apply fresh sound (.rotate #[2] 90)
    ensure ((← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile sound) "")).size == 3)
      "an edit after a damaged snapshot keeps the document"
    let _ ← Edit.undo fresh sound
    let _ ← Edit.undo fresh sound
    ensure ((← IO.FS.readFile sound) == Fixtures.reader) "and its history still leads back"
    ensure (rejected (.setLabels #["1:r", "--", "--linearize"]) && rejected (.setLabels #["--linearize"]) &&
      !rejected (.setLabels #["1:r/1", "5:D/1/A-"])) "page-label specifications are not qpdf options"
    ensure (rejected (.annotate 1 "Text" #[] #[0, 0, (1.0 : Float) / 0, 10] #[] "x" "" 0))
      "annotation numbers are finite"
  IO.println "PASS stamps and underlays; AES-256 encryption without recorded or exposed passwords; decryption"

def testAnnotations : IO Unit := do
  withScratchDir fun dir => do
    -- Clockwise from the upper left, as selection and search quads are.
    let quads := #[42.0, 179.1, 300.0, 179.1, 300.0, 195.6, 42.0, 195.6]
    let highlight : Edit.Operation := .annotate 1 "Highlight" quads #[] #[1, 0.85, 0.2] "Line 1" "Reader" 1793166790
    let note : Edit.Operation := .annotate 2 "Text" #[] #[400, 100, 400, 100] #[] "Check this" "Reader" 1793166790
    let listOf := fun (file : System.FilePath) (page : Nat) => do
      let doc ← Native.openDocument (← IO.FS.readBinFile file) ""
      match ← IO.ofExcept (Json.parse (← Native.annotations doc page.toUInt32)) with
      | .arr a => return a
      | _ => return #[]
    -- Add, edit, delete, each recorded; the same edit of the same bytes is the same object.
    let doc := dir / "doc.pdf"
    IO.FS.writeFile doc Fixtures.reader
    let store : Edit.Store := { root := dir / "store" }
    let first ← Edit.apply store doc highlight
    let found ← listOf doc 0
    ensure (found.size == 1 && (found[0]!.getObjValAs? String "type").toOption == some "Highlight" &&
      (found[0]!.getObjValAs? String "contents").toOption == some "Line 1") s!"highlight: {(Json.arr found).compress}"
    let again := dir / "again.pdf"
    IO.FS.writeFile again Fixtures.reader
    let second ← Edit.apply { root := dir / "store2" } again highlight
    let hashOf := fun (j : Json) => ((j.getObjValD "node").getObjValAs? String "hash").toOption
    ensure (hashOf first == hashOf second && (hashOf first).isSome) "deterministic annotation"
    -- The quads come back as given, and the highlight covers exactly them.
    let back := (found[0]!.getObjValAs? (Array (Array Float)) "quads").toOption.getD #[]
    ensure (back.size == 1 && (back[0]!.zip quads).all (fun (a, b) => (a - b).abs < 0.05))
      s!"quads round trip: {(Json.arr (back.map fun q => Json.arr (q.map .num))).compress}"
    let rgbOf := fun (bytes : ByteArray) => do
      return ppmPixels (← Native.render (← Native.openDocument bytes "") 0 612 0 792)
    let rgb ← rgbOf (← IO.FS.readBinFile doc)
    let plain ← rgbOf Fixtures.reader.toUTF8
    let sample := fun (image : ByteArray) (x y : Nat) => (image[3 * (y * 612 + x)]!.toNat,
      image[3 * (y * 612 + x) + 1]!.toNat, image[3 * (y * 612 + x) + 2]!.toNat)
    let pixel := sample rgb
    -- A point inside the band where the page has no ink.
    let blank := (List.range 240).find? (fun i => let (r, g, b) := sample plain (50 + i) 186; r > 245 && g > 245 && b > 245)
    let x := 50 + blank.getD 0
    let (r, g, b) := pixel x 186
    ensure (r > 200 && g > 160 && b < 120) s!"highlight colour inside the band: {(r, g, b)}"
    let (r, g, b) := pixel 250 172
    ensure (r > 240 && g > 240 && b > 240) s!"nothing above the line: {(r, g, b)}"
    let object := (found[0]!.getObjValAs? Nat "object").toOption.getD 0
    let _ ← Edit.apply store doc (.annotationEdit 1 object "Revised" 1793170000)
    ensure (((← listOf doc 0)[0]!.getObjValAs? String "contents").toOption == some "Revised") "edited"
    let object := (((← listOf doc 0)[0]!).getObjValAs? Nat "object").toOption.getD 0
    let _ ← Edit.apply store doc (.annotationDelete 1 object)
    ensure ((← listOf doc 0).isEmpty) "deleted"
    let rejected := fun (op : Edit.Operation) => match op.validate 3 with | .error _ => true | .ok _ => false
    ensure (rejected (.annotate 4 "Highlight" quads #[] #[] "" "" 0) && rejected (.annotate 1 "Ink" quads #[] #[] "" "" 0) &&
      rejected (.annotate 1 "Highlight" #[1, 2, 3] #[] #[] "" "" 0) && rejected (.annotate 1 "Text" #[] #[] #[] "" "" 0) &&
      rejected (.annotate 1 "Underline" quads #[] #[2, 0, 0] "" "" 0)) "annotation validation"
    -- PDF/A: annotations keep conforming documents conforming; PDF/A-1 refuses highlights.
    let original := dir / "original.pdf"
    IO.FS.writeFile original Fixtures.reader
    for (part, flavour, ops) in [(2, "2b", #[highlight, note]),
        (1, "1b", #[.annotate 1 "Underline" quads #[] #[0.1, 0.45, 0.9] "Line 1" "Reader" 1793166790, note])] do
      let archival := dir / s!"pdfa-{part}.pdf"
      let made ← IO.Process.output {
        cmd := Tools.ocrmypdf
        args := #["--skip-text", "--output-type", s!"pdfa-{part}", "--quiet", original.toString, archival.toString] }
      ensure (made.exitCode == 0) s!"ocrmypdf PDF/A-{part}: {made.stderr}"
      for op in ops do
        let copy := dir / s!"pdfa-{part}-annotated.pdf"
        IO.FS.writeBinFile copy (← IO.FS.readBinFile archival)
        let _ ← Edit.apply { root := dir / s!"store-a{part}" } copy op
        ensure (((← Validate.run copy.toString flavour).getObjValAs? Bool "compliant").toOption == some true)
          s!"PDF/A-{flavour} after {op.label}"
      let copy := dir / "pdfa-1-highlight.pdf"
      if part == 1 then
        IO.FS.writeBinFile copy (← IO.FS.readBinFile archival)
        let refused ← (Edit.apply { root := dir / "store-h" } copy highlight).toBaseIO
        ensure (match refused with | .error _ => true | .ok _ => false) "PDF/A-1 refuses a highlight"
        ensure ((← IO.FS.readBinFile copy) == (← IO.FS.readBinFile archival)) "and leaves the file as it was"
  IO.println "PASS annotations: add, edit, delete, deterministic; PDF/A-1b and -2b kept, PDF/A-1 highlights refused"

/-- A page whose highlight was drawn by another tool: its appearance is a blue
    box, though its colour entry says yellow, so a regenerated appearance shows. -/
def foreignHighlight : String :=
  Fixtures.document #[
    "<< /Type /Catalog /Pages 2 0 R >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Annots [4 0 R] >>",
    "<< /Type /Annot /Subtype /Highlight /Rect [100 600 300 640] /QuadPoints [100 640 300 640 100 600 300 600] /C [1 1 0] /F 4 /AP << /N 5 0 R >> >>",
    "<< /Type /XObject /Subtype /Form /BBox [100 600 300 640] /Length 27 >>\nstream\n0 0 1 rg 100 600 200 40 re f\nendstream"]

def testAnnotationStyleAndMove : IO Unit := do
  withScratchDir fun dir => do
    let listOf := fun (file : System.FilePath) (page : Nat) => do
      let doc ← Native.openDocument (← IO.FS.readBinFile file) ""
      match ← IO.ofExcept (Json.parse (← Native.annotations doc page.toUInt32)) with
      | .arr a => return a
      | _ => return #[]
    let numbers := fun (j : Json) (key : String) => (j.getObjValAs? (Array Float) key).toOption.getD #[]
    let near := fun (a b : Array Float) => a.size == b.size && (a.zip b).all fun (x, y) => (x - y).abs < 0.05
    let pixelsOf := fun (file : System.FilePath) => do
      return ppmPixels (← Native.render (← Native.openDocument (← IO.FS.readBinFile file) "") 0 612 0 792)
    let sample := fun (image : ByteArray) (x y : Nat) => (image[3 * (y * 612 + x)]!.toNat,
      image[3 * (y * 612 + x) + 1]!.toNat, image[3 * (y * 612 + x) + 2]!.toNat)
    -- Moved: every coordinate, and the appearance its tool drew (blue, not a new yellow one).
    let foreign := dir / "foreign.pdf"
    IO.FS.writeFile foreign foreignHighlight
    let store : Edit.Store := { root := dir / "store" }
    let before := (← listOf foreign 0)[0]!
    let object := (before.getObjValAs? Nat "object").toOption.getD 0
    let _ ← Edit.apply store foreign (.annotationMove 1 object 50 100 1793170000)
    let after := (← listOf foreign 0)[0]!
    ensure (near (numbers after "rect") ((numbers before "rect").mapIdx fun i v => v + if i % 2 == 0 then 50 else 100))
      s!"moved rectangle: {(numbers before "rect")} → {(numbers after "rect")}"
    let quadsOf := fun (j : Json) => ((j.getObjValAs? (Array (Array Float)) "quads").toOption.getD #[]).flatten
    ensure (near (quadsOf after) ((quadsOf before).mapIdx fun i v => v + if i % 2 == 0 then 50 else 100))
      s!"moved quads: {quadsOf before} → {quadsOf after}"
    let image ← pixelsOf foreign
    let (r, g, b) := sample image 250 272
    ensure (r < 60 && g < 60 && b > 200) s!"the original appearance at the new place: {(r, g, b)}"
    let (r, g, b) := sample image 120 172
    ensure (r > 240 && g > 240 && b > 240) s!"nothing left at the old place: {(r, g, b)}"
    -- On a page turned 90°, a move is still right and down as the reader sees it.
    let doc := dir / "doc.pdf"
    IO.FS.writeFile doc Fixtures.reader
    let _ ← Edit.apply store doc (.annotate 2 "Text" #[] #[400, 100, 400, 100] #[] "Check this" "Reader" 1793166790)
    let note := (← listOf doc 1)[0]!
    let object := (note.getObjValAs? Nat "object").toOption.getD 0
    let _ ← Edit.apply store doc (.annotationMove 2 object 50 30 1793170000)
    let moved := (← listOf doc 1)[0]!
    ensure (near (numbers moved "rect") ((numbers note "rect").mapIdx fun i v => v + if i % 2 == 0 then 50 else 30))
      s!"moved on a turned page: {(numbers note "rect")} → {(numbers moved "rect")}"
    -- Restyled: colour and opacity, drawn anew.
    let quads := #[42.0, 179.1, 300.0, 179.1, 300.0, 195.6, 42.0, 195.6]
    let _ ← Edit.apply store doc (.annotate 1 "Highlight" quads #[] #[1, 0.85, 0.2] "Line 1" "Reader" 1793166790)
    let object := ((← listOf doc 0)[0]!.getObjValAs? Nat "object").toOption.getD 0
    let _ ← Edit.apply store doc (.annotationStyle 1 object #[0.2, 0.4, 0.9] (some 0.5) 1793170000)
    let styled := (← listOf doc 0)[0]!
    ensure (near (numbers styled "color") #[0.2, 0.4, 0.9] && (styled.getObjValAs? Float "opacity").toOption == some 0.5)
      s!"restyled: {styled.compress}"
    let plain := ppmPixels (← Native.render (← Native.openDocument Fixtures.reader.toUTF8 "") 0 612 0 792)
    -- A point inside the band where the page has no ink.
    let x := 50 + ((List.range 240).find? fun i =>
      let (r, g, b) := sample plain (50 + i) 186; r > 245 && g > 245 && b > 245).getD 0
    let (r, g, b) := sample (← pixelsOf doc) x 186
    ensure (b > 200 && r < 200 && r < b) s!"the new colour, half covering the page: {(r, g, b)}"
    -- Refused: nothing to set, colours outside 0–1, opacity above 1, no or no finite move.
    let rejected := fun (op : Edit.Operation) => match op.validate 3 with | .error _ => true | .ok _ => false
    ensure (rejected (.annotationStyle 1 1 #[] none 0) && rejected (.annotationStyle 1 1 #[0.5, 0.5] none 0) &&
      rejected (.annotationStyle 1 1 #[2, 0, 0] none 0) && rejected (.annotationStyle 1 1 #[] (some 1.5) 0) &&
      rejected (.annotationStyle 4 1 #[0, 0, 0] none 0) && rejected (.annotationMove 1 1 0 0 0) &&
      rejected (.annotationMove 1 1 (0 / 0) 1 0) && rejected (.annotationMove 0 1 1 1 0)) "style and move validation"
    -- PDF/A: a moved and recoloured note keeps PDF/A-1b and -2b; PDF/A-1 refuses translucency.
    let original := dir / "original.pdf"
    IO.FS.writeFile original Fixtures.reader
    for (part, flavour) in [(1, "1b"), (2, "2b")] do
      let archival := dir / s!"pdfa-{part}.pdf"
      let made ← IO.Process.output {
        cmd := Tools.ocrmypdf
        args := #["--skip-text", "--output-type", s!"pdfa-{part}", "--quiet", original.toString, archival.toString] }
      ensure (made.exitCode == 0) s!"ocrmypdf PDF/A-{part}: {made.stderr}"
      let store : Edit.Store := { root := dir / s!"store-a{part}" }
      let _ ← Edit.apply store archival (.annotate 1 "Text" #[] #[400, 100, 400, 100] #[] "Check" "Reader" 1793166790)
      let object := (((← listOf archival 0).find? fun a => (a.getObjValAs? String "type").toOption == some "Text").bind
        fun a => (a.getObjValAs? Nat "object").toOption).getD 0
      let _ ← Edit.apply store archival (.annotationMove 1 object 20 20 1793170000)
      let _ ← Edit.apply store archival (.annotationStyle 1 object #[0.1, 0.45, 0.9] (if part == 1 then none else some 0.6)
        1793170000)
      ensure (((← Validate.run archival.toString flavour).getObjValAs? Bool "compliant").toOption == some true)
        s!"PDF/A-{flavour} after moving and restyling a note"
      if part == 1 then
        let kept ← IO.FS.readBinFile archival
        let refused ← (Edit.apply store archival (.annotationStyle 1 object #[] (some 0.5) 1793170000)).toBaseIO
        ensure (match refused with | .error _ => true | .ok _ => false) "PDF/A-1 refuses translucency"
        ensure ((← IO.FS.readBinFile archival) == kept) "and leaves the file as it was"
  IO.println "PASS annotation style and move: colour and opacity drawn anew; moves keep the original appearance, also on turned pages; PDF/A-1b and -2b kept"

def testSignatures : IO Unit := do
  let some fixture ← IO.getEnv "VELLUMORY_SIGNED_FIXTURE"
    | throw <| IO.userError "VELLUMORY_SIGNED_FIXTURE is not set (nix develop provides it)"
  let reportOf := fun (bytes : ByteArray) => do
    let doc ← Native.openDocument bytes ""
    let list ← IO.ofExcept (Json.parse (← Native.signatures doc))
    return ((← Native.signedCount doc).toNat, match list with | .arr a => a | _ => #[])
  let signedBytes ← IO.FS.readBinFile s!"{fixture}/signed.pdf"
  let (count, report) ← reportOf signedBytes
  let field := fun (j : Json) (k : String) => (j.getObjValAs? Bool k).toOption
  ensure (count == 1 && report.size == 1) "one signed field"
  let sig := report[0]!
  ensure (field sig "signed" == some true && field sig "intact" == some true && field sig "trusted" == some false &&
    field sig "covers_whole_file" == some true && field sig "changed_after_signing" == some false)
    s!"signature report: {sig.compress}"
  ensure ((sig.getObjValAs? String "trust_error").toOption == some "self-signed certificate") "why it is not trusted"
  ensure ((((sig.getObjValAs? String "signer").toOption.getD "").splitOn "Vellumory Test Signer").length == 2) "signer"
  ensure ((sig.getObjValAs? String "coverage").toOption == some "") s!"nothing said against its coverage: {sig.compress}"
  -- Bytes after what was signed: the signature still matches its ranges, but
  -- it no longer vouches for the file.
  let (_, appended) ← reportOf (signedBytes ++ "\n% added after signing\n".toUTF8)
  ensure (appended.size == 1 && field appended[0]! "intact" == some true
    && field appended[0]! "covers_whole_file" == some false
    && (appended[0]!.getObjValAs? String "coverage").toOption == some "bytes follow what was signed")
    s!"bytes appended to a signed file: {(Json.arr appended).compress}"
  let (count, report) ← reportOf (← IO.FS.readBinFile s!"{fixture}/unsigned.pdf")
  ensure (count == 0 && report.size == 1 && field report[0]! "signed" == some false) "an empty signature field"
  -- Trusting the test certificate (OpenSSL's default store honours SSL_CERT_FILE).
  let app := (← IO.appPath).parent.get! / "vellumory"
  let trusted ← IO.Process.output {
    cmd := app.toString, args := #["signatures", s!"{fixture}/signed.pdf"]
    env := #[("SSL_CERT_FILE", some s!"{fixture}/cert.pem")] }
  ensure ((trusted.stdout.splitOn "\"trusted\":true").length == 2) s!"trusted with its certificate: {trusted.stdout}"
  -- An edit rewrites the file, which breaks the signature; undo brings it back.
  withScratchDir fun dir => do
    let doc := dir / "signed.pdf"
    IO.FS.writeBinFile doc signedBytes
    let store : Edit.Store := { root := dir / "store" }
    let _ ← Edit.apply store doc (.rotate #[1] 90)
    let (_, after) ← reportOf (← IO.FS.readBinFile doc)
    ensure (after.size == 1 && field after[0]! "intact" == some false) s!"broken by the edit: {(Json.arr after).compress}"
    let _ ← Edit.undo store doc
    ensure ((← IO.FS.readBinFile doc) == signedBytes) "undo restores the signed bytes"
    let (_, restored) ← reportOf (← IO.FS.readBinFile doc)
    ensure (field restored[0]! "intact" == some true) "and the signature is intact again"
  IO.println "PASS signatures: integrity, trust and its reason, signer; broken by edits, restored by undo"

/-- Text written on the page (FreeText): as large as its text, in its colour,
    its font embedded, so PDF/A documents stay PDF/A, also once changed. -/
def testFreeText : IO Unit := do
  withScratchDir fun dir => do
    let listOf := fun (file : System.FilePath) (page : Nat) => do
      let doc ← Native.openDocument (← IO.FS.readBinFile file) ""
      match ← IO.ofExcept (Json.parse (← Native.annotations doc page.toUInt32)) with
      | .arr a => return a
      | _ => return #[]
    let numbers := fun (j : Json) (key : String) => (j.getObjValAs? (Array Float) key).toOption.getD #[]
    let text : Edit.Operation := .annotate 1 "FreeText" #[] #[100, 300, 100, 300] #[0.8, 0.1, 0.1] "Inline remark"
      "Reader" 1793166790 14
    let doc := dir / "doc.pdf"
    IO.FS.writeFile doc Fixtures.reader
    let store : Edit.Store := { root := dir / "store" }
    let _ ← Edit.apply store doc text
    let found := (← listOf doc 0).find? fun a => (a.getObjValAs? String "type").toOption == some "FreeText"
    let some free := found | throw <| IO.userError "no FreeText annotation"
    let rect := numbers free "rect"
    ensure ((rect[0]! - 100).abs < 0.5 && (rect[1]! - 300).abs < 0.5 && rect[2]! - rect[0]! > 60 &&
      rect[3]! - rect[1]! > 14 && rect[3]! - rect[1]! < 30) s!"sized to its text: {rect}"
    ensure ((free.getObjValAs? String "contents").toOption == some "Inline remark" &&
      (numbers free "color").size == 3 && (numbers free "color")[0]! > 0.7) s!"text and colour: {free.compress}"
    -- Drawn in its colour inside its box.
    let image := ppmPixels (← Native.render (← Native.openDocument (← IO.FS.readBinFile doc) "") 0 612 0 792)
    let red := (List.range ((rect[2]! - rect[0]!).toUInt64.toNat)).any fun dx =>
      (List.range ((rect[3]! - rect[1]!).toUInt64.toNat)).any fun dy =>
        let i := 3 * ((300 + dy) * 612 + 100 + dx)
        image[i]!.toNat > 150 && image[i + 1]!.toNat < 90 && image[i + 2]!.toNat < 90
    ensure red "the text is drawn in red inside its box"
    -- Longer text, a wider box from the same corner.
    let object := (free.getObjValAs? Nat "object").toOption.getD 0
    let _ ← Edit.apply store doc (.annotationEdit 1 object "Inline remark, now somewhat longer" 1793170000)
    let wider := numbers ((← listOf doc 0).find? fun a => (a.getObjValAs? Nat "object").toOption == some object).get!
      "rect"
    ensure ((wider[0]! - rect[0]!).abs < 0.5 && wider[2]! - wider[0]! > rect[2]! - rect[0]! + 40)
      s!"grown with its text: {rect} → {wider}"
    let rejected := fun (op : Edit.Operation) => match op.validate 3 with | .error _ => true | .ok _ => false
    ensure (rejected (.annotate 1 "FreeText" #[] #[1, 1, 1, 1] #[] " " "" 0) &&
      rejected (.annotate 1 "FreeText" #[] #[] #[] "Text" "" 0) &&
      rejected (.annotate 1 "FreeText" #[] #[1, 1, 1, 1] #[] "Text" "" 0 200)) "free text validation"
    -- PDF/A: added, edited and recoloured, the document stays PDF/A-1b and -2b.
    let original := dir / "original.pdf"
    IO.FS.writeFile original Fixtures.reader
    for (part, flavour) in [(1, "1b"), (2, "2b")] do
      let archival := dir / s!"pdfa-{part}.pdf"
      let made ← IO.Process.output {
        cmd := Tools.ocrmypdf
        args := #["--skip-text", "--output-type", s!"pdfa-{part}", "--quiet", original.toString, archival.toString] }
      ensure (made.exitCode == 0) s!"ocrmypdf PDF/A-{part}: {made.stderr}"
      let store : Edit.Store := { root := dir / s!"store-a{part}" }
      let _ ← Edit.apply store archival text
      let compliant := fun (step : String) => do
        ensure (((← Validate.run archival.toString flavour).getObjValAs? Bool "compliant").toOption == some true)
          s!"PDF/A-{flavour} after {step}"
      compliant "adding text"
      let object := (((← listOf archival 0).find? fun a => (a.getObjValAs? String "type").toOption == some "FreeText").bind
        fun a => (a.getObjValAs? Nat "object").toOption).getD 0
      let _ ← Edit.apply store archival (.annotationEdit 1 object "Revised remark" 1793170000)
      let _ ← Edit.apply store archival (.annotationStyle 1 object #[0.1, 0.3, 0.8] none 1793170000)
      compliant "editing and recolouring text"
  IO.println "PASS free text: sized to its text, drawn in its colour, grown when edited; font embedded, PDF/A-1b and -2b kept"

/-- MOBI books and Office documents open through MuPDF itself: no converter. -/
def testBooksAndOffice : IO Unit := do
  ensure (Fixtures.crc32 "123456789".toUTF8 == 0xCBF43926) "CRC-32 check value"
  let textOf := fun (bytes : ByteArray) (name : String) => do
    let doc ← Native.openDocumentAs bytes name ""
    let pages ← Native.pageSizes doc
    ensure (pages.size ≥ 1) s!"{name}: no pages"
    Native.pageText doc 0
  let book ← textOf (Fixtures.mobi "<html><body><h1>Chapter One</h1><p>Call me Ishmael.</p></body></html>") "book.mobi"
  ensure ((book.splitOn "Chapter One").length > 1 && (book.splitOn "Call me Ishmael.").length > 1) s!"MOBI text: {book}"
  let report ← textOf (Fixtures.docx #["Quarterly report", "Revenue rose."]) "report.docx"
  ensure ((report.splitOn "Quarterly report").length > 1 && (report.splitOn "Revenue rose.").length > 1)
    s!"DOCX text: {report}"
  IO.println "PASS MOBI and DOCX open through MuPDF, text and pages"

def testTransforms : IO Unit := do
  let some fixture ← IO.getEnv "VELLUMORY_FORM_FIXTURE"
    | throw <| IO.userError "VELLUMORY_FORM_FIXTURE is not set (nix develop provides it)"
  let jsonOf := fun (text : String) => IO.ofExcept (Json.parse text)
  let fieldCount := fun (path : System.FilePath) => do
    match ← jsonOf (← Native.formFields (← Native.openDocument (← IO.FS.readBinFile path) "")) with
    | .arr a => return a.size
    | _ => return 0
  withScratchDir fun dir => do
    let store : Edit.Store := { root := dir / "store" }
    -- A filled form, flattened: no fields are left and the value is page text.
    let form := dir / "form.pdf"
    IO.FS.writeBinFile form (← IO.FS.readBinFile s!"{fixture}/form.pdf")
    let _ ← Edit.apply store form (.fillForm #[("fullname", "Ada Lovelace")])
    let filled ← IO.FS.readBinFile form
    let textOf := fun (path : System.FilePath) => do
      Native.pageText (← Native.openDocument (← IO.FS.readBinFile path) "") 0
    ensure ((← fieldCount form) == 4) "the form has its fields before flattening"
    let flattened ← Edit.apply store form (.transform "flatten-annotations")
    ensure ((← fieldCount form) == 0) "flattening leaves no form fields"
    ensure (((← textOf form).splitOn "Ada Lovelace").length > 1) s!"the value is page text: {← textOf form}"
    ensure ((((flattened.getObjValD "node").getObjValD "operation").getObjValAs? String "kind").toOption ==
      some "flatten-annotations") s!"the history names the transformation: {flattened.compress}"
    let _ ← Edit.undo store form
    ensure ((← IO.FS.readBinFile form) == filled) "undo restores the form, byte for byte"
    let _ ← Edit.apply store form (.transform "remove-form")
    ensure ((← fieldCount form) == 0) "removing the form leaves no fields"
    -- Rotation becomes content: the page keeps its shape, /Rotate is gone.
    let doc := dir / "doc.pdf"
    IO.FS.writeBinFile doc Fixtures.reader.toUTF8
    let _ ← Edit.apply store doc (.rotate #[1] 90)
    let rotateOf := fun (path : System.FilePath) => do
      let info ← jsonOf (← Native.pageInfo (← Native.openDocument (← IO.FS.readBinFile path) "") 0)
      return (info.getObjValAs? Nat "rotate").toOption
    let sizeOf := fun (path : System.FilePath) => do
      return (← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile path) ""))[0]!
    ensure ((← rotateOf doc) == some 90 && (← sizeOf doc) == (792.0, 612.0)) "rotated by /Rotate"
    let _ ← Edit.apply store doc (.transform "flatten-rotation")
    ensure ((← rotateOf doc) == some 0 && (← sizeOf doc) == (792.0, 612.0))
      s!"rotation flattened: /Rotate {← rotateOf doc}, size {← sizeOf doc}"
    -- Every transformation yields a document that opens with its pages.
    for (kind, _) in Edit.transforms do
      let copy := dir / s!"{kind}.pdf"
      IO.FS.writeBinFile copy Fixtures.reader.toUTF8
      let _ ← Edit.apply store copy (.transform kind)
      let pages := (← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile copy) "")).size
      ensure (pages == 3) s!"{kind}: {pages} pages"
    -- Interleaving: pages in turn from the document and from another, whose
    -- first page is turned on its side (the fixture's second page is landscape
    -- already), so the order shows in the shapes: PLP with LLP.
    let other := dir / "other.pdf"
    IO.FS.writeBinFile other Fixtures.reader.toUTF8
    let _ ← Edit.apply store other (.rotate #[1] 90)
    let shapes := fun (path : System.FilePath) => do
      let sizes ← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile path) "")
      return String.ofList (sizes.toList.map fun (w, h) => if w > h then 'L' else 'P')
    for (reverse, group, expected) in [(false, 1, "PLLLPP"), (true, 1, "PPLLPL"), (true, 2, "PLPLPL")] do
      let front := dir / s!"front-{reverse}-{group}.pdf"
      IO.FS.writeBinFile front Fixtures.reader.toUTF8
      let result ← Edit.apply store front (.interleave #[other.toString] group reverse)
      ensure ((← shapes front) == expected)
        s!"interleaved (reverse {reverse}, {group} at a time): {← shapes front}, expected {expected}; {result.compress}"
    let refused ← (Edit.apply store doc (.interleave #[] 1 false)).toBaseIO
    ensure (match refused with | .error _ => true | .ok _ => false) "interleaving with nothing is refused"
    let before ← IO.FS.readBinFile doc
    let refused ← (Edit.apply store doc (.transform "bogus")).toBaseIO
    ensure (match refused with | .error _ => true | .ok _ => false) "an unknown transformation is refused"
    ensure ((← IO.FS.readBinFile doc) == before) "and leaves the file"
  IO.println "PASS qpdf's transformations and interleaving: flatten, remove, collate, undo; unknown ones refused"

def testForms : IO Unit := do
  let some fixture ← IO.getEnv "VELLUMORY_FORM_FIXTURE"
    | throw <| IO.userError "VELLUMORY_FORM_FIXTURE is not set (nix develop provides it)"
  let original ← IO.FS.readBinFile s!"{fixture}/form.pdf"
  let fieldsOf := fun (bytes : ByteArray) => do
    match ← IO.ofExcept (Json.parse (← Native.formFields (← Native.openDocument bytes ""))) with
    | .arr a => return a
    | _ => return #[]
  let valueOf := fun (fields : Array Json) (name : String) =>
    (fields.find? fun f => (f.getObjValAs? String "name").toOption == some name).bind
      fun f => (f.getObjValAs? String "value").toOption
  let fields ← fieldsOf original
  ensure (fields.size == 4 && valueOf fields "agree" == some "Off" && valueOf fields "reference" == some "R-17")
    s!"form fields: {(Json.arr fields).compress}"
  withScratchDir fun dir => do
    let doc := dir / "form.pdf"
    IO.FS.writeBinFile doc original
    let store : Edit.Store := { root := dir / "store" }
    let fill : Edit.Operation := .fillForm #[("fullname", "Ada Lovelace"), ("agree", "Yes"), ("colour", "Green")]
    let first ← Edit.apply store doc fill
    let filled ← fieldsOf (← IO.FS.readBinFile doc)
    ensure (valueOf filled "fullname" == some "Ada Lovelace" && valueOf filled "agree" == some "Yes" &&
      valueOf filled "colour" == some "Green") s!"filled: {(Json.arr filled).compress}"
    -- The new value is drawn in its field (text extraction skips widgets, so
    -- count ink: the blank field has none inside its border).
    let rect := ((filled.find? fun f => (f.getObjValAs? String "name").toOption == some "fullname").bind
      fun f => (f.getObjValAs? (Array Float) "rect").toOption).getD #[]
    ensure (rect.size == 4) s!"the field's rectangle: {rect}"
    let ink := fun (bytes : ByteArray) => do
      let rgb := ppmPixels (← Native.render (← Native.openDocument bytes "") 0 612 0 792)
      let mut dark := 0
      for y in [(rect[1]! + 3).toUInt64.toNat:(rect[3]! - 3).toUInt64.toNat] do
        for x in [(rect[0]! + 3).toUInt64.toNat:(rect[2]! - 3).toUInt64.toNat] do
          let i := 3 * (y * 612 + x)
          if rgb[i]!.toNat + rgb[i + 1]!.toNat + rgb[i + 2]!.toNat < 300 then dark := dark + 1
      return dark
    let blank ← ink original
    let drawn ← ink (← IO.FS.readBinFile doc)
    ensure (blank == 0 && drawn > 50) s!"the value is drawn: {blank} → {drawn} dark pixels"
    let again := dir / "again.pdf"
    IO.FS.writeBinFile again original
    let second ← Edit.apply { root := dir / "store2" } again fill
    let hashOf := fun (j : Json) => ((j.getObjValD "node").getObjValAs? String "hash").toOption
    ensure (hashOf first == hashOf second && (hashOf first).isSome) "deterministic form filling"
    for (bad, why) in [(Edit.Operation.fillForm #[("reference", "R-99")], "read-only"),
                       (.fillForm #[("nonexistent", "x")], "unknown field")] do
      let before ← IO.FS.readBinFile doc
      let refused ← (Edit.apply store doc bad).toBaseIO
      ensure (match refused with | .error _ => true | .ok _ => false) s!"refuses a {why}"
      ensure ((← IO.FS.readBinFile doc) == before) s!"and leaves the file after a {why}"
    let _ ← Edit.undo store doc
    ensure ((← IO.FS.readBinFile doc) == original) "undo restores the blank form"
  IO.println "PASS forms: fields, values, choices; filling drawn on the page, deterministic, refusals, undo"

def testDiff : IO Unit := do
  let words (s : String) := (s.splitOn " ").toArray
  let script := Diff.diff id (words "the quick brown fox jumps") (words "the slow brown fox leaps high")
  let kept := script.filter fun | .keep .. => true | _ => false
  ensure (kept.length == 3) "LCS keeps the three shared words"
  ensure (Diff.olds script == (words "the quick brown fox jumps").toList) "old side reconstructs"
  ensure (Diff.news script == (words "the slow brown fox leaps high").toList) "new side reconstructs"
  -- Over budget the script is coarse but still exact.
  let coarse := Diff.diff id (words "a b c") (words "a x c") (budget := 0)
  ensure (Diff.olds coarse == ["a", "b", "c"] && Diff.news coarse == ["a", "x", "c"]) "coarse script exact"
  withScratchDir fun dir => do
    let old := dir / "old.pdf"
    let new := dir / "new.pdf"
    IO.FS.writeFile old Fixtures.reader
    -- Only the first page's line: String.replace would change every page.
    let parts := Fixtures.reader.splitOn "Line 3: text and shapes"
    IO.FS.writeFile new (parts.head! ++ "Line 3: data and shapes" ++ "Line 3: text and shapes".intercalate parts.tail!)
    let store : Edit.Store := { root := dir / "store" }
    let _ ← Edit.apply store new (.select #[1, 3])
    let result ← DocDiff.compare old.toString new.toString
    let summary := result.getObjValD "summary"
    ensure ((summary.getObjValAs? Nat "changed_pages").toOption == some 1 &&
      (summary.getObjValAs? Nat "removed_pages").toOption == some 1 &&
      (summary.getObjValAs? Nat "added_words").toOption == some 1) s!"diff summary {summary.compress}"
    let pages := (result.getObjValAs? (Array Json) "pages").toOption.getD #[]
    let changed := pages.find? fun p => (p.getObjValAs? String "status").toOption == some "changed"
    let added := changed.bind fun p => ((p.getObjValAs? (Array Json) "added").toOption.bind (·[0]?))
    ensure ((added.bind fun a => (a.getObjValAs? String "text").toOption) == some "data") "changed word"
    ensure ((added.bind fun a => (a.getObjValAs? (Array Json) "quads").toOption.map (·.size)) == some 1)
      "changed word keeps its polygon"
    -- A page turned, its words unchanged, is a changed page too.
    let turned := dir / "turned.pdf"
    IO.FS.writeFile turned Fixtures.reader
    let _ ← Edit.apply store turned (.rotate #[1] 90)
    let rotated ← DocDiff.compare old.toString turned.toString
    let summary := rotated.getObjValD "summary"
    ensure ((summary.getObjValAs? Nat "changed_pages").toOption == some 1 &&
      (summary.getObjValAs? Nat "added_words").toOption == some 0) s!"turned page: {summary.compress}"
    let page := ((rotated.getObjValAs? (Array Json) "pages").toOption.getD #[])[0]?
    let rotation (side : String) := page.bind fun p =>
      ((p.getObjVal? "geometry").toOption.bind fun g => (g.getObjVal? side).toOption.bind
        fun s => (s.getObjValAs? Nat "rotate").toOption)
    ensure (rotation "old" == some 0 && rotation "new" == some 90) "rotation 0 → 90 reported"
  IO.println "PASS sound and minimal diffs; aligned pages, changed words with polygons, turned pages"

def testSynctex : IO Unit := do
  let some dir ← IO.getEnv "VELLUMORY_SYNCTEX_FIXTURE"
    | throw <| IO.userError "VELLUMORY_SYNCTEX_FIXTURE is not set (nix develop provides it)"
  let pdf := s!"{dir}/doc.pdf"
  -- doc.tex: lines 3 and 5 are page one, line 7 follows \newpage.
  let line7 ← Native.synctexForward pdf "doc.tex" 7 0
  ensure (line7.size ≥ 1 && line7.all (·.page == 2)) s!"line 7 is on page 2: {(toJson line7).compress}"
  let line3 ← Native.synctexForward pdf s!"{dir}/doc.tex" 3 0
  let first := line3[0]!
  ensure (first.page == 1 && first.x > 100 && first.x < 200 && first.y > 100 && first.y < 160 &&
    first.width > 300 && first.height > 5 && first.height < 15) s!"line 3 box: {(toJson line3).compress}"
  let line5 ← Native.synctexForward pdf "doc.tex" 5 0
  ensure (line5.all fun b => b.page == 1 && b.y > first.y) "line 5 lies below line 3 on page one"
  ensure ((← Native.synctexForward pdf "doc.tex" 400 0).all (·.page ≥ 1)) "lines past the end stay valid"
  -- Backward: the middle of line 3's box names line 3 of doc.tex.
  let sources ← Native.synctexBackward pdf 1 (first.x + first.width / 2) (first.y + first.height / 2)
  ensure (sources.any fun s => s.file.endsWith "doc.tex" && s.line == 3) s!"backward: {(toJson sources).compress}"
  let page2 ← Native.synctexBackward pdf 2 (line7[0]!.x + 5) (line7[0]!.y + 4)
  ensure (page2.any (·.line == 7)) "backward on page two"
  let missing ← (Native.synctexForward s!"{dir}/absent.pdf" "doc.tex" 3 0).toBaseIO
  ensure (match missing with | .error _ => true | .ok _ => false) "a document without SyncTeX data is an error"
  IO.println "PASS SyncTeX forward and backward search through libsynctex"

def testGeometry : IO Unit := do
  ensure (clipBand 1000 ⟨0, 1000⟩ ⟨900, 1400⟩ == ⟨900, 1000⟩) "page end clipping"
  ensure (clipBand 1000 ⟨0, 1000⟩ ⟨1200, 1400⟩ == ⟨1000, 1000⟩) "off-page viewport"
  ensure (clipBand 0 ⟨0, 1000⟩ ⟨0, 800⟩ == ⟨0, 0⟩) "empty page"
  for height in [0:20] do
    for top in [0:25] do
      for bottom in [top:25] do
        let band := clipBand height ⟨0, height⟩ ⟨top, bottom⟩
        ensure (band.stop - band.start ≤ bottom - top) "raster work exceeds viewport"
  IO.println "PASS geometry boundaries and viewport work bounds"

def testShell : IO Unit := do
  let self ← IO.appPath
  let literals := #["a b", "$(touch should-not-exist)", "; false", "'\"\\", "a\nb", "", "λ"]
  let output ← Shell.run <| Shell.checked { program := self.toString, args := #["--echo-args"] ++ literals }
  ensure (output.stdout.trimAscii.toString == (toJson literals).compress) "argument boundaries changed"
  let nonzero ← Shell.run <| Shell.capture (command% self.toString ["--exit-seven"])
  ensure (nonzero.exitCode == 7) "exit status lost"
  -- A tool's pinned path that is gone (a moved Nix worker): the one beside the
  -- worker, then the name if PATH has it, then the usual places of a Mac.
  ensure ((← Shell.locate self.toString) == self.toString) "an existing path is kept"
  ensure ((← Shell.locate "/nix/store/gone-qpdf-12.0/bin/qpdf") == "qpdf") "a missing path becomes its name"
  IO.FS.withTempDir fun directory => do
    let gone := "/nix/store/gone-qpdf-12.0/bin/qpdf"
    for name in ["own", "path", "usual"] do
      IO.FS.createDir (directory / name)
      IO.FS.writeFile (directory / name / "qpdf") ""
    let search (own path usual : Bool) := Shell.search gone (if own then some (directory / "own") else none)
      (if path then [directory / "empty", directory / "path"] else []) (if usual then [directory / "usual"] else [])
    ensure ((← search true true true) == some (directory / "own" / "qpdf").toString) "its own tool comes first"
    ensure ((← search false true true) == some "qpdf") "then the one on PATH, by its name"
    ensure ((← search false false true) == some (directory / "usual" / "qpdf").toString) "then the usual places"
    ensure ((← search false false false) == none) "and none is none"
  let missing ← try discard <| Shell.locate "vellumory-no-such-tool"; pure ""
    catch error => pure (toString error)
  ensure ((missing.splitOn "This needs vellumory-no-such-tool").length == 2) s!"a missing tool is said plainly: {missing}"
  let rejected ← try
    let _ ← Shell.run <| Shell.checked (command% self.toString ["--exit-seven"])
    pure false
  catch _ => pure true
  ensure rejected "checked command did not propagate failure"
  let nulRejected ← try
    let _ ← Shell.run <| Shell.capture (command% self.toString ["\x00"])
    pure false
  catch _ => pure true
  ensure nulRejected "NUL argument accepted"
  withScratchDir fun dir => do
    let value ← Shell.run <| Shell.inDirectory dir <| Shell.withEnv "VELLUMORY_TEST_VALUE" "a b" <|
      Shell.checked (command% self.toString ["--echo-context"])
    ensure (value.stdout.trimAscii.toString ==
      (toJson #[dir.toString, "a b"]).compress) "cwd/environment context not applied"
  IO.println "PASS literal argv, exit codes, rejection and scoped process context"

/-- A minimal one-page PDF fixture with byte-accurate classic xref offsets.
    This is test data construction, not the application's PDF serializer. -/
def pdfFixture (brokenXref := false) : String := Id.run do
  let objects := #[
    "<< /Type /Catalog /Pages 2 0 R >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> >>"]
  let mut text := "%PDF-1.7\n"
  let mut offsets : Array Nat := #[]
  for i in [0:objects.size] do
    offsets := offsets.push text.utf8ByteSize
    text := text ++ s!"{i + 1} 0 obj\n{objects[i]!}\nendobj\n"
  let startXref := if brokenXref then 1 else text.utf8ByteSize
  text := text ++ "xref\n0 4\n0000000000 65535 f \n"
  for offset in offsets do
    let digits := toString offset
    let padding := String.ofList (List.replicate (10 - digits.length) '0')
    text := text ++ padding ++ digits ++ " 00000 n \n"
  return text ++ s!"trailer\n<< /Size 4 /Root 1 0 R >>\nstartxref\n{startXref}\n%%EOF\n"

def testPdf : IO Unit := do
  ensure ((Pdf.checkMarker "%PDF-1.7\n".toUTF8).isSome) "PDF marker rejected"
  ensure ((Pdf.checkMarker ByteArray.empty).isNone) "empty marker accepted"
  ensure ((Pdf.checkMarker "hello".toUTF8).isNone) "non-PDF marker accepted"
  ensure (Pdf.qpdfStatus 3 == .warnings) "warnings promoted to clean"
  withScratchDir fun dir => do
    let good := dir / "--literal ; $() λ.pdf"
    IO.FS.writeFile good pdfFixture
    let before ← IO.FS.readBinFile good
    let report ← Pdf.checkWithQpdf good
    ensure (report.status == .clean) s!"qpdf rejected the one-page fixture: {report.stderr}"
    ensure (before == (← IO.FS.readBinFile good)) "check modified source PDF"
    let bad := dir / "broken.pdf"
    IO.FS.writeFile bad "%PDF-1.7\nthis is not a PDF\n"
    let failure ← Pdf.checkWithQpdf bad
    ensure (failure.status == .failed) "malformed PDF accepted"
    ensure ((Pdf.checkMarker (← IO.FS.readBinFile bad)).isSome)
      "fixture must show a marker does not imply PDF validity"
    let repairable := dir / "repairable.pdf"
    IO.FS.writeFile repairable (pdfFixture true)
    let warning ← Pdf.checkWithQpdf repairable
    ensure (warning.status == .warnings && warning.exitCode == 3)
      "recoverable xref warning was not preserved"
  IO.println "PASS PDF evidence distinction, qpdf integration and source preservation"

def testCli : IO Unit := do
  let app := (← IO.appPath).parent.get! / "vellumory"
  let help ← Shell.run <| Shell.checked (command% app.toString ["--help"])
  ensure ((help.stdout.splitOn "SUBCOMMANDS").length > 1) "generated subcommand help missing"
  let good ← Shell.run <| Shell.checked (command% app.toString ["clip", "1000", "900", "1400"])
  let json := Json.parse good.stdout
  ensure (json.toOption == some (Json.mkObj [("start", toJson (900 : Nat)), ("stop", toJson (1000 : Nat))]))
    "CLI did not use clipped geometry"
  for args in #[#["clip", "bad", "0", "1"], #["clip", "10", "8", "2"], #["unknown"]] do
    let result ← Shell.run <| Shell.capture { program := app.toString, args }
    ensure (result.exitCode != 0) "invalid CLI input accepted"
  -- A document named like a page range is a document: given to qpdf
  -- positionally, 2-3 would select pages 2 and 3 of the file before it.
  withScratchDir fun dir => do
    IO.FS.writeFile (dir / "doc.pdf") Fixtures.reader
    IO.FS.writeFile (dir / "2-3") Fixtures.reader
    let pages (name : String) : IO Nat := do
      return (← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile (dir / name)) "")).size
    let _ ← Shell.run <| Shell.inDirectory dir <|
      Shell.checked (command% app.toString ["merge", "out.pdf", "doc.pdf", "2-3"])
    ensure ((← pages "out.pdf") == 6) s!"merge with a document named 2-3: {← pages "out.pdf"} pages"
    let _ ← Shell.run <| Shell.inDirectory dir <|
      Shell.checked (command% app.toString ["extract", "doc.pdf", "1,3", "two.pdf"])
    ensure ((← pages "two.pdf") == 2) "extract of pages 1 and 3"
  IO.println "PASS generated CLI parsing, help, errors, geometry and page selection by --file"

/-- Two columns, the right one's lines half a line lower than the left's: a
    drag ending between two lines of the left column, or below it, stays in
    that column (GitHub issue 2: the selection took in the right column). -/
def testSelectionColumns : IO Unit := do
  let line (x y : Nat) (text : String) := s!"BT /F1 10 Tf {x} {y} Td ({text}) Tj ET\n"
  let doc ← Native.openDocument (Fixtures.document #[
    "<< /Type /Catalog /Pages 2 0 R >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 600 400] /Resources << /Font << /F1 4 0 R >> >> /Contents 5 0 R >>",
    "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>",
    Fixtures.stream (line 40 300 "Left one alpha" ++ line 40 280 "Left two beta" ++ line 40 260 "Left three gamma" ++
      line 330 290 "Right one delta" ++ line 330 270 "Right two epsilon" ++ line 330 250 "Right three zeta")]).toUTF8 ""
  -- Points from the page's top left: the left lines' baselines are at 100,
  -- 120 and 140, the right ones' at 110, 130 and 150.
  let has (text part : String) := (text.splitOn part).length > 1
  let between ← Native.selectText doc 0 41 97 60 107 true true 0
  ensure ("Left one".isPrefixOf between.text && !has between.text "three" && !has between.text "Right")
    s!"a drag between two lines of a column stays in it: {repr between.text}"
  let below ← Native.selectText doc 0 41 97 60 152 true true 0
  ensure ((below.text.splitOn "\n").length == 3 && has below.text "two beta" && !has below.text "Right")
    s!"a drag below a column ends in its last line: {repr below.text}"
  -- On a line, the end is where the pointer is.
  let on ← Native.selectText doc 0 41 97 60 117 true true 0
  ensure (has on.text "Left one" && !has on.text "beta" && !has on.text "Right")
    s!"a drag ending on a line ends there: {repr on.text}"
  IO.println "PASS selection between and below lines stays in the column"

def testSearch : IO Unit := do
  let doc ← Native.openDocument Fixtures.reader.toUTF8 ""
  let normal ← Native.searchPage doc 0 "Vellumory" true 1000
  ensure (normal.hits.size == 1 && normal.hits[0]!.size == 1 && !normal.truncated) "title search"
  ensure ((← Native.searchPage doc 0 "vellumory" true 1000).hits.isEmpty) "case-sensitive search"
  ensure ((← Native.searchPage doc 0 "vellumory" false 1000).hits.size == 1) "case-insensitive search"
  ensure ((← Native.searchPage doc 0 "absent phrase" false 1000).hits.isEmpty) "no-match search"
  let many ← Native.searchPage doc 0 "text" false 1000
  ensure (many.hits.size == 17 && !many.truncated) "separate matches must not merge"
  let limited ← Native.searchPage doc 0 "text" false 1
  ensure (limited.hits.size == 1 && limited.truncated) "result truncation must be explicit"
  let exact ← Native.searchPage doc 0 "text" false 17
  ensure (exact.hits.size == 17 && !exact.truncated) "exact result limit is not truncation"
  let multiline ← Native.searchPage doc 0 "boundaries. Line 2:" false 1000
  ensure (multiline.hits.size == 1 && multiline.hits[0]!.size == 2) "multiline hit polygon grouping"
  let rotated ← Native.searchPage doc 1 "Vellumory" true 1000
  let cropped ← Native.searchPage doc 2 "Vellumory" true 1000
  ensure (rotated.hits.size == 1 && cropped.hits.size == 1) "rotated/cropped matches"
  let a := normal.hits[0]![0]!
  let b := rotated.hits[0]![0]!
  let c := cropped.hits[0]![0]!
  ensure ((b.x0 - (792 - a.y0)).abs < 0.001 && (b.y0 - a.x0).abs < 0.001) "rotated text quad"
  ensure ((c.x0 - (a.x0 - 22)).abs < 0.001 && (c.y0 - (a.y0 - 22)).abs < 0.001) "cropped text quad"
  let unicode ← Native.openDocument (Fixtures.document #[
    "<< /Type /Catalog /Pages 2 0 R >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 300 300] /Resources << /Font << /F1 4 0 R >> >> /Contents 5 0 R >>",
    "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>",
    Fixtures.stream "BT /F1 18 Tf 30 200 Td (caf\\351 CAF\\311) Tj ET\n"]).toUTF8 ""
  ensure ((← Native.searchPage unicode 0 "café" false 1000).hits.size == 2) "Unicode search case folding"
  ensure ((← Native.searchPage unicode 0 "café" true 1000).hits.size == 1) "Unicode case-sensitive search"
  -- TeX's older fonts draw an accent and its letter one over the other.
  let tex ← Native.openDocument (Fixtures.document #[
    "<< /Type /Catalog /Pages 2 0 R >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 300 300] /Resources << /Font << /F1 4 0 R >> >> /Contents 5 0 R >>",
    "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica /Encoding /WinAnsiEncoding >>",
    Fixtures.stream ("BT /F1 18 Tf 30 200 Td [(f) -111 (\\250) 444 (ur M) -111 (\\250) 444 (unchen)] TJ ET\n"
      ++ "BT /F1 18 Tf 30 150 Td [(gar) 0 (c) 416 (\\270) 84 (on, a \\250 u, 20 \\260C)] TJ ET\n")]).toUTF8 ""
  let read ← Native.pageText tex 0
  ensure (read.startsWith "für München") s!"accents over their letters: {read}"
  ensure (read.contains 'ç' && (read.splitOn "a ¨ u, 20 °C").length == 2) s!"accents by themselves stay: {read}"
  ensure ((← Native.searchPage tex 0 "münchen" false 10).hits.size == 1) "a word with an accent is found"
  for (page, query, limit) in #[(3, "text", 1000), (0, "", 1000), (0, "a\x00b", 1000), (0, "a", 0)] do
    let rejected ← try
      let _ ← Native.searchPage doc page query false limit
      pure false
    catch _ => pure true
    ensure rejected "invalid native search accepted"
  IO.println "PASS text search, case, Unicode, grouped polygons, rotation/crop and explicit limits"

def ppmHeader (ppm : ByteArray) : String :=
  String.fromUTF8! (ppm.extract 0 (ppm.size - (ppmPixels ppm).size))

def pixelAt (ppm : ByteArray) (width x y : Nat) : Nat × Nat × Nat :=
  let p := ppmPixels ppm
  let i := (y * width + x) * 3
  (p[i]!.toNat, p[i+1]!.toNat, p[i+2]!.toNat)

def testNative : IO Unit := do
  let textOnly ← Native.openDocument (Fixtures.reader false).toUTF8 ""
  let rich ← Native.openDocument Fixtures.reader.toUTF8 ""
  let outline ← Native.outline rich
  ensure (outline.map (·.title) == #["Reading", "Geometry", "Geometry", "Resources", "Lean website"])
    "outline titles/preorder/duplicate preservation"
  ensure (outline.map (·.depth) == #[0, 1, 1, 0, 1]) "outline hierarchy"
  ensure ((← Native.displayPreferences rich) == "  ") "no display preferences in the plain fixture"
  let asking ← Native.openDocument (Fixtures.reader (catalog := "/PageLayout /TwoColumnRight /PageMode /UseOutlines /ViewerPreferences << /Direction /R2L >> ")).toUTF8 ""
  ensure ((← Native.displayPreferences asking) == "TwoColumnRight UseOutlines R2L")
    "catalog /PageLayout, /PageMode and /Direction"
  let slide ← Native.openDocument (Fixtures.document #["<< /Type /Catalog /Pages 2 0 R >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 200 100] /Dur 3.5 /Trans << /S /Dissolve /D 0.5 >> >>"]).toUTF8 ""
  let timed ← IO.ofExcept (Json.parse (← Native.pageInfo slide 0))
  let trans := (timed.getObjVal? "transition").toOption.getD .null
  ensure ((timed.getObjValAs? Float "duration").toOption == some 3.5 &&
      (trans.getObjValAs? String "style").toOption == some "Dissolve" &&
      (trans.getObjValAs? Float "duration").toOption == some 0.5 &&
      (trans.getObjValAs? String "dimension").toOption == some "H" &&
      (trans.getObjValAs? String "motion").toOption == some "I" &&
      (trans.getObjValAs? Float "direction").toOption == some 0 &&
      (trans.getObjValAs? Float "scale").toOption == some 1 &&
      (trans.getObjValAs? Bool "opaque").toOption == some false) s!"page /Dur and /Trans with defaults: {timed.compress}"
  -- Characters for a keyboard caret: lines in reading order, logical boundaries.
  let chars ← IO.ofExcept (Json.parse (← Native.pageChars rich 0))
  let lines := (chars.getObjValAs? (Array Json) "lines").toOption.getD #[]
  let firstLine := lines[0]?.getD .null
  let glyphs : Array (Array Json) := (firstLine.getObjValAs? (Array (Array Json)) "chars").toOption.getD #[]
  let lineText := String.join (glyphs.toList.map fun g => match g[0]? with | some (Json.str s) => s | _ => "")
  ensure (lines.size > 10 && lineText.startsWith "Vellumory") s!"page characters by line: {lineText}"
  let starts := glyphs.filterMap fun g => match g[1]? with | some (Json.num x) => some x | _ => none
  ensure (starts.size == glyphs.size && (List.range (starts.size - 1)).all fun i => decide (starts[i]! < starts[i+1]!))
    "character starts advance left to right"
  let untimed ← IO.ofExcept (Json.parse (← Native.pageInfo rich 0))
  ensure ((untimed.getObjVal? "duration").toOption == some .null &&
      (untimed.getObjVal? "transition").toOption == some .null) "no /Dur or /Trans is null"
  ensure (outline.map (·.page) == #[some 0, some 1, some 2, none, none]) "outline destinations"
  ensure (outline[0]!.y == 192 && outline[2]!.y == 120) "outline top-left/crop coordinates"
  ensure (outline[0]!.expanded && !outline[3]!.expanded) "outline expansion state"
  ensure (outline[4]!.uri == "https://lean-lang.org/") "external outline URI"
  ensure ((← Native.pageLabels rich) == #["i", "Ch-1", "Ch-2"]) "page label styles/prefixes"
  let links ← Native.pageLinks rich 0
  ensure (links.size == 2) s!"page links: {links.size}"
  let internal := links.filter (!·.external)
  let external := links.filter (·.external)
  ensure (internal.size == 1 && internal[0]!.page == some 2 && internal[0]!.y == 120) "internal link target"
  ensure ((internal[0]!.x0 - 40).abs < 0.01 && (internal[0]!.y0 - 32).abs < 0.01 &&
    (internal[0]!.y1 - 77).abs < 0.01) "link rectangle in top-left page points"
  ensure (external.size == 1 && external[0]!.uri == "https://example.org/vellumory" &&
    external[0]!.page.isNone) "external link"
  ensure ((← Native.pageLinks rich 1).isEmpty) "page without links"
  let dimensions ← Native.pageSizes rich
  ensure (dimensions == #[(612.0, 792.0), (792.0, 612.0), (568.0, 748.0)])
    "rotation/crop dimensions"
  ensure (dimensions == (← Native.loadedPageSizes rich))
    "page-tree bounds differ from loaded-page bounds"
  for page in [0:3] do
    ensure (((← Native.pageText rich page.toUInt32).splitOn "Vellumory").length > 1)
      "text missing from fixture"
    for width in #[317, 612] do
      let (w, h) := dimensions[page]!
      let height := (h * width.toFloat / w).ceil.toUInt64.toNat
      let whole := ppmPixels (← Native.render rich page.toUInt32 width.toUInt32 0 height.toUInt32)
      let textWhole := ppmPixels (← Native.render textOnly page.toUInt32 width.toUInt32 0 height.toUInt32)
      let mut assembled := ByteArray.empty
      let mut textAssembled := ByteArray.empty
      let mut top := 0
      while top < height do
        let bottom := min height (top + 193)
        assembled := assembled ++ ppmPixels (← Native.render rich page.toUInt32 width.toUInt32
          top.toUInt32 bottom.toUInt32)
        textAssembled := textAssembled ++ ppmPixels (← Native.render textOnly page.toUInt32
          width.toUInt32 top.toUInt32 bottom.toUInt32)
        top := bottom
      ensure (textAssembled == textWhole) s!"text/rectangle strip mismatch page {page}, width {width}"
      -- Horizontal tiles stitched row by row must equal whole-width bands.
      let cut := width / 3
      let cookie ← Native.Cookie.new
      let left := ppmPixels (← Native.renderPpm textOnly cookie page.toUInt32 width.toUInt32
        0 0 cut.toUInt32 height.toUInt32)
      let right := ppmPixels (← Native.renderPpm textOnly cookie page.toUInt32 width.toUInt32
        cut.toUInt32 0 width.toUInt32 height.toUInt32)
      let mut stitched := ByteArray.empty
      for y in [0:height] do
        stitched := stitched ++ left.extract (y * cut * 3) ((y + 1) * cut * 3)
        stitched := stitched ++ right.extract (y * (width - cut) * 3) ((y + 1) * (width - cut) * 3)
      ensure (stitched == textWhole) s!"tile stitching mismatch page {page}, width {width}"
      if assembled != whole then
        let mut count := 0
        let mut largest := 0
        for i in [0:whole.size] do
          if assembled[i]! != whole[i]! then
            count := count + 1
            let a := assembled[i]!.toNat
            let b := whole[i]!.toNat
            largest := max largest (max (a - b) (b - a))
        -- MuPDF's clipped edge rasterizer rounds diagonal antialiasing differently.
        -- The upstream CLI reproduces the same 2029 channels / max 14 at width 317.
        -- Keep a strict fixture-specific subpixel tolerance, not a general theorem.
        ensure (largest ≤ 17 && count * 100 ≤ whole.size)
          s!"raster drift: page {page}, width {width}, {count} channels, max delta {largest}"
        IO.println s!"AA comparison: page {page}, width {width}, {count} channels, max delta {largest}"
  ensure ((← Native.sha256 "abc".toUTF8) ==
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad") "SHA-256 known answer"
  let bytes := pdfFixture.toUTF8
  let doc ← Native.openDocument bytes ""
  ensure ((← Native.outline doc).isEmpty) "missing outline must be empty"
  let defaultLabels ← Native.pageLabels doc
  ensure (defaultLabels == #["1"]) s!"default physical page label: {repr defaultLabels}"
  let emptyLabels ← Native.openDocument (Fixtures.document #[
    "<< /Type /Catalog /Pages 2 0 R /PageLabels << /Nums [0 << /P () >>] >> >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << >> >>"]).toUTF8 ""
  ensure ((← Native.pageLabels emptyLabels) == #[""]) "intentional empty label was replaced"
  let sizes ← Native.pageSizes doc
  ensure (sizes.size == 1 && sizes[0]! == (612.0, 792.0)) "native page dimensions"
  let fullPpm ← Native.render doc 0 612 0 792
  let full := ppmPixels fullPpm
  ensure (ppmHeader fullPpm == "P6\n612 792\n255\n") "PPM header"
  let first := ppmPixels (← Native.render doc 0 612 0 193)
  let second := ppmPixels (← Native.render doc 0 612 193 792)
  ensure (first ++ second == full) "strip rasterization differs from full-page rendering"
  ensure (first.size == 612 * 193 * 3) "strip allocation is not bounded to requested pixels"
  -- So it is with a picture on the page, the strips drawn before the whole:
  -- after it MuPDF has the picture in its store, and hides the fault.
  let stripes := ByteArray.mk (Array.ofFn fun i : Fin (901 * 1203) =>
    if (i.val / 901) % 7 < 3 then 0 else if i.val % 901 % 11 < 4 then 90 else 255)
  let pictured ← Native.openDocument (scannedPdf 901 1203 stripes).toUTF8 ""
  let mut strips := ByteArray.empty
  for top in [0:792:193] do
    strips := strips ++ ppmPixels (← Native.render pictured 0 612 top.toUInt32 (min 792 (top + 193)).toUInt32)
  ensure (strips == ppmPixels (← Native.render pictured 0 612 0 792)) "a picture in strips differs from the whole one"
  for (page, width, top, bottom) in #[(1, 612, 0, 1), (0, 0, 0, 1), (0, 612, 30, 20), (0, 612, 0, 793)] do
    let rejected ← try
      let _ ← Native.render doc page width top bottom
      pure false
    catch _ => pure true
    ensure rejected "invalid native render accepted"
  -- Themes recolour before overlays; overlays use page-point polygons.
  let cookie ← Native.Cookie.new
  let tinted ← Native.renderPpm doc cookie 0 612 0 0 10 10 (.tint 0xffffff 0x202122)
  ensure (pixelAt tinted 10 5 5 == (0x20, 0x21, 0x22)) "tint must map white to background"
  let inverted ← Native.renderPpm doc cookie 0 612 0 0 10 10 .invertLuminance
  -- MuPDF 1.27.2 maps white to (4, 4, 4) through its fixed-point luminance path.
  let (r, g, b) := pixelAt inverted 10 5 5
  ensure (r ≤ 8 && g ≤ 8 && b ≤ 8) s!"luminance inversion of white: {(r, g, b)}"
  let square : FloatArray := ⟨#[2, 2, 8, 2, 8, 8, 2, 8]⟩
  let overlay : Native.Overlay :=
    { quads := square, kinds := ⟨#[0]⟩, palette := ⟨#[255, 0, 0, 255]⟩, multiply := false }
  let marked ← Native.renderPpm doc cookie 0 612 0 0 10 10 .none overlay
  ensure (pixelAt marked 10 5 5 == (255, 0, 0) && pixelAt marked 10 0 0 == (255, 255, 255))
    "opaque overlay placement"
  let yellow ← Native.renderPpm doc cookie 0 612 0 0 10 10 (.tint 0 0x808080)
    { overlay with palette := ⟨#[255, 255, 0, 255]⟩, multiply := true }
  ensure (pixelAt yellow 10 5 5 == (128, 128, 0)) "multiply overlay after theme"
  -- Written to a file, a raster is the same bytes, and nothing is left pending.
  let rasters ← IO.FS.createTempDir
  try
    let target := rasters / "strip.ppm"
    let written ← Native.renderTimed doc cookie 0 612 0 0 612 193 (.tint 0 0x808080) overlay (file := some target)
    let returned ← Native.renderPpm doc cookie 0 612 0 0 612 193 (.tint 0 0x808080) overlay
    ensure (written.bytes.isEmpty && written.size == returned.size) "a raster written to a file is returned too"
    ensure ((← IO.FS.readBinFile target) == returned) "a raster written to a file differs from the returned one"
    ensure ((← rasters.readDir).size == 1) "a pending raster file was left behind"
    -- As TIFF, the same pixels after another header, and drawn from as well.
    let tiff := rasters / "strip.tiff"
    let _ ← Native.renderTimed doc cookie 0 612 0 0 612 193 (.tint 0 0x808080) overlay (file := some tiff)
    let bytes ← IO.FS.readBinFile tiff
    ensure (bytes.extract 0 4 == ⟨#[0x49, 0x49, 42, 0]⟩ && bytes.extract 144 bytes.size == ppmPixels returned)
      "a TIFF raster has other pixels"
    let _ ← Native.transitionFrame target.toString target.toString (rasters / "a.ppm").toString "Fade" 0.5 0
    let _ ← Native.transitionFrame tiff.toString tiff.toString (rasters / "b.ppm").toString "Fade" 0.5 0
    ensure ((← IO.FS.readBinFile (rasters / "a.ppm")) == (← IO.FS.readBinFile (rasters / "b.ppm")))
      "a transition reads a TIFF raster differently"
    for file in [tiff, rasters / "a.ppm", rasters / "b.ppm"] do IO.FS.removeFile file
    -- One without any colour is written as grey, a byte a pixel, the same pixels.
    let grey ← Native.renderTimed doc cookie 0 612 10 0 600 193 (file := some target)
    let coloured := ppmPixels (← Native.renderPpm doc cookie 0 612 10 0 600 193)
    let packed ← IO.FS.readBinFile target
    let header := "P5\n590 193\n255\n".toUTF8
    ensure (packed.extract 0 header.size == header && packed.size == header.size + 590 * 193) "grey raster header"
    ensure (grey.size == packed.size) "the size reported for a grey raster"
    ensure ((List.range (590 * 193)).all fun i => (List.range 3).all fun c =>
      packed.get! (header.size + i) == coloured.get! (3 * i + c)) "a grey raster differs from the coloured one"
    let refused ← try
      let _ ← Native.renderTimed doc cookie 0 612 0 0 10 10 (file := some (rasters / "missing" / "strip.ppm"))
      pure false
    catch _ => pure true
    ensure refused "a raster for a directory that does not exist was accepted"
    ensure ((← rasters.readDir).size == 1) "a failed raster write left a file behind"
  finally IO.FS.removeDirAll rasters
  for bad in #[{ overlay with kinds := ⟨#[1]⟩ }, { overlay with quads := ⟨#[1, 2]⟩ }] do
    let rejected ← try
      let _ ← Native.renderPpm doc cookie 0 612 0 0 10 10 .none bad
      pure false
    catch _ => pure true
    ensure rejected "inconsistent overlay accepted"
  -- An aborted cookie stops work without poisoning the display-list cache.
  let stopped ← Native.Cookie.new
  stopped.abort
  let cancelled ← try
    let _ ← Native.renderPpm rich stopped 0 612 0 0 612 100
    pure ""
  catch e => pure e.toString
  ensure (cancelled == "cancelled") s!"aborted render: {cancelled}"
  let after ← Native.render rich 0 612 0 100
  ensure (ppmPixels after == (ppmPixels (← Native.render rich 0 612 0 792)).extract 0 (612 * 100 * 3))
    "render after cancellation"
  -- Concurrent renders of one document equal serial renders.
  let jobs := (List.range 24).map fun i => (i % 3, 300 + 37 * (i % 5), 7 * i % 100)
  let serial ← jobs.mapM fun (page, width, top) =>
    Native.render rich page.toUInt32 width.toUInt32 top.toUInt32 (top + 50).toUInt32
  let tasks ← jobs.mapM fun (page, width, top) => IO.asTask (prio := .dedicated) do
    Native.render rich page.toUInt32 width.toUInt32 top.toUInt32 (top + 50).toUInt32
  let parallel ← tasks.mapM fun task => do IO.ofExcept (← IO.wait task)
  ensure (serial == parallel) "concurrent rendering differs from serial rendering"
  let malformed ← try
    let _ ← Native.openDocument "not a PDF".toUTF8 ""
    pure false
  catch _ => pure true
  ensure malformed "malformed native document accepted"
  -- Raster store: least recently used eviction never drops the current key.
  let store : Worker.Store := { budget := 10 }
  let (store, gone) := store.touch "a" 4
  ensure gone.isEmpty "store evicted below budget"
  let (store, _) := store.touch "b" 4
  let (store, _) := store.touch "a" 4
  let (store, gone) := store.touch "c" 4
  ensure (gone == ["b"] && store.order.map (·.1) == ["a", "c"] && store.total == 8) "LRU eviction"
  -- What is on the screen goes last; names the store does not hold are ignored.
  let shown := store.keep ["a", "elsewhere"]
  ensure (shown.order == [("c", 4), ("a", 4)] && shown.total == 8 && (shown.touch "d" 4).2 == ["c"])
    "a strip on the screen was evicted before an older one off it"
  let (store, gone) := store.touch "huge" 50
  ensure (store.order.map (·.1) == ["huge"] && gone.length == 2) "oversized entry retained alone"
  withScratchDir fun dir => do
    let path := dir / "fixture.pdf"
    IO.FS.writeBinFile path bytes
    let (opened, _) ← Worker.openFile (Json.mkObj [("path", toJson path.toString)])
    let shared ← Worker.Shared.new dir dir 1 (64 * 1048576)
    let params := Json.mkObj [("page", toJson (0 : Nat)), ("width", toJson (612 : Nat)),
      ("top", toJson (750 : Nat)), ("bottom", toJson (900 : Nat))]
    let cold ← Worker.render shared opened (← Native.Cookie.new) params
    let warm ← Worker.render shared opened (← Native.Cookie.new) params
    ensure ((cold.getObjValAs? Nat "pixels").toOption == some (612 * 42)) "worker clipping budget"
    ensure ((warm.getObjValAs? Bool "cached").toOption == some true) "warm cache missed"
    ensure ((warm.getObjValAs? Nat "pixels").toOption == some 0) "warm cache rasterized pixels"
    let tile ← Worker.render shared opened (← Native.Cookie.new) (params.setObjVal! "left" (toJson (600 : Nat))
      |>.setObjVal! "right" (toJson (700 : Nat)))
    ensure ((tile.getObjValAs? Nat "pixels").toOption == some (12 * 42)) "worker horizontal clipping"
    -- Asked to keep a raster, it does, but nothing of a confidential document.
    let disk := dir / "disk"
    let runtime := dir / "runtime"
    for place in #[disk, runtime] do IO.FS.createDirAll place
    let shared ← Worker.Shared.new runtime disk 1 (64 * 1048576)
    let kept := params.setObjVal! "persist" (toJson true)
    let request := Json.mkObj [("path", toJson path.toString)]
    for (extra, name) in [(("confidential", toJson true), "decrypted by Emacs"), (("password", toJson "x"), "with a password")] do
      let (secret, _) ← Worker.openFile (request.setObjVal! extra.1 extra.2) (sizes := some (disk / "sizes"))
        (runtime := runtime)
      let _ ← Worker.render shared secret (← Native.Cookie.new) kept
      ensure (secret.confidential == some (runtime / "attachments")) s!"attachments of a document {name}"
      ensure (← disk.readDir).isEmpty s!"nothing on disk of a document {name}"
    let (ordinary, _) ← Worker.openFile request (sizes := some (disk / "sizes")) (runtime := runtime)
    let _ ← Worker.render shared ordinary (← Native.Cookie.new) kept
    ensure ((← disk.readDir).size == 2) "the raster and page sizes of any other are kept"
    IO.FS.writeFile path "replaced while open"
    let stillOpen := ppmPixels (← Native.render opened.doc 0 612 0 10)
    ensure (stillOpen == full.extract 0 (612 * 10 * 3)) "opened bytes changed after source replacement"
  IO.println "PASS native rendering, tiles, themes, overlays, cancellation, concurrency, store and immutable bytes"

/-- Dropping a document's caches changes nothing it shows: the same pixels and
    text after, made again from the document. -/
def testForgetCaches : IO Unit := do
  let doc ← Native.openDocument Fixtures.reader.toUTF8 ""
  let before ← Native.render doc 1 612 0 400
  let text ← Native.pageText doc 1
  Native.forgetCaches doc
  Native.forgetCaches doc
  ensure ((← Native.render doc 1 612 0 400) == before) "a render after dropping the caches differs"
  ensure ((← Native.pageText doc 1) == text && !text.isEmpty) "the text after dropping the caches differs"
  IO.println "PASS caches dropped and made again, the same pixels and text"

/-- End-to-end lanes: every request gets exactly one reply, cancellation is
    acknowledged, and replies may arrive out of order. -/
def testWorkerProtocol : IO Unit := do
  let app := (← IO.appPath).parent.get! / "vellumory"
  withScratchDir fun dir => do
    let pdf := dir / "reader.pdf"
    IO.FS.writeFile pdf Fixtures.reader
    let child ← IO.Process.spawn {
        cmd := app.toString, args := #["serve"], stdin := .piped, stdout := .piped,
        stderr := .null, env := #[("XDG_RUNTIME_DIR", some dir.toString),
          ("VELLUMORY_RENDER_THREADS", some "4")] }
    let send (json : Json) := do child.stdin.putStrLn json.compress; child.stdin.flush
    send <| Json.mkObj [("id", toJson (1 : Nat)), ("method", toJson "hello")]
    send <| Json.mkObj [("id", toJson (2 : Nat)), ("method", toJson "open"),
      ("params", Json.mkObj [("path", toJson pdf.toString)])]
    let ids := List.range' 10 40
    for id in ids do
      send <| Json.mkObj [("id", toJson id), ("method", toJson "render"),
        ("params", Json.mkObj [("page", toJson (id % 3)), ("width", toJson (300 + id)),
          ("top", toJson (0 : Nat)), ("bottom", toJson (400 : Nat)), ("priority", toJson (id % 4))])]
    send <| Json.mkObj [("id", toJson (3 : Nat)), ("method", toJson "cancel"),
      ("params", Json.mkObj [("ids", toJson ((List.range' 30 20).filter (· % 2 == 0)))])]
    send <| Json.mkObj [("id", toJson (4 : Nat)), ("method", toJson "text"),
      ("params", Json.mkObj [("page", toJson (0 : Nat))])]
    send <| Json.mkObj [("id", toJson (5 : Nat)), ("method", toJson "bogus")]
    let (stdin, child) ← child.takeStdin
    let mut replies : Array Json := #[]
    for _ in [0:(ids.length + 5)] do
      let line ← child.stdout.getLine
      replies := replies.push (← IO.ofExcept (Json.parse line))
    let idsSeen := replies.filterMap fun r => (r.getObjValAs? Nat "id").toOption
    for id in ([1, 2, 3, 4, 5] ++ ids : List Nat) do
      ensure ((idsSeen.filter (· == id)).size == 1) s!"request {id} answered {(idsSeen.filter (· == id)).size} times"
    let opened := replies.find? fun r => (r.getObjValAs? Nat "id").toOption == some 2
    ensure ((opened.bind fun r => (r.getObjVal? "result" >>= (·.getObjValAs? String "page_layout")).toOption) == some "")
      "open reports the (absent) page layout"
    let hello := replies.find? fun r => (r.getObjValAs? Nat "id").toOption == some 1
    ensure ((hello.bind fun r => (r.getObjVal? "result" >>= (·.getObjValAs? Nat "threads")).toOption) == some 4)
      "hello must report render threads"
    for r in replies do
      let id := (r.getObjValAs? Nat "id").toOption.getD 0
      if 10 ≤ id && id < 50 then
        match r.getObjVal? "result" with
        | .ok result =>
          let path := (result.getObjValAs? String "path").toOption.getD ""
          ensure (path.startsWith dir.toString && (← (System.FilePath.mk path).pathExists)) s!"render {id} file"
        | .error _ =>
          ensure (30 ≤ id && id % 2 == 0 && (r.getObjValAs? Bool "cancelled").toOption == some true)
            s!"unexpected render failure {id}: {r.compress}"
    -- The last use of its input closes it: then the worker ends and deletes
    -- the files looked at above.
    stdin.flush
    let bogus := replies.find? fun r => (r.getObjValAs? Nat "id").toOption == some 5
    ensure ((bogus.bind fun r => (r.getObjValAs? String "error").toOption).isSome) "unknown method error"
    let code ← child.wait
    ensure (code == 0) s!"worker exit status {code}"
    let leftovers ← (dir / "vellumory").readDir
    ensure leftovers.isEmpty "worker runtime directory survived exit"
  IO.println "PASS worker lanes, out-of-order replies, cancellation and runtime cleanup"

/-- Previews and thumbnails survive the session: a second worker finds them under
    their content address; sharp strips stay in the session's runtime directory. -/
def testPersistentRasters : IO Unit := do
  let app := (← IO.appPath).parent.get! / "vellumory"
  withScratchDir fun dir => do
    let pdf := dir / "doc.pdf"
    IO.FS.writeFile pdf Fixtures.reader
    let opened : IO.Ref (Array Json) ← IO.mkRef #[]
    let session (n : Nat) (persist : Bool) : IO Json := do
      let child ← IO.Process.spawn {
          cmd := app.toString, args := #["serve"], stdin := .piped, stdout := .piped, stderr := .null,
          env := #[("XDG_RUNTIME_DIR", some (dir / s!"run{n}").toString), ("XDG_CACHE_HOME", some (dir / "cache").toString)] }
      IO.FS.createDirAll (dir / s!"run{n}")
      child.stdin.putStrLn (Json.mkObj [("id", toJson (1 : Nat)), ("method", toJson "open"),
        ("params", Json.mkObj [("path", toJson pdf.toString)])]).compress
      child.stdin.putStrLn (Json.mkObj [("id", toJson (2 : Nat)), ("method", toJson "render"),
        ("params", Json.mkObj [("page", toJson (1 : Nat)), ("width", toJson (120 : Nat)), ("top", toJson (0 : Nat)),
          ("bottom", toJson (160 : Nat)), ("persist", toJson persist)])]).compress
      child.stdin.flush
      let openReply ← IO.ofExcept (Json.parse (← child.stdout.getLine))
      opened.modify (·.push ((openReply.getObjVal? "result").toOption.getD .null))
      let reply ← IO.ofExcept (Json.parse (← child.stdout.getLine))
      child.kill
      let _ ← child.wait
      IO.ofExcept (reply.getObjVal? "result")
    let first ← session 1 true
    let second ← session 2 true
    let path (r : Json) := (r.getObjValAs? String "path").toOption.getD ""
    ensure (path first == path second && (path first).startsWith (dir / "cache" / "vellumory" / "rasters").toString)
      s!"one persistent raster for both sessions: {path first}"
    ensure ((first.getObjValAs? Bool "cached").toOption == some false &&
        (second.getObjValAs? Bool "cached").toOption == some true) "rendered once, found the second time"
    let sharp ← session 3 false
    ensure ((path sharp).startsWith (dir / "run3").toString) "sharp strips stay in the session"
    -- Page measurements are kept by content address: measured by the first
    -- session, read by the next, measured again when the cache is damaged.
    let reads := (← opened.get).map fun r => (r.getObjValAs? Bool "bounds_cached").toOption
    let pages := (← opened.get).map fun r => (r.getObjVal? "pages").toOption.map (·.compress)
    ensure (reads == #[some false, some true, some true]) s!"page measurements read back: {reads}"
    ensure (pages.all (· == pages[0]!) && pages[0]!.isSome) "page sizes from the cache are the measured ones"
    let sizes := dir / "cache" / "vellumory" / "rasters" / "sizes"
    let kept ← sizes.readDir
    ensure (kept.size == 1) s!"one measurement file: {kept.map (·.fileName)}"
    let file := (kept.map (·.path))[0]!
    IO.FS.writeFile file "damaged"
    let _ ← session 4 true
    let after ← opened.get
    ensure ((after[3]!.getObjValAs? Bool "bounds_cached").toOption == some false &&
        (after[3]!.getObjVal? "pages").toOption.map (·.compress) == pages[0]!)
      "a damaged measurement file is measured again"
    ensure ((← IO.FS.readBinFile file).size > 7) "and written again"
    -- The budget trims the oldest first.
    let store := dir / "trim"
    IO.FS.createDirAll (store / "aa")
    for i in [0:4] do
      IO.FS.writeFile (store / "aa" / s!"{i}.ppm") (String.ofList (List.replicate 1000 'x'))
      IO.sleep 1100
    Worker.trimPersistent store 2500
    let left := (← (store / "aa").readDir).map (·.fileName) |>.qsort (· < ·)
    ensure (left == #["2.ppm", "3.ppm"]) s!"oldest trimmed first: {left}"
    -- What 0.1.7 kept goes once, but not an attachment its reader changed.
    let attachments := dir / "attachments"
    let filed ← Native.sha256 "as filed".toUTF8
    let changed ← Native.sha256 "before".toUTF8
    for (name, text) in [(filed, "as filed"), (changed, "after")] do
      IO.FS.createDirAll (attachments / name)
      IO.FS.writeFile (attachments / name / "notes.txt") text
    let some rest ← Worker.forgetOlderCaches store attachments | throw <| IO.userError "nothing forgotten"
    IO.ofExcept rest.get
    ensure (!(← (store / "aa").pathExists)) "older previews are gone"
    ensure ((← attachments.readDir).map (·.fileName) == #[changed]) "a changed attachment stays"
    IO.FS.createDirAll (store / "bb")
    ensure ((← Worker.forgetOlderCaches store attachments).isNone && (← (store / "bb").pathExists)) "once only"
  IO.println "PASS persistent previews and thumbnails across sessions, trimmed oldest first"

/-- Preflight finds what veraPDF does not judge, without flagging what is allowed. -/
def testPreflight : IO Unit := do
  let codes (doc : Native.Document) : IO (Array String) := do return (← Preflight.check doc).map (·.code)
  let plain ← codes (← Native.openDocument Fixtures.reader.toUTF8 "")
  ensure (["fonts-not-embedded", "no-title", "no-language", "untagged"].all plain.contains) s!"plain fixture: {plain}"
  ensure (!plain.contains "broken-contents" && !plain.contains "broken-links")
    s!"a heading without a destination is not broken: {plain}"
  let broken ← Native.openDocument (Fixtures.document #[
    "<< /Type /Catalog /Pages 2 0 R /Outlines 6 0 R /Names << /JavaScript << /Names [(hi) 8 0 R] >> >> >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 200 200] /TrimBox [0 0 300 300] /Annots [4 0 R] /Contents 5 0 R >>",
    "<< /Type /Annot /Subtype /Link /Rect [10 10 50 50] /Dest [99 0 R /Fit] >>",
    Fixtures.stream "0 0 1 rg 10 10 40 40 re f\n",
    "<< /Type /Outlines /First 7 0 R /Last 7 0 R /Count 1 >>",
    "<< /Title (Gone) /Parent 6 0 R /Dest [99 0 R /Fit] >>",
    "<< /S /JavaScript /JS (app.alert\\(1\\)) >>"]).toUTF8 ""
  -- A document that says it is linearized: qpdf's word on whether it is.
  let said := fun (text : String) => (Preflight.linearizationFinding text).map (·.code)
  ensure (said "a.pdf: no linearization errors\n" == none && said "a.pdf is not linearized\n" == some "linearization-lost" &&
      said "WARNING: a.pdf: linearization hint table: bad offset\n" == some "linearization-damaged" &&
      said "a.pdf: not a PDF file\n" == none) "qpdf's word on linearization"
  let findings ← Preflight.check broken
  let found := findings.map (·.code)
  for code in ["broken-links", "broken-contents", "javascript", "box-outside-page"] do
    ensure (found.contains code) s!"{code} expected in {found}"
  ensure ((findings[0]?.map (·.severity)) == some "error") "errors come first"
  ensure ((findings.find? (·.code == "broken-links")).map (·.pages) == some #[0]) "the page of the broken link"
  IO.println "PASS preflight beyond veraPDF: broken links and contents, scripts, boxes; allowed headings kept quiet"

/-- A worker removes the raster directories of workers that are gone, never
    those of running ones. -/
def testRuntimeSweep : IO Unit := do
  -- Without /proc (macOS) the sweep asks the kernel whether a worker runs.
  ensure (← Native.processAlive (← IO.Process.getPID)) "this process is not seen running"
  ensure (!(← Native.processAlive 999999999)) "a process with PID 999999999 is seen running"
  ensure (!(← Native.processAlive 0)) "PID 0 is seen as a worker"
  let app := (← IO.appPath).parent.get! / "vellumory"
  withScratchDir fun dir => do
    let parent := dir / "vellumory"
    let stale := parent / "worker-999999999-1"
    IO.FS.createDirAll stale
    IO.FS.writeFile (stale / "left.ppm") "P6"
    let spawn := IO.Process.spawn {
        cmd := app.toString, args := #["serve"], stdin := .piped, stdout := .piped,
        stderr := .null, env := #[("XDG_RUNTIME_DIR", some dir.toString)] }
    let hello (child : IO.Process.Child { stdin := .piped, stdout := .piped, stderr := .null }) := do
      child.stdin.putStrLn "{\"id\":1,\"method\":\"hello\"}"; child.stdin.flush
      let _ ← child.stdout.getLine
    let first ← spawn
    hello first
    ensure (!(← stale.pathExists)) "the gone worker's rasters are removed"
    let mine := s!"worker-{first.pid}-"
    let second ← spawn
    hello second
    let names := (← parent.readDir).map (·.fileName)
    ensure (names.any (·.startsWith mine)) "a running worker's directory stays"
    -- Killed, they cannot clean up; the next worker removes what they left.
    first.kill
    second.kill
    let _ ← first.wait
    let _ ← second.wait
    ensure ((← parent.readDir).size == 2) "killed workers leave their directories"
    let third ← spawn
    hello third
    let left := (← parent.readDir).map (·.fileName)
    ensure (left.size == 1 && left.all (·.startsWith s!"worker-{third.pid}-"))
      s!"the next worker sweeps them: {left}"
    -- (A worker that exits removes its own: see testWorkerProtocol.)
    third.kill
    let _ ← third.wait
  IO.println "PASS stale raster directories swept, running workers' kept"

/-- One worker, two documents: each request is answered from its own document;
    closing one leaves the other. -/
def testReflow : IO Unit := do
  let some fixture ← IO.getEnv "VELLUMORY_EPUB_FIXTURE"
    | throw <| IO.userError "VELLUMORY_EPUB_FIXTURE is not set (nix develop provides it)"
  let book := s!"{fixture}/book.epub"
  let bytes ← IO.FS.readBinFile book
  let pagesWith (width height em : Float) (css : String := "") : IO Nat := do
    return (← Native.pageSizes (← Native.openDocumentReflowed bytes book "" width height em css)).size
  let standard ← pagesWith 450 600 11
  ensure (standard ≥ 2) s!"the book is laid out on pages: {standard}"
  ensure ((← pagesWith 450 600 22) > standard) "larger text, more pages"
  ensure ((← pagesWith 900 600 11) < standard) "wider pages, fewer pages"
  ensure ((← pagesWith 450 600 11 "p { font-size: 300% }") > standard) "a user stylesheet applies"
  let doc ← Native.openDocumentReflowed bytes book "" 450 600 11 ""
  ensure (← Native.reflowable doc) "an EPUB reflows"
  let mut text := ""
  for page in [0:(← Native.pageSizes doc).size] do text := text ++ (← Native.pageText doc page.toUInt32)
  ensure ((text.splitOn "Chapter one").length > 1 && (text.splitOn "Chapter two").length > 1)
    s!"its text: {text.take 80}"
  -- Its contents lead to the pages their chapters begin on, in each layout.
  for em in [11, 22] do
    let doc ← Native.openDocumentReflowed bytes book "" 450 600 em ""
    let entries ← Native.outline doc
    ensure (entries.size == 3) s!"title page and two chapters: {entries.size}"
    for entry in entries do
      let some page := entry.page | throw <| IO.userError s!"{entry.title} leads nowhere"
      ensure (((← Native.pageText doc page.toUInt32).splitOn entry.title).length > 1)
        s!"{entry.title} is on page {page + 1}"
  -- In reading mode a heading is its line alone, the paragraphs after it their
  -- own (MuPDF alone takes the first element of a page for all of them).
  let mut chapter := ""
  for page in [0:(← Native.pageSizes doc).size] do
    let html ← Native.pageReflow doc page.toUInt32 0
    if (html.splitOn "Chapter one</b></h1>").length > 1 then chapter := html
    ensure ((html.splitOn "\"></p>").length == 1) s!"page {page + 1} has an empty paragraph"
  ensure (chapter != "") "the chapter's heading ends with its title"
  ensure ((chapter.splitOn "<p").length > 3) s!"its paragraphs stand apart: {chapter.take 400}"
  -- An SVG drawing is the same in strips and tiles as on the whole page (MuPDF
  -- alone stretches the part a strip shows over the place of the whole).
  let drawing := s!"{fixture}/drawing.epub"
  let drawn ← Native.openDocumentReflowed (← IO.FS.readBinFile drawing) drawing "" 450 600 11 ""
  let (width, height) := (900, 1200)
  let mut coloured := 0
  for page in [0:(← Native.pageSizes drawn).size] do
    let whole := ppmPixels (← Native.render drawn page.toUInt32 width.toUInt32 0 height.toUInt32)
    for top in [0:height:200] do
      for left in [0:width:300] do
        let tile := ppmPixels (← Native.renderPpm drawn (← Native.Cookie.new) page.toUInt32 width.toUInt32
          left.toUInt32 top.toUInt32 (left + 300).toUInt32 (top + 200).toUInt32)
        let mut worst := 0
        for y in [0:200] do
          for x in [0:900] do
            let there := (whole.get! (((top + y) * width + left) * 3 + x)).toNat
            let here := (tile.get! (y * 900 + x)).toNat
            worst := max worst (max there here - min there here)
            if there < 100 then coloured := coloured + 1
        ensure (worst ≤ 40) s!"page {page + 1}: the tile at {left}, {top} differs from the whole page by {worst}"
  ensure (coloured > 50000) s!"the drawing is there: {coloured}"
  ensure (!(← Native.reflowable (← Native.openDocument Fixtures.reader.toUTF8 ""))) "a PDF does not"
  -- Through the worker: the layout is part of a reflowed document's identity.
  withScratchDir fun dir => do
    let pdf := dir / "doc.pdf"
    IO.FS.writeFile pdf Fixtures.reader
    let app := (← IO.appPath).parent.get! / "vellumory"
    let child ← IO.Process.spawn {
        cmd := app.toString, args := #["serve"], stdin := .piped, stdout := .piped,
        stderr := .null, env := #[("XDG_RUNTIME_DIR", some dir.toString)] }
    let request (id : Nat) (params : List (String × Json)) : IO Json := do
      child.stdin.putStrLn (Json.mkObj [("id", toJson id), ("method", toJson "open"),
        ("params", Json.mkObj params)]).compress
      child.stdin.flush
      IO.ofExcept (Json.parse (← child.stdout.getLine))
    let hash (reply : Json) := ((reply.getObjVal? "result") >>= (·.getObjValAs? String "hash")).toOption.getD ""
    let count (reply : Json) :=
      (((reply.getObjVal? "result") >>= (·.getObjValAs? (Array Json) "pages")).toOption.getD #[]).size
    let small ← request 1 [("path", toJson book), ("doc", toJson (1 : Nat)),
      ("reflow", Json.mkObj [("width", toJson (450 : Float)), ("height", toJson (600 : Float)), ("em", toJson (11 : Float))])]
    let large ← request 2 [("path", toJson book), ("doc", toJson (2 : Nat)),
      ("reflow", Json.mkObj [("width", toJson (450 : Float)), ("height", toJson (600 : Float)), ("em", toJson (22 : Float))])]
    ensure (count small == standard && count large > standard) "the worker lays the book out as asked"
    ensure (hash small != hash large && hash small != "") "each layout its own identity"
    let plain ← request 3 [("path", toJson pdf.toString), ("doc", toJson (3 : Nat))]
    let asked ← request 4 [("path", toJson pdf.toString), ("doc", toJson (4 : Nat)),
      ("reflow", Json.mkObj [("em", toJson (22 : Float))])]
    ensure (hash plain == hash asked) "a PDF\x27s identity ignores reflow settings"
    let (stdin, child) ← child.takeStdin
    stdin.flush
    ensure ((← child.wait) == 0) "worker exits cleanly"
  IO.println "PASS reflow: EPUB laid out by page size, text size and user stylesheet; layout part of its identity"

def testCompose : IO Unit := do
  withScratchDir fun dir => do
    let reader := dir / "reader.pdf"
    let long := dir / "long.pdf"
    let turned := dir / "turned.pdf"
    IO.FS.writeFile reader Fixtures.reader
    IO.FS.writeFile long (Fixtures.longReader 4)
    -- A portrait page shown landscape: /Rotate 90.
    IO.FS.writeFile turned (Fixtures.document #["<< /Type /Catalog /Pages 2 0 R >>",
      "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
      "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Rotate 90 /Contents 4 0 R >>",
      Fixtures.stream "0 g 0 0 306 792 re f\n"])
    let out := dir / "virtual.pdf"
    -- Pages 2–3 of one document, the top half of page 4 of another, the left half
    -- (as displayed) of a turned page.
    let pages ← Native.compose #[reader.toString, long.toString, turned.toString]
      ⟨#[2, 3, -1, 0, 0, 0, 4, 4, 0, 0, 1, 0.5, 1, 0, 0, 0, 0.5, 1]⟩ out.toString
    ensure (pages == 4) s!"composed {pages} pages"
    let doc ← Native.openDocument (← IO.FS.readBinFile out) ""
    let sizes ← Native.pageSizes doc
    ensure (sizes == #[(792, 612), (568, 748), (612, 396), (396, 612)]) s!"page sizes: {sizes}"
    ensure (((← Native.pageText doc 0).splitOn "Vellumory / 2").length > 1 &&
      ((← Native.pageText doc 2).splitOn "Vellumory / 4").length > 1) "pages in the order given"
    let fails := fun (act : IO UInt32) => do try let _ ← act; pure false catch _ => pure true
    -- Several at once under one name, as Emacs sessions opening one list do: none takes another's file.
    let same := dir / "same.pdf"
    let racing ← (List.range 8).mapM fun _ => IO.asTask (prio := .dedicated)
      (Native.compose #[reader.toString, long.toString] ⟨#[1, 3, -1, 0, 0, 0, 1, 1, -1, 0, 0, 0]⟩ same.toString)
    for task in racing do
      ensure ((← IO.ofExcept (← IO.wait task)) == 4) "composing the same document at once"
    ensure (!(← dir.readDir).any fun entry => (entry.fileName.splitOn ".pending-").length > 1) "no pending file stays"
    ensure (← fails (Native.compose #[reader.toString] ⟨#[2, 9, -1, 0, 0, 0]⟩ (dir / "x.pdf").toString))
      "pages beyond the document are refused"
    -- The command line: cached by the parts and the sources' content.
    let app := (← IO.appPath).parent.get! / "vellumory"
    let compose (parts : String) : IO Json := do
      let child ← IO.Process.spawn {
        cmd := app.toString
        args := #["compose"]
        stdin := .piped
        stdout := .piped
        stderr := .null
        env := #[("XDG_CACHE_HOME", some (dir / "cache").toString)] }
      let (stdin, child) ← child.takeStdin
      stdin.putStr parts
      let output ← child.stdout.readToEnd
      let _ ← child.wait
      IO.ofExcept (Json.parse output)
    let parts := s!"[\{\"file\":\"{long}\",\"first\":2}]"
    let first ← compose parts
    let again ← compose parts
    let flag (j : Json) := (j.getObjValAs? Bool "cached").toOption
    ensure (flag first == some false && flag again == some true &&
      (first.getObjValAs? Nat "pages").toOption == some 3) s!"composition cached: {first.compress}"
    IO.FS.writeFile long (Fixtures.longReader 5)
    let changed ← compose parts
    ensure (flag changed == some false && (changed.getObjValAs? Nat "pages").toOption == some 4)
      "a changed source composes anew"
  IO.println "PASS virtual documents: pages of several documents in order, regions as crop boxes (turned pages too), cached by content"

def testPageReflow : IO Unit := do
  let doc ← Native.openDocument Fixtures.reader.toUTF8 ""
  let page ← Native.pageReflow doc 0 0
  IO.println page
  ensure (page.startsWith "<vellumory-page n=\"1\"") s!"one page of reflowable HTML: {page.take 200}"
  ensure ((page.splitOn "Line 1: text and shapes").length > 1) "the page's words"
  let rejected ← try let _ ← Native.pageReflow doc 99 0; pure false catch _ => pure true
  ensure rejected "a page outside the document is refused"
  -- An untagged page of two columns, as LaTeX makes them, with a diagram:
  -- MuPDF divides it into parts, which are no tags of the document.
  let line (font : String) (size x y : Nat) (text : String) := s!"BT /{font} {size} Tf {x} {y} Td ({text}) Tj ET\n"
  let body (x y : Nat) (lines : List String) :=
    String.join (lines.mapIdx fun i text => line "F1" 10 x (y - 12 * i) text)
  let boxes := String.join ((List.range 5).map fun i =>
    s!"330 {480 - 40 * i} 80 20 re S 370 {480 - 40 * i} m 370 {460 - 40 * i} l S\n" ++
      line "F1" 8 340 (487 - 40 * i) s!"layer {i + 1}")
  let turned := String.join ((List.range 5).map fun i =>
    s!"430 {480 - 40 * i} 40 20 re S 410 {490 - 40 * i} m 430 {490 - 40 * i} l S\nBT /F1 6 Tf 0 1 -1 0 {450} {482 - 40 * i} Tm (turn{i}) Tj ET\n")
  let page := line "F1" 9 60 760 "A running title" ++ line "F1" 9 540 760 "7" ++
    "BT /F1 14 Tf 0 1 -1 0 30 300 Tm (stamp 1234.5678) Tj ET\n" ++
    line "F2" 10 60 700 "2.1" ++ line "F2" 10 85 700 "Reading in columns" ++
    body 60 680 ["The first paragraph of this column has words bro-", "ken at the ends of its lines, and well-known com-",
      "pounds too. It has several lines so that the page is", "read as a column of text by whatever looks at it.",
      "This sentence is not finished at the end, but goes on"] ++
    body 320 700 ["at the top of the next column, where it ends. Then",
      "comes the drawing, with words in it that belong to", "the drawing and to nothing else on this page."] ++
    boxes ++ turned ++
    body 320 270 ["Figure 1: Layers, one below the other."]
  let doc ← Native.openDocument (Fixtures.document #["<< /Type /Catalog /Pages 2 0 R >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << /Font << /F1 5 0 R /F2 6 0 R >> >> /Contents 4 0 R >>",
    Fixtures.stream page, "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>",
    "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica-Bold >>"]).toUTF8 ""
  let html ← Native.pageReflow doc 0 0
  let count (text : String) := (html.splitOn text).length - 1
  let elements := html.splitOn "\n"
  let whole (tag text : String) := elements.any fun e => e.startsWith s!"<{tag} " && (e.splitOn text).length == 2
  ensure (whole "h3" "2.1 Reading in columns") s!"a heading is its number and title: {html}"
  ensure (whole "p" "words broken at the ends") s!"a word broken at a line's end is one again: {html}"
  ensure (count "well-known compounds" == 1) s!"a compound keeps its hyphen: {html}"
  ensure (whole "p" "but goes on at the top of the next column") s!"a sentence goes on in the next column: {html}"
  ensure (whole "vellumory-running" "A running title" && whole "vellumory-running" ">7<" && whole "vellumory-running" "stamp 1234.5678")
    s!"running title and margin stamp: {html}"
  ensure (count "<figure" == 1) s!"the drawing is one figure: {html}"
  for i in [0:5] do
    ensure (count s!"layer {i + 1}" == 1 && count s!"turn{i}" == 1 &&
      !elements.any (fun e => e.startsWith "<p" && ((e.splitOn s!"turn{i}").length > 1 || (e.splitOn "layer ").length > 1)))
      s!"a drawing's words are in the drawing only: {html}"
  IO.println "PASS a page as XHTML for reflowed reading; columns, headings and drawings of untagged pages"

def testContentBox : IO Unit := do
  let page (content : String) := s!"<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Contents {content} >>"
  let doc ← Native.openDocument (Fixtures.document #["<< /Type /Catalog /Pages 2 0 R >>",
    "<< /Type /Pages /Kids [3 0 R 5 0 R 7 0 R] /Count 3 >>",
    page "4 0 R",
    -- A block of ink from (100, 150) to (500, 650), and a speck of dust in the margin.
    Fixtures.stream "0 g 100 150 400 500 re f 20 20 1 1 re f\n",
    page "6 0 R",
    -- The same block on light yellow paper.
    Fixtures.stream "1 1 0.8 rg 0 0 612 792 re f 0 g 100 150 400 500 re f\n",
    page "8 0 R",
    Fixtures.stream "\n"]).toUTF8 ""
  let box (number : UInt32) : IO (Option (Array Float)) := do
    match ← IO.ofExcept (Json.parse (← Native.contentBox doc number)) with
    | .null => return none
    | json => return (fromJson? json : Except String (Array Float)).toOption
  -- In points from the top-left: x 100–500, y 792 − 650 = 142 to 792 − 150 = 642.
  let near (b : Array Float) := b.size == 4 && (b[0]! - 100).abs < 2 && (b[1]! - 142).abs < 2 &&
    (b[2]! - 500).abs < 2 && (b[3]! - 642).abs < 2
  ensure ((← box 0).map near == some true) s!"content box without the speck: {← box 0}"
  ensure ((← box 1).map near == some true) s!"content box on coloured paper: {← box 1}"
  ensure ((← box 2).isNone) "a blank page has no content box"
  IO.println "PASS content box: ink against the paper, specks and coloured paper ignored, blank pages none"

def testTurnFrames : IO Unit := do
  withScratchDir fun dir => do
    -- Two pages of 40 by 30 with a fold of 2: grey values tell the pages apart.
    let (w, h, page) := (82, 30, 40)
    let strip (name : String) (value : UInt8) (rows : Nat) : IO String := do
      let path := dir / name
      IO.FS.writeBinFile path (s!"P5\n{page} {rows}\n255\n".toUTF8 ++ ⟨Array.replicate (page * rows) value⟩)
      return path.toString
    let (a, b, c, d) := (← strip "a.ppm" 10 h, ← strip "b.ppm" 60 h, ← strip "c.ppm" 110 h, ← strip "d.ppm" 160 20)
    let fold : ByteArray := ⟨#[200, 200, 200, 210, 210, 210]⟩
    let out := dir / "frame.ppm"
    let header := s!"P6\n{w} {h}\n255\n"
    let frame (progress : Float) : IO ByteArray := do
      Native.turnFrame #[s!"0 0 {a}", s!"42 0 {b}"] #[s!"0 0 {c}", s!"42 0 {d}"] out.toString w.toUInt32 h.toUInt32 40
        fold h.toUInt32 20 0xfafbfc progress
      let bytes ← IO.FS.readBinFile out
      ensure (bytes.extract 0 header.utf8ByteSize == header.toUTF8) "header of a page turn"
      return bytes.extract header.utf8ByteSize bytes.size
    let at_ (px : ByteArray) (x y : Nat) : UInt8 := px.get! ((y * w + x) * 3)
    -- It begins and ends with the spreads themselves, fold and all.
    let first ← frame 0.0
    ensure ([(0, 10), (39, 10), (40, 200), (41, 210), (42, 60), (81, 60)].all fun (x, v) => at_ first x 29 == v)
      "a page turn starts with the old spread"
    let last ← frame 1.0
    ensure ([(0, 110), (39, 110), (40, 200), (41, 210), (42, 160), (81, 160)].all fun (x, v) => at_ last x 0 == v)
      "a page turn ends with the new spread"
    -- Below the shorter page, and beside it, is the desk, without a fold.
    ensure ([40, 42, 81].all fun x => at_ last x 25 == 0xfa) "the desk below a shorter page"
    -- On the way the leaf uncovers the new right page from its outer edge, then
    -- covers the old left one from the fold.
    let early ← frame 0.3
    ensure (at_ early 0 5 ≤ 10 && at_ early 0 5 ≥ 8) "the old left page lies still"
    ensure (at_ early 81 5 > 110 && at_ early 81 5 ≤ 160) "the new right page comes into view at the edge"
    ensure (at_ early 45 5 ≤ 60 && at_ early 45 5 ≥ 40) "the old right page rises on the leaf"
    let late ← frame 0.7
    ensure (at_ late 0 5 ≤ 10 && at_ late 36 5 > 85 && at_ late 36 5 ≤ 110) "the leaf's back is the new left page"
    ensure (at_ late 60 5 > 110) "the new right page is uncovered"
    -- Sliding: the old spread leaves on the left, the new one follows it.
    let slide (progress : Float) : IO ByteArray := do
      Native.turnFrame #[s!"0 0 {a}", s!"42 0 {b}"] #[s!"0 0 {c}", s!"42 0 {d}"] out.toString w.toUInt32 h.toUInt32 40
        fold h.toUInt32 20 0xfafbfc progress 2
      let bytes ← IO.FS.readBinFile out
      return bytes.extract header.utf8ByteSize bytes.size
    ensure ((← slide 0.0) == first && (← slide 1.0) == last) "sliding begins and ends with the spreads"
    let half ← slide 0.5
    ensure (at_ half 0 5 == at_ first 41 5 && at_ half 40 5 == 60 && at_ half 41 5 == 110 && at_ half 81 5 == 200)
      "half way, the old right page is on the left and the new left one on the right"
    -- Fading: every pixel on its way from the old to the new.
    let fade (progress : Float) : IO ByteArray := do
      Native.turnFrame #[s!"0 0 {a}", s!"42 0 {b}"] #[s!"0 0 {c}", s!"42 0 {d}"] out.toString w.toUInt32 h.toUInt32 40
        fold h.toUInt32 20 0xfafbfc progress 4
      let bytes ← IO.FS.readBinFile out
      return bytes.extract header.utf8ByteSize bytes.size
    ensure ((← fade 0.0) == first && (← fade 1.0) == last) "fading begins and ends with the spreads"
    let mixed ← fade 0.5
    ensure (at_ mixed 0 5 == 60 && at_ mixed 81 5 == 110 && at_ mixed 40 5 == 200) "half way, half of each"
    -- One page in view: the fold at the left edge, no left page.
    Native.turnFrame #[s!"0 0 {a}"] #[s!"0 0 {b}"] out.toString 40 h.toUInt32 0 .empty 0 0 0 0.9
    ensure ((← IO.FS.readBinFile out).size == s!"P6\n40 {h}\n255\n".utf8ByteSize + 40 * h * 3) "a single page turns"
    let fails (action : IO Unit) : IO Bool := try action; pure false catch _ => pure true
    ensure (← fails (Native.turnFrame #[s!"0 0 {dir / "none.ppm"}"] #[] out.toString 40 30 0 .empty 0 0 0 0.5))
      "a missing strip is an error"
    ensure (← fails (Native.turnFrame #[] #[] out.toString 40 30 39 fold 0 0 0 0.5)) "a fold outside is an error"
    -- Strips may reach over the frame's edge; they are cut there.
    Native.turnFrame #[s!"30 20 {a}"] #[s!"90 0 {b}", s!"0 90 {b}"] out.toString 40 30 0 .empty 0 0 0 0.5
  IO.println "PASS page turn: both ends exact, leaf front and back, sliding, fading, shorter pages, one page, bounds"

def testTransitionFrames : IO Unit := do
  -- The page report gives Fly its /Di /None, /SS and /B.
  let flying ← Native.openDocument (Fixtures.document #["<< /Type /Catalog /Pages 2 0 R >>",
    "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 200 100] /Trans << /S /Fly /Di /None /SS 0.25 /B true /M /O >> >>"]).toUTF8 ""
  let fly := ((← IO.ofExcept (Json.parse (← Native.pageInfo flying 0))).getObjVal? "transition").toOption.getD .null
  ensure ((fly.getObjValAs? String "direction").toOption == some "None" &&
      (fly.getObjValAs? Float "scale").toOption == some 0.25 && (fly.getObjValAs? Bool "opaque").toOption == some true &&
      (fly.getObjValAs? String "motion").toOption == some "O") s!"Fly /Trans: /Di /None, /SS, /B: {fly.compress}"
  withScratchDir fun dir => do
    let (w, h) := (960, 540)
    let header := s!"P6\n{w} {h}\n255\n"
    let plain (value : UInt8) : ByteArray := header.toUTF8 ++ ⟨Array.replicate (w * h * 3) value⟩
    let old := dir / "old.ppm"
    let new := dir / "new.ppm"
    IO.FS.writeBinFile old (plain 0)
    IO.FS.writeBinFile new (plain 255)
    let frame (style : String) (progress : Float) (direction : UInt32 := 0) : IO ByteArray := do
      let out := dir / "frame.ppm"
      Native.transitionFrame old.toString new.toString out.toString style progress direction
      let bytes ← IO.FS.readBinFile out
      return bytes.extract header.utf8ByteSize bytes.size
    let at_ (px : ByteArray) (x y : Nat) : UInt8 := px.get! ((y * w + x) * 3)
    let share (px : ByteArray) (x0 x1 y0 y1 : Nat) : Float := Id.run do
      let mut n := 0
      for y in [y0:y1] do
        for x in [x0:x1] do
          if at_ px x y == 255 then n := n + 1
      return n.toFloat / ((x1 - x0) * (y1 - y0)).toFloat
    -- Fade mixes: halfway, every channel is half of white.
    let half ← frame "Fade" 0.5
    ensure (half.size == w * h * 3 && half.toList.all (· == 127)) "Fade at 0.5 is half of each page"
    ensure ((← frame "Fade" 0.0).toList.all (· == 0) && (← frame "Fade" 1.0).toList.all (· == 255)) "Fade ends"
    -- A page without colour comes as a grey raster (P5); it mixes the same.
    IO.FS.writeBinFile new (s!"P5\n{w} {h}\n255\n".toUTF8 ++ ⟨Array.replicate (w * h) 255⟩)
    ensure ((← frame "Fade" 0.5) == half) "Fade to a grey raster"
    IO.FS.writeBinFile new (plain 255)
    -- Dissolve: about the share of the progress, a growing set, the same every time.
    let third ← frame "Dissolve" 0.3
    let twoThirds ← frame "Dissolve" 0.6
    let revealed := share third 0 w 0 h
    ensure ((revealed - 0.3).abs < 0.03) s!"Dissolve at 0.3 shows {revealed} of the new page"
    ensure ((List.range (w * h)).all fun i => third.get! (i * 3) != 255 || twoThirds.get! (i * 3) == 255)
      "Dissolve only ever adds new pixels"
    ensure ((← frame "Dissolve" 0.3) == third) "Dissolve is the same each time"
    ensure ((← frame "Dissolve" 0.0).toList.all (· == 0) && (← frame "Dissolve" 1.0).toList.all (· == 255))
      "Dissolve ends"
    -- Glitter sweeps along /Di: the side it starts from is through, the far side untouched.
    for (direction, through, untouched) in [(0, (0, 96, 0, h), (864, w, 0, h)),
        (270, (0, w, 0, 54), (0, w, 486, h)), (315, (0, 96, 0, 54), (864, w, 486, h))] do
      let px ← frame "Glitter" 0.5 direction.toUInt32
      let (a0, a1, b0, b1) := through
      let (c0, c1, d0, d1) := untouched
      ensure (share px a0 a1 b0 b1 == 1.0 && share px c0 c1 d0 d1 == 0.0)
        s!"Glitter at {direction}°: {share px a0 a1 b0 b1} through, {share px c0 c1 d0 d1} beyond"
    -- Fly: the page moves along /Di from (to) just offscreen, scaling with /SS.
    let fly (progress : Float) (direction : UInt32) (scale : Float) (flags : UInt8) : IO ByteArray := do
      let out := dir / "fly.ppm"
      Native.transitionFrame old.toString new.toString out.toString "Fly" progress direction scale flags
      let bytes ← IO.FS.readBinFile out
      return bytes.extract header.utf8ByteSize bytes.size
    let inward ← fly 0.5 0 1.0 4
    ensure (at_ inward 240 270 == 255 && at_ inward 720 270 == 0) "Fly in from the left: halfway, the left half"
    let outward ← fly 0.5 270 1.0 5
    ensure (at_ outward 480 135 == 255 && at_ outward 480 405 == 0) "Fly out downwards: halfway, the top half free"
    let small ← fly 0.0 0 0.5 6
    ensure (at_ small 480 270 == 255 && at_ small 5 5 == 0 && at_ small 230 270 == 0 && at_ small 250 270 == 255)
      "Fly with /Di /None from /SS 0.5: the new page at half size in the middle"
    ensure ((← fly 1.0 0 0.5 6).toList.all (· == 255) && (← fly 1.0 270 1.0 5).toList.all (· == 255)) "Fly ends"
    -- Without /B only changes fly: where the pages agree the old one stays.
    let halves (left right : UInt8) : ByteArray := Id.run do
      let mut px : Array UInt8 := Array.mkEmpty (w * h * 3)
      for _ in [0:h] do
        for x in [0:w] do
          let value := if x < w / 2 then left else right
          px := px.push value |>.push value |>.push value
      return header.toUTF8 ++ ⟨px⟩
    IO.FS.writeBinFile old (halves 0 128)
    IO.FS.writeBinFile new (halves 255 128)
    ensure (at_ (← fly 0.5 0 1.0 4) 240 270 == 128 && at_ (← fly 0.5 0 1.0 0) 240 270 == 0)
      "/B true flies the whole page, /B false only what changed"
    -- For an Emacs canvas: native-endian ARGB32 words, opaque, no header.
    IO.FS.writeBinFile old (plain 0)
    IO.FS.writeBinFile new (plain 255)
    Native.transitionFrame old.toString new.toString (dir / "frame.argb").toString "Fade" 0.5 0 1.0 8
    let words ← IO.FS.readBinFile (dir / "frame.argb")
    ensure (words.size == w * h * 4 && (List.range (w * h)).all fun i =>
        words.get! (4 * i) == 127 && words.get! (4 * i + 1) == 127 && words.get! (4 * i + 2) == 127 &&
        words.get! (4 * i + 3) == 255) "a canvas frame: B G R A bytes, half of white"
    -- Refused: other styles, rasters of other sizes.
    let fails := fun (act : IO Unit) => do try act; pure false catch _ => pure true
    ensure (← fails (Native.transitionFrame old.toString new.toString (dir / "x.ppm").toString "Wipe" 0.5 0))
      "only blended styles"
    IO.FS.writeBinFile new ("P6\n2 2\n255\n".toUTF8 ++ ⟨Array.replicate 12 255⟩)
    ensure (← fails (Native.transitionFrame old.toString new.toString (dir / "x.ppm").toString "Fade" 0.5 0))
      "rasters of other sizes"
    -- Through the worker: its own rasters only, and only the last frames kept.
    let app := (← IO.appPath).parent.get! / "vellumory"
    let pdf := dir / "doc.pdf"
    -- Pages of one size, as a transition needs.
    IO.FS.writeFile pdf (Fixtures.longReader 3)
    let child ← IO.Process.spawn {
        cmd := app.toString, args := #["serve"], stdin := .piped, stdout := .piped,
        stderr := .null, env := #[("XDG_RUNTIME_DIR", some dir.toString)] }
    let request (id : Nat) (method : String) (params : List (String × Json)) : IO Json := do
      child.stdin.putStrLn (Json.mkObj [("id", toJson id), ("method", toJson method),
        ("params", Json.mkObj params)]).compress
      child.stdin.flush
      IO.ofExcept (Json.parse (← child.stdout.getLine))
    let path (reply : Json) := ((reply.getObjVal? "result") >>= (·.getObjValAs? String "path")).toOption.getD ""
    let _ ← request 1 "open" [("path", toJson pdf.toString)]
    let first := path (← request 2 "render" [("page", toJson (0 : Nat)), ("width", toJson (300 : Nat)),
      ("top", toJson (0 : Nat)), ("bottom", toJson (388 : Nat))])
    let second := path (← request 3 "render" [("page", toJson (1 : Nat)), ("width", toJson (300 : Nat)),
      ("top", toJson (0 : Nat)), ("bottom", toJson (388 : Nat))])
    let mut frames : Array String := #[]
    for i in [0:6] do
      let reply ← request (10 + i) "transition-frame" [("old", toJson first), ("new", toJson second),
        ("style", toJson "Dissolve"), ("progress", toJson (i.toFloat / 5))]
      frames := frames.push (path reply)
    ensure (frames.all (·.startsWith dir.toString)) s!"frames in the runtime directory: {frames}"
    let kept ← frames.filterM fun f => (System.FilePath.mk f).pathExists
    ensure (kept == frames.extract 2 6) s!"the last four frames kept: {kept}"
    -- Canvas frames of a slot all go to one file, which the canvas rereads.
    let slotted ← [30, 31].mapM fun id => do
      return path (← request id "transition-frame" [("old", toJson first), ("new", toJson second),
        ("style", toJson "Fade"), ("progress", toJson (0.5 : Float)), ("format", toJson "argb"),
        ("slot", toJson (3 : Nat))])
    ensure (slotted.all (·.endsWith "/canvas-frame-3.argb") && slotted[0]! == slotted[1]!)
      s!"canvas frames in their slot's file: {slotted}"
    let outside ← request 20 "transition-frame" [("old", toJson pdf.toString), ("new", toJson second),
      ("style", toJson "Fade"), ("progress", toJson (0.5 : Float))]
    ensure ((outside.getObjValAs? String "error").toOption.isSome) "a file outside the worker's rasters is refused"
    let (stdin, child) ← child.takeStdin
    stdin.flush
    ensure ((← child.wait) == 0) "worker exits cleanly"
  IO.println "PASS transition frames: Fade mixes, Dissolve grows deterministically, Glitter sweeps along /Di, Fly moves and scales (/SS, /Di /None, /B); own rasters only, last frames kept"

/-- Documents that are wrong on purpose, or only unusual, neither stop the worker
    nor cost it without bound, and get the right answer. -/
def testUnusualDocuments : IO Unit := do
  let page (more : String := "") :=
    s!"<< /Type /Page /Parent 2 0 R /MediaBox [0 0 600 800] /Resources << >> {more}>>"
  let pdf (catalog : String) (pages : String) (more : Array String) := Fixtures.document <| #[
    s!"<< /Type /Catalog /Pages 2 0 R {catalog}>>", "<< /Type /Pages /Kids [3 0 R] /Count 1 >>", pages] ++ more
  -- A form field that is its own kid, twice: 2^32 fields, were they walked.
  let endless ← Native.openDocument (pdf "/AcroForm << /Fields [4 0 R] >> " page
    #["<< /T (a) /FT /Tx /Kids [4 0 R 4 0 R] >>"]).toUTF8 ""
  ensure ((← Native.signedCount endless) == 0) "an endless form has no signature"
  ensure ((← Native.formFields endless) == "[]") "nor fields"
  -- Signed ranges that repeat the file are refused before they are copied.
  let ranges := " ".intercalate (List.replicate 50 "0 400")
  let signed ← Native.openDocument (pdf "/AcroForm << /Fields [4 0 R] >> " page
    #[s!"<< /T (s) /FT /Sig /V << /Type /Sig /SubFilter /adbe.pkcs7.detached /Contents <00> /ByteRange [{ranges}] >> >>"]).toUTF8 ""
  ensure (((← Native.signatures signed).splitOn "more than the file").length == 2) "repeated ranges"
  -- A label far too long costs itself, not the contents; it ends with a whole letter.
  let long := String.ofList (List.replicate 5000 'x')
  let labels ← Native.pageLabels (← Native.openDocument
    (pdf s!"/PageLabels << /Nums [0 << /P ({long}) >>] >> " page #[]).toUTF8 "")
  ensure (labels.map (·.length) == #[200]) s!"a long label is cut: {labels.map (·.length)}"
  -- An address keeps its end in reading mode.
  let address := "https://example.org/?q=" ++ String.ofList (List.replicate 900 'a') ++ "END"
  let linked ← Native.openDocument (Fixtures.document #[
    "<< /Type /Catalog /Pages 2 0 R >>", "<< /Type /Pages /Kids [3 0 R] /Count 1 >>",
    "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << /Font << /F1 4 0 R >> >> /Contents 5 0 R /Annots [6 0 R] >>",
    "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>",
    Fixtures.stream "BT /F1 20 Tf 50 700 Td (A link here) Tj ET\n",
    s!"<< /Type /Annot /Subtype /Link /Rect [40 690 300 725] /A << /S /URI /URI ({address}) >> >>"]).toUTF8 ""
  ensure (((← Native.pageReflow linked 0 0).splitOn (address ++ "\"")).length > 1) "a long address is whole"
  let cookie ← Native.Cookie.new
  cookie.abort
  for stopped in #[Native.pageReflowWith linked cookie 0 0, Native.contentBoxWith linked cookie 0] do
    let said ← try let _ ← stopped; pure "done" catch e => pure (toString e)
    ensure (said == "cancelled") s!"a cancelled page stops: {said}"
  -- Blank pages pack more than 200 to 1, which is no attack.
  let blank := ByteArray.mk (Array.replicate 30000000 32)
  ensure ((← Native.gunzip (← Native.gzip blank)).size == blank.size) "a file that packs well"
  ensure (Worker.safeFileName "../a/b.txt" == "b.txt") "a name without directories"
  let name := Worker.safeFileName (String.ofList (List.replicate 120 '漢') ++ ".txt")
  ensure (name.utf8ByteSize ≤ 200 && name.endsWith "漢.txt") s!"a long name keeps its ending: {name.utf8ByteSize}"
  withScratchDir fun dir => do
    -- Only what CropBox and MediaBox share is shown, and cut by a region.
    let wide := dir / "wide.pdf"
    let half := dir / "half.pdf"
    IO.FS.writeFile wide (pdf "" (page "/CropBox [0 0 1200 800] ") #[])
    let _ ← Native.compose #[wide.toString] ⟨#[1, 1, 0, 0, 0.5, 1]⟩ half.toString
    ensure ((← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile half) "")) == #[(300, 800)]) "half of the page shown"
    -- The same bytes are another page as text than as HTML.
    let (text, html) := (dir / "s.txt", dir / "s.html")
    for file in #[text, html] do IO.FS.writeFile file "plain words &amp; more"
    let app := (← IO.appPath).parent.get! / "vellumory"
    let picture (file : System.FilePath) : IO ByteArray := do
      let out ← IO.Process.run { cmd := app.toString, args := #["render", file.toString, "1", "200"],
                                 env := #[("XDG_CACHE_HOME", some (dir / "cache").toString)] }
      IO.FS.readBinFile (← IO.ofExcept ((← IO.ofExcept (Json.parse out)).getObjValAs? String "path"))
    ensure ((← picture text) != (← picture html)) "text and HTML of the same bytes"
    -- An attachment its reader has changed is kept, and not given out for the original.
    let hash ← Native.sha256 "original".toUTF8
    let place := dir / "attached"
    IO.FS.createDirAll place
    ensure ((← Worker.attachmentPlace place "a.txt" hash) == (place / "a.txt", false)) "a new attachment"
    IO.FS.writeFile (place / "a.txt") "original"
    ensure ((← Worker.attachmentPlace place "a.txt" hash) == (place / "a.txt", true)) "the one there"
    IO.FS.writeFile (place / "a.txt") "changed"
    ensure ((← Worker.attachmentPlace place "a.txt" hash) == (place / "2" / "a.txt", false)) "beside the changed one"
  IO.println "PASS unusual documents: endless forms, repeated ranges, long labels, addresses and names, packed blanks, boxes, types"

def testWorkerDocuments : IO Unit := do
  let app := (← IO.appPath).parent.get! / "vellumory"
  withScratchDir fun dir => do
    let first := dir / "first.pdf"
    let second := dir / "second.pdf"
    IO.FS.writeFile first Fixtures.reader
    IO.FS.writeFile second (Fixtures.longReader 5)
    let child ← IO.Process.spawn {
        cmd := app.toString, args := #["serve"], stdin := .piped, stdout := .piped,
        stderr := .null, env := #[("XDG_RUNTIME_DIR", some dir.toString)] }
    let send (json : Json) := do child.stdin.putStrLn json.compress; child.stdin.flush
    let request (id : Nat) (method : String) (params : List (String × Json)) :=
      send <| Json.mkObj [("id", toJson id), ("method", toJson method), ("params", Json.mkObj params)]
    let replies : IO (Array Json) := do
      let mut out := #[]
      for _ in [0:2] do out := out.push (← IO.ofExcept (Json.parse (← child.stdout.getLine)))
      return out
    let byId (rs : Array Json) (id : Nat) := rs.find? fun r => (r.getObjValAs? Nat "id").toOption == some id
    let pages (r : Option Json) := r.bind fun r => (r.getObjVal? "result" >>= (·.getObjValAs? (Array Json) "pages")).toOption |>.map (·.size)
    request 1 "open" [("path", toJson first.toString), ("doc", toJson (1 : Nat))]
    request 2 "open" [("path", toJson second.toString), ("doc", toJson (2 : Nat))]
    let opened ← replies
    ensure (pages (byId opened 1) == some 3 && pages (byId opened 2) == some 5) "two documents open in one worker"
    request 3 "text" [("page", toJson (0 : Nat)), ("doc", toJson (1 : Nat))]
    request 4 "text" [("page", toJson (4 : Nat)), ("doc", toJson (2 : Nat))]
    let texts ← replies
    let text (id : Nat) := ((byId texts id).bind fun r => (r.getObjVal? "result" >>= (·.getObjValAs? String "text")).toOption).getD ""
    ensure (((text 3).splitOn "Vellumory / 1").length > 1) "the first document answers for doc 1"
    ensure ((byId texts 4).bind fun r => (r.getObjVal? "result").toOption).isSome "the second answers for its page 5"
    request 5 "close" [("doc", toJson (1 : Nat))]
    request 6 "text" [("page", toJson (0 : Nat)), ("doc", toJson (1 : Nat))]
    let closed ← replies
    ensure (((byId closed 6).bind fun r => (r.getObjValAs? String "error").toOption) ==
      some "The document is not open in the worker: reload it")
      "a closed document is gone"
    request 7 "text" [("page", toJson (0 : Nat)), ("doc", toJson (2 : Nat))]
    let _ ← child.stdout.getLine
    let (stdin, child) ← child.takeStdin
    stdin.flush
    ensure ((← child.wait) == 0) "worker exits cleanly"
  IO.println "PASS one worker for many documents: requests by document, close"

/-- A book of CHAPTERS long chapters: its layout, made when it is opened, takes
    far longer than a page of another document. -/
def longBook (dir : System.FilePath) (chapters : Nat) : IO System.FilePath := do
  let words := String.join (List.replicate 1500 "peace and war and which little evening ")
  let chapter := s!"<p>{words}</p>"
  let body := String.join (List.replicate chapters chapter)
  let book := dir / "book.fb2"
  IO.FS.writeFile book <| "<?xml version=\"1.0\" encoding=\"utf-8\"?>" ++
    "<FictionBook xmlns=\"http://www.gribuser.ru/xml/fictionbook/2.0\"><body><section>" ++ body ++
    "</section></body></FictionBook>"
  return book

/-- While one document is being opened, the others are answered; what is asked
    of it meanwhile waits for it, in order, and can be cancelled. -/
def testOpeningKeepsNothingWaiting : IO Unit := do
  let app := (← IO.appPath).parent.get! / "vellumory"
  withScratchDir fun dir => do
    let paper := dir / "paper.pdf"
    IO.FS.writeFile paper Fixtures.reader
    let book ← longBook dir 60
    let child ← IO.Process.spawn {
        cmd := app.toString, args := #["serve"], stdin := .piped, stdout := .piped,
        stderr := .null, env := #[("XDG_RUNTIME_DIR", some dir.toString), ("XDG_CACHE_HOME", some dir.toString)] }
    let request (id : Nat) (method : String) (params : List (String × Json)) := do
      child.stdin.putStrLn (Json.mkObj [("id", toJson id), ("method", toJson method), ("params", Json.mkObj params)]).compress
      child.stdin.flush
    let reply : IO Json := do IO.ofExcept (Json.parse (← child.stdout.getLine))
    let number (r : Json) := (r.getObjValAs? Nat "id").toOption.getD 0
    let good (r : Json) := (r.getObjVal? "result").toOption.isSome
    let doc (n : Nat) := ("doc", toJson n)
    let page := ("page", toJson (0 : Nat))
    request 1 "open" [("path", toJson paper.toString), doc 1]
    ensure (good (← reply)) "the paper opens"
    request 2 "open" [("path", toJson book.toString), doc 2]
    request 3 "text" [page, doc 2]
    request 4 "text" [page, doc 2]
    request 5 "cancel" [("ids", toJson [4])]
    request 6 "text" [page, doc 1]
    request 7 "render" [page, doc 1, ("width", toJson (300 : Nat)), ("top", toJson (0 : Nat)), ("bottom", toJson (100 : Nat))]
    request 8 "close" [doc 2]
    request 9 "text" [page, doc 2]
    let mut replies := #[]
    for _ in [0:8] do replies := replies.push (← reply)
    let order := (replies.map number).toList
    let place (id : Nat) := order.idxOf id
    ensure (order.mergeSort == [2, 3, 4, 5, 6, 7, 8, 9]) s!"every request is answered once: {order}"
    for id in [4, 5, 6, 7] do
      ensure (place id < place 2) s!"request {id} is answered while the book is opened: {order}"
    ensure (place 2 < place 3 && place 2 < place 8) s!"what is asked of the book waits for it: {order}"
    for r in replies do
      let error := (r.getObjValAs? String "error").toOption
      let expected := match number r with
        | 4 => some "cancelled"
        | 9 => some "The document is not open in the worker: reload it"
        | _ => none
      ensure (error == expected) s!"request {number r}: {r.compress.take 300}"
    -- A file that does not open answers so, and what waited for it as well.
    request 10 "open" [("path", toJson (dir / "missing.pdf").toString), doc 3]
    request 11 "text" [page, doc 3]
    for _ in [0:2] do ensure (!good (← reply)) "a missing file answers with an error"
    request 12 "text" [page, doc 1]
    ensure (good (← reply)) "the paper is still open"
    -- What was asked to be opened is answered even when the client leaves.
    request 13 "open" [("path", toJson book.toString), doc 4]
    let (stdin, child) ← child.takeStdin
    stdin.flush
    let last ← IO.ofExcept (Json.parse (← child.stdout.getLine))
    ensure (number last == 13 && good last) "the last open is answered"
    ensure ((← child.wait) == 0) "worker exits cleanly"
  IO.println "PASS a slow document keeps no other waiting; its own requests wait in order"

/-- The text of a DjVu file as `djvused -e output-txt` prints it, and the
    PDF of invisible text made of it: read back by MuPDF, word for word. -/
def testTextLayer : IO Unit := do
  let script := "select; remove-txt\n# ------------------------- \nselect \"b.djvu\" # page 2\nset-txt\n" ++
    "(page 0 0 800 1000\n (line 100 900 700 940\n  (word 100 900 300 940 \"Caf\\303\\251\")\n" ++
    "  (word 320 900 700 940 \"\\\"quoted\\\" (it)\")))\n\n.\n" ++
    "# ------------------------- \nselect \"c.djvu\" # page 3\nset-txt\n(page 0 0 800 1000 \"\")\n\n.\n"
  let pages := TextLayer.pages script
  ensure (pages.size == 2 && pages[0]!.1 == 2) s!"pages of the script: {pages.size}"
  let words := pages[0]!.2.words
  ensure (words.map (·.text) == #["Café", "\"quoted\" (it)"]) s!"words: {words.map (·.text)}"
  -- A word has its own sides, and the bottom and height of its line.
  ensure (words[1]!.left == 320 && words[1]!.right == 700 && words[1]!.bottom == 900 && words[1]!.height == 40)
    "box of a word"
  ensure pages[1]!.2.words.isEmpty "a page with empty text has no words"
  -- Letters with boxes of their own make words, which end at blanks; a text
  -- of several lines in one box has them one above the other.
  let read (text : String) := ((TextLayer.parse text.toUTF8 0).bind (TextLayer.pageOf ·.1)).elim #[] (·.words)
  let spelled := read "(page 0 0 400 200 (line 10 100 200 130 (word 10 101 42 129 (char 10 101 26 129 \"H\") (char 26 101 42 129 \"i\"))
    (char 50 100 60 130 \"y\") (char 60 100 70 130 \" \")))"
  ensure (spelled.map (fun w => (w.text, w.left, w.right, w.bottom, w.height)) == #[("Hi", 10, 42, 100, 30), ("y", 50, 60, 100, 30)])
    s!"letters: {spelled.map (·.text)}"
  let spelled := read "(page 0 0 400 200 (line 0 0 90 30 (char 0 0 9 30 \"a\") (char 9 0 18 30 \"b\") (char 18 0 27 30 \" \") (char 27 0 36 30 \"c\")))"
  ensure (spelled.map (fun w => (w.text, w.left, w.right)) == #[("ab", 0, 18), ("c", 27, 36)]) "letters of a line"
  let whole := read "(page 0 0 400 200 \"One\\nTwo\\n\")"
  ensure (whole.map (fun w => (w.text, w.bottom, w.height)) == #[("One", 100, 100), ("Two", 0, 100)]) "lines of a page's text"
  -- Characters beyond the basic plane, and a word that begins off the page.
  let far := TextLayer.document #[(400, 200)] #[(1, { width := 400, height := 200, words := #[
    { left := -3.25, right := 90, bottom := 100, height := 30, text := "a𝔸𝕏" }] })]
  ensure (((← Native.pageText (← Native.openDocument far "") 0).splitOn "a𝔸𝕏").length == 2) "mathematical letters read back"
  ensure (((TextLayer.content { width := 400, height := 200, words := #[
    { left := -3.25, right := 90, bottom := 100, height := 30, text := "a" }] } 400 200).splitOn " -3.25 100.00 Tm").length == 2)
    "a place left of the page"
  -- The parts of a conversion: every page once, in order.
  for (count, size) in [(0, 4), (1, 4), (4, 4), (557, 18), (9, 0)] do
    let covered := (TextLayer.ranges count size).flatMap fun (first, last) =>
      (Array.range (last + 1 - first)).map (· + first)
    ensure (covered == (Array.range count).map (· + 1)) s!"parts of {count} pages by {size}"
  -- The page's size is the file's, not the box of its text; page 3 is turned.
  let pages ← IO.ofExcept <| TextLayer.sized pages
    "width=10 height=10\nwidth=800 height=1000\nwidth=700 height=900 rotation=1\n"
  ensure (pages.map (fun (_, p) => (p.width, p.height, p.turns)) == #[(800, 1000, 0), (700, 900, 1)]) "page sizes"
  ensure ((TextLayer.sized pages "width=10 height=10\n").toOption.isNone) "a page without a size"
  ensure ((List.range 4).map (TextLayer.turned · 800 1000 100 900) == [(100, 900), (100, 100), (700, 100), (900, 700)])
    "a place on a turned page"
  let bytes := TextLayer.document #[(400, 500), (400, 500), (400, 500)] pages
  let doc ← Native.openDocument bytes ""
  ensure ((← Native.pageSizes doc) == #[(400, 500), (400, 500), (400, 500)]) "page sizes of the text document"
  ensure ((← Native.pageText doc 0).trimAscii.isEmpty) "a page without text is empty"
  let text ← Native.pageText doc 1
  ensure ((text.splitOn "Café").length == 2 && (text.splitOn "\"quoted\" (it)").length == 2) s!"text read back: {text}"
  -- Its outline: pages by name and by number, an address, and entries that
  -- lead nowhere; read back by MuPDF with their levels.
  let names := TextLayer.pageNames
    "     I     8630  dict.iff\n   1 P    16000  a.djvu\n   2 P     7019  2nd page.djvu T=Two\n   3 P     6895  1\n"
  ensure (names == #["a.djvu", "2nd page.djvu", "1"]) s!"page names: {names}"
  let entries := TextLayer.outline names <|
    "(bookmarks\n (\"Caf\\303\\251\" \"\"\n  (\"by name\" \"#2nd page.djvu\" (\"deep\" \"#2\"))\n  (\"named 1\" \"#1\"))\n" ++
    " (\"gone\" \"#9\") (\"web\" \"https://example.org/\"))\n"
  ensure (entries == #[("Café", "", 0), ("by name", "#page=2", 1), ("deep", "#page=2", 2), ("named 1", "#page=3", 1),
    ("gone", "", 0), ("web", "https://example.org/", 0)]) s!"outline: {repr entries}"
  ensure (TextLayer.outline names "" == #[]) "no outline"
  IO.FS.withTempDir fun directory => do
    let file := directory / "outline.pdf"
    IO.FS.writeBinFile file bytes
    -- Links: a box to a page by name, a polygon to an address, one to the next
    -- page; page 3 of 700 by 900 pixels is shown turned, 400 by 500 points.
    let areas := "(background #FFFFFF)\n(maparea \"#a.djvu\" \"say \\\"so\\\"\" (rect 80 100 160 200) (none))\n" ++
      "(maparea (url \"https://example.org/\" \"_blank\") \"\" (poly 400 500 800 500 600 1000) (xor))\n" ++
      "(maparea \"#+1\" \"\" (oval 0 0 80 100))\n(maparea \"\" \"a note\" (rect 1 1 5 5))\n"
    let annotations := "select; remove-ant\nselect \"x\" # page 2\nset-ant\n" ++ areas ++
      "\n.\nselect \"y\" # page 3\nset-ant\n(maparea \"#-2\" \"\" (rect 70 90 70 90))\n\n.\n"
    let (addresses, numbers) ← IO.ofExcept <| TextLayer.pageLinks names annotations
      "width=10 height=10\nwidth=800 height=1000\nwidth=700 height=900 rotation=1\n" #[(400, 500), (400, 500), (900, 700)]
    ensure (addresses == #["#page=1", "https://example.org/", "#page=3", "#page=1"]) s!"links: {addresses}"
    ensure (numbers.toList == [1, 40, 350, 120, 450, 1, 200, 0, 400, 250, 1, 0, 450, 40, 500, 2, 720, 560, 810, 630])
      s!"areas: {numbers.toList}"
    Native.addNavigation file.toString (entries.map (·.1)) (entries.map (·.2.1)) ⟨entries.map (·.2.2)⟩
      addresses.pop (numbers.toList.take 15).toFloatArray
    let linked ← Native.pageLinks (← Native.openDocument (← IO.FS.readBinFile file) "") 1
    ensure (linked.map (fun l => (l.page, l.external)) == #[(some 0, false), (none, true), (some 2, false)] &&
      (linked.map (·.x0)) == #[40, 200, 0] && (linked.map (·.y1)) == #[450, 250, 500]) s!"links read back: {(toJson linked).compress}"
    let read ← Native.outline (← Native.openDocument (← IO.FS.readBinFile file) "")
    ensure (read.map (fun e => (e.title, e.depth, e.page)) == #[("Café", 0, none), ("by name", 1, some 1),
      ("deep", 2, some 1), ("named 1", 1, some 2), ("gone", 0, none), ("web", 0, none)])
      s!"outline read back: {(toJson read).compress}"
  IO.println "PASS the text and outline of a DjVu file: read from djvused, written, read back"

def main (args : List String) : IO UInt32 := do
  match args with
  | "--echo-args" :: rest => IO.println (toJson rest).compress; return 0
  | ["--exit-seven"] => return 7
  -- A program with a secret, ended by a signal.
  | ["--hold-secret", "directory"] =>
    withSecretDir #["arguments"] fun dir => do
      IO.FS.writeFile (dir / "arguments") "secret"
      IO.println dir
      (← IO.getStdout).flush
      IO.sleep 20000
    return 0
  | ["--hold-secret", file] =>
    guarding #[file] do
      IO.FS.writeFile file "secret"
      IO.println "ready"
      (← IO.getStdout).flush
      IO.sleep 20000
    return 0
  | ["--echo-context"] =>
    IO.println (toJson #[(← IO.currentDir).toString,
      (← IO.getEnv "VELLUMORY_TEST_VALUE").getD ""]).compress
    return 0
  | _ =>
    try
      testJson
      testTextLayer
      testGeometry
      testShell
      testPdf
      testCli
      testNative
      testSearch
      testSelectionColumns
      testForgetCaches
      testWorkerProtocol
      testUnusualDocuments
      testWorkerDocuments
      testOpeningKeepsNothingWaiting
      testTransitionFrames
      testTurnFrames
      testContentBox
      testPageReflow
      testCompose
      testReflow
      testRuntimeSweep
      testPreflight
      testPersistentRasters
      testEdit
      testEditPacked
      testEditKeepsWhatIsThere
      testEditAnnotationNumbers
      testEditSecretsAndDamage
      testStore
      testStringEncodings
      testDeepOutline
      testSpooled
      testOwnOptions
      testValidateAndOcr
      testFeatures
      testDiff
      testSynctex
      testMetadata
      testAssociatedFiles
      testRepairMetadata
      testStampAndEncryption
      testAnnotations
      testAnnotationStyleAndMove
      testFreeText
      testBooksAndOffice
      testSignatures
      testForms
      testTransforms
      testCopiesImagesVersion
      return 0
    catch e =>
      -- On stdout too, after everything already printed: stderr is unbuffered.
      IO.println s!"FAIL: {e}"
      (← IO.getStdout).flush
      IO.eprintln s!"FAIL: {e}"
      return 1
