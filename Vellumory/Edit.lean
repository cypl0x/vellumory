import Vellumory.Json
import Vellumory.Shell
import Vellumory.History
import Vellumory.Native
import Vellumory.Tools
import Vellumory.Metadata
import Vellumory.Validate
import Vellumory.Pdf
import Std.Time.DateTime.Timestamp
import Std.Data.HashMap

/-! Safe, reversible document edits.

Every edit runs qpdf on an immutable snapshot from the content-addressed
store, checks the result, stores it, records it in the document's history,
and only then replaces the file atomically. The file is never edited in
place, and no state is ever deleted: undo, redo and checkout move between
stored snapshots. If the file changed since the history last saw it, that
external state is recorded first, so it can always be returned to.

Snapshots are durable data, not cache: they live in `$XDG_DATA_HOME`, so
clearing caches never destroys history. -/

open System

namespace Vellumory.Edit

inductive Operation where
  /-- Keep these 1-based pages in this order: reorders, deletes or duplicates. -/
  | select (pages : Array Nat)
  /-- Rotate pages clockwise by a multiple of 90 degrees. -/
  | rotate (pages : Array Nat) (degrees : Int)
  /-- Append all pages of other documents. -/
  | append (files : Array String)
  /-- Lossless: object streams, Flate recompression at level 9. -/
  | compress
  /-- As `compress`, with Zopfli's search for the shortest Flate stream: some
      hundred times slower, smaller again. qpdf has it when built with it. -/
  | compressMore
  | linearize
  | decrypt (password : String)
  /-- qpdf page-label specs such as `1:r` or `5:D/1/A-`. -/
  | setLabels (specs : Array String)
  | removeLabels
  /-- RELATIONSHIP (Source, Data, Supplement, …) makes it an associated file (PDF/A-3, -4f). -/
  | attach (file key description relationship : String)
  | detach (key : String)
  /-- Add a searchable text layer with ocrmypdf; `mode` is skip, redo or force. -/
  | ocr (languages : String) (mode : String)
  /-- veraPDF's metadata fixer, for FLAVOUR (`0`: the one the document claims,
      or PDF/A-1b): it writes the claim of a document that keeps every other
      rule, removes the claim of one that does not, adds missing XMP, and for
      PDF/A-1 makes the Info dictionary agree with the XMP. -/
  | fixMetadata (flavour : String)
  /-- Adopt an edited QDF rendering of the document (from `vellumory qdf`). -/
  | syntax (qdf : String)
  /-- Info, XMP, language and title display, kept consistent; DATE (ISO 8601)
      is the modification date, recorded so replaying the edit is deterministic. -/
  | metadata (set : Array (String × String)) (remove : Array String) (date : String)
  /-- The first page of FILE drawn over (or, UNDER, beneath) the PAGES given in
      qpdf page-range syntax: a stamp, watermark or letterhead. -/
  | stamp (file : String) (under : Bool) (pages : String)
  /-- AES-256 encryption. Passwords are never recorded; PRINT is full, low or
      none, MODIFY all, annotate, form, assembly or none. -/
  | encrypt (user owner : String) (print modify : String) (extract : Bool) (readableMetadata : Bool := false)
  /-- The encryption of FILE: its passwords and permissions. PASSWORD opens
      FILE; it is not recorded. -/
  | copyEncryption (file password : String)
  /-- All attachments of FILE, their names after PREFIX. PASSWORD opens FILE;
      it is not recorded. -/
  | copyAttachments (file password namePrefix : String)
  /-- Images recompressed as JPEG of QUALITY (0 to 100) where that is smaller;
      not those narrower or lower than SMALLEST pixels. -/
  | recompressImages (quality smallest : Nat)
  /-- The PDF version the document says it is, such as 1.7 or 2.0. -/
  | setVersion (version : String)
  /-- A KIND annotation (Highlight, Underline, StrikeOut, Squiggly on QUADS, 8 numbers
      each; Text at RECT; FreeText from RECT's corner, its text SIZE points) on
      one-based PAGE, dated TIME (seconds since 1970). -/
  | annotate (page : Nat) (kind : String) (quads rect color : Array Float) (contents author : String)
      (time : Float) (size : Float := 12)
  | annotationEdit (page object : Nat) (contents : String) (time : Float)
  | annotationDelete (page object : Nat)
  /-- A new COLOR (3 numbers from 0 to 1, or none to keep) and OPACITY (from 0
      to 1, or none to keep) for annotation OBJECT on one-based PAGE. -/
  | annotationStyle (page object : Nat) (color : Array Float) (opacity : Option Float) (time : Float)
  /-- Annotation OBJECT on one-based PAGE moved DX points right and DY down,
      its appearance kept as it was drawn. -/
  | annotationMove (page object : Nat) (dx dy : Float) (time : Float)
  /-- Form fields set by fully qualified name; JavaScript triggers never run. -/
  | fillForm (values : Array (String × String))
  /-- One of qpdf's transformations of the whole document, by name (`transforms`). -/
  | transform (kind : String)
  /-- Pages taken in turn from this document and from FILES, GROUP at a time
      (qpdf's --collate); REVERSE takes the files' pages from the last one,
      as for the back sides of a stack scanned without turning it over. -/
  | interleave (files : Array String) (group : Nat) (reverse : Bool)
  /-- qpdf with these options, as the user typed them (`refusedOption`). -/
  | qpdf (options : Array String)
  deriving Inhabited

/-- qpdf's whole-document transformations: name, what the history says, qpdf's
    arguments. Annotations are flattened with their appearances generated
    first, as qpdf's manual advises for form fields without one. -/
def transforms : Array (String × String × Array String) := #[
  ("flatten-annotations", "flatten annotations and form fields into the pages",
    #["--generate-appearances", "--flatten-annotations=all"]),
  ("flatten-rotation", "turn page rotation into page content", #["--flatten-rotation"]),
  ("generate-appearances", "generate the appearances of form fields", #["--generate-appearances"]),
  ("coalesce-contents", "join each page's content streams into one", #["--coalesce-contents"]),
  ("externalize-inline-images", "turn inline images into image objects", #["--externalize-inline-images"]),
  ("remove-restrictions", "remove encryption, signature and permission restrictions",
    #["--remove-restrictions"]),
  ("remove-info", "remove the information dictionary", #["--remove-info"]),
  ("remove-xmp", "remove the XMP metadata", #["--remove-metadata"]),
  ("remove-form", "remove the interactive form", #["--remove-acroform"]),
  ("remove-structure", "remove the structure tree (tags)", #["--remove-structure"]),
  ("optimize-images", "recompress images as JPEG where smaller (lossy)", #["--optimize-images"])]

/-- The name of a qpdf OPTION, without its hyphens (qpdf takes one as well as
    two) and its value; "" for a word that is no option. -/
def optionName (option : String) : String :=
  if option.startsWith "-" then ((option.dropWhile (· == '-')).toString.splitOn "=").headD "" else ""

/-- Options with which qpdf tells about a document in place of writing one. -/
def reportingOptions : List String :=
  ["check", "check-linearization", "filtered-stream-data", "is-encrypted", "json", "json-help", "json-key",
   "json-object", "json-stream-data", "list-attachments", "raw-stream-data", "requires-password",
   "show-attachment", "show-encryption", "show-encryption-key", "show-linearization", "show-npages",
   "show-object", "show-pages", "show-xref", "with-images"]

/-- Options that change how a report is made, and write nothing either. -/
def reportSettings : List String :=
  ["decode-level", "ignore-xref-streams", "no-warn", "password-mode", "suppress-password-recovery",
   "suppress-recovery", "verbose"]

/-- What follows `--encrypt`, and means nothing without it. -/
def encryptionSettings : List String :=
  ["accessibility", "allow-insecure", "allow-weak-crypto", "annotate", "assemble", "bits", "cleartext-metadata",
   "extract", "force-R5", "force-V4", "form", "modify", "modify-other", "owner-password", "print", "use-aes",
   "user-password"]

/-- Why an edit does not take a word among qpdf's options, or none. qpdf runs
    on a snapshot and writes the one file that is then checked and recorded: an
    option may not have it write another, or over the snapshot. The history
    keeps the options, so none may carry a password. An argument file could
    hold any of these. -/
def refusedOption (option : String) : Option String :=
  let name := optionName option
  if option.startsWith "@" then some "options from a file are not taken"
  else if ["replace-input", "empty", "job-json-file", "json-input", "json-output"].contains name then
    some "an edit reads and writes the document itself"
  else if name == "linearize-pass1" then some "it writes another file"
  else if ["completion-bash", "completion-zsh", "copyright", "help", "job-json-help", "json-stream-prefix",
      "show-crypto", "version", "zopfli"].contains name then some "it writes no document"
  else if name == "split-pages" then some "splitting writes other files; there is a command for it"
  else if ["encrypt", "decrypt", "copy-encryption", "encryption-file-password", "password", "password-file",
      "password-is-hex-key"].contains name then
    some "the history would keep a password; there are commands for encryption"
  else if encryptionSettings.contains name then some "it belongs to --encrypt; there are commands for encryption"
  else if reportingOptions.contains name then some "it reports, and writes no document"
  else none

def transformOf (kind : String) : Option (String × Array String) :=
  (transforms.find? (·.1 == kind)).map (·.2)

/-- qpdf's levels of what may be changed, each with all below it. -/
def modifyLevels : List String := ["all", "annotate", "form", "assembly", "none"]

/-- Single permissions to change a document, and qpdf's option for each. -/
def modifyParts : List (String × String) :=
  [("assembly", "--assemble=y"), ("form", "--form=y"), ("annotate", "--annotate=y"),
   ("other", "--modify-other=y")]

/-- qpdf's arguments for MODIFY: one of its levels, or single permissions
    joined by `+` (`form+annotate`: forms and annotations, not assembly),
    which its levels cannot say. None for what is neither. -/
def modifyArguments (modify : String) : Option (List String) :=
  if modifyLevels.contains modify then some [s!"--modify={modify}"] else
    let parts := modify.splitOn "+"
    if parts.isEmpty || parts.eraseDups.length != parts.length then none else
      (parts.mapM fun part => (modifyParts.find? (·.1 == part)).map (·.2)).map ("--modify=none" :: ·)

def pageList (pages : Array Nat) : String := ",".intercalate (pages.toList.map toString)

def Operation.label : Operation → String
  | .select pages => s!"keep pages {pageList pages}"
  | .rotate pages degrees => s!"rotate pages {pageList pages} by {if degrees > 0 then "+" else ""}{degrees}°"
  | .append files => s!"append {", ".intercalate (files.toList.map fun f => (FilePath.mk f).fileName.getD f)}"
  | .compress => "compress losslessly"
  | .compressMore => "compress losslessly with Zopfli"
  | .linearize => "linearize for fast web view"
  | .decrypt _ => "remove encryption"
  | .setLabels specs => s!"set page labels {" ".intercalate specs.toList}"
  | .removeLabels => "remove page labels"
  | .attach file key _ relationship =>
    s!"attach {(FilePath.mk file).fileName.getD file} as {key}{if relationship.isEmpty then "" else s!" ({relationship.toLower} of the document)"}"
  | .detach key => s!"remove attachment {key}"
  | .ocr languages mode => s!"recognize text ({languages}, {mode})"
  | .fixMetadata flavour =>
    s!"repair metadata with veraPDF{if flavour == "0" then "" else s!" (as {flavour})"}"
  | .syntax _ => "edit PDF syntax"
  | .metadata set remove _ => s!"set metadata ({", ".intercalate ((set.map (·.1) ++ remove).toList)})"
  | .stamp file under pages =>
    s!"{if under then "underlay" else "stamp"} {(FilePath.mk file).fileName.getD file} on pages {pages}"
  | .encrypt user _ print modify extract readable =>
    s!"encrypt (AES-256{if user.isEmpty then "" else ", password to open"}; print {print}, modify {modify}{if extract then "" else ", no copying"}{if readable then ", metadata readable" else ""})"
  | .copyEncryption file _ => s!"encrypt as {(FilePath.mk file).fileName.getD file}"
  | .copyAttachments file .. => s!"copy the attachments of {(FilePath.mk file).fileName.getD file}"
  | .recompressImages quality smallest =>
    s!"recompress images as JPEG where smaller (lossy; quality {quality}{if smallest == 0 then "" else s!", from {smallest} pixels"})"
  | .setVersion version => s!"set the PDF version to {version}"
  | .annotate page kind .. =>
    s!"{if kind == "Text" then "note" else if kind == "FreeText" then "text" else kind.toLower} on page {page}"
  | .annotationEdit page .. => s!"edit annotation on page {page}"
  | .annotationDelete page _ => s!"delete annotation on page {page}"
  | .annotationStyle page _ color opacity _ =>
    let opacity := opacity.map fun o => s!"opacity {(o * 100).round.toUInt64}%"
    s!"restyle annotation on page {page} ({", ".intercalate ((if color.isEmpty then [] else ["colour"]) ++ opacity.toList)})"
  | .annotationMove page .. => s!"move annotation on page {page}"
  | .fillForm values => s!"fill form ({", ".intercalate (values.map (·.1)).toList})"
  | .transform kind => ((transformOf kind).map (·.1)).getD kind
  | .interleave files group reverse =>
    s!"interleave with {", ".intercalate (files.toList.map fun f => (FilePath.mk f).fileName.getD f)}{if group > 1 then s!", {group} pages at a time" else ""}{if reverse then ", their pages from the last" else ""}"
  | .qpdf options => s!"qpdf {" ".intercalate options.toList}"

def Operation.toJson : Operation → Json
  | .select pages => .mkObj [("op", .str "select"), ("pages", Vellumory.toJson pages)]
  | .rotate pages degrees => .mkObj [("op", .str "rotate"), ("pages", Vellumory.toJson pages),
      ("degrees", .num (Float.ofInt degrees))]
  | .append files => .mkObj [("op", .str "append"), ("files", Vellumory.toJson files)]
  | .compress => .mkObj [("op", .str "compress")]
  | .compressMore => .mkObj [("op", .str "compress-more")]
  | .linearize => .mkObj [("op", .str "linearize")]
  | .qpdf options => .mkObj [("op", .str "qpdf"), ("options", Vellumory.toJson options)]
  | .decrypt _ => .mkObj [("op", .str "decrypt")]   -- the password is never recorded
  | .setLabels specs => .mkObj [("op", .str "labels"), ("specs", Vellumory.toJson specs)]
  | .removeLabels => .mkObj [("op", .str "remove-labels")]
  | .attach file key description relationship => .mkObj [("op", .str "attach"), ("file", .str file),
      ("key", .str key), ("description", .str description), ("relationship", .str relationship)]
  | .detach key => .mkObj [("op", .str "detach"), ("key", .str key)]
  | .ocr languages mode => .mkObj [("op", .str "ocr"), ("languages", .str languages), ("mode", .str mode)]
  | .fixMetadata flavour => .mkObj [("op", .str "fix-metadata"), ("flavour", .str flavour)]
  | .syntax _ => .mkObj [("op", .str "syntax")]
  | .metadata set remove date => .mkObj [("op", .str "metadata"),
      ("set", .obj (set.map fun (k, v) => (k, .str v))), ("remove", Vellumory.toJson remove), ("date", .str date)]
  | .stamp file under pages => .mkObj [("op", .str "stamp"), ("file", .str file), ("under", .bool under),
      ("pages", .str pages)]
  -- Neither password is ever recorded.
  | .encrypt _ _ print modify extract readable => .mkObj [("op", .str "encrypt"), ("print", .str print),
      ("modify", .str modify), ("extract", .bool extract), ("readable-metadata", .bool readable)]
  | .copyEncryption file _ => .mkObj [("op", .str "copy-encryption"), ("file", .str file)]
  | .copyAttachments file _ namePrefix => .mkObj [("op", .str "copy-attachments"), ("file", .str file),
      ("prefix", .str namePrefix)]
  | .recompressImages quality smallest => .mkObj [("op", .str "recompress-images"),
      ("quality", Vellumory.toJson quality), ("smallest", Vellumory.toJson smallest)]
  | .setVersion version => .mkObj [("op", .str "version"), ("version", .str version)]
  | .annotate page kind quads rect color contents author time size => .mkObj [("op", .str "annotate"),
      ("page", Vellumory.toJson page), ("kind", .str kind), ("quads", .arr (quads.map .num)),
      ("rect", .arr (rect.map .num)), ("color", .arr (color.map .num)), ("contents", .str contents),
      ("author", .str author), ("time", .num time), ("size", .num size)]
  | .annotationEdit page object contents time => .mkObj [("op", .str "annotation-edit"),
      ("page", Vellumory.toJson page), ("object", Vellumory.toJson object), ("contents", .str contents),
      ("time", .num time)]
  | .annotationDelete page object => .mkObj [("op", .str "annotation-delete"), ("page", Vellumory.toJson page),
      ("object", Vellumory.toJson object)]
  | .annotationStyle page object color opacity time => .mkObj <| [("op", .str "annotation-style"),
      ("page", Vellumory.toJson page), ("object", Vellumory.toJson object), ("color", .arr (color.map .num))] ++
      (opacity.map fun o => ("opacity", Json.num o)).toList ++ [("time", .num time)]
  | .annotationMove page object dx dy time => .mkObj [("op", .str "annotation-move"),
      ("page", Vellumory.toJson page), ("object", Vellumory.toJson object), ("dx", .num dx), ("dy", .num dy),
      ("time", .num time)]
  | .fillForm values => .mkObj [("op", .str "fill-form"), ("values", .obj (values.map fun (k, v) => (k, .str v)))]
  | .transform kind => .mkObj [("op", .str "transform"), ("kind", .str kind)]
  | .interleave files group reverse => .mkObj [("op", .str "interleave"), ("files", Vellumory.toJson files),
      ("group", Vellumory.toJson group), ("reverse", .bool reverse)]

def Operation.fromJson (j : Json) : Except String Operation := do
  match ← j.getObjValAs? String "op" with
  | "select" => return .select (← j.getObjValAs? (Array Nat) "pages")
  | "rotate" =>
    let degrees ← j.getObjValAs? Float "degrees"
    return .rotate (← j.getObjValAs? (Array Nat) "pages") (if degrees < 0 then -((-degrees).toUInt64.toNat : Int)
                                                           else (degrees.toUInt64.toNat : Int))
  | "append" => return .append (← j.getObjValAs? (Array String) "files")
  | "compress" => return .compress
  | "compress-more" => return .compressMore
  | "linearize" => return .linearize
  | "qpdf" => return .qpdf (← j.getObjValAs? (Array String) "options")
  | "decrypt" => return .decrypt ((j.getObjValAs? String "password").toOption.getD "")
  | "labels" => return .setLabels (← j.getObjValAs? (Array String) "specs")
  | "remove-labels" => return .removeLabels
  | "transform" => return .transform (← j.getObjValAs? String "kind")
  | "interleave" => return .interleave (← j.getObjValAs? (Array String) "files")
                      ((j.getObjValAs? Nat "group").toOption.getD 1)
                      ((j.getObjValAs? Bool "reverse").toOption.getD false)
  | "attach" => return .attach (← j.getObjValAs? String "file") (← j.getObjValAs? String "key")
                  ((j.getObjValAs? String "description").toOption.getD "")
                  ((j.getObjValAs? String "relationship").toOption.getD "")
  | "detach" => return .detach (← j.getObjValAs? String "key")
  | "syntax" => return .syntax (← j.getObjValAs? String "qdf")
  | "metadata" =>
    let set ← match j.getObjValD "set" with
      | .obj fields => fields.mapM fun (k, v) => match v with
        | .str s => pure (k, s)
        | _ => throw s!"metadata value of {k} must be a string"
      | .null => pure #[]
      | _ => throw "metadata set must be an object"
    return .metadata set ((j.getObjValAs? (Array String) "remove").toOption.getD #[])
      ((j.getObjValAs? String "date").toOption.getD "")
  | "fix-metadata" => return .fixMetadata ((j.getObjValAs? String "flavour").toOption.getD "0")
  | "ocr" => return .ocr ((j.getObjValAs? String "languages").toOption.getD "eng")
                        ((j.getObjValAs? String "mode").toOption.getD "skip")
  | "stamp" => return .stamp (← j.getObjValAs? String "file") ((j.getObjValAs? Bool "under").toOption.getD false)
                  ((j.getObjValAs? String "pages").toOption.getD "1-z")
  | "annotate" =>
    let numbers := fun (key : String) => (j.getObjValAs? (Array Float) key).toOption.getD #[]
    return .annotate (← j.getObjValAs? Nat "page") (← j.getObjValAs? String "kind") (numbers "quads")
      (numbers "rect") (numbers "color") ((j.getObjValAs? String "contents").toOption.getD "")
      ((j.getObjValAs? String "author").toOption.getD "") ((j.getObjValAs? Float "time").toOption.getD 0)
      ((j.getObjValAs? Float "size").toOption.getD 12)
  | "annotation-edit" =>
    return .annotationEdit (← j.getObjValAs? Nat "page") (← j.getObjValAs? Nat "object")
      ((j.getObjValAs? String "contents").toOption.getD "") ((j.getObjValAs? Float "time").toOption.getD 0)
  | "fill-form" =>
    match j.getObjValD "values" with
    | .obj fields => return .fillForm (← fields.mapM fun (k, v) => match v with
        | .str s => pure (k, s)
        | _ => throw s!"the value of {k} must be a string")
    | _ => throw "fill-form needs an object of values"
  | "annotation-delete" => return .annotationDelete (← j.getObjValAs? Nat "page") (← j.getObjValAs? Nat "object")
  | "annotation-style" =>
    return .annotationStyle (← j.getObjValAs? Nat "page") (← j.getObjValAs? Nat "object")
      ((j.getObjValAs? (Array Float) "color").toOption.getD #[]) (j.getObjValAs? Float "opacity").toOption
      ((j.getObjValAs? Float "time").toOption.getD 0)
  | "annotation-move" =>
    return .annotationMove (← j.getObjValAs? Nat "page") (← j.getObjValAs? Nat "object")
      (← j.getObjValAs? Float "dx") (← j.getObjValAs? Float "dy") ((j.getObjValAs? Float "time").toOption.getD 0)
  | "encrypt" => return .encrypt ((j.getObjValAs? String "user").toOption.getD "")
                  ((j.getObjValAs? String "owner").toOption.getD "")
                  ((j.getObjValAs? String "print").toOption.getD "full")
                  ((j.getObjValAs? String "modify").toOption.getD "all")
                  ((j.getObjValAs? Bool "extract").toOption.getD true)
                  ((j.getObjValAs? Bool "readable-metadata").toOption.getD false)
  | "copy-encryption" =>
    return .copyEncryption (← j.getObjValAs? String "file") ((j.getObjValAs? String "file-password").toOption.getD "")
  | "copy-attachments" =>
    return .copyAttachments (← j.getObjValAs? String "file") ((j.getObjValAs? String "file-password").toOption.getD "")
      ((j.getObjValAs? String "prefix").toOption.getD "")
  | "recompress-images" =>
    return .recompressImages (← j.getObjValAs? Nat "quality") ((j.getObjValAs? Nat "smallest").toOption.getD 128)
  | "version" => return .setVersion (← j.getObjValAs? String "version")
  | other => throw s!"unknown operation {other}"

/-- The versions of PDF there are (ISO 32000-2 lists them in its introduction). -/
def versions : Array String := #["1.0", "1.1", "1.2", "1.3", "1.4", "1.5", "1.6", "1.7", "2.0"]

/-- Reject operations that cannot apply to a document with `count` pages. -/
def Operation.validate (count : Nat) (op : Operation) : Except String Unit := match op with
  | .select pages => do
    if pages.isEmpty then throw "a document needs at least one page"
    unless pages.all (fun p => 1 ≤ p && p ≤ count) do throw s!"pages must be within 1–{count}"
  | .rotate pages degrees => do
    if pages.isEmpty then throw "no pages to rotate"
    unless pages.all (fun p => 1 ≤ p && p ≤ count) do throw s!"pages must be within 1–{count}"
    unless degrees % 90 == 0 && degrees != 0 do throw "rotation must be a nonzero multiple of 90°"
  | .append files => if files.isEmpty then throw "no documents to append" else pure ()
  | .setLabels specs => do
    if specs.isEmpty then throw "no page-label specification"
    -- qpdf's form, first-page:[type][/start[/prefix]]; anything else, an
    -- option such as "--" among them, would be read by qpdf as its own.
    unless specs.all (fun spec => match spec.splitOn ":" with
        | page :: _ :: _ => !page.isEmpty && page.toList.all (fun c => c.isDigit || c == 'z' || c == 'r')
        | _ => false) do
      throw "a page-label specification is first-page:[type][/start[/prefix]], such as 1:r or 5:D/1"
  | .interleave files group _ => do
    if files.isEmpty then throw "no documents to interleave with"
    if group == 0 then throw "pages are taken at least one at a time"
  | .transform kind =>
    if (transformOf kind).isNone then
      throw s!"unknown transformation {kind}; known: {", ".intercalate (transforms.map (·.1)).toList}"
    else pure ()
  | .attach _ key _ relationship => do
    if key.isEmpty then throw "attachment key is empty"
    -- ISO 32000-2 14.13.2.
    unless ["", "Source", "Data", "Alternative", "Supplement", "EncryptedPayload", "FormData", "Schema",
        "Unspecified"].contains relationship do
      throw s!"{relationship} is not an associated-file relationship (Source, Data, Supplement, …)"
  | .detach key => if key.isEmpty then throw "attachment key is empty" else pure ()
  | .ocr languages mode => do
    unless ["skip", "redo", "force"].contains mode do throw "OCR mode is skip, redo or force"
    unless !languages.isEmpty && languages.all (fun c => c.isAlphanum || c == '+' || c == '_') do
      throw "OCR languages are tesseract codes such as eng or deu+eng"
  | .fixMetadata flavour =>
    unless Validate.flavours.contains flavour do
      throw s!"unknown veraPDF flavour {flavour}; one of {", ".intercalate Validate.flavours}"
  | .metadata set remove date => Metadata.validate set remove date
  | .stamp file _ pages => do
    if file.isEmpty then throw "no stamp document"
    unless !pages.isEmpty && pages.toList.all (fun c => c.isDigit || ",-zr".toList.contains c) do
      throw "pages are a qpdf page range such as 1-z, 1,3,5 or 2-r1"
  | .annotate page kind quads rect color contents _ _ size => do
    unless 1 ≤ page && page ≤ count do throw s!"page must be within 1–{count}"
    unless (quads ++ rect ++ color).all Float.isFinite && size.isFinite do throw "numbers must be finite"
    unless ["Highlight", "Underline", "StrikeOut", "Squiggly", "Text", "FreeText"].contains kind do
      throw "annotations are Highlight, Underline, StrikeOut, Squiggly, Text or FreeText"
    if kind == "Text" then
      unless rect.size == 4 do throw "a note needs its rectangle"
    else if kind == "FreeText" then
      unless rect.size == 4 do throw "text needs its place"
      if contents.all Char.isWhitespace then throw "text needs some text"
      unless 4 ≤ size && size ≤ 144 do throw "text is 4 to 144 points"
    else
      unless !quads.isEmpty && quads.size % 8 == 0 do throw "markup needs quadrilaterals of 8 numbers each"
    unless color.isEmpty || (color.size == 3 && color.all (fun c => 0 ≤ c && c ≤ 1)) do
      throw "a colour is three numbers from 0 to 1"
  | .annotationEdit page .. | .annotationDelete page _ =>
    unless 1 ≤ page && page ≤ count do throw s!"page must be within 1–{count}"
  | .annotationStyle page _ color opacity _ => do
    unless 1 ≤ page && page ≤ count do throw s!"page must be within 1–{count}"
    if color.isEmpty && opacity.isNone then throw "no colour or opacity to set"
    unless color.isEmpty || (color.size == 3 && color.all (fun c => 0 ≤ c && c ≤ 1)) do
      throw "a colour is three numbers from 0 to 1"
    unless opacity.all (fun o => 0 ≤ o && o ≤ 1) do throw "opacity is from 0 to 1"
  | .annotationMove page _ dx dy _ => do
    unless 1 ≤ page && page ≤ count do throw s!"page must be within 1–{count}"
    unless dx.isFinite && dy.isFinite do throw "a move is two finite distances"
    if dx == 0 && dy == 0 then throw "the annotation would not move"
  | .fillForm values => if values.isEmpty then throw "no form fields to fill" else pure ()
  | .copyEncryption file password | .copyAttachments file password _ => do
    if file.isEmpty then throw "no document to copy from"
    -- Both go to qpdf in a file of arguments, one a line.
    if (file ++ password).any (fun c => c == '\n' || c == '\r') then throw "file names and passwords cannot contain line breaks here"
    if let .copyAttachments _ _ namePrefix := op then
      if namePrefix.any (· == '\n') then throw "a prefix cannot contain line breaks"
  | .recompressImages quality _ =>
    if quality > 100 then throw "JPEG quality is 0 to 100" else pure ()
  | .setVersion version =>
    -- qpdf itself takes any text and exits 0.
    unless versions.contains version do throw s!"PDF versions are {", ".intercalate versions.toList}"
  | .encrypt user owner print modify .. => do
    if owner.isEmpty then throw "an owner password is required to keep the permissions"
    if user == owner then throw "the passwords to open and to change permissions must differ"
    -- qpdf reads them a line each, and a line may end with a carriage return.
    if (user ++ owner).any (fun c => c == '\n' || c == '\r') then throw "passwords cannot contain line breaks"
    unless ["full", "low", "none"].contains print do throw "print is full, low or none"
    if (modifyArguments modify).isNone then
      throw "modify is all, annotate, form, assembly or none, or some of assembly, form, annotate and other \
        joined by +"
  | .qpdf options => do
    if options.isEmpty then throw "no options for qpdf"
    for option in options do
      -- Its name alone: what is refused may be a password.
      if let some why := refusedOption option then
        throw s!"{if option.startsWith "@" then "@" else "--" ++ optionName option}: {why}"
  | _ => pure ()

/-- A file name where a tool expects one by position: a relative name that
    begins with a hyphen would be read as an option. -/
def pathArg (file : String) : String := if file.startsWith "-" then "./" ++ file else file

/-- An attachment's MIME type from its extension (PDF/A-3 and -4 require one). -/
def mimeType (file : String) : String :=
  match ((FilePath.mk file).extension.getD "").toLower with
  | "org" => "text/x-org" | "tex" => "text/x-tex" | "typ" => "text/x-typst" | "bib" => "text/x-bibtex"
  | "md" => "text/markdown" | "txt" => "text/plain" | "csv" => "text/csv" | "json" => "application/json"
  | "xml" => "application/xml" | "html" => "text/html" | "pdf" => "application/pdf" | "png" => "image/png"
  | "jpg" | "jpeg" => "image/jpeg" | "svg" => "image/svg+xml" | "zip" => "application/zip"
  | _ => "application/octet-stream"

/-- qpdf arguments. Input and output are passed as literal argv elements;
    the primary input keeps document-level data (outlines, tags) for page
    selection, per qpdf's page-selection documentation. PDFA is the PDF/A part
    the input claims. -/
def Operation.qpdfArgs (op : Operation) (input output : String) (pdfa : Option Nat := none) : Array String :=
  -- Keeps PDF/A: without it, rewriting a PDF/A-2b file failed veraPDF's
  -- ISO 19005-2 6.1.7.1 (EOL around stream keywords) on every stream.
  let deterministic := #["--deterministic-id", "--newline-before-endstream"]
  -- PDF/A-1 allows no object streams (ISO 19005-1 6.1.4; veraPDF failed it).
  let objectStreams := if pdfa == some 1 then "--object-streams=disable" else "--object-streams=generate"
  match op with
  -- Files as --file=: given positionally, a name such as 2-3 would be read as
  -- a page range of the file before it (qpdf 11.9 and later).
  | .select pages => #[input, "--pages", "--file=.", s!"--range={pageList pages}", "--", output] ++ deterministic
  | .rotate pages degrees =>
    let normalized := degrees % 360
    let angle := if normalized < 0 then normalized + 360 else normalized
    #[input, output, s!"--rotate=+{angle}:{pageList pages}"] ++ deterministic
  | .append files => #[input, "--pages", "--file=."] ++ files.map ("--file=" ++ ·) ++ #["--", output] ++ deterministic
  | .compress | .compressMore => #[input, output, objectStreams, "--compress-streams=y",
      "--recompress-flate", "--compression-level=9"] ++ deterministic
  | .linearize => #[input, output, "--linearize"] ++ deterministic
  -- Secrets go through files beside the output, never the command line.
  | .decrypt _ => #[input, output, s!"--password-file={output}.password", "--decrypt"] ++ deterministic
  | .setLabels specs => #[input, output, "--set-page-labels"] ++ specs ++ #["--"] ++ deterministic
  | .removeLabels => #[input, output, "--remove-page-labels"] ++ deterministic
  | .interleave files group reverse =>
    #[input, s!"--collate={group}", "--pages", "--file=."] ++
      files.flatMap (fun f => #["--file=" ++ f] ++ (if reverse then #["--range=z-1"] else #[])) ++
      #["--", output] ++ deterministic
  | .transform kind => #[input, output] ++ ((transformOf kind).map (·.2)).getD #[] ++ deterministic
  -- The update (written by Metadata.dissociate) comes first: qpdf applies it on reading.
  -- PDF/UA-2 requires a description of every embedded file (ISO 14289-2 8.14.1).
  -- The name asked for is the file name viewers show too: qpdf would keep that of
  -- the file attached, and a file attached as data.csv from x123.csv be listed as x123.csv.
  | .attach file key description _ => #[input, s!"--update-from-json={output}.update.json", output,
      "--add-attachment", pathArg file, s!"--key={key}", s!"--filename={(FilePath.mk key).fileName.getD key}",
      s!"--description={if description.isEmpty then (FilePath.mk file).fileName.getD file else description}",
      s!"--mimetype={mimeType file}", s!"@{output}.dates", "--replace", "--"] ++ deterministic
  | .detach key => #[input, s!"--update-from-json={output}.update.json", output, s!"--remove-attachment={key}",
      s!"@{output}.args"] ++ deterministic
  -- veraPDF's work, not qpdf's (`repairMetadata`): these are never run.
  | .fixMetadata .. => #[input, output]
  | .ocr languages mode =>
    let flag := match mode with | "redo" => "--redo-ocr" | "force" => "--force-ocr" | _ => "--skip-text"
    -- Not --quiet: it hides the warning about a page tesseract gave up on (ocrSkipped).
    #[flag, "--language", languages, "--output-type", "pdf", input, output]
  | .syntax qdf => #[qdf, output, objectStreams, "--compress-streams=y"] ++ deterministic
  | .metadata .. => #[input, s!"--update-from-json={output}.update.json", output, s!"@{output}.args"] ++
      deterministic
  | .stamp file under pages => #[input, output, if under then "--underlay" else "--overlay", s!"--file={file}",
      s!"--to={pages}", "--from=1", "--repeat=1", "--"] ++ deterministic
  | .encrypt .. | .copyEncryption .. => #[input, output, s!"@{output}.args", "--newline-before-endstream"]
  | .copyAttachments .. => #[input, output, s!"@{output}.args"] ++ deterministic
  | .recompressImages quality smallest => #[input, output, "--optimize-images", s!"--jpeg-quality={quality}",
      s!"--oi-min-width={smallest}", s!"--oi-min-height={smallest}", s!"--oi-min-area={smallest * smallest}"] ++
      deterministic
  | .setVersion version => #[input, s!"--update-from-json={output}.update.json", output,
      s!"--force-version={version}"] ++ deterministic
  -- MuPDF writes the annotation beside the output; qpdf rewrites it like any edit.
  | .annotate .. | .annotationEdit .. | .annotationDelete .. | .annotationStyle .. | .annotationMove ..
  | .fillForm .. =>
    #[s!"{output}.annotated", output] ++ deterministic
  | .qpdf options => #[input] ++ options ++ #[output] ++ deterministic

/-- The program that performs an operation: ocrmypdf for OCR, qpdf otherwise. -/
def Operation.program : Operation → String
  | .ocr .. => Tools.ocrmypdf
  | .fixMetadata .. => Tools.verapdf
  | _ => Tools.qpdf

/-- One step of an edit: a tool run with literal arguments, or work done here. -/
inductive Step where
  | tool (program : String) (args : Array String)
  | native (run : IO Unit)

/-- Files beside the output that edits write for qpdf: metadata updates, and
    the secrets of encryption and decryption (in the store's private directory,
    removed after the edit). -/
def sideFiles (output : String) : Array String :=
  #[s!"{output}.fixed", s!"{output}.update.json", s!"{output}.xmp", s!"{output}.args", s!"{output}.password", s!"{output}.annotated",
    s!"{output}.stage.pdf", s!"{output}.stage.pdf.update.json", s!"{output}.stage.pdf.args", s!"{output}.stage.pdf.dates", s!"{output}.attachment"]

/-- qpdf can lose a JSON update of an object inside an object stream: a PDF/A-4f
    document's /AF array kept its old value, and qpdf exited 0 (qpdf 12.3.2). As
    its manual advises, updates go to a copy written without object streams;
    these arguments make that copy. -/
def flatten (input flat : String) : Array String := #[input, flat, "--object-streams=disable", "--deterministic-id"]

/-- The argument file for writing an update's result: object streams again if
    INPUT had them, except in PDF/A-1 (ISO 19005-1 6.1.4). -/
def streamArguments (input : String) (pdfa : Option Nat) (file : String) : IO Unit := do
  let regenerate := pdfa != some 1 && (← Metadata.hasObjectStreams input)
  IO.FS.writeFile file s!"--object-streams={if regenerate then "generate" else "disable"}\n"

/-- The qpdf argument file of an encryption: one argument per line. -/
def encryptionArguments (user owner print modify : String) (extract : Bool) (readableMetadata : Bool := false) :
    String :=
  "\n".intercalate (["--encrypt", s!"--user-password={user}", s!"--owner-password={owner}", "--bits=256",
    s!"--print={print}"] ++ (modifyArguments modify).getD [] ++ [s!"--extract={if extract then "y" else "n"}"] ++
    (if readableMetadata then ["--cleartext-metadata"] else []) ++ ["--"]) ++ "\n"

/-- The qpdf argument file that gives a document the encryption of FILE, which
    PASSWORD opens: one argument per line. -/
def copiedEncryption (file password : String) : String :=
  s!"--copy-encryption={file}\n--encryption-file-password={password}\n"

/-- Whether a PDF is encrypted, a password to open it needed or not. -/
def isEncrypted (file : String) : IO Bool := do
  let result ← Shell.run <| Shell.capture
    { program := ← Shell.locate Tools.qpdf, args := #["--is-encrypted", pathArg file] }
  return result.exitCode == 0

/-- Refuse a VERSION that INPUT's PDF/A claim, of PART, forbids: parts 1 to 3
    are PDF 1, part 4 is PDF 2.0 (ISO 19005-4 6.1.2). -/
def checkVersion (version : String) (part : Option Nat) : IO Unit := do
  let some part := part | return
  if (part == 4) != (version == "2.0") then
    throw <| IO.userError s!"PDF/A-{part} must be {if part == 4 then "PDF 2.0" else "a version of PDF 1"}"

/-- The subtype of annotation OBJECT on one-based PAGE of FILE, if it is there. -/
def annotationType (file : String) (page object : Nat) : IO (Option String) := do
  let doc ← Native.openDocument (← IO.FS.readBinFile file) ""
  let .arr found ← IO.ofExcept (Json.parse (← Native.annotations doc (page - 1).toUInt32)) | return none
  return found.findSome? fun a =>
    if (a.getObjValAs? Nat "object").toOption == some object then (a.getObjValAs? String "type").toOption else none

/-- veraPDF's metadata fixer on INPUT for FLAVOUR: the repaired document to
    OUTPUT and what was repaired to OUTPUT.fixed; INPUT itself to OUTPUT when
    nothing needed repair. veraPDF writes beside nothing: it gets a copy in a
    directory of its own, private and gone afterwards. It exits 1 for a
    document that was not compliant, repaired or not (veraPDF 1.30.2).

    It fails when veraPDF can repair nothing: an unclaimed document that
    fails other rules of FLAVOUR, or one that claims several standards while
    FLAVOUR names none. -/
def repairMetadata (input output flavour : String) : IO Unit :=
  IO.FS.withTempDir fun directory => do
    let copy := directory / "document.pdf"
    let saved := directory / "saved"
    IO.FS.createDirAll saved
    IO.FS.writeBinFile copy (← IO.FS.readBinFile input)
    let program ← Shell.locate Tools.verapdf
    let args := #["--flavour", flavour, "--fixmetadata", "--prefix", "fixed-", "--savefolder", saved.toString,
      "--format", "json", copy.toString]
    let result ← Shell.run <| Shell.capture { program, args }
    unless result.exitCode == 0 || result.exitCode == 1 do
      throw <| IO.userError s!"veraPDF: {Validate.exitMeaning result.exitCode}: {Validate.cause result.stderr}"
    let report ← IO.ofExcept (Json.parse result.stdout)
    let jobs := ((report.getObjValD "report").getObjValAs? (Array Json) "jobs").toOption.getD #[]
    let job := jobs[0]?.getD Json.null
    -- "Fixing metadata is not supported for several flavours" (veraPDF 1.30.2):
    -- a document that claims PDF/A and PDF/UA, say, gets no fixer's report.
    let claimed := ((job.getObjValAs? (Array Json) "validationResult").toOption.getD #[]).filterMap fun v =>
      (v.getObjValAs? String "profileName").toOption.map (·.replace " validation profile" "")
    if (job.getObjValD "fixerReport").isNull && claimed.size > 1 then
      throw <| IO.userError s!"The document claims several standards ({", ".intercalate claimed.toList}): \
        veraPDF repairs the metadata for one, name it"
    let fixer := job.getObjValD "fixerReport"
    let status := (fixer.getObjValAs? String "status").toOption.getD "no report"
    let fixes : Array String := (fixer.getObjValAs? (Array String) "fixes").toOption.getD #[]
    -- veraPDF writes "Can`t Fix".
    let said := status.replace "`" "'"
    let fixed := saved / "fixed-document.pdf"
    if ← fixed.pathExists then
      IO.FS.writeBinFile output (← IO.FS.readBinFile fixed)
      -- The dates it sets with every repair say nothing of the repair.
      IO.FS.writeFile s!"{output}.fixed" <|
        "; ".intercalate (fixes.filter fun fix => !fix.startsWith "Set new modification date").toList
    else if status == "No Action" then IO.FS.writeBinFile output (← IO.FS.readBinFile input)
    else throw <| IO.userError s!"veraPDF repaired nothing ({said}): the document does not \
      claim the standard and fails other rules of it; validate it to see which"

/-- Steps to run, in order. A syntax edit first lets fix-qdf recompute
    offsets and stream lengths, then qpdf writes a normal PDF from it. A
    metadata edit first prepares the qpdf update and the new XMP packet. -/
def Operation.steps (op : Operation) (input output scratch : String) (pdfa : Option Nat := none) :
    Array Step :=
  match op with
  | .fixMetadata flavour => #[.native (repairMetadata input output flavour)]
  | .syntax qdf =>
    #[.tool Tools.fixQdf #[qdf, scratch], .tool Tools.qpdf ((Operation.syntax scratch).qpdfArgs input output pdfa)]
  | .metadata set remove date =>
    #[.native (streamArguments input pdfa s!"{output}.args"), .tool Tools.qpdf (flatten input scratch),
      .native (Metadata.prepare scratch s!"{output}.xmp" s!"{output}.update.json" set remove date),
      .tool Tools.qpdf (op.qpdfArgs scratch output pdfa)]
  | .attach file key _ relationship =>
    -- PDF/A-3 and -4 require every embedded file to name its relationship
    -- (ISO 19005-3 6.8; veraPDF rule 6.9-4).
    let relationship := if relationship.isEmpty && (pdfa == some 3 || pdfa == some 4) then "Unspecified"
      else relationship
    let stage := s!"{output}.stage.pdf"
    -- A replaced attachment leaves the associated files first, or it would stay
    -- in the file; then the new one joins them.
    #[.native (Metadata.checkAttachable input file), .native (streamArguments input pdfa s!"{output}.args"),
      .tool Tools.qpdf (flatten input scratch), .native (Metadata.dissociate scratch key s!"{stage}.update.json"),
      .native (Metadata.attachmentDates file s!"{stage}.dates"),
      .tool Tools.qpdf (op.qpdfArgs scratch stage pdfa),
      .native (Metadata.associate stage key relationship s!"{output}.update.json"),
      .tool Tools.qpdf ((Operation.metadata #[] #[] "").qpdfArgs stage output pdfa)]
  | .detach key =>
    #[.native (streamArguments input pdfa s!"{output}.args"), .tool Tools.qpdf (flatten input scratch),
      .native (Metadata.dissociate scratch key s!"{output}.update.json"),
      .tool Tools.qpdf (op.qpdfArgs scratch output pdfa)]
  | .encrypt user owner print modify extract readable =>
    #[.native (IO.FS.writeFile s!"{output}.args" (encryptionArguments user owner print modify extract readable)),
      .tool Tools.qpdf (op.qpdfArgs input output pdfa)]
  | .copyEncryption file password =>
    #[.native do
        -- qpdf would write the document unencrypted, and exit 0.
        unless ← isEncrypted file do
          throw <| IO.userError s!"{(FilePath.mk file).fileName.getD file} is not encrypted"
        IO.FS.writeFile s!"{output}.args" (copiedEncryption file password),
      .tool Tools.qpdf (op.qpdfArgs input output pdfa)]
  | .copyAttachments file password namePrefix =>
    let stage := s!"{output}.stage.pdf"
    let relationship := if pdfa == some 3 || pdfa == some 4 then "Unspecified" else ""
    #[.native (Metadata.prepareCopy input (pathArg file) password namePrefix s!"{stage}.args" s!"{output}.password"
        s!"{output}.attachment"),
      .native (streamArguments input pdfa s!"{output}.args"), .tool Tools.qpdf (flatten input scratch),
      .tool Tools.qpdf (op.qpdfArgs scratch stage pdfa |>.push "--object-streams=disable"),
      .native (Metadata.associateCopied input stage relationship s!"{output}.update.json"),
      .tool Tools.qpdf ((Operation.metadata #[] #[] "").qpdfArgs stage output pdfa)]
  | .setVersion version =>
    #[.native (checkVersion version pdfa), .tool Tools.qpdf (flatten input scratch),
      .native (Metadata.dropVersion scratch s!"{output}.update.json"),
      .tool Tools.qpdf ((op.qpdfArgs scratch output pdfa).push
        -- Object streams came with PDF 1.5; PDF/A-1 allows none.
        s!"--object-streams={if pdfa == some 1 || ["1.0", "1.1", "1.2", "1.3", "1.4"].contains version then "disable"
          else "generate"}")]
  | .decrypt password =>
    #[.native (IO.FS.writeFile s!"{output}.password" (password ++ "\n")), .tool Tools.qpdf (op.qpdfArgs input output pdfa)]
  | .annotate page kind quads rect color contents author time size =>
    -- A highlight's appearance multiplies its colour with the page: transparency,
    -- which PDF/A-1 forbids (ISO 19005-1 6.4; veraPDF failed it).
    if pdfa == some 1 && kind == "Highlight" then
      #[.native (throw <| IO.userError "PDF/A-1 forbids the transparency highlights need; underline instead")]
    else
    #[.native (discard <| Native.annotAdd input s!"{output}.annotated" (page - 1).toUInt32 kind ⟨quads⟩ ⟨rect⟩ ⟨color⟩
        contents author time size),
      .tool Tools.qpdf (op.qpdfArgs input output pdfa)]
  | .annotationEdit page object contents time =>
    #[.native (Native.annotChange input s!"{output}.annotated" (page - 1).toUInt32 object.toUInt32 false contents time),
      .tool Tools.qpdf (op.qpdfArgs input output pdfa)]
  | .annotationDelete page object =>
    #[.native (Native.annotChange input s!"{output}.annotated" (page - 1).toUInt32 object.toUInt32 true "" 0),
      .tool Tools.qpdf (op.qpdfArgs input output pdfa)]
  | .annotationStyle page object color opacity time =>
    -- PDF/A-1 forbids an annotation's opacity below 1 (ISO 19005-1 6.5.3) and
    -- the transparency of a highlight's new appearance (see annotate).
    if pdfa == some 1 && opacity.any (· < 1) then
      #[.native (throw <| IO.userError "PDF/A-1 forbids translucent annotations")]
    else
    #[.native do
        if pdfa == some 1 && !color.isEmpty && (← annotationType input page object) == some "Highlight" then
          throw <| IO.userError "PDF/A-1 forbids the transparency a recoloured highlight needs"
        Native.annotModify input s!"{output}.annotated" (page - 1).toUInt32 object.toUInt32 ⟨color⟩
          (opacity.getD (-1)) 0 0 time,
      .tool Tools.qpdf (op.qpdfArgs input output pdfa)]
  | .annotationMove page object dx dy time =>
    #[.native (Native.annotModify input s!"{output}.annotated" (page - 1).toUInt32 object.toUInt32 ⟨#[]⟩ (-1) dx dy
        time),
      .tool Tools.qpdf (op.qpdfArgs input output pdfa)]
  | .fillForm values =>
    #[.native (Native.fillForm input s!"{output}.annotated" (values.map (·.1)) (values.map (·.2))),
      .tool Tools.qpdf (op.qpdfArgs input output pdfa)]
  | _ => #[.tool op.program (op.qpdfArgs input output pdfa)]

/-- Whether qpdf reads the current state directly: every operation except
    adopting edited syntax (which replaces it) and annotations (MuPDF writes
    them to an intermediate file that qpdf then reads). -/
def Operation.reads : Operation → Bool
  | .syntax _ | .annotate .. | .annotationEdit .. | .annotationDelete .. | .annotationStyle .. | .annotationMove ..
  | .fillForm .. => false
  | _ => true

/-- The output, and the input of every operation that reads it, are passed
    through as literal arguments, whatever their characters. -/
theorem qpdfArgs_paths (op : Operation) (input output : String) (pdfa : Option Nat) :
    output ∈ op.qpdfArgs input output pdfa ∧ (op.reads → input ∈ op.qpdfArgs input output pdfa) := by
  cases op <;> simp [Operation.qpdfArgs, Operation.reads]

/-! ## Store -/

structure Store where
  root : FilePath

def Store.default : IO Store := do
  if let some root := ← IO.getEnv "VELLUMORY_STORE" then return { root := FilePath.mk root }
  let data ← match ← IO.getEnv "XDG_DATA_HOME" with
    | some p => if p.isEmpty then home else pure (FilePath.mk p)
    | none => home
  return { root := data / "vellumory" }
where home := do return FilePath.mk ((← IO.getEnv "HOME").getD ".") / ".local" / "share"

def Store.object (s : Store) (hash : String) : FilePath :=
  s.root / "objects" / String.ofList (hash.toList.take 2) / (hash ++ ".pdf")

def Store.historyFile (s : Store) (key : String) : FilePath :=
  s.root / "history" / (key ++ ".json")

def privateDirectory (path : FilePath) : IO Unit := do
  IO.FS.createDirAll path
  IO.setAccessRights path { user := { read := true, write := true, execution := true } }

def nonce : IO String := return s!"{← IO.Process.getPID}-{← IO.rand 0 0x7fffffff}"

/-- Run ACTION; should a signal end the program in it, PATHS are removed. -/
def guarding (paths : Array String) (action : IO α) : IO α := do
  for path in paths do Native.guard path
  try action finally for path in paths do Native.unguard path

/-- A directory for ACTION with the files NAMES in it, which hold what no one
    else may read: gone afterwards, also when a signal ends the program. -/
def withSecretDir (names : Array String) (action : FilePath → IO α) : IO α :=
  IO.FS.withTempDir fun dir =>
    guarding (names.map (fun (name : String) => (dir / name).toString) |>.push dir.toString) (action dir)

def changedMeanwhile : String :=
  "The file changed while the edit ran: it was left as it is now, run the edit again"

def hashOf (path : FilePath) : IO String := do
  try Native.sha256 (← IO.FS.readBinFile path) catch _ => pure ""

/-- Give TEMPORARY, a new version of PATH, that name if PATH's bytes still have
    the hash EXPECTED. The two exchange names, so what another program wrote
    up to that moment is in hand and gets its name back; where a file system
    cannot do that, it is looked at just before. -/
def replaceExpected (temporary path : FilePath) (expected : String) : IO Unit := do
  -- What has the temporary name from here on can be the other program's.
  Native.unguard temporary.toString
  let ours ← hashOf temporary
  if ← Native.exchangeFiles temporary.toString path.toString then
    unless (← hashOf temporary) == expected do
      discard <| Native.exchangeFiles temporary.toString path.toString
      -- Written once more in between: the newest is the file.
      unless (← hashOf temporary) == ours do discard <| Native.exchangeFiles temporary.toString path.toString
      throw <| IO.userError changedMeanwhile
  else
    unless (← hashOf path) == expected do throw <| IO.userError changedMeanwhile
    IO.FS.rename temporary path

/-- Write bytes next to `path` and rename over it: readers see old or new,
    never half, and after a power failure the file is one of the two. With
    EXPECTED, the hash of what is to be replaced, nothing else is. -/
def atomicWrite (path : FilePath) (bytes : ByteArray) (expected : Option String := none) : IO Unit := do
  -- A short name: the file's own can be as long as names may be.
  let temporary := path.parent.getD "." / s!".vellumory-{← nonce}"
  Native.guard temporary.toString
  try
    -- Private before it holds anything: under the umask's mode the contents
    -- of a document only its owner may read would be readable by others
    -- until the mode is set.
    IO.FS.writeBinFile temporary ByteArray.empty
    Native.setFileMode temporary.toString 0o600
    IO.FS.writeBinFile temporary bytes
    if ← path.pathExists then
      -- Keep the group (and, for root, the owner) the file was shared under,
      -- then the original permissions, not the umask default: the mode last,
      -- as a change of owner clears the set-id bits.
      discard <| Native.copyOwner path.toString temporary.toString
      Native.setFileMode temporary.toString (← Native.fileMode path.toString)
    -- A new file stays its owner's: such are only the store's own.
    -- On the disk before it takes the name: a rename of unwritten data can
    -- leave an empty file under the old name after a crash.
    Native.syncPath temporary.toString
    match expected with
    | some hash => replaceExpected temporary path hash
    | none => IO.FS.rename temporary path
    -- The rename itself; a directory that cannot be opened is no failure of the write.
    (Native.syncPath (path.parent.getD ".").toString) <|> pure ()
  finally
    Native.unguard temporary.toString
    if ← temporary.pathExists then IO.FS.removeFile temporary

/-- Store bytes under their hash. An existing object is kept when it still
    is those bytes; a damaged one (cut short by a crash, or changed on disk) is
    written again, since the next edit reads its input from here. -/
def Store.put (s : Store) (bytes : ByteArray) : IO String := do
  let hash ← Native.sha256 bytes
  let path := s.object hash
  let intact ← do
    if ← path.pathExists then
      try pure ((← Native.sha256 (← IO.FS.readBinFile path)) == hash) catch _ => pure false
    else pure false
  unless intact do
    privateDirectory (path.parent.getD s.root)
    atomicWrite path bytes
  return hash

def Store.get (s : Store) (hash : String) : IO ByteArray := do
  let bytes ← IO.FS.readBinFile (s.object hash)
  -- Content addressing is checked, not assumed, on every restore.
  unless (← Native.sha256 bytes) == hash do
    throw <| IO.userError s!"snapshot {hash.take 12} is corrupt"
  return bytes

def nowMs : IO Nat := do
  return (← Std.Time.Timestamp.now).toMillisecondsSinceUnixEpoch.val.toNat

def historyKey (path : FilePath) : IO String := Native.sha256 path.toString.toUTF8

def loadHistory (s : Store) (path : FilePath) : IO (Option History.History) := do
  let file := s.historyFile (← historyKey path)
  unless ← file.pathExists do return none
  match Json.parse (← IO.FS.readFile file) >>= History.fromJson with
  | .ok h => return some h
  | .error e => throw <| IO.userError s!"history {file} is unreadable: {e}"

def saveHistory (s : Store) (h : History.History) : IO Unit := do
  privateDirectory (s.root / "history")
  atomicWrite (s.historyFile (← historyKey h.path)) (h.toJson.compress ++ "\n").toUTF8

/-- Hold the store's own lock: shared by everything that records a state,
    exclusive for pruning, so no snapshot is deleted while an edit that found
    it stored is about to name it. -/
def withStoreLock (s : Store) (exclusive : Bool) (action : IO α) : IO α := do
  privateDirectory (s.root / "locks")
  let handle ← IO.FS.Handle.mk (s.root / "locks" / "store.lock") .append
  if exclusive then
    unless ← handle.tryLock do
      throw <| IO.userError "The store is in use by an edit: try again when it has finished"
  else handle.lock (exclusive := false)
  try action finally handle.unlock

/-- Serialize all changes to the history with this key across processes. -/
def withKeyLock (s : Store) (key : String) (action : IO α) : IO α := withStoreLock s false do
  let handle ← IO.FS.Handle.mk (s.root / "locks" / (key ++ ".lock")) .append
  handle.lock
  try action finally handle.unlock

/-- Run `action` on `path`, or on an unpacked copy of its own if the file is
    gzip-compressed: qpdf and veraPDF read none. The copy, readable by its
    owner alone, is gone afterwards. -/
def withUnpacked (path : String) (action : String → IO α) : IO α := do
  let start ← try IO.FS.withFile path .read (·.read 3) catch _ => pure .empty
  if Native.isGzip start then
    let name := (FilePath.mk path).fileName.getD "document.pdf"
    let name := if name.endsWith ".gz" then (name.dropEnd 3).toString else name
    withSecretDir #[name] fun dir => do
      let plain := dir / name
      IO.FS.writeBinFile plain (← Native.gunzip (← IO.FS.readBinFile path))
      action plain.toString
  else action path

/-- `withUnpacked` for several documents. -/
def withAllUnpacked (paths : List String) (action : List String → IO α) : IO α :=
  match paths with
  | [] => action []
  | path :: rest => withUnpacked path fun plain => withAllUnpacked rest fun plains => action (plain :: plains)

/-- Serialize all history changes for one document across processes. -/
def withLock (s : Store) (path : FilePath) (action : IO α) : IO α := do
  withKeyLock s (← historyKey path) action

def pageCount (bytes : ByteArray) (password : String := "") : IO Nat := do
  return (← Native.pageSizes (← Native.openDocument bytes password)).size

/-- The history of `path`, with the file's current bytes as head. A file
    changed behind the history's back gets a node of its own. -/
def synchronize (s : Store) (path : FilePath) (password : String := "") :
    IO (History.History × ByteArray) := do
  let bytes ← IO.FS.readBinFile path
  let hash ← s.put bytes
  let time ← nowMs
  match ← loadHistory s path with
  | none =>
    -- A document that needs a password still gets its history: the first
    -- state is recorded without its page count unless `password` opens it.
    let h ← try pure (History.start path.toString hash time (← pageCount bytes password))
      catch _ => pure (History.startLabelled path.toString hash time "opened (needs a password)")
    saveHistory s h
    return (h, bytes)
  | some h =>
    if (h.current.map (·.hash)) == some hash then return (h, bytes)
    -- Prefer moving to an existing node with these bytes over a duplicate.
    match h.nodes.findIdx? (·.hash == hash) with
    | some i =>
      let h := (h.checkout i).getD h
      saveHistory s h
      return (h, bytes)
    | none =>
      let h := h.commit hash (.mkObj [("op", .str "external")]) time "changed outside Vellumory"
      saveHistory s h
      return (h, bytes)

def nodeJson (h : History.History) (i : Nat) : Json :=
  match h.nodes[i]? with
  | some n => (n.toJson).setObjVal! "index" (Vellumory.toJson i)
  | none => .null

def summary (h : History.History) (changed : Bool) : Json :=
  .mkObj [("changed", .bool changed), ("head", Vellumory.toJson h.head),
          ("node", nodeJson h h.head), ("nodes", Vellumory.toJson h.nodes.size)]

/-- The pages, one-based, that tesseract gave up on, from ocrmypdf's log: it
    copies such a page without text, warns and still succeeds (ocrmypdf 17.11,
    after --tesseract-timeout, 180 s by default). -/
def ocrSkipped (log : String) : Array Nat :=
  (log.splitOn "\n").toArray.filterMap fun line =>
    match (toString line.trimAscii).splitOn " [tesseract] took too long to OCR" with
    | [page, _] => page.toNat?
    | _ => none

/-- Run a tool with literal arguments; ZOPFLI has qpdf compress with it. -/
def runTool (program : String) (args : Array String) (zopfli : Bool := false) : IO IO.Process.Output := do
  -- tesseract's OpenMP threads wait for each other by spinning: beside other
  -- work on four cores, the OCR test's page took 56 s on three threads and 3.4 s
  -- on one (0.8 s and 0.9 s idle; tesseract 5.5.3). Unless OMP_THREAD_LIMIT is
  -- set, ocrmypdf gives a short document's pages up to three, a long one's one.
  let single := program == Tools.ocrmypdf && !(← IO.getEnv "OMP_THREAD_LIMIT").any String.isNat
  let located ← Shell.locate program
  -- ocrmypdf starts tesseract and Ghostscript by name: found outside PATH
  -- (`Shell.usualDirectories`), it needs its own directory there.
  let beside := if program == Tools.ocrmypdf && (System.FilePath.mk located).isAbsolute
    then (System.FilePath.mk located).parent else none
  let path := (← IO.getEnv "PATH").getD ""
  let result ← Shell.run <| (if single then Shell.withEnv "OMP_THREAD_LIMIT" "1" else id) <|
    (match beside with
      | some directory => Shell.withEnv "PATH" (if path.isEmpty then directory.toString else s!"{path}:{directory}")
      | none => id) <|
    -- "force": a qpdf built without it fails instead of compressing as usual.
    (if zopfli then Shell.withEnv "QPDF_ZOPFLI" "force" else id) <|
    Shell.capture { program := located, args }
  -- qpdf: 0 clean, 3 warnings; ocrmypdf: 0 success. Both produced a usable file.
  unless result.exitCode == 0 || (program == Tools.qpdf && result.exitCode == 3) do
    let name := (System.FilePath.mk program).fileName.getD program
    throw <| IO.userError s!"{name} failed ({result.exitCode}): {result.stderr.trimAscii}"
  return result

def runQpdf (args : Array String) (zopfli : Bool := false) : IO Unit := discard <| runTool Tools.qpdf args zopfli

/-! ### Encrypted documents

Many published PDFs are encrypted without a password to open: anyone reads
them, and permissions say what readers should allow. Others need a password.
qpdf refuses `--deterministic-id` for encrypted output, and the steps of an
edit pass files between programs that would each need the password. So an edit
works on a decrypted copy, in the store's private directory and gone
afterwards, and the document's own encryption is put back on the result:
the same passwords open it and the same permissions stand. -/

/-- Run ACTION with qpdf's arguments for opening a document with PASSWORD: a
    file that holds it, in a directory only its owner can enter, gone
    afterwards. No arguments without a password. -/
def withPassword (password : String) (action : Array String → IO α) : IO α := do
  if password.isEmpty then return ← action #[]
  withSecretDir #["password"] fun dir => do
    let secret := dir / "password"
    IO.FS.writeFile secret (password ++ "\n")
    action #[s!"--password-file={secret}"]

/-- Whether the result of an edit gets the document's encryption back. -/
def Operation.keepsEncryption : Operation → Bool
  | .encrypt .. | .copyEncryption .. | .decrypt _ | .transform "remove-restrictions" => false
  | _ => true

/-- Write INPUT, opened with PASSWORD, decrypted to OUTPUT. The password goes
    through a file beside it, never the command line. Whether qpdf warned. -/
def decryptTo (input output password : String) : IO Bool := do
  let secret := s!"{output}.password"
  try
    IO.FS.writeFile secret (password ++ "\n")
    let result ← runTool Tools.qpdf #[input, output, s!"--password-file={secret}", "--decrypt", "--deterministic-id"]
    return result.exitCode == 3
  finally
    if ← FilePath.pathExists secret then IO.FS.removeFile secret

/-- Write PLAIN, the result of OP, to OUTPUT with the encryption of ORIGINAL,
    which PASSWORD opens. qpdf writes object streams anew: as OP would. -/
def encryptLike (original password plain output : String) (op : Operation) : IO Unit := do
  let arguments := s!"{output}.args"
  try
    IO.FS.writeFile arguments (copiedEncryption original password)
    runQpdf (zopfli := op matches .compressMore) <|
      #[plain, output, s!"@{arguments}", "--newline-before-endstream"] ++
      match op with
      | .linearize => #["--linearize"]
      | .compress | .compressMore => #["--compression-level=9"]
      | _ => #[]
  finally
    if ← FilePath.pathExists arguments then IO.FS.removeFile arguments

/-- Run qpdf with ARGS on SOURCE to write new documents: an encrypted one's
    are encrypted as it is. qpdf is told so: by itself it leaves the parts of
    a split document readable by anyone. -/
def runQpdfLike (source password : String) (args : Array String) : IO Unit := do
  let args := args.push "--newline-before-endstream"
  if !(← isEncrypted source) then runQpdf (args.push "--deterministic-id")
  else withPassword password fun access => withSecretDir #["encryption"] fun dir => do
    let encryption := dir / "encryption"
    IO.FS.writeFile encryption (copiedEncryption source password)
    runQpdf (args ++ access ++ #[s!"@{encryption}"])

/-- What qpdf's help lists: each option with its hyphens, what it does in a few
    words, and whether it reports (`reportingOptions`). -/
def qpdfOptions : IO Json := do
  let help ← Shell.run <| Shell.checked { program := ← Shell.locate Tools.qpdf, args := #["--help=all"] }
  return .arr <| (help.stdout.splitOn "\n").toArray.filterMap fun line =>
    -- == --linearize (linearize (web-optimize) output) ==
    if !(line.startsWith "== --" && line.endsWith ") ==") then none else
      match ((line.drop 3).toString.dropEnd 4).toString.splitOn " (" with
      | option :: rest => some <| .mkObj [("option", .str option), ("about", .str (" (".intercalate rest)),
          ("reports", toJson (reportingOptions.contains (optionName option))),
          ("offered", toJson (refusedOption option |>.isNone))]
      | [] => none

/-- What qpdf says about the file PATH with OPTIONS, which may only be ones that report:
    its exit status and its words, or the size of what is no text. -/
def qpdfReport (path password : String) (options : Array String) : IO Json := do
  for option in options do
    let name := optionName option
    if option == "--json-stream-data=file" || option == "-json-stream-data=file" then
      throw <| IO.userError "--json-stream-data=file writes files"
    unless reportingOptions.contains name || reportSettings.contains name do
      throw <| IO.userError s!"{if name.isEmpty then option else "--" ++ name} does not report: \
        an edit takes the options that change a document"
  withUnpacked path fun file => withPassword password fun access => do
    let child ← IO.Process.spawn
      { cmd := ← Shell.locate Tools.qpdf, args := #[pathArg file] ++ options ++ access,
        stdin := .null, stdout := .piped, stderr := .piped }
    let words ← IO.asTask child.stderr.readToEnd .dedicated
    let bytes ← child.stdout.readBinToEnd
    let said ← IO.ofExcept words.get
    let status ← child.wait
    let text := (String.fromUTF8? bytes).getD s!"{bytes.size} bytes that are not text\n"
    -- Its name in place of the whole path, which can hide what is said after it.
    let name := (FilePath.mk path).fileName.getD path
    return .mkObj [("status", toJson status.toNat), ("text", .str ((text ++ said).replace (pathArg file) name))]

/-- What qpdf's reading of a damaged document lost or changed, in a few words:
    it repairs what it can and MuPDF, which shows the document, reads some
    damage otherwise. INPUT is written by qpdf to REBUILT and the text of both
    compared. Empty when they agree. -/
def damageNote (input rebuilt password : String) : IO String := do
  try
    withPassword password fun access => do
      discard <| runTool Tools.qpdf (#[input, rebuilt] ++ access)
    let before ← Native.openDocument (← IO.FS.readBinFile input) password
    let after ← Native.openDocument (← IO.FS.readBinFile rebuilt) password
    let had := (← Native.pageSizes before).size
    let has := (← Native.pageSizes after).size
    if had != has then
      return s!"; the document is damaged: {has} of its {had} pages could be read"
    let text (doc : Native.Document) (page : Nat) : IO String := do
      try Native.pageText doc page.toUInt32 catch _ => pure ""
    let mut other := #[]
    for page in [0:had] do
      if (← text before page) != (← text after page) then other := other.push (toString (page + 1))
    if other.isEmpty then return ""
    let shown := ", ".intercalate (other.toList.take 5) ++ (if other.size > 5 then "…" else "")
    return s!"; the document is damaged: the text of page{if other.size == 1 then "" else "s"} {shown} is not as before"
  catch _ => return ""
  finally
    if ← FilePath.pathExists rebuilt then IO.FS.removeFile rebuilt

/-- The object numbers of a page's annotations, in the page's order. -/
def annotationObjects (file password : String) (page : Nat) : IO (Array Nat) := do
  let doc ← Native.openDocument (← IO.FS.readBinFile file) password
  let .arr found ← IO.ofExcept (Json.parse (← Native.annotations doc (page - 1).toUInt32)) | return #[]
  return found.filterMap fun a => (a.getObjValAs? Nat "object").toOption

/-- OP on PLAIN, the decrypted copy of ORIGINAL: qpdf numbers the objects of a
    copy anew, and an annotation is named by its number. It is the one at the
    same place in its page's list. -/
def Operation.onCopy (op : Operation) (original password plain : String) : IO Operation := do
  let find (page object : Nat) : IO Nat := do
    let before ← annotationObjects original password page
    let after ← annotationObjects plain "" page
    let some i := before.findIdx? (· == object) | throw <| IO.userError "There is no such annotation on this page"
    unless before.size == after.size do throw <| IO.userError "The annotations of this encrypted document cannot be told apart"
    return after[i]!
  match op with
  | .annotationEdit page object contents time => return .annotationEdit page (← find page object) contents time
  | .annotationDelete page object => return .annotationDelete page (← find page object)
  | .annotationStyle page object color opacity time =>
    return .annotationStyle page (← find page object) color opacity time
  | .annotationMove page object dx dy time => return .annotationMove page (← find page object) dx dy time
  | _ => return op

/-- Remove what edits that were killed left in the store's directory for
    files in use: their names say which program wrote them. -/
def sweepKilled (s : Store) : IO Unit := do
  for item in ← (s.root / "tmp").readDir do
    if let some pid := ((item.fileName.splitOn "-")[1]?.bind (·.toNat?)) then
      unless ← Native.processAlive pid.toUInt32 do
        try IO.FS.removeFile item.path catch _ => pure ()

/-- Replacing a file by rename needs no write access to it, so it is asked for. -/
def ensureWritable (path : FilePath) : IO Unit := do
  unless ← Native.writable path.toString do throw <| IO.userError s!"{path} is read-only"

/-- Save the history NEXT and write STORED, its new state, to PATH, which
    still has to be the state H is at. -/
def advance (s : Store) (path : FilePath) (h next : History.History) (stored : ByteArray) : IO Unit := do
  saveHistory s next
  try atomicWrite path stored (h.current.map (·.hash))
  catch e => saveHistory s h; throw e

/-- Apply `op` to the document at `path`, recording it in its history.
    `password` opens the document if it needs one; it is not recorded. STATE,
    if given, is the hash of the document the edit was made for: object
    numbers mean nothing in another one. -/
def apply (s : Store) (path : FilePath) (op : Operation) (password : String := "") (state : String := "") :
    IO Json := do
  let path ← IO.FS.realPath path
  ensureWritable path
  withLock s path do
    let password := match op with | .decrypt password => password | _ => password
    let (h, bytes) ← synchronize s path password
    let some head := h.current | throw <| IO.userError "history has no head"
    -- Of a gzip-compressed document the reader has the hash of what is in it.
    unless state.isEmpty || state == head.hash do
      let inside ← if Native.isGzip bytes then Native.sha256 (← Native.gunzip bytes) else pure ""
      unless state == inside do
        throw <| IO.userError "The document has changed since this was shown: nothing was edited, try again"
    IO.ofExcept (op.validate (← pageCount bytes password))
    privateDirectory (s.root / "tmp")
    sweepKilled s
    let output := s.root / "tmp" / s!"edit-{← nonce}.pdf"
    -- A gzip-compressed document is edited unpacked and written packed again;
    -- the history keeps the file as it is on disk, packed.
    let packed := Native.isGzip bytes
    let unpacked := s.root / "tmp" / s!"unpacked-{← nonce}.pdf"
    let bytes ← if packed then Native.gunzip bytes else pure bytes
    let skipped ← IO.mkRef (#[] : Array Nat)
    let repaired ← IO.mkRef ""
    -- An encrypted document's readable copy, if this edit works on one.
    let plain := s.root / "tmp" / s!"plain-{← nonce}.pdf"
    let scratch := s.root / "tmp" / s!"scratch-{← nonce}.pdf"
    let mut before := bytes
    let mut damage := ""
    let secrets := #[scratch.toString, unpacked.toString, plain.toString] ++ sideFiles output.toString
    for file in secrets.push output.toString do Native.guard file
    try
      try
        if packed then atomicWrite unpacked bytes
        let original := (if packed then unpacked else s.object head.hash).toString
        -- With options of the user's own qpdf reads an encrypted document itself, and
        -- keeps its encryption: encrypting the result anew, as below, would undo what
        -- they say about its bytes (--linearize, --qdf).
        let direct ← (match op with | .qpdf _ => isEncrypted original | _ => pure false)
        let encrypted ← (match op with | .decrypt _ | .qpdf _ => pure false | _ => isEncrypted original)
        let mut warned := false
        if encrypted then
          warned ← decryptTo original plain.toString password
          before ← IO.FS.readBinFile plain
        let input := if encrypted then plain.toString else original
        let copyOp ← if encrypted then op.onCopy original password input else pure op
        if direct then
          if let .qpdf options := op then
            withPassword password fun access => runQpdf (#[input] ++ options ++ #[output.toString, "--newline-before-endstream"] ++ access)
        else for step in copyOp.steps input output.toString scratch.toString (← Metadata.pdfaPart input) do
          match step with
          | .tool program args =>
            let result ← runTool program args (op matches .compressMore)
            if program == Tools.qpdf && result.exitCode == 3 then warned := true
            if program == Tools.ocrmypdf then skipped.modify (· ++ ocrSkipped result.stderr)
          | .native run => run
        if warned then damage ← damageNote original s!"{output}.stage.pdf" password
        if ← FilePath.pathExists s!"{output}.fixed" then repaired.set (← IO.FS.readFile s!"{output}.fixed")
        if encrypted && op.keepsEncryption then
          -- What changed nothing stays the file it is, not one encrypted anew.
          if (← IO.FS.readBinFile output) == before then return summary h false
          IO.FS.rename output scratch
          encryptLike original password scratch.toString output.toString op
      finally
        for file in secrets do
          if ← FilePath.pathExists file then IO.FS.removeFile file
      let result ← IO.FS.readBinFile output
      -- The result must open and have pages before it may replace the file.
      let pages ← pageCount result
        (match op with | .encrypt user .. => user | .copyEncryption _ password => password | _ => password)
      -- Encryption needs the version it came with: the result would say another
      -- than the one asked for, or, forced to say it, not be encrypted.
      if let .setVersion version := op then
        unless result.extract 0 8 == s!"%PDF-{version}".toUTF8 do
          throw <| IO.userError s!"the document's encryption needs a later version than PDF {version}; \
            remove the encryption first"
      -- Unpacked, as another program's gzip packs the same bytes differently.
      if result == bytes then return summary h false
      let stored ← if packed then Native.gzip result else pure result
      let hash ← s.put stored
      let skipped ← skipped.get
      let repaired ← repaired.get
      let label := match op with
        | .compress | .compressMore | .recompressImages .. => s!"{op.label} ({bytes.size} → {result.size} bytes)"
        -- Kept, and said: recognizing again in skip mode retries only those pages.
        | .ocr .. => if skipped.isEmpty then s!"{op.label} ({History.pagesText pages})" else
          s!"{op.label} ({History.pagesText pages}; {if skipped.size == 1 then "page" else "pages"} \
            {", ".intercalate (skipped.toList.map toString)} timed out, recognize again to retry)"
        | .fixMetadata .. => s!"{op.label}: {repaired}"
        | _ => s!"{op.label} ({History.pagesText pages})"
      let label := label ++ damage
      -- A tool can run for minutes (OCR): what was written to the file in the
      -- meantime, by LaTeX say, must not be replaced by an edit of the old bytes.
      unless (← Native.sha256 (← IO.FS.readBinFile path)) == head.hash do
        throw <| IO.userError changedMeanwhile
      let next := h.commit hash op.toJson (← nowMs) label
      advance s path h next stored
      return summary next true
    finally
      for file in secrets.push output.toString do Native.unguard file
      if ← output.pathExists then IO.FS.removeFile output

/-- Have ACTION write a new document to the name it is given, and give it the
    name OUTPUT when it is whole. A file already there is replaced only with
    OVERWRITE, and a PDF then keeps its former state in its history, as an
    edit leaves it. So a document may also be written over one it is made of. -/
def writeNew (s : Store) (output : FilePath) (overwrite : Bool) (label : String) (action : String → IO Unit) :
    IO Unit := do
  let output ← if ← output.pathExists then IO.FS.realPath output else pure output
  let refuse : IO Unit := do
    if (← output.pathExists) && !overwrite then
      throw <| IO.userError s!"{output} exists already (--overwrite replaces it)"
  refuse
  if ← output.isDir then throw <| IO.userError s!"{output} is a directory"
  let temporary := output.parent.getD "." / s!".vellumory-{← nonce}.pdf"
  guarding #[temporary.toString] do
    try
      action (pathArg temporary.toString)
      refuse
      let former ← if ← output.pathExists then IO.FS.readBinFile output else pure .empty
      if former.isEmpty then IO.FS.rename temporary output
      else
        ensureWritable output
        let new ← IO.FS.readBinFile temporary
        if (Pdf.checkMarker former).isNone then atomicWrite output new
        else withLock s output do
          let (h, _) ← synchronize s output
          let hash ← s.put new
          unless h.current.map (·.hash) == some hash do
            advance s output h (h.commit hash (.mkObj [("op", .str "external")]) (← nowMs) label) new
    finally
      if ← temporary.pathExists then IO.FS.removeFile temporary

/-- Move to another stored state of `path` and write it to the file. -/
def move (s : Store) (path : FilePath) (step : History.History → Option History.History)
    (failure : String) : IO Json := do
  let path ← IO.FS.realPath path
  ensureWritable path
  withLock s path do
    let (h, _) ← synchronize s path
    let some next := step h | throw <| IO.userError failure
    let some node := next.current | throw <| IO.userError "history has no head"
    let bytes ← s.get node.hash
    advance s path h next bytes
    return summary next true

def undo (s : Store) (path : FilePath) : IO Json := move s path (·.undo) "Nothing to undo"
def redo (s : Store) (path : FilePath) : IO Json := move s path (·.redo) "Nothing to redo"
def checkout (s : Store) (path : FilePath) (i : Nat) : IO Json :=
  move s path (·.checkout i) s!"No state {i} in this history"

def history (s : Store) (path : FilePath) : IO Json := do
  let path ← IO.FS.realPath path
  withLock s path do
    let (h, _) ← synchronize s path
    return .mkObj [("path", .str h.path), ("head", Vellumory.toJson h.head),
      ("nodes", .arr ((List.range h.nodes.size).toArray.map (nodeJson h)))]

/-- Bytes of a stored state, for previews and diffs; the file is untouched. -/
def snapshot (s : Store) (path : FilePath) (i : Nat) : IO FilePath := do
  let path ← IO.FS.realPath path
  let some h := ← loadHistory s path | throw <| IO.userError "No history for this document"
  let some node := h.nodes[i]? | throw <| IO.userError s!"No state {i} in this history"
  let _ ← s.get node.hash
  return s.object node.hash

/-! ## Looking after the store

A history never loses a state, so the store only grows. Space comes back in
two steps, and the first can be taken back: `forget` sets a document's whole
history aside, `restore` puts it back, and `prune` deletes what was set aside
together with every snapshot that no remaining history names. -/

/-- What the store holds for one document. -/
structure Entry where
  /-- Name of its file in the store, without the extension. -/
  id : String
  file : FilePath
  history : History.History
  forgotten : Bool

/-- The key of the document a store file belongs to: `KEY` or `KEY.N`. -/
def Entry.key (id : String) : String := (id.splitOn ".").headD id

def entries (s : Store) (forgotten : Bool) : IO (Array Entry) := do
  let directory := s.root / (if forgotten then "forgotten" else "history")
  unless ← directory.pathExists do return #[]
  let mut found := #[]
  for item in ← directory.readDir do
    if item.path.extension == some "json" then
      match Json.parse (← IO.FS.readFile item.path) >>= History.fromJson with
      | .ok history =>
        found := found.push { id := (item.path.fileStem.getD ""), file := item.path, history, forgotten }
      | .error e => throw <| IO.userError s!"history {item.path} is unreadable: {e}"
  return found.qsort (·.id < ·.id)

/-- Every snapshot in the store: hash, file and size in bytes. Files an
    interrupted write left behind come second. -/
def objectFiles (s : Store) : IO (Array (String × FilePath × Nat) × Array FilePath) := do
  let directory := s.root / "objects"
  unless ← directory.pathExists do return (#[], #[])
  let mut objects := #[]
  let mut strays := #[]
  for shelf in ← directory.readDir do
    if ← shelf.path.isDir then
      for item in ← shelf.path.readDir do
        if item.path.extension == some "pdf" then
          objects := objects.push
            (item.path.fileStem.getD "", item.path, (← item.path.metadata).byteSize.toNat)
        else strays := strays.push item.path
  return (objects.qsort (·.1 < ·.1), strays)

def Entry.hashes (e : Entry) : Array String :=
  e.history.nodes.foldl (fun seen node => if seen.contains node.hash then seen else seen.push node.hash) #[]

/-- How many kept histories name each snapshot. -/
def references (kept : Array Entry) : Std.HashMap String Nat :=
  kept.foldl (fun counts entry =>
    entry.hashes.foldl (fun counts hash => counts.insert hash (counts.getD hash 0 + 1)) counts) {}

/-- What the store holds: every document's history with its size, and what
    pruning would give back. Changes nothing. -/
def report (s : Store) : IO Json := withStoreLock s false do
  let kept ← entries s false
  let forgotten ← entries s true
  let (objects, _) ← objectFiles s
  let counts := references kept
  let sizes : Std.HashMap String Nat := objects.foldl (fun m (hash, _, size) => m.insert hash size) {}
  let unnamed := objects.filter fun (hash, _, _) => !counts.contains hash
  let total (items : Array (String × FilePath × Nat)) := items.foldl (fun sum (_, _, size) => sum + size) 0
  let mut rows := #[]
  for entry in kept ++ forgotten do
    let hashes := entry.hashes
    let bytes := hashes.foldl (fun sum hash => sum + sizes.getD hash 0) 0
    -- Snapshots nothing else keeps: what forgetting and pruning this one frees.
    let own := hashes.foldl (fun sum hash =>
      if counts.getD hash 0 ≤ (if entry.forgotten then 0 else 1) then sum + sizes.getD hash 0 else sum) 0
    rows := rows.push <| Json.mkObj
      [("id", .str entry.id), ("path", .str entry.history.path),
       ("present", .bool (← FilePath.pathExists entry.history.path)),
       ("forgotten", .bool entry.forgotten), ("states", Vellumory.toJson entry.history.nodes.size),
       ("bytes", Vellumory.toJson bytes), ("own", Vellumory.toJson own),
       ("time", Vellumory.toJson (entry.history.nodes.foldl (fun latest node => max latest node.time) 0))]
  return .mkObj
    [("root", .str s.root.toString), ("objects", Vellumory.toJson objects.size),
     ("bytes", Vellumory.toJson (total objects)),
     ("reclaimable", .mkObj [("objects", Vellumory.toJson unnamed.size),
                             ("bytes", Vellumory.toJson (total unnamed))]),
     ("histories", .arr rows)]

/-- Set the histories with these ids aside. Their snapshots stay until the
    next `prune`, and until then `restore` brings them back. -/
def forget (s : Store) (ids : Array String) : IO Json := do
  let mut done := #[]
  for id in ids do
    let name ← withKeyLock s id do
      let file := s.historyFile id
      unless ← file.pathExists do throw <| IO.userError s!"No history {id} in the store"
      privateDirectory (s.root / "forgotten")
      -- An earlier forgotten history of the same document keeps its file.
      let mut name := id
      let mut count := 0
      while ← (s.root / "forgotten" / (name ++ ".json")).pathExists do
        count := count + 1
        name := s!"{id}.{count}"
      IO.FS.rename file (s.root / "forgotten" / (name ++ ".json"))
      pure name
    done := done.push (Json.str name)
  return .mkObj [("forgotten", .arr done)]

/-- Put forgotten histories back, unless their document has a newer one. -/
def restore (s : Store) (ids : Array String) : IO Json := do
  let mut done := #[]
  for id in ids do
    let key := Entry.key id
    withKeyLock s key do
      let file := s.root / "forgotten" / (id ++ ".json")
      unless ← file.pathExists do throw <| IO.userError s!"No forgotten history {id} in the store"
      if ← (s.historyFile key).pathExists then
        throw <| IO.userError "The document has a newer history: forget that one first"
      privateDirectory (s.root / "history")
      IO.FS.rename file (s.historyFile key)
    done := done.push (Json.str key)
  return .mkObj [("restored", .arr done)]

/-- Delete the forgotten histories and every snapshot no kept history names.
    Nothing is deleted when a kept history cannot be read, or while an edit
    runs. With `dry`, only say what would go. -/
def prune (s : Store) (dry : Bool := false) : IO Json := withStoreLock s true do
  let kept ← entries s false
  let counts := references kept
  let (objects, strays) ← objectFiles s
  let unnamed := objects.filter fun (hash, _, _) => !counts.contains hash
  let mut forgotten : Array FilePath := #[]
  if ← (s.root / "forgotten").pathExists then
    forgotten := (← (s.root / "forgotten").readDir).map (·.path)
  -- What an edit that was killed left of its work: with the store held
  -- exclusively no edit runs, so nothing under tmp/ is in use.
  let mut leftovers : Array FilePath := #[]
  if ← (s.root / "tmp").pathExists then
    leftovers := (← (s.root / "tmp").readDir).map (·.path)
  unless dry do
    for file in leftovers do
      if ← file.isDir then IO.FS.removeDirAll file else IO.FS.removeFile file
    for (_, file, _) in unnamed do IO.FS.removeFile file
    for file in strays ++ forgotten do IO.FS.removeFile file
    -- Locks of documents the store no longer knows; nobody holds one now.
    for item in ← (s.root / "locks").readDir do
      let key := item.path.fileStem.getD ""
      if item.path.extension == some "lock" && key != "store" && !kept.any (·.id == key) then
        IO.FS.removeFile item.path
  return .mkObj
    [("dry", .bool dry), ("objects", Vellumory.toJson unnamed.size),
     ("bytes", Vellumory.toJson (unnamed.foldl (fun sum (_, _, size) => sum + size) 0)),
     ("histories", Vellumory.toJson (forgotten.filter (·.extension == some "json")).size),
     ("leftovers", Vellumory.toJson leftovers.size)]

end Vellumory.Edit
