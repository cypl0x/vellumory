import Vellumory.Native
import Vellumory.Edit

/-!
# The text of a DjVu file under its converted pages

`ddjvu -format=pdf` writes page images only: the text a DjVu file carries
(its hidden text layer, from OCR) is lost, and with it search, selection and
copying. `djvused` prints that text with the box of every word. This module
writes it as a PDF of invisible text, one page per page, which qpdf lays over
the converted document.

The text PDF needs no font file: it names a font without glyphs (the text is
never drawn, rendering mode 3) whose characters are all half an em wide, and
maps its codes to Unicode, as the PDFs of OCR programs do. Each word is
stretched to the width of its box.
-/

namespace Vellumory.TextLayer

open System (FilePath)

/-- What `djvused` prints: lists of symbols, numbers and strings. -/
inductive Sexp where
  | atom (text : String)
  | str (text : String)
  | list (items : Array Sexp)
  deriving Inhabited

/-- Read one expression of `bytes` from `i`; none at the end or at a stray
    closing parenthesis. Strings escape bytes in octal (`\303\251`). -/
partial def parse (bytes : ByteArray) (i : Nat) : Option (Sexp × Nat) :=
  if h : i < bytes.size then
    let c := bytes[i]
    if c == 32 || c == 10 || c == 13 || c == 9 then parse bytes (i + 1)
    else if c == 40 then items bytes (i + 1) #[]
    else if c == 41 then none
    else if c == 34 then string bytes (i + 1) ByteArray.empty
    else
      let stop := scan bytes i
      some (.atom (String.fromUTF8! (bytes.extract i stop)), stop)
  else none
where
  scan (bytes : ByteArray) (i : Nat) : Nat :=
    if h : i < bytes.size then
      let c := bytes[i]
      if c == 32 || c == 10 || c == 13 || c == 9 || c == 40 || c == 41 || c == 34 then i
      else scan bytes (i + 1)
    else i
  items (bytes : ByteArray) (i : Nat) (found : Array Sexp) : Option (Sexp × Nat) :=
    if h : i < bytes.size then
      let c := bytes[i]
      if c == 32 || c == 10 || c == 13 || c == 9 then items bytes (i + 1) found
      else if c == 41 then some (.list found, i + 1)
      else match parse bytes i with
        | some (item, next) => items bytes next (found.push item)
        | none => none
    else none
  string (bytes : ByteArray) (i : Nat) (text : ByteArray) : Option (Sexp × Nat) :=
    if h : i < bytes.size then
      let c := bytes[i]
      if c == 34 then
        -- Bytes that are no UTF-8 are a damaged layer: that string is left out.
        some (.str ((String.fromUTF8? text).getD ""), i + 1)
      else if c == 92 then
        let octal (k : Nat) : Option Nat :=
          if h : k < bytes.size then
            if bytes[k] >= 48 && bytes[k] <= 55 then some (bytes[k].toNat - 48) else none
          else none
        match octal (i + 1), octal (i + 2), octal (i + 3) with
        | some a, some b, some d => string bytes (i + 4) (text.push (UInt8.ofNat (a * 64 + b * 8 + d)))
        | _, _, _ =>
          if h : i + 1 < bytes.size then
            let e := bytes[i + 1]
            let plain : UInt8 := if e == 110 then 10 else if e == 116 then 9 else if e == 114 then 13 else e
            string bytes (i + 2) (text.push plain)
          else none
      else string bytes (i + 1) (text.push c)
    else none

/-- A piece of text and its box, in the DjVu page's pixels from the bottom
    left; `bottom` and `height` are those of its line when it has one, so
    the words of a line share a baseline and a size. -/
structure Word where
  left : Float
  right : Float
  bottom : Float
  height : Float
  text : String
  deriving Inhabited

structure Page where
  width : Float
  height : Float
  words : Array Word
  deriving Inhabited

private def number (s : Sexp) : Option Float :=
  match s with
  | .atom text => text.toInt?.map Float.ofInt
  | _ => none

/-- The text zones of a page expression `(page x0 y0 x1 y1 …)`: a zone holds
    either a string or smaller zones (column, region, para, line, word, char). -/
partial def words (zone : Sexp) (line : Option (Float × Float)) (found : Array Word) : Array Word :=
  match zone with
  | .list items =>
    match items[0]?, items[1]? >>= number, items[2]? >>= number, items[3]? >>= number, items[4]? >>= number with
    | some (Sexp.atom kind), some x0, some y0, some x1, some y1 =>
      let line := if kind == "line" then some (y0, y1 - y0) else line
      let rest := items.extract 5 items.size
      match rest with
      | #[.str text] =>
        if text.trimAscii.isEmpty || x1 <= x0 || y1 <= y0 then found
        else
          let (bottom, height) := line.getD (y0, y1 - y0)
          found.push { left := x0, right := x1, bottom, height, text := text.trimAscii.toString }
      | _ => rest.foldl (fun found item => words item line found) found
    | _, _, _, _, _ => found
  | _ => found

def pageOf (zone : Sexp) : Option Page :=
  match zone with
  | .list items =>
    match items[0]?, items[1]? >>= number, items[2]? >>= number, items[3]? >>= number, items[4]? >>= number with
    | some (Sexp.atom "page"), some x0, some y0, some x1, some y1 =>
      if x1 > x0 && y1 > y0 then some { width := x1 - x0, height := y1 - y0, words := words zone none #[] } else none
    | _, _, _, _, _ => none
  | _ => none

/-- The pages of `djvused -e output-txt`, by one-based page number: each
    text follows a line `select … # page N` and ends at a line with a dot.
    Pages without text do not occur. -/
def pages (script : String) : Array (Nat × Page) := Id.run do
  let mut found : Array (Nat × Page) := #[]
  let mut page : Option Nat := none
  let mut text := ""
  for line in script.splitOn "\n" do
    if line.startsWith "select " then
      page := (line.splitOn "# page ").getLast?.bind (·.trimAscii.toString.toNat?)
      text := ""
    else if line.trimAscii.toString == "." then
      if let some number := page then
        if let some (zone, _) := parse text.toUTF8 0 then
          if let some read := pageOf zone then found := found.push (number, read)
      page := none
    else if page.isSome && !line.startsWith "set-txt" then
      text := text ++ line ++ "\n"
  return found

private def hex4 (n : Nat) : String :=
  let digit (d : Nat) : Char := if d < 10 then Char.ofNat (48 + d) else Char.ofNat (55 + d)
  String.ofList [digit (n / 4096 % 16), digit (n / 256 % 16), digit (n / 16 % 16), digit (n % 16)]

/-- The codes of a text: its characters in the basic plane, others as the
    replacement character (the font's map to Unicode is one code, one
    character). -/
private def codes (text : String) : Array Nat :=
  text.toList.toArray.map fun c => if c.toNat < 0x10000 then c.toNat else 0xFFFD

private def decimal (x : Float) : String :=
  let scaled := (x * 100).round
  let whole := (scaled / 100).floor
  let cents := (scaled - whole * 100).toUInt64.toNat
  let sign := if scaled < 0 && whole >= 0 then "-" else ""
  s!"{sign}{whole.toInt64}.{if cents < 10 then "0" else ""}{cents}"

/-- The content stream of one page: every word at its place, stretched to
    its box, drawn in no way. -/
def content (page : Page) (width height : Float) : String := Id.run do
  let sx := width / page.width
  let sy := height / page.height
  let mut out := "BT 3 Tr\n"
  for word in page.words do
    let units := codes word.text
    if units.isEmpty then continue
    let size := word.height * sy
    let natural := units.size.toFloat * 0.5 * size
    if size <= 0 || natural <= 0 then continue
    let stretch := (word.right - word.left) * sx / natural * 100
    -- The space after the word is part of what is copied, not of its box.
    let hex := String.join ((units.push 32).toList.map hex4)
    -- The font says its characters stand on the baseline and are one em
    -- high, so what is found or selected is marked as the word's own box.
    let baseline := word.bottom * sy
    out := out ++ s!"/F {decimal size} Tf {decimal stretch} Tz 1 0 0 1 {decimal (word.left * sx)} {decimal baseline} Tm <{hex}> Tj\n"
  return out ++ "ET\n"

private def toUnicode : String := Id.run do
  let mut out := "/CIDInit /ProcSet findresource begin\n12 dict begin\nbegincmap\n" ++
    "/CIDSystemInfo << /Registry (Adobe) /Ordering (UCS) /Supplement 0 >> def\n" ++
    "/CMapName /Adobe-Identity-UCS def\n/CMapType 2 def\n" ++
    "1 begincodespacerange\n<0000> <FFFF>\nendcodespacerange\n"
  -- A range may not cross the first byte, and a section holds a hundred.
  for block in [0:256:64] do
    out := out ++ "64 beginbfrange\n"
    for high in [block:block + 64] do
      out := out ++ s!"<{hex4 (high * 256)}> <{hex4 (high * 256 + 255)}> <{hex4 (high * 256)}>\n"
    out := out ++ "endbfrange\n"
  return out ++ "endcmap\nCMapName currentdict /CMap defineresource pop\nend\nend\n"

/-- A PDF of invisible text: page `i` has the size `sizes[i]` and the text
    of the page numbered `i + 1`, or none. -/
def document (sizes : Array (Float × Float)) (texts : Array (Nat × Page)) : ByteArray := Id.run do
  let stream (dictionary body : String) : String :=
    s!"<< {dictionary} /Length {body.utf8ByteSize} >>\nstream\n{body}endstream"
  let mut objects : Array String := #[
    "<< /Type /Catalog /Pages 2 0 R >>",
    "",
    "<< /Type /Font /Subtype /Type0 /BaseFont /GlyphLessFont /Encoding /Identity-H " ++
      "/DescendantFonts [4 0 R] /ToUnicode 6 0 R >>",
    "<< /Type /Font /Subtype /CIDFontType2 /BaseFont /GlyphLessFont " ++
      "/CIDSystemInfo << /Registry (Adobe) /Ordering (Identity) /Supplement 0 >> " ++
      "/FontDescriptor 5 0 R /DW 500 /CIDToGIDMap /Identity >>",
    "<< /Type /FontDescriptor /FontName /GlyphLessFont /Flags 5 /FontBBox [0 0 500 1000] " ++
      "/ItalicAngle 0 /Ascent 1000 /Descent 0 /CapHeight 1000 /StemV 80 >>",
    stream "" toUnicode]
  let mut kids := ""
  for (width, height) in sizes, index in [0:sizes.size] do
    let body := match texts.find? (·.1 == index + 1) with
      | some (_, page) => content page width height
      | none => ""
    let number := objects.size + 1
    kids := kids ++ s!"{number} 0 R "
    objects := objects.push
      (s!"<< /Type /Page /Parent 2 0 R /MediaBox [0 0 {decimal width} {decimal height}] " ++
       s!"/Resources << /Font << /F 3 0 R >> >> /Contents {number + 1} 0 R >>")
    objects := objects.push (stream "" body)
  objects := objects.set! 1 s!"<< /Type /Pages /Kids [{kids}] /Count {sizes.size} >>"
  let mut out := "%PDF-1.7\n".toUTF8
  let mut offsets : Array Nat := #[]
  for object in objects, index in [0:objects.size] do
    offsets := offsets.push out.size
    out := out ++ s!"{index + 1} 0 obj\n{object}\nendobj\n".toUTF8
  let start := out.size
  let pad (n : Nat) : String := String.ofList (List.replicate (10 - (toString n).length) '0') ++ toString n
  let mut table := s!"xref\n0 {objects.size + 1}\n0000000000 65535 f \n"
  for offset in offsets do table := table ++ s!"{pad offset} 00000 n \n"
  return out ++ (table ++ s!"trailer\n<< /Size {objects.size + 1} /Root 1 0 R >>\nstartxref\n{start}\n%%EOF\n").toUTF8

/-- Give `pdf`, converted from the DjVu file `djvu`, that file's text.
    Returns the number of pages that got text; a file without text is left
    as it is. -/
def apply (djvu pdf : FilePath) : IO Nat := do
  let printed ← IO.Process.output { cmd := "djvused", args := #[Edit.pathArg djvu.toString, "-e", "output-txt"] }
  if printed.exitCode != 0 then
    throw <| IO.userError s!"djvused failed ({printed.exitCode}): {printed.stderr.trimAscii}"
  let texts := (pages printed.stdout).filter (!·.2.words.isEmpty)
  if texts.isEmpty then return 0
  let sizes ← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile pdf) "")
  let layer := FilePath.mk s!"{pdf}.text-{← Edit.nonce}.pdf"
  let merged := FilePath.mk s!"{pdf}.merged-{← Edit.nonce}.pdf"
  try
    IO.FS.writeBinFile layer (document sizes texts)
    Edit.runQpdf #[Edit.pathArg pdf.toString, "--overlay", layer.toString, "--", merged.toString]
    IO.FS.rename merged pdf
  finally
    for file in [layer, merged] do
      if ← file.pathExists then IO.FS.removeFile file
  return texts.size

end Vellumory.TextLayer
