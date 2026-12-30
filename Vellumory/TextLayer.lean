import Std.Sync.Mutex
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

/-- A page's size in pixels, before it is turned `turns` quarters
    counterclockwise to be shown. The text itself does not say it: the box of
    its `page` zone is in many files the box of the words only. -/
structure Page where
  width : Float := 0
  height : Float := 0
  turns : Nat := 0
  words : Array Word
  deriving Inhabited

private def number (s : Sexp) : Option Float :=
  match s with
  | .atom text => text.toInt?.map Float.ofInt
  | _ => none

/-- A letter with its sides, from a zone `(char x0 y0 x1 y1 "…")`. -/
private def letter (zone : Sexp) : Option (Float × Float × String) :=
  match zone with
  | .list #[.atom "char", x0, _, x1, _, .str text] => return (← number x0, ← number x1, text)
  | _ => none

/-- The words that letters in a row make: they end at blanks. -/
private def spelled (letters : Array (Float × Float × String)) (bottom height : Float) : Array Word :=
  let (done, last) := letters.foldl (init := (#[], none)) fun (done, (word : Option Word)) (left, right, text) =>
    if text.trimAscii.isEmpty then (done ++ word.toArray, none)
    else match word with
      | some w => (done, some { w with left := min w.left left, right := max w.right right, text := w.text ++ text })
      | none => (done, some { left, right, bottom, height, text })
  (done ++ last.toArray).filter fun w => w.right > w.left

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
        let lines := ((text.splitOn "\n").map (·.trimAscii.toString)).filter (!·.isEmpty)
        if lines.isEmpty || x1 <= x0 || y1 <= y0 then found
        else if let [text] := lines then
          let (bottom, height) := line.getD (y0, y1 - y0)
          found.push { left := x0, right := x1, bottom, height, text }
        else
          -- Several lines in one box, as of a page recognized as a whole: each
          -- has its share of the height, from the top.
          let height := (y1 - y0) / lines.length.toFloat
          found ++ lines.toArray.mapIdx fun i text =>
            { left := x0, right := x1, bottom := y1 - (i + 1).toFloat * height, height, text }
      | _ =>
        let letters := rest.filterMap letter
        if (kind == "word" || kind == "line") && y1 > y0 && !rest.isEmpty && letters.size == rest.size then
          let (bottom, height) := line.getD (y0, y1 - y0)
          found ++ spelled letters bottom height
        else rest.foldl (fun found item => words item line found) found
    | _, _, _, _, _ => found
  | _ => found

def pageOf (zone : Sexp) : Option Page :=
  match zone with
  | .list items =>
    match items[0]? with
    | some (Sexp.atom "page") => some { words := words zone none #[] }
    | _ => none
  | _ => none

/-- What a script of `djvused` (`-e output-txt`, `-e output-ant`) sets for each
    page, by one-based page number: it follows a line `select … # page N` and
    the command, and ends at a line with a dot. Pages without any do not occur. -/
def sections (script : String) : Array (Nat × String) := Id.run do
  let mut found : Array (Nat × String) := #[]
  let mut page : Option Nat := none
  let mut text := ""
  for line in script.splitOn "\n" do
    if line.startsWith "select " then
      page := (line.splitOn "# page ").getLast?.bind (·.trimAscii.toString.toNat?)
      text := ""
    else if line.trimAscii.toString == "." then
      if let some number := page then found := found.push (number, text)
      page := none
    else if page.isSome && !line.startsWith "set-txt" && !line.startsWith "set-ant" then
      text := text ++ line ++ "\n"
  return found

/-- The pages of `djvused -e output-txt` with their text. -/
def pages (script : String) : Array (Nat × Page) :=
  (sections script).filterMap fun (number, text) => do
    let (zone, _) ← parse text.toUTF8 0
    return (number, ← pageOf zone)

/-- The texts with their pages' sizes and turns as `djvused -e 'select; size'`
    prints them, a line for each page: `width=1169 height=1705`, and
    `rotation=1` after it on a page shown turned. The words' boxes are in the
    pixels of the page as it is before the turn. -/
def sized (texts : Array (Nat × Page)) (printed : String) : Except String (Array (Nat × Page)) :=
  let sizes := ((printed.splitOn "\n").filter (·.startsWith "width=")).toArray
  texts.mapM fun (number, page) => do
    let fields := ((sizes[number - 1]?.getD "").splitOn " ").map (·.trimAscii.toString.splitOn "=")
    let field (name : String) : Option Nat := fields.findSome? fun
      | [key, value] => if key == name then value.toNat? else none
      | _ => none
    match field "width", field "height" with
    | some (width + 1), some (height + 1) =>
      return (number, { page with
        width := (width + 1).toFloat, height := (height + 1).toFloat, turns := (field "rotation").getD 0 })
    | _, _ => throw s!"djvused did not say how large page {number} is"

private def hex4 (n : Nat) : String :=
  let digit (d : Nat) : Char := if d < 10 then Char.ofNat (48 + d) else Char.ofNat (55 + d)
  String.ofList [digit (n / 4096 % 16), digit (n / 256 % 16), digit (n / 16 % 16), digit (n % 16)]

/-- The characters of the texts beyond the basic plane, such as mathematical
    letters. A code has two bytes, so they take the codes no character has,
    those of the surrogates: room for 2048 of them. -/
private def beyondOf (texts : Array (Nat × Page)) : Array Char :=
  texts.foldl (init := #[]) fun found (_, page) => page.words.foldl (init := found) fun found word =>
    word.text.foldl (init := found) fun found c =>
      if c.toNat ≥ 0x10000 && found.size < 2048 && !found.contains c then found.push c else found

/-- The codes of a text: its characters' own in the basic plane, those of
    `beyond` by their place there, any other the replacement character's. -/
private def codes (beyond : Array Char) (text : String) : Array Nat :=
  text.toList.toArray.map fun c =>
    if c.toNat < 0x10000 then c.toNat else ((beyond.idxOf? c).map (0xD800 + ·)).getD 0xFFFD

private def decimal (x : Float) : String :=
  let scaled := (x.abs * 100).round.toUInt64.toNat
  let cents := scaled % 100
  s!"{if x < 0 && scaled > 0 then "-" else ""}{scaled / 100}.{if cents < 10 then "0" else ""}{cents}"

/-- Where (x, y) of a page `width` by `height` is once the page is turned
    `turns` quarters counterclockwise, from its new lower left corner. -/
def turned (turns : Nat) (width height x y : Float) : Float × Float :=
  match turns % 4 with
  | 1 => (height - y, x)
  | 2 => (width - x, height - y)
  | 3 => (y, width - x)
  | _ => (x, y)

/-- The content stream of one page: every word at its place, stretched to
    its box, drawn in no way. `width` and `height` are the PDF page's; a page
    shown turned has its text turned with it. -/
def content (page : Page) (width height : Float) (beyond : Array Char := #[]) : String := Id.run do
  let across := page.turns % 2 == 1
  let toX := width / (if across then page.height else page.width)
  let toY := height / (if across then page.width else page.height)
  -- Along the words' lines, and across them.
  let (sx, sy) := if across then (toY, toX) else (toX, toY)
  let direction := match page.turns % 4 with
    | 1 => "0 1 -1 0" | 2 => "-1 0 0 -1" | 3 => "0 -1 1 0" | _ => "1 0 0 1"
  let mut out := "BT 3 Tr\n"
  for word in page.words do
    let units := codes beyond word.text
    if units.isEmpty then continue
    let size := word.height * sy
    let natural := units.size.toFloat * 0.5 * size
    if size <= 0 || natural <= 0 then continue
    let stretch := (word.right - word.left) * sx / natural * 100
    -- The space after the word is part of what is copied, not of its box.
    let hex := String.join ((units.push 32).toList.map hex4)
    -- The font says its characters stand on the baseline and are one em
    -- high, so what is found or selected is marked as the word's own box.
    let (x, y) := turned page.turns page.width page.height word.left word.bottom
    out := out ++ s!"/F {decimal size} Tf {decimal stretch} Tz {direction} {decimal (x * toX)} {decimal (y * toY)} Tm <{hex}> Tj\n"
  return out ++ "ET\n"

private def toUnicode (beyond : Array Char) : String := Id.run do
  let mut out := "/CIDInit /ProcSet findresource begin\n12 dict begin\nbegincmap\n" ++
    "/CIDSystemInfo << /Registry (Adobe) /Ordering (UCS) /Supplement 0 >> def\n" ++
    "/CMapName /Adobe-Identity-UCS def\n/CMapType 2 def\n" ++
    "1 begincodespacerange\n<0000> <FFFF>\nendcodespacerange\n"
  -- A range may not cross the first byte, and a section holds a hundred.
  for block in [0:256:64] do
    let highs := (List.range' block 64).filter fun high => high < 0xD8 || high > 0xDF
    out := out ++ s!"{highs.length} beginbfrange\n"
    for high in highs do
      out := out ++ s!"<{hex4 (high * 256)}> <{hex4 (high * 256 + 255)}> <{hex4 (high * 256)}>\n"
    out := out ++ "endbfrange\n"
  for start in [0:beyond.size:100] do
    let some_ := beyond.extract start (start + 100)
    out := out ++ s!"{some_.size} beginbfchar\n"
    for c in some_, i in [start:start + 100] do
      let v := c.toNat - 0x10000
      out := out ++ s!"<{hex4 (0xD800 + i)}> <{hex4 (0xD800 + v / 0x400)}{hex4 (0xDC00 + v % 0x400)}>\n"
    out := out ++ "endbfchar\n"
  return out ++ "endcmap\nCMapName currentdict /CMap defineresource pop\nend\nend\n"

/-- A PDF of invisible text: page `i` has the size `sizes[i]` and the text
    of the page numbered `i + 1`, or none. -/
def document (sizes : Array (Float × Float)) (texts : Array (Nat × Page)) : ByteArray := Id.run do
  let stream (dictionary body : String) : String :=
    s!"<< {dictionary} /Length {body.utf8ByteSize} >>\nstream\n{body}endstream"
  let beyond := beyondOf texts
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
    stream "" (toUnicode beyond)]
  let mut kids := ""
  for (width, height) in sizes, index in [0:sizes.size] do
    let body := match texts.find? (·.1 == index + 1) with
      | some (_, page) => content page width height beyond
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

/-- The names of the pages, in order, from what `djvused -e ls` prints: a line
    `   3 P     6895  p0003.djvu` for each, with ` F=…` and ` T=…` after the name
    when the file or the title is called something else. -/
def pageNames (listing : String) : Array String :=
  ((listing.splitOn "\n").filterMap fun line =>
    match (line.splitOn " ").filter (!·.isEmpty) with
    | number :: "P" :: _size :: name =>
      if number.isNat then
        let name := " ".intercalate name
        some (((name.splitOn " F=").head!.splitOn " T=").head!)
      else none
    | _ => none).toArray

/-- Where an outline entry or a link leads: `#` and a page's name or number is
    that page, a number with a sign counts from the page `here` (one-based) the
    link is on; any other address stays; `none` for nothing, or a page there is
    not. -/
def target (names : Array String) (address : String) (here : Nat := 0) : Option String :=
  if address.isEmpty || address.startsWith "?" then none
  else if address.startsWith "#" then
    let page := (address.drop 1).toString
    let byNumber : Option Int :=
      if page.startsWith "+" || page.startsWith "-" then
        if here == 0 then none
        else (page.drop 1).toString.toNat?.map fun n => if page.startsWith "+" then (here : Int) + n else (here : Int) - n
      else page.toNat?.map Int.ofNat
    let number := ((names.findIdx? (· == page)).map fun i => (i : Int) + 1).orElse fun _ => byNumber
    number.bind fun n => if 1 ≤ n && n ≤ names.size then some s!"#page={n}" else none
  else some address

/-- The links among a page's annotations: `(maparea address "comment" area …)`,
    the address a string or `(url "address" "frame")`; each with the box around
    its area, in the page's pixels: left, bottom, right, top. -/
partial def links (annotations : String) : Array (String × Float × Float × Float × Float) :=
  read annotations.toUTF8 0 #[]
where
  read (bytes : ByteArray) (at_ : Nat) (found : Array (String × Float × Float × Float × Float)) :=
    match parse bytes at_ with
    | some (item, next) => if next ≤ at_ then found else read bytes next ((link item).elim found found.push)
    | none => found
  link (item : Sexp) : Option (String × Float × Float × Float × Float) := do
    let .list items := item | none
    let some (Sexp.atom "maparea") := items[0]? | none
    let address ← match items[1]? with
      | some (Sexp.str address) => some address
      | some (Sexp.list parts) => match parts[1]? with | some (Sexp.str address) => some address | _ => none
      | _ => none
    let some (Sexp.list area) := items[3]? | none
    let some (Sexp.atom shape) := area[0]? | none
    let numbers := (area.extract 1 area.size).filterMap number
    if shape == "poly" || shape == "line" then
      let xs := (Array.range (numbers.size / 2)).map fun i => numbers[2 * i]!
      let ys := (Array.range (numbers.size / 2)).map fun i => numbers[2 * i + 1]!
      let (x, y) := (← xs[0]?, ← ys[0]?)
      return (address, xs.foldl min x, ys.foldl min y, xs.foldl max x, ys.foldl max y)
    else match numbers with
      | #[x, y, width, height] => return (address, x, y, x + width, y + height)
      | _ => none

/-- An entry of an outline: its title, where it leads and how deep it lies. -/
abbrev Entry := String × String × UInt8

/-- The entries of `(bookmarks ("title" "#address" …) …)`, each before those
    within it. -/
partial def entries (names : Array String) (items : Array Sexp) (depth : Nat) (found : Array Entry) : Array Entry :=
  items.foldl (init := found) fun found item =>
    match item with
    | .list inner =>
      match inner[0]?, inner[1]? with
      | some (Sexp.str title), some (Sexp.str address) =>
        -- Deeper than any book's: such entries join the deepest level.
        entries names (inner.extract 2 inner.size) (min 200 (depth + 1))
          (found.push (title, (target names address).getD "", UInt8.ofNat depth))
      | _, _ => found
    | _ => found

/-- The outline as `djvused -e print-outline` prints it. -/
def outline (names : Array String) (printed : String) : Array Entry :=
  match parse printed.toUTF8 0 with
  | some (.list items, _) => entries names (items.extract 1 items.size) 0 #[]
  | _ => #[]

/-- What `djvused` prints for `commands`. -/
private def djvused (djvu : FilePath) (commands : String) : IO String := do
  let printed ← IO.Process.output { cmd := "djvused", args := #[Edit.pathArg djvu.toString, "-e", commands] }
  if printed.exitCode != 0 then
    throw <| IO.userError s!"djvused failed ({printed.exitCode}): {printed.stderr.trimAscii}"
  return printed.stdout

/-- The links of all pages for `Native.addNavigation`: where each leads, and
    its page and box, in points from the top left of the page as it is shown.
    `annotations` and `sizes` are what `djvused -e output-ant` and
    `-e 'select; size'` print, `shown` the PDF's page sizes. -/
def pageLinks (names : Array String) (annotations sizes : String) (shown : Array (Float × Float)) :
    Except String (Array String × FloatArray) := do
  let found := ((sections annotations).map fun (number, text) => (number, links text)).filter (!·.2.isEmpty)
  let measured ← sized (found.map fun (number, _) => (number, { words := #[] })) sizes
  let mut addresses := #[]
  let mut numbers := FloatArray.empty
  for (number, links) in found, (_, page) in measured do
    let some (width, height) := shown[number - 1]? | continue
    let across := page.turns % 2 == 1
    let toX := width / (if across then page.height else page.width)
    let toY := height / (if across then page.width else page.height)
    for (address, left, bottom, right, top) in links do
      let some address := target names address number | continue
      let (x0, y0) := turned page.turns page.width page.height left bottom
      let (x1, y1) := turned page.turns page.width page.height right top
      addresses := addresses.push address
      for value in [(number - 1).toFloat, min x0 x1 * toX, height - max y0 y1 * toY,
          max x0 x1 * toX, height - min y0 y1 * toY] do
        numbers := numbers.push value
  return (addresses, numbers)

/-- Give `pdf`, converted from the DjVu file `djvu`, that file's text, outline
    and links. Returns the number of pages that got text. -/
def apply (djvu pdf : FilePath) : IO Nat := do
  let texts := (pages (← djvused djvu "output-txt")).filter (!·.2.words.isEmpty)
  let annotations ← djvused djvu "output-ant"
  let names := pageNames (← djvused djvu "ls")
  let entries := outline names (← djvused djvu "print-outline")
  let linked := (annotations.splitOn "(maparea").length > 1
  unless !texts.isEmpty || !entries.isEmpty || linked do return 0
  let sizes ← djvused djvu "select; size"
  let shown ← Native.pageSizes (← Native.openDocument (← IO.FS.readBinFile pdf) "")
  unless texts.isEmpty do layText pdf (← IO.ofExcept (sized texts sizes)) shown
  let (addresses, numbers) ← IO.ofExcept (pageLinks names annotations sizes shown)
  unless entries.isEmpty && addresses.isEmpty do
    Native.addNavigation pdf.toString (entries.map (·.1)) (entries.map (·.2.1)) ⟨entries.map (·.2.2)⟩ addresses numbers
  return texts.size
where layText (pdf : FilePath) (texts : Array (Nat × Page)) (sizes : Array (Float × Float)) : IO Unit := do
  let layer := FilePath.mk s!"{pdf}.text-{← Edit.nonce}.pdf"
  let merged := FilePath.mk s!"{pdf}.merged-{← Edit.nonce}.pdf"
  try
    IO.FS.writeBinFile layer (document sizes texts)
    Edit.runQpdf #[Edit.pathArg pdf.toString, "--overlay", layer.toString, "--", merged.toString]
    IO.FS.rename merged pdf
  finally
    for file in [layer, merged] do
      if ← file.pathExists then IO.FS.removeFile file

/-- `count` pages in runs of at most `size`, first and last page of each,
    counted from 1. -/
def ranges (count size : Nat) : Array (Nat × Nat) :=
  let size := max 1 size
  (Array.range ((count + size - 1) / size)).map fun i => (i * size + 1, min count ((i + 1) * size))

/-- Convert the DjVu file `djvu` to the PDF `pdf`, with its text. `ddjvu`
    works on one core: with its text a scanned book of 557 pages took 49 s.
    Here several run at once, each on a few pages, and qpdf joins what they
    write (11 s on six cores, 2026-12-24).
    `progress` is told after each part how many pages are done, of how many.
    Returns the pages, and how many of them got text; none when the text could
    not be added, which leaves the pages without it. -/
def convert (djvu pdf : FilePath) (progress : Nat → Nat → IO Unit) : IO (Nat × Option Nat) := do
  let source := Edit.pathArg djvu.toString
  let checked (cmd : String) (args : Array String) : IO String := do
    let result ← IO.Process.output { cmd, args }
    if result.exitCode != 0 then
      throw <| IO.userError s!"{cmd} failed ({result.exitCode}): {result.stderr.trimAscii}"
    return result.stdout
  let some count := (← checked "djvused" #[source, "-e", "n"]).trimAscii.toString.toNat?
    | throw <| IO.userError "djvused did not say how many pages there are"
  let jobs := max 1 (min 8 (← Native.cores).toNat)
  -- Several parts for each: pages differ, and none should wait for one long part.
  let parts := ranges count (max 4 ((count + 4 * jobs - 1) / (4 * jobs)))
  -- Said before the work, not after it, when there is nothing to join with.
  if parts.size > 1 then Edit.runQpdf #["--version"]
  let directory := FilePath.mk s!"{pdf}.parts-{← Edit.nonce}"
  IO.FS.createDir directory
  try
    let file (i : Nat) : String := (directory / s!"{i}.pdf").toString
    let next ← IO.mkRef 0
    let done ← Std.Mutex.new 0
    let work : IO Unit := do
      repeat
        let i ← next.modifyGet fun i => (i, i + 1)
        let some (first, last) := parts[i]? | break
        try discard <| checked "ddjvu" #["-format=pdf", s!"-page={first}-{last}", source, file i]
        catch e =>
          -- The others need not finish what cannot be joined.
          next.set parts.size
          throw e
        done.atomically do
          modify (· + (last - first + 1))
          progress (← get) count
    let running ← (Array.range (min jobs parts.size)).mapM fun _ => IO.asTask work .dedicated
    -- All of them end before the directory goes.
    let ended ← running.mapM fun task => (IO.wait task : IO _)
    for result in ended do IO.ofExcept result
    if parts.size == 1 then IO.FS.rename (file 0) pdf
    else
      Edit.runQpdf (#["--empty", "--pages"] ++ (Array.range parts.size).map file ++ #["--", Edit.pathArg pdf.toString])
  finally IO.FS.removeDirAll directory
  let text ← try some <$> apply djvu pdf catch _ => pure none
  return (count, text)

end Vellumory.TextLayer
