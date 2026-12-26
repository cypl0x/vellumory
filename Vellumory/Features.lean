import Vellumory.Validate

/-! What a document is made of, as veraPDF's feature extraction reports it:
fonts, images, colour spaces, ICC profiles, output intents, annotations,
embedded files and more, each with its properties and the pages that use it.

The report is read from veraPDF's XML. Its JSON repeats a key for every
object of a kind (one `"font"` after another), and any JSON parser keeps one
of them. The reader below takes the XML a serializer writes: elements,
attributes, text, comments and CDATA sections. The document's XMP packet
stands in the report as it is, so it is read as elements too. -/

namespace Vellumory.Features

/-- The kinds of objects veraPDF reports (`--extract`). -/
def kinds : List String :=
  ["actions", "annotations", "colorSpace", "ds", "embeddedFile", "exGSt", "font", "formXobject",
   "iccProfile", "imageXobject", "informationDict", "interactiveFormField", "lowLevelInfo", "metadata",
   "outlines", "outputIntent", "page", "pattern", "postscriptXobject", "properties", "shading", "signature"]

/-- An element whose end has not come yet. -/
structure Frame where
  name : String
  attributes : Array (String × String) := #[]
  text : String := ""
  children : Array Json := #[]

/-- An element as JSON: its name, and what it has of attributes, text and children. -/
def Frame.json (f : Frame) : Json :=
  let text := f.text.trimAscii.toString
  .mkObj <| [("name", .str f.name)]
    ++ (if f.attributes.isEmpty then [] else
      [("attributes", .mkObj (f.attributes.toList.map fun (key, value) => (key, .str value)))])
    ++ (if text.isEmpty then [] else [("text", .str text)])
    ++ (if f.children.isEmpty then [] else [("children", .arr f.children)])

/-- The root element of the XML text XML. -/
def readXml (xml : String) : Except String Json := do
  -- The outermost frame stands for the document itself.
  let mut stack : List Frame := [{ name := "" }]
  -- Inside a comment or a CDATA section: the text that ends it.
  let mut until_ : Option String := none
  for piece in (xml.splitOn "<").drop 1 do
    let top :: below := stack | throw "an end without a start"
    if let some ending := until_ then
      match piece.splitOn ending with
      | [_] => if ending == "]]>" then stack := { top with text := top.text ++ "<" ++ piece } :: below
      | inside :: after =>
        if ending == "]]>" then stack := { top with text := top.text ++ "<" ++ inside ++ unescaped after } :: below
        until_ := none
      | [] => pure ()
    else if piece.startsWith "!--" then
      unless (piece.splitOn "-->").length > 1 do until_ := some "-->"
    else if piece.startsWith "![CDATA[" then
      match (piece.drop 8).toString.splitOn "]]>" with
      | [text] =>
        stack := { top with text := top.text ++ text } :: below
        until_ := some "]]>"
      | text :: after => stack := { top with text := top.text ++ text ++ unescaped after } :: below
      | [] => pure ()
    -- The declaration, processing instructions, a document type.
    else if piece.startsWith "?" || piece.startsWith "!" then pure ()
    else if piece.startsWith "/" then
      let name := ((piece.drop 1).takeWhile fun c => !c.isWhitespace && c != '>').toString
      unless name == top.name do throw s!"</{name}> ends <{top.name}>"
      let parent :: rest := below | throw s!"</{name}> without a start"
      let after := ">".intercalate ((piece.splitOn ">").drop 1)
      stack := { parent with text := parent.text ++ Validate.unescape after,
                             children := parent.children.push top.json } :: rest
    else
      let name := (piece.takeWhile fun c => !c.isWhitespace && c != '>' && c != '/').toString
      let rest := (piece.drop name.length).toString
      let (attributes, text) := Validate.attributes rest.toList
      -- An element without content: its tag ends with "/>".
      let tag := (rest.dropEnd text.length).toString
      if closed tag then
        let child : Frame := { name, attributes }
        stack := { top with text := top.text ++ Validate.unescape text, children := top.children.push child.json } :: below
      else stack := { name, attributes, text := Validate.unescape text } :: stack
  match stack with
  | [{ children, .. }] =>
    let some root := children[0]? | throw "no element"
    return root
  | top :: _ => throw s!"<{top.name}> has no end"
  | [] => throw "no element"
where
  unescaped (after : List String) : String := Validate.unescape ("]]>".intercalate after)
  closed (tag : String) : Bool := tag.endsWith "/>"

def children (element : Json) (name : String) : Array Json :=
  ((element.getObjValAs? (Array Json) "children").toOption.getD #[]).filter fun child =>
    (child.getObjValAs? String "name").toOption == some name

/-- The features in veraPDF's REPORT of one file; an error if it could not read the file. -/
def ofReport (report : Json) : Except String (Array Json) := do
  let some job := (children report "jobs").findSome? fun jobs => (children jobs "job")[0]?
    | throw "veraPDF did not read the file"
  if let some features := (children job "featuresReport")[0]? then
    return (features.getObjValAs? (Array Json) "children").toOption.getD #[]
  let said := (children job "taskException").findSome? fun e =>
    (children e "exceptionMessage")[0]?.bind fun m => (m.getObjValAs? String "text").toOption
  throw s!"veraPDF could not read the file: {said.getD "it gave no reason"}"

/-- What FILE is made of: objects of the kinds ONLY, or of all kinds.
    PASSWORD opens the document if it needs one. -/
def run (file : String) (only : List String := []) (password : String := "") : IO Json := do
    for kind in only do
      unless kinds.contains kind do
        throw <| IO.userError s!"unknown kind of object {kind}; one of {", ".intercalate kinds}"
    let wanted := if only.isEmpty then kinds else only
    let extract := fun (file : String) (access : Array String) => do
      let args := #["--off", "--format", "xml", "--nonpdfext", "--extract", ",".intercalate wanted] ++ access ++ #[file]
      Shell.run <| Shell.capture { program := ← Shell.locate Tools.verapdf, args }
    let first ← Validate.withPassword password (extract file)
    -- veraPDF cannot read some encrypted documents: see `Validate.withDecrypted`.
    let result ← if Validate.unread first.exitCode
      then Validate.withDecrypted file password (extract · #[]) (pure first) else pure first
    if result.stdout.trimAscii.isEmpty then
      throw <| IO.userError s!"veraPDF: {Validate.exitMeaning result.exitCode}: {Validate.cause result.stderr}"
    let features ← IO.ofExcept (readXml result.stdout >>= ofReport)
    return .mkObj [("kinds", .arr (wanted.map Json.str).toArray), ("features", .arr features)]

end Vellumory.Features
