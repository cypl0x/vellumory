import Vellumory.Json
import Vellumory.Metadata
import Vellumory.Secret
import Vellumory.Shell
import Vellumory.Tools

/-! PDF/A, PDF/UA and WTPDF validation through veraPDF.

veraPDF's JSON report (`--format json`) is normalized into a smaller,
stable shape: verdict, counts, and failed rules with their checks. Page
indices are taken from check contexts such as
`root/document[0]/pages[4](12 0 obj PDPage)/…`. The verdict is veraPDF's:
machine validation cannot establish the human-judged parts of PDF/UA. -/

namespace Vellumory.Validate

/-- veraPDF's option that makes it read a file whatever its name ends in.
    Without it a PDF not called `.pdf` is no file to it ("no files"). -/
def anyName : String := "--nonpdfext"

/-- veraPDF built-in flavours (`--flavour`); "0" detects from metadata. -/
def flavours : List String :=
  ["0", "1a", "1b", "2a", "2b", "2u", "3a", "3b", "3u", "4", "4e", "4f", "ua1", "ua2", "wt1r", "wt1a"]

/-- The page index in a veraPDF context, if it names one. -/
def contextPage (context : String) : Option Nat := do
  let rest ← (context.splitOn "pages[").tail?.bind (·.head?)
  (rest.takeWhile Char.isDigit).toString.toNat?

/-- veraPDF exit codes (CliConstants.java): 0 valid, 1 invalid, others errors. -/
def exitMeaning : UInt32 → String
  | 0 => "valid" | 1 => "invalid" | 2 => "bad parameters" | 3 => "out of memory"
  | 4 => "no files" | 6 => "input/output error" | 7 => "parse failure" | 8 => "encrypted"
  | 9 => "veraPDF exception" | 10 => "JAXB error" | 11 => "multiprocess failure"
  | 12 => "interrupted" | n => s!"exit code {n}"

def normalizeCheck (check : Json) : Json :=
  let context := (check.getObjValAs? String "context").toOption.getD ""
  .mkObj [("context", .str context), ("message", check.getObjValD "errorMessage"),
          ("page", toJson (contextPage context))]

def normalizeRule (rule : Json) : Json :=
  let checks := (rule.getObjValAs? (Array Json) "checks").toOption.getD #[]
  .mkObj [("specification", rule.getObjValD "specification"), ("clause", rule.getObjValD "clause"),
          ("test_number", rule.getObjValD "testNumber"), ("status", rule.getObjValD "status"),
          ("description", rule.getObjValD "description"), ("object", rule.getObjValD "object"),
          ("test", rule.getObjValD "test"), ("failed_checks", rule.getObjValD "failedChecks"),
          ("checks", .arr (checks.map normalizeCheck))]

/-- Rules as the standard orders them: by specification, by clause (6.1.9
    before 6.1.10) and by test. veraPDF's own order changes from run to run. -/
def inOrder (rules : Array Json) : Array Json :=
  let key := fun (rule : Json) =>
    let clause := (rule.getObjValAs? String "clause").toOption.getD ""
    ((rule.getObjValAs? String "specification").toOption.getD "",
      (clause.splitOn ".").map (·.toNat?.getD 0) ++ [(rule.getObjValAs? Nat "testNumber").toOption.getD 0])
  let before := fun (a b : String × List Nat) => a.1 < b.1 || (a.1 == b.1 && a.2 < b.2)
  ((rules.map fun rule => (key rule, rule)).insertionSort fun a b => before a.1 b.1).map (·.2)

/-- Normalize one job (one file) of a veraPDF JSON report. A document that
    claims several standards (PDF/A-4 and PDF/UA-2, say) has a result for
    each: it is compliant if it meets all of them, the counts are the sums,
    each rule names its profile, and "profiles" has the single verdicts. -/
def normalizeJob (job : Json) (exitCode : UInt32) : Except String Json := do
  let results := (job.getObjValAs? (Array Json) "validationResult").toOption.getD #[]
  if results.isEmpty then throw s!"veraPDF did not validate the file ({exitMeaning exitCode})"
  let count := fun (result : Json) (key : String) =>
    ((result.getObjValD "details").getObjValAs? Nat key).toOption.getD 0
  let sum := fun (key : String) => toJson (results.foldl (fun total result => total + count result key) 0)
  let text := fun (key : String) =>
    results.toList.filterMap fun result => (result.getObjValAs? String key).toOption
  let met := fun (result : Json) => (result.getObjValAs? Bool "compliant").toOption == some true
  let rules := results.flatMap fun result =>
    let rules := ((result.getObjValD "details").getObjValAs? (Array Json) "ruleSummaries").toOption.getD #[]
    (inOrder rules).map fun rule => (normalizeRule rule).setObjVal! "profile" (result.getObjValD "profileName")
  -- veraPDF's own log of the file (--addlogs), if asked for: what its parser
  -- noted, each message once with how often.
  let logs := ((job.getObjValD "logs").getObjValAs? (Array Json) "logs").toOption.map fun entries =>
    entries.map fun entry => Json.mkObj [("level", entry.getObjValD "level"),
      ("message", entry.getObjValD "message"), ("occurrences", entry.getObjValD "occurrences")]
  let report : Json := .mkObj [("compliant", .bool (results.all met)), ("profile", .str (", ".intercalate (text "profileName"))),
    ("statement", .str (" ".intercalate (text "statement"))), ("exit", .str (exitMeaning exitCode)),
    ("passed_rules", sum "passedRules"), ("failed_rules", sum "failedRules"),
    ("passed_checks", sum "passedChecks"), ("failed_checks", sum "failedChecks"),
    ("profiles", .arr <| results.map fun result => .mkObj
      [("profile", result.getObjValD "profileName"), ("compliant", .bool (met result)),
       ("passed_rules", toJson (count result "passedRules")), ("failed_rules", toJson (count result "failedRules")),
       ("passed_checks", toJson (count result "passedChecks")),
       ("failed_checks", toJson (count result "failedChecks"))]),
    ("rules", .arr rules)]
  return match logs with
    | some logs => report.setObjVal! "logs" (.arr logs)
    | none => report

/-- Normalize a veraPDF JSON report of one file. -/
def normalize (report : Json) (exitCode : UInt32) : Except String Json := do
  let jobs : Array Json ← (report.getObjValD "report").getObjValAs? (Array Json) "jobs"
  let some job := jobs[0]? | throw "veraPDF report has no job"
  normalizeJob job exitCode

/-- What to validate against: one of veraPDF's flavours, or a validation
    profile of one's own (a file in veraPDF's profile format) instead. -/
def target (flavour : String) (profile : Option String) : IO (Array String) := do
  if let some file := profile then
    unless ← System.FilePath.pathExists file do throw <| IO.userError s!"no such validation profile: {file}"
    return #["--profile", file]
  unless flavours.contains flavour do
    throw <| IO.userError s!"unknown veraPDF flavour {flavour}; one of {", ".intercalate flavours}"
  return #["--flavour", flavour]

/-- What a Java program that gave up says is the cause: the last one it
    names (a linked exception stands in brackets), or what its log warns of,
    without the time and the class before each entry, or all it said. -/
def cause (stderr : String) : String :=
  match ((stderr.splitOn "\n").filter fun l => l.startsWith "Caused by: " || l.startsWith "[org.").getLast? with
  | some line => if line.startsWith "[" then ((line.drop 1).dropEnd 1).toString
      else (line.drop "Caused by: ".length).toString
  | none =>
    let entries := (stderr.splitOn "\n").filterMap fun line =>
      ["WARNING: ", "SEVERE: "].findSome? fun level =>
        if line.startsWith level then some (line.drop level.length).trimAscii.toString else none
    if entries.isEmpty then stderr.trimAscii.toString else "; ".intercalate entries

/-- A profile of one's own that cannot be read ends veraPDF without a report,
    and with 1, as an invalid document does: say what it was. -/
def checkProfile (profile : Option String) (stdout stderr : String) : IO Unit := do
  if let some file := profile then
    if stdout.trimAscii.isEmpty then
      throw <| IO.userError s!"veraPDF could not use the profile {file}: {cause stderr}"

/-! ### Policies

A policy is a file of rules of one's own, in Schematron (.sch) or XSLT (.xsl),
about veraPDF's report: a title, an embedded font, no encryption. With one,
veraPDF writes XML whatever format is asked for, and Lean has no XML parser;
only the `<policyReport>` elements are read here, which veraPDF writes itself:
elements, attributes and text, without comments or CDATA sections. -/

/-- The characters XML's predefined entities and character references stand for. -/
def unescape (text : String) : String :=
  match text.splitOn "&" with
  | [] => ""
  | first :: rest => rest.foldl (init := first) fun done piece =>
    match piece.splitOn ";" with
    | name :: after@(_ :: _) =>
      let numeric := if name.startsWith "#x" then
          (name.drop 2).toString.toLower.foldl (init := some 0) fun n c => do
            let digit ← if c.isDigit then some (c.toNat - 48)
              else if 'a' ≤ c && c ≤ 'f' then some (c.toNat - 87) else none
            return (← n) * 16 + digit
        else if name.startsWith "#" then (name.drop 1).toString.toNat? else none
      let character := match name with
        | "lt" => some "<" | "gt" => some ">" | "amp" => some "&" | "quot" => some "\"" | "apos" => some "'"
        | _ => numeric.map fun n => (Char.ofNat n).toString
      match character with
      | some c => done ++ c ++ ";".intercalate after
      | none => done ++ "&" ++ piece
    | _ => done ++ "&" ++ piece

/-- A tag without its `<`: the attributes, and the text after its `>`. A `>`
    may stand in an attribute's value. -/
partial def attributes (tag : List Char) (found : Array (String × String) := #[]) :
    Array (String × String) × String :=
  match tag.dropWhile fun c => c.isWhitespace || c == '/' with
  | [] => (found, "")
  | '>' :: text => (found, String.ofList text)
  | rest =>
    let name := rest.takeWhile fun c => c != '=' && c != '>' && !c.isWhitespace
    match (rest.drop name.length).dropWhile (·.isWhitespace) with
    | '=' :: value =>
      match value.dropWhile (·.isWhitespace) with
      | quote :: value =>
        let text := value.takeWhile (· != quote)
        attributes (value.drop (text.length + 1)) (found.push (String.ofList name, unescape (String.ofList text)))
      | [] => (found, "")
    | after => if name.isEmpty then (found, "") else attributes after found

/-- The checks of each file's policy report in veraPDF's XML, by the file's name. -/
def policyChecks (xml : String) : Array (String × Array Json) := Id.run do
  let mut found := #[]
  let mut file := ""
  let mut inItem := false
  let mut checks : Option (Array Json) := none
  let mut check : Array (String × String) := #[]
  for piece in (xml.splitOn "<").drop 1 do
    let name := (piece.takeWhile fun c => !c.isWhitespace && c != '>').toString
    let rest := (piece.drop name.length).toString
    match checks with
    | none =>
      if name == "item" then inItem := true
      else if name == "name" && inItem then
        file := unescape (rest.drop 1).toString
        inItem := false
      -- An element without content ends at once: no rule of the policy applied.
      else if name == "policyReport" then
        if ((rest.splitOn ">").head!).endsWith "/" then found := found.push (file, #[]) else checks := some #[]
      else if name == "policyReport/" then found := found.push (file, #[])
    | some soFar =>
      if name == "check" then check := (attributes rest.toList).1
      else if name == "message" then
        let words := (unescape (attributes rest.toList).2).split Char.isWhitespace
          |>.toList.map (·.toString) |>.filter (!·.isEmpty)
        check := check.push ("message", " ".intercalate words)
      else if name == "/check" then
        checks := some (soFar.push (.mkObj (check.toList.map fun (key, value) => (key, .str value))))
      else if name == "/policyReport" then
        found := found.push (file, soFar)
        checks := none
  return found

/-- Why veraPDF gave no report, by what it wrote to STDOUT and STDERR; `none` if
    STDOUT is a report. A Java machine that cannot start says so on STDOUT. -/
def noReport (stdout stderr : String) : Option String :=
  if (stdout.splitOn "<report").length > 1 then none
  else if stderr.trimAscii.isEmpty then some stdout.trimAscii.toString
  else some (cause stderr)

/-- Check FILES against the policy file POLICY, validating as TARGET says: a
    policy may ask for the verdict. -/
def runPolicy (files : Array String) (target : Array String) (policy : String) :
    IO (Array (String × Array Json)) := do
  unless ← System.FilePath.pathExists policy do throw <| IO.userError s!"no such policy file: {policy}"
  let args := #["--format", "xml", anyName] ++ target ++ #["--policyfile", policy] ++ files
  let result ← Shell.run <| Shell.capture { program := ← Shell.locate Tools.verapdf, args }
  -- A policy that cannot be read ends veraPDF with 1, as an invalid document does.
  if let some why := noReport result.stdout result.stderr then
    throw <| IO.userError s!"veraPDF could not use the policy {policy}: {why}"
  return policyChecks result.stdout

/-- A policy's result for one file as the report has it, failed checks first;
    an error if veraPDF gave none. -/
def policyJson (policy : String) (checks : Option (Array Json)) : Json :=
  match checks with
  | none => .mkObj [("file", .str policy), ("error", .str "veraPDF did not check the policy")]
  | some checks =>
    let (failed, passed) := checks.partition fun c => (c.getObjValAs? String "status").toOption != some "passed"
    .mkObj [("file", .str policy), ("failed", toJson failed.size), ("passed", toJson passed.size),
      ("checks", .arr (failed ++ passed))]

/-- Run VALIDATION, and beside it POLICY's checks if there is one. -/
def withPolicy (files : Array String) (target : Array String) (policy : Option String) (validation : IO α) :
    IO (α × Array (String × Array Json)) := do
  let some policy := policy | return (← validation, #[])
  let checks ← IO.asTask (runPolicy files target policy) .dedicated
  let result ← validation
  return (result, ← IO.ofExcept (← IO.wait checks))

/-- Run ACTION with veraPDF's arguments for a document that PASSWORD opens.
    veraPDF takes one as an argument only, which every user of the machine
    could read; but it reads arguments from a file too, one a line. -/
def withPassword (password : String) (action : Array String → IO α) : IO α := do
  if password.isEmpty then return ← action #[]
  withSecretDir #["arguments"] fun dir => do
    let arguments := dir / "arguments"
    IO.FS.writeFile arguments s!"--password\n{password}\n"
    action #[s!"@{arguments}"]

/-- How the name of the profile of FLAVOUR begins: PDF/A-2b, PDF/UA-1, WTPDF. -/
def profilePrefix (flavour : String) : String :=
  if flavour.startsWith "ua" then s!"PDF/UA-{flavour.drop 2}"
  else if flavour.startsWith "wt" then "WTPDF"
  else s!"PDF/A-{flavour}"

/-- veraPDF's options that say how far and against what it checks: stop after
    MAXFAILURES failed checks, check a document that claims no standard
    against DEFAULTFLAVOUR in place of PDF/A-1b, and with LOGS put what its
    parser noted of the file into the report. -/
def extent (maxFailures : Option Nat) (defaultFlavour : Option String) (logs : Bool := false) :
    IO (Array String) := do
  if let some flavour := defaultFlavour then
    unless flavours.contains flavour && flavour != "0" do
      throw <| IO.userError s!"unknown default flavour {flavour}; one of {", ".intercalate (flavours.drop 1)}"
  if maxFailures == some 0 then throw <| IO.userError "the most failed checks is at least 1"
  -- Level 4 is everything veraPDF's parser notes; warnings alone (2) repeat
  -- what it says on standard error.
  return (if logs then #["--addlogs", "--loglevel", "4"] else #[]) ++
    (maxFailures.map fun n => #["--maxfailures", toString n]).getD #[] ++
    (defaultFlavour.map fun flavour => #["--defaultflavour", flavour]).getD #[]

/-- Say in REPORT ("stopped_after") that veraPDF stopped at MAXFAILURES failed
    checks, if it did: the counts are then of what it had checked. -/
def noteStopped (maxFailures : Option Nat) (report : Json) : Json :=
  match maxFailures with
  | some most =>
    if (report.getObjValAs? Nat "failed_checks").toOption.getD 0 >= most
    then report.setObjVal! "stopped_after" (toJson most) else report
  | none => report

/-- Say in REPORT ("assumed") if FILE was checked against DEFAULTFLAVOUR
    (PDF/A-1b unless given) only because FLAVOUR leaves the choice to the
    document and it claims no standard: that is veraPDF's default then.
    Metadata that cannot be read say nothing. -/
def noteAssumed (file flavour : String) (profile : Option String) (report : Json)
    (defaultFlavour : Option String := none) : IO Json := do
  let single := ((report.getObjValAs? (Array Json) "profiles").toOption.getD #[]).size == 1
  let archival := ((report.getObjValAs? String "profile").toOption.getD "").startsWith
    (profilePrefix (defaultFlavour.getD "1b"))
  unless flavour == "0" && profile.isNone && single && archival do return report
  try
    let packet ← Metadata.packet file
    let part ← Native.xmpProperty packet "http://www.aiim.org/pdfa/ns/id/" "part"
    -- By its text: the XMP toolkit knows no PDF/UA namespace and says so aloud.
    let accessible := (((String.fromUTF8? packet).getD "").splitOn "pdfuaid:part").length > 1
    return if part.isNone && !accessible then report.setObjVal! "assumed" (.bool true) else report
  catch _ => return report

/-- Run ACTION on a copy of FILE without its encryption, made with PASSWORD in a
    directory that is the user's alone and gone afterwards; or OTHERWISE, if
    FILE is not encrypted or PASSWORD does not open it.

    veraPDF before 1.30.3 cannot read some documents encrypted with AES-256
    (/R 6) that qpdf and MuPDF read: of about one in forty it says that the
    right password is incorrect (its hash of the password stops a round late,
    veraPDF-library issue 1632), and of some that a string cannot be
    decrypted. -/
def withDecrypted (file password : String) (action : String → IO α) (otherwise : IO α) : IO α := do
  let qpdf ← Shell.locate Tools.qpdf
  let encrypted ← Shell.run <| Shell.capture { program := qpdf, args := #["--is-encrypted", file] }
  unless encrypted.exitCode == 0 do return ← otherwise
  withSecretDir #["password", "decrypted.pdf"] fun dir => do
    let secret := dir / "password"
    IO.FS.writeFile secret (password ++ "\n")
    let copy := (dir / "decrypted.pdf").toString
    let made ← Shell.run <| Shell.capture
      { program := qpdf, args := #["--decrypt", s!"--password-file={secret}", file, copy] }
    -- 3: written, with warnings.
    if made.exitCode == 0 || made.exitCode == 3 then action copy else otherwise

/-- Whether veraPDF's exit CODE says it could not read a document: one that
    is encrypted may be read without its encryption (`withDecrypted`). -/
def unread (code : UInt32) : Bool := code == 7 || code == 8

/-- Validate FILE, opened by ACCESS, against FLAVOUR, or PROFILE instead, and
    check POLICY too. -/
def runOpened (file : String) (flavour : String) (maxChecks : Nat) (profile policy : Option String)
    (passed : Bool) (extent : Array String) (access : Array String) : IO (Except String Json) := do
  let target := (← target flavour profile) ++ extent ++ access
  -- --passed: the rules the document keeps are in the report too.
  let args := #["--format", "json", anyName] ++ target ++ (if passed then #["--passed"] else #[]) ++
    #["--maxfailuresdisplayed", toString maxChecks, file]
  let (report, checks) ← withPolicy #[file] target policy do
    let result ← Shell.run <| Shell.capture { program := ← Shell.locate Tools.verapdf, args }
    if unread result.exitCode then
      return Except.error s!"veraPDF: {exitMeaning result.exitCode}: {cause result.stderr}"
    checkProfile profile result.stdout result.stderr
    unless result.exitCode == 0 || result.exitCode == 1 do
      throw <| IO.userError s!"veraPDF: {exitMeaning result.exitCode}: {cause result.stderr}"
    return .ok (← IO.ofExcept (Json.parse result.stdout >>= (normalize · result.exitCode)))
  let .ok report := report | return report
  let some policy := policy | return .ok report
  return .ok (report.setObjVal! "policy" (policyJson policy (checks[0]?.map (·.2))))

/-- Validate FILE against FLAVOUR, or PROFILE instead, and check POLICY too.
    PASSWORD opens the document if it needs one.  Where veraPDF cannot read
    an encrypted document, a copy without the encryption is validated and
    the report says so ("decrypted").  With PASSED the rules the document
    keeps are among "rules" too, their "status" passed; with LOGS what
    veraPDF's parser noted of the file is in "logs". -/
def run (file : String) (flavour : String) (maxChecks : Nat := 20) (profile policy : Option String := none)
    (password : String := "") (passed : Bool := false) (maxFailures : Option Nat := none)
    (defaultFlavour : Option String := none) (logs : Bool := false) : IO Json := do
  let extent ← extent maxFailures defaultFlavour logs
  match ← withPassword password (runOpened file flavour maxChecks profile policy passed extent) with
  | .ok report =>
    -- A file veraPDF noted nothing of has no log: an empty one, as it was asked for.
    let report := if logs && (report.getObjValD "logs").isNull then report.setObjVal! "logs" (.arr #[]) else report
    let report := noteStopped maxFailures report
    if password.isEmpty then noteAssumed file flavour profile report defaultFlavour
    -- What it claims is in its metadata, which are encrypted too.
    else if flavour != "0" then pure report
    else withDecrypted file password (otherwise := noteAssumed file flavour profile report defaultFlavour) fun copy =>
      noteAssumed copy flavour profile report defaultFlavour
  | .error said =>
    -- What veraPDF said of the document itself, if the copy is no help.
    let give : IO Json := throw <| IO.userError said
    withDecrypted file password (otherwise := give) fun copy => do
      match ← runOpened copy flavour maxChecks profile policy passed extent #[] with
      | .ok report =>
        let report ← noteAssumed copy flavour profile (noteStopped maxFailures report) defaultFlavour
        return report.setObjVal! "decrypted" (.bool true)
      | .error _ => give

/-- Validate FILES in one veraPDF run (one JVM start; a second one beside it
    for a policy). Each result names its file; a file veraPDF could not
    validate gets an error instead. -/
def runMany (files : Array String) (flavour : String) (maxChecks : Nat := 20)
    (profile policy : Option String := none) (maxFailures : Option Nat := none)
    (defaultFlavour : Option String := none) : IO (Array Json) := do
  let target := (← target flavour profile) ++ (← extent maxFailures defaultFlavour)
  if files.isEmpty then return #[]
  let args := #["--format", "json", anyName] ++ target ++ #["--maxfailuresdisplayed", toString maxChecks] ++ files
  let ((report, exitCode), checks) ← withPolicy files target policy do
    let result ← Shell.run <| Shell.capture { program := ← Shell.locate Tools.verapdf, args }
    checkProfile profile result.stdout result.stderr
    let some report := (Json.parse result.stdout).toOption
      | throw <| IO.userError s!"veraPDF: {exitMeaning result.exitCode}: {cause result.stderr}"
    return (report, result.exitCode)
  let checksOf := fun (name : String) => (checks.find? fun (entry : String × Array Json) => entry.1 == name).map Prod.snd
  let judged := fun (name : String) (json : Json) => match policy with
    | none => json
    | some policy => json.setObjVal! "policy" (policyJson policy (checksOf name))
  let jobs := ((report.getObjValD "report").getObjValAs? (Array Json) "jobs").toOption.getD #[]
  let results ← jobs.mapM fun job => do
    let name := ((job.getObjValD "itemDetails").getObjValAs? String "name").toOption.getD ""
    match normalizeJob job exitCode with
    | .ok json =>
      let json ← noteAssumed name flavour profile (noteStopped maxFailures json) defaultFlavour
      let compliant := (json.getObjValAs? Bool "compliant").toOption == some true
      return ((judged name json).setObjVal! "exit" (.str (if compliant then "valid" else "invalid"))).setObjVal!
        "file" (.str name)
    | .error message => return .mkObj [("file", .str name), ("error", .str message)]
  -- veraPDF skips files it cannot open without a job: every input gets a row.
  let named := results.filterMap fun r => (r.getObjValAs? String "file").toOption
  let missing ← files.filterM fun (f : String) => do
    -- veraPDF names a file by its absolute path, links not followed.
    let absolute := ((← IO.currentDir) / f).toString
    let real := (← (IO.FS.realPath (System.FilePath.mk f)).toBaseIO).toOption.map (·.toString)
    return !(named.contains f || named.contains absolute || real.any named.contains)
  return results ++ missing.map fun f => .mkObj [("file", .str f), ("error", .str "veraPDF could not open the file")]

end Vellumory.Validate
