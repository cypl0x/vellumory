import Vellumory.Native
import Vellumory.Geometry
import Vellumory.Navigation
import Vellumory.Scheduler
import Std.Sync.Mutex
import Std.Data.HashMap
import Vellumory.Tools
import Vellumory.Shell

open System Std
namespace Vellumory.Worker

structure Opened where
  doc : Native.Document
  hash : String
  sizes : Array (Float × Float)
  /-- What the document was read as, by its name: the same bytes are another
      page as text than as HTML, which `hash` does not tell. -/
  kind : String
  /-- Set for a document that needs a password, or that Emacs decrypted:
      nothing of it goes to the disk cache, and what must be a file goes to
      this directory, which ends with the worker. -/
  confidential : Option FilePath := none

structure Point where
  x : Float
  y : Float

instance : FromJson Point where
  fromJson? json := return { x := ← json.getObjValAs? Float "x", y := ← json.getObjValAs? Float "y" }

def field (json : Json) (name : String) : IO Json :=
  IO.ofExcept (json.getObjVal? name)
def stringField (json : Json) (name : String) : IO String :=
  IO.ofExcept (json.getObjValAs? String name)
def natField (json : Json) (name : String) : IO Nat :=
  IO.ofExcept (json.getObjValAs? Nat name)
def optionalNat (json : Json) (name : String) (default : Nat) : IO Nat :=
  match json.getObjVal? name with
  | .error _ => pure default
  | .ok .null => pure default
  | .ok value => IO.ofExcept (fromJson? value : Except String Nat)

def privateDirectory (path : FilePath) : IO Unit := do
  IO.FS.createDirAll path
  IO.setAccessRights path { user := { read := true, write := true, execution := true } }

def xdgDirectory (name fallback : String) : IO FilePath := do
  match ← IO.getEnv name with
  | some p => if p.isEmpty then home else pure p
  | none => home
where home := do return FilePath.mk ((← IO.getEnv "HOME").getD ".") / fallback

/-- The most bytes of previews kept across sessions. -/
def persistentBudget : IO Nat := do
  return ((← IO.getEnv "VELLUMORY_PERSISTENT_BUDGET_MB").bind String.toNat?).getD 256 * 1048576

/-- Trim the persistent rasters to BUDGET bytes, oldest first. -/
def trimPersistent (dir : FilePath) (budget : Nat) : IO Unit := do
  let mut files : Array (FilePath × Nat × Int) := #[]
  for sub in ← (try dir.readDir catch _ => pure #[]) do
    for file in ← (try sub.path.readDir catch _ => pure #[]) do
      try
        let m ← file.path.metadata
        files := files.push (file.path, m.byteSize.toNat, m.modified.sec)
      catch _ => pure ()
  let total := files.foldl (fun sum f => sum + f.2.1) 0
  if total > budget then
    let mut excess := total - budget
    for (path, size, _) in files.qsort (fun a b => a.2.2 < b.2.2) do
      if excess == 0 then break
      try
        IO.FS.removeFile path
        excess := excess - min excess size
      catch _ => pure ()

/-- Remove, once, what versions up to 0.1.7 kept: they cached previews of a PDF
    that needs a password too, and attachments opened from one, and nothing says
    which those are. All of it is made again when needed. An attachment whose
    bytes are no longer those it was filed under may have been changed by its
    reader, and stays. RASTERS goes at once, before any is handed out; the
    attachments, which must be read, in the task returned. -/
def forgetOlderCaches (rasters attachments : FilePath) : IO (Option (Task (Except IO.Error Unit))) := do
  let mark := rasters / "since-0.1.8"
  if ← mark.pathExists then return none
  for sub in ← (try rasters.readDir catch _ => pure #[]) do
    if ← sub.path.isDir then
      try IO.FS.removeDirAll sub.path catch _ => pure ()
  -- Those there now: what is opened from here on is new.
  let there ← (try attachments.readDir catch _ => pure #[])
  return some <| ← IO.asTask (prio := .dedicated) do
    for sub in there do
      try
        let files ← sub.path.readDir
        let kept ← files.anyM fun file => return (← Native.sha256 (← IO.FS.readBinFile file.path)) != sub.fileName
        unless kept do IO.FS.removeDirAll sub.path
      catch _ => pure ()
    IO.FS.writeFile mark ""

/-- Megabytes each cache of derived files (QDF renderings, virtual documents,
    extracted attachments) may hold: VELLUMORY_CACHE_BUDGET_MB, else 1024. -/
def cacheBudget : IO Nat := do
  return ((← IO.getEnv "VELLUMORY_CACHE_BUDGET_MB").bind String.toNat?).getD 1024 * 1048576

/-- A cache hit: the file counts as new again, so trimming takes others first. -/
def cacheUsed (path : FilePath) : IO Unit := Native.touch path.toString

/-- After `kept` was written into the cache `dir`: remove its oldest files,
    at any depth, until it is within its budget. `kept` stays, whatever its
    size. Everything here can be made again from its source. -/
def trimCache (dir kept : FilePath) (bytes : Option Nat := none) : IO Unit := do
  let budget ← match bytes with
    | some n => pure n
    | none => cacheBudget
  let mut files : Array (FilePath × Nat × Int) := #[]
  for path in ← (try dir.walkDir catch _ => pure #[]) do
    try
      let m ← path.metadata
      if m.type == .file then files := files.push (path, m.byteSize.toNat, m.modified.sec)
    catch _ => pure ()
  let total := files.foldl (fun sum f => sum + f.2.1) 0
  if total > budget then
    let mut excess := total - budget
    for (path, size, _) in files.qsort (fun a b => a.2.2 < b.2.2) do
      if excess == 0 then break
      if path != kept then
        try
          IO.FS.removeFile path
          excess := excess - min excess size
          -- An attachment has a directory of its own, now empty.
          if let some parent := path.parent then
            if parent != dir && (← parent.readDir).isEmpty then IO.FS.removeDir parent
        catch _ => pure ()

/-- Whether a running process with this PID is a Vellumory worker (a PID can be
    reused by an unrelated program). Without /proc (macOS) only whether it
    runs: a directory then waits for its PID to be free, but a running
    worker's is never taken. -/
def liveWorker (pid : String) : IO Bool := do
  let some number := pid.toNat? | return false
  unless ← (FilePath.mk "/proc/self").pathExists do
    return number < 2147483648 && (← Native.processAlive number.toUInt32)
  try
    let command ← IO.FS.readFile s!"/proc/{pid}/cmdline"
    let parts := command.splitOn "\x00"
    return parts.any (·.endsWith "vellumory") && parts.contains "serve"
  catch _ => return false

/-- Remove the raster directories of workers that are gone: a worker killed
    outright (SIGKILL, Emacs exiting) cannot remove its own, and on a tmpfs
    they would fill memory. -/
def sweepStale (parent : FilePath) : IO Unit := do
  let entries ← try parent.readDir catch _ => return
  for entry in entries do
    match entry.fileName.splitOn "-" with
    | ["worker", pid, _] =>
      unless ← liveWorker pid do
        try IO.FS.removeDirAll entry.path catch _ => pure ()
    | _ => pure ()

/-- The session directory of this user on a Linux system, also where nothing says
    so (`su`, cron, a bare SSH command): strips belong in memory, those of a
    confidential document above all. -/
def sessionDirectory : IO (Option FilePath) := do
  try
    let status ← IO.FS.readFile "/proc/self/status"
    let some line := (status.splitOn "\n").find? (·.startsWith "Uid:") | return none
    let uid := (line.splitOn "\t").getD 1 ""
    if uid.isEmpty then return none
    let dir : FilePath := FilePath.mk "/run/user" / uid
    return if ← dir.isDir then some dir else none
  catch _ => return none

/-- Per-process raster directory on tmpfs when available. Strips here are
    disposable: they exist so Emacs can decode raw PPM without any encoding
    step, and the directory is removed when the worker exits. -/
def runtimeDirectory : IO FilePath := do
  let fallback := do return (← sessionDirectory).getD (← xdgDirectory "XDG_CACHE_HOME" ".cache")
  let root ← match ← IO.getEnv "XDG_RUNTIME_DIR" with
    | some p => if p.isEmpty then fallback else pure (FilePath.mk p)
    | none => fallback
  let dir := root / "vellumory" / s!"worker-{← IO.Process.getPID}-{← IO.rand 0 0x7fffffff}"
  privateDirectory (root / "vellumory")
  sweepStale (root / "vellumory")
  privateDirectory dir
  return dir

def atomicWrite (path : FilePath) (bytes : ByteArray) : IO Unit := do
  let suffix ← IO.rand 0 0x7fffffff
  let temporary := FilePath.mk (path.toString ++ s!".pending-{suffix}")
  try
    IO.FS.writeBinFile temporary bytes
    IO.FS.rename temporary path
  finally
    if ← temporary.pathExists then IO.FS.removeFile temporary

/-! ## Bounded raster store -/

structure Store where
  /-- Least recently used first. -/
  order : List (String × Nat) := []
  total : Nat := 0
  budget : Nat

/-- Record use of `key`, returning keys to delete to respect the budget.
    The key just used is never evicted, even if it alone exceeds the budget. -/
def Store.touch (s : Store) (key : String) (size : Nat) : Store × List String :=
  let rest := s.order.filter (·.1 != key)
  let total := rest.foldl (· + ·.2) 0 + size
  let rec evict (entries : List (String × Nat)) (total : Nat) (gone : List String) :=
    match entries with
    | (k, n) :: tail => if total > s.budget then evict tail (total - n) (k :: gone)
                        else (entries, total, gone)
    | [] => ([], total, gone)
  let (kept, total, gone) := evict rest total []
  ({ s with order := kept ++ [(key, size)], total }, gone)

/-- Count `keys` as just used, those the store holds: what is on the screen is
    the last to go, however long ago it was rendered. -/
def Store.keep (s : Store) (keys : List String) : Store :=
  let (kept, rest) := s.order.partition fun entry => keys.contains entry.1
  { s with order := rest ++ kept }

/-! ## Lanes: priority queues served by dedicated threads -/

structure Work where
  idJson : Json
  cookie : Native.Cookie
  action : IO Json
  /-- The document it works on, for a lane that serves one job per document at
      a time: MuPDF would let a second one of the same document only wait. -/
  document : Option Nat := none
  /-- Run once the reply is sent, whether the action failed or not. -/
  after : IO Unit := pure ()

structure LaneState where
  queue : List (Scheduler.Job Work) := []
  running : List (Scheduler.Job Work) := []
  seq : Nat := 0
  stopping : Bool := false
  /-- Stopping, but only when the queue is empty. -/
  draining : Bool := false
  /-- Rests of reading so far: after one, each thread gives back its freed
      memory once its lane has no job left. -/
  rests : Nat := 0

/-- Whether JOB may run now: no other job works on its document. -/
def LaneState.ready (s : LaneState) (job : Scheduler.Job Work) : Bool :=
  match job.payload.document with
  | none => true
  | some document => s.running.all (·.payload.document != some document)

def LaneState.stops (s : LaneState) : Bool := s.stopping && (!s.draining || s.queue.isEmpty)

structure Lane where
  state : Std.Mutex LaneState
  wake : Std.Condvar

def Lane.new : IO Lane := return { state := ← Std.Mutex.new {}, wake := ← Std.Condvar.new }

/-- A request for one document. -/
structure Request where
  id : Json
  method : String
  params : Json
  document : Nat

def Request.number (r : Request) : Nat := (fromJson? r.id : Except String Nat).toOption.getD 0

/-- What the worker holds under a client's document id. -/
structure Slot where
  document : Option Opened := none
  /-- It is being opened: requests for it wait in `held`, in their order. -/
  opening : Bool := false
  held : List Request := []

structure Shared where
  output : Std.Mutex IO.FS.Stream
  render : Lane
  document : Lane
  opening : Lane
  /-- Documents by the client's id: one worker, one render pool and one raster
      budget serve every document of an Emacs session. -/
  documents : Std.Mutex (Std.HashMap Nat Slot)
  store : Std.Mutex Store
  runtime : FilePath
  /-- Small rasters (previews, page thumbnails) kept across sessions. -/
  persistent : FilePath
  engine : String
  threads : Nat
  /-- Serial of the next transition frame. -/
  frames : Std.Mutex Nat
  /-- Bytes of previews written since the last look at their budget. -/
  kept : Std.Mutex Nat

def Shared.send (shared : Shared) (json : Json) : IO Unit :=
  shared.output.atomically do
    let out ← get
    out.putStrLn json.compress
    out.flush

def errorReply (id : Json) (message : String) : Json :=
  if message == "cancelled" then
    Json.mkObj [("id", id), ("error", toJson message), ("cancelled", toJson true)]
  else Json.mkObj [("id", id), ("error", toJson message)]

def Lane.push (lane : Lane) (id : Nat) (priority : Nat) (work : Work) : IO Unit := do
  lane.state.atomically do
    let s ← get
    set { s with queue := { id, priority, seq := s.seq, payload := work } :: s.queue, seq := s.seq + 1 }
  lane.wake.notifyOne

/-- Remove queued jobs with these ids and abort running ones.
    Returns the removed jobs so the caller can acknowledge them. -/
def Lane.cancel (lane : Lane) (ids : List Nat) : IO (List (Scheduler.Job Work)) := do
  let (removed, running) ← lane.state.atomically do
    let s ← get
    let (removed, kept) := Scheduler.cancel ids s.queue
    set { s with queue := kept }
    return (removed, s.running)
  for job in running do
    if ids.contains job.id then job.payload.cookie.abort
  return removed

/-- What a lane's thread does next. -/
inductive Lane.Next where
  | stop
  | job (job : Scheduler.Job Work)
  /-- Give back this thread's freed memory: reading has rested RESTS times. -/
  | rest (rests : Nat)

/-- Serve LANE's jobs until it stops; RESTED, the rests this thread has
    answered. -/
partial def Lane.serve (lane : Lane) (shared : Shared) (rested : Nat := 0) : IO Unit := do
  let next : Lane.Next ← lane.state.atomicallyOnce lane.wake
    (do let s ← get; return s.stops || s.queue.any s.ready || s.rests != rested)
    (do
      let s ← get
      if s.stops then return .stop
      match Scheduler.popReady s.ready s.queue with
      | none => return .rest s.rests
      | some (job, rest) =>
        set { s with queue := rest, running := job :: s.running }
        return .job job)
  match next with
  | .stop => return ()
  | .rest rests =>
    Native.collectThread
    lane.serve shared rests
  | .job job =>
    let reply ← try
        pure <| Json.mkObj [("id", job.payload.idJson), ("result", ← job.payload.action)]
      catch e => pure (errorReply job.payload.idJson e.toString)
    -- The jobs that waited for this one's document are taken by this thread, if no
    -- other is faster: nobody has to be woken.
    lane.state.atomically (modify fun s => { s with running := s.running.filter (·.seq != job.seq) })
    shared.send reply
    try job.payload.after catch _ => pure ()
    lane.serve shared rested

/-- Have LANE's threads end; DRAIN, only after what is queued. -/
def Lane.stop (lane : Lane) (drain : Bool := false) : IO Unit := do
  lane.state.atomically (modify fun s => { s with stopping := true, draining := drain })
  lane.wake.notifyAll

/-- Have each of LANE's threads give back its freed memory once idle. -/
def Lane.rest (lane : Lane) : IO Unit := do
  lane.state.atomically (modify fun s => { s with rests := s.rests + 1 })
  lane.wake.notifyAll

/-! ## Requests -/

/-- What decides, beside its bytes, how a document is read: the ending of its name
    or, without one, all of MAGIC (a MIME type). -/
def documentKind (magic : String) : String :=
  match (FilePath.mk magic).extension with
  | some ending => ending.toLower
  | none => magic

/-- Open the document PARAMS name. With SIZES, a directory, its pages' measurements
    are kept there by content address and read back the next time: measuring
    5,019 pages took 225 ms.  The directory it is in takes the copy a large document
    is read from.  Neither for a confidential document. -/
def openFile (params : Json) (sizes : Option FilePath := none) (runtime : FilePath := "") :
    IO (Opened × Json) := do
  let path ← stringField params "path"
  let password := (params.getObjValAs? String "password").toOption.getD ""
  let confidential := !password.isEmpty || (params.getObjValAs? Bool "confidential").toOption.getD false
  let sizes := if confidential then none else sizes
  let info ← (FilePath.mk path).metadata
  if info.byteSize > 2147483648 then throw <| IO.userError "Document exceeds the 2 GiB input limit"
  let started ← IO.monoNanosNow
  -- A large document goes into its copy a piece at a time, hashed on the way.
  let spool ← Native.spool path (((sizes.bind (·.parent)).map (·.toString)).getD "")
  let spooled := spool.length > 0
  let bytes ← if spooled then pure ByteArray.empty else IO.FS.readBinFile path
  let length := if spooled then spool.length else bytes.size
  let read ← IO.monoNanosNow
  -- Hash on another thread while MuPDF parses the same immutable bytes.
  let hashing ← if spooled then pure (.pure (.ok spool.hash)) else IO.asTask (Native.sha256 bytes) .dedicated
  let magic := (params.getObjValAs? String "magic").toOption.getD path
  -- Reflowable documents (EPUB, FB2) laid out as asked: page size, text size, stylesheet.
  let reflow := (params.getObjVal? "reflow").toOption
  let number (key : String) (default : Float) :=
    ((reflow.getD .null).getObjValAs? Float key).toOption.getD default
  let css := ((reflow.getD .null).getObjValAs? String "css").toOption.getD ""
  -- The pages are measured, or their measurements read, once the hash is known.
  let doc ← Native.openDocumentDeferred bytes magic password (number "width" 450) (number "height" 600)
    (number "em" 11) css spool
  let parsed ← IO.monoNanosNow
  let hash ← IO.ofExcept (← IO.wait hashing)
  -- A reflowed document's pages are its layout: rasters and positions belong to
  -- the layout as much as to the bytes.
  let hash ← match reflow with
    | some r => if ← Native.reflowable doc then Native.sha256 (hash ++ r.compress).toUTF8 else pure hash
    | none => pure hash
  let hashed ← IO.monoNanosNow
  let cache ← match sizes with
    | some dir => try
        IO.FS.createDirAll dir
        let key ← Native.sha256 s!"bounds {← Native.version} {hash} {documentKind magic}".toUTF8
        pure (dir / (key ++ ".bounds")).toString
      catch _ => pure ""
    | none => pure ""
  let measured ← Native.finishBounds doc cache
  let sizes ← Native.pageSizes doc
  let finished ← IO.monoNanosNow
  let display := (← Native.displayPreferences doc).splitOn " "
  let ms (a b : Nat) : Float := (b - a).toFloat / 1e6
  let pages := sizes.map fun (w, h) => Json.mkObj [("width", toJson w), ("height", toJson h)]
  let place := if confidential then some (runtime / "attachments") else none
  return ({ doc, hash, sizes, kind := documentKind magic, confidential := place }, Json.mkObj [("hash", toJson hash), ("pages", toJson pages),
    -- Signed signature fields: every edit rewrites the file and invalidates them.
    ("signed", toJson (← Native.signedCount doc).toNat),
    -- Pages that are a layout (EPUB, FB2): text size and page size change them.
    ("reflowable", toJson (← Native.reflowable doc)),
    -- How the document asks to be shown: two-page layouts, an outline sidebar,
    -- and whether it is read from right to left (R2L).
    ("page_layout", toJson (display[0]?.getD "")), ("page_mode", toJson (display[1]?.getD "")),
    ("reading_direction", toJson (display[2]?.getD "")),
    ("bytes", toJson length), ("ms", toJson (ms started finished)),
    ("read_ms", toJson (ms started read)), ("parse_ms", toJson (ms read parsed)),
    ("hash_wait_ms", toJson (ms parsed hashed)), ("bounds_ms", toJson (ms hashed finished)),
    ("bounds_cached", toJson (!measured))])

def parseColor (json : Json) : Except String (UInt8 × UInt8 × UInt8 × UInt8) := do
  let parts : Array Nat ← fromJson? json
  match parts with
  | #[r, g, b, a] =>
    if r < 256 ∧ g < 256 ∧ b < 256 ∧ a < 256 then pure (r.toUInt8, g.toUInt8, b.toUInt8, a.toUInt8)
    else throw "Colour channels must be 0–255"
  | _ => throw "Colours are [r, g, b, a]"

/-- `{"quads": [[x0..y3], ...], "kinds": [k...], "palette": [[r,g,b,a]...], "blend": "multiply"}` -/
def parseOverlay (json : Json) : Except String Native.Overlay := do
  let quads : Array (Array Float) ← json.getObjValAs? _ "quads"
  let kinds : Array Nat ← json.getObjValAs? _ "kinds"
  let palette : Array Json ← json.getObjValAs? _ "palette"
  if quads.size != kinds.size || quads.size > 65536 || palette.size > 16 then
    throw "Overlay quads, kinds and palette are inconsistent or too large"
  let mut floats : FloatArray := .empty
  for q in quads do
    unless q.size == 8 && q.all Float.isFinite do throw "Each overlay quad has eight finite numbers"
    for v in q do floats := floats.push v
  let mut colors : ByteArray := .empty
  for c in palette do
    let (r, g, b, a) ← parseColor c
    colors := colors.push r |>.push g |>.push b |>.push a
  unless kinds.all (· < palette.size) do throw "Overlay kind outside palette"
  let blend := (json.getObjValAs? String "blend").toOption.getD "multiply"
  return { quads := floats, kinds := ⟨kinds.map (·.toUInt8)⟩, palette := colors,
           multiply := blend == "multiply" }

def parseTheme (json : Json) : Except String Native.Theme := do
  match json with
  | .null => pure .none
  | .str "invert" => pure .invertLuminance
  | _ =>
    let fg : Nat ← json.getObjValAs? _ "fg"
    let bg : Nat ← json.getObjValAs? _ "bg"
    if fg < 0x1000000 ∧ bg < 0x1000000 then pure (.tint fg.toUInt32 bg.toUInt32)
    else throw "Theme colours are 0xRRGGBB integers"

def render (shared : Shared) (opened : Opened) (cookie : Native.Cookie) (params : Json) : IO Json := do
  let page ← natField params "page"
  let width ← natField params "width"
  if width == 0 || width > 32768 then throw <| IO.userError "Width must be 1–32768 pixels"
  let some (pageWidth, pageHeight) := opened.sizes[page]?
    | throw <| IO.userError "Page is outside document"
  let total := (pageHeight * width.toFloat / pageWidth).ceil.toUInt64.toNat
  let band := clipBand total ⟨0, total⟩ ⟨← natField params "top", ← natField params "bottom"⟩
  let columns := clipBand width ⟨0, width⟩ ⟨← optionalNat params "left" 0, ← optionalNat params "right" width⟩
  if band.start ≥ band.stop || columns.start ≥ columns.stop ||
      (columns.stop - columns.start) * (band.stop - band.start) > 33554432 then
    throw <| IO.userError "Empty or oversized render region"
  let themeJson := (params.getObjVal? "theme").toOption.getD .null
  let theme ← IO.ofExcept (parseTheme themeJson)
  let overlayJson := (params.getObjVal? "overlay").toOption.getD .null
  let overlay ← match overlayJson with
    | .null => pure {}
    | json => IO.ofExcept (parseOverlay json)
  let spec := Json.arr #[toJson "raster-v3", toJson shared.engine, toJson opened.hash, toJson opened.kind,
    toJson page, toJson width, toJson columns.start, toJson band.start, toJson columns.stop,
    toJson band.stop, themeJson, overlayJson]
  let key ← Native.sha256 spec.compress.toUTF8
  -- Previews and thumbnails are small and asked for on every visit: they are
  -- kept across sessions under their content address. Sharp strips are not.
  let persist := opened.confidential.isNone && (params.getObjValAs? Bool "persist").toOption.getD false
  -- Emacs makes its image faster from TIFF, if it was built with it.
  let tiff := !persist && (params.getObjValAs? String "format").toOption == some "tiff"
  let name := key ++ (if tiff then ".tiff" else ".ppm")
  let path := if persist then shared.persistent / (key.take 2).toString / name else shared.runtime / name
  if persist then IO.FS.createDirAll (shared.persistent / (key.take 2).toString)
  let started ← IO.monoNanosNow
  let hit ← path.pathExists
  let rasterize : IO Native.RenderResult := Native.renderTimed opened.doc cookie page.toUInt32 width.toUInt32
    columns.start.toUInt32 band.start.toUInt32 columns.stop.toUInt32 band.stop.toUInt32 theme overlay
    (file := some path)
  let touch (size : Nat) : IO Unit := do
    let gone ← if persist then pure [] else shared.store.atomically do
      let (next, gone) := (← get).touch name size
      set next
      return gone
    for old in gone do
      try IO.FS.removeFile (shared.runtime / old) catch _ => pure ()
  let kept ← if hit then (try pure (some (← path.metadata).byteSize.toNat) catch _ => pure none) else pure none
  if let some size := kept then touch size
  -- Another thread, or for a kept preview another worker, may have evicted the
  -- file between the look at it and its use here: then it is made again.
  let hit ← if kept.isSome then path.pathExists else pure false
  let timing ← if hit then pure none else do
    let result ← rasterize
    if persist then shared.kept.atomically (modify (· + result.size))
    touch result.size
    pure (some result)
  let elapsed := ((← IO.monoNanosNow) - started).toFloat / 1e6
  let timed : List (String × Json) := match timing with
    | some t => [("raster_ms", toJson t.rasterMs), ("list_ms", toJson t.listMs), ("built", toJson t.built)]
    | none => []
  -- For a terminal, maybe at the far end of a slow line: compressed, and as text.
  let encoded : List (String × Json) ← if (params.getObjValAs? Bool "png").toOption.getD false then
      pure [("png", toJson (← Native.png (← IO.FS.readBinFile path)))]
    else pure []
  return Json.mkObj <| [("path", toJson path.toString), ("key", toJson key),
    ("page", toJson page), ("width", toJson width), ("left", toJson columns.start),
    ("right", toJson columns.stop), ("top", toJson band.start), ("bottom", toJson band.stop),
    ("cached", toJson hit),
    ("pixels", toJson (if hit then 0 else (columns.stop - columns.start) * (band.stop - band.start))),
    ("ms", toJson elapsed)] ++ timed ++ encoded

/-- Refuse a raster this worker did not write. -/
def ownRaster (shared : Shared) (path : String) : IO Unit := do
  let inside := [shared.runtime, shared.persistent].any fun dir => path.startsWith (dir.toString ++ "/")
  unless inside && !(path.splitOn "/").contains ".." do
    throw <| IO.userError "Transitions blend this worker's own rasters only"

/-- Where the next frame of a transition goes, and whether it is for an Emacs
    canvas: then every frame replaces one file (its slot, of eight), which the
    canvas rereads; image specs naming new files would each stay in Emacs's image
    cache.  Of the others only the last few are kept, as each is shown once. -/
def framePath (shared : Shared) (params : Json) : IO (System.FilePath × Bool) := do
  if (params.getObjValAs? String "format").toOption == some "argb" then
    return (shared.runtime / s!"canvas-frame-{(← optionalNat params "slot" 0) % 8}.argb", true)
  let serial ← shared.frames.atomically (modifyGet fun n => (n, n + 1))
  if serial ≥ 4 then
    try IO.FS.removeFile (shared.runtime / s!"frame-{serial - 4}.ppm") catch _ => pure ()
  return (shared.runtime / s!"frame-{serial}.ppm", false)

/-- One frame of a book's leaf turning from the right to the left between two
    spreads, given as the strips drawn of them: `{"old": ["X Y PATH"…], "new": …,
    "width", "height", "spine", "fold": [r, g, b, …], "fold_rows": [old, new],
    "desk": 0xRRGGBB, "progress"}`. -/
def turnFrame (shared : Shared) (params : Json) : IO Json := do
  let strips (name : String) : IO (Array String) := do
    let list : Array String ← IO.ofExcept (params.getObjValAs? _ name)
    if list.size > 256 then throw <| IO.userError "Too many strips in a page turn"
    for strip in list do ownRaster shared (" ".intercalate ((strip.splitOn " ").drop 2))
    return list
  let old ← strips "old"
  let new ← strips "new"
  let fold : Array Nat := (params.getObjValAs? _ "fold").toOption.getD #[]
  let rows : Array Nat := (params.getObjValAs? _ "fold_rows").toOption.getD #[]
  let style := match (params.getObjValAs? String "style").toOption with
    | some "slide" => 2
    | some "fade" => 4
    | _ => 0
  let (path, canvas) ← framePath shared params
  Native.turnFrame old new path.toString (← natField params "width").toUInt32 (← natField params "height").toUInt32
    (← natField params "spine").toUInt32 ⟨fold.map (·.toUInt8)⟩ (rows[0]?.getD 0).toUInt32 (rows[1]?.getD 0).toUInt32
    (← natField params "desk").toUInt32 ((params.getObjValAs? Float "progress").toOption.getD 0) (style + if canvas then 1 else 0)
  return Json.mkObj [("path", toJson path.toString)]

/-- One frame of a Dissolve, Glitter, Fade or Fly transition between two of this
    worker's rasters, written to its runtime directory. -/
def transitionFrame (shared : Shared) (params : Json) : IO Json := do
  let old ← stringField params "old"
  let new ← stringField params "new"
  for path in [old, new] do ownRaster shared path
  let progress := (params.getObjValAs? Float "progress").toOption.getD 0
  -- /Di is degrees, or the name None (Fly: scaling only).
  let undirected := (params.getObjValAs? String "direction").toOption == some "None"
  let direction := if undirected then 0 else ((params.getObjValAs? Float "direction").toOption.getD 0).toUInt32.toNat
  let fly : Nat := (if (params.getObjValAs? String "motion").toOption == some "O" then 1 else 0) +
    (if undirected then 2 else 0) + (if (params.getObjValAs? Bool "opaque").toOption == some true then 4 else 0)
  let scale := (params.getObjValAs? Float "scale").toOption.getD 1.0
  let (path, canvas) ← framePath shared params
  Native.transitionFrame old new path.toString (← stringField params "style") progress (direction % 360).toUInt32
    scale (fly + if canvas then 8 else 0).toUInt8
  return Json.mkObj [("path", toJson path.toString)]

/-- A file name from an untrusted document: no directories, no control characters. -/
def safeFileName (name : String) : String :=
  let base := (name.splitOn "/").getLast!.splitOn "\\" |>.getLast!
  let clean := String.ofList (base.toList.filter fun c => c.toNat ≥ 32 && c != ':')
  if clean.isEmpty || clean == "." || clean == ".." then "attachment.bin"
  else if clean.utf8ByteSize ≤ 200 then clean
  else
    -- File systems take 255 bytes.  The ending says which program opens it.
    let ending := match (FilePath.mk clean).extension with
      | some e => if e.utf8ByteSize ≤ 20 then "." ++ e else ""
      | none => ""
    let rec cut : List Char → Nat → List Char
      | c :: rest, left => if c.utf8Size ≤ left then c :: cut rest (left - c.utf8Size) else []
      | [], _ => []
    String.ofList (cut clean.toList (200 - ending.utf8ByteSize)) ++ ending

/-- Where in DIR an attachment NAME with BYTES of HASH is or goes: a copy that
    its reader has changed since stays, and the next is put beside it. -/
def attachmentPlace (dir : FilePath) (name hash : String) : IO (FilePath × Bool) := do
  for n in [1:100] do
    let path := if n == 1 then dir / name else dir / toString n / name
    unless ← path.pathExists do return (path, false)
    if (← try Native.sha256 (← IO.FS.readBinFile path) catch _ => pure "") == hash then return (path, true)
  throw <| IO.userError s!"Too many changed copies of this attachment in {dir}"

def documentRequest (opened : Opened) (cookie : Native.Cookie) (method : String) (params : Json) : IO Json := do
  match method with
  | "navigation" =>
    let entries := (← Native.outline opened.doc).map fun entry =>
      { entry with page := Navigation.checkedPage opened.sizes.size entry.page }
    return Json.mkObj [("hash", toJson opened.hash), ("outline", toJson entries),
      ("labels", toJson (← Native.pageLabels opened.doc))]
  | "select" =>
    let page ← natField params "page"
    if page ≥ opened.sizes.size then throw <| IO.userError "Page is outside document"
    let start ← IO.ofExcept (params.getObjValAs? (Option Point) "start")
    let finish ← IO.ofExcept (params.getObjValAs? (Option Point) "end")
    let mode ← match ← stringField params "mode" with
      | "chars" => pure (0 : UInt32)
      | "words" => pure 1
      | "lines" => pure 2
      | _ => throw <| IO.userError "Unknown selection mode"
    let a := start.getD ⟨0, 0⟩
    let b := finish.getD ⟨0, 0⟩
    let selected ← Native.selectText opened.doc page.toUInt32 a.x a.y b.x b.y
      start.isSome finish.isSome mode
    return Json.mkObj [("hash", toJson opened.hash), ("page", toJson page),
      ("text", toJson selected.text), ("quads", toJson selected.quads)]
  | "search" =>
    let page ← natField params "page"
    let query ← stringField params "query"
    let sensitive ← match params.getObjVal? "case_sensitive" with
      | .error _ => pure false
      | .ok value => IO.ofExcept (fromJson? value : Except String Bool)
    let limit ← optionalNat params "limit" 1000
    if page ≥ opened.sizes.size || query.isEmpty || query.utf8ByteSize > 4096 || query.contains '\x00' ||
        limit == 0 || limit > 4096 then throw <| IO.userError "Invalid search page, query or limit"
    let found ← Native.searchPage opened.doc page.toUInt32 query sensitive limit.toUInt32
    return Json.mkObj [("hash", toJson opened.hash), ("page", toJson page),
      ("query", toJson query), ("hits", toJson found.hits), ("truncated", toJson found.truncated)]
  | "text" =>
    let page ← natField params "page"
    if page ≥ opened.sizes.size then throw <| IO.userError "Page is outside document"
    return Json.mkObj [("page", toJson page), ("text", toJson (← Native.pageText opened.doc page.toUInt32))]
  | "info" =>
    let report ← IO.ofExcept (Json.parse (← Native.info opened.doc))
    return report.setObjVal! "hash" (.str opened.hash)
  | "chars" =>
    let page ← natField params "page"
    if page ≥ opened.sizes.size then throw <| IO.userError "Page is outside document"
    let chars ← IO.ofExcept (Json.parse (← Native.pageChars opened.doc page.toUInt32))
    return (chars.setObjVal! "page" (toJson page)).setObjVal! "hash" (.str opened.hash)
  | "page-info" =>
    let page ← natField params "page"
    if page ≥ opened.sizes.size then throw <| IO.userError "Page is outside document"
    IO.ofExcept (Json.parse (← Native.pageInfo opened.doc page.toUInt32))
  | "page-reflow" =>
    let page ← natField params "page"
    if page ≥ opened.sizes.size then throw <| IO.userError "Page is outside document"
    let flag (name : String) (bit : UInt8) := if (params.getObjValAs? Bool name).toOption.getD false then bit else 0
    return .str (← Native.pageReflowWith opened.doc cookie page.toUInt32 (flag "images" 1 ||| flag "invert" 2))
  | "content-box" =>
    let page ← natField params "page"
    if page ≥ opened.sizes.size then throw <| IO.userError "Page is outside document"
    IO.ofExcept (Json.parse (← Native.contentBoxWith opened.doc cookie page.toUInt32))
  | "signatures" => IO.ofExcept (Json.parse (← Native.signatures opened.doc))
  | "form-fields" => IO.ofExcept (Json.parse (← Native.formFields opened.doc))
  | "annotations" =>
    let page ← natField params "page"
    if page ≥ opened.sizes.size then throw <| IO.userError "Page is outside document"
    return .mkObj [("hash", toJson opened.hash), ("page", Vellumory.toJson page),
      ("annotations", ← IO.ofExcept (Json.parse (← Native.annotations opened.doc page.toUInt32)))]
  | "attachment" =>
    let bytes ← Native.attachment opened.doc (← natField params "index").toUInt32
    let hash ← Native.sha256 bytes
    let name := safeFileName ((params.getObjValAs? String "filename").toOption.getD "")
    let dir ← match opened.confidential with
      | some place => pure (place / hash)
      | none => pure ((← xdgDirectory "XDG_CACHE_HOME" ".cache") / "vellumory" / "attachments" / hash)
    let (path, there) ← attachmentPlace dir name hash
    if there then cacheUsed path
    else
      privateDirectory dir
      privateDirectory (path.parent.getD dir)
      atomicWrite path bytes
      if opened.confidential.isNone then
        try trimCache (dir.parent.getD dir) path catch _ => pure ()
    return Json.mkObj [("path", toJson path.toString), ("hash", toJson hash), ("bytes", toJson bytes.size)]
  | "links" =>
    let page ← natField params "page"
    if page ≥ opened.sizes.size then throw <| IO.userError "Page is outside document"
    return Json.mkObj [("hash", toJson opened.hash), ("page", toJson page),
      ("links", toJson (← Native.pageLinks opened.doc page.toUInt32))]
  | _ => throw <| IO.userError s!"Unknown method: {method}"

def documentMethods : List String := ["navigation", "select", "chars", "search", "text", "links", "info", "page-info", "page-reflow", "content-box", "annotations", "signatures", "form-fields",
  "attachment"]

def Shared.new (runtime persistent : FilePath) (threads budgetBytes : Nat) : IO Shared := return {
  output := ← Std.Mutex.new (← IO.getStdout), render := ← Lane.new, document := ← Lane.new,
  opening := ← Lane.new, documents := ← Std.Mutex.new {},
  store := ← Std.Mutex.new { budget := budgetBytes }, runtime, persistent, engine := ← Native.version, threads,
  frames := ← Std.Mutex.new 0, kept := ← Std.Mutex.new 0 }

mutual

/-- Do or queue REQUEST, whose document is not being opened by another. -/
partial def Shared.dispatch (shared : Shared) (request : Request) : IO Unit := do
  let { id, method, params, document } := request
  try
    match method with
    | "open" =>
      let action := do
        let (next, info) ← openFile params (sizes := some (shared.persistent / "sizes")) (runtime := shared.runtime)
        shared.documents.atomically (modify (·.alter document fun slot =>
          some { slot.getD {} with document := some next }))
        return info
      shared.opening.push request.number 0 {
        idJson := id, cookie := ← Native.Cookie.new, action, after := shared.opened document }
    | "close" =>
      -- Queued jobs hold the document they were queued for; it is freed after them.
      let remaining ← shared.documents.atomically do
        modify (·.alter document fun
          -- Requests may still wait here behind this one.
          | some slot => if slot.opening then some { slot with document := none } else none
          | none => none)
        return (← get).fold (fun n _ slot => if slot.document.isSome then n + 1 else n) 0
      unless id.isNull do
        shared.send <| Json.mkObj [("id", id), ("result", Json.mkObj [("documents", toJson remaining)])]
    | _ =>
      let some doc := (← shared.documents.atomically get).get? document >>= (·.document)
        | throw <| IO.userError "The document is not open in the worker: reload it"
      let cookie ← Native.Cookie.new
      let priority ← optionalNat params "priority" 0
      if method == "render" then
        shared.render.push request.number priority { idJson := id, cookie, action := Worker.render shared doc cookie params }
      else if documentMethods.contains method then
        shared.document.push request.number priority {
          idJson := id, cookie, action := documentRequest doc cookie method params, document := some document }
      else throw <| IO.userError s!"Unknown method: {method}"
  catch e => shared.send (errorReply id e.toString)

/-- DOCUMENT has been opened, or could not be: do what was asked of it
    meanwhile, in the order it came, up to the next `open`. -/
partial def Shared.opened (shared : Shared) (document : Nat) : IO Unit := do
  let next ← shared.documents.atomically do
    let slot := (← get).getD document {}
    match slot.held with
    | request :: held =>
      modify (·.insert document { slot with held })
      return some request
    | [] =>
      modify fun slots => if slot.document.isSome then slots.insert document { slot with opening := false }
        else slots.erase document
      return none
  if let some request := next then
    shared.dispatch request
    unless request.method == "open" do shared.opened document

end

/-- Take a REQUEST for a document from the client: it waits while its document
    is being opened. Other documents' requests go on. -/
def Shared.accept (shared : Shared) (request : Request) : IO Unit := do
  let waits ← shared.documents.atomically do
    let slot := (← get).getD request.document {}
    if slot.opening then
      modify (·.insert request.document { slot with held := slot.held ++ [request] })
      return true
    if request.method == "open" then modify (·.insert request.document { slot with opening := true })
    return false
  unless waits do shared.dispatch request

/-- Take the requests with these IDS from those waiting for their document. -/
def Shared.cancelHeld (shared : Shared) (ids : List Nat) : IO (List Request) :=
  shared.documents.atomically do
    let mut removed := []
    for (document, slot) in (← get).toList do
      let (gone, held) := slot.held.partition fun r => ids.contains r.number && r.method != "open" && r.method != "close"
      unless gone.isEmpty do
        removed := removed ++ gone
        modify (·.insert document { slot with held })
    return removed

/-- Asynchronous RPC worker. Each line has an id, method and params; each
    reply carries the same id and either result or error, possibly out of
    order. Renders run on a pool of dedicated threads; other document work on
    a few more, for each document one after the other; documents are opened
    on two threads of their own, so that a slow one keeps no other waiting.
    `close`, `hello` and `cancel` are handled immediately on the reading
    thread. Requests name their document (`doc`, default 0): one worker
    serves every document of a session. -/
def serve : IO UInt32 := do
  let cores ← Native.cores
  let threads := match (← IO.getEnv "VELLUMORY_RENDER_THREADS").bind String.toNat? with
    | some n => max 1 (min 16 n)
    | none => max 2 (min 6 (cores.toNat - 2))
  -- Enough for the screens Emacs keeps around the view, even on HiDPI.
  let budget := ((← IO.getEnv "VELLUMORY_RUNTIME_BUDGET_MB").bind String.toNat?).getD 128
  let runtime ← runtimeDirectory
  -- At most a quarter of what the filesystem (a tmpfs, in memory) has free.
  let free := (← Native.freeBytes runtime.toString).toNat
  let bytes := if free == 0 then budget * 1048576 else min (budget * 1048576) (max 16777216 (free / 4))
  -- Content-addressed and valid forever: only the budget limits it.
  -- Without a writable cache (a build sandbox, a read-only home) previews only
  -- last the session: a cache must never keep the worker from starting.
  let wanted := (← xdgDirectory "XDG_CACHE_HOME" ".cache") / "vellumory" / "rasters"
  let persistent ← try privateDirectory wanted; pure wanted catch _ => pure (runtime / "kept")
  try discard <| forgetOlderCaches persistent ((← xdgDirectory "XDG_CACHE_HOME" ".cache") / "vellumory" / "attachments")
  catch _ => pure ()
  try trimPersistent persistent (← persistentBudget) catch _ => pure ()
  let shared ← Shared.new runtime persistent threads bytes
  let cores := cores.toNat
  let mut tasks := #[]
  for _ in [0:threads] do
    tasks := tasks.push (← IO.asTask (shared.render.serve shared) .dedicated)
  for _ in [0:3] do
    tasks := tasks.push (← IO.asTask (shared.document.serve shared) .dedicated)
  let mut openers := #[]
  for _ in [0:2] do
    openers := openers.push (← IO.asTask (shared.opening.serve shared) .dedicated)
  let input ← IO.getStdin
  repeat
    let line ← input.getLine
    if line.isEmpty then break
    let parsed := if line.utf8ByteSize > 16777216 then
      Except.error "Request exceeds 16 MiB" else Json.parse line
    -- Keep correlation outside the exception handler: mutable values assigned
    -- inside Lean's try block are rolled back when that block throws.
    let id := (parsed.toOption.bind fun request => (request.getObjVal? "id").toOption).getD Json.null
    try
      let request ← IO.ofExcept parsed
      let method ← stringField request "method"
      let params := (request.getObjVal? "params").toOption.getD (Json.mkObj [])
      let numeric := (fromJson? id : Except String Nat).toOption.getD 0
      match method with
      | "hello" =>
        shared.send <| Json.mkObj [("id", id), ("result", Json.mkObj [("protocol", toJson (3 : Nat)),
          ("mupdf", toJson shared.engine), ("threads", toJson threads), ("cores", toJson cores),
          ("runtime", toJson shared.runtime.toString),
          -- The programs it runs: absolute in the Nix package and for those in the
          -- prebuilt archives, names when on PATH, or nowhere.
          ("tools", Json.mkObj [("qpdf", toJson ((← Shell.locate? Tools.qpdf).getD "qpdf")),
            ("verapdf", toJson ((← Shell.locate? Tools.verapdf).getD "verapdf")),
            ("ocrmypdf", toJson ((← Shell.locate? Tools.ocrmypdf).getD "ocrmypdf"))])])]
      | "transition-frame" | "turn-frame" =>
        let priority ← optionalNat params "priority" 0
        let cookie ← Native.Cookie.new
        let frame := if method == "turn-frame" then turnFrame else transitionFrame
        shared.render.push numeric priority { idJson := id, cookie, action := frame shared params }
      | "rest" =>
        -- Reading rests: what the C library kept of freed memory goes back.
        -- Deeply, after a longer pause, the documents' caches go first.
        let keep := (params.getObjValAs? (List String) "keep").toOption.getD []
        unless keep.isEmpty do shared.store.atomically <| modify (·.keep keep)
        if (params.getObjValAs? Bool "deep").toOption.getD false then
          for (_, slot) in ← shared.documents.atomically get do
            if let some document := slot.document then Native.forgetCaches document.doc
        shared.render.rest
        shared.document.rest
        shared.opening.rest
        -- A session of days keeps its previews within their budget, too.
        let written ← shared.kept.atomically (modifyGet fun n => (n, if n ≥ 16777216 then 0 else n))
        if written ≥ 16777216 then
          let _ ← IO.asTask (try trimPersistent shared.persistent (← persistentBudget) catch _ => pure ())
        let trimmed ← Native.trimMemory
        unless id.isNull do
          shared.send <| Json.mkObj [("id", id), ("result", Json.mkObj [("trimmed", toJson trimmed)])]
      | "cancel" =>
        let ids : List Nat ← IO.ofExcept (params.getObjValAs? (List Nat) "ids")
        let held ← shared.cancelHeld ids
        let queued := (← shared.render.cancel ids) ++ (← shared.document.cancel ids)
        let removed := held.map (·.id) ++ queued.map (·.payload.idJson)
        for id in removed do shared.send (errorReply id "cancelled")
        unless id.isNull do
          shared.send <| Json.mkObj [("id", id), ("result", Json.mkObj [("dequeued", toJson removed.length)])]
      | _ => shared.accept { id, method, params, document := ← optionalNat params "doc" 0 }
    catch e => shared.send (errorReply id e.toString)
  -- What was asked to be opened is still answered.
  shared.opening.stop (drain := true)
  for task in openers do
    let _ ← IO.wait task
  shared.render.stop
  shared.document.stop
  for task in tasks do
    let _ ← IO.wait task
  try IO.FS.removeDirAll shared.runtime catch _ => pure ()
  return 0

end Vellumory.Worker
