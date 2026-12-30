;;; vellumory.el --- Incremental native document reader -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Wolfhard Prell

;; Author: Wolfhard Prell <mail@wolfhard.net>
;; URL: https://github.com/cypl0x/vellumory
;; Package-Requires: ((emacs "29.1"))
;; Version: 0.1.9
;; Keywords: multimedia, files, tools

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;; A continuous-scrolling PDF (and XPS/EPUB/CBZ/FB2) reader built on Emacs'
;; own display engine and an asynchronous Lean/MuPDF worker.
;;
;; Pages are laid out as lines of image tiles.  Only tiles intersecting a
;; window are rasterized at full device resolution; while the view moves
;; faster than the worker, whole-page previews are sliced into place and
;; "refocused" once motion stops.  Rendering is parallel, prioritized from
;; a reading focus line, cancellable, and never touches the source file.
;;
;; Visit a PDF after `vellumory-install', or use `vellumory-open'.  Press ?
;; for commands.

;;; Code:
;; Primitives of Emacs built with image support (the only kind Vellumory runs in).
(declare-function image-size "image.c" (spec &optional pixels frame))
(declare-function clear-image-cache "image.c" (&optional filter animation-cache))
(declare-function vellumory--open-document "vellumory-convert" (file &optional no-select))
(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'vellumory-install)
(require 'image)
(require 'color)
(require 'bookmark)
(require 'easymenu)
(require 'filenotify)
(require 'vellumory-navigation)
;; Bound to ? below; it must load when the generated autoloads are not.
(autoload 'vellumory-dispatch "vellumory-dispatch" nil t)
(autoload 'vellumory-dispatch-book "vellumory-dispatch" nil t)
(autoload 'vellumory-dispatch-settings "vellumory-dispatch" nil t)
(autoload 'vellumory-reflow "vellumory-reflow" nil t)
(declare-function vellumory-reflow--reloaded "vellumory-reflow" ())
(autoload 'vellumory-terminal "vellumory-terminal")
(autoload 'vellumory-reading-look "vellumory-reading")
(autoload 'vellumory-reading-leave "vellumory-reading")
(autoload 'vellumory-terminal--draws-p "vellumory-terminal")
(declare-function vellumory-terminal--refresh "vellumory-terminal" (&rest _))
(declare-function vellumory-terminal--follow "vellumory-terminal" ())
(defvar vellumory-terminal--buffer)
(declare-function vellumory-terminal-toggle-book-view "vellumory-terminal" ())
(declare-function vellumory-terminal--reloaded "vellumory-terminal" ())
(autoload 'vellumory-features "vellumory-features" nil t)
(require 'vellumory-thumbnails)
(require 'vellumory-search)
(require 'vellumory-select)
(require 'vellumory-edit)
(require 'vellumory-details)
(require 'vellumory-validate)
(require 'vellumory-syntax)
(require 'vellumory-diff)
(require 'vellumory-sync)
(require 'vellumory-metadata)
(require 'vellumory-annotate)
(require 'vellumory-form)
(require 'vellumory-present)
(require 'vellumory-caret)
(require 'vellumory-ecosystem)
(require 'vellumory-follow)
(require 'vellumory-download)

(defun vellumory--bundled-program ()
  "The worker installed next to this library, if any.
Nix installs Lisp under share/emacs/site-lisp/vellumory and the worker in bin;
a source checkout builds it in .lake/build/bin."
  (when-let* ((library (or load-file-name buffer-file-name (locate-library "vellumory"))))
    (let ((directory (file-name-directory library)))
      (cl-find-if #'file-executable-p
                  (list (expand-file-name "../../../../bin/vellumory" directory)
                        (expand-file-name "../.lake/build/bin/vellumory" directory))))))

(defgroup vellumory-reader nil "Reading: rendering, scrolling, positions and appearance."
  :group 'vellumory)

(defcustom vellumory-program (or (vellumory--bundled-program) (vellumory-downloaded-program) "vellumory")
  "Lean worker executable.
By default the one installed beside this library, else the prebuilt one
`vellumory-download-worker' downloaded, else `vellumory' on PATH." :type 'file)
(defcustom vellumory-strip-height 768
  "Raster strip height in logical pixels.
Each strip is a line of images; redisplay costs about 1 ms per line in view,
so tall strips scroll cheaply, while idle prefetch already renders as much
around the view (measured on ISO 32000: 192 px, 2.9 ms mean scroll step and
21–27 ms worst; 768 px, 1.7 ms and under 5 ms, no more pixels rendered)."
  :type 'natnum)
(defcustom vellumory-tile-width 640
  "Tile width in logical pixels when pages are wider than the window." :type 'natnum)
(defcustom vellumory-page-gap 14 "Gap between pages in pixels." :type 'natnum)
(defcustom vellumory-spread nil
  "How pages are placed side by side.
nil shows single pages, `book' the first page alone, then 2–3, 4–5, as a
printed book opens, and `pairs' 1–2, 3–4.  \\[vellumory-cycle-spread] cycles
them."
  :type '(choice (const :tag "Single pages" nil) (const :tag "Book" book) (const :tag "Pairs" pairs)))
(defcustom vellumory-spread-gap 8 "Pixels between the pages of a spread." :type 'natnum)
(defcustom vellumory-single-page nil
  "Non-nil opens documents showing one page (or spread) at a time.
Scrolling then stops at the page's edge, and scrolling on from there turns
the page.  \\[vellumory-toggle-single-page] changes it for one document."
  :type 'boolean)
(defcustom vellumory-open-as-book nil
  "Non-nil opens documents in the book view: an open book, one spread at a time.
\\[vellumory-toggle-book-view] changes it for one document, which is remembered.
Documents that ask for it open that way in any case, unless
`vellumory-follow-document-display' is nil."
  :type 'boolean)
(defcustom vellumory-book-cover t
  "Non-nil shows the first page alone in the book view, as a book's cover.
Then come 2–3, 4–5 and so on.  \\[vellumory-cycle-spread] changes it for one
document, one whose first page is not the cover say."
  :type 'boolean)
(defcustom vellumory-book-spine 14
  "Pixels between the two pages of the book view, shaded as a book's fold is.
0 puts the pages edge to edge."
  :type 'natnum)
(defcustom vellumory-book-margin 8
  "Pixels of the surround kept on each side of the pages of the book view.
0 lets them reach the window's edges."
  :type 'natnum)
(defcustom vellumory-book-adapt t
  "Non-nil shows one page in the book view where two would be much smaller.
That is in a window taller than wide, in which each of two pages would have
less than two thirds of the width of a page alone."
  :type 'boolean)
(defcustom vellumory-follow-document-display t
  "Open documents as they ask to be shown.
That is two pages for a /PageLayout of two columns, the book view for one of
two pages (both unless `vellumory-spread' is set), the first page on the
right for a /Direction of right to left, and the contents sidebar for
/PageMode /UseOutlines." :type 'boolean)
(defcustom vellumory-refine-delay 0.09
  "Seconds without motion before deferred tiles are rendered sharp." :type 'number)
(defcustom vellumory-immediate-budget 14
  "Render sharp tiles immediately, even while moving, below this many milliseconds.
The estimate comes from the worker's measured cost for this document."
  :type 'number)
(defcustom vellumory-jump-wait 0.02
  "Seconds a jump waits for its sharp page before Emacs draws, under Wayland.
nil never waits.  A page whose tiles arrive in time is not drawn empty
first, which costs a refresh of the screen: in fourteen pairs of runs on a
headless sway the sharp page came after 19 ms in place of 26, each time
sooner, and the first change on the screen after 18 in place of 9.  A page
that takes longer is drawn empty first, this much later.  Under X the
sharp page came later with the wait, so a jump never waits there, nor does
it while more input is pending.  Jumps are those
to a page by its number, page turns, links, entries of the contents and
the way back; not the matches of a search, which arrive from the worker."
  :type '(choice (const :tag "Never" nil) number))
(defcustom vellumory-preview-scale 0.25
  "Resolution of whole-page previews relative to sharp tiles." :type 'number)
(defcustom vellumory-prefetch-screens '(1.0 . 0.5)
  "Screens rendered ahead of and behind the direction of motion when idle."
  :type '(cons number number))
(defcustom vellumory-render-ahead-pages 8
  "Pages before and after the one shown to render ahead where pages are slow.
Once nothing in view is missing, documents whose pages take longer than
`vellumory--slow-page' also get the pages rendered that a jump may go to:
these, the targets of links in view, the place to return to, the first and
the last page.  nil renders none of them.  Other documents never need it."
  :type '(choice (const :tag "None" nil) (natnum :tag "Pages each way")))
(defcustom vellumory-retain-screens 1.0
  "Decoded images within this many screens of a window are kept.
More of them take memory, and spare a moment's wait when a key is held to
page back over what was just read."
  :type 'number)
(defcustom vellumory-theme nil
  "Page colours: nil, the original; `tint', the theme's foreground and background;
`invert', inverted luminance (dark pages, hues kept); `auto', inverted while
the Emacs theme is dark and original while it is light.  \\[vellumory-night-mode]
inverts one document's pages."
  :type '(choice (const :tag "Original" nil) (const :tag "Theme colours" tint)
                 (const :tag "Inverted luminance" invert)
                 (const :tag "Inverted with a dark theme" auto)))
(defcustom vellumory-desk-follows-pages t
  "Colour the surround of inverted or theme-coloured pages after them.
Nil always uses the face `vellumory-desk', as pages in their original
colours do.  A customized face is used in any case."
  :type 'boolean)
(defcustom vellumory-smooth-scroll t "Animate screen-wise scrolling." :type 'boolean)
(defcustom vellumory-smooth-scroll-duration 0.11 "Seconds per animated scroll." :type 'number)
(defcustom vellumory-header-line t "Show document status in the header line." :type 'boolean)
(defcustom vellumory-watch-file t "Reload changed documents after a brief quiet period." :type 'boolean)
(defcustom vellumory-wheel-step nil
  "Pixels a notch of the mouse wheel scrolls, or nil for GTK's distance.
That is the window's height to the power 2/3, about 96 pixels in a window
900 pixels high.  Fast notches scroll as far each; trackpads scroll exactly."
  :type '(choice (const :tag "As GTK" nil) (natnum :tag "Pixels")))
(defcustom vellumory-deep-rest-delay 30
  "Seconds without reading after which the worker drops its caches, or nil.
Display lists, recent pages' text and decoded images make the next render
fast; after a pause this long they are made again when needed.  A scanned
document of 10 pages kept 142 MB in the worker, 58 MB without them."
  :type '(choice (const :tag "Keep them while documents are open" nil) (number :tag "Seconds")))
(defcustom vellumory-reflow-narrow-width nil
  "Show documents reflowed in windows narrower than this many columns.
nil never does; with a number, a window too narrow for the pages shows the
document as `vellumory-reflow' does, and the pages again once it is wider."
  :type '(choice (const :tag "Never" nil) (natnum :tag "Columns")))
(defcustom vellumory-state-directory
  (expand-file-name "vellumory" (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "Directory for exact reading positions." :type 'directory)
(defcustom vellumory-cache-directory
  (expand-file-name "vellumory" (or (getenv "XDG_CACHE_HOME") "~/.cache"))
  "Content-addressed cache for remote and in-memory documents." :type 'directory)

(defface vellumory-paper '((t :background "white")) "Unrendered page area.")
(defface vellumory-desk '((((background dark)) :background "#2b2b2b")
                          (t :background "#d9d9d9"))
  "Background between pages.")

(defcustom vellumory-gc-threshold (* 64 1024 1024)
  "`gc-cons-threshold' while laying out pages; garbage is collected when idle."
  :type 'natnum)

(defmacro vellumory--deferring-gc (&rest body)
  "Run BODY without collecting garbage in the middle of it.
Restoring the threshold re-applies what BODY allocated (alloc.c
`bump_consing_until_gc'), so this never reduces how often Emacs
collects; it merges several collections during one large burst, such as
laying out thousands of strips, into one afterwards."
  (declare (indent 0) (debug t))
  `(let ((gc-cons-threshold (max gc-cons-threshold vellumory-gc-threshold))) ,@body))

(defun vellumory--call-deferring-gc (fn)
  "Call FN as `vellumory--deferring-gc' would run its body."
  (vellumory--deferring-gc (funcall fn)))

(defcustom vellumory-gc-idle-delay 5
  "Seconds reading rests before the garbage it left is collected.
Moves of the view keep collection out of their redisplay until then, up to
`vellumory-gc-threshold'; moves that follow each other sooner run free of
it.  nil lets Emacs collect as usual.
Left to `gcmh-mode' when that is on (Doom)."
  :type '(choice (const :tag "As usual" nil) number))

(defvar vellumory--gc-saved nil
  "`gc-cons-threshold' before reading deferred collection, until it rests.")

(defvar vellumory--gc-activity 0.0 "When reading last moved a view or ran a command.")

(defvar vellumory--animation-timers '(vellumory--animation)
  "Buffer-local variables holding a timer while frames are being drawn.")

(defun vellumory--defer-gc ()
  "Keep garbage collection out of this move of the view and its redisplay.
A collection takes about 15 ms in an Emacs reading one paper; between a
step and its redisplay it makes that frame late (the screen benchmark's
17-20 ms steps, each with a collection).  Restoring the threshold at once
would collect right there (alloc.c `bump_consing_until_gc'), so collect
once reading rests, as `gcmh-mode' does; it, or Emacs's incremental
collector, is left to it.  Resting is measured from the last move, not by
an idle timer: moves made while Emacs is idle (animation frames, reloads,
Lisp run by emacsclient) would have one fire within them."
  (setq vellumory--gc-activity (float-time))
  (cond ((null vellumory-gc-idle-delay))
        ;; Due after this move now: a timer that finds reading not at rest
        ;; still costs a frame, and delays a step it falls beside.
        (vellumory--gc-saved (vellumory--collect-later vellumory-gc-idle-delay))
        ((not (or (bound-and-true-p gcmh-mode) (fboundp 'igc-info)
                  (>= gc-cons-threshold vellumory-gc-threshold)))
         (setq vellumory--gc-saved gc-cons-threshold
               gc-cons-threshold vellumory-gc-threshold)
         (vellumory--collect-later vellumory-gc-idle-delay))))

(defvar vellumory--gc-timer nil "The timer that collects deferred garbage, or nil.")

(defun vellumory--collect-later (seconds)
  "Have `vellumory--collect-deferred' run in SECONDS, and not before."
  (when (timerp vellumory--gc-timer) (cancel-timer vellumory--gc-timer))
  (setq vellumory--gc-timer (run-with-timer seconds nil #'vellumory--collect-deferred)))

(defun vellumory--animating-p ()
  "Whether some buffer is drawing a scroll or transition's frames."
  (seq-some (lambda (buffer)
              (seq-some (lambda (variable)
                          (and (boundp variable) (timerp (buffer-local-value variable buffer))))
                        vellumory--animation-timers))
            (buffer-list)))

(defun vellumory--collect-deferred ()
  "Collect the garbage reading deferred, once it rests and draws no frames."
  (let ((rest (- (float-time) vellumory--gc-activity)))
    (cond ((null vellumory--gc-saved))
          ((or (< rest vellumory-gc-idle-delay) (vellumory--animating-p) (input-pending-p))
           (vellumory--collect-later (max 0.05 (- vellumory-gc-idle-delay rest))))
          (t
           ;; Unless something else has set it since.
           (when (eql gc-cons-threshold vellumory-gc-threshold)
             (setq gc-cons-threshold vellumory--gc-saved))
           (setq vellumory--gc-saved nil)
           ;; Now, when half of the usual allotment is spent: the next step
           ;; then rarely brings Emacs to its own collection.
           (garbage-collect-maybe 2)))))

(cl-defstruct (vellumory--row (:constructor vellumory--row-create))
  page top bottom position offset gap tiles)
(cl-defstruct (vellumory--tile (:constructor vellumory--tile-create))
  row page left right position (quality 0) image signature job
  failed) ; the signature a render failed for: not asked for again

(defvar-local vellumory--file nil "Local file the worker reads.")
(defvar-local vellumory--process nil)
(defvar-local vellumory--threads 2)
(defvar-local vellumory--pages nil)
(defvar-local vellumory--hash nil)
(defvar-local vellumory--rows [])
(defvar-local vellumory--page-rows [] "Index of each page's first row.")
(defvar-local vellumory--spread nil "Spread layout here: nil, `book' or `pairs'.")
(defvar-local vellumory--content-fit nil
  "The content's horizontal extent (X0 . X1) in points, once fitted.
`vellumory-fit-content-width' sets it; the content is kept at the window's
left edge as the layout changes.")
(defvar-local vellumory--spread-of [] "Each page's spread: the pages shown with it, in order.")
(defvar-local vellumory--single nil "Non-nil shows one page, or spread, at a time.")
(defvar-local vellumory--gap nil "Pixels between spreads in this layout; nil is `vellumory-page-gap'.")
(defvar-local vellumory--book-view nil
  "What the book view fits to the window: `page', the whole spread, or `width'.
Nil outside the book view.")
(defvar-local vellumory--book-before nil "(SPREAD SINGLE ZOOM) to return to from the book view.")
(defvar-local vellumory--view-chosen nil
  "Non-nil if the book view was entered or left for this document by hand.")
(defvar-local vellumory--rtl nil "Non-nil if this document's pages go from right to left.")
(defvar-local vellumory--direction-chosen nil "Non-nil if `vellumory--rtl' was set by hand.")
(defvar-local vellumory--columns nil "The number of pages side by side in this layout.")
(defvar-local vellumory--typical-ratio nil
  "(PAGES . RATIO): the height by width nine of ten pages stay within.")
(defvar-local vellumory--usual-height nil
  "(BODY . PASSING): heights in pixels before `vellumory--passing-height' grew.")
(defvar-local vellumory--visible nil "Visible tiles, highest priority first.")
(defvar-local vellumory--visible-and-near nil "Tiles allowed to hold images.")
(defvar-local vellumory--inflight nil "Request id → job plist.")
(defvar-local vellumory--generation 0)
(defvar-local vellumory--zoom 1.0)
(defvar-local vellumory--width 0 "Layout width in logical pixels.")
(defvar-local vellumory--scale 1.0 "Device pixels per logical pixel.")
(defvar-local vellumory--margin 0)
(defvar-local vellumory--previews nil "Page → plist (:path :width :images).")
(defvar-local vellumory--cost 4.0 "Estimated milliseconds per megapixel.")
(defvar-local vellumory--page-ms nil "Estimated milliseconds to interpret and draw a page, or nil.")
(defvar-local vellumory--rendered nil
  "Tile → signature of the raster the worker has made of it, shown or not.")
(defvar-local vellumory--last-motion 0.0)
(defvar-local vellumory--direction 1)
(defvar-local vellumory--geometry nil)
(defvar-local vellumory--live-images 0)
(defvar-local vellumory--timer nil)
(defvar-local vellumory--idle-timer nil "Refreshes the buffer once whenever Emacs came to rest.")
(defvar-local vellumory--refine-timer nil)
(defvar-local vellumory--state-saved nil "The state last written: position, colours and view.")
(defvar-local vellumory--animation nil)
(defvar-local vellumory--animation-target nil
  "Window and offset, a cons, that the latest animated scroll leads to.")
(defvar pixel-scroll-precision-mode)
(defvar-local vellumory--watch nil)
(defvar-local vellumory--read-stamp nil
  "What the file was when the document was last asked for.
See `vellumory--file-stamp'.")
(defvar-local vellumory--reload-timer nil)
(defvar-local vellumory--watch-timer nil "Waits for the file's directory to come back.")

(defvar-local vellumory--unsaved nil
  "Non-nil while the buffer stands for something not yet saved.
That is the edited list of a virtual document: the page layout itself is
never a change to save.")
(defvar-local vellumory--status "Opening…")
(defvar-local vellumory--pending-position nil)
(defvar-local vellumory--last-position nil)
(defvar-local vellumory--window-positions nil
  "Where each window showed the document at the last refresh.
Elements are (WINDOW POSITION . SIZE), SIZE being the window's body size
then.  An element is kept while its window shows something else, as
`window-prev-buffers' keeps a text buffer's start.")
(defvar-local vellumory--placed nil
  "Windows newly showing the document placed by `vellumory--window-shown'.
They are kept until a redisplay.")
(defvar-local vellumory--rendered-pixels 0)
(defvar-local vellumory--wheel-remainder 0.0)
(defconst vellumory--wheel-pause 0.2
  "Seconds without the wheel after which it may turn a page.")
(defvar-local vellumory--wheeled 0.0 "When the wheel last moved here.")
(defvar-local vellumory--turned 0.0 "When scrolling last turned a page, with one page at a time.")
(defvar-local vellumory--push 0.0
  "Pixels a trackpad's push has gone on at a page's edge; nil once it is spent.
A push is spent when it moved the view or turned the page.")
(defconst vellumory--push-pixels 12
  "Pixels a trackpad's push takes to turn the page: a resting finger's do not.")
(defvar-local vellumory--source-file nil "File the buffer visits, if any.")
(defvar-local vellumory--private-directory nil
  "Directory of this document's decrypted or uncompressed copy, or nil.
It is this document's alone and goes with it.")
(put 'vellumory--private-directory 'permanent-local t)
(defvar vellumory--opening-confidentially nil
  "Non-nil while a document from inside a confidential one is opened.")
(defvar-local vellumory--from-confidential nil
  "Non-nil if this document came out of a confidential one.")

(defvar vellumory-page-change-functions nil
  "Abnormal hook run with the new zero-based page when the viewport's page changes.")
(defvar-local vellumory--current-page nil)

;;;; Worker protocol

;; One worker serves every document of the session: one process, one render
;; pool and one raster budget, its threads shared by priority.  Requests name
;; their buffer's document; replies return to the buffer that asked.

(defvar vellumory--worker nil "The worker process documents share.")
(defvar vellumory--worker-callbacks (make-hash-table :test #'eql)
  "Request id → (BUFFER . CALLBACK).")
(defvar vellumory--worker-serial 0 "Last request id, unique across documents.")
(defvar vellumory--worker-documents 0 "Last document id handed out.")
(defvar vellumory--worker-threads 2 "Render threads the worker reported.")
(defvar-local vellumory--doc nil "This buffer's document in the worker.")

(defun vellumory--rpc (method params callback &optional id)
  "Send METHOD with PARAMS to the worker for this buffer's document.
CALLBACK, if non-nil, gets the whole reply in this buffer.  ID is the
request id, by default a new one.  The methods \"hello\", \"cancel\" and
\"rest\" are sent without the document.  Return the id."
  (unless (process-live-p vellumory--process) (user-error "Document worker is not running"))
  (let ((id (or id (cl-incf vellumory--worker-serial))))
    (when callback (puthash id (cons (current-buffer) callback) vellumory--worker-callbacks))
    (process-send-string
     vellumory--process
     (concat (json-serialize
              `((id . ,id) (method . ,method)
                (params . ,(if (member method '("hello" "cancel" "rest")) (or params #s(hash-table))
                             (cons (cons 'doc vellumory--doc) params)))))
             "\n"))
    id))

(defun vellumory--filter (process chunk)
  "Consume CHUNK of arbitrarily fragmented JSON lines from PROCESS."
  (vellumory--call-deferring-gc (lambda () (vellumory--filter-1 process chunk))))

(defun vellumory--filter-1 (process chunk)
  "Dispatch the complete JSON lines of CHUNK from PROCESS.
Each reply goes to the callback registered for its id, in the buffer that
asked; the incomplete rest is kept in PROCESS's `fragment' property.
Each line is taken from there before its callback runs: a callback may
let Emacs read on (sending does, when the pipe is full), and what that
brings must follow the rest, not the line being handled."
  (process-put process 'fragment (concat (process-get process 'fragment) chunk))
  (let (end)
    (while (setq end (string-search "\n" (process-get process 'fragment)))
      (let* ((data (process-get process 'fragment))
             (line (substring data 0 end)))
        (process-put process 'fragment (substring data (1+ end)))
        (when-let* ((reply (condition-case err
                               (json-parse-string line :object-type 'alist :array-type 'array
                                                  :null-object nil :false-object nil)
                             (error (message "Vellumory: %s" (error-message-string err)) nil)))
                    (id (alist-get 'id reply))
                    (entry (gethash id vellumory--worker-callbacks)))
          (remhash id vellumory--worker-callbacks)
          (when (buffer-live-p (car entry))
            (with-current-buffer (car entry)
              (condition-case err (funcall (cdr entry) reply)
                (error (setq vellumory--status (error-message-string err))
                       (message "Vellumory: %s" vellumory--status))))))))))

(defun vellumory--sentinel (process event)
  "Forget the requests of PROCESS, a worker, once EVENT ends it.
Callbacks of killed buffers are dropped too.  The documents it served
drop their jobs and show in their status that the worker stopped, with
EVENT."
  (unless (process-live-p process)
    (when (eq process vellumory--worker) (setq vellumory--worker nil))
    ;; Only what was asked of this worker: a newer one may already be serving.
    (maphash (lambda (id entry)
               (when (or (not (buffer-live-p (car entry)))
                         (eq (buffer-local-value 'vellumory--process (car entry)) process))
                 (remhash id vellumory--worker-callbacks)))
             vellumory--worker-callbacks)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (eq process vellumory--process)
          (push buffer (process-get process 'vellumory-left))
          (when vellumory--inflight (clrhash vellumory--inflight))
          ;; What was asked and will never be answered is asked again by
          ;; the next worker: a search in flight, and the pages whose text,
          ;; links, annotations or form fields were on their way.
          (setq vellumory--search-job nil vellumory--search-busy nil)
          (dolist (table (list (cdr-safe (bound-and-true-p vellumory--chars))
                               (cdr-safe (bound-and-true-p vellumory--annotations))
                               (bound-and-true-p vellumory--links)))
            (when (hash-table-p table)
              (maphash (lambda (page known) (when (eq known 'pending) (remhash page table))) table)))
          (when (eq (cdr-safe (bound-and-true-p vellumory--form-fields)) 'pending)
            (setq vellumory--form-fields nil))
          (setq vellumory--status (concat "Worker stopped: " (string-trim event)))
          (force-mode-line-update))))
    ;; It ended with documents open and nobody asked it to: start another.
    (when-let* ((buffers (process-get process 'vellumory-left))
                ((not (process-get process 'vellumory-asked-to-stop))))
      (vellumory--worker-ended-unasked buffers))))

(defvar vellumory--worker-ends nil
  "When, as `float-time', the worker last ended without being asked to.")

(defconst vellumory--worker-ends-limit 3
  "So many unasked ends within a minute, and no new worker is started.")

(defun vellumory--worker-ended-unasked (buffers)
  "Start a worker again for BUFFERS, whose worker ended with them open.
Not when it has ended `vellumory--worker-ends-limit' times within a
minute: a document that breaks it would break it again and again.  The
status of the documents then says so; \\[vellumory-reload] tries once more."
  (let ((now (float-time)))
    (setq vellumory--worker-ends
          (cons now (seq-filter (lambda (at) (< (- now at) 60)) vellumory--worker-ends)))
    (if (>= (length vellumory--worker-ends) vellumory--worker-ends-limit)
        (dolist (buffer buffers)
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (setq vellumory--status
                    (format "%s (%d times within a minute; not started again, r tries once more)"
                            vellumory--status (length vellumory--worker-ends)))
              (force-mode-line-update))))
      ;; From a timer: a sentinel is no place to start processes and wait.
      (run-at-time 0 nil #'vellumory--reopen-after-worker-end buffers))))

(defun vellumory--reopen-after-worker-end (buffers)
  "Open the documents of BUFFERS again with a new worker, where they were."
  (dolist (buffer buffers)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (and (derived-mode-p 'vellumory-mode) (not (process-live-p vellumory--process)))
          (let ((why vellumory--status))
            (condition-case err
                (progn (vellumory-reload)
                       (message "Vellumory: %s; a new worker was started" why))
              (error (setq vellumory--status (format "%s; no new worker: %s" why (error-message-string err)))
                     (force-mode-line-update)))))))))

(defvar vellumory--diagnostics-limit 200000
  "Characters of the worker's diagnostics kept; older ones are dropped.")

(defun vellumory--diagnostics-filter (process text)
  "Append TEXT, written by the worker PROCESS to its standard error.
The buffer keeps its last `vellumory--diagnostics-limit' characters: a
worker lives as long as Emacs, and what MuPDF says of a damaged file
would otherwise be kept without end."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (save-excursion
        (goto-char (point-max))
        (insert text)
        (when (> (buffer-size) vellumory--diagnostics-limit)
          (goto-char (- (point-max) vellumory--diagnostics-limit))
          (forward-line 1)
          (delete-region (point-min) (point)))))))

(defun vellumory--start ()
  "Join the shared worker, starting it if none runs, with a document id of our own."
  (setq vellumory--inflight (make-hash-table :test #'eql)
        vellumory--doc (cl-incf vellumory--worker-documents))
  (let ((new (not (process-live-p vellumory--worker))))
    (when new
      (setq vellumory--worker
            ;; It serves every document for as long as Emacs runs, and gets
            ;; absolute names.  In the first document's directory it would keep
            ;; a disk from being unmounted, and a removed directory alive,
            ;; which then is never reported as gone.
            (let ((default-directory "/"))
              (make-process :name "vellumory" :command (list vellumory-program "serve")
                            :connection-type 'pipe :coding 'utf-8-unix :noquery t
                            :stderr (get-buffer-create " *Vellumory worker diagnostics*")
                            :filter #'vellumory--filter :sentinel #'vellumory--sentinel)))
      (when-let* ((pipe (get-buffer-process " *Vellumory worker diagnostics*")))
        (set-process-filter pipe #'vellumory--diagnostics-filter)))
    (setq vellumory--process vellumory--worker vellumory--threads vellumory--worker-threads)
    (when new
      (vellumory--rpc "hello" nil
                      (lambda (reply)
                        (when-let* ((threads (alist-get 'threads (alist-get 'result reply))))
                          (setq vellumory--worker-threads threads)
                          (dolist (buffer (buffer-list))
                            (with-current-buffer buffer
                              (when (eq vellumory--process vellumory--worker)
                                (setq vellumory--threads threads))))))))))

(defun vellumory--leave-worker ()
  "Close this buffer's document; the last one out stops the worker."
  (when (process-live-p vellumory--process)
    (let ((process vellumory--process) (buffer (current-buffer)))
      (when vellumory--inflight (vellumory--cancel (hash-table-keys vellumory--inflight)))
      ;; Replies for this buffer have nowhere to go.
      (maphash (lambda (id entry) (when (eq (car entry) buffer) (remhash id vellumory--worker-callbacks)))
               vellumory--worker-callbacks)
      (if (seq-some (lambda (other) (and (not (eq other buffer))
                                         (eq (buffer-local-value 'vellumory--process other) process)))
                    (buffer-list))
          (vellumory--rpc "close" nil nil)
        (vellumory--stop-worker process)))
    (setq vellumory--process nil)))

(defun vellumory--stop-worker (&optional process)
  "End PROCESS, by default the shared worker, by closing its input.
The worker then removes its rasters itself; kill it only if it is still
running two seconds later."
  (when-let* ((process (or process vellumory--worker)) ((process-live-p process)))
    ;; A worker on its way out takes no new documents: the next one starts afresh.
    (when (eq process vellumory--worker) (setq vellumory--worker nil))
    (process-put process 'vellumory-asked-to-stop t)
    (process-send-eof process)
    (run-at-time 2 nil (lambda () (when (process-live-p process) (delete-process process))))))

;; Quitting Emacs: the worker still gets to clean up (or the next one sweeps).
(add-hook 'kill-emacs-hook #'vellumory--stop-worker)

(defun vellumory--cancel (ids)
  "Ask the worker to cancel the requests IDS, if there are any."
  (when (and ids (process-live-p vellumory--process))
    (vellumory--rpc "cancel" `((ids . ,(vconcat ids))) nil 0)))

;;;; Geometry

(defun vellumory--shows-pages-p (window)
  "Non-nil if WINDOW can show pages: it is not in a text terminal's frame.
Such a frame of the same Emacs can show the buffer too, but counts its
size in characters: pages laid out for it would be a hundred pixels wide in
the graphical windows as well.  A batch Emacs has only such a frame."
  (or noninteractive (display-graphic-p (window-frame window))))

(defun vellumory--windows ()
  "Return the windows on any frame that show this buffer's pages."
  (seq-filter #'vellumory--shows-pages-p (get-buffer-window-list (current-buffer) nil t)))

(defun vellumory--window ()
  "Return a window showing this buffer's pages on any frame, or nil.
Of several the selected one, or else the one used last: while a search is
typed in the minibuffer, that is where it was begun."
  (let ((selected (selected-window)))
    (if (and (eq (window-buffer selected) (current-buffer)) (vellumory--shows-pages-p selected)) selected
      (let ((windows (vellumory--windows)))
        (if (cdr windows) (car (sort windows (lambda (a b) (> (window-use-time a) (window-use-time b)))))
          (car windows))))))

(defun vellumory--device-scale ()
  "Return device pixels per logical pixel for this buffer's windows.
That is the largest scale factor of their frames, at least 1.0."
  (let ((scale 1.0))
    (dolist (window (vellumory--windows) scale)
      (when (fboundp 'frame-scale-factor)
        (setq scale (max scale (frame-scale-factor (window-frame window))))))))

(declare-function vellumory-follow--windows "vellumory-follow" ())

(defun vellumory--body-width ()
  "Return the body width in pixels of this buffer's window, or 800 without one.
Of windows that follow each other it is the narrowest's."
  (if-let* ((w (vellumory--window)))
      ;; Windows that follow each other are one tall window: the pages fit
      ;; the narrowest, whichever is selected.  Columns can differ by a
      ;; pixel, and the pages were laid out and drawn anew for each.
      (if (bound-and-true-p vellumory-follow-mode)
          (apply #'min (window-body-width w t)
                 (mapcar (lambda (window) (window-body-width window t)) (vellumory-follow--windows)))
        (window-body-width w t))
    800))

(defun vellumory--passing-height (frame &optional below)
  "Return the pixels FRAME's minibuffer and passing windows take from its others.
Passing are those of key hints and menus (which-key, transient), whose
buffers' names begin with a space: those as wide as FRAME, and one right
under the window BELOW and as wide as it, where Doom shows a menu."
  (apply #'+ (window-pixel-height (minibuffer-window frame))
         (mapcar (lambda (window)
                   (if (and (eq (aref (buffer-name (window-buffer window)) 0) ?\s)
                            (or (window-full-width-p window)
                                (and below
                                     (= (window-pixel-left window) (window-pixel-left below))
                                     (= (window-pixel-width window) (window-pixel-width below))
                                     (= (window-pixel-top window)
                                        (+ (window-pixel-top below) (window-pixel-height below))))))
                       (window-pixel-height window) 0))
                 (window-list frame 'no-minibuffer))))

(defun vellumory--body-height ()
  "Return the body height in pixels the book view is fitted to, or 600.
While the minibuffer, key hints or a menu take lines from the window, that
is the height without them: the pages must not shrink and grow with each."
  (if-let* ((window (vellumory--window)))
      (let ((body (window-body-height window t))
            (passing (vellumory--passing-height (window-frame window) window)))
        (pcase vellumory--usual-height
          ;; What the window lost is what they gained, up to a line's rounding.
          (`(,usual . ,least) (unless (and (> passing least)
                                           (< (abs (- (+ body passing) usual least))
                                              (frame-char-height (window-frame window))))
                                (setq vellumory--usual-height (cons body passing))))
          (_ (setq vellumory--usual-height (cons body passing))))
        (car vellumory--usual-height))
    600))

(defun vellumory--typical-ratio ()
  "Return the height by width that nine of ten pages stay within.
The book view fits it to the window: one tall fold-out would otherwise make
every other page small."
  (unless (and vellumory--typical-ratio (eq (car vellumory--typical-ratio) vellumory--pages))
    (let ((ratios (sort (mapcar (lambda (page) (/ (float (alist-get 'height page)) (alist-get 'width page)))
                                vellumory--pages)
                        #'<)))
      (setq vellumory--typical-ratio
            (cons vellumory--pages (or (nth (floor (* 0.9 (1- (length ratios)))) ratios) 1.4)))))
  (cdr vellumory--typical-ratio))

(defun vellumory--beside ()
  "Return the spread in effect, `book' or `pairs', or nil for single pages.
That is `vellumory--spread' but where the book view shows one page
\(`vellumory-book-adapt')."
  (and vellumory--spread
       (not (and vellumory--book-view vellumory-book-adapt vellumory--pages
                 (let ((width (vellumory--body-width))
                       (tall (/ (vellumory--body-height) (vellumory--typical-ratio))))
                   (< (min (/ width 2.0) tall) (* (/ 2.0 3) (min width tall))))))
       vellumory--spread))

(defun vellumory--columns ()
  "Return the number of pages per row: 2 with spreads, otherwise 1."
  (if (vellumory--beside) 2 1))

(defun vellumory--spread-gap ()
  "Return the pixels between the pages of a spread."
  (if vellumory--book-view vellumory-book-spine vellumory-spread-gap))

(defun vellumory--fit-width ()
  "Width of one page: at zoom 1 a spread's pages fill the window together.
In the book view all of the spread is in the window, its height too, unless
`vellumory--book-view' is `width'."
  (let* ((columns (vellumory--columns))
         (air (if vellumory--book-view (* 2 vellumory-book-margin) 16))
         (width (/ (- (vellumory--body-width) air (* (1- columns) (vellumory--spread-gap))) (float columns))))
    (when (and (eq vellumory--book-view 'page) vellumory--pages)
      (setq width (min width (/ (- (vellumory--body-height) air) (vellumory--typical-ratio)))))
    (max 64 (min 16384 (floor (* vellumory--zoom width))))))

(defun vellumory--row-width ()
  "Width of a laid-out row: the pages of a spread and the gutters between them."
  (let ((columns (or vellumory--columns (vellumory--columns))))
    (+ (* columns vellumory--width) (* (1- columns) (vellumory--spread-gap)))))

(defun vellumory--spreads ()
  "Pages laid out side by side, as lists of LEFT and RIGHT (nil: an empty side).
One page per list without spreads; `book' opens like a printed book, the
first page alone on the right; `pairs' shows 1–2, 3–4 and so on.  In a
document read from right to left the sides are exchanged."
  (let ((spreads (vellumory--spreads-in-order)))
    (if (and vellumory--rtl (vellumory--beside)) (mapcar #'reverse spreads) spreads)))

(defun vellumory--spreads-in-order ()
  "Return `vellumory--spreads' as they are read from left to right."
  (let ((count (length vellumory--pages)) spreads)
    (pcase (vellumory--beside)
      ('nil (dotimes (page count) (push (list page) spreads)))
      (kind (let ((page 0))
              (when (eq kind 'book) (push (list nil 0) spreads) (setq page 1))
              (while (< page count)
                (push (list page (and (< (1+ page) count) (1+ page))) spreads)
                (cl-incf page 2)))))
    (nreverse spreads)))

(defun vellumory--page-height (page &optional width)
  "Return the height in pixels of PAGE laid out WIDTH pixels wide.
WIDTH defaults to the layout width."
  (let ((size (aref vellumory--pages page)))
    (ceiling (* (or width vellumory--width)
                (/ (float (alist-get 'height size)) (alist-get 'width size))))))

(defun vellumory--points-per-pixel (page)
  "Return the PDF points of PAGE per pixel of the layout width."
  (/ (float (alist-get 'width (aref vellumory--pages page))) vellumory--width))

(defun vellumory--row-height (row)
  "Return the height in pixels of ROW; a gap row is `vellumory--gap' high."
  (if (vellumory--row-gap row) (or vellumory--gap vellumory-page-gap)
    (- (vellumory--row-bottom row) (vellumory--row-top row))))

(defvar-local vellumory--placeholders nil
  "The display specs of blank space in this layout, by size, or nil.
A 9,000-page document has 27,000 blanks of three sizes; a list for each
would be walked in every garbage collection of the whole Emacs.")

(defun vellumory--placeholder (width height &optional left)
  "Return a display spec for blank space WIDTH by HEIGHT pixels.
Blanks of one size share it, but for neighbours: Emacs draws consecutive
characters with the same (`eq') spec as one.  So the tiles of a page
alternate between two; LEFT, a tile's edge in its page, says which."
  (let ((key (+ (* 2 (+ (* width 1048576) height)) (if left (mod (/ left width) 2) 0)))
        (table (or vellumory--placeholders (setq vellumory--placeholders (make-hash-table)))))
    (or (gethash key table)
        (puthash key `(space :width (,width) :height (,height) :ascent 100) table))))

(defun vellumory--tile-width (tile)
  "Return the width of TILE in layout pixels."
  (- (vellumory--tile-right tile) (vellumory--tile-left tile)))
(defun vellumory--tile-height (tile)
  "Return the height of TILE in layout pixels, that of its row."
  (let ((row (vellumory--tile-row tile))) (- (vellumory--row-bottom row) (vellumory--row-top row))))

(defun vellumory--row-index-at (position)
  "Binary search the row containing buffer POSITION."
  (let ((lo 0) (hi (length vellumory--rows)))
    (while (< (1+ lo) hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (vellumory--row-position (aref vellumory--rows mid)) position)
            (setq lo mid) (setq hi mid))))
    lo))

(defun vellumory--row-at (position)
  "Return the row containing buffer POSITION, or nil when there are no rows."
  (when (> (length vellumory--rows) 0)
    (aref vellumory--rows (vellumory--row-index-at position))))

(defun vellumory--total-height ()
  "Return the height in pixels of the whole layout."
  (let ((n (length vellumory--rows)))
    (if (zerop n) 0
      (let ((last (aref vellumory--rows (1- n))))
        (+ (vellumory--row-offset last) (vellumory--row-height last))))))

;;;; Layout

(defvar-local vellumory--paper-remap nil "Face remapping that colours unrendered pages, or nil.")
(defvar-local vellumory--desk-remap nil "Face remapping that colours what surrounds pages, or nil.")

(defun vellumory--invert-luminance (colour)
  "COLOUR with its luminance inverted and its hue kept.
That is what the worker does to the pages it inverts."
  (let* ((rgb (color-name-to-rgb colour))
         (shift (- 1 (* 2 (+ (* 0.299 (nth 0 rgb)) (* 0.587 (nth 1 rgb)) (* 0.114 (nth 2 rgb)))))))
    (apply #'color-rgb-to-hex
           (append (mapcar (lambda (c) (min 1.0 (max 0.0 (+ c shift)))) rgb) '(2)))))

(defun vellumory--paper-colour ()
  "The colour of paper once drawn in the page colours in effect, or nil if as is.
Unrendered pages take it, so nothing flashes white before a dark page arrives:
with `tint' paper is the theme's background, inverted it is black."
  (pcase (vellumory--theme)
    ('tint (face-background 'default nil t))
    ('invert (vellumory--invert-luminance (face-background 'vellumory-paper nil t)))))

(defun vellumory--desk-colour ()
  "The colour around pages in the page colours in effect, or nil for the face's.
A shade of the paper: a bright surround beside dark pages, or a grey one
beside a theme's own, would be the most conspicuous thing in the window.
Nil too when `vellumory-desk' was customized or set by a theme."
  (when-let* ((vellumory-desk-follows-pages)
              ((not (or (get 'vellumory-desk 'customized-face) (get 'vellumory-desk 'saved-face)
                        (get 'vellumory-desk 'theme-face))))
              (paper (vellumory--paper-colour))
              (rgb (color-name-to-rgb paper)))
    (let ((toward (if (color-dark-p rgb) 1.0 0.0)))
      (apply #'color-rgb-to-hex
             (append (mapcar (lambda (c) (+ (* 0.86 c) (* 0.14 toward))) rgb) '(2))))))

(defun vellumory--update-paper ()
  "Colour unrendered pages and what surrounds pages after the page colours.
See `vellumory--paper-colour' and `vellumory--desk-colour'."
  (when vellumory--paper-remap (face-remap-remove-relative vellumory--paper-remap))
  (when vellumory--desk-remap (face-remap-remove-relative vellumory--desk-remap))
  (setq vellumory--paper-remap
        (when-let* ((colour (vellumory--paper-colour)))
          (face-remap-add-relative 'vellumory-paper :background colour))
        vellumory--desk-remap
        (when-let* ((colour (vellumory--desk-colour)))
          (face-remap-add-relative 'vellumory-desk :background colour))))

(defun vellumory--spine ()
  "Return the text between the pages of the book view: the shaded fold.
It is a character a pixel, in the `vellumory--spine-colours'; nil without
them.  As text it needs no image."
  (when-let* ((colours (vellumory--spine-colours)))
    (mapconcat (lambda (rgb)
                 (propertize " " 'face (list :background (apply #'color-rgb-to-hex (append rgb '(2))))
                             'display (list 'space :width '(1) :height '(1) :ascent 100)))
               colours "")))

(defun vellumory--spine-colours ()
  "Return the colours of the fold, (R G B) for each pixel across, or nil.
They are `vellumory-book-spine' shades of the paper, in the page colours in
effect, darkest in the middle."
  (when-let* ((width vellumory-book-spine)
              ((> width 1))
              (rgb (color-name-to-rgb (or (vellumory--paper-colour)
                                          (face-background 'vellumory-paper nil t)))))
    (mapcar
     (lambda (x)
       (let* ((dark (< (apply #'max rgb) 0.2)) ; black has no darker shade: lighter then
              (away (abs (/ (- (+ x 0.5) (/ width 2.0)) (/ width 2.0)))) ; 0 in the fold, 1 at its edges
              (depth (* (if dark 0.2 0.34) (expt (- 1 away) 1.6))))
         (mapcar (lambda (c) (+ (* c (- 1 depth)) (if dark depth 0))) rgb)))
     (number-sequence 0 (1- width)))))

(defun vellumory--layout ()
  "Lay out every page as placeholder tiles.  No raster work is requested."
  ;; It empties the buffer first: never that of another view, or a file's.
  (unless (derived-mode-p 'vellumory-mode)
    (user-error "This works in a document's own buffer, in a graphical frame"))
  (vellumory--update-paper)
  (let ((places (vellumory--window-places)))
    ;; The layout never touches the file.  After it changed on disk, changing
    ;; the buffer would otherwise ask "changed on disk; really edit?", and for a
    ;; remote file ask its host each time.
    (let ((buffer-file-name nil) (buffer-file-truename nil))
      (vellumory--deferring-gc (vellumory--layout-1)))
    ;; The text is new: every window would be at its beginning.  The caller
    ;; places the one it is about.
    (pcase-dolist (`(,window . ,position) places) (vellumory--restore-position position window))))

(defun vellumory--window-places ()
  "Where each window on this document is, as (WINDOW . POSITION), if several are.
Once the rows are gone, for a document read anew, where it was last seen."
  (let ((windows (vellumory--windows)))
    (when (cdr windows)
      (delq nil (mapcar (lambda (window)
                          (when-let* ((position (if (> (length vellumory--rows) 0) (vellumory--reading-position window)
                                                  (car (alist-get window vellumory--window-positions)))))
                            (cons window position)))
                        windows)))))

(defun vellumory--layout-1 ()
  "Do the work of `vellumory--layout'.
Abandon in-flight renders, then fill the erased buffer with rows of
placeholder tiles, at most `vellumory-strip-height' high, spread by spread,
with a gap row between spreads."
  (vellumory--abandon-jobs)
  (vellumory--release-strips)
  (cl-incf vellumory--generation)
  ;; The old tiles vanish with the erased text; never touch their positions again.
  (setq vellumory--visible nil vellumory--visible-and-near nil vellumory--live-images 0
        vellumory--geometry nil
        vellumory--placeholders nil
        ;; One page at a time: no window reaches from a page to the next.
        ;; Twice that, so an offset in a gap is nearer to the page it is
        ;; meant for (`vellumory--page-bounds').
        vellumory--gap (if vellumory--single (* 2 (max 1200 (display-pixel-height))) vellumory-page-gap)
        vellumory--scale (vellumory--device-scale)
        vellumory--columns (vellumory--columns)
        vellumory--width (vellumory--fit-width))
  (let* ((body (vellumory--body-width))
         (tile-width (if (<= (vellumory--row-width) body) vellumory--width
                       (max 128 (min vellumory-tile-width vellumory--width))))
         (paper (list 'vellumory-paper))
         (gutter (propertize " " 'face 'vellumory-desk
                             'display `(space :width (,(vellumory--spread-gap)) :height (1) :ascent 100)))
         (spine (or (and vellumory--book-view (vellumory--spine)) gutter))
         (inhibit-read-only t) (offset 0) (pages (length vellumory--pages))
         (spreads (vellumory--spreads))
         ;; Both once, not per spread or page: walking the lists each time made
         ;; a layout quadratic, 1.3 s on a 5,019-page book.
         (final (car (last spreads))) (count 0)
         (page-rows (make-vector pages 0)) (spread-of (make-vector pages nil))
         (newline (propertize "\n" 'line-height t))
         ;; Each strip's text, newest first, inserted at once at the end:
         ;; 50,000 inserts took twice as long (75 against 35 ms for 25,000
         ;; strips).  Every piece is one character, so positions are counted.
         text position rows)
    (setq vellumory--margin (max 0 (/ (- body (vellumory--row-width)) 2)))
    ;; A bare stretch inherits the default font's descent and would add it to
    ;; every strip.  One pixel of pure ascent never exceeds an image line.
    ;; The face is explicit: a prefix otherwise takes the face of the text it
    ;; precedes on the window's first line (paper white) but not on the others.
    (setq-local line-prefix
                (and (> vellumory--margin 0)
                     (propertize " " 'face 'vellumory-desk
                                 'display `(space :width (,vellumory--margin) :height (1) :ascent 100))))
    (erase-buffer)
    (setq position (point))
    ;; The book view centres its pages: above the first one too there is room.
    (when (and vellumory--book-view spreads)
      (push (vellumory--row-create :page 0 :top 0 :bottom 0 :position position :offset offset :gap t :tiles [])
            rows)
      (cl-incf count)
      (push (propertize " " 'display (vellumory--placeholder (vellumory--row-width) vellumory--gap)) text)
      (push newline text)
      (cl-incf position 2)
      (cl-incf offset vellumory--gap))
    (dolist (spread spreads)
      (let* ((present (sort (delq nil (copy-sequence spread)) #'<))
             (heights (mapcar (lambda (page) (and page (vellumory--page-height page))) spread))
             (height (apply #'max (delq nil (copy-sequence heights))))
             (top 0))
        (dolist (page present)
          (aset page-rows page count)
          (aset spread-of page present))
        (while (< top height)
          ;; A row also ends where a page does: a shorter image would sit on
          ;; the baseline, at the bottom of its line.
          (let* ((bottom (let ((bottom (min height (+ top vellumory-strip-height))))
                           (dolist (h heights bottom)
                             (when (and h (> h top) (< h bottom)) (setq bottom h)))))
                 (row (vellumory--row-create :page (car present) :top top :bottom bottom
                                             :position position :offset offset))
                 (column 0)
                 tiles)
            (cl-loop for page in spread
                     for page-height in heights
                     do (when (> column 0)
                          ;; The fold is only where the two pages meet.
                          (let ((between (if (cl-every (lambda (h) (and h (< top h))) heights) spine gutter)))
                            (push between text)
                            (cl-incf position (length between))))
                     (if (and page (< top page-height))
                         (let ((left 0))
                           (while (< left vellumory--width)
                             (let* ((right (min vellumory--width (+ left tile-width)))
                                    (tile (vellumory--tile-create :row row :page page :left left :right right
                                                                  :position position)))
                               (push (propertize " " 'display (vellumory--placeholder (- right left)
                                                                                      (- bottom top) left)
                                                 'face paper 'vellumory-tile tile)
                                     text)
                               (cl-incf position)
                               (push tile tiles)
                               (setq left right))))
                       ;; The empty side of a spread, or below its shorter page.
                       (push (propertize " " 'display (vellumory--placeholder vellumory--width (- bottom top))
                                         'face 'vellumory-desk)
                             text)
                       (cl-incf position))
                     (cl-incf column))
            (setf (vellumory--row-tiles row) (vconcat (nreverse tiles)))
            (push newline text)
            (cl-incf position)
            (push row rows)
            (cl-incf count)
            (setq offset (+ offset (- bottom top)) top bottom)))
        (unless (eq spread final)
          (push (vellumory--row-create :page (car (last present)) :top height :bottom height
                                       :position position :offset offset :gap t :tiles [])
                rows)
          (cl-incf count)
          (push (propertize " " 'display (vellumory--placeholder (vellumory--row-width) vellumory--gap)) text)
          (push newline text)
          (cl-incf position 2)
          (cl-incf offset vellumory--gap))))
    (insert (apply #'concat (nreverse text)))
    (setq vellumory--rows (vconcat (nreverse rows))
          vellumory--page-rows page-rows
          vellumory--spread-of spread-of)
    (goto-char (point-min))
    (set-buffer-modified-p vellumory--unsaved)))

(defun vellumory--abandon-jobs ()
  "Cancel every in-flight render; their replies will be ignored."
  (when vellumory--inflight
    (let (ids)
      (maphash (lambda (id _) (push id ids)) vellumory--inflight)
      (clrhash vellumory--inflight)
      (vellumory--cancel ids))))

;;;; Images

(defvar vellumory--released-files nil "Files of strips released since the last flush.")
(defvar vellumory--released-bytes 0 "Decoded size of `vellumory--released-files', about.")
(defvar vellumory--released-most (* 64 1024 1024)
  "Decoded bytes of released strips that wait for reading to rest.
Beyond it they are freed while it goes on: paging on by whole screens every
0.3 seconds never rests, and Emacs had grown to 400 MB after 60 of them.")
(defvar vellumory--flush-timer nil)
(defvar vellumory--deep-rest-timer nil)

(defun vellumory--flush-released ()
  "Free the decoded pixels of released strips once reading rests.
Emacs would keep them for `image-cache-eviction-delay' (300 seconds): the
screen benchmark saw Emacs grow by 45-78 MB in one run.  Freeing an image
redraws its frame, so this waits until the view has rested half a second.
It waits by an idle timer: one that looked every half second ran between
the steps of reading, and on a GTK display a step that comes within a
frame after something else was drawn is shown a frame late.  Only a view
that moves while Emacs is idle,
as an animation does, is waited for by the clock."
  (let ((rest (- (float-time) vellumory--gc-activity)))
    (if (or (< rest 0.5) (vellumory--animating-p) (input-pending-p))
        (setq vellumory--flush-timer
              (run-with-timer (max 0.1 (- 0.5 rest)) nil #'vellumory--flush-released))
      (setq vellumory--flush-timer nil)
      (vellumory--free-released))))

(defun vellumory--clear-released ()
  "Take the released strips out of Emacs' image cache."
  (dolist (file (delete-dups vellumory--released-files)) (clear-image-cache file))
  (setq vellumory--released-files nil vellumory--released-bytes 0))

(defun vellumory--free-released ()
  "Free the decoded pixels of the strips released since the last time.
The C library keeps freed memory for reuse instead of giving it back: after
40 pages of a 756-page document Emacs held 528 MB, 158 MB once trimmed.  So
Emacs and the worker give it back here, as reading rests."
  (vellumory--clear-released)
  (when (fboundp 'malloc-trim) (malloc-trim))
  (let ((shown (vellumory--shown-strips)))
    (vellumory--tell-worker "rest" (and shown `((keep . ,(vconcat shown))))))
  (when (and vellumory-deep-rest-delay (not (timerp vellumory--deep-rest-timer)))
    (setq vellumory--deep-rest-timer (run-with-timer vellumory-deep-rest-delay nil #'vellumory--deep-rest))))

;; The worker deletes the strips used longest ago when they take more than its
;; budget (128 MiB), and Emacs forgets decoded images it has not drawn for
;; `image-cache-eviction-delay' (300 seconds).  After both, a page would come
;; back blank.  So the worker is told what is on the screen, and a strip whose
;; file is gone is asked for again.
(defun vellumory--strip-file (tile)
  "The file of the image TILE shows, or nil."
  (plist-get (cdr (vellumory--tile-image tile)) :file))

(defun vellumory--strip-lost-p (tile)
  "Non-nil if TILE shows an image whose file the worker has deleted."
  (when-let* ((file (vellumory--strip-file tile))) (not (file-exists-p file))))

(defun vellumory--shown-strips ()
  "The worker's names of all strips on the screen, in every document.
One that is lost is asked for again; Emacs still has its pixels, most likely,
so it stays until the new one comes."
  (let (names)
    (dolist (buffer (buffer-list) names)
      (with-current-buffer buffer
        (when (and (derived-mode-p 'vellumory-mode) (vellumory--windows))
          (let (lost)
            (dolist (tile vellumory--visible)
              (cond ((vellumory--strip-lost-p tile) (setf (vellumory--tile-quality tile) 1) (setq lost t))
                    ((vellumory--tile-image tile) (push (file-name-nondirectory (vellumory--strip-file tile)) names))))
            (when lost (vellumory--pump))))))))

(defun vellumory--replace-lost ()
  "Show previews instead of this document's lost strips, and ask for them again.
For a document shown again after others were read."
  (dolist (tile vellumory--visible-and-near)
    (when (vellumory--strip-lost-p tile)
      (vellumory--release-tile tile)
      ;; Have the refresh look again, though the windows show the same rows.
      (setq vellumory--geometry nil))))

(defun vellumory--tell-worker (method &optional params)
  "Send METHOD with PARAMS, an alist, to the shared worker, if it runs.
For requests about no document, whose replies nobody awaits: from a timer,
whatever buffer is current."
  (when (process-live-p vellumory--worker)
    (process-send-string
     vellumory--worker
     (concat (json-serialize `((id . ,(cl-incf vellumory--worker-serial)) (method . ,method)
                               (params . ,(or params #s(hash-table)))))
             "\n"))))

(defun vellumory--deep-rest ()
  "Have the worker drop its caches once nothing was read for a while.
See `vellumory-deep-rest-delay'."
  (setq vellumory--deep-rest-timer nil)
  (when vellumory-deep-rest-delay
    (let ((quiet (- (float-time) vellumory--gc-activity)))
      (if (< quiet vellumory-deep-rest-delay)
          (setq vellumory--deep-rest-timer
                (run-with-timer (- vellumory-deep-rest-delay quiet) nil #'vellumory--deep-rest))
        (vellumory--tell-worker "rest" '((deep . t)))))))

(defun vellumory--release-image (image)
  "Have the decoded pixels of IMAGE freed: it is not shown any more.
Emacs would keep them for `image-cache-eviction-delay' (300 seconds)."
  (when-let* ((file (plist-get (cdr image) :file)))
    (push file vellumory--released-files)
    ;; Emacs keeps four bytes a pixel.
    (cl-incf vellumory--released-bytes
             (* 4 (or (plist-get (cdr image) :width) 0) (or (plist-get (cdr image) :height) 0)
                vellumory--scale vellumory--scale))
    (unless (timerp vellumory--flush-timer)
      (setq vellumory--flush-timer (run-with-idle-timer 0.5 nil #'vellumory--flush-released)))))

(defun vellumory--release-strips ()
  "Have the decoded pixels of this document's strips freed."
  (dolist (tile vellumory--visible-and-near)
    (when-let* ((image (vellumory--tile-image tile))) (vellumory--release-image image))))

(defun vellumory--release-images ()
  "Have all decoded pixels this document holds freed, as it is closed."
  (vellumory--release-strips)
  (when vellumory--previews
    (maphash (lambda (_page preview)
               (pcase-dolist (`(,_ . ,image) (plist-get preview :images)) (vellumory--release-image image)))
             vellumory--previews)))

(defun vellumory--release-tile (tile)
  "Drop the image of TILE and show its blank placeholder instead."
  (when-let* ((image (vellumory--tile-image tile)))
    (cl-decf vellumory--live-images)
    (vellumory--release-image image))
  (setf (vellumory--tile-image tile) nil (vellumory--tile-quality tile) 0
        (vellumory--tile-signature tile) nil (vellumory--tile-failed tile) nil)
  (vellumory--put-display tile (vellumory--placeholder (vellumory--tile-width tile)
                                                      (vellumory--tile-height tile)
                                                      (vellumory--tile-left tile))))

(defun vellumory--put-display (tile display)
  "Set the `display' property of the character of TILE to DISPLAY."
  (with-silent-modifications
    (let ((pos (vellumory--tile-position tile)))
      (put-text-property pos (1+ pos) 'display display))))

(defun vellumory--preview-image (page)
  "A preview image of PAGE scaled to the layout width, or nil."
  (when-let* ((preview (and vellumory--previews (gethash page vellumory--previews)))
              ;; One not kept on disk goes when the worker needs the space: ask again.
              ((or (not (vellumory--confidential-p))
                   (file-exists-p (plist-get preview :path))
                   (progn (remhash page vellumory--previews) nil))))
    (let* ((key (cons vellumory--width vellumory--generation))
           (images (plist-get preview :images)))
      (or (cdr (assoc key images))
          (let ((image (create-image (plist-get preview :path) 'pbm nil :scale 1.0
                                     :width vellumory--width :height (vellumory--page-height page)
                                     :ascent 100 :transform-smoothing t)))
            (plist-put preview :images (list (cons key image)))
            image)))))

(defun vellumory--trim-previews (tiles)
  "Drop decoded preview images of pages without any TILES nearby."
  (when vellumory--previews
    (let ((pages (make-hash-table :test #'eql)))
      (dolist (tile tiles) (puthash (vellumory--tile-page tile) t pages))
      (maphash (lambda (page preview)
                 (unless (gethash page pages)
                   (pcase-dolist (`(,_ . ,image) (plist-get preview :images))
                     (vellumory--release-image image))
                   (plist-put preview :images nil)))
               vellumory--previews))))

(defun vellumory--preview-worth-p (tile)
  "Non-nil if showing TILE's page preview first is worth its cost.
Scaling a preview up to the page takes Emacs some 25 ms, in which nothing
else is shown: worth it while the view moves over pages that take long,
not after a jump to a page whose sharp tile comes within
`vellumory-immediate-budget' (measured on the screen: the first change
after 46 to 58 ms in place of 22 to 29, the sharp page after 86 to 108
in place of 27 to 50)."
  (or (vellumory--moving-p)
      (> (vellumory--expected-raster-ms tile) vellumory-immediate-budget)))

(defun vellumory--show-preview (tile)
  "Show TILE as a slice of its page's preview while it shows a placeholder.
Do nothing until the preview has arrived."
  (when (< (vellumory--tile-quality tile) 1)
    (when-let* ((row (vellumory--tile-row tile))
                (image (vellumory--preview-image (vellumory--tile-page tile))))
      (vellumory--put-display
       tile (list (list 'slice (vellumory--tile-left tile) (vellumory--row-top row)
                        (vellumory--tile-width tile) (vellumory--tile-height tile))
                  image))
      (setf (vellumory--tile-quality tile) 1))))

;; Emacs caches an image under its whole specification, the clickable areas of
;; `:map' included: an image with areas added is another one, decoded and kept
;; a second time (7 ms and 3 MB a strip).  But it looks the areas up in the
;; specification itself, and hashes that only so deep that the areas of a
;; `:map' standing first do not count.  So every strip has a `:map' from the
;; start, and areas that arrive later are put into it.
(defvar vellumory--no-area '((rect . ((0 . 0) . (0 . 0))) vellumory-nothing nil)
  "An empty clickable area: the `:map' of an image must not be nil.")

(defun vellumory--raster-type (path)
  "The image type of the worker's raster at PATH."
  (if (string-suffix-p ".tiff" path) 'tiff 'pbm))

(defun vellumory--show-sharp (tile path signature)
  "Show the sharp raster at PATH, rendered for SIGNATURE, in TILE."
  (let ((image `(image :map (,vellumory--no-area)
                       ,@(cdr (create-image path (vellumory--raster-type path) nil :scale 1.0
                                            :width (vellumory--tile-width tile) :height (vellumory--tile-height tile)
                                            :ascent 100 :transform-smoothing (/= vellumory--scale 1.0))))))
    ;; Found text or other colours give a strip in view another picture.
    (if-let* ((old (vellumory--tile-image tile)))
        (unless (equal (plist-get (cdr old) :file) path) (vellumory--release-image old))
      (cl-incf vellumory--live-images))
    ;; Laid out again at the same size, a strip gets the picture it had.
    (setq vellumory--released-files (delete path vellumory--released-files))
    (setf (vellumory--tile-image tile) image (vellumory--tile-quality tile) 2
          (vellumory--tile-signature tile) signature)
    (vellumory--put-display tile (vellumory--decorate-tile tile image))
    (unless (memq tile vellumory--visible) (vellumory--decode-soon tile))))

;; Emacs decodes an image when it is first drawn: about 5 ms for a strip.  A
;; tile rendered ahead is decoded between input events, not in the scroll step
;; that brings it into view, but never before a strip the reader waits for: on
;; a jump to another page that took up to half of the time.
(defconst vellumory--decode-pause 0.01
  "Seconds before a tile rendered ahead is decoded, and between two of them.
Emacs draws what has arrived and takes input meanwhile.")

(defvar-local vellumory--to-decode nil "Tiles rendered ahead and not decoded yet, in order of arrival.")
(defvar-local vellumory--decode-timer nil "The timer that decodes the next of them, or nil.")

(defun vellumory--decode-soon (tile)
  "Have the image of TILE, outside the windows, decoded in a moment."
  (setq vellumory--to-decode (nconc (delq tile vellumory--to-decode) (list tile)))
  (unless vellumory--decode-timer
    (setq vellumory--decode-timer
          (run-with-timer vellumory--decode-pause nil #'vellumory--decode-next (current-buffer)))))

(defun vellumory--decode (tile)
  "Have Emacs decode the image of TILE now.
It keeps an image for the colours of the text it stands in; `image-size'
takes those of the default face, and under a dark theme the strip would be
decoded again when it is shown.  Measuring the text in the window takes its
own."
  (when-let* ((window (vellumory--window)) (position (vellumory--tile-position tile)))
    (ignore-errors (window-text-pixel-size window position (1+ position)))))

(defun vellumory--decode-next (buffer)
  "Decode one tile rendered ahead in BUFFER, and come back for the rest.
None while the raster of a visible tile is on its way."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq vellumory--decode-timer nil)
      (unless (cl-some #'vellumory--tile-job vellumory--visible)
        ;; One released or shown meanwhile needs nothing.
        (setq vellumory--to-decode
              (seq-drop-while (lambda (tile) (or (null (vellumory--tile-image tile)) (memq tile vellumory--visible)
                                                 (not (memq tile vellumory--visible-and-near))))
                              vellumory--to-decode))
        (when vellumory--to-decode (vellumory--decode (pop vellumory--to-decode))))
      (when vellumory--to-decode
        (setq vellumory--decode-timer
              (run-with-timer vellumory--decode-pause nil #'vellumory--decode-next buffer))))))

(defun vellumory--decorate-tile (tile image)
  "Put TILE's clickable areas, and annotations' hover text, into IMAGE.
Return IMAGE itself, changed in place, so that Emacs knows it as the one
it has decoded.  Links come first: where both overlap, the link is what a
click follows."
  (plist-put (cdr image) :map
             (append (vellumory--link-map tile) (vellumory--form-areas tile) (vellumory--annotation-areas tile)
                     (list vellumory--no-area)))
  image)

;;;; Visibility and scheduling

(defun vellumory--window-signature ()
  "Per window: rows shown, horizontal scroll and size.
Scrolling within the same rows changes nothing about raster work."
  (mapcar (lambda (w)
            (let* ((first (vellumory--row-index-at (window-start w)))
                   (index first)
                   (remaining (+ (window-body-height w t) (window-vscroll w t))))
              (while (and (> remaining 0) (< index (length vellumory--rows)))
                (cl-decf remaining (vellumory--row-height (aref vellumory--rows index)))
                (cl-incf index))
              (list w first index (window-hscroll w) (window-body-width w t) (window-body-height w t))))
          (vellumory--windows)))

(defun vellumory--scan (window from to fn)
  "Call FN with each tile of WINDOW's rows between pixel FROM and TO.
Coordinates are relative to the window top.  FN receives TILE and the row's
vertical centre distance from the reading focus."
  (let* ((index (vellumory--row-index-at (window-start window)))
         (y (- (window-vscroll window t)))
         (height (window-body-height window t))
         (focus (* height 0.3))
         (char (frame-char-width (window-frame window)))
         (x0 (- (* (window-hscroll window) char) vellumory--margin))
         (x1 (+ x0 (window-body-width window t)))
         ;; Looking beyond the window, for what to render ahead, the tall gap
         ;; of one page at a time counts as an ordinary one: the page after it
         ;; is the next one shown.
         ;; The book view starts a window in the gap above a centred spread;
         ;; what is left of it there is drawn as it is.
         (above (and vellumory--book-view (< (1+ index) (length vellumory--rows))
                     (vellumory--row-gap (aref vellumory--rows index))
                     (vellumory--row-height (aref vellumory--rows index))))
         (vellumory--gap (if (or (< from 0) (> to height)) vellumory-page-gap vellumory--gap)))
    (when above
      (cl-incf y above)
      (cl-incf index))
    ;; Walk upward first when FROM is above the window top.
    (let ((up index) (uy y))
      (while (and (> up 0) (> uy from))
        (cl-decf up)
        (cl-decf uy (vellumory--row-height (aref vellumory--rows up))))
      (setq index up y uy))
    (while (and (< y to) (< index (length vellumory--rows)))
      (let* ((row (aref vellumory--rows index)) (h (vellumory--row-height row)))
        (when (and (> (+ y h) from) (not (vellumory--row-gap row)))
          (let ((distance (abs (- (+ y (/ h 2.0)) focus))))
            (cl-loop for tile across (vellumory--row-tiles row)
                     when (and (> (vellumory--tile-right tile) x0) (< (vellumory--tile-left tile) x1))
                     do (funcall fn tile distance))))
        (cl-incf y h) (cl-incf index)))))

(defun vellumory--collect (from-screens to-screens)
  "Return the tiles from FROM-SCREENS above to TO-SCREENS below each window.
A screen is the window's body height.  Tiles of all windows are ordered by
their distance from a reading focus, nearest first."
  (let ((table (make-hash-table :test #'eq)))
    (dolist (window (vellumory--windows))
      (let ((height (window-body-height window t)))
        (vellumory--scan window (- (* from-screens height)) (* (1+ to-screens) height)
                         (lambda (tile distance)
                           (let ((old (gethash tile table)))
                             (when (or (null old) (< distance old)) (puthash tile distance table)))))))
    (let (pairs)
      (maphash (lambda (tile distance) (push (cons distance tile) pairs)) table)
      (mapcar #'cdr (sort pairs (lambda (a b) (< (car a) (car b))))))))

(defun vellumory--moving-p ()
  "Return non-nil if the view moved less than `vellumory-refine-delay' ago."
  (< (- (float-time) vellumory--last-motion) vellumory-refine-delay))

(defun vellumory--note-motion (pixels)
  "Record a move of the view by PIXELS: its time and, unless 0, its direction."
  (unless (zerop pixels) (setq vellumory--direction (if (> pixels 0) 1 -1)))
  (setq vellumory--last-motion (float-time)))

(defun vellumory--learn-cost (result)
  "Update the estimate of the time a tile takes from a render RESULT.
It is the raster time per megapixel, without building the page's display list,
which is paid once, and without waiting for the document lock."
  (let ((pixels (alist-get 'pixels result)) (raster (alist-get 'raster_ms result)))
    (cl-incf vellumory--rendered-pixels (or pixels 0))
    (when (and pixels (> pixels 4096) raster)
      (setq vellumory--cost (+ (* 0.7 vellumory--cost) (* 0.3 (/ raster (/ pixels 1e6))))))
    ;; A strip of some size, with its page's display list: the small ones at
    ;; the foot of a page say little.
    (when (and pixels (> pixels 100000) raster (eq (alist-get 'built result) t))
      (let ((ms (+ raster (or (alist-get 'list_ms result) 0))))
        (setq vellumory--page-ms (if vellumory--page-ms (+ (* 0.7 vellumory--page-ms) (* 0.3 ms)) ms))))))

(defconst vellumory--slow-page 20.0
  "Milliseconds above which a document's pages are rendered ahead.
A jump to a faster one has its sharp page about as soon anyway.")
(defconst vellumory--ahead-most (* 48 1024 1024)
  "Bytes of rasters rendered ahead for one place, of the 128 MiB a worker keeps.")

(defun vellumory--likely-pages ()
  "Pages a jump may go to from here, the likeliest first."
  (let* ((page (or vellumory--current-page 0)) (last (1- (length vellumory--pages)))
         (links (and vellumory--links (gethash page vellumory--links))))
    (seq-filter
     (lambda (target) (and (natnump target) (<= target last) (/= target page)))
     (delete-dups
      (append (cl-loop for n from 1 to vellumory-render-ahead-pages
                       collect (+ page (* n vellumory--direction))
                       collect (- page (* n vellumory--direction)))
              (list (alist-get 'page (car (bound-and-true-p vellumory--back))))
              (and (vectorp links) (mapcar (lambda (link) (alist-get 'page link)) links))
              (list 0 last))))))

(defun vellumory--page-tiles (page)
  "The tiles of PAGE, from its top."
  (when (< page (length vellumory--page-rows))
    (cl-loop for index from (aref vellumory--page-rows page) below (length vellumory--rows)
             for tiles = (seq-filter (lambda (tile) (= page (vellumory--tile-page tile)))
                                     (vellumory--row-tiles (aref vellumory--rows index)))
             while tiles append tiles)))

(defun vellumory--ahead ()
  "Tiles to render for later jumps, the likeliest first, or nil.
None while something in view is missing: one that is being rendered is then
no longer wanted, and is given up."
  (when (and vellumory-render-ahead-pages vellumory--page-ms (> vellumory--page-ms vellumory--slow-page)
             (not (vellumory--awaited-p)))
    (let ((room vellumory--ahead-most) work)
      (catch 'full
        (dolist (page (vellumory--likely-pages))
          (dolist (tile (vellumory--page-tiles page))
            (cl-decf room (* 3 (vellumory--tile-width tile) (vellumory--tile-height tile)
                             vellumory--scale vellumory--scale))
            (when (< room 0) (throw 'full nil))
            (when (and (vellumory--needs-sharp tile)
                       (not (and vellumory--rendered
                                 (equal (gethash tile vellumory--rendered) (vellumory--signature tile)))))
              (push tile work)))))
      (nreverse work))))

(defun vellumory--expected-raster-ms (tile)
  "Return the estimated milliseconds to rasterize TILE."
  (* vellumory--cost 1e-6 (vellumory--tile-width tile) (vellumory--tile-height tile)
     vellumory--scale vellumory--scale))

(defun vellumory--theme ()
  "The page colours in effect: `vellumory-theme', with `auto' resolved.
That is inverted while the frame's background is dark, else the original."
  (if (eq vellumory-theme 'auto)
      (and (eq (frame-parameter (vellumory--colour-frame) 'background-mode) 'dark) 'invert)
    vellumory-theme))

(defun vellumory--colour-frame ()
  "The frame whose colours this document's pages take.
Not simply the selected one: that can be a terminal's, whose colours have no
values, while a graphical frame shows the pages."
  (let ((window (vellumory--window)))
    (cond (window (window-frame window))
          ((vellumory--terminal-only-p)
           (window-frame (get-buffer-window (symbol-value 'vellumory-terminal--buffer) t)))
          ((display-graphic-p) (selected-frame))
          (t (or (seq-find #'display-graphic-p (frame-list)) (selected-frame))))))

(defun vellumory--theme-changed (&rest _)
  "Draw again the documents whose colours follow the Emacs theme.
For `enable-theme-functions': `tint' takes the theme's colours, `auto'
inverts with a dark theme."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'vellumory-mode) (memq vellumory-theme '(tint auto)))
        (vellumory--recolour)))))

(define-minor-mode vellumory-night-mode
  "Show this document's pages with inverted luminance.
Pages are dark and text light, the hues kept, for reading at night or
beside a dark theme.  Turned off, the pages take `vellumory-theme' again."
  :lighter " Night"
  (if (not (derived-mode-p 'vellumory-mode))
      ;; From a sidebar, for the document it belongs to.
      (let ((document (vellumory--this-document)))
        (setq vellumory-night-mode nil)
        (with-current-buffer document (vellumory-night-mode arg)))
    (cond (vellumory-night-mode (setq-local vellumory-theme 'invert))
          ;; Where every document is inverted, off is a choice for this one.
          ((eq (default-value 'vellumory-theme) 'invert) (setq-local vellumory-theme nil))
          (t (kill-local-variable 'vellumory-theme)))
    (vellumory--recolour)))

(defun vellumory--theme-params ()
  "Return the worker's recolouring parameter for `vellumory-theme'.
That is \"invert\", for `tint' an alist of the default face's foreground and
background as packed RGB integers, or nil.  A terminal that does not tell its
colours has the original ones."
  (pcase (vellumory--theme)
    ('invert "invert")
    ('tint (let* ((frame (vellumory--colour-frame))
                  (fg (color-name-to-rgb (face-foreground 'default frame t) frame))
                  (bg (color-name-to-rgb (face-background 'default frame t) frame)))
             (cl-flet ((pack (rgb) (apply #'logior (cl-mapcar (lambda (c s) (ash (round (* 255 c)) s))
                                                             rgb '(16 8 0)))))
               (and fg bg `((fg . ,(pack fg)) (bg . ,(pack bg)))))))))

(defun vellumory--tile-overlay (tile)
  "The part of its page's overlay that TILE shows, or nil.
Only that belongs to its raster: extending a selection by a line redraws
the tiles the line is on, not every tile of the page."
  (when-let* ((page (vellumory--tile-page tile)) (overlay (vellumory--page-overlay page)))
    (let* ((k (vellumory--points-per-pixel page)) (row (vellumory--tile-row tile))
           ;; Two pixels more: smoothed edges and rounding to device pixels.
           (left (* k (- (vellumory--tile-left tile) 2))) (right (* k (+ (vellumory--tile-right tile) 2)))
           (top (* k (- (vellumory--row-top row) 2))) (bottom (* k (+ (vellumory--row-bottom row) 2)))
           quads kinds)
      (cl-loop for quad across (alist-get 'quads overlay) for kind across (alist-get 'kinds overlay)
               for x0 = (min (aref quad 0) (aref quad 2) (aref quad 4) (aref quad 6))
               for x1 = (max (aref quad 0) (aref quad 2) (aref quad 4) (aref quad 6))
               for y0 = (min (aref quad 1) (aref quad 3) (aref quad 5) (aref quad 7))
               for y1 = (max (aref quad 1) (aref quad 3) (aref quad 5) (aref quad 7))
               when (and (<= x0 right) (>= x1 left) (<= y0 bottom) (>= y1 top))
               do (push quad quads) (push kind kinds))
      (when quads
        `((quads . ,(vconcat (nreverse quads))) (kinds . ,(vconcat (nreverse kinds)))
          (palette . ,(alist-get 'palette overlay)) (blend . ,(alist-get 'blend overlay)))))))

(defun vellumory--signature (tile)
  "Everything besides geometry that a sharp raster of TILE depends on."
  (list (vellumory--theme-params) (vellumory--tile-overlay tile)))

(defun vellumory--needs-sharp (tile)
  "Return non-nil if TILE lacks a sharp raster for its signature.
Not if rendering it failed: it would only fail again, without end.  Out of
view and back, or after a new layout, it is tried anew."
  (let ((signature (vellumory--signature tile)))
    (and (or (< (vellumory--tile-quality tile) 2)
             (not (equal (vellumory--tile-signature tile) signature)))
         (not (equal (vellumory--tile-failed tile) (list signature))))))

(defun vellumory--request-sharp (tile rank &optional ahead)
  "Ask the worker for a sharp raster of TILE with priority RANK.
AHEAD says it is for a later jump."
  (let* ((row (vellumory--tile-row tile))
         (page (vellumory--tile-page tile))
         (scale vellumory--scale)
         (signature (vellumory--signature tile))
         (overlay (cadr signature))
         (theme (car signature))
         (generation vellumory--generation)
         (params `((page . ,page) (width . ,(round (* scale vellumory--width)))
                   (left . ,(floor (* scale (vellumory--tile-left tile))))
                   (right . ,(ceiling (* scale (vellumory--tile-right tile))))
                   (top . ,(floor (* scale (vellumory--row-top row))))
                   (bottom . ,(ceiling (* scale (vellumory--row-bottom row))))
                   (priority . ,rank)
                   ,@(and (image-type-available-p 'tiff) '((format . "tiff")))
                   ,@(and theme `((theme . ,theme)))
                   ,@(and overlay `((overlay . ,overlay)))))
         id)
    (setq id (vellumory--rpc
              "render" params
              (lambda (reply) (vellumory--sharp-reply tile generation signature reply id))))
    (setf (vellumory--tile-job tile) id)
    (puthash id (list :tile tile :kind 'sharp :ahead ahead) vellumory--inflight)))

(defun vellumory--sharp-reply (tile generation signature reply id)
  "Handle REPLY to the sharp render request ID for TILE, then pump.
Show the raster, rendered for SIGNATURE, if the layout is still GENERATION
and TILE is visible or near; record the costs it reports."
  (remhash id vellumory--inflight)
  (when (eql (vellumory--tile-job tile) id) (setf (vellumory--tile-job tile) nil))
  (let ((result (alist-get 'result reply)))
    (cond
     ((alist-get 'cancelled reply))
     ((alist-get 'error reply)
      (setf (vellumory--tile-failed tile) (list signature))
      (setq vellumory--status (alist-get 'error reply)))
     ((/= generation vellumory--generation))
     (t
      (vellumory--learn-cost result)
      (unless vellumory--rendered (setq vellumory--rendered (make-hash-table :test #'eq :weakness 'key)))
      (puthash tile signature vellumory--rendered)
      (when (memq tile vellumory--visible-and-near)
        (vellumory--show-sharp tile (alist-get 'path result) signature)))))
  (vellumory--pump))

(defun vellumory--request-preview (page rank)
  "Ask the worker for a whole-page preview of PAGE with priority RANK.
It is rendered at `vellumory-preview-scale' and kept across sessions; when
it arrives, the visible and near tiles of PAGE show it."
  (let* ((width (max 48 (round (* vellumory--scale vellumory--width vellumory-preview-scale))))
         (generation vellumory--generation)
         (theme (vellumory--theme-params))
         id)
    (setq id (vellumory--rpc
              ;; Small and wanted on every visit: kept across sessions, on disk.
              "render" `((page . ,page) (width . ,width) (top . 0)
                         ,@(unless (vellumory--confidential-p) '((persist . t)))
                         (bottom . ,(vellumory--page-height page width)) (priority . ,rank)
                         ,@(and theme `((theme . ,theme))))
              (lambda (reply)
                (remhash id vellumory--inflight)
                (when (and (= generation vellumory--generation) (alist-get 'result reply))
                  (puthash page (list :path (alist-get 'path (alist-get 'result reply)) :width width)
                           vellumory--previews)
                  (dolist (tile vellumory--visible-and-near)
                    (when (= page (vellumory--tile-page tile))
                      (vellumory--show-preview tile))))
                (vellumory--pump))))
    (puthash id (list :page page :kind 'preview) vellumory--inflight)))

(defun vellumory--desired ()
  "Ordered work: (KIND . OBJECT) for sharp tiles and page previews.
KIND is `sharp', `preview' or, for a tile no window is near, `ahead'."
  (let* ((moving (vellumory--moving-p))
         (work nil) (previews nil))
    (dolist (tile vellumory--visible)
      (when (vellumory--needs-sharp tile)
        (let ((page (vellumory--tile-page tile)))
          ;; A preview needs the same display list, so it only helps when
          ;; rasterizing, not interpreting, is the expensive part.
          (if (or (not moving) (<= (vellumory--expected-raster-ms tile) vellumory-immediate-budget))
              (push (cons 'sharp tile) work)
            (unless (or (gethash page vellumory--previews) (memq page previews))
              (push page previews))))))
    (setq work (nreverse work))
    ;; Previews come first: they are cheap and cover whole pages at once.
    (setq work (append (mapcar (lambda (page) (cons 'preview page)) (nreverse previews)) work))
    (if moving work
      ;; Idle: prefetch one viewport ahead and half behind (PDF.js, Okular).
      ;; One at a time, the page before and the one after are each a screen away.
      (let* ((ahead (if vellumory--single (max 1.0 (car vellumory-prefetch-screens))
                      (car vellumory-prefetch-screens)))
             (behind (if vellumory--single ahead (cdr vellumory-prefetch-screens)))
             (from (if (> vellumory--direction 0) behind ahead))
             (to (if (> vellumory--direction 0) ahead behind))
             prefetch)
        (dolist (tile (vellumory--collect from to))
          (when (and (not (memq tile vellumory--visible)) (vellumory--needs-sharp tile))
            (push (cons 'sharp tile) prefetch)))
        (append work (nreverse prefetch)
                (mapcar (lambda (tile) (cons 'ahead tile)) (vellumory--ahead)))))))

(defun vellumory--awaited-p ()
  "Whether a tile in view is still to come sharp, and no motion goes on.
The worker prepares one page of a document at a time: a page fetched ahead
in the same moment can come first, and the one in view waits for it."
  (and (not (vellumory--moving-p)) (seq-some #'vellumory--needs-sharp vellumory--visible)))

(defun vellumory--pump ()
  "Cancel unwanted renders and keep the worker's threads busy with the best work."
  (vellumory--pump-1))

(defun vellumory--pump-1 ()
  "Do the work of `vellumory--pump'.
Cancel jobs no longer wanted, request the best work while fewer than one
more than the worker's threads are in flight, update the status, then let
search and thumbnails request theirs.  Nothing is fetched ahead before what
is in view has come."
  (unless vellumory--inflight (setq vellumory--inflight (make-hash-table :test #'eql)))
  (unless vellumory--previews (setq vellumory--previews (make-hash-table :test #'eql)))
  (when (and (process-live-p vellumory--process) vellumory--pages)
    (let* ((work (vellumory--desired))
           (wanted-tiles (make-hash-table :test #'eq))
           (wanted-pages (make-hash-table :test #'eql))
           cancel)
      (dolist (item work)
        (if (memq (car item) '(sharp ahead)) (puthash (cdr item) t wanted-tiles)
          (puthash (cdr item) t wanted-pages)))
      (maphash (lambda (id job)
                 (unless (if (eq (plist-get job :kind) 'sharp)
                             (gethash (plist-get job :tile) wanted-tiles)
                           (gethash (plist-get job :page) wanted-pages))
                   (push id cancel)))
               vellumory--inflight)
      (dolist (id cancel)
        (let ((job (gethash id vellumory--inflight)))
          (when-let* ((tile (plist-get job :tile))) (setf (vellumory--tile-job tile) nil)))
        (remhash id vellumory--inflight))
      (vellumory--cancel cancel)
      (let ((slots (- (1+ vellumory--threads) (hash-table-count vellumory--inflight)))
            (awaited (vellumory--awaited-p))
            (rank 0))
        (dolist (item work)
          (when (> slots 0)
            (pcase-exhaustive item
              (`(sharp . ,tile)
               (unless (or (vellumory--tile-job tile)
                           (and awaited (not (memq tile vellumory--visible))))
                 (vellumory--request-sharp tile rank) (cl-decf slots)))
              ;; One at a time, once there is nothing else to do.
              (`(ahead . ,tile)
               (when (zerop (hash-table-count vellumory--inflight))
                 (vellumory--request-sharp tile rank t) (cl-decf slots)))
              (`(preview . ,page)
               (unless (cl-loop for job being the hash-values of vellumory--inflight
                                thereis (eql (plist-get job :page) page))
                 (vellumory--request-preview page rank) (cl-decf slots))))
            (cl-incf rank))))
      (let ((status (if (cl-loop for job being the hash-values of vellumory--inflight
                                 thereis (not (and (plist-get job :ahead)
                                                   (not (memq (plist-get job :tile) vellumory--visible)))))
                        "Rendering…" "Ready")))
        ;; Shown in the header and mode line, which Emacs keeps as they are
        ;; while no text changes: ask for them anew when the status does.
        (unless (equal status vellumory--status)
          (setq vellumory--status status)
          (force-mode-line-update)))))
  (vellumory--search-pump)
  (vellumory--thumbnail-pump))

(defun vellumory--refresh (&optional force)
  "Recompute visible tiles after any change of window geometry.
With FORCE, recompute them even if the windows show the same rows."
  (vellumory--refresh-1 force)
  ;; What is marked on a page may have changed.
  (when (and force (vellumory--terminal-only-p))
    (with-current-buffer vellumory-terminal--buffer (vellumory-terminal--refresh))))

(defun vellumory--refresh-1 (&optional force)
  "Do the work of `vellumory--refresh', FORCE as there.
Lay out first when there are no rows or the page width, device scale or
margin changed, keeping every window's place."
  (when (and vellumory--pages (vellumory--window))
    (vellumory--note-windows)
    (unless (and (> (length vellumory--rows) 0)
                 (= (vellumory--fit-width) vellumory--width)
                 (= (vellumory--device-scale) vellumory--scale)
                 (= (vellumory--columns) vellumory--columns)
                 (= (max 0 (/ (- (vellumory--body-width) (vellumory--row-width)) 2)) vellumory--margin))
      ;; Every window on the document keeps its place, not only the first.
      (let ((positions (mapcar (lambda (window) (cons window (vellumory--reading-position window)))
                               (vellumory--windows))))
        (vellumory--layout)
        (pcase-dolist (`(,window . ,position) positions)
          (vellumory--restore-position position window))
        (vellumory--content-hscroll)
        (setq force t)))
    ;; Followers first: their rows are part of what is visible.
    (when vellumory-follow-mode (vellumory-follow--align))
    (let ((signature (vellumory--window-signature))
          (position (vellumory--reading-position)))
      (unless (equal position vellumory--last-position)
        (setq vellumory--last-position position)
        (vellumory--update-page)
        ;; Work left for when the motion ends waits on while it goes on.  The
        ;; same rows as before bring none.
        (when vellumory--refine-timer (vellumory--arm-refine)))
      (when (or force (not (equal signature vellumory--geometry)))
        (setq vellumory--geometry signature)
        (let* ((visible (vellumory--collect 0 0))
               (near (vellumory--collect vellumory-retain-screens vellumory-retain-screens))
               (keep (make-hash-table :test #'eq)))
          (dolist (tile near) (puthash tile t keep))
          (dolist (tile vellumory--visible-and-near)
            (unless (gethash tile keep) (vellumory--release-tile tile)))
          ;; Now, as this step draws the window anyway.
          (when (> vellumory--released-bytes vellumory--released-most)
            (vellumory--clear-released))
          (setq vellumory--visible visible vellumory--visible-and-near near)
          (vellumory--trim-previews near)
          (dolist (tile visible)
            (when (vellumory--preview-worth-p tile) (vellumory--show-preview tile))))
        (vellumory--update-page)
        (vellumory--arm-refine)
        (vellumory--pump))))
  (vellumory--update-thumbnails))

(defun vellumory--tick-again (buffer)
  "Schedule the next refresh of BUFFER, should Emacs go on resting.
After as long again as it has rested, but a second at least and half a
minute at most: one a second took 5 ms of processor time each, as long as
a document was open.
By an idle timer, which input puts off: while a document is read nothing
runs between its steps.  On a GTK display a timer whose work is drawn
within a frame before a key or a wheel notch makes the step's picture
wait for the next frame.  Measured with timers twenty times a second: one
that does nothing delays no step, one that updates the mode lines or
refreshes the view delays up to 26 of 30 (13 to 19 ms in place of 5); and
the refresh that ran every second by the clock fell in with steps 0.3 s
apart at every tenth of them."
  (when (timerp vellumory--timer) (cancel-timer vellumory--timer))
  (setq vellumory--timer
        (and-let* ((idle (current-idle-time)))
          (run-with-idle-timer (time-add idle (min 30.0 (max 1.0 (float-time idle))))
                               nil #'vellumory--tick buffer))))

(defvar-local vellumory--looked nil
  "Non-nil once the reading record was told of this document's pages.")

(defun vellumory--look ()
  "Tell the reading record what is read, once the document's pages are known.
Where Emacs has rested before a document opens, as when emacsclient brings
it, the timer of `vellumory--rested' is due within the first redisplay:
loading the record there kept the document off the screen for 20 ms, and
nothing could be noted yet.  The next `vellumory--tick' does it then."
  (when (or vellumory--looked vellumory--pages)
    (setq vellumory--looked t)
    (vellumory-reading-look)))

(defun vellumory--tick (buffer)
  "Refresh BUFFER, and again as Emacs rests on, less and less often.
Hooks report most changes of the view at once; this catches the rest, and
so does a refresh 0.5 s after input stopped (`vellumory--idle-timer'),
which starts these."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unwind-protect (progn (vellumory--refresh) (vellumory--save-position-rested)
                             (unless vellumory--looked (vellumory--look)))
        (when (buffer-live-p buffer) (vellumory--tick-again buffer))))))

(defun vellumory--rested (buffer)
  "Refresh BUFFER, as input has stopped for a moment."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (unwind-protect (progn (vellumory--refresh) (vellumory--look))
        (when (buffer-live-p buffer) (vellumory--tick-again buffer))))))

(defvar-local vellumory--scroll-refresh nil "A refresh is due after a window scrolled.")

(defun vellumory--window-scrolled (window _start)
  "Buffer-local `window-scroll-functions' entry for WINDOW.
Redisplay runs it, so the refresh comes just after, once however many
redisplays scrolled: as soon as notes scroll the document, idle or not."
  (let ((buffer (window-buffer window)))
    (unless (buffer-local-value 'vellumory--scroll-refresh buffer)
      (with-current-buffer buffer (setq vellumory--scroll-refresh t))
      (run-at-time 0 nil (lambda ()
                           (when (buffer-live-p buffer)
                             (with-current-buffer buffer
                               (setq vellumory--scroll-refresh nil)
                               (vellumory--refresh))))))))

(defun vellumory--window-changed (window)
  "Buffer-local `window-size-change-functions' entry for WINDOW.
The refresh places a resized window again (`vellumory--note-windows')."
  (when (buffer-live-p (window-buffer window))
    (with-current-buffer (window-buffer window) (vellumory--refresh))))

(defun vellumory--window-size (window)
  "WINDOW's body size in pixels, (WIDTH . HEIGHT)."
  (cons (window-body-width window t) (window-body-height window t)))

(defun vellumory--newly-shown-p (window)
  "Return non-nil if WINDOW newly shows the document and is not yet placed.
Newly means since the last redisplay: `window-old-buffer' is what it showed
then, nil if created since.  A window restored from a window configuration,
whose old buffer is t, brings its place and does not count."
  (let ((old (window-old-buffer window)))
    (and (not (eq old (current-buffer))) (not (eq old t)) (not (memq window vellumory--placed)))))

(defun vellumory--window-shown (window)
  "Show the document in WINDOW, newly showing it, where it was.
That is where WINDOW last showed it, as `window-prev-buffers' restores a
text buffer's start; for a new window, where the latest window on it is, as
`image-mode' gives a new window the latest one's properties (DocView,
pdf-tools) and a split text window keeps its start; otherwise, if shown
before, where reading last was.  Emacs restores or copies the start, not
the vscroll: up to a strip off."
  (if-let* ((own (car (alist-get window vellumory--window-positions))))
      (vellumory--restore-position own window)
    (if-let* ((latest (car (sort (seq-remove #'vellumory--newly-shown-p
                                             (delq window (vellumory--windows)))
                                 (lambda (a b) (> (window-use-time a) (window-use-time b)))))))
        (vellumory--seek (vellumory--absolute-position latest) window)
      (when vellumory--window-positions
        (vellumory--restore-position vellumory--last-position window)))))

(defun vellumory--recenter-advice (fn &rest args)
  "Call FN, `recenter', with ARGS, except in a window reading a document.
There point is an anchor on a visible strip, not a place in the text, so
centring it only scrolls the page: up to half a window after each of Doom's
window splits, which recenter (`+evil-window-split-a'), and on evil's zz."
  (unless (and (eq (window-buffer) (current-buffer)) (derived-mode-p 'vellumory-mode))
    (apply fn args)))

(defvar vellumory--recenter-advice-due nil
  "Non-nil once the advice on `recenter' is installed or on its way.")

(defun vellumory--advise-recenter ()
  "Put `vellumory--recenter-advice' around `recenter', once Emacs rests.
`recenter' is a primitive: where Emacs compiles natively, advising it
loads the native compiler for a trampoline, which a first document
would otherwise wait for (some 55 ms of loading and garbage collection,
measured with Emacs 31.1).  That is a second from now at the earliest:
Emacs may count as idle already, when no key opened the document.
Without idle time, in batch, at once."
  (unless vellumory--recenter-advice-due
    (setq vellumory--recenter-advice-due t)
    (let ((install (lambda () (advice-add 'recenter :around #'vellumory--recenter-advice))))
      (if noninteractive
          (funcall install)
        (run-with-timer 1 nil (lambda () (run-with-idle-timer 0.5 nil install)))))))

(defun vellumory--window-buffer-changed (window)
  "Buffer-local `window-buffer-change-functions' entry for WINDOW."
  (when (buffer-live-p (window-buffer window))
    (with-current-buffer (window-buffer window) (vellumory--note-windows))))

(defun vellumory--cursor-rests (&rest _)
  "Stop the cursor's blinking while the selected window shows a document.
A page has no cursor.  Its blinking still is a timer twice a second for
ten blinks after every command.  With the saving of the position, which
ran at the same moment, it made the first key after two seconds of rest
a frame late; how much of that was the blinking alone was not measured.
Elsewhere the cursor blinks as before."
  (when (bound-and-true-p blink-cursor-mode)
    (if (with-current-buffer (window-buffer (selected-window))
          (and (derived-mode-p 'vellumory-mode) (null cursor-type)))
        (blink-cursor-suspend)
      (blink-cursor-check))))

(defun vellumory--windows-left (frame)
  "Default `window-buffer-change-functions' entry for FRAME.
A window of FRAME that showed a document and shows another buffer now is
no longer one the document was placed in: when the document returns to
it, it newly shows it.  Without this a window kept that mark from the
moment the document opened until something refreshed it, and a document
that left and returned before that got neither its place nor its sidebar."
  (dolist (window (window-list frame 'never))
    (let ((old (window-old-buffer window)))
      (when (and (buffer-live-p old) (not (eq old (window-buffer window)))
                 (memq window (buffer-local-value 'vellumory--placed old)))
        (with-current-buffer old (setq vellumory--placed (delq window vellumory--placed)))))))

(defun vellumory--reads-as-text-p (window)
  "Non-nil if WINDOW is to show this document as text, not as pages.
It is in a text terminal, or narrower than `vellumory-reflow-narrow-width'
columns."
  (or (not (vellumory--shows-pages-p window))
      (and vellumory-reflow-narrow-width (< (window-body-width window) vellumory-reflow-narrow-width))))

(defun vellumory--narrow-window-reflow (window)
  "Show the document reflowed in WINDOW if `vellumory--reads-as-text-p'.
A text terminal that draws images gets the pages, as `vellumory-terminal'.
Before the worker has named its pages there is nothing to show yet; the
reply to opening it calls this again."
  (when (and vellumory--pages (window-live-p window) (vellumory--reads-as-text-p window))
    (let ((buffer (current-buffer)))
      (run-at-time 0 nil (lambda ()
                           (when (and (window-live-p window) (eq (window-buffer window) buffer))
                             (with-current-buffer buffer
                               (if (and (not (vellumory--shows-pages-p window)) (vellumory-terminal--draws-p window))
                                   (vellumory-terminal window)
                                 (vellumory-reflow window t)))))))))

(defun vellumory--note-windows ()
  "Place windows newly showing the document, and remember where all show it.
Run by the refresh, before anything reads where windows are (a refresh after
`switch-to-buffer' comes before the redisplay), and buffer-locally by
`window-buffer-change-functions' (a redisplay without a refresh)."
  (when (and vellumory--pages (> (length vellumory--rows) 0))
    (let ((windows (vellumory--windows)))
      ;; Placed once: later moves before the next redisplay (a keyboard
      ;; macro's) stand.
      (setq vellumory--placed (seq-filter (lambda (window) (and (window-live-p window)
                                                                (not (eq (window-old-buffer window) (current-buffer)))))
                                          vellumory--placed))
      (dolist (window windows)
        (let ((record (alist-get window vellumory--window-positions)))
          (cond ((vellumory--newly-shown-p window)
                 (vellumory--window-shown window)
                 (vellumory--replace-lost)
                 (push window vellumory--placed)
                 ;; Back in a frame: with the sidebar it left with.
                 (with-selected-window window (vellumory--sidebar-return)))
                ;; Resized since: a resize never moves the place, but Emacs may
                ;; have (`delete-other-windows' recomputes the start and resets
                ;; the vscroll, window.c); placing it again also keeps point on
                ;; a row a shorter window shows, or redisplay would scroll to it.
                ((and (car record) (not (equal (cdr record) (vellumory--window-size window))))
                 (vellumory--restore-position (car record) window)))))
      (setq vellumory--window-positions
            (append (mapcar (lambda (window) (cons window (cons (vellumory--reading-position window)
                                                                (vellumory--window-size window))))
                            windows)
                    (seq-filter (lambda (entry) (and (window-live-p (car entry)) (not (memq (car entry) windows))))
                                vellumory--window-positions))))))

(defun vellumory--arm-refine ()
  "Pump this buffer's work again once `vellumory-refine-delay' has passed.
Arming it again restarts the wait.  `vellumory--refine-timer' is nil when none
is due: a timer without work costs as much as one with, as Emacs draws the
frame anew after it."
  (when (timerp vellumory--refine-timer) (cancel-timer vellumory--refine-timer))
  (let ((buffer (current-buffer)))
    (setq vellumory--refine-timer
          (run-with-timer (+ vellumory-refine-delay 0.01) nil
                          (lambda ()
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (setq vellumory--refine-timer nil)
                                (vellumory--pump))))))))

(defun vellumory--update-page ()
  "Run `vellumory-page-change-functions' if the page in view changed."
  (let ((page (alist-get 'page vellumory--last-position)))
    (unless (equal page vellumory--current-page)
      (setq vellumory--current-page page)
      (run-hook-with-args 'vellumory-page-change-functions page))))

;;;; Scrolling

(defun vellumory--absolute-position (&optional window)
  "Return how far WINDOW is scrolled, in pixels from the top of the layout.
WINDOW defaults to this buffer's window; without one, return 0."
  (let* ((window (or window (vellumory--window)))
         (row (and window (vellumory--row-at (window-start window)))))
    (if row (+ (vellumory--row-offset row) (window-vscroll window t)) 0)))

(defun vellumory--seek (offset &optional window)
  "Scroll WINDOW to OFFSET pixels from the top of the layout.
OFFSET is kept within the layout, point goes to a fully visible row, and
the new place is recorded for `vellumory--note-windows'.  WINDOW defaults to
this buffer's window."
  ;; Every move of the view, by a command or not (animation frames, follow
  ;; mode, Lisp): keep collection out of the redisplay that shows it.
  (vellumory--defer-gc)
  (let* ((window (or window (vellumory--window)))
         (count (length vellumory--rows)))
    (when (and window (> count 0))
      (let* ((end (vellumory--total-height))
             (offset (round (if vellumory--single
                                (let ((bounds (vellumory--page-bounds offset window)))
                                  (max (car bounds) (min offset (cdr bounds))))
                              (max 0 (min offset (max 0 (- end (window-body-height window t))))))))
             (lo 0) (hi count))
        (while (< (1+ lo) hi)
          (let ((mid (/ (+ lo hi) 2)))
            (if (<= (vellumory--row-offset (aref vellumory--rows mid)) offset)
                (setq lo mid) (setq hi mid))))
        (let* ((row (aref vellumory--rows lo))
               (vscroll (- offset (vellumory--row-offset row)))
               (point-row (if (and (> vscroll 0) (< (1+ lo) count)
                                   (< (- (vellumory--row-offset (aref vellumory--rows (1+ lo))) offset)
                                      (window-body-height window t)))
                              (aref vellumory--rows (1+ lo)) row)))
          ;; Keep point on a fully visible row. Otherwise redisplay scrolls the
          ;; partially clipped row back into view, losing the pixel position.
          (set-window-point window (vellumory--row-position point-row))
          (set-window-start window (vellumory--row-position row) t)
          (set-window-vscroll window vscroll t)
          ;; The window's place now, at its size now: a later resize alone
          ;; puts it back here (`vellumory--note-windows').
          (setf (alist-get window vellumory--window-positions)
                (cons (vellumory--reading-position window) (vellumory--window-size window))))))))

(defun vellumory--spread-bounds (page window)
  "Where WINDOW may start while it shows the spread of PAGE: (FIRST . LAST).
Both are layout offsets; they are equal when the spread fits the window.
The book view centres a spread lower than the window: it then starts above
the spread's top."
  (let* ((pages (vellumory--spread-pages page))
         (height (apply #'max (mapcar #'vellumory--page-height pages)))
         (body (window-body-height window t))
         ;; Lines the minibuffer takes for a moment do not move the pages.
         (usual (if (and vellumory--book-view (eq window (vellumory--window))) (vellumory--body-height) body))
         (top (- (vellumory--page-offset (car pages))
                 (if vellumory--book-view (max 0 (/ (- usual height) 2)) 0))))
    (cons top (max top (- (+ (vellumory--page-offset (car pages)) height) body)))))

(defun vellumory--row-near (offset)
  "Return the row at OFFSET, pixels from the top of the layout.
With one page at a time an OFFSET in the gap between two pages belongs to
the nearer one, whose first or last row is returned."
  (let ((lo 0) (hi (length vellumory--rows)))
    (while (< (1+ lo) hi)
      (let ((mid (/ (+ lo hi) 2)))
        (if (<= (vellumory--row-offset (aref vellumory--rows mid)) offset) (setq lo mid) (setq hi mid))))
    (let ((row (aref vellumory--rows lo)))
      ;; By this layout's gap: the view may have been left since.
      (if (and vellumory--gap (> vellumory--gap vellumory-page-gap)
               (vellumory--row-gap row) (< (1+ lo) (length vellumory--rows))
               (or (= lo 0) (> (* 2 (- offset (vellumory--row-offset row))) (vellumory--row-height row))))
          (aref vellumory--rows (1+ lo))
        row))))

(defun vellumory--page-bounds (offset window)
  "The `vellumory--spread-bounds' in WINDOW of the page at OFFSET.
An OFFSET in the gap between two pages belongs to the nearer one."
  (vellumory--spread-bounds (vellumory--row-page (vellumory--row-near offset)) window))

(defun vellumory--scroll-target (origin pixels window)
  "The offset that scrolling WINDOW by PIXELS from ORIGIN leads to.
With one page at a time that is on the same page, up to its edge; from the
edge it is the start of the next page, or the end of the one before."
  (if (not (and vellumory--single (> (length vellumory--rows) 0)))
      (+ origin pixels)
    (let* ((bounds (vellumory--page-bounds origin window))
           (page (vellumory--row-page (vellumory--row-near (vellumory--absolute-position window))))
           (turn (cond ((and (> pixels 0) (>= origin (cdr bounds))) 1)
                       ((and (< pixels 0) (<= origin (car bounds))) -1)))
           (next (and turn (vellumory--step-page page turn))))
      (cond ((not turn) (max (car bounds) (min (+ origin pixels) (cdr bounds))))
            ;; Nothing after the last page or before the first.
            ((memq next (vellumory--spread-pages page)) origin)
            (t (setq vellumory--turned (float-time))
               (let ((there (vellumory--spread-bounds next window)))
                 (if (> turn 0) (car there) (cdr there))))))))

(declare-function vellumory-book-turning "vellumory-book" (turn))
(autoload 'vellumory-book-turning "vellumory-book")

(defun vellumory--turning (turn)
  "Call TURN, which may turn the page; the book view shows it going over."
  (if (and vellumory--book-view (eq (current-buffer) (window-buffer))) (vellumory-book-turning turn)
    (funcall turn)))

(defun vellumory-scroll (pixels)
  "Scroll continuously by PIXELS.
With one page at a time, stop at the page's edge, and turn the page there."
  (interactive "nPixels: ")
  (vellumory--stop-animation)
  (vellumory--note-motion pixels)
  (vellumory--turning
   (lambda ()
     (when-let* ((window (vellumory--window)))
       (vellumory--seek (vellumory--scroll-target (vellumory--absolute-position window) pixels window) window))
     (vellumory--refresh))))

(defun vellumory--at-edge-p (pixels)
  "Non-nil if scrolling by PIXELS starts from the page's edge in that direction."
  (when-let* ((window (vellumory--window)) ((> (length vellumory--rows) 0)))
    (let* ((origin (vellumory--absolute-position window))
           (bounds (vellumory--page-bounds origin window)))
      (if (> pixels 0) (>= origin (cdr bounds)) (<= origin (car bounds))))))

(defun vellumory--stop-animation ()
  "Stop this buffer's scroll animation, if any."
  (when (timerp vellumory--animation) (cancel-timer vellumory--animation))
  (setq vellumory--animation nil))

(defun vellumory--animate (pixels)
  "Scroll by PIXELS, animated when `vellumory-smooth-scroll' is non-nil."
  (if (or (not vellumory-smooth-scroll) (not (display-graphic-p)) executing-kbd-macro noninteractive
          ;; A page is turned at once, not slid to across the gap.
          (and vellumory--single (vellumory--at-edge-p pixels)))
      (vellumory-scroll pixels)
    (let* ((buffer (current-buffer)) (window (selected-window))
           (origin (vellumory--absolute-position window))
           ;; The same way again before the last scroll arrived: from where that
           ;; leads, or its rest would be lost and quick presses fall short.
           (pending (and (timerp vellumory--animation) (eq (car vellumory--animation-target) window)
                         (cdr vellumory--animation-target)))
           (from (if (and pending (> (* pixels (- pending origin)) 0)) pending origin))
           (target (vellumory--scroll-target from pixels window)) (start (float-time)))
      (vellumory--stop-animation)
      (setq vellumory--animation-target (cons window target))
      (vellumory--note-motion pixels)
      (setq vellumory--animation
            (run-with-timer
             0 (/ 1.0 120)
             (lambda ()
               (if (not (and (buffer-live-p buffer) (window-live-p window)
                             (eq (window-buffer window) buffer)))
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer (vellumory--stop-animation)))
                 (with-current-buffer buffer
                   (let* ((u (min 1.0 (/ (- (float-time) start) vellumory-smooth-scroll-duration)))
                          (eased (- 1 (expt (- 1 u) 3))))
                     (setq vellumory--last-motion (float-time))
                     (vellumory--seek (+ origin (* eased (- target origin))) window)
                     (when (>= u 1.0) (vellumory--stop-animation))
                     (vellumory--refresh))))))))))

(defun vellumory-scroll-down (&optional count)
  "Scroll forward by COUNT small steps."
  (interactive "p") (vellumory-scroll (* 64 (or count 1))))
(defun vellumory-scroll-up (&optional count)
  "Scroll backward by COUNT small steps."
  (interactive "p") (vellumory-scroll (* -64 (or count 1))))
(defun vellumory--screen-height ()
  "Pixels of a screen: the window, or all of them in `vellumory-follow-mode'."
  (if vellumory-follow-mode (vellumory-follow--screen-height) (window-body-height nil t)))
(defun vellumory-next-screen ()
  "Scroll forward by most of a screen." (interactive)
  (vellumory--animate (round (* .88 (vellumory--screen-height)))))
(defun vellumory-previous-screen ()
  "Scroll backward by most of a screen." (interactive)
  (vellumory--animate (round (* -.88 (vellumory--screen-height)))))
(defun vellumory-half-screen-down ()
  "Scroll forward by half a screen." (interactive)
  (vellumory--animate (round (* .5 (vellumory--screen-height)))))
(defun vellumory-half-screen-up ()
  "Scroll backward by half a screen." (interactive)
  (vellumory--animate (round (* -.5 (vellumory--screen-height)))))

(defun vellumory--turns-sideways-p ()
  "Non-nil if moving left or right turns the page.
So it does in the book view while the spread is no wider than the window."
  (and vellumory--book-view (= (window-hscroll) 0) (<= (vellumory--row-width) (vellumory--body-width))))

(defun vellumory--turn-sideways (side count)
  "Turn COUNT pages, or spreads, to SIDE, `left' or `right'.
Forward is to the right, but in a document read from right to left."
  (setq vellumory--turned (float-time))
  (if (eq (eq side 'right) (not vellumory--rtl)) (vellumory-next-page count) (vellumory-previous-page count)))

(defun vellumory-scroll-left (&optional count)
  "Scroll the page view left by COUNT steps.
In the book view, turn to the page on the left when nothing is hidden there."
  (interactive "p")
  (if (vellumory--turns-sideways-p) (vellumory--turn-sideways 'left (or count 1))
    (set-window-hscroll nil (max 0 (- (window-hscroll) (* 4 (or count 1)))))
    (vellumory--refresh)))
(defun vellumory-scroll-right (&optional count)
  "Scroll the page view right by COUNT steps.
In the book view, turn to the page on the right when nothing is hidden there."
  (interactive "p")
  (if (vellumory--turns-sideways-p) (vellumory--turn-sideways 'right (or count 1))
    (set-window-hscroll nil (+ (window-hscroll) (* 4 (or count 1))))
    (vellumory--refresh)))

(defun vellumory--push-turns-p (delta)
  "Note a trackpad's movement by DELTA pixels at a page's edge.
Return non-nil if it turns the page.  One push of the fingers, with its
momentum, turns one page at most, and none if it scrolled there: after that
it takes a new push, one after a pause."
  (let ((now (float-time)))
    (when (>= (- now vellumory--wheeled) vellumory--wheel-pause) (setq vellumory--push 0.0))
    (setq vellumory--wheeled now)
    (when (and vellumory--push (>= (abs (cl-incf vellumory--push delta)) vellumory--push-pixels))
      (setq vellumory--push nil)
      t)))

(defun vellumory-wheel (event)
  "Scroll by pixel deltas from EVENT, with a fallback for discrete wheels."
  (interactive "e")
  (let ((window (posn-window (event-start event))))
    (when (windowp window)
      (with-selected-window window
        (if (memq (event-basic-type event) '(wheel-left wheel-right))
            (let ((left (eq (event-basic-type event) 'wheel-left)) (precise (nth 4 event)))
              ;; As up and down: a swipe turns one page.
              (when (or (not (vellumory--turns-sideways-p))
                        (if (car-safe precise)
                            (vellumory--push-turns-p (* (if left -1 1) (abs (car precise))))
                          (>= (- (float-time) vellumory--turned) vellumory--wheel-pause)))
                (if left (vellumory-scroll-left) (vellumory-scroll-right))))
          (let* ((precise (nth 4 event))
                 (pixels
                  (if precise
                      ;; Emacs precision events use negative deltas for moving down
                      ;; the document. Retain fractional pixels from smooth trackpads.
                      (let* ((delta (- vellumory--wheel-remainder (cdr precise)))
                             (pixels (truncate delta)))
                        (setq vellumory--wheel-remainder (- delta pixels))
                        pixels)
                    ;; One distance per notch, however fast they come: quick notches
                    ;; arrive as double and triple events, and multiplying by their
                    ;; count overshot fivefold, onto pages not rendered yet.
                    (* (if (memq (event-basic-type event) '(wheel-up mouse-4)) -1 1)
                       (or vellumory-wheel-step
                           (round (expt (window-body-height nil t) (/ 2.0 3)))))))
                 ;; One push of a trackpad, with its momentum, must not run
                 ;; through several pages: at the edge it takes a new push, and
                 ;; a notched wheel turns no page right after another.
                 (held (and vellumory--single
                            (vellumory--at-edge-p pixels)
                            (if precise (not (vellumory--push-turns-p pixels))
                              (< (- (float-time) vellumory--turned) vellumory--wheel-pause)))))
            (unless held
              (when (and precise (/= pixels 0)) (setq vellumory--wheeled (float-time) vellumory--push nil))
              (vellumory-scroll pixels))))))))

(defun vellumory-wheel-zoom (event)
  "Zoom with the wheel EVENT, keeping the document point under the pointer fixed."
  (interactive "e")
  (let* ((posn (event-start event)) (window (posn-window posn)))
    (when (windowp window)
      (with-selected-window window
        (let ((factor (if (memq (event-basic-type event) '(wheel-up mouse-4)) 1.1 (/ 1.1))))
          (vellumory--set-zoom (* vellumory--zoom factor) (cdr (posn-x-y posn))))))))

(defvar-local vellumory--pinch-zoom nil "The zoom when the pinch in progress began.")

(defun vellumory-pinch (event)
  "Zoom with a pinch EVENT of a trackpad, keeping the point under it fixed."
  (interactive "e")
  (pcase-let ((`(,_ ,posn ,dx ,dy ,scale ,angle) event))
    (when (windowp (posn-window posn))
      (with-selected-window (posn-window posn)
        ;; The scale counts from the start of the pinch, whose first event
        ;; alone has no movement and no turn (as in `text-scale-pinch').
        (when (or (null vellumory--pinch-zoom) (and (zerop dx) (zerop dy) (zerop angle)))
          (setq vellumory--pinch-zoom vellumory--zoom))
        (let ((zoom (* vellumory--pinch-zoom scale)))
          ;; With the next event already here, only that one is shown.
          (unless (or (input-pending-p) (< (abs (- (/ zoom vellumory--zoom) 1)) 0.005))
            (vellumory--set-zoom zoom (cdr (posn-x-y posn)))))))))

;;;; Positions

(defun vellumory--reading-position (&optional window)
  "Return the reading position of WINDOW, or nil without a window or rows.
That is an alist of the zero-based page of the row at the window start,
the y offset into it in PDF points, and the zoom.  WINDOW defaults to this
buffer's window; without one, it is the place a text terminal shows."
  (if (and (null window) (vellumory--terminal-only-p)) vellumory--last-position
    (when-let* ((window (or window (vellumory--window)))
                ((> (length vellumory--rows) 0))
                (offset (vellumory--absolute-position window))
                (row (vellumory--row-near offset)))
      (let ((page (vellumory--row-page row)))
        `((page . ,page)
          ;; Above its page, a spread the book view centres is at its top.
          (y . ,(* (vellumory--points-per-pixel page)
                   (+ (vellumory--row-top row) (max 0 (- offset (vellumory--row-offset row))))))
          (zoom . ,vellumory--zoom))))))

(defun vellumory--terminal-only-p ()
  "Non-nil if this document's pages show in text terminals only."
  (and (bound-and-true-p vellumory-terminal--buffer) (buffer-live-p vellumory-terminal--buffer)
       (get-buffer-window vellumory-terminal--buffer t) (not (vellumory--window))))

(defun vellumory--page-offset (page)
  "Return the layout offset in pixels of the first row of PAGE."
  (vellumory--row-offset (aref vellumory--rows (aref vellumory--page-rows page))))

(defun vellumory--offset-of (page y)
  "Absolute layout offset of point Y (PDF points) on PAGE."
  (+ (vellumory--page-offset page) (round (/ y (vellumory--points-per-pixel page)))))

(cl-defun vellumory--restore-position (position &optional window)
  "Scroll WINDOW to POSITION, as `vellumory--reading-position' returns it.
A page outside the document is clamped to it.  WINDOW defaults to this
buffer's window; without one, as in a text terminal, POSITION is kept for
the window or the text that shows the document next."
  (when (and position vellumory--pages (> (length vellumory--page-rows) 0))
    (let* ((page (max 0 (min (1- (length vellumory--pages)) (or (alist-get 'page position) 0))))
           ;; A link can name the height as a share of the page, not known before.
           (y (if-let* ((share (alist-get 'y-share position)))
                  (* share (alist-get 'height (aref vellumory--pages page)))
                (or (alist-get 'y position) 0)))
           (position (if (alist-get 'y-share position)
                         `((y . ,y) ,@(seq-remove (lambda (entry) (memq (car entry) '(y y-share))) position))
                       position))
           (offset (vellumory--offset-of page y)))
      (unless (or window (vellumory--window))
        (setq vellumory--last-position `((page . ,page) ,@(assq-delete-all 'page (copy-alist position))))
        (when (vellumory--terminal-only-p) (vellumory-terminal--follow) (cl-return-from vellumory--restore-position)))
      ;; The top of a spread the book view centres is shown from above it.
      (when-let* ((vellumory--book-view)
                  (window (or window (vellumory--window)))
                  ((= offset (vellumory--page-offset page))))
        (setq offset (car (vellumory--spread-bounds page window))))
      (vellumory--seek offset window))))

(defun vellumory--state-file (&optional key)
  "Return the file in `vellumory-state-directory' holding a position for KEY.
It is named by the SHA-256 hash of KEY, by default the visited file or
else the file the worker reads."
  (expand-file-name (concat (secure-hash 'sha256 (or key vellumory--source-file buffer-file-name
                                                     vellumory--file))
                            ".json")
                    vellumory-state-directory))

(defun vellumory--state-keys ()
  "The keys a position is kept under, for `vellumory--state-file'.
First nil, the file's name: a document changed by an edit or by LaTeX keeps
its place.  Then the content's hash, once known: so does a renamed copy.
Not of a document Emacs decrypted: the hash would tell which it is."
  (if (and vellumory--hash (not vellumory--private-directory)) (list nil vellumory--hash) (list nil)))

(defun vellumory--theme-state ()
  "The page colours chosen for this one document, as an alist to save.
Nil while the document follows `vellumory-theme'."
  (and (local-variable-p 'vellumory-theme)
       `((theme . ,(symbol-name (or vellumory-theme 'original))))))

(defun vellumory--adopt-saved-theme (position)
  "Take the page colours saved with POSITION for this document, if any.
Without them the document follows `vellumory-theme'."
  (pcase (alist-get 'theme position)
    ("original" (setq-local vellumory-theme nil))
    ((and name (or "tint" "invert" "auto")) (setq-local vellumory-theme (intern name))))
  (setq vellumory-night-mode (eq vellumory-theme 'invert)))

(defun vellumory--view-state ()
  "The view and page direction chosen for this one document, as an alist to save.
With it whether the zoom is one of the book view."
  (append (and vellumory--book-view '((zoom_of . "book")))
          (and vellumory--view-chosen
               `((book . ,(if vellumory--book-view (symbol-name vellumory--spread) "off"))))
          (and vellumory--direction-chosen `((direction . ,(if vellumory--rtl "R2L" "L2R"))))))

(defun vellumory--adopt-saved-view (position)
  "Take the view and page direction saved with POSITION for this document, if any.
Return POSITION, without its zoom when that was one of the other view."
  (pcase (alist-get 'direction position)
    ((and direction (or "L2R" "R2L"))
     (setq vellumory--rtl (equal direction "R2L") vellumory--direction-chosen t)))
  (pcase (alist-get 'book position)
    ((and spread (or "book" "pairs"))
     (vellumory--enter-book-view (intern spread))
     (setq vellumory--view-chosen t))
    ("off" (when vellumory--book-view (vellumory--leave-book-view))
     (setq vellumory--view-chosen t)))
  (if (eq (equal (alist-get 'zoom_of position) "book") (and vellumory--book-view t)) position
    (assq-delete-all 'zoom (copy-alist position))))

(defun vellumory--save-position (&optional quick)
  "Save the reading position for this file and for its content hash.
With it the page colours and the view, when they were chosen for this
document alone.
Each state file is written whole and renamed into place.
A file system such as ext4 writes to the disk at once what replaces a
file, and the caller waits: 12 ms, 60 at times.  With QUICK the file's
own state is removed first, which takes under 1 ms.  Should Emacs or the
machine stop just then, the state kept for the content is still there, as
it was last saved: QUICK leaves that alone."
  (when (and vellumory--file vellumory--pages)
    (when-let* ((position (or (vellumory--reading-position) vellumory--last-position)))
      (make-directory vellumory-state-directory t)
      (set-file-modes vellumory-state-directory #o700)
      (let ((json (json-serialize (append (seq-remove (lambda (entry)
                                                        ;; As they were when the place was read.
                                                        (memq (car entry) '(theme book direction zoom_of)))
                                                      position)
                                          (vellumory--theme-state) (vellumory--view-state)
                                          `((confidential . ,(if (vellumory--confidential-p) t :false))
                                            (hash . ,(or (cadr (vellumory--state-keys)) "")))))))
        (dolist (key (if quick (list nil) (vellumory--state-keys)))
          (let ((temporary (make-temp-file (expand-file-name ".position-" vellumory-state-directory)))
                (file (vellumory--state-file key)))
            (unwind-protect
                (progn
                  ;; Appended to the empty file: truncating it counts as replacing.
                  (let ((coding-system-for-write 'no-conversion)) (write-region json nil temporary t 'quiet))
                  (when quick (delete-file file))
                  (rename-file temporary file t))
              (when (file-exists-p temporary) (delete-file temporary)))))))))

(defun vellumory--save-position-rested ()
  "Save the reading position if Emacs has rested two seconds and it changed.
Called by the refresh that runs while Emacs rests: no timer of its own, which
at a round idle time meets the cursor's blinking and whatever else waits
for that moment, and a key that comes then is shown a frame late.
Nor does it wait for the disk, which would hold up such a key: the save
is a quick one, see `vellumory--save-position'."
  (when-let* ((idle (current-idle-time))
              ((>= (float-time idle) 2))
              (vellumory--file) (vellumory--pages)
              (state (list (or (vellumory--reading-position) vellumory--last-position)
                           (vellumory--theme-state) (vellumory--view-state)))
              ((not (equal state vellumory--state-saved))))
    ;; Emacs 29 waits for the disk by itself, unless told not to.
    (let ((write-region-inhibit-fsync t)) (vellumory--save-position t))
    (setq vellumory--state-saved state)))

(defun vellumory--save-positions ()
  "Save the reading position of every open document.
Quitting Emacs runs no `kill-buffer-hook', and the position may not have
been saved since the last movement."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'vellumory-mode)
        (ignore-errors (vellumory--save-position))))))

(add-hook 'kill-emacs-hook #'vellumory--save-positions)

(defun vellumory--load-position ()
  "Position saved for this file, or for identical content saved elsewhere."
  (cl-loop for key in (vellumory--state-keys)
           thereis
           (condition-case nil
               (let* ((file (vellumory--state-file key)) ; named after this buffer's file
                      (position (with-temp-buffer
                                  (insert-file-contents file)
                                  (json-parse-buffer :object-type 'alist)))
                      (page (alist-get 'page position))
                      (y (alist-get 'y position))
                      (zoom (alist-get 'zoom position)))
                 (when (and (natnump page) (numberp y) (<= 0 y 1e9)
                            (numberp zoom) (<= .1 zoom 8.0))
                   (assq-delete-all 'confidential (assq-delete-all 'hash position))))
             (error nil))))

;;;; Navigation commands

(declare-function vellumory--place "vellumory-select" ())
(declare-function vellumory--at-place-p "vellumory-select" (place))
(declare-function vellumory--remember-position "vellumory-select" (&optional place))

(defun vellumory-goto-page (page)
  "Jump to one-based PAGE; \\<vellumory-mode-map>\\[vellumory-history-back] returns."
  (interactive (list (if (and current-prefix-arg (not (consp current-prefix-arg)))
                         (prefix-numeric-value current-prefix-arg)
                       (read-number "Page: " (1+ (or vellumory--current-page 0))))))
  (let ((before (vellumory--place)))
    (vellumory--show-page page)
    (unless (or (null before) (vellumory--at-place-p before))
      (vellumory--remember-position before))))

(defun vellumory--show-page (page)
  "Show one-based PAGE from its top, as turning pages does: not a jump."
  (unless (and vellumory--pages (<= 1 page (length vellumory--pages))) (user-error "Page outside document"))
  (vellumory--stop-animation)
  ;; A jump is not continuous motion: render the destination sharp at once.
  (setq vellumory--last-motion 0.0)
  (vellumory--restore-position `((page . ,(1- page)) (y . 0)))
  (vellumory--refresh t)
  (vellumory--await-sharp))

(defun vellumory--wayland-p ()
  "Whether the selected frame is on a Wayland display."
  (and (eq (framep (selected-frame)) 'pgtk)
       (fboundp 'pgtk-backend-display-class)
       (equal (pgtk-backend-display-class) "GdkWaylandDisplay")))

(defun vellumory--await-sharp ()
  "Wait for the sharp tiles of the page just shown, as `vellumory-jump-wait' says."
  (when (and vellumory-jump-wait (vellumory--wayland-p) (process-live-p vellumory--process))
    (let ((deadline (+ (float-time) vellumory-jump-wait)))
      (while (and (< (float-time) deadline)
                  (not (input-pending-p))
                  (seq-some #'vellumory--needs-sharp vellumory--visible))
        (accept-process-output vellumory--process 0.002)))))

(defun vellumory-first-page () "Go to the first page." (interactive) (vellumory-goto-page 1))
(defun vellumory-last-page () "Go to the last page." (interactive)
  (vellumory-goto-page (length vellumory--pages)))
(defun vellumory--spread-pages (page)
  "The pages laid out beside PAGE, PAGE included."
  (or (and (< page (length vellumory--spread-of)) (aref vellumory--spread-of page)) (list page)))

(defun vellumory--step-page (page steps)
  "First page of the spread STEPS spreads after (or, negative, before) PAGE's."
  (let ((last (1- (length vellumory--pages))))
    (dotimes (_ (abs steps) page)
      (let ((spread (vellumory--spread-pages page)))
        (setq page (if (> steps 0) (min last (1+ (car (last spread))))
                     (car (vellumory--spread-pages (max 0 (1- (car spread)))))))))))

(defun vellumory-next-page (&optional count)
  "Go forward COUNT pages, or COUNT spreads when pages are side by side." (interactive "p")
  (vellumory--turning
   (lambda () (vellumory--show-page (1+ (vellumory--step-page (or vellumory--current-page 0) (or count 1)))))))
(defun vellumory--require-pages ()
  "Say so if the document has no pages yet."
  (unless (and vellumory--pages (> (length vellumory--rows) 0)) (user-error "The document is still opening")))

(defun vellumory-previous-page (&optional count)
  "Go back COUNT pages (or spreads), or to the top of the current one.
The top, when the window is below it and COUNT is 1."
  (interactive "p")
  (vellumory--require-pages)
  (let* ((position (vellumory--reading-position))
         (page (car (vellumory--spread-pages (alist-get 'page position)))))
    (vellumory--turning
     (lambda ()
       (vellumory--show-page (1+ (if (and (= (or count 1) 1) (> (alist-get 'y position) 1)) page
                                   (vellumory--step-page page (- (or count 1))))))))))

(defvar-local vellumory--spread-anchor nil
  "(PAGE . SHOWN): the page read when the pairing changed, and the one then first.
Both zero-based.  Changed back from there, the same pages are open again.")

(defun vellumory-cycle-spread ()
  "Lay out single pages, book spreads (first page alone) or pairs, in turn.
In the book view, choose whether the first page is alone, as a cover."
  (interactive)
  (vellumory-set-spread (pcase vellumory--spread ('nil 'book) ('book 'pairs) (_ (and vellumory--book-view 'book)))))

(defun vellumory-set-spread (spread)
  "Lay out this document's pages as SPREAD says.
nil is single pages, `book' the first page alone and then 2–3, 4–5, `pairs'
1–2, 3–4.  The book view has two pages in any case: nil is `pairs' there."
  (vellumory--require-pages)
  (setq vellumory--spread (if vellumory--book-view (or spread 'pairs) spread))
  (when vellumory--book-view (setq vellumory--view-chosen t))
  (let* ((first (lambda () (alist-get 'page (vellumory--reading-position))))
         (page (funcall first))
         (read (if (and page (eql page (cdr vellumory--spread-anchor))) (car vellumory--spread-anchor) page)))
    (vellumory--layout-preserving)
    (when (and read vellumory--book-view)
      (vellumory--restore-position `((page . ,read)))
      (vellumory--refresh)
      (setq vellumory--spread-anchor (cons read (funcall first)))))
  (message "%s" (if vellumory--book-view
                    (if (eq vellumory--spread 'book) "The first page is alone, then 2–3" "Pages 1–2, then 3–4")
                  (pcase vellumory--spread ('nil "Single pages") ('book "Two pages, as a book opens")
                         (_ "Two pages, in pairs")))))

(defun vellumory--enter-book-view (&optional spread)
  "Show this document in the book view from its next layout on.
SPREAD, `book' or `pairs', says how its pages pair up; by default as they do
now, or after `vellumory-book-cover'."
  (unless vellumory--book-view
    (setq vellumory--book-before (list vellumory--spread vellumory--single vellumory--zoom)))
  (when vellumory--content-fit
    (dolist (window (vellumory--windows)) (set-window-hscroll window 0))
    (setq vellumory--content-fit nil))
  (setq vellumory--spread (or spread vellumory--spread (if vellumory-book-cover 'book 'pairs))
        vellumory--single t
        vellumory--zoom 1.0
        vellumory--book-view 'page))

(defun vellumory--leave-book-view ()
  "Show this document as before the book view from its next layout on."
  (pcase-setq `(,vellumory--spread ,vellumory--single ,vellumory--zoom) vellumory--book-before)
  (setq vellumory--book-view nil vellumory--book-before nil))

(defun vellumory-toggle-book-view ()
  "Read this document like an open book, or as before again.
The book view shows one spread at a time, both pages whole, as large as the
window allows and centred, and turns it as a book's: \\<vellumory-mode-map>\
\\[vellumory-next-screen], \\[vellumory-next-page] and \\[vellumory-scroll-right], a
turn of the wheel, a swipe or a click beside the pages.  The first page is
alone, as a cover; \\[vellumory-cycle-spread] pairs it with the second.  In a window taller
than wide one page is shown.  The choice is remembered for the document;
`vellumory-open-as-book' makes it the default."
  (interactive)
  (if (derived-mode-p 'vellumory-terminal-mode) (vellumory-terminal-toggle-book-view)
    (vellumory--toggle-book-view)))

(defun vellumory--toggle-book-view ()
  "Do the work of `vellumory-toggle-book-view' in a graphical frame."
  (when (and vellumory-follow-mode (not vellumory--book-view))
    (user-error "Windows that follow each other show one continuous strip"))
  (vellumory--stop-animation)
  (let ((position (vellumory--reading-position)))
    (if vellumory--book-view (vellumory--leave-book-view)
      (vellumory--enter-book-view)
      ;; A spread is seen from its top.
      (when position (setf (alist-get 'y position) 0)))
    (setq vellumory--view-chosen t)
    (dolist (window (vellumory--windows)) (set-window-hscroll window 0))
    (vellumory--layout)
    (vellumory--restore-position position)
    (vellumory--refresh t))
  (vellumory--save-position)
  (message "%s" (if vellumory--book-view "Book view" (if vellumory--single "One page at a time" "Continuous pages"))))

(defun vellumory-toggle-direction ()
  "Read this document's pages from right to left, or from left to right again.
Of two pages side by side the first is then on the right, and in the book
view moving left turns forward, as in Hebrew, Arabic and Japanese books.
Documents that say so open that way; the choice is remembered for this one."
  (interactive)
  (setq vellumory--rtl (not vellumory--rtl) vellumory--direction-chosen t)
  (vellumory--layout-preserving)
  (vellumory--save-position)
  (message "Pages go from %s" (if vellumory--rtl "right to left" "left to right")))

(defun vellumory-toggle-single-page ()
  "Show one page (or spread) at a time, or all pages in one continuous strip.
With one at a time, scrolling stops at the page's edge and scrolling on
turns the page.  `vellumory-single-page' says how documents open."
  (interactive)
  (when (and vellumory-follow-mode (not vellumory--single))
    (user-error "Windows that follow each other show one continuous strip"))
  (if (not vellumory--book-view) (setq vellumory--single (not vellumory--single))
    ;; The spreads stay, in one strip.
    (let ((spread vellumory--spread))
      (vellumory--leave-book-view)
      (setq vellumory--spread spread vellumory--single nil vellumory--view-chosen t)))
  (vellumory--layout-preserving)
  (message "%s" (if vellumory--single "One page at a time" "Continuous pages")))

;;;; Zoom and theme

(defun vellumory-zoom-in () "Zoom in." (interactive) (vellumory--set-zoom (* vellumory--zoom 1.15)))
(defun vellumory-zoom-out () "Zoom out." (interactive) (vellumory--set-zoom (/ vellumory--zoom 1.15)))
(defun vellumory-fit-width ()
  "Fit pages to the window width; in the book view, both pages together.
\\<vellumory-mode-map>\\[vellumory-fit-page] shows whole pages again."
  (interactive)
  (when vellumory--book-view (setq vellumory--book-view 'width))
  (vellumory--set-zoom 1.0))

(defvar-local vellumory--recenter-saved nil
  "(ZOOM CONTENT-FIT HSCROLL) that `vellumory-recenter' left, to return to.")

(defun vellumory-recenter ()
  "Alternate between the fitted, centred page and the zoom you were reading at.
From a zoomed or scrolled view, fit the pages to the window width and
remember the zoom and horizontal scroll; pressed again, return to them.
Either way the point at the middle of the window stays in place."
  (interactive)
  (vellumory--require-pages)
  (let* ((window (selected-window))
         (middle (/ (window-body-height window t) 2)))
    (if (and (= vellumory--zoom 1.0) (not vellumory--content-fit) (= (window-hscroll window) 0))
        (if-let* ((saved vellumory--recenter-saved))
            (pcase-let ((`(,zoom ,content-fit ,hscroll) saved))
              (setq vellumory--recenter-saved nil)
              (if content-fit
                  (vellumory-fit-content-width)
                (vellumory--set-zoom zoom middle)
                (set-window-hscroll window hscroll)))
          (message "Already fitted to the window"))
      (setq vellumory--recenter-saved (list vellumory--zoom (and vellumory--content-fit t) (window-hscroll window)))
      (vellumory--set-zoom 1.0 middle)
      (set-window-hscroll window 0)
      (message "Fitted to the window; %s returns to %d%%"
               (substitute-command-keys "\\[vellumory-recenter]")
               (round (* 100 (car vellumory--recenter-saved)))))))
(defun vellumory-fit-page ()
  "Fit the current page entirely in the window; in the book view, the spread."
  (interactive)
  (vellumory--require-pages)
  (if (not vellumory--book-view) (vellumory--fit-single-page)
    (setq vellumory--book-view 'page)
    (vellumory--set-zoom 1.0)))

(defun vellumory--fit-single-page ()
  "Fit the current page entirely in the window."
  (let* ((page (or vellumory--current-page 0))
         (size (aref vellumory--pages page))
         (ratio (/ (float (alist-get 'height size)) (alist-get 'width size)))
         (height (- (window-body-height nil t) 4))
         ;; One column's width, as `vellumory--fit-width' divides it.
         (width (/ (- (vellumory--body-width) 16 (* (1- (vellumory--columns)) vellumory-spread-gap))
                   (float (vellumory--columns)))))
    (vellumory--set-zoom (min 1.0 (/ (/ height ratio) width)))
    (vellumory--show-page (1+ page))))

(defcustom vellumory-content-padding 12
  "Pixels of paper kept on each side when fitting the content to the window."
  :type 'natnum :group 'vellumory)

(defun vellumory--content-hscroll ()
  "Scroll each window so the fitted content starts near its left edge.
It starts `vellumory-content-padding' pixels from the edge, to the nearest
column: horizontal scrolling is by columns."
  (when vellumory--content-fit
    (let* ((page (or vellumory--current-page 0))
           (pixels (- (/ (car vellumory--content-fit) (vellumory--points-per-pixel page))
                      vellumory-content-padding)))
      (dolist (window (vellumory--windows))
        (set-window-hscroll window (max 0 (round pixels (frame-char-width (window-frame window)))))))))

(defun vellumory-fit-content-width ()
  "Zoom so the content of the page in view fills the window width.
The content is its ink, without the white margins around it, as pdf-tools'
slicing to the bounding box and Sioyek's smart width fit do.  It stays
fitted as the window changes size, until another zoom.  Single pages only:
a spread's two pages cannot both lose their margins to one horizontal
scroll."
  (interactive)
  (when vellumory--spread
    (user-error (if vellumory--book-view "Fitting to the content needs single pages, not the book view"
                  "Fitting to the content needs single pages (2 cycles the spread)")))
  (let ((page (or vellumory--current-page 0)) (buffer (current-buffer)))
    (vellumory--rpc
     "content-box" `((page . ,page))
     (lambda (reply)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (let ((box (alist-get 'result reply)))
             (if (not (vectorp box)) (message "Page %d has no content to fit" (1+ page))
               (let* ((points (alist-get 'width (aref vellumory--pages page)))
                      (column (- (vellumory--body-width) 16))
                      ;; At zoom 1 the page is COLUMN pixels wide and its content the
                      ;; fraction (x1 − x0) / points of that; it should fill the window
                      ;; less the padding on both sides.
                      (zoom (/ (* (- (vellumory--body-width) (* 2 vellumory-content-padding)) points)
                               (* (- (aref box 2) (aref box 0)) column))))
                 (vellumory--set-zoom zoom)
                 (setq vellumory--content-fit (cons (aref box 0) (aref box 2)))
                 (vellumory--content-hscroll)
                 (vellumory--refresh t)
                 (message "Fitted to the content of page %d (%d%%)" (1+ page) (round (* 100 zoom))))))))))))

(defun vellumory--set-zoom (zoom &optional anchor-y)
  "Set ZOOM, keeping the document point at window pixel ANCHOR-Y fixed."
  (let* ((window (or (vellumory--window) (selected-window)))
         (anchor (or anchor-y 0))
         (target (vellumory--point-at-window-y window anchor)))
    ;; Leaving a fit to the content undoes its horizontal scroll too.
    (when vellumory--content-fit
      (dolist (w (vellumory--windows)) (set-window-hscroll w 0))
      (setq vellumory--content-fit nil))
    (setq vellumory--zoom (max .1 (min 8.0 zoom)))
    (vellumory--layout)
    (when target
      (vellumory--seek (- (vellumory--offset-of (car target) (cdr target)) anchor) window))
    (vellumory--refresh t)))

(defun vellumory--point-at-window-y (window y)
  "(PAGE . Y-POINTS) displayed at pixel Y of WINDOW."
  (when (> (length vellumory--rows) 0)
    (let* ((offset (+ (vellumory--absolute-position window) y))
           (row (vellumory--row-near offset)) (page (vellumory--row-page row)))
      (cons page (* (vellumory--points-per-pixel page)
                    (max 0 (min (vellumory--page-height page)
                                (+ (vellumory--row-top row) (- offset (vellumory--row-offset row))))))))))

(defconst vellumory--themes
  '((nil . "original") (tint . "theme colours") (invert . "inverted")
    (auto . "inverted with a dark theme"))
  "Page colours, as values of `vellumory-theme' and their names.")

(defun vellumory--this-document ()
  "The document this buffer shows, or that the sidebar it is belongs to."
  (cond ((derived-mode-p 'vellumory-mode) (current-buffer))
        ((buffer-live-p (bound-and-true-p vellumory--thumbnail-source)) vellumory--thumbnail-source)
        ((buffer-live-p (bound-and-true-p vellumory--outline-source)) vellumory--outline-source)
        (t (user-error "Not in a document or its sidebar"))))

(defun vellumory--recolour ()
  "Draw this document's pages and its previews again in the colours in effect."
  (when vellumory--pages
    (clrhash vellumory--previews)
    (vellumory--layout-preserving)
    (when (buffer-live-p vellumory--thumbnail-buffer) (vellumory--thumbnail-layout))))

(defun vellumory-set-theme (theme)
  "Show the pages and page previews of this document in THEME.
THEME is nil (the original colours), `tint' (the Emacs theme's foreground
and background), `invert' (inverted luminance) or `auto' (inverted while
the Emacs theme is dark).  Interactively, choose one."
  (interactive
   (list (car (rassoc (vellumory--choose "Page colours: " (mapcar #'cdr vellumory--themes))
                      vellumory--themes))))
  (with-current-buffer (vellumory--this-document)
    ;; The default's own colours are no choice for this document: it follows
    ;; the default again, and nothing is kept for it (cycling comes back here).
    (if (eq theme (default-value 'vellumory-theme)) (kill-local-variable 'vellumory-theme)
      (setq-local vellumory-theme theme))
    (setq vellumory-night-mode (eq theme 'invert))
    (vellumory--recolour)
    (message "Page colours: %s" (alist-get theme vellumory--themes))))

(defun vellumory-theme-original () "Show the pages in their own colours." (interactive) (vellumory-set-theme nil))
(defun vellumory-theme-tint () "Show the pages in the Emacs theme's colours." (interactive) (vellumory-set-theme 'tint))
(defun vellumory-theme-invert () "Show the pages inverted: dark, the hues kept." (interactive) (vellumory-set-theme 'invert))
(defun vellumory-theme-auto () "Show the pages inverted while the Emacs theme is dark." (interactive)
  (vellumory-set-theme 'auto))

(defun vellumory-cycle-theme (&optional choose)
  "Cycle the page colours: original, theme colours, inverted.
With \\[universal-argument] as CHOOSE, choose any of them by name,
`auto' too.  With a number N, take the Nth: 0 original, 1 theme colours,
2 inverted, 3 inverted with a dark theme.  The page previews change
with the pages."
  (interactive "P")
  (if (consp choose) (call-interactively #'vellumory-set-theme)
    (vellumory-set-theme
     (if (integerp choose) (car (nth (max 0 (min 3 choose)) vellumory--themes))
       (pcase (buffer-local-value 'vellumory-theme (vellumory--this-document))
         ('nil 'tint) ('tint 'invert) (_ nil))))))

(defun vellumory--layout-preserving ()
  "Lay out the pages again at the same reading position, and refresh."
  (let ((position (vellumory--reading-position)))
    (vellumory--layout)
    (vellumory--restore-position position)
    (vellumory--refresh t)))

;;;; Text

(defun vellumory-page-text ()
  "Show selectable, searchable text for the page at the viewport top."
  (interactive)
  (let* ((page (or vellumory--current-page 0))
         (name (format "*Text: %s · %d*" (buffer-name) (1+ page))))
    (vellumory--rpc "text" `((page . ,page))
                    (lambda (reply)
                      (if-let* ((error (alist-get 'error reply))) (message "%s" error)
                        (with-current-buffer (get-buffer-create name)
                          (let ((inhibit-read-only t))
                            (erase-buffer)
                            (insert (alist-get 'text (alist-get 'result reply)))
                            (goto-char (point-min)) (special-mode))
                          (pop-to-buffer (current-buffer))))))))

;;;; Opening, reloading and watching

(defun vellumory--no-line-highlight ()
  "An empty line-highlight range: readers show no point."
  (cons (point-min) (point-min)))

(defvar-local vellumory--signed 0 "Signed signature fields of the open document.")
(defvar-local vellumory--page-mode nil "The document's /PageMode, as it asks to be shown.")

(defvar-local vellumory--password nil
  "Password that opened this document, kept in memory only, for reloads.")

(defun vellumory--ask-password ()
  "Ask for the document's password and reopen it.
The prompt runs outside the worker's process filter."
  (let ((buffer (current-buffer)) (wrong vellumory--password))
    (setq vellumory--status "Password required" vellumory--password nil)
    (run-at-time
     0 nil
     (lambda ()
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (let ((password (condition-case nil
                               (read-passwd (format "%sPassword for %s: " (if wrong "Wrong password.  " "")
                                                    (buffer-name)))
                             (quit nil))))
             (when (and password (not (string-empty-p password)))
               (setq vellumory--password password)
               (vellumory-reload)))))))))

(defun vellumory--follow-document-display (result)
  "Show the document as its catalog asks (RESULT of `open'), unless the user chose:
odd pages on the left of two columns are pairs, on the right a book's spreads.
Two pages at a time, not in columns, are the book view."
  (when vellumory-follow-document-display
    (setq vellumory--rtl (equal (alist-get 'reading_direction result) "R2L"))
    (let ((layout (alist-get 'page_layout result)))
      (unless vellumory-spread
        (let ((spread (pcase layout
                        ((or "TwoColumnLeft" "TwoPageLeft") 'pairs)
                        ((or "TwoColumnRight" "TwoPageRight") 'book))))
          (when (or spread (not vellumory--book-view)) (setq vellumory--spread spread))
          (when (member layout '("TwoPageLeft" "TwoPageRight")) (vellumory--enter-book-view)))))
    (setq vellumory--page-mode (alist-get 'page_mode result))))

(defun vellumory--open-error (error)
  "ERROR from opening the document, in plain words when the cause is known."
  (cond ((and buffer-file-name (not (file-remote-p buffer-file-name)) (not (file-exists-p buffer-file-name)))
         (format "No such file: %s" (abbreviate-file-name buffer-file-name)))
        ((and vellumory--file (eql 0 (file-attribute-size (file-attributes vellumory--file))))
         "The document is empty")
        (t (vellumory-edit--explain error))))

(defcustom vellumory-reflow-text-size 11
  "Points of text in reflowable documents (EPUB, FB2), as laid out on pages.
\\[text-scale-adjust] changes it for the document in view."
  :type 'number :group 'vellumory)

(defcustom vellumory-reflow-page-size '(450 . 600)
  "Width and height, in points, of the pages reflowable documents are laid out on."
  :type '(cons number number) :group 'vellumory)

(defcustom vellumory-reflow-stylesheet nil
  "A CSS file applied to reflowable documents (DocView's EPUB user stylesheet)."
  :type '(choice (const nil) file) :group 'vellumory)

(defvar-local vellumory--reflowable nil "The document's pages are a layout (EPUB, FB2).")
(defvar-local vellumory--reflow-size nil "This document's text size, once changed.")
(defvar-local vellumory--opening nil "The number of the latest request to open the document.")
(defvar-local vellumory--reflow-fraction nil
  "After a relayout, how far through the document to go (page numbers changed).")

(defun vellumory--reflow-settings ()
  "How the worker lays out a reflowable document."
  `((width . ,(float (car vellumory-reflow-page-size))) (height . ,(float (cdr vellumory-reflow-page-size)))
    (em . ,(float (or vellumory--reflow-size vellumory-reflow-text-size)))
    (css . ,(if (and vellumory-reflow-stylesheet (file-readable-p vellumory-reflow-stylesheet))
                (with-temp-buffer (insert-file-contents vellumory-reflow-stylesheet) (buffer-string))
              ""))))

(defun vellumory-text-scale-adjust (&optional increment)
  "Change a reflowable document's text size by INCREMENT points.
An INCREMENT of 0 returns to `vellumory-reflow-text-size'.  Other documents
zoom in, zoom out or fit the width instead.  This command remaps
`text-scale-adjust' (\\[text-scale-adjust] and the like); interactively,
the last key chooses INCREMENT: + or = is 1, - is -1, anything else 0, and
these keys go on alone, as after `text-scale-adjust'."
  (interactive (list (pcase (event-basic-type last-command-event) ((or ?+ ?=) 1) (?- -1) (_ 0))))
  (when (called-interactively-p 'any)
    (set-transient-map
     (let ((map (make-sparse-keymap)))
       (dolist (key '("+" "=" "-" "0" "C-+" "C-=" "C--" "C-0") map)
         (keymap-set map key #'vellumory-text-scale-adjust)))))
  (if (not vellumory--reflowable)
      (pcase increment (1 (vellumory-zoom-in)) (-1 (vellumory-zoom-out)) (_ (vellumory-fit-width)))
    (let ((size (if (eq increment 0) vellumory-reflow-text-size
                  (max 6 (min 48 (+ (or vellumory--reflow-size vellumory-reflow-text-size) increment))))))
      ;; Pressed again before the last layout has come, it is still the same place.
      (setq vellumory--reflow-fraction (or vellumory--reflow-fraction (vellumory--book-place))
            vellumory--reflow-size size)
      (vellumory-reload)
      (message "Text %g points" size))))

(defun vellumory-text-larger ()
  "Make a reflowable document's text larger; zoom in on others."
  (interactive)
  (vellumory-text-scale-adjust 1))

(defun vellumory-text-smaller ()
  "Make a reflowable document's text smaller; zoom out of others."
  (interactive)
  (vellumory-text-scale-adjust -1))

(defun vellumory--book-place ()
  "How far through the document the window starts, from 0 to 1."
  (let* ((position (vellumory--reading-position)) (page (or (alist-get 'page position) vellumory--current-page 0)))
    (/ (+ page (/ (or (alist-get 'y position) 0.0)
                  (if (< page (length vellumory--pages)) (alist-get 'height (aref vellumory--pages page)) 1.0)))
       (float (max 1 (length vellumory--pages))))))

(defun vellumory--book-position (place)
  "The reading position at PLACE, from `vellumory--book-place'."
  (let* ((count (length vellumory--pages)) (exact (* place count))
         ;; A page's top comes back as its top, not as the last pixel before.
         (exact (if (< (abs (- exact (fround exact))) 0.005) (fround exact) exact))
         (page (min (1- count) (floor exact))))
    `((page . ,page) (y . ,(* (- exact page) (alist-get 'height (aref vellumory--pages page)))))))

(defun vellumory--tile-place (tile)
  "What identifies TILE across a reload: its page, that page's size, its place."
  (let ((page (vellumory--tile-page tile)) (row (vellumory--tile-row tile)))
    (list page (vellumory--page-height page) vellumory--width
          (vellumory--row-top row) (vellumory--row-bottom row)
          (vellumory--tile-left tile) (vellumory--tile-right tile))))

(defun vellumory--former-images ()
  "The images on the screen now, by `vellumory--tile-place'."
  (delq nil (mapcar (lambda (tile)
                      (when-let* ((image (vellumory--tile-image tile)))
                        (cons (vellumory--tile-place tile) image)))
                    vellumory--visible)))

(defun vellumory--show-former (former)
  "Keep the images FORMER on the screen until the reloaded pages are rendered.
Without them a document written anew, by LaTeX say, would flash white.
They stand in as previews do, so the sharp render replaces each."
  (when former
    (dolist (tile vellumory--visible)
      (when (< (vellumory--tile-quality tile) 1)
        (when-let* ((image (cdr (assoc (vellumory--tile-place tile) former))))
          (vellumory--put-display tile image)
          (setf (vellumory--tile-quality tile) 1))))))

(defun vellumory-reload (&optional keep)
  "Reopen a fresh immutable snapshot while preserving the reading position.
KEEP the selection, too, after a change that leaves the text as it is."
  (interactive)
  (setq vellumory--pending-position (or (vellumory--reading-position) vellumory--pending-position))
  (unless (process-live-p vellumory--process) (vellumory--start))
  ;; Decrypted again only when the file changed: that may ask for a passphrase.
  (when (and vellumory--private-directory (not (verify-visited-file-modtime)))
    (setq vellumory--file (vellumory--unpack-privately))
    (set-visited-file-modtime))
  ;; So is a remote one: a new copy, if its host says it changed (the host,
  ;; not what Tramp remembers of the last ten seconds).
  (when (and buffer-file-name (file-remote-p buffer-file-name) (not vellumory--private-directory)
             (not vellumory--source-file)
             (let ((remote-file-name-inhibit-cache t)) (not (verify-visited-file-modtime))))
    (setq vellumory--file (vellumory--fetch-remote))
    (set-visited-file-modtime))
  (vellumory--watch-file)
  ;; Taken before the worker reads the file: a change after this differs from it.
  (setq vellumory--read-stamp (and vellumory--source-file (vellumory--file-stamp vellumory--source-file)))
  (setq vellumory--status "Opening…")
  (vellumory--rpc "open" `((path . ,vellumory--file) (password . ,(or vellumory--password ""))
                           ,@(and (vellumory--confidential-p) '((confidential . t)))
                           (reflow . ,(vellumory--reflow-settings)))
                  (lambda (reply)
                    (if-let* ((error (alist-get 'error reply)))
                        (if (string-match-p "requires a valid password" error)
                            (vellumory--ask-password)
                          (setq vellumory--status (vellumory--open-error error))
                          (message "Vellumory: %s" vellumory--status))
                      (let ((result (alist-get 'result reply)) (first (null vellumory--hash))
                            (former (vellumory--former-images)))
                        (vellumory-search-clear)
                        ;; What was selected is another text now, or elsewhere; after an
                        ;; annotation of ours it is where it was.
                        (unless (or first keep (equal vellumory--hash (alist-get 'hash result)))
                          (vellumory-clear-selection))
                        (when first (vellumory--follow-document-display result))
                        (setq vellumory--hash (alist-get 'hash result)
                              vellumory--signed (or (alist-get 'signed result) 0)
                              vellumory--pages (alist-get 'pages result)
                              vellumory--reflowable (eq (alist-get 'reflowable result) t)
                              vellumory--previews (make-hash-table :test #'eql)
                              vellumory--links (make-hash-table :test #'eql))
                        (when first
                          (let ((saved (vellumory--load-position)))
                            ;; The colours also when a bookmark names the place.
                            (vellumory--adopt-saved-theme saved)
                            (setq saved (vellumory--adopt-saved-view saved))
                            (unless vellumory--pending-position
                              (setq vellumory--pending-position saved))))
                        ;; Laid out anew: the same share of the document, as page numbers changed.
                        (when vellumory--reflow-fraction
                          (setq vellumory--pending-position (vellumory--book-position vellumory--reflow-fraction))
                          ;; In every window: the page numbers noted for them mean nothing now.
                          (dolist (entry vellumory--window-positions)
                            (setcar (cdr entry) vellumory--pending-position))
                          ;; Kept while a later layout is on its way.
                          (when (eql (alist-get 'id reply) vellumory--opening) (setq vellumory--reflow-fraction nil)))
                        (setq vellumory--zoom (or (alist-get 'zoom vellumory--pending-position) vellumory--zoom)
                              vellumory--status "Rendering…"
                              vellumory--labels [] vellumory--rows [])
                        ;; Show the sidebar first so the page layout happens
                        ;; once, at its final width.
                        (vellumory--reset-thumbnails)
                        (when (zerop (length vellumory--rows)) (vellumory--layout))
                        (vellumory--restore-position vellumory--pending-position)
                        (when vellumory--source-file
                          (set-visited-file-modtime))
                        (vellumory--refresh t)
                        (vellumory--show-former former)
                        (vellumory--load-navigation)
                        (when (and (not first) (featurep 'vellumory-reflow)) (vellumory-reflow--reloaded))
                        (when (and (not first) (featurep 'vellumory-terminal)) (vellumory-terminal--reloaded))
                        (mapc #'vellumory--narrow-window-reflow (get-buffer-window-list nil nil t))))))
  (setq vellumory--opening vellumory--worker-serial))

(defun vellumory--file-stamp (file)
  "FILE's modification time, size and inode number, or nil without it.
Two equal stamps mean the same contents, short of a rewrite in place to
the same size within the file system's time resolution."
  (when-let* ((attributes (file-attributes file)))
    (list (file-attribute-modification-time attributes) (file-attribute-size attributes)
          (file-attribute-inode-number attributes))))

(defun vellumory--watch-file ()
  "Reload the document when its file changes, if `vellumory-watch-file'.
A change reloads after 0.3 seconds without another one, unless the document
was read anew since (after an edit of ours, which reloads by itself).
Does nothing while a watch is there."
  ;; Watch the directory so an atomic rename does not detach the watch.
  (when (and vellumory-watch-file vellumory--source-file
             (not (and vellumory--watch (file-notify-valid-p vellumory--watch))))
    (let ((buffer (current-buffer)) (file vellumory--source-file))
      (condition-case err
          (setq vellumory--watch
                (file-notify-add-watch
                 (file-name-directory file) '(change)
                 (lambda (event)
                   ;; The directory went, as `rm -rf build' takes it: the watch
                   ;; with it.  It mostly comes back.
                   (when (and (eq (cadr event) 'stopped) (buffer-live-p buffer))
                     (with-current-buffer buffer
                       (when (equal (car event) vellumory--watch)
                         (setq vellumory--watch nil)
                         (vellumory--watch-again 1))))
                   (when (and (buffer-live-p buffer)
                              (memq (cadr event) '(changed attribute-changed created renamed))
                              (member file (cddr event)))
                     (with-current-buffer buffer
                       (when (timerp vellumory--reload-timer) (cancel-timer vellumory--reload-timer))
                       (setq vellumory--reload-timer
                             (run-with-timer
                              .3 nil
                              (lambda ()
                                (when (buffer-live-p buffer)
                                  (with-current-buffer buffer
                                    (when (and (file-readable-p file)
                                               (not (equal (vellumory--file-stamp file) vellumory--read-stamp)))
                                      (vellumory-reload))))))))))))
        (file-notify-error (message "Vellumory file watch: %s" (error-message-string err)))))))

(defun vellumory--watch-again (seconds)
  "Watch the file again once its directory is back, asked after SECONDS.
Then after twice as long, up to every ten."
  (let ((buffer (current-buffer)))
    (when (timerp vellumory--watch-timer) (cancel-timer vellumory--watch-timer))
    (setq vellumory--watch-timer
          (run-with-timer
           seconds nil
           (lambda ()
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq vellumory--watch-timer nil)
                 ;; `r' may have been quicker.
                 (unless (and vellumory--watch (file-notify-valid-p vellumory--watch))
                   (if (not (file-directory-p (file-name-directory vellumory--source-file)))
                       (vellumory--watch-again (min 10 (* 2 seconds)))
                     (vellumory--watch-file)
                     ;; Written before the watch was there; one still being
                     ;; written is read when its last change comes.
                     (when (and (file-readable-p vellumory--source-file)
                                (not (equal (vellumory--file-stamp vellumory--source-file) vellumory--read-stamp)))
                       (vellumory-reload)))))))))))

(defun vellumory--bookmark-record ()
  "Return a bookmark record for the reading position in this document."
  `(,(format "%s, page %s" (buffer-name) (1+ (or vellumory--current-page 0)))
    (filename . ,(vellumory--document-file)) (handler . vellumory-bookmark-jump)
    (position . ,(vellumory--reading-position))))

;;;###autoload
(defun vellumory-bookmark-jump (record)
  "Jump to the PDF position in bookmark RECORD."
  (let ((buffer (vellumory--open-document (bookmark-get-filename record) t)))
    (with-current-buffer buffer
      (setq vellumory--pending-position (alist-get 'position (bookmark-get-bookmark-record record)))
      (when vellumory--pages
        (vellumory--restore-position vellumory--pending-position) (vellumory--refresh t)))
    (bookmark-default-handler `("" (buffer . ,buffer)))))

(defun vellumory--cleanup ()
  "Save the reading position and release what this document holds.
That is its timers, file watch, sidebar buffers and place in the worker.
An indirect buffer made of it by other means holds nothing of its own."
  (unless (buffer-base-buffer) (vellumory--cleanup-1)))

(defun vellumory--cleanup-1 ()
  "Do the work of `vellumory--cleanup'."
  (condition-case err (vellumory--save-position)
    (error (message "Vellumory position: %s" (error-message-string err))))
  (vellumory-reading-leave)
  (vellumory--stop-animation)
  (dolist (timer (list vellumory--timer vellumory--idle-timer vellumory--refine-timer vellumory--reload-timer
                      vellumory--search-input-timer vellumory--watch-timer))
    (when (timerp timer) (cancel-timer timer)))
  (when vellumory--watch
    ;; Forgotten first: removing it is reported as if its directory had gone.
    (let ((watch vellumory--watch)) (setq vellumory--watch nil) (file-notify-rm-watch watch)))
  (when (buffer-live-p vellumory--outline-buffer) (kill-buffer vellumory--outline-buffer))
  (when (buffer-live-p vellumory--thumbnail-buffer) (kill-buffer vellumory--thumbnail-buffer))
  (vellumory--release-images)
  (vellumory--leave-worker)
  (vellumory--forget-private-copy))

(defvar-local vellumory--original-file nil
  "The file this buffer visits when the document read is a conversion of it.
Such are PostScript, DVI, DjVu and office documents: see
`vellumory-converted-mode'.")

(defun vellumory--document-file ()
  "The file this document is known by, for bookmarks, links and names.
For a conversion that is the original, and for a remote file, one in an
archive or one Emacs decrypts, that file: what the worker reads is then a
copy, which is renewed or removed and means nothing to its reader."
  (or vellumory--original-file vellumory--source-file buffer-file-name vellumory--file))

(defun vellumory--restore-source ()
  "Leaving `vellumory-mode': put the document's bytes back into the buffer.
For a conversion, the original's."
  (let ((private vellumory--private-directory))
    (vellumory--cleanup)
    ;; The layout must not stay: saved, it would replace the document.
    (if-let* ((file (seq-find (lambda (file) (and file (file-readable-p file)))
                              (list vellumory--original-file vellumory--source-file
                                    (and private buffer-file-name)
                                    ;; Remote or in an archive: the copy read here.
                                    (and (not private) vellumory--file)
                                    buffer-file-name))))
        (let ((inhibit-read-only t))
          (setq-local line-prefix nil)
          ;; Decrypted again by Emacs, or the file's own bytes.
          (if private (insert-file-contents file nil nil nil t)
            (insert-file-contents-literally file nil nil nil t))
          (set-buffer-modified-p nil))
      (let ((inhibit-read-only t)) (erase-buffer))
      (setq buffer-file-name nil)
      (set-buffer-modified-p nil)
      (message "The document cannot be read any more; this buffer no longer visits it"))))

(defun vellumory--write-contents ()
  "The buffer shows a layout, not the document: never write it to the file."
  (set-buffer-modified-p nil)
  (message "Document unchanged; Vellumory never writes its page layout to %s"
           (file-name-nondirectory (or vellumory--source-file vellumory--file)))
  t)

(defvar vellumory--materialized nil
  "When bound, the document a buffer shows instead of its own bytes.
That is a virtual document's composition (see `vellumory-virtual-mode').")

(defun vellumory--unpacked-by-emacs-p (&optional file)
  "Non-nil if Emacs decrypts or uncompresses FILE, by default the visited one.
The worker reads files itself and would get the encrypted or compressed
bytes.  Gzip is the exception: the worker reads that, and edits it.
FILE may be remote."
  (when-let* ((file (or file buffer-file-name))
              (handler (find-file-name-handler file 'insert-file-contents)))
    (or (eq handler 'epa-file-handler)
        (and (eq handler 'jka-compr-handler) (not (string-suffix-p ".gz" file))))))

(defun vellumory--confidential-p ()
  "Non-nil if nothing readable of this document may stay in the disk cache.
That is one Emacs decrypted, one that needs a password, and one attached
to such a document."
  (or vellumory--private-directory vellumory--from-confidential
      (not (member vellumory--password '(nil "")))))

(defun vellumory--make-private-directory ()
  "Make a directory only its owner can enter, in memory where there is one.
That is the user's runtime directory, or else the temporary one."
  (let* ((runtime (getenv "XDG_RUNTIME_DIR"))
         (temporary-file-directory
          (if (and runtime (file-directory-p runtime) (file-writable-p runtime))
              (file-name-as-directory runtime)
            temporary-file-directory)))
    ;; `make-temp-file' makes it accessible to its owner alone.
    (make-temp-file "vellumory-private-" t)))

(defun vellumory--unpack-privately (&optional visited)
  "Write what Emacs reads from the visited file to a file only its owner reads.
With VISITED the buffer still holds that, and is taken if its bytes are
the file's: decrypting once more may ask for the passphrase once more.
Return that file.  It is in the user's runtime directory, which is in
memory on Linux, or else in the temporary one, and is deleted with the
buffer, on leaving the mode and when Emacs ends."
  (unless vellumory--private-directory
    (setq vellumory--private-directory (vellumory--make-private-directory)))
  (let* ((source buffer-file-name)
         (name (file-name-sans-extension (file-name-nondirectory source)))
         (file (expand-file-name (if (file-name-extension name) name (concat name ".pdf"))
                                 vellumory--private-directory)))
    (let ((coding-system-for-read 'no-conversion) (coding-system-for-write 'no-conversion))
      (with-file-modes #o600
        (if (and visited (not (buffer-modified-p)) (> (buffer-size) 0)
                 (eq buffer-file-coding-system 'no-conversion))
            (save-restriction (widen) (write-region nil nil file nil 'silent))
          ;; The visiting buffer's text was decoded, or is the layout by now.
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents source)
            (write-region nil nil file nil 'silent)))))
    file))

(defun vellumory--forget-private-copy ()
  "Delete this document's decrypted or uncompressed copy, if it has one."
  (when vellumory--private-directory
    (ignore-errors (delete-directory vellumory--private-directory t))
    (setq vellumory--private-directory nil)))

(defun vellumory--forget-private-copies ()
  "Delete the private copies of all documents: Emacs is ending."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (vellumory--forget-private-copy))))

(add-hook 'kill-emacs-hook #'vellumory--forget-private-copies)

(defun vellumory--fetch-remote ()
  "Read this buffer's remote file again; return a local copy of it."
  (let ((name buffer-file-name))
    (message "Reading %s…" (abbreviate-file-name name))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let ((coding-system-for-read 'no-conversion)) (insert-file-contents-literally name))
      (vellumory--cached-copy name))))

(defun vellumory--cached-copy (name)
  "A file with this buffer's bytes in the cache, by their hash, with NAME's ending."
  (let* ((hash (secure-hash 'sha256 (current-buffer)))
         (file (expand-file-name (format "sources/%s/%s.%s" (substring hash 0 2) hash
                                         (or (and name (file-name-extension name)) "pdf"))
                                 vellumory-cache-directory)))
    (unless (file-exists-p file)
      (make-directory (file-name-directory file) t)
      (let ((coding-system-for-write 'no-conversion))
        (write-region nil nil file nil 'silent)))
    file))

(defun vellumory--materialize ()
  "Return a local file with this buffer's document bytes."
  (cond
   ((vellumory--unpacked-by-emacs-p) (vellumory--unpack-privately t))
   ((and buffer-file-name (not (file-remote-p buffer-file-name)) (file-readable-p buffer-file-name))
    (file-name-unquote (file-truename buffer-file-name)))
   (t (vellumory--cached-copy buffer-file-name))))

;;;; Mode

(defconst vellumory--gap-worth-releasing (* 1024 1024)
  "A buffer gap of more bytes than this is given back to the system.")

(defun vellumory--release-gap ()
  "Give back the memory an emptied buffer still holds.
A buffer that held a document's bytes keeps their room as its gap after
`erase-buffer', as large as the file, for as long as it lives: Emacs
does not shrink it (measured in Emacs 32: 73 MB for a 73 MB PDF, also
after a garbage collection).  The bytes get there when the file was
visited with them (option `vellumory-visit-without-reading' off, a
remote file, the command `find-file-literally') or when the mode is
turned on again in its buffer, which first puts them back (see
`vellumory--restore-source').

The empty text is exchanged for that of a new buffer, and the new
buffer, now holding the room, is killed.  Call this in an empty buffer."
  (when (and (zerop (buffer-size)) (> (gap-size) vellumory--gap-worth-releasing)
             ;; An indirect buffer shares its base's text and cannot exchange it.
             (not (buffer-base-buffer)))
    (let ((fresh (generate-new-buffer " *vellumory-gap*" t))
          (modified (buffer-modified-p)))
      (unwind-protect (buffer-swap-text fresh)
        (kill-buffer fresh))
      (restore-buffer-modified-p modified))))

(defvar vellumory-edit-map
  (let ((map (make-sparse-keymap)))
    (dolist (binding '(("r" . vellumory-rotate-pages) ("R" . vellumory-rotate-pages-counterclockwise)
                       ("d" . vellumory-delete-pages) ("m" . vellumory-move-page)
                       ("k" . vellumory-keep-pages) ("a" . vellumory-append-documents)
                       ("I" . vellumory-interleave-documents)
                       ("c" . vellumory-compress) ("C" . vellumory-compress-more)
                       ("L" . vellumory-linearize) ("T" . vellumory-transform)
                       ("l" . vellumory-set-page-labels) ("A" . vellumory-attach-file)
                       ("D" . vellumory-remove-attachment) ("x" . vellumory-extract-pages)
                       ("s" . vellumory-split) ("t" . vellumory-export-text)
                       ("o" . vellumory-ocr) ("i" . vellumory-edit-metadata) ("V" . vellumory-repair-metadata) ("w" . vellumory-stamp) ("f" . vellumory-fill-form)
                       ("E" . vellumory-encrypt) ("P" . vellumory-decrypt)
                       ("e" . vellumory-copy-encryption) ("Y" . vellumory-copy-attachments)
                       ("j" . vellumory-recompress-images) ("v" . vellumory-set-version)
                       ("!" . vellumory-qpdf)
                       ("u" . vellumory-undo) ("U" . vellumory-redo) ("h" . vellumory-history)))
      (keymap-set map (car binding) (cdr binding)))
    map)
  "Reversible edits: every one is recorded and can be undone.")

(defconst vellumory--map-areas '(vellumory-link vellumory-annotation vellumory-form-field)
  "Ids of the areas in the image maps of page tiles.
Mouse events inside an area arrive prefixed with its id.")

(defvar vellumory-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "e" vellumory-edit-map)
    (keymap-set map "a" vellumory-annotate-map)
    (define-key map [remap text-scale-adjust] #'vellumory-text-scale-adjust)
    (define-key map [remap text-scale-increase] #'vellumory-text-larger)
    (define-key map [remap text-scale-decrease] #'vellumory-text-smaller)
    (define-key map [remap undo] #'vellumory-undo)
    (define-key map [remap undo-only] #'vellumory-undo)
    (define-key map [remap undo-redo] #'vellumory-redo)
    (dolist (binding '(("j" . vellumory-scroll-down) ("k" . vellumory-scroll-up)
                       ("C-n" . vellumory-scroll-down) ("C-p" . vellumory-scroll-up)
                       ("<down>" . vellumory-scroll-down) ("<up>" . vellumory-scroll-up)
                       ("<left>" . vellumory-scroll-left) ("<right>" . vellumory-scroll-right)
                       ("SPC" . vellumory-next-screen) ("DEL" . vellumory-previous-screen)
                       ("S-SPC" . vellumory-previous-screen)
                       ("C-v" . vellumory-next-screen) ("M-v" . vellumory-previous-screen)
                       ("<next>" . vellumory-next-screen) ("<prior>" . vellumory-previous-screen)
                       ("n" . vellumory-next-page) ("p" . vellumory-previous-page)
                       ("g" . vellumory-goto-page) ("M-g g" . vellumory-goto-page)
                       ("M-g l" . vellumory-goto-page-label)
                       ("<" . vellumory-first-page) (">" . vellumory-last-page)
                       ("M-<" . vellumory-first-page) ("M->" . vellumory-last-page)
                       ("<home>" . vellumory-first-page) ("<end>" . vellumory-last-page)
                       ("+" . vellumory-zoom-in) ("=" . vellumory-zoom-in) ("-" . vellumory-zoom-out)
                       ("0" . vellumory-recenter) ("w" . vellumory-fit-width) ("W" . vellumory-fit-width)
                       ("P" . vellumory-fit-page) ("H" . vellumory-fit-page) ("c" . vellumory-fit-content-width) ("2" . vellumory-cycle-spread)
                       ("S" . vellumory-toggle-single-page) ("D" . vellumory-toggle-book-view)
                       ;; F5 to F9 are the user's (Key Binding Conventions).
                       ("C-c C-p" . vellumory-present)
                       ("v" . vellumory-visual) ("M-s l" . vellumory-consult-line)
                       ("t" . vellumory-page-text) ("r" . vellumory-reload) ("R" . vellumory-reload)
                       ("o" . vellumory-outline) ("i" . vellumory-consult-heading) ("L" . vellumory-goto-page-label)
                       ("T" . vellumory-thumbnails) ("s" . vellumory-sidebar-switch) ("b" . vellumory-sidebar-toggle)
                       ("C-c C-d" . vellumory-cycle-theme)
                       ("/" . vellumory-search) ("C-s" . vellumory-search) ("C-M-s" . vellumory-search-regexp)
                       ("M-n" . vellumory-search-next) ("M-p" . vellumory-search-previous)
                       ("M-s c" . vellumory-search-clear) ("M-s o" . vellumory-occur) ("M-w" . vellumory-copy-selection)
                       ("f" . vellumory-follow-link) ("I" . vellumory-details) ("V" . vellumory-validate) ("C-c C-c" . vellumory-syntax) ("d" . vellumory-diff)
                       ("C-c C-o" . vellumory-features)
                       ;; Every command in one menu; describe-mode stays on C-h m.
                       ("?" . vellumory-dispatch) ("C-c C-v" . vellumory-dispatch)
                       ("," . vellumory-dispatch-settings) ("C-c C-b" . vellumory-dispatch-book)
                       ("C-c C-r" . vellumory-reflow) ("C-c C-k" . vellumory-stop-running)
                       ;; Back and forth along jumps, as pdf-tools' B and N.
                       ("B" . vellumory-history-back) ("N" . vellumory-history-forward)
                       ("<remap> <write-file>" . vellumory-write-copy)
                       ;; The File menu's Print Buffer prints the document.
                       ("<remap> <print-buffer>" . vellumory-print)))
      (keymap-set map (car binding) (cdr binding)))
    (dolist (event '(wheel-up wheel-down mouse-4 mouse-5 wheel-left wheel-right))
      (define-key map (vector event) #'vellumory-wheel))
    (dolist (event '(C-wheel-up C-wheel-down C-mouse-4 C-mouse-5))
      (define-key map (vector event) #'vellumory-wheel-zoom))
    (define-key map [pinch] #'vellumory-pinch)
    (define-key map [down-mouse-1] #'vellumory-mouse-press)
    ;; SyncTeX backward search; the press would otherwise open the buffer menu.
    (define-key map [C-down-mouse-1] #'ignore)
    (define-key map [C-mouse-1] #'vellumory-sync-backward)
    (define-key map [mouse-1] #'ignore)
    (define-key map [double-mouse-1] #'vellumory-mouse-select-word)
    (define-key map [triple-mouse-1] #'vellumory-mouse-select-line)
    ;; Inside an image-map area (a link, an annotation, a form field) a mouse
    ;; event arrives prefixed with the area's id; without these it is undefined.
    ;; So it does at the window's edges, the easiest place to push a mouse to.
    (dolist (area (append '(left-fringe right-fringe) vellumory--map-areas))
      (dolist (binding `((down-mouse-1 . vellumory-mouse-press) (mouse-1 . ignore) (drag-mouse-1 . ignore)
                         (double-mouse-1 . vellumory-mouse-select-word)
                         (triple-mouse-1 . vellumory-mouse-select-line)
                         (C-down-mouse-1 . ignore) (C-mouse-1 . vellumory-sync-backward)
                         (pinch . vellumory-pinch)
                         ,@(mapcar (lambda (e) (cons e 'vellumory-wheel))
                                   '(wheel-up wheel-down mouse-4 mouse-5 wheel-left wheel-right))
                         ,@(mapcar (lambda (e) (cons e 'vellumory-wheel-zoom))
                                   '(C-wheel-up C-wheel-down C-mouse-4 C-mouse-5))))
        (define-key map (vector area (car binding)) (cdr binding))))
    ;; Searching a buffer's lines (consult, Doom's SPC s s) searches the document's.
    (define-key map [remap consult-line] #'vellumory-consult-line)
    (define-key map [remap +default/search-buffer] #'vellumory-consult-line)
    ;; Going to a heading (imenu, Doom's SPC s i, consult-outline) goes to an
    ;; entry of the contents, its place shown while choosing; a remapped
    ;; command is not remapped again, so imenu itself is too.
    (dolist (command '(imenu consult-imenu consult-outline consult-org-heading))
      (define-key map (vector 'remap command) #'vellumory-consult-heading))
    ;; Every open document's, as consult-imenu-multi (Doom's SPC s I) offers
    ;; every open buffer's symbols.
    (define-key map [remap consult-imenu-multi] #'vellumory-consult-heading-multi)
    (define-key map [remap keyboard-quit] #'vellumory-search-quit)
    map))

(easy-menu-define vellumory-menu vellumory-mode-map "Document reading commands."
  '("Document"
    ["Go to page…" vellumory-goto-page] ["Go to page label…" vellumory-goto-page-label]
    ["Go to heading…" vellumory-consult-heading]
    ["Go to a heading of any document…" vellumory-consult-heading-multi] ["Next page" vellumory-next-page]
    ["Previous page" vellumory-previous-page] "--"
    ["Fit width" vellumory-fit-width] ["Fit page" vellumory-fit-page] ["Fit content width (no margins)" vellumory-fit-content-width] ["Two pages (single, book, pairs)" vellumory-cycle-spread]
    ["Book view" vellumory-toggle-book-view :style toggle :selected vellumory--book-view]
    ["Book: turning, look, options…" vellumory-dispatch-book]
    ["Settings…" vellumory-dispatch-settings]
    ["One page at a time" vellumory-toggle-single-page :style toggle :selected vellumory--single]
    ["Pages from right to left" vellumory-toggle-direction :style toggle :selected vellumory--rtl]
    ["Present full screen" vellumory-present]
    ["Read across windows (follow)" vellumory-follow-mode :style toggle :selected vellumory-follow-mode]
    ["Columns that follow each other" vellumory-follow-split]
    ["Zoom in" vellumory-zoom-in] ["Zoom out" vellumory-zoom-out]
    ["Cycle page colours" vellumory-cycle-theme] "--"
    ["Show or hide the sidebar" vellumory-sidebar-toggle]
    ["Page previews" vellumory-thumbnails] ["Contents sidebar" vellumory-outline]
    ["Switch sidebar: previews or contents" vellumory-sidebar-switch] "--"
    ["Find text…" vellumory-search] ["Next match" vellumory-search-next]
    ["Previous match" vellumory-search-previous] ["Clear search" vellumory-search-clear]
    ["Copy selection" vellumory-copy-selection] ["Follow link…" vellumory-follow-link]
    ["Page text" vellumory-page-text] ["Document info…" vellumory-details] ["Validate (PDF/A, PDF/UA)…" vellumory-validate] ["Fonts, images and other objects" vellumory-features] ["PDF syntax (QDF)" vellumory-syntax] ["Compare with earlier version…" vellumory-diff] "--"
    ("Annotate"
     ["Highlight selection" vellumory-highlight] ["Underline selection" vellumory-underline]
     ["Strike out selection" vellumory-strike-out] ["Squiggly underline" vellumory-squiggly]
     ["Add note…" vellumory-add-note] ["List annotations" vellumory-annotations])
    ("Edit (reversible)"
     ["Edit metadata (title, author, language…)" vellumory-edit-metadata]
     ["Fill in form…" vellumory-fill-form]
     ["Stamp or watermark pages…" vellumory-stamp] ["Encrypt…" vellumory-encrypt]
     ["Encrypt as another document…" vellumory-copy-encryption] ["Remove encryption…" vellumory-decrypt]
     ["Rotate pages clockwise" vellumory-rotate-pages]
     ["Rotate counterclockwise" vellumory-rotate-pages-counterclockwise]
     ["Delete pages…" vellumory-delete-pages] ["Move page…" vellumory-move-page]
     ["Keep or reorder pages…" vellumory-keep-pages] ["Append documents…" vellumory-append-documents]
     ["Interleave with a document…" vellumory-interleave-documents]
     ["Compress losslessly" vellumory-compress] ["Compress further (slow)" vellumory-compress-more]
     ["Recompress images (lossy)…" vellumory-recompress-images]
     ["qpdf with your options…" vellumory-qpdf]
     ["Linearize" vellumory-linearize] ["Set the PDF version…" vellumory-set-version]
     ["Transform (flatten, remove…)…" vellumory-transform]
     ["Set page labels…" vellumory-set-page-labels] ["Attach file…" vellumory-attach-file]
     ["Copy attachments of a document…" vellumory-copy-attachments]
     ["Remove attachment…" vellumory-remove-attachment] ["Recognize text (OCR)…" vellumory-ocr]
     ["Repair metadata (veraPDF)…" vellumory-repair-metadata] "--"
     ["Undo" vellumory-undo] ["Redo" vellumory-redo] ["History tree" vellumory-history])
    ("Export"
     ["Extract pages…" vellumory-extract-pages] ["Split…" vellumory-split]
     ["Export text…" vellumory-export-text])
    ["Stop what is running" vellumory-stop-running :active vellumory--runs]
    ["Print…" vellumory-print]
    ["Reload" vellumory-reload] ["Set bookmark…" bookmark-set]
    ["Reading mode (reflowed text)" vellumory-reflow]
    ["All commands…" vellumory-dispatch] ["Manual" vellumory-info]
    ["Dashboard: what you read" vellumory-dashboard]
    ["The snapshot store" vellumory-store]
    ["Check the setup (doctor)" vellumory-doctor] ["Help" describe-mode]))

(defun vellumory--page-string ()
  "Return the page or spread in view and the page count, such as \"3/10\".
Pages are named by `vellumory--page-description'; in a header or mode line,
the one in view in the window being drawn."
  (if vellumory--pages
      ;; In a header or mode line the selected window is the one drawn: each
      ;; window of the document (columns that follow each other) names its page.
      (let ((page (or (and (eq (window-buffer (selected-window)) (current-buffer))
                           (alist-get 'page (vellumory--reading-position (selected-window))))
                      vellumory--current-page 0)))
        (format "%s/%d" (mapconcat #'vellumory--page-description (vellumory--spread-pages page) "–")
                (length vellumory--pages)))
    "…"))

(defun vellumory--header-line ()
  "Return the header line: page, zoom, status, search status and caret.
In a text terminal, which shows the document as text, only the status until
that is there."
  (replace-regexp-in-string
   "%" "%%"
   (if (not (vellumory--shows-pages-p (selected-window)))
       (concat " " vellumory--status)
     (format " Page %s   %d%%   %s%s%s"
             (vellumory--page-string) (round (* 100 vellumory--zoom)) vellumory--status
             (if (string-empty-p vellumory--search-status) "" (concat " | " vellumory--search-status))
             (vellumory-caret--indicator)))
   t t))

(defvar save-place-mode)

(defun vellumory--forget-save-place ()
  "Keep documents out of saveplace's list.
Vellumory restores their exact position itself, and their point means
nothing.  `save-place-find-file-hook'
turns saving back on for files it knows; this runs after it, so a document's
old entry is dropped when it is next closed."
  (when (derived-mode-p 'vellumory-mode) (setq save-place-mode nil)))

(add-hook 'save-place-after-find-file-hook #'vellumory--forget-save-place)

;;;###autoload
(define-derived-mode vellumory-mode special-mode "Vellumory"
  "Read documents with continuous scrolling and incremental raster refinement.
A window in a text terminal shows the document as text (`vellumory-reflow').
\\{vellumory-mode-map}"
  ;; Batch sessions may drive the mode headlessly for tests and automation.
  (unless (or noninteractive (not (display-graphic-p)) (image-type-available-p 'pbm))
    (user-error "Vellumory needs an Emacs with image support"))
  ;; Missing, it can be downloaded (`vellumory-worker-auto-download'), or else it
  ;; is said plainly, rather than as Emacs's "Searching for program" error.
  (unless (or (and (file-name-absolute-p vellumory-program) (file-executable-p vellumory-program))
              (executable-find vellumory-program)
              (vellumory--offer-worker))
    (user-error "Vellumory's worker program `%s' was not found: M-x vellumory-doctor says how to get it, or set `vellumory-program'"
                vellumory-program))
  (let ((file (or vellumory--materialized (vellumory--materialize))))
    (setq vellumory--source-file (or vellumory--materialized
                                     (and buffer-file-name (not (file-remote-p buffer-file-name))
                                          (not vellumory--private-directory)
                                          ;; In an archive it has a name but no file.
                                          (file-exists-p buffer-file-name)
                                          (file-name-unquote (file-truename buffer-file-name))))
          vellumory--file file))
  (let ((inhibit-read-only t)) (erase-buffer))
  (vellumory--release-gap)
  (set-buffer-multibyte t)
  ;; The buffer holds only images and spaces; reordering them is most of a
  ;; scroll step's redisplay (measured 1.27 ms with it, 0.52 ms without).
  ;; Right-to-left page labels turn it back on (`vellumory--load-navigation').
  (setq-local bidi-display-reordering nil)
  (setq buffer-undo-list t)
  ;; The reading position is kept exactly by Vellumory; see
  ;; `vellumory--forget-save-place'.
  (setq-local save-place-mode nil)
  ;; The global mode's keymap comes before this mode's and would take the
  ;; vertical wheel; off in this buffer, `vellumory-wheel' reads the same
  ;; pixel deltas and scrolls the document by them.
  (setq-local pixel-scroll-precision-mode nil)
  ;; Scrolled sideways (zoomed, or fitted to the content) every line would show
  ;; a truncation arrow in the fringe: a page has no lines to continue.
  (setq-local fringe-indicator-alist (cons '(truncation nil nil) fringe-indicator-alist))
  (setq-local truncate-lines t cursor-type nil line-spacing 0 cursor-in-non-selected-windows nil
              auto-window-vscroll nil scroll-margin 0 scroll-conservatively 101
              ;; Point is not shown: horizontal scrolling is the reader's (zoom, fit to
              ;; the content), never redisplay's keeping point in view (with Doom's
              ;; hscroll-step it scrolled a fitted page 68 columns instead of 15).
              auto-hscroll-mode nil
              ;; Positions are exact pixels: in a window shorter than two strips no
              ;; row is wholly visible, and redisplay must not scroll to make one so.
              make-cursor-line-fully-visible nil
              ;; Point is never shown; a line highlight (Doom enables one in every
              ;; special-mode buffer) would only tint the margins of one strip.
              ;; An empty range: the window-sticky global mode (Doom's) does not
              ;; accept nil, which `hl-line-move' would.
              hl-line-range-function #'vellumory--no-line-highlight
              vellumory--spread vellumory-spread
              vellumory--single vellumory-single-page
              vellumory--from-confidential vellumory--opening-confidentially
              show-trailing-whitespace nil display-line-numbers nil
              buffer-auto-save-file-name nil backup-inhibited t
              revert-buffer-function (lambda (&rest _) (vellumory-reload))
              bookmark-make-record-function #'vellumory--bookmark-record
              imenu-create-index-function #'vellumory--imenu-index imenu-auto-rescan t
              mode-line-position '(:eval (concat " " (vellumory--page-string))))
  (when vellumory-open-as-book (vellumory--enter-book-view))
  (face-remap-add-relative 'default 'vellumory-desk)
  (when vellumory-header-line
    (setq-local header-line-format '(:eval (vellumory--header-line))))
  (add-hook 'write-contents-functions #'vellumory--write-contents nil t)
  (add-hook 'kill-buffer-hook #'vellumory--cleanup nil t)
  (add-hook 'change-major-mode-hook #'vellumory--restore-source nil t)
  (add-hook 'post-command-hook #'vellumory--refresh nil t)
  (add-hook 'pre-command-hook #'vellumory--defer-gc nil t)
  (add-hook 'window-size-change-functions #'vellumory--window-changed nil t)
  (add-hook 'window-buffer-change-functions #'vellumory--window-buffer-changed nil t)
  (add-hook 'window-buffer-change-functions #'vellumory--narrow-window-reflow nil t)
  (add-hook 'window-size-change-functions #'vellumory--narrow-window-reflow nil t)
  (vellumory--advise-recenter)
  ;; Frame-wide: a sidebar closes once its document leaves the frame.
  (add-hook 'window-buffer-change-functions #'vellumory--sidebar-follow)
  (add-hook 'window-buffer-change-functions #'vellumory--windows-left)
  (add-hook 'window-selection-change-functions #'vellumory--cursor-rests)
  (add-hook 'window-buffer-change-functions #'vellumory--cursor-rests)
  ;; Emacs starts the blinking again when a frame gets the focus: after that.
  (add-function :after after-focus-change-function #'vellumory--cursor-rests)
  (vellumory--cursor-rests)
  ;; Pages coloured after the theme follow it when it changes.
  (add-hook 'enable-theme-functions #'vellumory--theme-changed)
  (set-buffer-modified-p nil)
  (vellumory--start)
  (vellumory-reload)
  (vellumory--watch-file)
  ;; Scrolled by other means than this mode's commands, from notes say.
  (add-hook 'window-scroll-functions #'vellumory--window-scrolled nil t)
  (let ((buffer (current-buffer)))
    (vellumory--tick buffer)
    (setq vellumory--idle-timer (run-with-idle-timer 0.5 t #'vellumory--rested buffer))))

;; A clone would share the document's place in the worker, its images and its
;; watch, and take them along when it is killed.  Two windows show one buffer.
(put 'vellumory-mode 'no-clone t)
(put 'vellumory-mode 'no-clone-indirect t)

;;;###autoload
(defun vellumory-open (file &optional no-select)
  "Visit FILE in `vellumory-mode'.  Return the buffer; select it unless NO-SELECT."
  (interactive "fDocument: ")
  (unless (file-exists-p file) (user-error "No such file: %s" file))
  ;; Select this mode directly: other document modes would first convert or
  ;; hash the whole file (DocView computes an MD5 of every byte).
  (let* ((this (concat "\\`" (regexp-opt (delete-dups (list (expand-file-name file) (file-truename file))))
                       "\\'"))
         (buffer (let ((auto-mode-alist (cons (cons this 'vellumory-mode) auto-mode-alist))
                       ;; Only this file: a catch-all handler would also see
                       ;; `load' of the libraries the mode needs.
                       (file-name-handler-alist (cons (cons this #'vellumory--file-handler)
                                                      file-name-handler-alist))
                       (magic-mode-alist nil) (large-file-warning-threshold nil))
                   (find-file-noselect file nil nil))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'vellumory-mode) (vellumory-mode)))
    (unless no-select (pop-to-buffer-same-window buffer))
    buffer))

;; Right-click menus in the reader, its sidebars and its views.
(require 'vellumory-link-preview)
(require 'vellumory-context)
(vellumory-context-install)

(provide 'vellumory)
;;; vellumory.el ends here
