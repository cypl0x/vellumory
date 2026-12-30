;;; vellumory-select.el --- Links, text selection and page overlays -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Wolfhard Prell

;; Author: Wolfhard Prell <mail@wolfhard.net>
;; URL: https://github.com/cypl0x/vellumory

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
;; Mouse selection (drag, double-click words, triple-click lines, across
;; pages), copying, clickable links with hover help, keyboard link hints,
;; and the overlay description that the worker composites into sharp tiles.

;;; Code:
(require 'cl-lib)
(require 'browse-url)

(defvar vellumory--pages)
(defvar vellumory--hash)
(defvar vellumory--generation)
(defvar vellumory--visible)
(defvar vellumory-theme)
(declare-function vellumory--theme "vellumory" ())
(declare-function vellumory--choose "vellumory-install" (prompt collection))
(defvar vellumory--last-motion)
(declare-function vellumory--rpc "vellumory" (method params callback &optional id))
(declare-function vellumory--refresh "vellumory" (&optional force))
(declare-function vellumory--await-sharp "vellumory" ())
(declare-function vellumory--restore-position "vellumory" (position &optional window))
(declare-function vellumory--points-per-pixel "vellumory" (page))
(declare-function vellumory--note-motion "vellumory" (pixels))
(declare-function vellumory--tile-row "vellumory" (tile))
(declare-function vellumory--tile-left "vellumory" (tile))
(declare-function vellumory--tile-right "vellumory" (tile))
(declare-function vellumory--row-page "vellumory" (row))
(declare-function vellumory--tile-page "vellumory" (tile))
(declare-function vellumory--form-field-at "vellumory-form" (page x y))
(declare-function vellumory-fill-field "vellumory-form" (field))
(declare-function vellumory--caret-quads "vellumory-caret" (page))
(declare-function vellumory-caret--place-at "vellumory-caret" (page x y))
(defvar vellumory-caret-mode)
(declare-function vellumory--row-top "vellumory" (row))
(declare-function vellumory--row-bottom "vellumory" (row))
(declare-function vellumory--search-page-quads "vellumory-search" (page))
(declare-function vellumory--diff-quads "vellumory-diff" (page))
(declare-function vellumory--sync-quads "vellumory-sync" (page))

(defgroup vellumory-select nil "Links and selection." :group 'vellumory)
(defcustom vellumory-confirm-external-links t
  "Ask before opening links that leave the document." :type 'boolean)
(defcustom vellumory-link-hint-keys "asdfghjklqwertyuiopzxcvbnm"
  "Characters used to label visible links for `vellumory-follow-link'." :type 'string)

(defface vellumory-highlight-match '((t :background "#ffe14d")) "Search matches.")
(defface vellumory-highlight-current '((t :background "#ff8c1a")) "The current search match.")
(defface vellumory-highlight-selection '((t :background "#8fb8ff")) "Selected text.")
(defface vellumory-highlight-hint '((t :background "#7ee07e")) "Link hint areas.")

(defvar-local vellumory--links nil "Page → vector of link alists, or `pending'.")
(defvar-local vellumory--selection nil "List of (PAGE TEXT QUADS) in document order.")
(defvar-local vellumory--selection-clearings 0 "How often the selection was cleared.")
(defvar-local vellumory--selection-mode 'chars)
(defvar-local vellumory--hints nil "Pages → list of link quads shown as hints.")
(defvar vellumory--annotation-drag)
(defvar vellumory--book-view)
(declare-function vellumory--turns-sideways-p "vellumory" ())
(declare-function vellumory--turn-sideways "vellumory" (side count))
(declare-function vellumory--movable-annotation-at "vellumory-annotate" (location))
(declare-function vellumory--drag-annotation "vellumory-annotate" (annotation start))

(declare-function vellumory--terminal-only-p "vellumory" ())
(defvar vellumory--process)
(declare-function vellumory-terminal--pages-in-view "vellumory-terminal" ())

;;;; Overlays composited by the worker

(defun vellumory--face-rgba (face alpha)
  "Return FACE's background color as a vector [R G B ALPHA] of 0-255 values.
A face without a background color counts as yellow."
  (let ((rgb (color-name-to-rgb (or (face-background face nil t) "yellow"))))
    (vconcat (mapcar (lambda (c) (round (* 255 c))) rgb) (list alpha))))

(defun vellumory--rect-quad (x0 y0 x1 y1)
  "Return the quad of the rectangle from X0, Y0 to X1, Y1.
Its corners are X0 Y0, X1 Y0, X1 Y1 and X0 Y1, in one flat vector."
  (vector x0 y0 x1 y0 x1 y1 x0 y1))

(defun vellumory--page-overlay (page)
  "Overlay description for PAGE, or nil.  Kinds index the palette."
  (let ((dark (memq (vellumory--theme) '(tint invert))) quads kinds)
    (dolist (entry (vellumory--search-page-quads page))
      (push (car entry) quads) (push (if (cdr entry) 1 0) kinds))
    (dolist (selection vellumory--selection)
      (when (= (car selection) page)
        (cl-loop for quad across (nth 2 selection)
                 do (push (vellumory--quad-vector quad) quads) (push 2 kinds))))
    (dolist (quad (alist-get page vellumory--hints))
      (push quad quads) (push 3 kinds))
    (dolist (quad (vellumory--diff-quads page))
      (push quad quads) (push 4 kinds))
    (dolist (quad (vellumory--sync-quads page))
      (push quad quads) (push 1 kinds))
    (dolist (quad (vellumory--caret-quads page))
      (push quad quads) (push 5 kinds))
    ;; Where a dragged annotation would land, in the colour of link hints.
    (when (eql (car vellumory--annotation-drag) page)
      (push (cdr vellumory--annotation-drag) quads) (push 3 kinds))
    (when quads
      (let ((alpha (if dark 110 255)))
        `((quads . ,(vconcat (nreverse quads))) (kinds . ,(vconcat (nreverse kinds)))
          (palette . [,(vellumory--face-rgba 'vellumory-highlight-match alpha)
                      ,(vellumory--face-rgba 'vellumory-highlight-current alpha)
                      ,(vellumory--face-rgba 'vellumory-highlight-selection alpha)
                      ,(vellumory--face-rgba 'vellumory-highlight-hint alpha)
                      ,(vellumory--face-rgba 'vellumory-highlight-added alpha)
                      ,(vellumory--face-rgba 'cursor 255)])
          (blend . ,(if dark "normal" "multiply")))))))

(defun vellumory--quad-vector (quad)
  "Return the alist QUAD as a vector [X0 Y0 X1 Y1 X2 Y2 X3 Y3]."
  (vector (alist-get 'x0 quad) (alist-get 'y0 quad) (alist-get 'x1 quad) (alist-get 'y1 quad)
          (alist-get 'x2 quad) (alist-get 'y2 quad) (alist-get 'x3 quad) (alist-get 'y3 quad)))

;;;; Coordinates

(defun vellumory--event-location (posn)
  "(PAGE X Y) in page points for the tile under POSN, or nil."
  (when-let* (((not (memq (posn-area posn) '(left-fringe right-fringe))))
              (pos (posn-point posn))
              ;; Left of the page is the line's prefix, a string at the tile's position.
              ((not (posn-string posn)))
              (tile (and (integer-or-marker-p pos) (get-text-property pos 'vellumory-tile)))
              (xy (posn-object-x-y posn)))
    (let* ((row (vellumory--tile-row tile)) (page (vellumory--tile-page tile))
           (k (vellumory--points-per-pixel page)))
      (list page (* k (+ (vellumory--tile-left tile) (car xy)))
            (* k (+ (vellumory--row-top row) (cdr xy)))))))

;;;; Links

(defvar vellumory--visible-and-near)
(declare-function vellumory--tile-image "vellumory" (tile))
(declare-function vellumory--put-display "vellumory" (tile display))
(declare-function vellumory--decorate-tile "vellumory" (tile image))

(defun vellumory--redecorate-page (page)
  "Give sharp tiles of PAGE the link areas that arrived after they did.
No new raster work: only the display property gains its image map."
  (dolist (tile vellumory--visible-and-near)
    (when-let* (((= page (vellumory--tile-page tile)))
                (image (vellumory--tile-image tile)))
      (vellumory--put-display tile (vellumory--decorate-tile tile image)))))

(defun vellumory--ensure-links (page)
  "Request PAGE's links once; return them when known."
  (let ((known (gethash page vellumory--links)))
    (cond ((vectorp known) known)
          ((eq known 'pending) nil)
          (t (puthash page 'pending vellumory--links)
             (let ((hash vellumory--hash))
               (vellumory--rpc "links" `((page . ,page))
                               (lambda (reply)
                                 (when (equal hash vellumory--hash)
                                   (puthash page (or (alist-get 'links (alist-get 'result reply)) [])
                                            vellumory--links)
                                   (vellumory--redecorate-page page)))))
             nil))))

(defun vellumory--link-at (page x y)
  "Return the link on PAGE whose rectangle contains point X, Y, or nil.
Links not known yet are requested and count as none."
  (cl-find-if (lambda (link)
                (and (<= (alist-get 'x0 link) x (alist-get 'x1 link))
                     (<= (alist-get 'y0 link) y (alist-get 'y1 link))))
              (vellumory--ensure-links page)))

(defun vellumory--link-help (link)
  "Return the help text of LINK: the page it goes to, else its URI."
  (if (alist-get 'page link)
      (format "Go to page %d" (1+ (alist-get 'page link)))
    (alist-get 'uri link)))

(defvar vellumory-link-preview)
(declare-function vellumory--link-preview-hover "vellumory-link-preview" (window link))

(defun vellumory--link-echo (link)
  "Help echo for LINK: where it goes, in words.
For a link within the document it is a function that also starts its
preview, which then says it instead (see `vellumory-link-preview')."
  (let ((help (vellumory--link-help link)))
    (if (natnump (alist-get 'page link))
        (lambda (window _object _position)
          (vellumory--link-preview-hover window link)
          (unless (and vellumory-link-preview (display-graphic-p (window-frame window))) help))
      help)))

(defun vellumory--link-map (tile)
  "Image map giving TILE's links a hand pointer and help text."
  (when vellumory--links
    (let* ((row (vellumory--tile-row tile)) (page (vellumory--tile-page tile))
           (links (vellumory--ensure-links page))
           (k (vellumory--points-per-pixel page))
           (left (vellumory--tile-left tile)) (top (vellumory--row-top row))
           (width (- (vellumory--tile-right tile) left))
           (height (- (vellumory--row-bottom row) top))
           areas)
      (cl-loop for link across links do
               (let ((x0 (max 0 (- (round (/ (alist-get 'x0 link) k)) left)))
                     (y0 (max 0 (- (round (/ (alist-get 'y0 link) k)) top)))
                     (x1 (min width (- (round (/ (alist-get 'x1 link) k)) left)))
                     (y1 (min height (- (round (/ (alist-get 'y1 link) k)) top))))
                 (when (and (< x0 x1) (< y0 y1))
                   (push `((rect . ((,x0 . ,y0) . (,x1 . ,y1))) vellumory-link
                           (pointer hand help-echo ,(vellumory--link-echo link)))
                         areas))))
      areas)))

(defun vellumory--open-uri (uri)
  "Hand URI, an address from the document, to `browse-url'.
A web or mail address after asking when `vellumory-confirm-external-links'
is non-nil; any other kind (file:, man: and whatever else a document
names) only after asking, whatever that option says."
  (unless (string-empty-p uri)
    (when (if (string-match-p "\\`\\(?:https?://\\|mailto:\\)" uri)
              (or (not vellumory-confirm-external-links) (y-or-n-p (format "Open %s? " uri)))
            (yes-or-no-p (format "%s is not a web address.  Hand it to the system all the same? " uri)))
      (browse-url uri))))

(defun vellumory--visit-link (link)
  "Follow LINK: show its target in the document, or open its URI.
Going to a page is a jump `vellumory-history-back' returns from.  A URI is
opened with `browse-url', after asking when
`vellumory-confirm-external-links' is non-nil."
  (if-let* ((page (alist-get 'page link)))
      (progn
        (setq vellumory--last-motion 0.0)
        (push-mark nil t)
        (vellumory--remember-position)
        (vellumory--restore-position `((page . ,page) (y . ,(max 0 (- (alist-get 'y link) 12)))))
        (vellumory--refresh t)
        (vellumory--await-sharp))
    (vellumory--open-uri (alist-get 'uri link))))

;;;; History of jumps

(defvar-local vellumory--back nil)
(defvar-local vellumory--forward nil)
(declare-function vellumory--reading-position "vellumory" (&optional window))

(defvar vellumory-follow-mode)
(defvar vellumory-follow--anchor)
(defconst vellumory--places-kept 100 "Positions kept to return to, the newest.")

(defun vellumory--place ()
  "The reading position, to return to.
Of windows that follow each other it also names the one it is of, for the
same page in another of them is another view."
  (when-let* ((position (vellumory--reading-position)))
    (if vellumory-follow-mode
        (cons (cons 'window (get-buffer-window (current-buffer))) position)
      position)))

(defun vellumory--place-window (place)
  "The window PLACE is of if that still follows others here, else nil."
  (let ((window (alist-get 'window place)))
    (and vellumory-follow-mode (window-live-p window)
         (eq (window-buffer window) (current-buffer))
         window)))

(defun vellumory--at-place-p (place)
  "Non-nil if PLACE is what is shown now, but for rounding."
  (when-let* ((here (vellumory--reading-position (vellumory--place-window place))))
    (and (eql (alist-get 'page here) (alist-get 'page place))
         (< (abs (- (alist-get 'y here) (alist-get 'y place))) 2))))

(defun vellumory--remember-position (&optional place)
  "Record PLACE, by default the one shown, for `vellumory-history-back'.
The positions `vellumory-history-forward' would return to are forgotten."
  (when-let* ((place (or place (vellumory--place))))
    (setq vellumory--forward nil)
    (unless (equal place (car vellumory--back))
      (push place vellumory--back)
      (when (nthcdr vellumory--places-kept vellumory--back)
        (setq vellumory--back (take vellumory--places-kept vellumory--back))))))

(defun vellumory--return-to (places)
  "Show the first of PLACES that is not shown already; return those after it.
Return the symbol `none' if there is none."
  (while (and places (vellumory--at-place-p (car places))) (setq places (cdr places)))
  (if (null places) 'none
    ;; The others follow the window the place is of, whichever is selected.
    (let* ((window (vellumory--place-window (car places)))
           (vellumory-follow--anchor window))
      (vellumory--restore-position (car places) window)
      (vellumory--refresh t)
      (vellumory--await-sharp))
    (cdr places)))

(defun vellumory-history-back ()
  "Return to the position before the last jump.
Following a link is one, and so is going to a page, a heading or a match;
turning pages and scrolling are not."
  (interactive)
  (let* ((here (vellumory--place)) (left (vellumory--return-to vellumory--back)))
    (when (eq left 'none) (user-error "No earlier position"))
    (setq vellumory--back left)
    (when here (push here vellumory--forward))))

(defun vellumory-history-forward ()
  "Undo `vellumory-history-back'."
  (interactive)
  (let* ((here (vellumory--place)) (left (vellumory--return-to vellumory--forward)))
    (when (eq left 'none) (user-error "No later position"))
    (setq vellumory--forward left)
    (when here (push here vellumory--back))))

(defun vellumory--await-links (pages)
  "Wait up to a second until the links of PAGES are known."
  (let ((deadline (+ (float-time) 1)))
    ;; Each is asked for before the first is waited for.
    (while (and (memq nil (mapcar #'vellumory--ensure-links pages))
                (process-live-p vellumory--process) (< (float-time) deadline))
      (accept-process-output vellumory--process 0.01))))

(defun vellumory-follow-link ()
  "Label every visible link and follow the one whose label is typed."
  (interactive)
  (let ((candidates nil)
        (pages (delete-dups (if (vellumory--terminal-only-p) (vellumory-terminal--pages-in-view)
                              (mapcar #'vellumory--tile-page vellumory--visible)))))
    (vellumory--await-links pages)
    (dolist (page pages)
      (cl-loop for link across (or (vellumory--ensure-links page) [])
               do (push (cons page link) candidates)))
    (unless candidates (user-error "No links visible (or still loading)"))
    (setq candidates (nreverse candidates))
    (let* ((keys vellumory-link-hint-keys)
           (labels (vellumory--hint-labels (length candidates) keys))
           (table (cl-mapcar #'cons labels candidates)))
      (setq vellumory--hints
            (mapcar (lambda (page)
                      (cons page (cl-loop for (_ . (p . link)) in table when (= p page)
                                          collect (vellumory--rect-quad
                                                   (alist-get 'x0 link) (alist-get 'y0 link)
                                                   (alist-get 'x1 link) (alist-get 'y1 link)))))
                    pages))
      (vellumory--refresh t)
      (unwind-protect
          (let* ((choice (vellumory--choose
                          "Link: "
                          (mapcar (lambda (entry)
                                    (concat (car entry) "  " (vellumory--link-help (cddr entry))))
                                  table)))
                 (label (car (split-string choice " "))))
            (when-let* ((entry (assoc label table))) (vellumory--visit-link (cddr entry))))
        (setq vellumory--hints nil)
        (vellumory--refresh t)))))

(defun vellumory--hint-labels (count keys)
  "Return COUNT distinct labels made of the characters of the string KEYS.
All labels have the same length, the shortest that suffices."
  (let ((width 1) labels)
    (while (> count (expt (length keys) width)) (cl-incf width))
    (dotimes (i count)
      (let ((n i) (label ""))
        (dotimes (_ width)
          (setq label (concat (string (aref keys (% n (length keys)))) label) n (/ n (length keys))))
        (push label labels)))
    (nreverse labels)))

;;;; Selection

(defun vellumory--select-range (start end mode callback)
  "Select from START to END, each (PAGE X Y), in units of MODE.
MODE is `chars', `words' or `lines'.  The worker selects on every page in
between; CALLBACK then gets a list of (PAGE TEXT QUADS) in page order."
  (let* ((a (if (or (< (car start) (car end))
                    (and (= (car start) (car end)) (<= (nth 2 start) (nth 2 end))))
                start end))
         (b (if (eq a start) end start))
         (pages (number-sequence (car a) (car b)))
         (results (make-vector (length pages) nil))
         (remaining (length pages)) (hash vellumory--hash))
    (cl-loop for page in pages for index from 0 do
             (let ((index index) (page page))
               (vellumory--rpc
                "select"
                `((page . ,page) (mode . ,(symbol-name mode))
                  ,@(and (= page (car a)) `((start . ((x . ,(nth 1 a)) (y . ,(nth 2 a))))))
                  ,@(and (= page (car b)) `((end . ((x . ,(nth 1 b)) (y . ,(nth 2 b)))))))
                (lambda (reply)
                  (when (equal hash vellumory--hash)
                    (let ((result (alist-get 'result reply)))
                      (aset results index (list page (or (alist-get 'text result) "")
                                                (or (alist-get 'quads result) []))))
                    (when (zerop (cl-decf remaining))
                      (funcall callback (append results nil))))))))))

(defun vellumory--set-selection (selections)
  "Show SELECTIONS, less those without text, as the selection.
On a graphical display its text also becomes the primary selection."
  (setq vellumory--selection (cl-remove-if (lambda (s) (equal (nth 1 s) "")) selections))
  (vellumory--refresh t)
  (let ((text (vellumory-selection-text)))
    (when (and text (display-graphic-p))
      (gui-set-selection 'PRIMARY text))))

(defun vellumory-selection-text ()
  "The selected text, or nil."
  (when vellumory--selection
    (mapconcat (lambda (s) (nth 1 s)) vellumory--selection "\n")))

(defun vellumory-copy-selection ()
  "Copy the selected text to the kill ring."
  (interactive)
  (let ((text (vellumory-selection-text)))
    (unless text (user-error "No text selected"))
    (kill-new text)
    (message "Copied %d characters" (length text))))

(defun vellumory--select-and-set (start end mode)
  "Make the text from START to END, in units of MODE, the selection.
Clearing the selection before the worker has answered prevails."
  (let ((clearings vellumory--selection-clearings))
    (vellumory--select-range start end mode
                             (lambda (selections)
                               (when (eql clearings vellumory--selection-clearings)
                                 (vellumory--set-selection selections))))))

(defun vellumory-clear-selection ()
  "Remove the text selection."
  (interactive)
  (cl-incf vellumory--selection-clearings)
  (when vellumory--selection (setq vellumory--selection nil) (vellumory--refresh t)))

(defun vellumory--clicked-p ()
  "Wait for the button pressed to be let go; return non-nil if it was a click.
The page turns only then: input after it would end the turn being drawn."
  (let ((next (track-mouse (cl-loop for next = (read-event) while (mouse-movement-p next)
                                    finally return next))))
    (if (eq (event-basic-type next) 'mouse-1) (not (memq 'drag (event-modifiers next)))
      (push next unread-command-events)
      nil)))

(defun vellumory-mouse-press (event)
  "Follow a link, or select text by dragging from EVENT.
Dragging a note or another placed annotation moves it instead."
  (interactive "e")
  (let* ((posn (event-start event)) (window (posn-window posn)))
    (when (windowp window)
      ;; Beside the pages of the book view, but not when the click selects the window.
      (when (and vellumory--book-view (eq window (selected-window))
                 (memq (posn-area posn) '(nil left-fringe right-fringe))
                 (not (vellumory--event-location posn)) (vellumory--turns-sideways-p)
                 (vellumory--clicked-p))
        (vellumory--turn-sideways (pcase (posn-area posn)
                                     ('left-fringe 'left) ('right-fringe 'right)
                                     (_ (if (< (* 2 (car (posn-x-y posn))) (window-body-width window t)) 'left 'right))) 1))
      (select-window window)
      (when-let* ((start (vellumory--event-location posn)))
        (if-let* ((annotation (vellumory--movable-annotation-at start)))
            (vellumory--drag-annotation annotation start)
          (let ((link (apply #'vellumory--link-at start)) (field (apply #'vellumory--form-field-at start))
                (moved nil) (last start) (busy nil) (dragging t) (buffer (current-buffer)) extend)
            ;; One request at a time.  When its answer comes and the mouse has
            ;; moved on meanwhile, ask again: the mouse may rest now, and the
            ;; highlight would stay behind it until the next movement.
            (setq extend
                  (lambda ()
                    (let ((asked last))
                      (setq busy t)
                      (vellumory--select-range
                       start asked 'chars
                       (lambda (selections)
                         (setq busy nil)
                         (when (and dragging (buffer-live-p buffer))
                           (with-current-buffer buffer
                             (setq vellumory--selection selections)
                             (vellumory--refresh t)
                             (unless (equal asked last) (funcall extend)))))))))
            (track-mouse
              (cl-loop for next = (read-event)
                       while (mouse-movement-p next)
                       do (when-let* ((here (vellumory--event-location (event-start next))))
                            (when (and (not (equal here last))
                                       (> (+ (abs (- (nth 1 here) (nth 1 start)))
                                             (abs (- (nth 2 here) (nth 2 start)))
                                             (if (= (car here) (car start)) 0 1000))
                                          2))
                              (setq moved t last here)
                              (unless busy (funcall extend))))))
            (setq dragging nil)
            (cond (moved (vellumory--select-and-set start last 'chars))
                  (field (vellumory-fill-field field))
                  (link (vellumory--visit-link link))
                  (vellumory-caret-mode (apply #'vellumory-caret--place-at start))
                  (t (vellumory-clear-selection)))))))))

(defun vellumory--mouse-select-unit (event mode)
  "Select the unit of MODE, `words' or `lines', under EVENT."
  (when-let* ((posn (event-start event)) (here (vellumory--event-location posn)))
    (vellumory--select-and-set here here mode)))

(defun vellumory-mouse-select-word (event)
  "Select the word under EVENT." (interactive "e")
  (vellumory--mouse-select-unit event 'words))

(defun vellumory-mouse-select-line (event)
  "Select the line under EVENT." (interactive "e")
  (vellumory--mouse-select-unit event 'lines))

(provide 'vellumory-select)
;;; vellumory-select.el ends here
