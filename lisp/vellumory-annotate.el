;;; vellumory-annotate.el --- Highlights, underlines and notes -*- lexical-binding: t; -*-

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
;; Annotations are recorded, undoable edits like every other change.  Mark
;; the selected text (`a h' highlight, `a u' underline, `a s' strike out,
;; `a q' squiggly underline), click to place a note (`a n'), or write text
;; on the page where you click (`a t').  The marked text becomes the
;; annotation's contents unless a comment is given (with a prefix argument),
;; so the annotation reads well to screen readers too.
;; `a l' lists every annotation: RET shows it, `e' edits its text, `c' and
;; `o' change its colour and opacity, `d' deletes it.  Hovering an annotation
;; on the page shows its text; dragging a note moves it, and the right-click
;; menu changes, moves or deletes any annotation.

;;; Code:
(require 'cl-lib)
(require 'color)
(require 'tabulated-list)

(defvar vellumory--selection)
(defvar vellumory--pages)
(defvar vellumory--hash)
(declare-function vellumory--edit "vellumory-edit" (operation &optional failure success))
(declare-function vellumory--rpc "vellumory" (method params callback &optional id))
(declare-function vellumory--restore-position "vellumory" (position &optional window))
(declare-function vellumory--refresh "vellumory" (&optional force))
(declare-function vellumory--quad-vector "vellumory-select" (quad))
(declare-function vellumory-clear-selection "vellumory-select" ())
(declare-function vellumory--event-location "vellumory-select" (posn))
(declare-function vellumory--redecorate-page "vellumory-select" (page))
(declare-function vellumory--remember-position "vellumory-select" ())
(declare-function vellumory--page-description "vellumory-navigation" (page))
(declare-function vellumory--pdf-date "vellumory-details" (date))
(declare-function vellumory--points-per-pixel "vellumory" (page))
(declare-function vellumory--tile-row "vellumory" (tile))
(declare-function vellumory--tile-page "vellumory" (tile))
(declare-function vellumory--tile-left "vellumory" (tile))
(declare-function vellumory--tile-right "vellumory" (tile))
(declare-function vellumory--row-top "vellumory" (row))
(declare-function vellumory--row-bottom "vellumory" (row))
(declare-function vellumory--rect-quad "vellumory-select" (x0 y0 x1 y1))

(defgroup vellumory-annotate nil "Annotations." :group 'vellumory)

(defcustom vellumory-annotation-author (or user-full-name "")
  "Author recorded in new annotations." :type 'string)

(defcustom vellumory-annotation-colors
  '((Highlight 1.0 0.85 0.2) (Underline 0.1 0.45 0.9) (StrikeOut 0.85 0.15 0.15)
    (Squiggly 0.2 0.65 0.3) (Text 1.0 0.85 0.2) (FreeText 0.0 0.0 0.0))
  "RGB colours, 0 to 1, of each kind of annotation; of the text for FreeText."
  :type '(alist :key-type symbol))

(defcustom vellumory-annotation-text-size 12
  "Points of the text written on pages (`vellumory-add-text'), 4 to 144."
  :type 'number)

(defcustom vellumory-note-input 'buffer
  "Where the text of a note, a comment or text on the page is typed.
`buffer': in a window below the document, with as many lines as it
takes, in `vellumory-note-major-mode'.  `minibuffer': on one line."
  :type '(choice (const :tag "A buffer below the document" buffer)
                 (const :tag "The minibuffer" minibuffer)))

(defcustom vellumory-note-major-mode #'text-mode
  "Major mode of the buffer a note is written in, such as `org-mode'.
The text goes into the document as typed: nothing there renders markup."
  :type 'function)

;;;; Typing the text

(defvar vellumory--note-text nil
  "The text finished with `vellumory-note-edit-done', for its reader.")

(defun vellumory-note-edit-done ()
  "Take the text of this buffer for the note."
  (interactive)
  (setq vellumory--note-text (buffer-substring-no-properties (point-min) (point-max)))
  (exit-recursive-edit))

(defun vellumory-note-edit-abort ()
  "Give up the note: nothing is written to the document."
  (interactive)
  (abort-recursive-edit))

(defvar-keymap vellumory-note-edit-mode-map
  :doc "Keys while a note is written in its buffer."
  "C-c C-c" #'vellumory-note-edit-done
  "C-x C-s" #'vellumory-note-edit-done
  "C-c C-k" #'vellumory-note-edit-abort)

(define-minor-mode vellumory-note-edit-mode
  "Finish or give up the note written in this buffer.
\\{vellumory-note-edit-mode-map}"
  :lighter " Note" :interactive nil)

;;;###autoload
(defun vellumory--read-note (what &optional initial)
  "Read the text of WHAT, such as \"Note\", from the user; start with INITIAL.
In a buffer below the document, or in the minibuffer: see
`vellumory-note-input'.  Giving up quits the command that asked."
  (if (or noninteractive (eq vellumory-note-input 'minibuffer))
      (read-string (concat what ": ") initial)
    (let ((buffer (generate-new-buffer (format "*Vellumory: %s*" (downcase what))))
          (windows (current-window-configuration)))
      (setq vellumory--note-text nil)
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (funcall vellumory-note-major-mode)
              (when initial (insert initial))
              (set-buffer-modified-p nil)
              (setq buffer-undo-list nil)
              (vellumory-note-edit-mode 1)
              (setq-local header-line-format
                          (substitute-command-keys
                           (format "%s: \\`C-c C-c' takes it, \\`C-c C-k' gives up" what))))
            (pop-to-buffer buffer '(display-buffer-below-selected (window-height . 8)))
            ;; Typing is what this buffer is for.
            (when (and (bound-and-true-p evil-local-mode) (fboundp 'evil-insert-state))
              (evil-insert-state))
            (recursive-edit)
            (unless vellumory--note-text (user-error "%s given up" what))
            (string-trim-right vellumory--note-text))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (set-window-configuration windows)))))

;;;; Creating

(defun vellumory--annotation-operation (kind page &rest fields)
  "The edit operation adding a KIND annotation on zero-based PAGE.
FIELDS is a plist of the optional :quads, :rect and :contents."
  `((op . "annotate") (page . ,(1+ page)) (kind . ,kind)
    (quads . ,(or (plist-get fields :quads) [])) (rect . ,(or (plist-get fields :rect) []))
    (color . ,(vconcat (alist-get (intern kind) vellumory-annotation-colors)))
    (contents . ,(or (plist-get fields :contents) "")) (author . ,vellumory-annotation-author)
    ,@(and (equal kind "FreeText") `((size . ,vellumory-annotation-text-size)))
    ;; Recorded, so replaying the edit dates the annotation identically.
    (time . ,(floor (float-time)))))

(declare-function vellumory-caret--await-selection "vellumory-caret" ())

(defun vellumory--annotate-selection (kind comment)
  "Mark the selection with a KIND annotation per page.
Its contents are COMMENT, or else the marked text."
  ;; Keys typed fast come before the answer to the caret's last move.
  (when (bound-and-true-p vellumory-caret-mode) (vellumory-caret--await-selection))
  (unless vellumory--selection (user-error "Select text first: drag, or double- or triple-click"))
  (pcase-dolist (`(,page ,text ,quads) vellumory--selection)
    (when (> (length quads) 0)
      (vellumory--edit
       (vellumory--annotation-operation
        kind page :contents (or comment (string-trim (replace-regexp-in-string "[ \t\n]+" " " text)))
        :quads (vconcat (cl-loop for quad across quads append (append (vellumory--quad-vector quad) nil)))))))
  (vellumory-clear-selection))

(defun vellumory--comment (arg)
  "A comment read from the user when ARG, the prefix argument, is non-nil."
  (and arg (vellumory--read-note "Comment")))

;;;###autoload
(defun vellumory-highlight (&optional comment)
  "Highlight the selected text; with a prefix argument, ask for a COMMENT."
  (interactive (list (vellumory--comment current-prefix-arg)))
  (vellumory--annotate-selection "Highlight" comment))

;;;###autoload
(defun vellumory-underline (&optional comment)
  "Underline the selected text; with a prefix argument, ask for a COMMENT."
  (interactive (list (vellumory--comment current-prefix-arg)))
  (vellumory--annotate-selection "Underline" comment))

;;;###autoload
(defun vellumory-strike-out (&optional comment)
  "Strike out the selected text; with a prefix argument, ask for a COMMENT."
  (interactive (list (vellumory--comment current-prefix-arg)))
  (vellumory--annotate-selection "StrikeOut" comment))

;;;###autoload
(defun vellumory-squiggly (&optional comment)
  "Underline the selected text with a squiggle.
With a prefix argument, ask for a COMMENT."
  (interactive (list (vellumory--comment current-prefix-arg)))
  (vellumory--annotate-selection "Squiggly" comment))

(defun vellumory--read-click (prompt)
  "The place, (PAGE X Y), of the next click in this window, asked with PROMPT."
  (let ((window (selected-window)) location)
    (while (not location)
      (let ((event (read-event prompt)))
        (when (and (memq (car-safe event) '(mouse-1 down-mouse-1))
                   (eq window (posn-window (event-start event))))
          (setq location (vellumory--event-location (event-start event))))))
    location))

;;;###autoload
(defun vellumory-add-note (location contents)
  "Put a note with CONTENTS at LOCATION, (PAGE X Y), chosen by a click."
  (interactive (list (vellumory--read-click "Click where the note goes") (vellumory--read-note "Note")))
  (pcase-let ((`(,page ,x ,y) location))
    (vellumory--edit (vellumory--annotation-operation "Text" page :contents contents :rect (vector x y x y)))))

;;;###autoload
(defun vellumory-add-text (location contents)
  "Write CONTENTS on the page at LOCATION, (PAGE X Y), chosen by a click.
The text starts there, `vellumory-annotation-text-size' points large and
in the colour of FreeText in `vellumory-annotation-colors'.  Each line
typed is a line on the page.  Its font is embedded, so PDF/A documents
stay PDF/A."
  (interactive (list (vellumory--read-click "Click where the text goes") (vellumory--read-note "Text")))
  (when (string-blank-p contents) (user-error "No text to write"))
  (pcase-let ((`(,page ,x ,y) location))
    (vellumory--edit (vellumory--annotation-operation "FreeText" page :contents contents :rect (vector x y x y)))))

;;;; Reading: hover text on pages

(defvar-local vellumory--annotations nil "(HASH . table of page → vector of annotations or `pending').")

(defun vellumory--ensure-annotations (page)
  "PAGE's annotations once known; ask the worker the first time."
  (unless (equal (car vellumory--annotations) vellumory--hash)
    (setq vellumory--annotations (cons vellumory--hash (make-hash-table :test #'eql))))
  (let* ((table (cdr vellumory--annotations)) (known (gethash page table)))
    (cond ((vectorp known) known)
          ((eq known 'pending) nil)
          (t (puthash page 'pending table)
             (let ((hash vellumory--hash))
               (vellumory--rpc "annotations" `((page . ,page))
                               (lambda (reply)
                                 (when (equal hash vellumory--hash)
                                   (puthash page (or (alist-get 'annotations (alist-get 'result reply)) [])
                                            table)
                                   (vellumory--redecorate-page page)))))
             nil))))

(defun vellumory--annotation-help (annotation)
  "The hover text of ANNOTATION: its type, author and contents."
  (let ((contents (alist-get 'contents annotation)) (author (alist-get 'author annotation)))
    (concat (alist-get 'type annotation)
            (if (and author (not (string-empty-p author))) (concat " · " author) "")
            (if (and contents (not (string-empty-p contents))) (concat ": " contents) ""))))

(defun vellumory--annotation-areas (tile)
  "Image-map areas showing the text of TILE's annotations on hover."
  (when vellumory--pages
    (let* ((row (vellumory--tile-row tile)) (page (vellumory--tile-page tile))
           (annotations (vellumory--ensure-annotations page))
           (k (vellumory--points-per-pixel page))
           (left (vellumory--tile-left tile)) (top (vellumory--row-top row))
           (width (- (vellumory--tile-right tile) left))
           (height (- (vellumory--row-bottom row) top))
           areas)
      (seq-doseq (annotation annotations)
        (let* ((rect (alist-get 'rect annotation))
               (x0 (max 0 (- (round (/ (aref rect 0) k)) left))) (y0 (max 0 (- (round (/ (aref rect 1) k)) top)))
               (x1 (min width (- (round (/ (aref rect 2) k)) left)))
               (y1 (min height (- (round (/ (aref rect 3) k)) top))))
          (when (and (< x0 x1) (< y0 y1))
            (push `((rect . ((,x0 . ,y0) . (,x1 . ,y1))) vellumory-annotation
                    (help-echo ,(vellumory--annotation-echo annotation)))
                  areas))))
      areas)))

;;;; Reading: a note's text in a frame of its own

(defcustom vellumory-note-preview t
  "Non-nil shows the text of an annotation the mouse rests on in a small frame.
There it keeps its lines and is shown as `vellumory-note-major-mode'
shows it.  Otherwise, and on a text terminal, it is a tooltip or a line
in the echo area."
  :type 'boolean)

(defcustom vellumory-note-preview-delay 0.3
  "Seconds the mouse rests on an annotation before its text is shown."
  :type 'number)

(defcustom vellumory-note-preview-size '(60 . 16)
  "The most columns and lines of the frame that shows an annotation's text.
Longer lines are wrapped; of more lines the first are shown."
  :type '(cons (natnum :tag "Columns") (natnum :tag "Lines")))

(defvar vellumory--note-preview nil
  "The annotation shown or waited on.
A plist: :annotation, :window, :timer, :watch.")
(defvar vellumory--note-preview-frame nil "The child frame showing an annotation's text.")

(defun vellumory--annotation-echo (annotation)
  "Help echo for ANNOTATION: its type, author and text.
For one with text it is a function that also starts the preview, which
then shows the text instead (see `vellumory-note-preview')."
  (let ((help (vellumory--annotation-help annotation)))
    (if (string-empty-p (or (alist-get 'contents annotation) ""))
        help
      (lambda (window _object _position)
        (vellumory--note-preview-hover window annotation)
        (unless (and vellumory-note-preview (display-graphic-p (window-frame window))) help)))))

(defun vellumory--note-preview-hover (window annotation)
  "The mouse is on ANNOTATION in WINDOW: show its text once it rests there."
  (when (and vellumory-note-preview (window-live-p window) (display-graphic-p (window-frame window))
             (not (eq annotation (plist-get vellumory--note-preview :annotation))))
    (vellumory-note-preview-hide)
    (setq vellumory--note-preview
          (list :annotation annotation :window window
                :timer (run-with-timer vellumory-note-preview-delay nil
                                       #'vellumory--note-preview-show window annotation)
                :watch (run-with-timer 0.1 0.1 #'vellumory--note-preview-watch)))
    (add-hook 'pre-command-hook #'vellumory--note-preview-command)))

(defun vellumory--note-preview-command ()
  "Close the preview before any command but the wheel in it."
  (unless (and (frame-live-p vellumory--note-preview-frame)
               (eq (window-frame (selected-window)) vellumory--note-preview-frame))
    (unless (memq this-command '(ignore handle-switch-frame mwheel-scroll))
      (vellumory-note-preview-hide))))

(defun vellumory--note-preview-under-mouse ()
  "The annotation under the mouse in the previewed window, or nil."
  (pcase-let ((`(,frame ,x . ,y) (mouse-pixel-position)))
    (when (and (frame-live-p frame) x y)
      (let* ((posn (posn-at-x-y x y frame))
             (window (posn-window posn)))
        (when (and (windowp window) (eq window (plist-get vellumory--note-preview :window)))
          (with-current-buffer (window-buffer window)
            (pcase (vellumory--event-location posn)
              (`(,page ,px ,py) (cdr (vellumory--annotation-at page px py))))))))))

(defun vellumory--note-preview-watch ()
  "Close the preview once the mouse is neither on its annotation nor on it.
It must be away for two looks, a fifth of a second: on the way to the
preview the mouse crosses the page between them."
  (let ((frame (car (mouse-pixel-position))))
    (if (or (and (frame-live-p vellumory--note-preview-frame) (eq frame vellumory--note-preview-frame))
            (eq (vellumory--note-preview-under-mouse) (plist-get vellumory--note-preview :annotation)))
        (setq vellumory--note-preview (plist-put vellumory--note-preview :away 0))
      (if (>= (or (plist-get vellumory--note-preview :away) 0) 1)
          (vellumory-note-preview-hide)
        (setq vellumory--note-preview (plist-put vellumory--note-preview :away 1))))))

(defun vellumory-note-preview-hide ()
  "Close the frame showing an annotation's text."
  (interactive)
  (when-let* ((timer (plist-get vellumory--note-preview :timer))) (cancel-timer timer))
  (when-let* ((timer (plist-get vellumory--note-preview :watch))) (cancel-timer timer))
  (setq vellumory--note-preview nil)
  (remove-hook 'pre-command-hook #'vellumory--note-preview-command)
  (when (and (frame-live-p vellumory--note-preview-frame) (frame-visible-p vellumory--note-preview-frame))
    (make-frame-invisible vellumory--note-preview-frame)))

(defun vellumory--note-preview-fill (annotation)
  "Return the preview buffer holding ANNOTATION's text, under a line naming it.
The text is shown as `vellumory-note-major-mode' shows it."
  (with-current-buffer (get-buffer-create " *vellumory-note-preview*")
    (let ((inhibit-read-only t) (author (alist-get 'author annotation)))
      (erase-buffer)
      (delay-mode-hooks (funcall vellumory-note-major-mode))
      (insert (string-trim-right (or (alist-get 'contents annotation) "")))
      (font-lock-ensure)
      (goto-char (point-min))
      (setq-local mode-line-format nil tab-line-format nil cursor-type nil
                  cursor-in-non-selected-windows nil truncate-lines nil word-wrap t
                  left-margin-width 1 right-margin-width 1 buffer-read-only t
                  header-line-format
                  (list " " (propertize (alist-get 'type annotation) 'face 'bold)
                        (if (string-empty-p (or author "")) ""
                          (propertize (concat " · " author) 'face 'shadow)))))
    (current-buffer)))

(defun vellumory--note-preview-frame (parent)
  "The frame for an annotation's text, a child of PARENT."
  (unless (and (frame-live-p vellumory--note-preview-frame)
               (eq (frame-parent vellumory--note-preview-frame) parent))
    (when (frame-live-p vellumory--note-preview-frame) (delete-frame vellumory--note-preview-frame))
    (setq vellumory--note-preview-frame
          (make-frame `((parent-frame . ,parent) (minibuffer . nil) (visibility . nil)
                        (no-accept-focus . t) (no-focus-on-map . t) (no-other-frame . t)
                        (undecorated . t) (unsplittable . t) (desktop-dont-save . t)
                        (internal-border-width . 4) (child-frame-border-width . 2)
                        (left-fringe . 0) (right-fringe . 0) (vertical-scroll-bars . nil)
                        (horizontal-scroll-bars . nil) (menu-bar-lines . 0) (tool-bar-lines . 0)
                        (tab-bar-lines . 0) (cursor-type . nil)
                        (background-color . ,(face-background 'default parent t))))))
  vellumory--note-preview-frame)

(defun vellumory--note-preview-show (window annotation)
  "Show ANNOTATION's text by the mouse, over the frame of WINDOW."
  (when (and (window-live-p window) (eq annotation (plist-get vellumory--note-preview :annotation)))
    (let* ((parent (window-frame window))
           (buffer (vellumory--note-preview-fill annotation))
           (frame (vellumory--note-preview-frame parent))
           (shown (frame-root-window frame))
           (char-width (frame-char-width parent)) (char-height (frame-char-height parent))
           (longest (with-current-buffer buffer
                      (apply #'max (string-width (format-mode-line header-line-format))
                             (mapcar #'string-width (split-string (buffer-string) "\n")))))
           (width (* char-width (+ 3 (max 16 (min (car vellumory-note-preview-size) longest)))))
           (mouse (mouse-pixel-position))
           (x (or (cadr mouse) 0)) (y (or (cddr mouse) 0)))
      (set-window-dedicated-p shown nil)
      (set-window-buffer shown buffer)
      (set-window-dedicated-p shown t)
      (set-face-background 'child-frame-border (face-foreground 'shadow parent t) frame)
      ;; As wide as its longest line may be, then as high as its lines are.
      (set-frame-size frame width (* 2 char-height) t)
      (let* ((text (cdr (window-text-pixel-size shown nil nil width
                                                (* char-height (cdr vellumory-note-preview-size)))))
             (height (+ (max char-height text) char-height 6)))
        (set-frame-size frame width height t)
        ;; Below the mouse when there is room, else above it.
        (set-frame-position frame
                            (max 0 (min (- (frame-pixel-width parent) width 12) (+ x 12)))
                            (if (< (+ y 20 height) (frame-pixel-height parent)) (+ y 20) (max 0 (- y height 20)))))
      (set-window-start shown (point-min))
      (make-frame-visible frame))))

;;;; Changing: text, colour, opacity, place

(defcustom vellumory-annotation-movable-types '("Text" "FreeText" "FileAttachment" "Stamp" "Caret" "Sound")
  "Types of annotation that dragging on the page moves.
Dragging elsewhere, such as over highlighted text, selects text; the
right-click menu moves any annotation."
  :type '(repeat string))

(defvar-local vellumory--annotation-drag nil "(PAGE . QUAD) where a dragged annotation would land.")

(defun vellumory--annotation-at (page x y)
  "The annotation on zero-based PAGE whose rectangle holds point X, Y, or nil.
The one drawn last, on top, wins; it carries its `page'.  Annotations not
known yet count as none."
  (let (found)
    (seq-doseq (annotation (vellumory--ensure-annotations page))
      (let ((rect (alist-get 'rect annotation)))
        (when (and (<= (aref rect 0) x (aref rect 2)) (<= (aref rect 1) y (aref rect 3)))
          (setq found annotation))))
    (and found (cons (cons 'page page) found))))

(defun vellumory--movable-annotation-at (location)
  "The annotation at LOCATION, (PAGE X Y), when dragging it moves it."
  (when-let* ((annotation (apply #'vellumory--annotation-at location)))
    (and (member (alist-get 'type annotation) vellumory-annotation-movable-types) annotation)))

(defun vellumory--annotation-change (annotation op &rest fields)
  "Record OP, an annotation edit with FIELDS (an alist), for ANNOTATION.
Its object number is that of the document it was read from, whose hash goes
with the edit: every edit numbers the objects anew."
  (let ((state (or (alist-get 'state annotation) vellumory--hash)))
    (vellumory--edit `((op . ,op) (page . ,(1+ (alist-get 'page annotation))) (object . ,(alist-get 'object annotation))
                       ,@fields (time . ,(floor (float-time)))
                       ,@(and state `((state . ,state)))))))

(defun vellumory--annotation-color-name (annotation)
  "ANNOTATION's colour as #RRGGBB, or nil when it has none."
  (let ((color (alist-get 'color annotation)))
    (when (= (length color) 3)
      (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (round (* 255 c))) color)))))

(defun vellumory-annotation-set-text (annotation contents)
  "Replace the text of ANNOTATION with CONTENTS."
  (vellumory--annotation-change annotation "annotation-edit" `(contents . ,contents)))

(defun vellumory--color-rgb (color)
  "COLOR, a name or #RRGGBB, as three numbers from 0 to 1, or nil.
Exact on a terminal too, where `color-name-to-rgb' gives the nearest colour
the terminal shows."
  (when-let* ((values (tty-color-standard-values (downcase (string-replace " " "" color)))))
    (mapcar (lambda (value) (/ value 65535.0)) values)))

(defun vellumory-annotation-set-color (annotation color)
  "Give ANNOTATION the colour COLOR, a name or #RRGGBB; it is drawn anew."
  (vellumory--annotation-change annotation "annotation-style"
                                `(color . ,(vconcat (or (vellumory--color-rgb color) (user-error "No colour %s" color))))))

(defun vellumory-annotation-set-opacity (annotation percent)
  "Make ANNOTATION PERCENT opaque (100: not see-through); it is drawn anew."
  (unless (<= 0 percent 100) (user-error "Opacity is a percentage from 0 to 100"))
  (vellumory--annotation-change annotation "annotation-style" '(color . []) `(opacity . ,(/ percent 100.0))))

(defun vellumory--read-annotation-color (annotation)
  "Read a colour for ANNOTATION, its current one the default."
  (let ((current (vellumory--annotation-color-name annotation)))
    (read-color (format-prompt "Colour" current) nil nil nil)))

(defun vellumory--read-annotation-opacity (annotation)
  "Read an opacity in percent for ANNOTATION, its current one the default."
  (read-number "Opacity (percent): " (round (* 100 (or (alist-get 'opacity annotation) 1)))))

(defun vellumory--annotation-moved-within (annotation dx dy)
  "DX and DY, limited so ANNOTATION's rectangle stays on its page."
  (let* ((rect (alist-get 'rect annotation))
         (size (aref vellumory--pages (alist-get 'page annotation)))
         (width (alist-get 'width size)) (height (alist-get 'height size)))
    (list (max (- (aref rect 0)) (min dx (- width (aref rect 2))))
          (max (- (aref rect 1)) (min dy (- height (aref rect 3)))))))

(defun vellumory--drag-annotation (annotation start)
  "Move ANNOTATION by dragging from START, (PAGE X Y), until the button is up.
Where it would land is shown while dragging; a click without a drag
changes nothing."
  (pcase-let ((`(,page ,x0 ,y0) start) (rect (alist-get 'rect annotation)) (dx 0) (dy 0) (shown 0))
    (unwind-protect
        (track-mouse
          (cl-loop for next = (read-event)
                   while (mouse-movement-p next)
                   do (when-let* ((here (vellumory--event-location (event-start next))))
                        (when (= (car here) page)
                          (pcase-setq `(,dx ,dy) (vellumory--annotation-moved-within
                                                  annotation (- (nth 1 here) x0) (- (nth 2 here) y0)))
                          (setq vellumory--annotation-drag
                                (cons page (vellumory--rect-quad (+ (aref rect 0) dx) (+ (aref rect 1) dy)
                                                                 (+ (aref rect 2) dx) (+ (aref rect 3) dy))))
                          ;; A redraw at most every 30 ms: the pointer outruns the renderer.
                          (when (> (- (float-time) shown) 0.03)
                            (setq shown (float-time))
                            (vellumory--refresh t))))))
      (when vellumory--annotation-drag
        (setq vellumory--annotation-drag nil)
        (vellumory--refresh t)))
    (when (> (+ (abs dx) (abs dy)) 1)
      (vellumory--annotation-change annotation "annotation-move" `(dx . ,dx) `(dy . ,dy)))))

(defun vellumory-move-annotation (annotation)
  "Move ANNOTATION: its upper left corner goes where the next click lands."
  (let ((window (selected-window)) location)
    (while (not location)
      (let ((event (read-event (format "Click where the %s goes" (downcase (alist-get 'type annotation))))))
        (when (and (memq (car-safe event) '(mouse-1 down-mouse-1))
                   (eq window (posn-window (event-start event))))
          (setq location (vellumory--event-location (event-start event))))))
    (unless (= (car location) (alist-get 'page annotation))
      (user-error "An annotation stays on its page"))
    (let ((rect (alist-get 'rect annotation)))
      (vellumory--annotation-change annotation "annotation-move"
                                    (cons 'dx (- (nth 1 location) (aref rect 0)))
                                    (cons 'dy (- (nth 2 location) (aref rect 1)))))))

;;;; The list

(defvar-local vellumory--annotation-list-source nil)

(defun vellumory--collect-annotations (callback)
  "Call CALLBACK with every annotation, each with its zero-based `page'.
And with `state', the hash of the document it was read from."
  (let* ((count (length vellumory--pages)) (results (make-vector count nil)) (remaining count))
    (dotimes (page count)
      (let ((page page))
        (vellumory--rpc "annotations" `((page . ,page))
                        (lambda (reply)
                          (let ((result (alist-get 'result reply)))
                            (aset results page
                                  (mapcar (lambda (a) `((page . ,page) (state . ,(alist-get 'hash result)) ,@a))
                                          (alist-get 'annotations result))))
                          (when (zerop (cl-decf remaining))
                            (funcall callback (apply #'append (append results nil))))))))))

(defun vellumory--annotation-list-render (annotations)
  "Show ANNOTATIONS in this list, one per line."
  (setq tabulated-list-entries
        (mapcar (lambda (a)
                  (let ((contents (or (alist-get 'contents a) "")))
                    (list a (vector (with-current-buffer vellumory--annotation-list-source
                                      (vellumory--page-description (alist-get 'page a)))
                                    (alist-get 'type a) (or (alist-get 'author a) "")
                                    (truncate-string-to-width (replace-regexp-in-string "\n" " " contents) 60 nil nil "…")
                                    (let ((date (alist-get 'modified a)))
                                      (if (and date (not (string-empty-p date))) (vellumory--pdf-date date) ""))))))
                annotations))
  (tabulated-list-print t))

(defun vellumory-annotation-list-refresh ()
  "Read the annotations again."
  (interactive)
  (let ((list (current-buffer)) (source vellumory--annotation-list-source))
    (unless (buffer-live-p source) (user-error "The document has been closed"))
    (with-current-buffer source
      (vellumory--collect-annotations
       (lambda (annotations)
         (when (buffer-live-p list)
           (with-current-buffer list (vellumory--annotation-list-render annotations))))))))

(defun vellumory--annotation-at-point ()
  "The annotation on this line of the list; signal an error if there is none."
  (or (tabulated-list-get-id) (user-error "No annotation on this line")))

(defun vellumory-annotation-list-visit ()
  "Show the annotation on this line in the document."
  (interactive)
  (let ((a (vellumory--annotation-at-point)) (source vellumory--annotation-list-source))
    (pop-to-buffer source)
    (with-current-buffer source
      (vellumory--remember-position)
      (vellumory--restore-position `((page . ,(alist-get 'page a)) (y . ,(max 0 (- (aref (alist-get 'rect a) 1) 24)))))
      (vellumory--refresh t))))

(defun vellumory--annotation-list-refresh-buffers ()
  "Read the annotations again in every list of this document's."
  (let ((source (current-buffer)))
    (dolist (buffer (buffer-list))
      (when (and (eq (buffer-local-value 'major-mode buffer) 'vellumory-annotation-list-mode)
                 (eq (buffer-local-value 'vellumory--annotation-list-source buffer) source))
        (with-current-buffer buffer (vellumory-annotation-list-refresh))))))

(defun vellumory--annotation-list-change (change &rest args)
  "Call CHANGE with the annotation on this line and ARGS in its document.
The list is read again after every edit."
  (let ((a (vellumory--annotation-at-point)))
    (with-current-buffer vellumory--annotation-list-source (apply change a args))))

(defun vellumory-annotation-list-edit (contents)
  "Replace the text of the annotation on this line with CONTENTS."
  (interactive (list (vellumory--read-note "Text" (alist-get 'contents (vellumory--annotation-at-point)))))
  (vellumory--annotation-list-change #'vellumory-annotation-set-text contents))

(defun vellumory-annotation-list-color (color)
  "Give the annotation on this line the colour COLOR."
  (interactive (list (vellumory--read-annotation-color (vellumory--annotation-at-point))))
  (vellumory--annotation-list-change #'vellumory-annotation-set-color color))

(defun vellumory-annotation-list-opacity (percent)
  "Make the annotation on this line PERCENT opaque."
  (interactive (list (vellumory--read-annotation-opacity (vellumory--annotation-at-point))))
  (vellumory--annotation-list-change #'vellumory-annotation-set-opacity percent))

(defun vellumory-annotation-list-delete ()
  "Delete the annotation on this line (an undoable edit)."
  (interactive)
  (let ((a (vellumory--annotation-at-point)))
    (when (y-or-n-p (format "Delete this %s? " (alist-get 'type a)))
      (vellumory--annotation-list-change #'vellumory--annotation-change "annotation-delete"))))

(defvar vellumory-annotation-list-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "RET" #'vellumory-annotation-list-visit)
    (keymap-set map "e" #'vellumory-annotation-list-edit)
    (keymap-set map "c" #'vellumory-annotation-list-color)
    (keymap-set map "o" #'vellumory-annotation-list-opacity)
    (keymap-set map "d" #'vellumory-annotation-list-delete)
    (keymap-set map "g" #'vellumory-annotation-list-refresh)
    map))

(define-derived-mode vellumory-annotation-list-mode tabulated-list-mode "PDF Annotations"
  "Annotations of a document.
\\{vellumory-annotation-list-mode-map}"
  (setq tabulated-list-format [("Page" 10 t) ("Type" 10 t) ("Author" 14 t) ("Text" 60 nil) ("Modified" 22 t)])
  (tabulated-list-init-header))

;;;###autoload
(defun vellumory-annotations ()
  "List every annotation of the document."
  (interactive)
  (unless vellumory--pages (user-error "PDF is still opening"))
  (let ((source (current-buffer))
        (buffer (get-buffer-create (format "*Annotations: %s*" (buffer-name)))))
    (with-current-buffer buffer
      (vellumory-annotation-list-mode)
      (setq vellumory--annotation-list-source source))
    (vellumory--collect-annotations
     (lambda (annotations)
       (with-current-buffer buffer (vellumory--annotation-list-render annotations))
       (pop-to-buffer buffer)
       (message "%d annotations" (length annotations))))))

(defvar vellumory-annotate-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "h" #'vellumory-highlight)
    (keymap-set map "u" #'vellumory-underline)
    (keymap-set map "s" #'vellumory-strike-out)
    (keymap-set map "q" #'vellumory-squiggly)
    (keymap-set map "n" #'vellumory-add-note)
    (keymap-set map "t" #'vellumory-add-text)
    (keymap-set map "l" #'vellumory-annotations)
    map)
  "Annotation commands, under `a' in readers.")

(provide 'vellumory-annotate)
;;; vellumory-annotate.el ends here
