;;; vellumory-dispatch.el --- One menu for every Vellumory command -*- lexical-binding: t; -*-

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
;; `vellumory-dispatch' is a transient menu, in the manner of Magit's
;; dispatch, that reaches every command: moving, finding, viewing, the
;; sidebars, inspecting, annotating, the reversible edits, exporting and
;; the settings.  `vellumory-dispatch-settings' changes how documents look
;; and behave while you watch, `vellumory-dispatch-book' is the book view's
;; menu.  In a document the menu is on ?, C-c C-v and (evil) g?; in
;; other buffers it offers what applies there: opening a document, batch
;; work in Dired, exporting Org.  Every menu entry is also an ordinary
;; command with its own key, shown in the menu so the keys can be learnt.

;;; Code:
(require 'transient)
;; Every suffix must be defined or autoloaded when the menu opens.
(require 'vellumory)

(require 'vellumory-options)
(require 'vellumory-book)

(defvar vellumory--book-view)
(defvar vellumory--columns)
(defvar vellumory--rtl)
(defvar vellumory--single)
(defvar vellumory--spread)
(declare-function vellumory--page-string "vellumory" ())

;;;; Options as switches

(defclass vellumory-dispatch-option (transient-lisp-variable) ()
  "An option of Vellumory as a switch of a menu.
Changing it shows at once in the documents in view.")

(cl-defmethod transient-init-value ((obj vellumory-dispatch-option))
  "Take the value of OBJ's option as it is for every document."
  (oset obj value (default-value (oref obj variable))))

(cl-defmethod transient-infix-read ((obj vellumory-dispatch-option))
  "Turn OBJ's switch, take its next choice or ask, after its Customize type."
  (vellumory-options-read (oref obj variable)))

(cl-defmethod transient-infix-set ((obj vellumory-dispatch-option) value)
  "Set OBJ's option to VALUE for this session and show the documents after it."
  (oset obj value (vellumory-options-set (oref obj variable) value)))

(cl-defmethod transient-format-value ((obj vellumory-dispatch-option))
  "Show the value of OBJ's option in words, with a star when it is not the default."
  (let* ((variable (oref obj variable)) (value (default-value variable)))
    (concat (propertize (vellumory-options-text variable value)
                        'face (if (and (null value) (eq (vellumory-options-type variable) 'boolean))
                                  'transient-inactive-value
                                'transient-value))
            (if (vellumory-options-changed-p variable) "*" ""))))

(defmacro vellumory-dispatch--define-options ()
  "Define a switch `vellumory-dispatch-set-NAME' for every option of the menus."
  (cons 'progn
        (mapcar (lambda (option)
                  (let ((variable (car option)))
                    `(transient-define-infix
                       ,(intern (concat "vellumory-dispatch-set-"
                                        (string-remove-prefix "vellumory-" (symbol-name variable))))
                       ()
                       ,(format "Change `%s' from a menu." variable)
                       :class 'vellumory-dispatch-option
                       :variable ',variable
                       :description ,(nth 1 option))))
                vellumory-options--known)))
(vellumory-dispatch--define-options)

(defun vellumory-dispatch--state (label on)
  "LABEL followed by on or off, after ON: how one document is shown."
  (concat label " " (propertize (if on "on" "off") 'face (if on 'transient-value 'transient-inactive-value))))

(defun vellumory-dispatch--book-p () "Whether this document is in the book view." (and vellumory--book-view t))
(defun vellumory-dispatch--book-state () "The book view's entry."
       (vellumory-dispatch--state "Book view" vellumory--book-view))
(defun vellumory-dispatch--cover-state () "The cover's entry."
       (vellumory-dispatch--state "First page alone, as a cover" (eq vellumory--spread 'book)))
(defun vellumory-dispatch--direction-state () "The page direction's entry."
       (vellumory-dispatch--state "From right to left" vellumory--rtl))
(defun vellumory-dispatch--single-state () "The entry of one page at a time."
       (vellumory-dispatch--state "One page at a time" (and vellumory--single (not vellumory--book-view))))
(defun vellumory-dispatch--night-state () "Night mode's entry."
       (vellumory-dispatch--state "Night mode" (bound-and-true-p vellumory-night-mode)))
(defun vellumory-dispatch--book-heading ()
  "What the book menu is about: the pages in view."
  (format "Turn (page %s)" (or (ignore-errors (vellumory--page-string)) "")))

(defun vellumory-dispatch--desk-face ()
  "Choose the colour around the pages, the face `vellumory-desk'."
  (interactive)
  (customize-face 'vellumory-desk))

(defun vellumory-dispatch--document-p ()
  "Whether the current buffer reads a document."
  (derived-mode-p 'vellumory-mode))

(transient-define-prefix vellumory-dispatch-edit ()
  "Reversible edits of the document; every one is recorded and undoable."
  [["Pages"
    ("r" "Rotate clockwise" vellumory-rotate-pages)
    ("R" "Rotate counterclockwise" vellumory-rotate-pages-counterclockwise)
    ("d" "Delete pages" vellumory-delete-pages)
    ("m" "Move a page" vellumory-move-page)
    ("k" "Keep or reorder pages" vellumory-keep-pages)
    ("a" "Append documents" vellumory-append-documents)
    ("I" "Interleave with a document" vellumory-interleave-documents)
    ("l" "Page labels" vellumory-set-page-labels)]
   ["Document"
    ("i" "Metadata" vellumory-edit-metadata)
    ("V" "Repair metadata (veraPDF)" vellumory-repair-metadata)
    ("A" "Attach a file" vellumory-attach-file)
    ("Y" "Copy a document's attachments" vellumory-copy-attachments)
    ("D" "Remove an attachment" vellumory-remove-attachment)
    ("f" "Fill in the form" vellumory-fill-form)
    ("w" "Stamp or watermark" vellumory-stamp)
    ("o" "Recognize text (OCR)" vellumory-ocr)]
   ["Bytes"
    ("c" "Compress losslessly" vellumory-compress)
    ("C" "Compress further (slow)" vellumory-compress-more)
    ("j" "Recompress images (lossy)" vellumory-recompress-images)
    ("L" "Linearize (fast web view)" vellumory-linearize)
    ("v" "PDF version" vellumory-set-version)
    ("T" "Transform (flatten, remove…)" vellumory-transform)
    ("!" "qpdf with your options" vellumory-qpdf)
    ("E" "Encrypt" vellumory-encrypt)
    ("e" "Encrypt as another document" vellumory-copy-encryption)
    ("P" "Remove encryption" vellumory-decrypt)]
   ["History"
    ("u" "Undo" vellumory-undo)
    ("U" "Redo" vellumory-redo)
    ("h" "History tree" vellumory-history)]])

(transient-define-prefix vellumory-dispatch-annotate ()
  "Annotations on the selection, and the list of all of them."
  [["Mark the selection"
    ("h" "Highlight" vellumory-highlight)
    ("u" "Underline" vellumory-underline)
    ("s" "Strike out" vellumory-strike-out)
    ("q" "Squiggly underline" vellumory-squiggly)]
   ["Notes"
    ("n" "Add a note" vellumory-add-note)
    ("t" "Write text on the page" vellumory-add-text)
    ("l" "List annotations" vellumory-annotations)]])

(transient-define-prefix vellumory-dispatch-export ()
  "Write pages or text out of the document; the document stays as it is."
  [["Pages"
    ("p" "This page…" vellumory-export-page)
    ("x" "Extract pages…" vellumory-extract-pages)
    ("s" "Split" vellumory-split)]
   ["Marked pages"
    ("m" "Mark this page (or unmark)" vellumory-mark-page :transient t)
    ("e" "Export the marked pages…" vellumory-export-marked-pages)
    ("U" "Clear the marks" vellumory-unmark-all :transient t)]
   ["Text"
    ("t" "Export text" vellumory-export-text)
    ("T" "Text of this page" vellumory-page-text)]
   ["Paper"
    ("P" "Print…" vellumory-print)]])

;;;###autoload (autoload 'vellumory-dispatch "vellumory-dispatch" nil t)
;;;###autoload (autoload 'vellumory-dispatch-book "vellumory-dispatch" nil t)
;;;###autoload (autoload 'vellumory-dispatch-settings "vellumory-dispatch" nil t)
(transient-define-prefix vellumory-dispatch-reflow ()
  "Reading mode: the document reflowed to the window, and its settings."
  [["Read"
    ("n" "Next page" vellumory-reflow-next-page)
    ("p" "Previous page" vellumory-reflow-previous-page)
    ("g" "Page…" vellumory-reflow-goto-page)
    ("o" "Contents…" vellumory-reflow-outline)
    ("q" "Back to the pages" vellumory-reflow-quit)]
   ["Text"
    ("+" "Larger" text-scale-increase :transient t)
    ("-" "Smaller" text-scale-decrease :transient t)
    ("0" "Normal size" vellumory-reflow-reset-size :transient t)
    ("{" "Shorter lines" vellumory-reflow-narrower :transient t)
    ("}" "Longer lines" vellumory-reflow-wider :transient t)]
   ["Show"
    ("C" "Cycle the colours" vellumory-reflow-cycle-colours :transient t)
    ("c" "Colours…" vellumory-reflow-set-colours)
    ("I" "Figures as pictures or text" vellumory-reflow-toggle-images :transient t)
    ("H" "Running heads, page numbers" vellumory-reflow-toggle-running-text :transient t)
    ("B" "Where pages begin" vellumory-reflow-toggle-page-breaks :transient t)
    ("," "Customize…" vellumory-reflow-customize)]])

(transient-define-prefix vellumory-dispatch-colours ()
  "Cycle the page colours, or choose them; the page previews follow."
  [[:description (lambda ()
                   (format "Page colours: now %s"
                           (alist-get (buffer-local-value 'vellumory-theme (vellumory--this-document))
                                      vellumory--themes)))
    ("c" "Cycle" vellumory-cycle-theme :transient t)
    ("o" "Original" vellumory-theme-original :transient t)
    ("t" "Theme colours" vellumory-theme-tint :transient t)
    ("i" "Inverted" vellumory-theme-invert :transient t)
    ("a" "Inverted with a dark theme" vellumory-theme-auto :transient t)
    ("n" "Night mode" vellumory-night-mode :transient t)]])

(defvar vellumory-dispatch--action nil
  "A list of `transient-display-buffer-action' as it was, while a menu changed it.")

(defun vellumory-dispatch--restore ()
  "Show menus where they were shown before `vellumory-dispatch--roomy'."
  (remove-hook 'transient-exit-hook #'vellumory-dispatch--restore)
  (when vellumory-dispatch--action
    (setq transient-display-buffer-action (car vellumory-dispatch--action)
          vellumory-dispatch--action nil)))

(defun vellumory-dispatch--roomy (columns)
  "Show the menu about to open across the frame if it would be cut off.
It needs COLUMNS.  Doom shows menus under the selected window, as wide as
it: beside the page previews that is too narrow for the wider ones."
  (when (and (null vellumory-dispatch--action)
             (< (window-total-width) columns)
             (> (frame-width) (window-total-width)))
    (setq vellumory-dispatch--action (list transient-display-buffer-action)
          transient-display-buffer-action
          '(display-buffer-in-side-window (side . bottom) (dedicated . t) (inhibit-same-window . t)))
    (add-hook 'transient-exit-hook #'vellumory-dispatch--restore)))

(transient-define-prefix vellumory-dispatch-settings ()
  "How documents look and behave; every change shows at once.
A change holds for this session: a star marks what is not the default.
Save keeps the changes, Copy gives them as Lisp for an init file."
  [["Pages"
    ("pg" vellumory-dispatch-set-page-gap)
    ("ps" vellumory-dispatch-set-spread-gap)
    ("pm" vellumory-dispatch-set-content-padding)
    ("pc" vellumory-dispatch-set-theme)
    ("pk" vellumory-dispatch-set-desk-follows-pages)
    ("pf" "Colour of the surround…" vellumory-dispatch--desk-face)]
   ["Moving"
    ("ms" vellumory-dispatch-set-smooth-scroll)
    ("md" vellumory-dispatch-set-smooth-scroll-duration)
    ("mw" vellumory-dispatch-set-wheel-step)]
   ["Around the pages"
    ("ah" vellumory-dispatch-set-header-line)
    ("al" vellumory-dispatch-set-link-preview)
    ("ad" vellumory-dispatch-set-link-preview-delay)
    ("an" vellumory-dispatch-set-note-preview)
    ("ax" vellumory-dispatch-set-confirm-external-links)
    ("aw" vellumory-dispatch-set-watch-file)
    ("at" vellumory-dispatch-set-thumbnail-width)]]
  [["When a document opens"
    ("os" vellumory-dispatch-set-spread)
    ("o1" vellumory-dispatch-set-single-page)
    ("ob" vellumory-dispatch-set-open-as-book)
    ("of" vellumory-dispatch-set-follow-document-display)
    ("op" vellumory-dispatch-set-show-thumbnails)]
   ["Book view"
    ("bc" vellumory-dispatch-set-book-cover)
    ("ba" vellumory-dispatch-set-book-adapt)
    ("bs" vellumory-dispatch-set-book-spine)
    ("bm" vellumory-dispatch-set-book-margin)
    ("bt" vellumory-dispatch-set-book-turn-style)
    ("bd" vellumory-dispatch-set-book-turn)]
   [:description "This document" :if vellumory-dispatch--document-p
    ("vb" vellumory-toggle-book-view :description vellumory-dispatch--book-state :transient t)
    ("v1" vellumory-toggle-single-page :description vellumory-dispatch--single-state :transient t)
    ("vd" vellumory-toggle-direction :description vellumory-dispatch--direction-state :transient t)
    ("vn" vellumory-night-mode :description vellumory-dispatch--night-state :transient t)
    ("vc" "Page colours…" vellumory-dispatch-colours)
    ("B" "Book…" vellumory-dispatch-book)]]
  [["Presenting"
    ("rt" vellumory-dispatch-set-present-transitions)
    ("rd" vellumory-dispatch-set-present-follow-durations)
    ("rm" vellumory-dispatch-set-present-monitor)
    ("rb" vellumory-dispatch-set-present-background)]
   ["Notes"
    ("ni" vellumory-dispatch-set-note-input)
    ("ns" vellumory-dispatch-set-annotation-text-size)]
   ["Keep"
    ("S" "Save for later sessions" vellumory-options-save :transient t)
    ("Y" "Copy as Lisp" vellumory-options-copy :transient t)
    ("X" "Back to the defaults" vellumory-options-reset :transient t)
    ("," "Customize…" vellumory-dispatch--customize)]]
  (interactive)
  (vellumory-dispatch--roomy 104)
  (transient-setup 'vellumory-dispatch-settings))

(transient-define-prefix vellumory-dispatch-book ()
  "The book view: turning, how this document is shown, how books look and turn.
The entries under This document are remembered for it; the options hold for
every document, for this session unless saved."
  ;; Three columns a row: a frame of 80 columns shows all of them.
  [[:description vellumory-dispatch--book-heading :if vellumory-dispatch--document-p
    ("n" "Forward" vellumory-next-page :transient t)
    ("p" "Back" vellumory-previous-page :transient t)
    ("<" "First page" vellumory-first-page :transient t)
    (">" "Last page" vellumory-last-page :transient t)
    ("g" "Page…" vellumory-goto-page)]
   [:description "This document" :if vellumory-dispatch--document-p
    ("b" vellumory-toggle-book-view :description vellumory-dispatch--book-state :transient t)
    ("c" vellumory-cycle-spread :description vellumory-dispatch--cover-state
     :inapt-if-not vellumory-dispatch--book-p :transient t)
    ("d" vellumory-toggle-direction :description vellumory-dispatch--direction-state :transient t)
    ("w" "Fit the width" vellumory-fit-width :transient t)
    ("h" "Fit the whole pages" vellumory-fit-page :transient t)
    ("+" "Larger" vellumory-zoom-in :transient t)
    ("-" "Smaller" vellumory-zoom-out :transient t)
    ("N" vellumory-night-mode :description vellumory-dispatch--night-state :transient t)
    ("C" "Page colours…" vellumory-dispatch-colours)]
   ["Keep"
    ("S" "Save for later sessions" vellumory-options-save :transient t)
    ("Y" "Copy as Lisp" vellumory-options-copy :transient t)
    ("X" "Back to the defaults" vellumory-options-reset :transient t)
    ("," "All settings…" vellumory-dispatch-settings)]]
  [["How books look"
    ("os" vellumory-dispatch-set-book-spine)
    ("om" vellumory-dispatch-set-book-margin)
    ("oa" vellumory-dispatch-set-book-adapt)
    ("ok" vellumory-dispatch-set-desk-follows-pages)
    ("of" "Colour of the surround…" vellumory-dispatch--desk-face)]
   ;; Two columns: a window beside the page previews shows no more.
   ["How pages turn"
    ("op" vellumory-dispatch-set-book-turn-style)
    ("od" vellumory-dispatch-set-book-turn)
    ("oS" vellumory-dispatch-set-smooth-scroll)
    ""
    #("When a document opens" 0 21 (face transient-heading))
    ("ob" vellumory-dispatch-set-open-as-book)
    ("oc" vellumory-dispatch-set-book-cover)
    ("oD" vellumory-dispatch-set-follow-document-display)]]
  (interactive)
  (vellumory-dispatch--roomy 80)
  (transient-setup 'vellumory-dispatch-book))

(transient-define-prefix vellumory-dispatch ()
  "Every Vellumory command, grouped; each shows its own key too."
  [:if vellumory-dispatch--document-p
   ["Go"
    ("g" "Page" vellumory-goto-page)
    ("l" "Page label" vellumory-goto-page-label)
    ("h" "Heading" vellumory-consult-heading)
    ("/" "Heading of any document" vellumory-consult-heading-multi)
    ("<" "First page" vellumory-first-page)
    (">" "Last page" vellumory-last-page)
    ("[" "Back" vellumory-history-back)
    ("]" "Forward" vellumory-history-forward)]
   ["Find"
    ("s" "Search" vellumory-search)
    ("r" "Search (regexp)" vellumory-search-regexp)
    ("o" "All matches (occur)" vellumory-occur)
    ("S" "Clear the search" vellumory-search-clear)]
   ["View"
    ("+" "Zoom in" vellumory-zoom-in :transient t)
    ("-" "Zoom out" vellumory-zoom-out :transient t)
    ("0" "Fitted, or back to the zoom" vellumory-recenter)
    ("w" "Fit width" vellumory-fit-width)
    ("p" "Fit page" vellumory-fit-page)
    ("c" "Fit the content" vellumory-fit-content-width)
    ("2" "Two pages" vellumory-cycle-spread)
    ("1" "One page at a time" vellumory-toggle-single-page)
    ("B" "Book…" vellumory-dispatch-book)
    ("T" "Pages from right to left" vellumory-toggle-direction)
    ("m" "Reading mode (reflowed)" vellumory-reflow)
    ("C" "Page colours…" vellumory-dispatch-colours)
    ("N" "Night mode" vellumory-night-mode :transient t)]
   ["Around"
    ("t" "Page previews" vellumory-thumbnails)
    ("O" "Contents" vellumory-outline)
    ("b" "Show or hide the sidebar" vellumory-sidebar-toggle)
    ("TAB" "Switch the sidebar" vellumory-sidebar-switch)
    ("P" "Present" vellumory-present)
    ("F" "Follow across windows" vellumory-follow-split)]]
  [:if vellumory-dispatch--document-p
   ["Inspect"
    ("i" "Details" vellumory-details)
    ("v" "Validate (PDF/A, PDF/UA)" vellumory-validate)
    ("j" "Fonts, images, objects" vellumory-features)
    ("d" "PDF syntax" vellumory-syntax)
    ("=" "Compare versions" vellumory-diff)
    ("H" "Edit history" vellumory-history)]
   ["Text"
    ("V" "Select with the keyboard" vellumory-visual)
    ("y" "Copy the selection" vellumory-copy-selection)
    ("f" "Follow a link" vellumory-follow-link)]
   ["More"
    ("e" "Edit (reversible)…" vellumory-dispatch-edit)
    ("a" "Annotate…" vellumory-dispatch-annotate)
    ("x" "Export…" vellumory-dispatch-export)
    ("R" "Reload" vellumory-reload)
    ("k" "Stop what is running" vellumory-stop-running)
    ("M" "The manual" vellumory-info)
    ("!" "Check the setup (doctor)" vellumory-doctor)]
   ["Settings"
    (";s" vellumory-dispatch-set-smooth-scroll)
    (";h" vellumory-dispatch-set-header-line)
    (";W" vellumory-dispatch-set-watch-file)
    (";l" vellumory-dispatch-set-link-preview)
    (";a" "All settings…" vellumory-dispatch-settings)
    ("," "Customize…" vellumory-dispatch--customize)]]
  [:if-not vellumory-dispatch--document-p
   ["Open"
    ("o" "A document" vellumory-open)
    ("d" "Dashboard: what you read" vellumory-dashboard)
    ("+" "Put on the list to read" vellumory-reading-add)
    ("v" "Several as one (virtual)" vellumory-virtual-create)]
   ["Here"
    ("V" "Validate the marked documents" vellumory-dired-validate :if-derived dired-mode)
    ("E" "Edit each marked document" vellumory-dired-edit :if-derived dired-mode)
    ("I" "Summarize the marked documents" vellumory-dired-info :if-derived dired-mode)
    ("M" "Merge them into a new one" vellumory-dired-merge :if-derived dired-mode)
    ("e" "Org to accessible PDF (LaTeX)" vellumory-org-export-pdf :if-derived org-mode)
    ("y" "Org to accessible PDF (Typst)" vellumory-org-export-typst :if-derived org-mode)]
   ["Setup"
    ("i" "Read documents in Vellumory" vellumory-install)
    ("u" "Stop reading them in Vellumory" vellumory-uninstall)
    ("m" "The manual" vellumory-info)
    ("!" "Check the setup (doctor)" vellumory-doctor)
    ("S" "The snapshot store" vellumory-store)
    ("s" "Settings…" vellumory-dispatch-settings)
    ("," "Customize…" vellumory-dispatch--customize)]]
  (interactive)
  (vellumory-dispatch--roomy 104)
  (transient-setup 'vellumory-dispatch))

(defun vellumory-dispatch--customize ()
  "Show every Vellumory option."
  (interactive)
  (customize-group 'vellumory))

(provide 'vellumory-dispatch)
;;; vellumory-dispatch.el ends here
