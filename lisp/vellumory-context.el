;;; vellumory-context.el --- Right-click menus everywhere -*- lexical-binding: t; -*-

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
;; A right click offers what can be done where it lands: on a link, follow
;; or copy it; on a selection, copy, mark or search it; on a page, turn,
;; delete or present it; on a page preview, the same for that page; on a
;; heading of the contents, go there or fold; in the history tree, the
;; validation report and the other views, their own commands for the line
;; clicked.  Every menu ends with the view, the page colours, the sidebar, the
;; settings as switches and the menu of all commands (`vellumory-dispatch').
;; What it offers follows the view: in the book view, turning, the cover, the
;; direction and how pages turn; elsewhere, how pages are laid out.
;;
;; With `context-menu-mode' on, these entries are its menu in Vellumory's
;; buffers (`context-menu-functions'); without it, down-mouse-3 shows them.

;;; Code:
(require 'cl-lib)
(require 'subr-x)

(defvar vellumory--selection)
(defvar vellumory--pages)
(defvar vellumory--thumbnail-source)
(defvar vellumory--marked-pages)
(defvar vellumory--book-view)
(defvar vellumory--rtl)
(defvar vellumory--single)
(defvar vellumory--spread)
(defvar vellumory-book-turn)
(defvar vellumory-book-turn-style)
(declare-function vellumory-options-set "vellumory-options" (variable value))
(declare-function vellumory-options-label "vellumory-options" (variable))
(declare-function vellumory-options-save "vellumory-options" ())
(declare-function vellumory-options-copy "vellumory-options" ())
(declare-function vellumory-options-reset "vellumory-options" ())
(declare-function vellumory-options--choices "vellumory-options" (type))
(declare-function vellumory-options-type "vellumory-options" (variable))
(declare-function vellumory-dispatch-book "vellumory-dispatch" ())
(declare-function vellumory-dispatch-settings "vellumory-dispatch" ())
(declare-function vellumory-set-spread "vellumory" (spread))
(declare-function vellumory-toggle-direction "vellumory" ())
(declare-function vellumory-next-page "vellumory" (&optional count))
(declare-function vellumory-previous-page "vellumory" (&optional count))
(declare-function vellumory-recenter "vellumory" ())
(declare-function vellumory-sidebar-toggle "vellumory-navigation" ())
(declare-function vellumory-diff "vellumory-diff" (&optional other))
(declare-function vellumory-annotations "vellumory-annotate" ())
(declare-function vellumory-search "vellumory-search" ())
(declare-function vellumory--export "vellumory-edit" (pages output))
(declare-function vellumory--export-default "vellumory-edit" (pages))
(declare-function vellumory-mark-page "vellumory-edit" (&optional page))
(declare-function vellumory-unmark-all "vellumory-edit" ())
(declare-function vellumory-export-marked-pages "vellumory-edit" (output))
(declare-function vellumory--event-location "vellumory-select" (posn))
(declare-function vellumory--link-at "vellumory-select" (page x y))
(declare-function vellumory--visit-link "vellumory-select" (link))
(declare-function vellumory--edit "vellumory-edit" (operation &optional failure success))
(declare-function vellumory--search-begin "vellumory-search" (query sensitive origin &optional regexp))
(declare-function vellumory-goto-page "vellumory" (page))
(declare-function vellumory-present "vellumory-present" (&optional from-start))
(declare-function outline-hide-sublevels "outline" (levels))
(declare-function outline-cycle "outline" (&optional event))
(declare-function outline-show-all "outline" ())
(declare-function vellumory-outline-activate "vellumory-navigation" ())
(declare-function vellumory-sidebar-switch "vellumory-navigation" (&optional event))
(declare-function vellumory-outline "vellumory-navigation" ())
(declare-function vellumory-thumbnails "vellumory-thumbnails" ())
(declare-function vellumory--read-note "vellumory-annotate" (what &optional initial))
(declare-function vellumory-add-note "vellumory-annotate" (location contents))
(declare-function vellumory-add-text "vellumory-annotate" (location contents))
(declare-function vellumory-highlight "vellumory-annotate" (&optional comment))
(declare-function vellumory-underline "vellumory-annotate" (&optional comment))
(declare-function vellumory-strike-out "vellumory-annotate" (&optional comment))
(declare-function vellumory-squiggly "vellumory-annotate" (&optional comment))
(declare-function vellumory--annotation-at "vellumory-annotate" (page x y))
(declare-function vellumory--annotation-help "vellumory-annotate" (annotation))
(declare-function vellumory--annotation-change "vellumory-annotate" (annotation op &rest fields))
(declare-function vellumory--read-annotation-color "vellumory-annotate" (annotation))
(declare-function vellumory--read-annotation-opacity "vellumory-annotate" (annotation))
(declare-function vellumory-annotation-set-text "vellumory-annotate" (annotation contents))
(declare-function vellumory-annotation-set-color "vellumory-annotate" (annotation color))
(declare-function vellumory-annotation-set-opacity "vellumory-annotate" (annotation percent))
(declare-function vellumory-move-annotation "vellumory-annotate" (annotation))
(declare-function vellumory-copy-selection "vellumory-select" ())
(declare-function vellumory-undo "vellumory-edit" ())
(declare-function vellumory-redo "vellumory-edit" ())
(declare-function vellumory-history "vellumory-edit" ())
(declare-function vellumory-print "vellumory-edit" (printer pages copies))
(declare-function vellumory-syntax "vellumory-syntax" ())
(declare-function vellumory-validate "vellumory-validate" (flavour))
(declare-function vellumory-features "vellumory-features" (&optional kinds))
(declare-function vellumory-details "vellumory-details" ())
(declare-function vellumory-dispatch "vellumory-dispatch" ())
(declare-function vellumory-zoom-in "vellumory" ())
(declare-function vellumory-zoom-out "vellumory" ())
(declare-function vellumory-fit-width "vellumory" ())
(declare-function vellumory-fit-page "vellumory" ())
(declare-function vellumory-fit-content-width "vellumory" ())
(declare-function vellumory-cycle-spread "vellumory" ())
(declare-function vellumory-toggle-book-view "vellumory" ())
(declare-function vellumory-toggle-single-page "vellumory" ())
(declare-function vellumory-reflow "vellumory-reflow" (&optional window automatic))
(declare-function vellumory-cycle-theme "vellumory" (&optional choose))
(declare-function vellumory-set-theme "vellumory" (theme))
(declare-function vellumory--this-document "vellumory" ())
(defvar vellumory--themes)
(defvar vellumory--map-areas)
(declare-function vellumory-night-mode "vellumory" (&optional arg))

(defconst vellumory-context--maps
  '((vellumory . vellumory-mode-map)
    (vellumory-thumbnails . vellumory-thumbnails-mode-map)
    (vellumory-navigation . vellumory-outline-mode-map)
    (vellumory-edit . vellumory-history-mode-map)
    (vellumory-validate . vellumory-validation-mode-map)
    (vellumory-features . vellumory-features-mode-map)
    (vellumory-diff . vellumory-diff-mode-map)
    (vellumory-details . vellumory-details-mode-map)
    (vellumory-search . vellumory-occur-mode-map)
    (vellumory-annotate . vellumory-annotation-list-mode-map)
    (vellumory-dired . vellumory-batch-mode-map)
    (vellumory-reflow . vellumory-reflow-mode-map))
  "Buffers with a right-click menu, as (FEATURE . KEYMAP) of their modes.")

(defvar vellumory-context--count 0 "Entries made, for unique menu keys.")

(defun vellumory-context--item (menu label command &optional enable)
  "Add LABEL running COMMAND to MENU, active while ENABLE (a form) holds."
  (define-key-after menu (vector (intern (format "vellumory-%d" (cl-incf vellumory-context--count))))
    `(menu-item ,label ,command ,@(and enable (list :enable enable)))))

(defun vellumory-context--title (menu label)
  "Add LABEL to MENU as an inactive heading."
  (define-key-after menu (vector (intern (format "vellumory-%d" (cl-incf vellumory-context--count))))
    `(menu-item ,label ignore :enable nil :keys "")))

(defun vellumory-context--separator (menu)
  "Add a separator line to MENU."
  (define-key-after menu (vector (intern (format "vellumory-sep-%d" (cl-incf vellumory-context--count))))
    '(menu-item "--")))

(defun vellumory-context--selection-text ()
  "The selected text, its pages joined by newlines."
  (mapconcat (lambda (selection) (nth 1 selection)) vellumory--selection "\n"))

(defun vellumory-context--page-edit (source operation)
  "A command applying OPERATION (an alist) to SOURCE's document."
  (lambda () (interactive) (with-current-buffer source (vellumory--edit operation))))

(defun vellumory-context--page-items (menu source page)
  "Add to MENU what can be done with zero-based PAGE of SOURCE's document."
  (let ((number (1+ page)))
    (vellumory-context--title menu (format "Page %d" number))
    (vellumory-context--item menu "Rotate clockwise"
                             (vellumory-context--page-edit source `((op . "rotate") (pages . [,number]) (degrees . 90))))
    (vellumory-context--item menu "Rotate counterclockwise"
                             (vellumory-context--page-edit source `((op . "rotate") (pages . [,number]) (degrees . -90))))
    (let ((kept (with-current-buffer source
                  (vconcat (cl-loop for p from 1 to (length vellumory--pages) unless (= p number) collect p)))))
      (vellumory-context--item menu "Delete this page"
                               (vellumory-context--page-edit source `((op . "select") (pages . ,kept)))
                               (> (length kept) 0)))
    (vellumory-context--item menu "Present from here"
                             (lambda () (interactive)
                               (with-current-buffer source (vellumory-goto-page number) (vellumory-present))))
    (vellumory-context--separator menu)
    (vellumory-context--item menu "Export this page…"
                             (lambda () (interactive)
                               (with-current-buffer source
                                 (vellumory--export
                                  (list number)
                                  (read-file-name (format "Export page %d to: " number) nil nil nil
                                                  (file-name-nondirectory (vellumory--export-default (list number))))))))
    (let ((marked (buffer-local-value 'vellumory--marked-pages source)))
      (vellumory-context--item menu (if (memq number marked) "Unmark for export" "Mark for export")
                               (lambda () (interactive) (with-current-buffer source (vellumory-mark-page number))))
      (when marked
        (vellumory-context--item menu (format "Export the marked pages (%d)…" (length marked))
                                 (lambda () (interactive)
                                   (with-current-buffer source (call-interactively #'vellumory-export-marked-pages))))
        (vellumory-context--item menu "Clear the marks"
                                 (lambda () (interactive) (with-current-buffer source (vellumory-unmark-all))))))))

(defun vellumory-context--colours (menu)
  "Add to MENU a submenu choosing the page colours of this document."
  (when-let* ((document (ignore-errors (vellumory--this-document))))
    (let ((colours (make-sparse-keymap "Page colours"))
          (current (buffer-local-value 'vellumory-theme document)))
      (pcase-dolist (`(,theme . ,name) vellumory--themes)
        (define-key-after colours (vector (intern (format "vellumory-%d" (cl-incf vellumory-context--count))))
          `(menu-item ,(capitalize name) ,(lambda () (interactive) (vellumory-set-theme theme))
                      :button (:radio . ,(eq theme current)))))
      (vellumory-context--separator colours)
      (define-key-after colours [vellumory-night]
        `(menu-item "Night mode" vellumory-night-mode
                    :button (:toggle . ,(buffer-local-value 'vellumory-night-mode document))))
      (define-key-after menu (vector (intern (format "vellumory-%d" (cl-incf vellumory-context--count))))
        (cons "Page colours" colours)))))

(defun vellumory-context--check (menu label command on &optional radio)
  "Add LABEL running COMMAND to MENU, ticked while ON; one of several if RADIO."
  (define-key-after menu (vector (intern (format "vellumory-%d" (cl-incf vellumory-context--count))))
    `(menu-item ,label ,command :button (,(if radio :radio :toggle) . ,(and on t)))))

(defmacro vellumory-context--submenu (menu label &rest body)
  "Add to MENU a submenu LABEL that BODY fills; it is bound to `submenu' there."
  (declare (indent 2))
  `(let ((submenu (make-sparse-keymap ,label)))
     ,@body
     (define-key-after ,menu (vector (intern (format "vellumory-%d" (cl-incf vellumory-context--count))))
       (cons ,label submenu))))

(defun vellumory-context--switch (menu variable)
  "Add to MENU the option VARIABLE, a switch, ticked while it is on."
  (vellumory-context--check menu (vellumory-options-label variable)
                            (lambda () (interactive) (vellumory-options-set variable (not (default-value variable))))
                            (default-value variable)))

(defun vellumory-context--choices (menu variable)
  "Add to MENU the choices of the option VARIABLE, the one in effect ticked."
  (pcase-dolist (`(,value . ,tag) (vellumory-options--choices (vellumory-options-type variable)))
    (vellumory-context--check menu tag (lambda () (interactive) (vellumory-options-set variable value))
                              (equal value (default-value variable)) t)))

(defun vellumory-context--show (how)
  "Show this document as HOW says: `strip', `single' or `book'."
  (when (and vellumory--book-view (not (eq how 'book))) (vellumory-toggle-book-view))
  (pcase how
    ('book (unless vellumory--book-view (vellumory-toggle-book-view)))
    ('single (unless vellumory--single (vellumory-toggle-single-page)))
    ('strip (when vellumory--single (vellumory-toggle-single-page)))))

(defun vellumory-context--layout (menu)
  "Add to MENU how this document is shown: the view in effect ticked."
  (let ((book vellumory--book-view) (single vellumory--single) (spread vellumory--spread))
    (vellumory-context--submenu menu "View"
      (vellumory-context--check submenu "Continuous pages" (lambda () (interactive) (vellumory-context--show 'strip))
                                (not (or book single)) t)
      (vellumory-context--check submenu "One page at a time" (lambda () (interactive) (vellumory-context--show 'single))
                                (and single (not book)) t)
      (vellumory-context--check submenu "Book view" (lambda () (interactive) (vellumory-context--show 'book)) book t)
      (vellumory-context--separator submenu)
      (if book
          (vellumory-context--check submenu "First page alone, as a cover" #'vellumory-cycle-spread (eq spread 'book))
        (vellumory-context--check submenu "Single pages" (lambda () (interactive) (vellumory-set-spread nil))
                                  (null spread) t)
        (vellumory-context--check submenu "Two pages, the first alone"
                                  (lambda () (interactive) (vellumory-set-spread 'book)) (eq spread 'book) t)
        (vellumory-context--check submenu "Two pages, in pairs"
                                  (lambda () (interactive) (vellumory-set-spread 'pairs)) (eq spread 'pairs) t))
      (vellumory-context--check submenu "Pages from right to left" #'vellumory-toggle-direction vellumory--rtl)
      (vellumory-context--separator submenu)
      (vellumory-context--item submenu "Zoom in" #'vellumory-zoom-in)
      (vellumory-context--item submenu "Zoom out" #'vellumory-zoom-out)
      (vellumory-context--item submenu "Fit the width" #'vellumory-fit-width)
      (vellumory-context--item submenu (if book "Fit the whole pages" "Fit the page") #'vellumory-fit-page)
      (unless book (vellumory-context--item submenu "Fit the content" #'vellumory-fit-content-width))
      (vellumory-context--separator submenu)
      (vellumory-context--item submenu "Reading mode (reflowed)" #'vellumory-reflow)
      (vellumory-context--item submenu "Present" #'vellumory-present))))

(defun vellumory-context--book (menu)
  "Add to MENU how the book view looks and turns, as switches and choices."
  (vellumory-context--submenu menu "Book"
    (vellumory-context--title submenu "Pages turn")
    (vellumory-context--choices submenu 'vellumory-book-turn-style)
    (vellumory-context--separator submenu)
    (pcase-dolist (`(,label . ,seconds) '(("Quickly (0.2 s)" . 0.2) ("Unhurried (0.32 s)" . 0.32)
                                          ("Slowly (0.6 s)" . 0.6)))
      (vellumory-context--check submenu label
                                (lambda () (interactive) (vellumory-options-set 'vellumory-book-turn seconds))
                                (equal vellumory-book-turn seconds) t))
    (vellumory-context--separator submenu)
    (dolist (variable '(vellumory-book-adapt vellumory-book-cover vellumory-open-as-book))
      (vellumory-context--switch submenu variable))
    (vellumory-context--separator submenu)
    (vellumory-context--item submenu "Fold, margin and more…" #'vellumory-dispatch-book)))

(defun vellumory-context--settings (menu)
  "Add to MENU the options most often changed, as switches, and the rest."
  (vellumory-context--submenu menu "Settings"
    (dolist (variable '(vellumory-smooth-scroll vellumory-header-line vellumory-link-preview
                        vellumory-note-preview vellumory-confirm-external-links vellumory-watch-file
                        vellumory-desk-follows-pages vellumory-show-thumbnails))
      (vellumory-context--switch submenu variable))
    (vellumory-context--separator submenu)
    (vellumory-context--item submenu "All settings…" #'vellumory-dispatch-settings)
    (vellumory-context--item submenu "Save for later sessions" #'vellumory-options-save)
    (vellumory-context--item submenu "Copy as Lisp for an init file" #'vellumory-options-copy)
    (vellumory-context--item submenu "Back to the defaults" #'vellumory-options-reset)))

(defun vellumory-context--common (menu)
  "Add the view, the colours, the panels, the settings and all commands to MENU."
  (require 'vellumory-options)
  ;; Its options are shown, also before a page was ever turned.
  (require 'vellumory-book)
  (vellumory-context--separator menu)
  (vellumory-context--layout menu)
  (when vellumory--book-view (vellumory-context--book menu))
  (vellumory-context--colours menu)
  (vellumory-context--submenu menu "Sidebar"
    (vellumory-context--item submenu "Page previews" #'vellumory-thumbnails)
    (vellumory-context--item submenu "Contents" #'vellumory-outline)
    (vellumory-context--item submenu "Show or hide" #'vellumory-sidebar-toggle))
  (vellumory-context--submenu menu "Document"
    (vellumory-context--item submenu "Details" #'vellumory-details)
    (vellumory-context--item submenu "Annotations" #'vellumory-annotations)
    (vellumory-context--item submenu "Validate…" #'vellumory-validate)
    (vellumory-context--item submenu "Fonts, images and other objects" #'vellumory-features)
    (vellumory-context--item submenu "PDF syntax" #'vellumory-syntax)
    (vellumory-context--item submenu "Compare versions…" #'vellumory-diff)
    (vellumory-context--item submenu "Edit history" #'vellumory-history)
    (vellumory-context--separator submenu)
    (vellumory-context--item submenu "Print…" #'vellumory-print))
  (vellumory-context--settings menu)
  (vellumory-context--separator menu)
  (vellumory-context--item menu "Find…" #'vellumory-search)
  (vellumory-context--item menu "Undo" #'vellumory-undo)
  (vellumory-context--item menu "Redo" #'vellumory-redo)
  (vellumory-context--item menu "All commands…" #'vellumory-dispatch))

(defun vellumory-context--reader (menu click)
  "Fill MENU for CLICK on a document's page."
  (let* ((location (vellumory--event-location (event-start click)))
         (link (and location (apply #'vellumory--link-at location))))
    (when link
      (vellumory-context--item menu "Follow the link" (lambda () (interactive) (vellumory--visit-link link)))
      (when-let* ((uri (alist-get 'uri link)))
        (vellumory-context--item menu "Copy the address"
                                 (lambda () (interactive) (kill-new uri) (message "Copied %s" uri))))
      (vellumory-context--separator menu))
    (when-let* ((annotation (and location (apply #'vellumory--annotation-at location))))
      (vellumory-context--title menu (truncate-string-to-width (vellumory--annotation-help annotation) 50 nil nil "…"))
      (vellumory-context--item menu "Edit the text…"
                               (lambda () (interactive)
                                 (vellumory-annotation-set-text
                                  annotation (vellumory--read-note "Text" (alist-get 'contents annotation)))))
      (vellumory-context--item menu "Colour…"
                               (lambda () (interactive)
                                 (vellumory-annotation-set-color annotation (vellumory--read-annotation-color annotation))))
      (vellumory-context--item menu "Opacity…"
                               (lambda () (interactive)
                                 (vellumory-annotation-set-opacity annotation
                                                                   (vellumory--read-annotation-opacity annotation))))
      (vellumory-context--item menu "Move…" (lambda () (interactive) (vellumory-move-annotation annotation)))
      (vellumory-context--item menu "Delete"
                               (lambda () (interactive)
                                 (when (y-or-n-p (format "Delete this %s? " (alist-get 'type annotation)))
                                   (vellumory--annotation-change annotation "annotation-delete"))))
      (vellumory-context--separator menu))
    (when vellumory--selection
      (let ((text (vellumory-context--selection-text)))
        (vellumory-context--item menu "Copy" #'vellumory-copy-selection)
        (vellumory-context--item menu "Highlight" #'vellumory-highlight)
        (vellumory-context--item menu "Underline" #'vellumory-underline)
        (vellumory-context--item menu "Strike out" #'vellumory-strike-out)
        (vellumory-context--item menu "Squiggly underline" #'vellumory-squiggly)
        (vellumory-context--item menu "Add a note…" #'vellumory-add-note)
        (vellumory-context--item menu (format "Search for “%s”" (truncate-string-to-width text 30 nil nil "…"))
                                 (lambda () (interactive) (vellumory--search-begin text nil nil))))
      (vellumory-context--separator menu))
    (when location
      ;; Where the click landed: no second click to choose the place.
      (vellumory-context--item menu "Write text here…"
                               (lambda () (interactive) (vellumory-add-text location (vellumory--read-note "Text"))))
      (vellumory-context--item menu "Add a note here…"
                               (lambda () (interactive) (vellumory-add-note location (vellumory--read-note "Note"))))
      (vellumory-context--separator menu))
    ;; With one page or spread at a time the next is a turn away.
    (when (or vellumory--book-view vellumory--single)
      (let ((forward (if vellumory--rtl "Turn forward (to the left)" "Turn forward")))
        (vellumory-context--item menu forward #'vellumory-next-page)
        (vellumory-context--item menu "Turn back" #'vellumory-previous-page)
        (vellumory-context--separator menu)))
    (when location (vellumory-context--page-items menu (current-buffer) (car location)))
    (vellumory-context--common menu)))

(defun vellumory-context--thumbnails (menu click)
  "Fill MENU for CLICK on a page preview."
  (let* ((pos (posn-point (event-start click)))
         (page (and (integer-or-marker-p pos) (get-text-property pos 'vellumory-thumbnail-page)))
         (source vellumory--thumbnail-source))
    (when (and page (buffer-live-p source))
      (vellumory-context--item menu (format "Go to page %d" (1+ page))
                               (lambda () (interactive) (with-current-buffer source (vellumory-goto-page (1+ page)))))
      (vellumory-context--page-items menu source page)
      (vellumory-context--separator menu))
    (vellumory-context--item menu "Contents instead" #'vellumory-sidebar-switch)
    (vellumory-context--colours menu)
    (vellumory-context--item menu "Close the sidebar" #'quit-window)))

(defun vellumory-context--outline (menu click)
  "Fill MENU for CLICK on the contents."
  (vellumory-context--point click)
  (vellumory-context--item menu "Go to this heading" #'vellumory-outline-activate)
  (vellumory-context--item menu "Fold or unfold" #'outline-cycle)
  (vellumory-context--item menu "Show everything" #'outline-show-all)
  (vellumory-context--item menu "Fold everything" (lambda () (interactive) (outline-hide-sublevels 1)))
  (vellumory-context--separator menu)
  (vellumory-context--item menu "Page previews instead" #'vellumory-sidebar-switch)
  (vellumory-context--item menu "Close the sidebar" #'quit-window))

(defun vellumory-context--point (click)
  "Move point where CLICK landed, when that was in this buffer's window."
  (let ((window (posn-window (event-start click))))
    (when (and (windowp window) (eq (window-buffer window) (current-buffer)))
      (mouse-set-point click))))

(defun vellumory-context--label (command)
  "A menu label for COMMAND: the first sentence of its documentation."
  (let ((doc (or (ignore-errors (documentation command t)) (symbol-name command))))
    (string-trim-right (car (split-string doc "\n")) "\\.")))

(defun vellumory-context--view (menu click)
  "Fill MENU for CLICK in a view: its own commands, for the line clicked."
  (vellumory-context--point click)
  (map-keymap-internal
   (lambda (_event command)
     (when (and (symbolp command) (commandp command) (string-prefix-p "vellumory" (symbol-name command))
                (not (lookup-key menu (vector command))))
       (define-key-after menu (vector command) `(menu-item ,(vellumory-context--label command) ,command))))
   (current-local-map))
  (vellumory-context--separator menu)
  (vellumory-context--item menu "Close" #'quit-window))

(defun vellumory--context-menu (menu click)
  "Fill MENU, a keymap, with what can be done where CLICK landed.
For `context-menu-functions'; returns MENU."
  (cond ((derived-mode-p 'vellumory-mode) (vellumory-context--reader menu click))
        ((derived-mode-p 'vellumory-thumbnails-mode) (vellumory-context--thumbnails menu click))
        ((derived-mode-p 'vellumory-outline-mode) (vellumory-context--outline menu click))
        (t (vellumory-context--view menu click)))
  menu)

(defun vellumory-context-menu (event)
  "Show a menu of what can be done where EVENT, a mouse click, landed."
  (interactive "e")
  (let ((window (posn-window (event-start event))))
    (when (windowp window) (select-window window))
    (popup-menu (vellumory--context-menu (make-sparse-keymap) event) event)))

(defun vellumory-context--setup ()
  "Make this buffer's context menu Vellumory's (for `context-menu-mode')."
  (setq-local context-menu-functions (list #'vellumory--context-menu)))

(defun vellumory-context-install ()
  "Give every Vellumory buffer its right-click menu, as each mode loads."
  (pcase-dolist (`(,feature . ,map) vellumory-context--maps)
    (with-eval-after-load feature
      (let ((keymap (symbol-value map)))
        (keymap-set keymap "<down-mouse-3>" #'vellumory-context-menu)
        ;; The release of the click that opened the menu does nothing.
        (keymap-set keymap "<mouse-3>" #'ignore)
        ;; Inside a link, an annotation or a form field on a page, a click
        ;; arrives prefixed with the area's id: the same menu there.
        (when (eq map 'vellumory-mode-map)
          ;; And at the window's edges, where the book view turns.
          (dolist (area (append '(left-fringe right-fringe) vellumory--map-areas))
            (define-key keymap (vector area 'down-mouse-3) #'vellumory-context-menu)
            (define-key keymap (vector area 'mouse-3) #'ignore))))
      (add-hook (intern (concat (string-remove-suffix "-map" (symbol-name map)) "-hook"))
                #'vellumory-context--setup))))

(provide 'vellumory-context)
;;; vellumory-context.el ends here
