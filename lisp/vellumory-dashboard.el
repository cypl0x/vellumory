;;; vellumory-dashboard.el --- What you read, at a glance -*- lexical-binding: t; -*-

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
;; `vellumory-dashboard' shows what you read: the documents to go on with, with
;; their covers and how far you are, those open now, all others, and what the
;; reading adds up to: today, the week, days in a row, the year as a map, the
;; hours, the documents.  RET opens a document where you left it; i tells more
;; of one: the time each page took, every sitting, when you should be done.
;;
;; It is text, with covers where Emacs can show images, and so works in a text
;; terminal.  All of it comes from the record vellumory-reading.el keeps on this
;; machine.  Titles and covers are fetched in the background, one by one.

;;; Code:
(require 'cl-lib)
(require 'color)
(require 'subr-x)
(require 'text-property-search)
(require 'vellumory-reading)

(defvar vellumory-program)
(defvar vellumory--pages)
(defvar vellumory--status)
(defvar vellumory--current-page)
(defvar vellumory--last-position)
(defvar vellumory--pending-position)
(declare-function vellumory-open "vellumory" (file &optional no-select))
(declare-function vellumory--open-document "vellumory" (file &optional no-select))
(declare-function vellumory--restore-position "vellumory" (position &optional window))
(declare-function vellumory--refresh "vellumory" (&optional force))
(declare-function vellumory--document-file "vellumory" ())
(declare-function vellumory--confidential-p "vellumory" ())
(declare-function dired-jump "dired-x" (&optional other-window file-name))

(defgroup vellumory-dashboard nil "The dashboard of what you read." :group 'vellumory)

(defcustom vellumory-dashboard-sections '(today continue open documents statistics)
  "The dashboard's sections, in their order."
  :type '(repeat (choice (const :tag "Today and the week" today) (const :tag "Continue reading" continue)
                         (const :tag "Open now" open) (const :tag "Documents" documents)
                         (const :tag "Statistics" statistics))))

(defcustom vellumory-dashboard-continue 3
  "How many documents to offer to go on reading, with their covers."
  :type 'natnum)

(defcustom vellumory-dashboard-rows 15
  "How many documents the list shows until asked for all."
  :type 'natnum)

(defface vellumory-dashboard-heading '((t :inherit (font-lock-keyword-face bold) :height 1.15))
  "The dashboard's headings.")
(defface vellumory-dashboard-title '((t :inherit bold)) "The title of a document to go on with.")
(defface vellumory-dashboard-number '((t :inherit (font-lock-constant-face bold))) "Figures.")
(defface vellumory-dashboard-bar '((t :inherit success)) "What is read of a document.")
(defface vellumory-dashboard-rest '((t :inherit shadow)) "What is not read yet.")

(defvar-local vellumory-dashboard--folded nil "The sections of which only the heading shows.")
(defvar-local vellumory-dashboard--sort 'last "What the documents are sorted by.")
(defvar-local vellumory-dashboard--reversed nil "Whether they are sorted the other way round.")
(defvar-local vellumory-dashboard--filter "" "Words the documents listed have.")
(defvar-local vellumory-dashboard--all nil "Whether all documents are listed.")
(defvar-local vellumory-dashboard--drawn nil "The width drawn for.")
(defvar-local vellumory-dashboard--render nil "The function that fills this buffer.")

;;;; Words and bars

(defun vellumory-dashboard--duration (seconds)
  "SECONDS for a person to read."
  (let ((minutes (round seconds 60)))
    (cond ((< seconds 30) "0 min") ((< minutes 1) "1 min") ((< minutes 60) (format "%d min" minutes))
          ((< minutes 6000) (format "%d h %02d" (/ minutes 60) (% minutes 60)))
          (t (format "%d h" (round minutes 60))))))

(defun vellumory-dashboard--when (time)
  "TIME as a person would say it."
  (if (null time) "never"
    (let ((days (- (time-to-days (current-time)) (time-to-days time))))
      (cond ((= days 0) (format-time-string "today %H:%M" time))
            ((= days 1) "yesterday")
            ((< 1 days 14) (format "%d days ago" days))
            (t (format-time-string "%Y-%m-%d" time))))))

(defun vellumory-dashboard--count (number noun)
  "NUMBER and NOUN, with an s if there is not one."
  (format "%s %s%s" number noun (if (eql number 1) "" "s")))

(defun vellumory-dashboard--fit (text width &optional right)
  "TEXT cut or filled to WIDTH columns; blanks come first if RIGHT."
  (let* ((text (truncate-string-to-width (or text "") width nil nil "…"))
         (blanks (make-string (max 0 (- width (string-width text))) ?\s)))
    (if right (concat blanks text) (concat text blanks))))

(defun vellumory-dashboard--glyphs (nice plain)
  "NICE if this display has its characters, or else PLAIN."
  (if (seq-every-p #'char-displayable-p nice) nice plain))

(defun vellumory-dashboard--bar (part width)
  "A bar WIDTH columns wide of which PART, from 0 to 1, is full."
  (let ((full (max 0 (min width (round (* part width))))) (glyphs (vellumory-dashboard--glyphs "━─" "#-")))
    ;; Something read shows, and so does something left.
    (when (and (= full 0) (> part 0)) (setq full 1))
    (when (and (= full width) (< part 1)) (setq full (1- width)))
    (concat (propertize (make-string full (aref glyphs 0)) 'face 'vellumory-dashboard-bar)
            (propertize (make-string (- width full) (aref glyphs 1)) 'face 'vellumory-dashboard-rest))))

;; Not the full block, which touches the line above.
(defconst vellumory-dashboard--heights "▁▂▃▄▅▆▇" "Columns of growing height.")

(defun vellumory-dashboard--columns (values)
  "VALUES as a row of little columns, a character each."
  (let ((glyphs vellumory-dashboard--heights) (most (apply #'max 0 values)))
    (mapconcat (lambda (value)
                 (if (or (= most 0) (= value 0)) (propertize "·" 'face 'vellumory-dashboard-rest)
                   (propertize (string (aref glyphs (min 6 (floor (* 6.99 (/ value (float most)))))))
                               'face 'vellumory-dashboard-bar)))
               values "")))

(defun vellumory-dashboard--shade (level)
  "The face of LEVEL, from 0 to 4, in the year's map."
  (if (= level 0) 'vellumory-dashboard-rest
    (let ((full (color-name-to-rgb (face-foreground 'vellumory-dashboard-bar nil t)))
          (none (color-name-to-rgb (face-background 'default nil t))))
      (if (and full none (> (display-color-cells) 255))
          (list :foreground (apply #'color-rgb-to-hex
                                   (append (cl-mapcar (lambda (a b) (+ b (* (- a b) (nth level '(0 .35 .55 .78 1.0)))))
                                                      full none)
                                           '(2))))
        'vellumory-dashboard-bar))))

;;;; What is known

(defun vellumory-dashboard--documents ()
  "The record's documents as (DOCUMENT . FIGURES), the one read last first."
  (sort (mapcar (lambda (document) (cons document (vellumory-reading-figures document))) (vellumory-reading-joined))
        (lambda (a b) (> (or (plist-get (cdr a) :last) 0) (or (plist-get (cdr b) :last) 0)))))

(defun vellumory-dashboard--open-buffers ()
  "The buffers of open documents, of every format, the last shown first."
  (seq-filter (lambda (buffer) (with-current-buffer buffer (derived-mode-p 'vellumory-mode))) (buffer-list)))

;;;; Titles and covers, fetched one after the other

(defvar vellumory-dashboard--queue nil "What is to be fetched, as (KEY ARGS THEN).")
(defvar vellumory-dashboard--process nil "The worker that fetches now.")
(defvar vellumory-dashboard--asked (make-hash-table :test #'equal) "What was asked for in this session.")
(defvar vellumory-dashboard--covers (make-hash-table :test #'equal) "Document id → its cover's file.")

(defun vellumory-dashboard--fetch (key args then)
  "Run the worker with ARGS and call THEN with its answer, once for each KEY."
  (unless (gethash key vellumory-dashboard--asked)
    (puthash key t vellumory-dashboard--asked)
    (setq vellumory-dashboard--queue (append vellumory-dashboard--queue (list (list key args then))))
    (vellumory-dashboard--next)))

(defun vellumory-dashboard--next ()
  "Start fetching what is first in the queue, unless something is being fetched."
  (unless (or (process-live-p vellumory-dashboard--process) (null vellumory-dashboard--queue)
              (not (executable-find vellumory-program)))
    (pcase-let ((`(,_ ,args ,then) (pop vellumory-dashboard--queue)) (output (generate-new-buffer " *vellumory-fetch*"))
                (errors (generate-new-buffer " *vellumory-fetch-errors*"))
                (default-directory (expand-file-name "~/")))
      (setq vellumory-dashboard--process
            (make-process
             :name "vellumory-fetch" :buffer output :command (cons vellumory-program args)
             :connection-type 'pipe :noquery t :stderr errors
             :sentinel
             (lambda (process _)
               (unless (process-live-p process)
                 (when-let* ((timer (process-get process 'timer))) (cancel-timer timer))
                 (when (buffer-live-p errors) (kill-buffer errors))
                 (let ((answer (and (eql 0 (process-exit-status process)) (buffer-live-p output)
                                    (with-current-buffer output
                                      (goto-char (point-max))
                                      (forward-line (if (bolp) -1 0))
                                      (ignore-errors (json-parse-buffer :object-type 'alist :null-object nil
                                                                        :false-object nil))))))
                   (when (buffer-live-p output) (kill-buffer output))
                   (when answer (funcall then answer) (vellumory-dashboard--redraw-soon)))
                 (vellumory-dashboard--next)))))
      (when-let* ((process (get-buffer-process errors))) (set-process-query-on-exit-flag process nil))
      ;; One damaged file must not keep the others waiting for good.
      (process-put vellumory-dashboard--process 'timer
                   (run-with-timer 60 nil (lambda (process) (when (process-live-p process) (delete-process process)))
                                   vellumory-dashboard--process)))))

(defvar vellumory-dashboard--redraw nil "The timer of the next drawing.")

(defun vellumory-dashboard--redraw-soon ()
  "Draw the dashboards that are shown again, once for all that arrives."
  (unless (timerp vellumory-dashboard--redraw)
    (setq vellumory-dashboard--redraw
          (run-with-timer 0.3 nil (lambda ()
                                    (setq vellumory-dashboard--redraw nil)
                                    (dolist (buffer (buffer-list))
                                      (when (and (get-buffer-window buffer 'visible)
                                                 (buffer-local-value 'vellumory-dashboard--render buffer))
                                        (with-current-buffer buffer (vellumory-dashboard--draw)))))))))

(defun vellumory-dashboard--readable-p (document)
  "Non-nil if the worker can read DOCUMENT's file as it is."
  (let ((file (vellumory-doc-file document)))
    (and (not (file-remote-p file)) (file-readable-p file) (file-regular-p file)
         (let ((case-fold-search t))
           (string-match-p (progn (require 'vellumory-install) (vellumory--extension-regexp)) file)))))
(declare-function vellumory--extension-regexp "vellumory-install" ())

(defun vellumory-dashboard--describe (document)
  "Have DOCUMENT's title, author, format and page count fetched, if unknown."
  (when (and (null (vellumory-doc-format document)) vellumory-reading-log
             (not (gethash (list 'info (vellumory-doc-id document)) vellumory-dashboard--asked))
             (vellumory-dashboard--readable-p document))
    (vellumory-dashboard--fetch (list 'info (vellumory-doc-id document)) (list "info" (vellumory-doc-file document))
                                (lambda (info)
                                  ;; Unless it was forgotten meanwhile.
                                  (when (cl-find (vellumory-doc-id document) (vellumory-reading-documents)
                                                 :key #'vellumory-doc-id :test #'equal)
                                    (vellumory-reading-describe document info))))))

(defun vellumory-dashboard--cover (document rows)
  "DOCUMENT's cover ROWS lines high as an image, or nil; it is fetched then."
  (when (and (display-graphic-p) (image-type-available-p 'pbm))
    (let* ((id (vellumory-doc-id document)) (file (gethash id vellumory-dashboard--covers)))
      ;; The worker's cache is cleared now and then.
      (when (and file (not (file-exists-p file)))
        (remhash id vellumory-dashboard--covers)
        (remhash (list 'cover id) vellumory-dashboard--asked)
        (setq file nil))
      (cond (file
             (create-image file 'pbm nil :height (* rows (default-line-height))
                           :max-width (* rows (default-line-height)) :ascent 'center))
            ((not (gethash (list 'cover id) vellumory-dashboard--asked))
             (when (vellumory-dashboard--readable-p document)
               (vellumory-dashboard--fetch
                (list 'cover id) (list "render" (vellumory-doc-file document) "1" "240")
                (lambda (answer) (puthash id (alist-get 'path answer) vellumory-dashboard--covers))))
             nil)))))

(defvar vellumory-dashboard--notes (make-hash-table :test #'equal)
  "Document id → its annotations as the worker lists them, or `none'.")

(defun vellumory-dashboard--notes (document)
  "DOCUMENT's annotations, a list, or nil; they are fetched then.
Read from its file as it is now: what another program wrote into it shows too."
  (let* ((id (vellumory-doc-id document)) (known (gethash id vellumory-dashboard--notes)))
    (cond ((eq known 'none) nil)
          (known)
          ((and (not (gethash (list 'notes id) vellumory-dashboard--asked))
                (vellumory-dashboard--readable-p document))
           (vellumory-dashboard--fetch
            (list 'notes id) (list "annotations" (vellumory-doc-file document))
            (lambda (answer)
              (puthash id (or (append (alist-get 'annotations answer) nil) 'none) vellumory-dashboard--notes)))
           nil))))

(defun vellumory-dashboard--forget-notes ()
  "Have the annotations of every document read again when they are next shown."
  (clrhash vellumory-dashboard--notes)
  (maphash (lambda (key _) (when (eq (car-safe key) 'notes) (remhash key vellumory-dashboard--asked)))
           (copy-hash-table vellumory-dashboard--asked)))

(defun vellumory-dashboard--draw-notes (document notes width)
  "Insert a line for each of NOTES, the annotations of DOCUMENT.
The lines are WIDTH columns wide; each stands for its annotation's page."
  (dolist (note notes)
    (let ((page (alist-get 'page note)) (author (alist-get 'author note))
          (text (replace-regexp-in-string "[\n\r\t ]+" " " (or (alist-get 'contents note) ""))))
      (vellumory-dashboard--line
       document
       (truncate-string-to-width
        (concat "  " (vellumory-dashboard--fit (format "page %d" page) 10)
                (vellumory-dashboard--fit (or (alist-get 'type note) "") 12)
                (if (string-empty-p text) (propertize "no text" 'face 'shadow) text)
                (if (and author (not (string-empty-p author))) (propertize (concat "  " author) 'face 'shadow) ""))
        width nil nil "…")
       page))))

;;;; Drawing

(defun vellumory-dashboard--line (document text &optional page)
  "Insert TEXT as a line that stands for DOCUMENT, and for PAGE of it."
  (insert (propertize (concat text "\n") 'vellumory-document document 'vellumory-page page
                      'mouse-face 'highlight 'help-echo (abbreviate-file-name (vellumory-doc-file document)))))

(defun vellumory-dashboard--heading (section text &optional note)
  "Insert the heading TEXT of SECTION with NOTE; return non-nil if it is open."
  (let ((folded (memq section vellumory-dashboard--folded)))
    (insert (if (bobp) "" "\n")
            (propertize (concat (if folded (vellumory-dashboard--glyphs "▸" "+") (vellumory-dashboard--glyphs "▾" "-"))
                                " " text)
                        'face 'vellumory-dashboard-heading 'vellumory-section section 'mouse-face 'highlight
                        'help-echo "TAB or a click: fold")
            (if note (concat "  " (propertize note 'face 'shadow)) "") "\n")
    (not folded)))

(defun vellumory-dashboard--number (text) "TEXT as a figure." (propertize text 'face 'vellumory-dashboard-number))

(defun vellumory-dashboard--mark (figures)
  "A character for the status in FIGURES."
  (pcase (plist-get figures :status)
    ('finished (propertize (vellumory-dashboard--glyphs "✓" "x") 'face 'vellumory-dashboard-bar))
    ('to-read (propertize (vellumory-dashboard--glyphs "☆" "*") 'face 'vellumory-dashboard-number))
    ('aside (propertize "-" 'face 'shadow)) ('reading (vellumory-dashboard--glyphs "▸" ">")) (_ " ")))

(defun vellumory-dashboard--today (width entries days)
  "Draw today's section WIDTH columns wide from ENTRIES and DAYS."
  (let* ((today (vellumory-reading-today)) (streaks (vellumory-reading-streaks days))
         (weekday (vellumory-dashboard--weekday today))
         (sum (lambda (from) (cl-loop for day from from to today for entry = (gethash day days)
                                      sum (or (nth 0 entry) 0) into seconds sum (or (nth 1 entry) 0) into pages
                                      finally return (cons seconds pages))))
         (now (funcall sum today)) (week (funcall sum (- today weekday)))
         (all (cl-loop for (_ . figures) in entries sum (plist-get figures :seconds)))
         (say (lambda (name figures)
                (concat "  " (vellumory-dashboard--fit name 11)
                        (vellumory-dashboard--fit (vellumory-dashboard--number
                                                   (vellumory-dashboard--duration (car figures)))
                                                  12)
                        (vellumory-dashboard--count (cdr figures) "page")))))
    (when (vellumory-dashboard--heading 'today "Reading" (format-time-string "%A, %-d %B %Y"))
      (insert (vellumory-dashboard--fit (funcall say "Today" now) 40)
              "In a row   " (vellumory-dashboard--number (vellumory-dashboard--count (car streaks) "day"))
              (if (> (cdr streaks) (car streaks)) (format ", longest %d" (cdr streaks)) "") "\n"
              (vellumory-dashboard--fit (funcall say "This week" week) 40)
              "In all     " (vellumory-dashboard--number (vellumory-dashboard--duration all)) "\n")
      (when (and vellumory-reading-goal (> vellumory-reading-goal 0))
        (let ((part (/ (car now) 60.0 vellumory-reading-goal)))
          (insert "  " (vellumory-dashboard--fit "Goal" 11) (vellumory-dashboard--bar (min 1 part) (min 30 (- width 40)))
                  (if (>= part 1) (format "  %d min reached" vellumory-reading-goal)
                    (format "  %d of %d min" (floor (car now) 60) vellumory-reading-goal))
                  "\n")))
      (unless vellumory-reading-log
        (insert (propertize "  Nothing is recorded: `vellumory-reading-log' is off\n" 'face 'warning))))))

(defun vellumory-dashboard--place (document figures)
  "Where in DOCUMENT its reader is, by FIGURES, in words."
  (let ((count (vellumory-doc-pages document)))
    (cond ((<= (plist-get figures :page) 0) (if (> count 0) (vellumory-dashboard--count count "page") ""))
          ((> count 0) (format "page %d of %d" (plist-get figures :page) count))
          (t (format "page %d" (plist-get figures :page))))))

(defun vellumory-dashboard--continue (width entries)
  "Draw the documents of ENTRIES to go on with, WIDTH columns wide."
  (when-let* ((chosen (seq-take (seq-filter (lambda (entry)
                                              (and (eq (plist-get (cdr entry) :status) 'reading)
                                                   (not (vellumory-reading-gone-p (car entry)))))
                                            entries)
                                vellumory-dashboard-continue))
              ((vellumory-dashboard--heading 'continue "Continue reading")))
    (let ((first t))
      (pcase-dolist (`(,document . ,figures) chosen)
        (vellumory-dashboard--describe document)
        (unless first (insert "\n"))
        (setq first nil)
        (let* ((cover (vellumory-dashboard--cover document 5)) (room (if (display-graphic-p) 12 0))
               (left (plist-get figures :left))
               (lines (list (propertize (vellumory-reading-name document) 'face 'vellumory-dashboard-title)
                            (propertize (or (vellumory-doc-author document)
                                            (abbreviate-file-name (file-name-directory (vellumory-doc-file document))))
                                        'face 'shadow)
                            (concat (vellumory-dashboard--bar (plist-get figures :progress) (min 40 (- width room 12)))
                                    (format " %3d %%" (floor (* 100 (plist-get figures :progress)))))
                            (string-join
                             (delq nil (list (vellumory-dashboard--place document figures)
                                             (and left (concat "about " (vellumory-dashboard--duration left) " left"))))
                             ", ")
                            (concat (vellumory-dashboard--when (plist-get figures :last))
                                    (if (< (plist-get figures :seconds) 30) ""
                                      (concat ", read for " (vellumory-dashboard--duration (plist-get figures :seconds))))))))
          (cl-loop for text in lines for row from 0
                   do (vellumory-dashboard--line
                       document
                       (concat "  "
                               (and cover (propertize " " 'display `((slice 0.0 ,(* 0.2 row) 1.0 0.2) ,cover)))
                               (and (> room 0) (propertize " " 'display `(space :align-to ,(+ 2 room))))
                               (truncate-string-to-width text (- width room 3) nil nil "…")))))))))

(defun vellumory-dashboard--open (width)
  "Draw the open documents, WIDTH columns wide."
  (let ((buffers (vellumory-dashboard--open-buffers)))
    (when (vellumory-dashboard--heading 'open "Open now" (vellumory-dashboard--count (length buffers) "document"))
      (dolist (buffer buffers)
        (pcase-let*
            ((`(,file ,page ,count ,state)
              (with-current-buffer buffer
                (list (or (vellumory--document-file) (buffer-name))
                      (1+ (or vellumory--current-page (alist-get 'page vellumory--last-position) 0))
                      (length vellumory--pages)
                      (string-join
                       (delq nil (list (and (null vellumory--pages) (string-trim (or vellumory--status "")))
                                       (and (buffer-modified-p) "not saved")
                                       (and (vellumory--confidential-p) "confidential, not recorded")
                                       (and (file-remote-p default-directory) "remote")
                                       (and (get-buffer-window buffer 'visible) "shown")))
                       ", ")))))
          (insert (propertize
                   (concat "  " (vellumory-dashboard--fit (buffer-name buffer) (max 16 (min 64 (- width 50)))) "  "
                           (vellumory-dashboard--bar (if (> count 0) (/ page (float count)) 0) 10)
                           (vellumory-dashboard--fit (if (> count 0) (format "%d/%d" page count) "…") 11 t) "  "
                           (propertize (truncate-string-to-width state 22 nil nil "…") 'face 'shadow) "\n")
                   'vellumory-buffer buffer 'mouse-face 'highlight 'help-echo (abbreviate-file-name file))))))))

(defconst vellumory-dashboard--sorts
  `((last "read last" ,(lambda (entry) (- (or (plist-get (cdr entry) :last) 0))))
    (name "name" ,(lambda (entry) (downcase (vellumory-reading-name (car entry)))))
    (progress "progress" ,(lambda (entry) (- (plist-get (cdr entry) :progress))))
    (time "time read" ,(lambda (entry) (- (plist-get (cdr entry) :seconds))))
    (left "time left" ,(lambda (entry) (or (plist-get (cdr entry) :left) 1.0e+INF)))
    (pages "length" ,(lambda (entry) (- (vellumory-doc-pages (car entry)))))
    (status "status" ,(lambda (entry) (symbol-name (plist-get (cdr entry) :status)))))
  "What documents are sorted by, as (SYMBOL NAME KEY).")

(defun vellumory-dashboard--matches-p (entry words)
  "Non-nil if ENTRY has all of WORDS in its name, author, file, format or status."
  (let* ((document (car entry)) (case-fold-search t)
         (text (string-join (delq nil (list (vellumory-doc-title document) (vellumory-doc-author document)
                                            (vellumory-doc-file document) (vellumory-doc-format document)
                                            (vellumory-dashboard--status-name (plist-get (cdr entry) :status))))
                            "\n")))
    (seq-every-p (lambda (word) (string-match-p (regexp-quote word) text)) words)))

(defun vellumory-dashboard--status-name (status)
  "STATUS in words."
  (pcase status ('to-read "to read") ('aside "set aside") (_ (symbol-name status))))

(defun vellumory-dashboard--listed (entries)
  "Those of ENTRIES the filter lets through, in the order chosen."
  (let* ((words (split-string vellumory-dashboard--filter)) (key (nth 2 (assq vellumory-dashboard--sort vellumory-dashboard--sorts)))
         (kept (if words (seq-filter (lambda (entry) (vellumory-dashboard--matches-p entry words)) entries) entries))
         (sorted (seq-sort-by key (lambda (a b) (if (stringp a) (string-collate-lessp a b) (< a b))) kept)))
    (if vellumory-dashboard--reversed (reverse sorted) sorted)))

(defun vellumory-dashboard--list (width entries)
  "Draw the list of ENTRIES, WIDTH columns wide."
  (let* ((listed (vellumory-dashboard--listed entries)) (name (max 16 (min 60 (- width 65))))
         (shown (if vellumory-dashboard--all listed (seq-take listed vellumory-dashboard-rows))))
    (when (vellumory-dashboard--heading
           'documents "Documents"
           (concat (if (equal vellumory-dashboard--filter "") (number-to-string (length entries))
                     (format "%d of %d with \"%s\"" (length listed) (length entries) vellumory-dashboard--filter))
                   ", by " (nth 1 (assq vellumory-dashboard--sort vellumory-dashboard--sorts))
                   (if vellumory-dashboard--reversed ", reversed" "")))
      (if (null listed)
          (insert (propertize (if entries "  None of them\n"
                                "  Documents you read from now on are listed here; + adds one to read\n")
                              'face 'shadow))
        (insert (propertize (concat "    " (vellumory-dashboard--fit "Name" name) "  "
                                    (vellumory-dashboard--fit "Progress" 10) (vellumory-dashboard--fit "Page" 11 t)
                                    (vellumory-dashboard--fit "Read" 10 t) (vellumory-dashboard--fit "Left" 10 t)
                                    "  Last read\n")
                            'face 'shadow))
        (pcase-dolist (`(,document . ,figures) shown)
          (vellumory-dashboard--describe document)
          (let ((count (vellumory-doc-pages document)) (left (plist-get figures :left)))
            (vellumory-dashboard--line
             document
             (concat "  " (vellumory-dashboard--mark figures) " "
                     (let ((text (vellumory-dashboard--fit (vellumory-reading-name document) name)))
                       (if (vellumory-reading-gone-p document) (propertize text 'face '(:inherit shadow :strike-through t)) text))
                     "  " (vellumory-dashboard--bar (plist-get figures :progress) 10)
                     (vellumory-dashboard--fit (cond ((= count 0) (format "%d" (plist-get figures :page)))
                                                     (t (format "%d/%d" (plist-get figures :page) count)))
                                               11 t)
                     (vellumory-dashboard--fit (if (< (plist-get figures :seconds) 30) ""
                                                 (vellumory-dashboard--duration (plist-get figures :seconds)))
                                               10 t)
                     (vellumory-dashboard--fit (if left (vellumory-dashboard--duration left) "") 10 t)
                     "  " (propertize (vellumory-dashboard--when (plist-get figures :last)) 'face 'shadow)))))
        (when (nthcdr (length shown) listed)
          (insert (propertize (format "    %d more: a shows all\n" (- (length listed) (length shown))) 'face 'shadow)))))))

(defun vellumory-dashboard--year (width days)
  "Draw the last year's DAYS as a map, WIDTH columns wide."
  (let* ((today (vellumory-reading-today)) (weekday (vellumory-dashboard--weekday today))
         (weeks (max 4 (min 53 (/ (- width 8) 2)))) (monday (- today weekday (* 7 (1- weeks))))
         (most (cl-loop for day from monday to today maximize (or (car (gethash day days)) 0)))
         (glyph (vellumory-dashboard--glyphs "■" "#")) (empty (vellumory-dashboard--glyphs "·" ".")) (column 0) month)
    (insert "      ")
    (dotimes (week weeks)
      (let ((name (format-time-string "%b" (vellumory-reading-day-time (+ monday (* 7 week))))))
        ;; A name is wider than its week: the next must not touch it.
        (when (and (not (equal name month)) (>= (* 2 week) column) (< (+ (* 2 week) (string-width name)) (* 2 weeks)))
          (insert (make-string (- (* 2 week) column) ?\s) (propertize name 'face 'shadow))
          (setq column (+ (* 2 week) (string-width name) 1))
          (insert " "))
        (setq month name)))
    (insert "\n")
    (dotimes (row 7)
      (insert "  " (propertize (if (cl-evenp row) (vellumory-dashboard--fit
                                                   (format-time-string "%a" (vellumory-reading-day-time (+ monday row))) 3)
                                 "   ")
                               'face 'shadow)
              " ")
      (dotimes (week weeks)
        (let ((day (+ monday (* 7 week) row)))
          (when (<= day today)
            (let* ((entry (gethash day days)) (seconds (or (car entry) 0))
                   (level (if (< seconds 30) 0 (min 4 (1+ (floor (* 3.999 (/ seconds (float (max most 1))))))))))
              (insert (propertize (if (= level 0) empty glyph) 'face (vellumory-dashboard--shade level) 'vellumory-day day
                                  'mouse-face 'highlight
                                  'help-echo (format "%s: %s, %s, %s"
                                                     (format-time-string "%a %F" (vellumory-reading-day-time day))
                                                     (vellumory-dashboard--duration seconds)
                                                     (vellumory-dashboard--count (or (nth 1 entry) 0) "page")
                                                     (vellumory-dashboard--count (length (nth 2 entry)) "document")))
                      " ")))))
      (insert "\n"))))

(defun vellumory-dashboard--weekday (day) "The weekday of DAY, a number; Monday is 0." (% (+ (% day 7) 6) 7))

(defun vellumory-dashboard--spread (hours start end seconds)
  "Add SECONDS, read between START and END, to the HOURS of the day they fell in."
  (let* ((end (max end (1+ start))) (share (/ seconds (float (- end start)))) (at start))
    (while (< at end)
      (let* ((clock (decode-time at))
             (next (min end (+ at (- 3600 (* 60 (decoded-time-minute clock)) (decoded-time-second clock))))))
        (cl-incf (aref hours (decoded-time-hour clock)) (* share (- next at)))
        (setq at next)))))

(defun vellumory-dashboard--statistics (width entries days)
  "Draw what the reading of ENTRIES and DAYS adds up to, WIDTH columns wide."
  (when (vellumory-dashboard--heading 'statistics "Statistics")
    (vellumory-dashboard--year width days)
    (let* ((today (vellumory-reading-today)) (hours (make-vector 24 0)) (weekdays (make-vector 7 0))
           (formats (make-hash-table :test #'equal)) (longest nil) (spent 0) (read 0)
           (fortnight (cl-loop for day from (- today 13) to today collect (or (car (gethash day days)) 0)))
           (say (lambda (name &rest texts)
                  (insert "  " (vellumory-dashboard--fit name 18) (truncate-string-to-width (apply #'concat texts) (- width 21) nil nil "…")
                          "\n"))))
      (pcase-dolist (`(,document . ,figures) entries)
        (let ((kind (vellumory-dashboard--kind document))) (cl-incf (gethash kind formats 0)))
        (when-let* ((average (plist-get figures :average)))
          (cl-incf spent (* average (plist-get figures :read))) (cl-incf read (plist-get figures :read)))
        (pcase-dolist (`(,start ,end ,pages) (vellumory-doc-sittings document))
          (let ((seconds (vellumory-reading-seconds pages)))
            (vellumory-dashboard--spread hours start end seconds)
            (cl-incf (aref weekdays (vellumory-dashboard--weekday (vellumory-reading-day start))) seconds)
            (when (> seconds (or (car longest) 0)) (setq longest (list seconds document start))))))
      (insert "\n")
      (funcall say "Last 14 days" (vellumory-dashboard--columns fortnight) "  "
               (vellumory-dashboard--duration (/ (apply #'+ fortnight) 14)) " a day")
      (funcall say "Hours, 0 to 23" (vellumory-dashboard--columns (append hours nil)))
      (funcall say "Monday to Sunday" (vellumory-dashboard--columns (append weekdays nil)))
      (when (> read 0)
        (funcall say "A page takes" (format "%d s" (/ spent read)) (format ", %d pages an hour" (/ (* 3600 read) spent))))
      (when longest
        (funcall say "Longest sitting" (vellumory-dashboard--duration (car longest))
                 (format-time-string ", %F, " (nth 2 longest)) (vellumory-reading-name (nth 1 longest))))
      (when entries
        (funcall say "Documents"
                 (string-join
                  (cl-loop for status in '(reading finished to-read aside new)
                           for number = (seq-count (lambda (entry) (eq (plist-get (cdr entry) :status) status)) entries)
                           when (> number 0) collect (format "%d %s" number (vellumory-dashboard--status-name status)))
                  ", "))
        (funcall say "Formats"
                 (mapconcat (lambda (pair) (format "%s %d" (car pair) (cdr pair)))
                            (cl-sort (let (all) (maphash (lambda (kind number) (push (cons kind number) all)) formats) all)
                                     #'> :key #'cdr)
                            ", ")))
      (when-let* ((top (seq-take (seq-filter (lambda (entry) (>= (plist-get (cdr entry) :seconds) 60))
                                             (cl-sort (copy-sequence entries) #'>
                                                      :key (lambda (entry) (plist-get (cdr entry) :seconds))))
                                 5)))
        (insert "\n  " (propertize "Read the longest" 'face 'shadow) "\n")
        (let ((most (float (plist-get (cdar top) :seconds))) (name (max 16 (min 60 (- width 38)))))
          (pcase-dolist (`(,document . ,figures) top)
            (vellumory-dashboard--line
             document (concat "  " (vellumory-dashboard--fit (vellumory-reading-name document) name) "  "
                              (vellumory-dashboard--bar (/ (plist-get figures :seconds) most) 20)
                              (vellumory-dashboard--fit (vellumory-dashboard--duration (plist-get figures :seconds)) 11 t)))))))))

(defun vellumory-dashboard--kind (document)
  "DOCUMENT's format in a word: its file's extension."
  (upcase (or (file-name-extension (vellumory-doc-file document)) "?")))

(defun vellumory-dashboard--draw-all ()
  "Fill the dashboard."
  (let* ((entries (vellumory-dashboard--documents)) (days (vellumory-reading-days (mapcar #'car entries)))
         (width vellumory-dashboard--drawn))
    (dolist (section vellumory-dashboard-sections)
      (pcase section
        ('today (vellumory-dashboard--today width entries days))
        ('continue (vellumory-dashboard--continue width entries))
        ('open (vellumory-dashboard--open width))
        ('documents (vellumory-dashboard--list width entries))
        ('statistics (vellumory-dashboard--statistics width entries days))))))

(defun vellumory-dashboard--at (property)
  "PROPERTY of this line's text, or nil."
  (or (get-text-property (point) property)
      (get-text-property (line-beginning-position) property)))

(defun vellumory-dashboard--draw ()
  "Draw this buffer again; point and window stay where they are."
  (when vellumory-dashboard--render
    (let* ((window (get-buffer-window nil t)) (line (line-number-at-pos)) (column (current-column))
           (start (and window (count-lines (point-min) (window-start window))))
           (document (vellumory-dashboard--at 'vellumory-document)) (section (vellumory-dashboard--at 'vellumory-section))
           (inhibit-read-only t))
      (setq vellumory-dashboard--drawn (min 130 (max 60 (1- (if window (window-body-width window) 80)))))
      (erase-buffer)
      (save-excursion (funcall vellumory-dashboard--render))
      (goto-char (point-min))
      (forward-line (1- line))
      ;; What came or went above moves the line: stay with the document.
      (when (and document (not (vellumory-dashboard--same-p document)))
        (vellumory-dashboard--find (lambda () (vellumory-dashboard--same-p document))))
      (when (and section (not (eq section (vellumory-dashboard--at 'vellumory-section))))
        (vellumory-dashboard--find (lambda () (eq section (vellumory-dashboard--at 'vellumory-section)))))
      (move-to-column column)
      (when window
        (set-window-point window (point))
        (set-window-start window (save-excursion (goto-char (point-min)) (forward-line start) (point)) t)))))

(defun vellumory-dashboard--same-p (document)
  "Non-nil if this line is of DOCUMENT."
  (when-let* ((here (vellumory-dashboard--at 'vellumory-document)))
    (equal (vellumory-doc-id here) (vellumory-doc-id document))))

(defun vellumory-dashboard--find (found)
  "Go to the line nearest to this one where FOUND returns non-nil, if any."
  (let ((from (point)) (here (line-number-at-pos)) best)
    (goto-char (point-min))
    (cl-loop for line from 1 until (eobp)
             do (when (and (funcall found) (or (null best) (< (abs (- line here)) (abs (- best here))))) (setq best line))
             (forward-line 1))
    (goto-char from)
    (when best (goto-char (point-min)) (forward-line (1- best)))))

;;;; One document, one day

(defun vellumory-dashboard--draw-document (id)
  "Fill this buffer with what is known of the document ID."
  (let* ((entry (cl-find id (vellumory-dashboard--documents) :key (lambda (entry) (vellumory-doc-id (car entry))) :test #'equal))
         (document (car entry)) (figures (cdr entry)) (width vellumory-dashboard--drawn))
    (if (null document) (insert "Nothing is recorded of this document any more.\n")
      (vellumory-dashboard--describe document)
      (let* ((sittings (vellumory-doc-sittings document)) (count (vellumory-doc-pages document))
             (left (plist-get figures :left)) (days (max 1 (plist-get figures :days)))
             (a-day (/ (plist-get figures :seconds) (float days)))
             (say (lambda (name text)
                    (vellumory-dashboard--line document (concat "  " (vellumory-dashboard--fit name 14)
                                                                (truncate-string-to-width text (- width 17) nil nil "…"))))))
        (insert (propertize (vellumory-reading-name document) 'face 'vellumory-dashboard-heading) "\n")
        (when-let* ((author (vellumory-doc-author document))) (insert (propertize author 'face 'shadow) "\n"))
        (insert "\n")
        (funcall say "File" (concat (abbreviate-file-name (vellumory-doc-file document))
                                    (if (vellumory-reading-gone-p document) "  (gone)" "")))
        (funcall say "Format" (concat (or (vellumory-doc-format document) (vellumory-dashboard--kind document))
                                      (if (> count 0) (concat ", " (vellumory-dashboard--count count "page")) "")))
        (funcall say "Status" (concat (vellumory-dashboard--status-name (plist-get figures :status))
                                      (if (vellumory-doc-status document)
                                          (format-time-string ", said on %F" (vellumory-doc-status-time document)) "")))
        (funcall say "Progress" (concat (vellumory-dashboard--bar (plist-get figures :progress) 30) "  "
                                        (vellumory-dashboard--place document figures)))
        (funcall say "Read" (format "%s, %s, on %s" (vellumory-dashboard--duration (plist-get figures :seconds))
                                    (vellumory-dashboard--count (plist-get figures :read) "page")
                                    (vellumory-dashboard--count (plist-get figures :days) "day")))
        (when sittings
          (funcall say "From" (concat (format-time-string "%F" (car (car (last sittings)))) " to "
                                      (vellumory-dashboard--when (plist-get figures :last)))))
        (when-let* ((average (plist-get figures :average))) (funcall say "A page takes" (format "%d s" average)))
        (when (and left (> left 0))
          (funcall say "Left" (concat "about " (vellumory-dashboard--duration left)
                                      (if (< a-day 60) ""
                                        (format-time-string ", done around %F at this pace"
                                                            (time-add nil (* 86400 (/ left a-day))))))))
        (when (and sittings (> count 0))
          (insert "\n" (propertize "Time on each page" 'face 'vellumory-dashboard-heading) "\n")
          (vellumory-dashboard--pages document width))
        (when-let* ((notes (vellumory-dashboard--notes document)))
          (insert "\n" (propertize "Notes and highlights" 'face 'vellumory-dashboard-heading)
                  (propertize (format "  %d" (length notes)) 'face 'shadow) "\n")
          (vellumory-dashboard--draw-notes document notes width))
        (when sittings
          (insert "\n" (propertize "Sittings" 'face 'vellumory-dashboard-heading) "\n")
          (dolist (sitting sittings) (vellumory-dashboard--sitting document sitting width)))))))

(defun vellumory-dashboard--pages (document width)
  "Draw how long each page of DOCUMENT was read, in rows of WIDTH columns.
In a long document a column stands for several pages."
  (let* ((count (vellumory-doc-pages document)) (table (vellumory-reading-by-page document)) (room (- width 4))
         (each (max 1 (ceiling count (* 3 room)))) ; at most three rows
         (values (cl-loop for first from 1 to count by each
                          collect (cons first (cl-loop for page from first to (min count (+ first each -1))
                                                       sum (gethash page table 0)))))
         ;; One page left open for long must not flatten all others.
         (most (let ((sorted (sort (mapcar #'cdr values) #'>)))
                 (max 1 (nth (/ (seq-count #'cl-plusp sorted) 20) sorted))))
         (glyphs vellumory-dashboard--heights))
    (while values
      (insert "  ")
      (pcase-dolist (`(,first . ,seconds) (seq-take values room))
        (insert (propertize (if (= seconds 0) "·" (string (aref glyphs (min 6 (floor (* 6.99 (/ seconds (float most))))))))
                            'face (if (= seconds 0) 'vellumory-dashboard-rest 'vellumory-dashboard-bar)
                            'vellumory-document document 'vellumory-page first 'mouse-face 'highlight
                            'help-echo (format "Page %s: %s" (if (= each 1) first (format "%d to %d" first (min count (+ first each -1))))
                                               (if (< seconds 100) (format "%d s" seconds) (vellumory-dashboard--duration seconds))))))
      (insert "\n")
      (setq values (nthcdr room values)))
    (when (> each 1) (insert (propertize (format "  A column is %d pages\n" each) 'face 'shadow)))))

(defun vellumory-dashboard--sitting (document sitting width &optional name)
  "Insert a line for SITTING with DOCUMENT, WIDTH columns wide; with its NAME."
  (pcase-let* ((`(,start ,end ,read) sitting) (seconds (vellumory-reading-seconds read))
               (pages (mapcar #'car (seq-filter (lambda (pair) (>= (cdr pair) (car vellumory-reading-page-seconds))) read)))
               (pages (or pages (mapcar #'car read))) (first (apply #'min pages)) (last (apply #'max pages)))
    (vellumory-dashboard--line
     document
     (truncate-string-to-width
      (concat "  " (format-time-string (if name "%H:%M" "%F %a %H:%M") start) (format-time-string " to %H:%M" end)
              (vellumory-dashboard--fit (vellumory-dashboard--duration seconds) 11 t) "  "
              (vellumory-dashboard--fit (if (= first last) (format "page %d" first) (format "pages %d to %d" first last)) 20)
              (if name (concat "  " (vellumory-reading-name document)) ""))
      width nil nil "…")
     (caar (last read)))))

(defun vellumory-dashboard--draw-day (day)
  "Fill this buffer with what was read on DAY."
  (let (sittings (seconds 0) (width vellumory-dashboard--drawn))
    (pcase-dolist (`(,document . ,_) (vellumory-dashboard--documents))
      (dolist (sitting (vellumory-doc-sittings document))
        (when (= day (vellumory-reading-day (car sitting)))
          (cl-incf seconds (vellumory-reading-seconds (nth 2 sitting)))
          (push (cons sitting document) sittings))))
    (insert (propertize (format-time-string "%A, %-d %B %Y" (vellumory-reading-day-time day)) 'face 'vellumory-dashboard-heading)
            "  " (propertize (concat (vellumory-dashboard--duration seconds) ", [ and ] go to the day before and after") 'face 'shadow)
            "\n\n")
    (if (null sittings) (insert (propertize "  Nothing was read\n" 'face 'shadow))
      (pcase-dolist (`(,sitting . ,document) (sort sittings (lambda (a b) (< (caar a) (caar b)))))
        (vellumory-dashboard--sitting document sitting width t)))))

(defvar-local vellumory-dashboard--day nil "The day this buffer is about.")

(defun vellumory-dashboard--show (name render &optional day)
  "Show a buffer called NAME that RENDER fills; it is about DAY, if given."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'vellumory-dashboard-mode) (vellumory-dashboard-mode))
      (setq vellumory-dashboard--render render vellumory-dashboard--day day))
    (pop-to-buffer-same-window buffer)
    (vellumory-dashboard--draw)
    (goto-char (point-min))
    buffer))

;;;; Commands

(defun vellumory-dashboard--document ()
  "The document on this line; an open one's too."
  (or (vellumory-dashboard--at 'vellumory-document)
      (when-let* ((buffer (vellumory-dashboard--at 'vellumory-buffer)) ((buffer-live-p buffer))
                  (id (vellumory-reading-id (with-current-buffer buffer (vellumory--document-file)))))
        (cl-find id (vellumory-reading-documents) :key #'vellumory-doc-id :test #'equal))
      (user-error "No recorded document on this line")))

(defun vellumory-dashboard--open-at (document page how)
  "Open DOCUMENT by HOW, a function of a buffer, at PAGE or where it was left."
  (let ((file (vellumory-doc-file document)))
    (when (vellumory-reading-gone-p document) (user-error "The file is gone: %s" (abbreviate-file-name file)))
    (require 'vellumory)
    (let ((buffer (vellumory--open-document file t)))
      (when page
        (with-current-buffer buffer
          (let ((position `((page . ,(1- page)) (y . 0))))
            (if vellumory--pages (progn (vellumory--restore-position position) (vellumory--refresh t))
              (setq vellumory--pending-position position)))))
      (funcall how buffer))))

(defun vellumory-dashboard-visit (&optional how)
  "Open what this line stands for: a document where you left it, a page, a day.
On a heading, fold the section.  HOW shows the buffer, in this window by
default."
  (interactive)
  (let ((how (or how #'pop-to-buffer-same-window)) (buffer (vellumory-dashboard--at 'vellumory-buffer))
        (document (vellumory-dashboard--at 'vellumory-document)) (day (get-text-property (point) 'vellumory-day)))
    (cond (day (vellumory-dashboard-day day))
          (buffer (if (buffer-live-p buffer) (funcall how buffer) (user-error "It was closed")))
          (document (vellumory-dashboard--open-at document (vellumory-dashboard--at 'vellumory-page) how))
          ((vellumory-dashboard--at 'vellumory-section) (vellumory-dashboard-fold))
          (t (user-error "Nothing to open on this line")))))

(defun vellumory-dashboard-visit-other-window ()
  "Open the document on this line in another window."
  (interactive)
  (vellumory-dashboard-visit #'pop-to-buffer))

(defun vellumory-dashboard-mouse (event)
  "Open what was clicked on in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (when (or (get-text-property (point) 'mouse-face) (vellumory-dashboard--at 'vellumory-document)) (vellumory-dashboard-visit)))

(defun vellumory-dashboard-fold ()
  "Hide or show the section point is in."
  (interactive)
  (save-excursion
    (end-of-line)
    (unless (or (vellumory-dashboard--at 'vellumory-section) (text-property-search-backward 'vellumory-section))
      (user-error "No section here"))
    (let ((section (vellumory-dashboard--at 'vellumory-section)))
      (setq vellumory-dashboard--folded (if (memq section vellumory-dashboard--folded) (remq section vellumory-dashboard--folded)
                                          (cons section vellumory-dashboard--folded)))))
  (vellumory-dashboard--draw))

(defun vellumory-dashboard-next (&optional count)
  "Go to the next document, or COUNT further."
  (interactive "p")
  (let ((step (if (< (or count 1) 0) -1 1)))
    (dotimes (_ (abs (or count 1)))
      (let ((from (point)) (here (or (vellumory-dashboard--at 'vellumory-buffer) (vellumory-dashboard--at 'vellumory-document)))
            (thing nil))
        (while (and (zerop (forward-line step)) (not (eobp))
                    (progn (setq thing (or (vellumory-dashboard--at 'vellumory-buffer) (vellumory-dashboard--at 'vellumory-document)))
                           (or (null thing) (eq thing here)))
                    (not (and (< step 0) (bobp)))))
        (if (or (null thing) (eq thing here)) (goto-char from)
          ;; From below: to a document's first line.
          (while (and (< step 0) (not (bobp))
                      (eq thing (save-excursion (forward-line -1) (vellumory-dashboard--at 'vellumory-document))))
            (forward-line -1)))))))

(defun vellumory-dashboard-previous (&optional count)
  "Go to the document before, or COUNT further."
  (interactive "p")
  (vellumory-dashboard-next (- (or count 1))))

(defun vellumory-dashboard--say (document status)
  "Record that DOCUMENT is STATUS and draw again."
  (vellumory-reading-set-status document status)
  (vellumory-dashboard--draw)
  (message "%s: %s" (vellumory-reading-name document)
           (if status (vellumory-dashboard--status-name status) "by what was read")))

(defun vellumory-dashboard-finish ()
  "Mark the document on this line as finished, or no longer."
  (interactive)
  (let ((document (vellumory-dashboard--document)))
    (vellumory-dashboard--say
     document
     (when (or (not (eq 'finished (vellumory-dashboard--read document :status)))
               ;; Else what was read would say it is finished again.
               (let ((unmarked (copy-sequence document)))
                 (setf (vellumory-doc-status unmarked) nil)
                 (eq 'finished (vellumory-dashboard--read unmarked :status))))
       (if (eq 'finished (vellumory-dashboard--read document :status)) 'reading 'finished)))))

(defun vellumory-dashboard--read (document key) "DOCUMENT's figure KEY."
  (plist-get (vellumory-reading-figures document) key))

(defun vellumory-dashboard-mark ()
  "Ask what the document on this line is: to read, being read, finished, set aside."
  (interactive)
  (let ((document (vellumory-dashboard--document)))
    (vellumory-dashboard--say
     document
     (pcase (car (read-multiple-choice
                  "Mark as" '((?t "to read" "On the list of what to read") (?r "reading" "Being read")
                              (?f "finished" "Read") (?a "set aside" "Not to be offered any more")
                              (?u "unmark" "Go by what was read"))))
       (?t 'to-read) (?r 'reading) (?f 'finished) (?a 'aside)))))

(defun vellumory-dashboard-sort (key)
  "Sort the documents by KEY; by the same again, the other way round."
  (interactive (list (car (cl-find (completing-read "Sort by: " (mapcar #'cadr vellumory-dashboard--sorts) nil t)
                                   vellumory-dashboard--sorts :key #'cadr :test #'equal))))
  (unless key (user-error "Not sorted"))
  (setq vellumory-dashboard--reversed (and (eq key vellumory-dashboard--sort) (not vellumory-dashboard--reversed))
        vellumory-dashboard--sort key)
  (vellumory-dashboard--draw))

(defun vellumory-dashboard-filter (words)
  "List only the documents that have all WORDS in name, author, file or status."
  (interactive (list (read-string "Documents with (empty: all): " vellumory-dashboard--filter)))
  (setq vellumory-dashboard--filter (string-trim words))
  (vellumory-dashboard--draw))

(defun vellumory-dashboard-all ()
  "List all documents, or the first only."
  (interactive)
  (setq vellumory-dashboard--all (not vellumory-dashboard--all))
  (vellumory-dashboard--draw))

(defun vellumory-dashboard-forget (document)
  "Delete what the record says of DOCUMENT, the one on this line; the file stays."
  (interactive (list (vellumory-dashboard--document)))
  (when (yes-or-no-p (format "Forget what you read of %s (the file stays)? " (vellumory-reading-name document)))
    ;; Under its former names too.
    (let* ((forgotten (seq-filter
                       (lambda (other)
                         (or (equal (vellumory-doc-id other) (vellumory-doc-id document))
                             (and (seq-intersection (vellumory-doc-hashes other) (vellumory-doc-hashes document))
                                  (vellumory-reading-gone-p other))))
                       (vellumory-reading-documents)))
           (ids (mapcar #'vellumory-doc-id forgotten)))
      (vellumory-reading-forget forgotten)
      (dolist (id ids)
        (remhash id vellumory-dashboard--covers)
        (dolist (kind '(info cover)) (remhash (list kind id) vellumory-dashboard--asked)))
      (setq vellumory-dashboard--queue
            (seq-remove (lambda (entry) (member (cadr (car entry)) ids)) vellumory-dashboard--queue)))
    (vellumory-dashboard--draw)
    (message "Forgotten")))

(defun vellumory-dashboard-add (files)
  "Put FILES on the list of documents to read."
  (interactive (list (list (read-file-name "To read: " nil nil t))))
  (vellumory-reading-add files)
  (vellumory-dashboard--draw))

(defun vellumory-dashboard-close ()
  "Close the open document on this line."
  (interactive)
  (let ((buffer (vellumory-dashboard--at 'vellumory-buffer)))
    (unless (buffer-live-p buffer) (user-error "No open document on this line"))
    (when (kill-buffer buffer) (vellumory-dashboard--draw))))

(defun vellumory-dashboard-dired ()
  "Show the file of the document on this line in Dired."
  (interactive)
  (let ((file (vellumory-doc-file (vellumory-dashboard--document))))
    (dired-jump nil file)))

(defun vellumory-dashboard-copy ()
  "Copy the file name of the document on this line."
  (interactive)
  (let ((file (vellumory-doc-file (vellumory-dashboard--document))))
    (kill-new file)
    (message "%s" file)))

(defun vellumory-dashboard-details ()
  "Show all that is known of the document on this line."
  (interactive)
  (let ((id (vellumory-doc-id (vellumory-dashboard--document))))
    (vellumory-dashboard--show "*Vellumory reading*" (lambda () (vellumory-dashboard--draw-document id)))))

(defun vellumory-dashboard-day (&optional day)
  "Show what was read on DAY, a number as `vellumory-reading-day' counts; or today."
  (interactive)
  (let ((day (or day (get-text-property (point) 'vellumory-day) (vellumory-reading-today))))
    (vellumory-dashboard--show "*Vellumory reading*" (lambda () (vellumory-dashboard--draw-day day)) day)))

(defun vellumory-dashboard-next-day (&optional count)
  "Show the day after this one, or COUNT later."
  (interactive "p")
  (unless vellumory-dashboard--day (user-error "This is not a day: c shows one"))
  (vellumory-dashboard-day (min (vellumory-reading-today) (+ vellumory-dashboard--day (or count 1)))))

(defun vellumory-dashboard-previous-day (&optional count)
  "Show the day before this one, or COUNT earlier."
  (interactive "p")
  (vellumory-dashboard-next-day (- (or count 1))))

(defun vellumory-dashboard-refresh (&rest _)
  "Draw again, with what was read until now."
  (interactive)
  ;; Asked for: also directories that were slow to answer are looked at again.
  (setq vellumory-reading--slow nil)
  (vellumory-dashboard--forget-notes)
  (vellumory-reading-look)
  (vellumory-reading--write)
  (vellumory-dashboard--draw))

(defun vellumory-dashboard--resized (_window)
  "Draw again if the window is wider or narrower than what was drawn."
  (when (and vellumory-dashboard--drawn
             (/= vellumory-dashboard--drawn (min 130 (max 60 (1- (window-body-width (get-buffer-window nil t)))))))
    (vellumory-dashboard--redraw-soon)))

(defvar vellumory-dashboard-mode-map
  (let ((map (make-sparse-keymap)))
    (pcase-dolist (`(,key . ,command)
                   '(("RET" . vellumory-dashboard-visit) ("o" . vellumory-dashboard-visit-other-window)
                     ("<mouse-1>" . vellumory-dashboard-mouse) ("TAB" . vellumory-dashboard-fold)
                     ("n" . vellumory-dashboard-next) ("p" . vellumory-dashboard-previous)
                     ("i" . vellumory-dashboard-details) ("c" . vellumory-dashboard-day)
                     ("[" . vellumory-dashboard-previous-day) ("]" . vellumory-dashboard-next-day)
                     ("f" . vellumory-dashboard-finish) ("m" . vellumory-dashboard-mark)
                     ("s" . vellumory-dashboard-sort) ("/" . vellumory-dashboard-filter) ("a" . vellumory-dashboard-all)
                     ("+" . vellumory-dashboard-add) ("d" . vellumory-dashboard-forget) ("x" . vellumory-dashboard-close)
                     ("e" . vellumory-dashboard-dired) ("w" . vellumory-dashboard-copy) ("E" . vellumory-reading-export)))
      (define-key map (kbd key) command))
    map)
  "Keys of `vellumory-dashboard-mode'.")

(define-derived-mode vellumory-dashboard-mode special-mode "Vellumory-Dashboard"
  "What you read, how far you are and what it adds up to.
\\{vellumory-dashboard-mode-map}"
  (setq-local truncate-lines t revert-buffer-function #'vellumory-dashboard-refresh line-spacing nil
              buffer-undo-list t display-line-numbers nil show-trailing-whitespace nil
              header-line-format
              (substitute-command-keys
               "\\<vellumory-dashboard-mode-map> \\[vellumory-dashboard-visit] open  \\[vellumory-dashboard-details] details  \\[vellumory-dashboard-mark] mark  \\[vellumory-dashboard-finish] finished  \\[vellumory-dashboard-filter] filter  \\[vellumory-dashboard-sort] sort  \\[vellumory-dashboard-day] day  \\[vellumory-dashboard-add] add  \\[describe-mode] all keys"))
  (add-hook 'window-size-change-functions #'vellumory-dashboard--resized nil t)
  (add-hook 'window-buffer-change-functions #'vellumory-dashboard--resized nil t))

;;;###autoload
(defun vellumory-dashboard ()
  "Show what you read: documents to go on with, those open, all, and statistics."
  (interactive)
  (require 'vellumory)
  ;; Before anything new: what was known is entered as older than that.
  (vellumory-reading-start (lambda (file id then)
                             (vellumory-dashboard--fetch (list 'start id) (list "info" file) then)))
  (vellumory-reading-look)
  (vellumory-reading--write)
  (vellumory-dashboard--show "*Vellumory*" #'vellumory-dashboard--draw-all))

;;;; In the dashboard package

(defvar dashboard-item-generators)
(declare-function dashboard-insert-heading "dashboard-widgets" (heading &optional shortcut icon))

;;;###autoload
(defun vellumory-dashboard-insert-items (count)
  "Insert COUNT documents to go on reading into the start page of `dashboard'.
Add (vellumory . 5) to `dashboard-items'."
  (require 'vellumory)
  (dashboard-insert-heading "Continue reading:")
  (pcase-dolist (`(,document . ,figures)
                 (seq-take (seq-filter (lambda (entry) (eq (plist-get (cdr entry) :status) 'reading))
                                       (vellumory-dashboard--documents))
                           count))
    (insert "\n    ")
    (insert-text-button (format "%s  %d %%" (vellumory-reading-name document) (floor (* 100 (plist-get figures :progress))))
                        'face 'default 'mouse-face 'highlight 'follow-link t
                        'action (lambda (_) (vellumory-dashboard--open-at document nil #'pop-to-buffer-same-window)))))

(provide 'vellumory-dashboard)
;;; vellumory-dashboard.el ends here
