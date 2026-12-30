;;; vellumory-reading.el --- The record of what was read and when -*- lexical-binding: t; -*-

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
;; Which documents were read, how far, when and for how long.  The dashboard
;; (`vellumory-dashboard') shows it.
;;
;; The record is one file of the user's own, `vellumory-reading-file', and is
;; sent nowhere.  Lines are only ever added to it, a JSON object each, so
;; several Emacsen can write it at once and a crash costs a minute at most.
;; It holds no text of a document; documents Emacs decrypted are left out.
;;
;; Time is taken when input rests, at the moment the reader refreshes its view
;; anyway: the time since the last such moment belongs to the pages shown
;; then.  A pause longer than a page takes counts only up to that.

;;; Code:
(require 'cl-lib)
(require 'subr-x)

;; Loaded by the two functions that need it, not when a document opens.
(declare-function calendar-absolute-from-gregorian "calendar" (date))
(declare-function calendar-gregorian-from-absolute "calendar" (date))

(defvar vellumory-state-directory)
(defvar vellumory--pages)
(defvar vellumory--hash)
(defvar vellumory--current-page)
(defvar vellumory--last-position)
(defvar vellumory-reflow--source)
(defvar vellumory-terminal--source)
(defvar recentf-list)
(defvar save-place-alist)
(defvar bookmark-alist)
(declare-function vellumory--confidential-p "vellumory" ())
(declare-function vellumory--document-file "vellumory" ())
(declare-function vellumory--spread-pages "vellumory" (page))
(declare-function vellumory--state-file "vellumory" (&optional key))
(declare-function vellumory--extension-regexp "vellumory-install" ())
(declare-function bookmark-get-filename "bookmark" (bookmark-name-or-record))

(defgroup vellumory-reading nil "The record of what was read." :group 'vellumory)

(defcustom vellumory-reading-log t
  "Whether to record which documents are read, how far and for how long.
The record stays on this machine, in `vellumory-reading-file'.  Documents
that Emacs decrypted are never in it; see also `vellumory-reading-exclude'."
  :type 'boolean)

(defcustom vellumory-reading-exclude nil
  "Regexps of file names whose reading is not recorded."
  :type '(repeat regexp))

(defcustom vellumory-reading-page-seconds '(5 . 300)
  "How long a page is read: at least and at most so many seconds.
A page shown for less was only passed.  A pause without any input counts
up to the longer time: whoever left the desk was not reading."
  :type '(cons (natnum :tag "At least") (natnum :tag "At most")))

(defcustom vellumory-reading-day-start 0
  "The hour a day starts at in the statistics; 4 for those who read at night."
  :type '(integer :match (lambda (_ hour) (and (integerp hour) (<= 0 hour 23)))))

(defcustom vellumory-reading-goal nil
  "Minutes to read each day, or nil for no goal."
  :type '(choice (const :tag "None" nil) (natnum :tag "Minutes")))

(defconst vellumory-reading--pause 600
  "Seconds without reading that end a sitting.")

(defun vellumory-reading-file ()
  "The file with the record."
  (expand-file-name "reading.jsonl" vellumory-state-directory))

;;;; Writing

(defvar vellumory-reading--now nil
  "What is being read, as (ID PAGES COUNT SINCE), or nil.")
(defvar vellumory-reading--sitting nil
  "What was read and is not written yet, or nil.
A list (ID COUNT START END ((PAGE . SECONDS)…)); the page read last is first.")
(defvar vellumory-reading--described (make-hash-table :test #'equal)
  "What the record was last told of each document: ID → (FILE HASH COUNT INODE).
The inode is the record's: once another Emacs forgot something it is a new
file, which may no longer say what this document is.")

(defun vellumory-reading-id (file)
  "The name of FILE in the record."
  (substring (secure-hash 'sha256 (encode-coding-string file 'utf-8-emacs)) 0 16))

(defun vellumory-reading--append (&rest objects)
  "Add OBJECTS, alists, to the record, a line each."
  (make-directory vellumory-state-directory t)
  (let* ((file (vellumory-reading-file)) (size (file-attribute-size (file-attributes file)))
         ;; Lines are added whole, so no lock is needed; and nothing may be
         ;; asked here, not even if a buffer visits the record: hence the
         ;; name to lock, which is no file's.
         (create-lockfiles nil) (lock (concat file "#"))
         (coding-system-for-write 'no-conversion) (write-region-inhibit-fsync t))
    (with-file-modes #o600
      (write-region (concat
                     ;; After a line a crash or a full disk cut short.
                     (and size (> size 0) (not (eql ?\n (vellumory-reading--byte file (1- size)))) "\n")
                     (mapconcat (lambda (object) (concat (json-serialize object) "\n")) objects))
                    nil file t 'quiet lock))))

(defun vellumory-reading--byte (file offset)
  "The byte of FILE at OFFSET."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil offset (1+ offset))
    (char-after (point-min))))

(defun vellumory-reading--introduce (id file hash count)
  "Say in the record that ID is FILE with HASH and COUNT pages, if it is new."
  (cl-flet ((facts () (list file hash count
                            (file-attribute-inode-number (file-attributes (vellumory-reading-file))))))
    (unless (equal (facts) (gethash id vellumory-reading--described))
      (vellumory-reading--append
       `((d . ,id) (o . ,(floor (float-time))) (f . ,file) (n . ,count) ,@(and (stringp hash) `((h . ,hash)))))
      (puthash id (facts) vellumory-reading--described))))

(defun vellumory-reading--recorded-p (file)
  "Non-nil if the reading of FILE is recorded."
  (and vellumory-reading-log file
       (not (seq-some (lambda (regexp) (string-match-p regexp file)) vellumory-reading-exclude))))

(defun vellumory-reading--text (value)
  "VALUE if it is a string that says something and can be written, or nil."
  (and (stringp value) (not (string-blank-p value))
       (string-trim (replace-regexp-in-string "[[:cntrl:]\n]+" " " (string-to-multibyte value)))))

(defun vellumory-reading--here ()
  "What the selected window shows, as (ID PAGES COUNT), or nil.
Pages count from 1.  The document is described in the record if it is new."
  (when-let* ((view (window-buffer (selected-window)))
              (buffer (with-current-buffer view
                        (cond ((derived-mode-p 'vellumory-mode) view)
                              ((derived-mode-p 'vellumory-reflow-mode) vellumory-reflow--source)
                              ((derived-mode-p 'vellumory-terminal-mode) vellumory-terminal--source))))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (when-let* ((pages vellumory--pages) (count (length pages)) ((> count 0))
                  ((not (vellumory--confidential-p)))
                  (file (vellumory--document-file))
                  ((vellumory-reading--recorded-p file)))
        (let* ((id (vellumory-reading-id file))
               (page (or (and (eq buffer view) vellumory--current-page)
                         (alist-get 'page vellumory--last-position) 0)))
          (vellumory-reading--introduce id file vellumory--hash count)
          (list id (mapcar #'1+ (if (eq buffer view) (vellumory--spread-pages page) (list page))) count))))))

(defun vellumory-reading--write ()
  "Write what was read and is not written yet."
  (pcase vellumory-reading--sitting
    (`(,id ,count ,start ,end ,pages)
     (setq vellumory-reading--sitting nil)
     (when-let* ((read (seq-keep (pcase-lambda (`(,page . ,seconds))
                                   (and (>= seconds 1) (vector page (round seconds))))
                                 (reverse pages))))
       (pcase (gethash id vellumory-reading--described)
         (`(,file ,hash ,pages ,_) (vellumory-reading--introduce id file hash pages)))
       (vellumory-reading--append
        `((d . ,id) (t . ,(floor start)) (e . ,(floor end)) (n . ,count) (r . ,(vconcat read))))))))

(defun vellumory-reading--add (id pages count since seconds)
  "Add SECONDS from SINCE on to PAGES of the document ID, which has COUNT."
  (unless (and (equal id (car vellumory-reading--sitting))
               (< (- since (nth 3 vellumory-reading--sitting)) vellumory-reading--pause))
    (vellumory-reading--write)
    (setq vellumory-reading--sitting (list id count since since nil)))
  (let ((read (nth 4 vellumory-reading--sitting)))
    (dolist (page pages)
      (let ((entry (or (assq page read) (cons page 0.0))))
        (setcdr entry (+ (cdr entry) (/ seconds (float (length pages)))))
        (setq read (cons entry (delq entry read)))))
    (setf (nth 1 vellumory-reading--sitting) count
          (nth 3 vellumory-reading--sitting) (+ since seconds)
          (nth 4 vellumory-reading--sitting) read)))

(defun vellumory-reading--count (here)
  "Count the time since the last look; HERE is what is read from now on."
  (let ((time (float-time)))
    (pcase vellumory-reading--now
      (`(,id ,pages ,count ,since)
       (when (> time since)
         (vellumory-reading--add id pages count since
                                 (min (- time since) (cdr vellumory-reading-page-seconds))))))
    (setq vellumory-reading--now (and here (append here (list time))))
    (when (and vellumory-reading--sitting
               (or (not (equal (car here) (car vellumory-reading--sitting)))
                   (> (- (nth 3 vellumory-reading--sitting) (nth 2 vellumory-reading--sitting)) 60)))
      (vellumory-reading--write))))

(defvar vellumory-reading--failed nil "The error that last kept the record from being written.")

(defun vellumory-reading-look ()
  "Note what is read now.  Called when input rests; never signals an error."
  (when (or vellumory-reading-log vellumory-reading--now)
    (condition-case err
        (progn (vellumory-reading--count (and vellumory-reading-log (vellumory-reading--here)))
               (setq vellumory-reading--failed nil))
      (error
       ;; Said once, not at every rest.
       (unless (equal err vellumory-reading--failed)
         (setq vellumory-reading--failed err)
         (message "Vellumory's reading record: %s" (error-message-string err)))))))

(defun vellumory-reading-leave ()
  "Note that nothing is read any more, and write the record."
  (when (or vellumory-reading--now vellumory-reading--sitting)
    (ignore-errors (vellumory-reading--count nil) (vellumory-reading--write))))

(add-hook 'kill-emacs-hook #'vellumory-reading-leave)

;;;; Reading the record

(cl-defstruct (vellumory-doc (:copier nil))
  "A document of the record.
SITTINGS are lists (START END ((PAGE . SECONDS)…)), the latest first.
HASHES are those of all its contents so far, the latest first; PAGE was
reached at PAGE-TIME."
  id file hash hashes title author format (pages 0) status status-time opened page page-time sittings)

(defvar vellumory-reading--cache nil
  "The record as far as it was read: ((FILE INODE) SIZE TABLE), or nil.")

(defun vellumory-reading--take (object table)
  "Enter OBJECT, a line of the record, into TABLE."
  (when (assq 'v object) (puthash 'started t table))
  (when-let* ((id (alist-get 'd object)) ((stringp id)))
    (let ((document (or (gethash id table)
                        (puthash id (make-vellumory-doc :id id) table)))
          (time (alist-get 't object)))
      (when-let* ((file (alist-get 'f object))) (setf (vellumory-doc-file document) file))
      (when-let* ((hash (alist-get 'h object)))
        (setf (vellumory-doc-hash document) hash
              (vellumory-doc-hashes document) (cons hash (delete hash (vellumory-doc-hashes document)))))
      (when-let* ((count (alist-get 'n object))) (setf (vellumory-doc-pages document) count))
      (when (assq 'k object)
        (setf (vellumory-doc-title document) (alist-get 'T object)
              (vellumory-doc-author document) (alist-get 'a object)
              (vellumory-doc-format document) (alist-get 'k object)))
      (when-let* ((opened (alist-get 'o object))) (setf (vellumory-doc-opened document) opened))
      (when-let* ((page (alist-get 'p object)) ((null (vellumory-doc-page-time document))))
        (setf (vellumory-doc-page document) page))
      (when-let* ((status (alist-get 's object)))
        (setf (vellumory-doc-status document) (and (not (equal status "")) (intern status))
              (vellumory-doc-status-time document) time))
      (when-let* ((read (alist-get 'r object)) (end (alist-get 'e object)))
        (let ((pages (mapcar (lambda (pair) (cons (aref pair 0) (aref pair 1))) read))
              (last (car (vellumory-doc-sittings document))))
          ;; A page only passed is not where the reader is, nor is one read
          ;; before: an Emacs left alone writes its last minute much later.
          (if-let* ((page (car (cl-find-if (lambda (pair) (>= (cdr pair) (car vellumory-reading-page-seconds)))
                                           pages :from-end t))))
              (when (>= end (or (vellumory-doc-page-time document) 0))
                (setf (vellumory-doc-page document) page (vellumory-doc-page-time document) end))
            (unless (vellumory-doc-page document) (setf (vellumory-doc-page document) (caar (last pages)))))
          ;; Lines a pause does not part are one sitting.
          (if (and last (<= 0 (- time (nth 1 last)) vellumory-reading--pause)
                   (equal (vellumory-reading-day time) (vellumory-reading-day (car last))))
              (setf (nth 1 last) end (nth 2 last) (append (nth 2 last) pages))
            (push (list time end pages) (vellumory-doc-sittings document))
            (when (and last (< time (car last)))
              (setf (vellumory-doc-sittings document)
                    (cl-sort (vellumory-doc-sittings document) #'> :key #'car)))))))))

(defun vellumory-reading-documents ()
  "The documents of the record, a list of `vellumory-doc'.
Of a record that has only grown, just what is new is read: after years it
is long."
  (let* ((file (vellumory-reading-file)) (attributes (file-attributes file))
         (size (file-attribute-size attributes)) documents)
    (when attributes
      (pcase-let* ((key (list file (file-attribute-inode-number attributes)))
                   (`(,known ,read ,table) vellumory-reading--cache))
        (unless (and (equal key known) (<= read size))
          (setq read 0 table (make-hash-table :test #'equal)))
        (when (< read size)
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file nil read size)
            ;; Whole lines only: another Emacs may be writing one.
            (goto-char (point-max))
            (delete-region (if (search-backward "\n" nil t) (1+ (point)) (point-min)) (point-max))
            (cl-incf read (buffer-size))
            (decode-coding-region (point-min) (point-max) 'utf-8-unix)
            (set-buffer-multibyte t)
            (goto-char (point-min))
            (while (not (eobp))
              (let ((next (line-beginning-position 2)))
                ;; A line a crash cut short costs itself only.
                (ignore-errors
                  (save-restriction
                    (narrow-to-region (point) (1- next))
                    (vellumory-reading--take (json-parse-buffer :object-type 'alist :null-object nil) table)))
                (goto-char next)))))
        (setq vellumory-reading--cache (list key read table))
        (maphash (lambda (_ document)
                   (when (and (vellumory-doc-p document) (vellumory-doc-file document)) (push document documents)))
                 table)
        documents))))

(defvar vellumory-reading--slow nil
  "Alist (DIRECTORY . TIME): where asking for a file took long, and when.")

(defun vellumory-reading--there-p (file)
  "Non-nil if FILE exists, or its directory did not answer in time lately.
A directory of a server that is away lets each question wait, and the
dashboard has one for every document: such a one is asked again only
after five minutes, and its files are taken to be there until then."
  (let* ((directory (file-name-directory file)) (slow (assoc directory vellumory-reading--slow)) (start (float-time)))
    (if (and slow (< (- start (cdr slow)) 300)) t
      (setq vellumory-reading--slow (delq slow vellumory-reading--slow))
      (let ((there (file-exists-p file)))
        (when (> (- (float-time) start) 0.5) (push (cons directory (float-time)) vellumory-reading--slow))
        there))))

(defun vellumory-reading-gone-p (document)
  "Non-nil if DOCUMENT's file is no longer there.
Not asked of a remote file, which would open a connection, nor of one in
an archive."
  (let ((file (vellumory-doc-file document)))
    (not (or (file-remote-p file) (string-match-p "\\.[[:alnum:]]+:[^/]" file) (vellumory-reading--there-p file)))))

(defun vellumory-reading-joined ()
  "The documents of the record, a renamed one as one document.
It is known by its contents, also by those it had before it was changed:
what was read under the old name counts for the file that is there."
  (let* ((documents (vellumory-reading-documents)) (gone (seq-filter #'vellumory-reading-gone-p documents))
         (here (seq-difference documents gone #'eq)) (left nil)
         (by-hash (make-hash-table :test #'equal)) (joined (make-hash-table :test #'equal)))
    (dolist (document here)
      (dolist (hash (cdr (vellumory-doc-hashes document))) (puthash hash (vellumory-doc-id document) by-hash)))
    ;; What a file is now says more than what another one was.
    (dolist (document here)
      (when-let* ((hash (vellumory-doc-hash document))) (puthash hash (vellumory-doc-id document) by-hash))
      (puthash (vellumory-doc-id document) document joined))
    ;; The latest name first: it may lead to one before.
    (dolist (document (cl-sort gone #'> :key (lambda (document) (or (vellumory-doc-opened document) 0))))
      (if-let* ((id (seq-some (lambda (hash) (gethash hash by-hash)) (vellumory-doc-hashes document))))
          (progn (puthash id (vellumory-reading--join (gethash id joined) document) joined)
                 (dolist (hash (vellumory-doc-hashes document))
                   (unless (gethash hash by-hash) (puthash hash id by-hash))))
        (push document left)))
    (append left (mapcar (lambda (document) (gethash (vellumory-doc-id document) joined)) here))))

(defun vellumory-reading--join (heir gone)
  "HEIR with what was read of it under the name GONE."
  (let ((joined (copy-sequence heir)))
    (setf (vellumory-doc-sittings joined)
          (sort (append (vellumory-doc-sittings heir) (vellumory-doc-sittings gone) nil)
                (lambda (a b) (> (car a) (car b)))))
    ;; What was said of it last, also that it is to go by what was read.
    (when (> (or (vellumory-doc-status-time gone) 0) (or (vellumory-doc-status-time heir) 0))
      (setf (vellumory-doc-status joined) (vellumory-doc-status gone)
            (vellumory-doc-status-time joined) (vellumory-doc-status-time gone)))
    (when (or (null (vellumory-doc-page heir))
              (> (or (vellumory-doc-page-time gone) 0) (or (vellumory-doc-page-time heir) 0)))
      (setf (vellumory-doc-page joined) (vellumory-doc-page gone)
            (vellumory-doc-page-time joined) (vellumory-doc-page-time gone)))
    joined))

;;;; What it says

(defun vellumory-reading-day (time)
  "The day TIME falls on, a number; see `vellumory-reading-day-start'."
  (require 'calendar)
  ;; By the clock, not by the hours passed: they differ when the clock is changed.
  (let ((clock (decode-time time)))
    (- (calendar-absolute-from-gregorian
        (list (decoded-time-month clock) (decoded-time-day clock) (decoded-time-year clock)))
       (if (< (decoded-time-hour clock) vellumory-reading-day-start) 1 0))))

(defun vellumory-reading-today () "Today, as `vellumory-reading-day' counts." (vellumory-reading-day (float-time)))

(defun vellumory-reading-day-time (day)
  "A time on DAY, its noon: for `format-time-string'."
  (require 'calendar)
  (pcase-let ((`(,month ,date ,year) (calendar-gregorian-from-absolute day)))
    (encode-time (list 0 0 12 date month year nil -1 nil))))

(defun vellumory-reading-seconds (read)
  "The seconds in READ, a list of (PAGE . SECONDS)."
  (cl-loop for (_ . seconds) in read sum seconds))

(defun vellumory-reading-by-page (document)
  "A hash table of the seconds each page of DOCUMENT was read for."
  (let ((table (make-hash-table)))
    (dolist (sitting (vellumory-doc-sittings document) table)
      (pcase-dolist (`(,page . ,seconds) (nth 2 sitting)) (cl-incf (gethash page table 0) seconds)))))

(defun vellumory-reading-figures (document)
  "What the record says of DOCUMENT, a property list.
:seconds in all, :read the number of pages read, :average seconds for one of
those or nil, :days the number of days, :last the time it was last read or
opened, :progress from 0 to 1, :left the seconds the rest should take or
nil, :status `new', `to-read', `reading', `finished' or `aside'."
  (let* ((sittings (vellumory-doc-sittings document)) (count (vellumory-doc-pages document))
         (page (or (vellumory-doc-page document) 0)) (page (if (> count 0) (min page count) page))
         (seconds 0) (spent 0) (read 0)
         (last (cl-loop with last = (or (vellumory-doc-opened document) 0)
                        for (_ end) in sittings do (setq last (max last end)) finally return last))
         (days (length (delete-dups (mapcar (lambda (sitting) (vellumory-reading-day (car sitting))) sittings))))
         ;; What was to be read is being read once it was read since.
         (chosen (and (not (and (eq (vellumory-doc-status document) 'to-read)
                                (> (or (vellumory-doc-page-time document) 0) (or (vellumory-doc-status-time document) 0))))
                      (vellumory-doc-status document)))
         average status)
    (maphash (lambda (_ time)
               (cl-incf seconds time)
               (when (>= time (car vellumory-reading-page-seconds)) (cl-incf read) (cl-incf spent time)))
             (vellumory-reading-by-page document))
    (when (>= read 3) (setq average (/ spent (float read))))
    (setq status (cond (chosen chosen)
                       ;; The last page after at least half of them.
                       ((and (> count 0) (= page count) (>= (* 2 read) count)) 'finished)
                       ((or sittings (> page 1)) 'reading)
                       (t 'new)))
    (list :seconds seconds :read read :average average :days days :last (and (> last 0) last) :page page
          :progress (cond ((eq status 'finished) 1.0) ((> count 0) (/ page (float count))) (t 0.0))
          :left (and average (> count 0) (not (eq status 'finished)) (* average (- count page)))
          :status status)))

(defun vellumory-reading-days (documents)
  "What was read each day of DOCUMENTS: a hash table, day → (SECONDS PAGES IDS)."
  (let ((days (make-hash-table)) (least (car vellumory-reading-page-seconds)))
    (dolist (document documents days)
      ;; A page is written down many times while it is read, and counts once a day.
      (let ((pages (make-hash-table)))
        (pcase-dolist (`(,start ,_ ,read) (vellumory-doc-sittings document))
          (let* ((day (vellumory-reading-day start))
                 (entry (or (gethash day days) (puthash day (list 0 0 nil) days))))
            (cl-incf (nth 0 entry) (vellumory-reading-seconds read))
            (pcase-dolist (`(,page . ,seconds) read) (cl-incf (gethash (+ (ash day 24) page) pages 0) seconds))
            (cl-pushnew (vellumory-doc-id document) (nth 2 entry) :test #'equal)))
        (maphash (lambda (key seconds)
                   (when (>= seconds least) (cl-incf (nth 1 (gethash (ash key -24) days)))))
                 pages)))))

(defun vellumory-reading-streaks (days)
  "The days in a row with a minute of reading in DAYS, as (NOW . LONGEST).
A day that is not over yet does not end the row."
  (let* ((read (sort (cl-loop for day being the hash-keys of days using (hash-values entry)
                              when (>= (car entry) 60) collect day)
                     #'<))
         (today (vellumory-reading-today)) (longest 0) (run 0) before)
    (dolist (day read)
      (setq run (if (eql before (1- day)) (1+ run) 1) longest (max longest run) before day))
    (cons (if (and before (>= before (1- today))) run 0) longest)))

;;;; Changing it

(defun vellumory-reading-set-status (document status)
  "Say that DOCUMENT is STATUS, a symbol, or nil to go by what was read."
  (vellumory-reading--append
   `((d . ,(vellumory-doc-id document)) (t . ,(floor (float-time))) (s . ,(if status (symbol-name status) "")))))

(defun vellumory-reading-describe (document info)
  "Keep of INFO, what the worker says of DOCUMENT, what a list of them shows."
  (let ((title (vellumory-reading--text (alist-get 'title info)))
        (author (vellumory-reading--text (alist-get 'author info))) (pages (alist-get 'pages info)))
    (vellumory-reading--append
     `((d . ,(vellumory-doc-id document)) (T . ,(or title :null)) (a . ,(or author :null))
       (k . ,(or (vellumory-reading--text (alist-get 'format info)) ""))
       ,@(and (natnump pages) (> pages 0) `((n . ,pages)))))))

;;;###autoload
(defun vellumory-reading-add (files)
  "Put FILES on the list of documents to read.
In Dired those marked, or the one on the line."
  (interactive (list (if (derived-mode-p 'dired-mode) (dired-get-marked-files)
                       (list (read-file-name "To read: " nil nil t)))))
  (require 'vellumory)
  (let ((files (mapcar (lambda (file) (if (file-remote-p file) file (file-truename file)))
                       (seq-remove #'file-directory-p (mapcar #'expand-file-name files)))))
    (unless files (user-error "No document here"))
    (unless vellumory-reading-log (user-error "Nothing is recorded: `vellumory-reading-log' is off"))
    (when-let* ((file (seq-find (lambda (file) (not (vellumory-reading--recorded-p file))) files)))
      (user-error "Not recorded, by `vellumory-reading-exclude': %s" (abbreviate-file-name file)))
    (dolist (file files)
      (let ((id (vellumory-reading-id file)))
        (vellumory-reading--append `((d . ,id) (f . ,file))
                                   `((d . ,id) (t . ,(floor (float-time))) (s . "to-read")))))
    (message "To read: %s" (if (cdr files) (format "%d documents" (length files))
                             (file-name-nondirectory (car files))))))
(declare-function dired-get-marked-files "dired" (&optional localp arg filter distinguish-one-marked error))

(defun vellumory-reading-forget (documents)
  "Delete everything the record says of DOCUMENTS, for good."
  (let ((ids (mapcar #'vellumory-doc-id documents)) (file (vellumory-reading-file)))
    (when (member (car vellumory-reading--now) ids) (setq vellumory-reading--now nil))
    (when (member (car vellumory-reading--sitting) ids) (setq vellumory-reading--sitting nil))
    (dolist (id ids) (remhash id vellumory-reading--described))
    (when (file-exists-p file)
      (let ((new (make-temp-file (concat file "-"))) (read 0) size (coding-system-for-write 'no-conversion))
        ;; What another Emacs adds meanwhile is taken along.
        (while (> (setq size (file-attribute-size (file-attributes file))) read)
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file nil read size)
            (setq read size)
            (dolist (id ids)
              (goto-char (point-min))
              (flush-lines (concat "\"d\":" (regexp-quote (json-serialize id)))))
            (write-region nil nil new t 'quiet)))
        (rename-file new file t)))))

;;;###autoload
(defun vellumory-reading-forget-all ()
  "Delete the whole record of what was read, after asking."
  (interactive)
  (require 'vellumory)
  (when (yes-or-no-p "Delete the whole record of what you read, for good? ")
    (setq vellumory-reading--now nil vellumory-reading--sitting nil vellumory-reading--cache nil)
    (clrhash vellumory-reading--described)
    ;; An empty record, not none: a new one would start with the known
    ;; documents.  Another file, for other Emacsen to see.
    (make-directory vellumory-state-directory t)
    (rename-file (make-temp-file (concat (vellumory-reading-file) "-")) (vellumory-reading-file) t)
    (vellumory-reading--append '((v . 1)))
    (message "The reading record is empty")))

(defun vellumory-reading--known-files ()
  "Local documents Emacs has seen, by its own lists: recent files and the like."
  (let ((regexp (progn (require 'vellumory-install) (vellumory--extension-regexp))) (case-fold-search t))
    (seq-uniq
     (seq-filter (lambda (file)
                   (and (stringp file) (not (file-remote-p file)) (string-match-p regexp file)))
                 (append (bound-and-true-p recentf-list) file-name-history
                         (mapcar #'car (seq-filter #'consp (bound-and-true-p save-place-alist)))
                         (and (featurep 'bookmark) (mapcar #'bookmark-get-filename bookmark-alist)))))))

(defun vellumory-reading--started-p ()
  "Non-nil if the documents known before are in the record, or were."
  (and (file-exists-p (vellumory-reading-file))
       (progn (vellumory-reading-documents) (gethash 'started (nth 2 vellumory-reading--cache)))))

(defun vellumory-reading-start (check)
  "Enter the documents already known into the record, the first time.
Reading positions were always kept, under a name that does not tell the
document's.  Of the files Emacs remembers, those with a position were read.
A position also says whether the document is confidential.  Those saved up
to 0.1.8 do not: then CHECK is called with the file, its id and a function
to call with what the worker says of the file, should it read it without a
password."
  (when (and vellumory-reading-log (not (vellumory-reading--started-p)))
    (vellumory-reading--append '((v . 1)))
    (let ((recorded (mapcar #'vellumory-doc-id (vellumory-reading-documents))))
      (dolist (file (vellumory-reading--known-files))
        (ignore-errors
          (let* ((file (file-truename (expand-file-name file))) (state (vellumory--state-file file))
                 (id (vellumory-reading-id file)))
            (when (and (not (member id recorded)) (file-exists-p state) (vellumory-reading--recorded-p file))
              (push id recorded)
              (let* ((position (with-temp-buffer (insert-file-contents state)
                                                 (json-parse-buffer :object-type 'alist :false-object nil)))
                     (page (1+ (alist-get 'page position)))
                     (time (floor (float-time (file-attribute-modification-time (file-attributes state))))))
                (cl-flet ((enter (&optional info)
                            (vellumory-reading--append `((d . ,id) (f . ,file) (p . ,page) (o . ,time)))
                            (when info (vellumory-reading-describe (make-vellumory-doc :id id) info))))
                  (pcase (assq 'confidential position)
                    ('nil (funcall check file id #'enter))
                    (`(,_ . nil) (enter))))))))))))

;;;; Taking it elsewhere

(defconst vellumory-reading--columns
  '("File" "Title" "Author" "Status" "Page" "Pages" "Pages read" "Minutes" "Days" "Last read")
  "The columns of an exported record.")

(defun vellumory-reading--row (document)
  "DOCUMENT as a list of texts, one for each of `vellumory-reading--columns'."
  (let ((figures (vellumory-reading-figures document)))
    (mapcar (lambda (value) (format "%s" (or value "")))
            (list (vellumory-doc-file document) (vellumory-doc-title document) (vellumory-doc-author document)
                  (plist-get figures :status) (plist-get figures :page) (vellumory-doc-pages document)
                  (plist-get figures :read) (round (plist-get figures :seconds) 60) (plist-get figures :days)
                  (and (plist-get figures :last) (format-time-string "%F %H:%M" (plist-get figures :last)))))))

;;;###autoload
(defun vellumory-reading-export (file)
  "Write the record of what was read to FILE, a line for each document.
Its name says how: .csv, .org (a table) or .json (with every sitting)."
  (interactive "FExport the reading record to (.csv, .org, .json): ")
  (require 'vellumory)
  (vellumory-reading-look)
  (vellumory-reading--write)
  (let ((documents (vellumory-reading-joined)) (coding-system-for-write 'utf-8-unix)
        (kind (downcase (or (file-name-extension file) ""))))
    (unless (member kind '("csv" "org" "json")) (user-error "The name must end in .csv, .org or .json"))
    (when (and (file-exists-p file) (not (yes-or-no-p (format "Overwrite %s? " file)))) (user-error "Not exported"))
    (with-temp-file file
      (pcase kind
        ("csv" (dolist (row (cons vellumory-reading--columns (mapcar #'vellumory-reading--row documents)))
                 (insert (mapconcat (lambda (cell) (concat "\"" (string-replace "\"" "\"\"" cell) "\"")) row ",")
                         "\n")))
        ("org" (insert "| " (string-join vellumory-reading--columns " | ") " |\n|"
                       (string-join (make-list (length vellumory-reading--columns) "-") "+") "|\n")
         (dolist (document documents)
           (insert "| " (mapconcat (lambda (cell) (string-replace "|" "\\vert{}" cell))
                                   (vellumory-reading--row document) " | ")
                   " |\n")))
        ("json"
         (insert
          (decode-coding-string
           (json-serialize
            (vconcat
             (mapcar
              (lambda (document)
                `((file . ,(vellumory-doc-file document)) (title . ,(or (vellumory-doc-title document) :null))
                  (author . ,(or (vellumory-doc-author document) :null)) (pages . ,(vellumory-doc-pages document))
                  (status . ,(symbol-name (plist-get (vellumory-reading-figures document) :status)))
                  (sittings
                   . ,(vconcat
                       (mapcar (pcase-lambda (`(,start ,end ,read))
                                 `((start . ,start) (end . ,end)
                                   (read . ,(vconcat (mapcar (lambda (pair) `((page . ,(car pair)) (seconds . ,(cdr pair))))
                                                             read)))))
                               (reverse (vellumory-doc-sittings document)))))))
              documents)))
           'utf-8)
          "\n"))))
    (message "Exported %d document%s to %s" (length documents) (if (cdr documents) "s" "")
             (abbreviate-file-name file))))

;;;###autoload
(defun org-dblock-write:vellumory-reading (parameters)
  "Write an Org table of what was read; PARAMETERS may have :days, by default 7."
  (require 'vellumory)
  (require 'ol)
  (vellumory-reading-look)
  (vellumory-reading--write)
  (let* ((span (or (plist-get parameters :days) 7)) (first (- (vellumory-reading-today) span -1)) (total 0) rows)
    (dolist (document (vellumory-reading-joined))
      (let ((seconds (cl-loop for (start _ read) in (vellumory-doc-sittings document)
                              when (>= (vellumory-reading-day start) first) sum (vellumory-reading-seconds read))))
        (when (>= seconds 30)
          (cl-incf total seconds)
          (push (cons seconds document) rows))))
    (insert "| Document | Page | Minutes |\n|-+-+-|\n")
    (pcase-dolist (`(,seconds . ,document) (cl-sort rows #'> :key #'car))
      (insert (format "| %s | %s/%s | %d |\n"
                      (string-replace "|" "%7C" (org-link-make-string
                                                 (concat "file:" (vellumory-doc-file document))
                                                 (string-replace "|" " " (vellumory-reading-name document))))
                      (or (vellumory-doc-page document) "") (vellumory-doc-pages document) (round seconds 60))))
    (insert (format "|-+-+-|\n| Total | | %d |" (round total 60)))
    (when (fboundp 'org-table-align) (org-table-align))))
(declare-function org-table-align "org-table" ())
(declare-function org-link-make-string "ol" (link &optional description))

(defconst vellumory-reading--no-title
  "\\`\\(?:microsoft \\(?:word\\|powerpoint\\|excel\\) - .*\\|untitled.*\\|[^ ]*\\.[[:alpha:]][[:alnum:]]\\{1,4\\}\\)\\'"
  "Matches a title that is none: a file's name, or a program's words.")

(defun vellumory-reading-name (document)
  "What to call DOCUMENT: its title, or else its file's name.
Programs often leave the name of the file they made it from as the title."
  (let ((title (vellumory-reading--text (vellumory-doc-title document))) (case-fold-search t))
    (if (and title (not (string-match-p vellumory-reading--no-title title))) title
      (file-name-nondirectory (vellumory-doc-file document)))))

(provide 'vellumory-reading)
;;; vellumory-reading.el ends here
