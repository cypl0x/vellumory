;;; vellumory-edit.el --- Reversible document edits and history -*- lexical-binding: t; -*-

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
;; Every edit goes through `vellumory edit': qpdf works on an immutable
;; snapshot, the result is checked and stored by content hash, the history
;; records it, and only then is the file replaced atomically.  Undo, redo and
;; checkout move between stored snapshots; nothing is ever deleted.
;; `vellumory-history' shows the branching history as a tree.

;;; Code:
(declare-function vellumory--report-buffer "vellumory-install" (kind file))
(declare-function vellumory--existing-directory "vellumory-install" ())
(require 'cl-lib)
(require 'subr-x)

;; Not in an Emacs built without zlib.
(declare-function zlib-decompress-region "decompress.c" (start end &optional allow-partial))
(defvar vellumory-program)
(defvar vellumory--file)
(defvar vellumory-validation-profiles)
(defvar vellumory--source-file)
(defvar vellumory--pages)
(defvar vellumory--current-page)
(defvar vellumory--password)
(defvar vellumory--signed)
(declare-function vellumory-reload "vellumory" (&optional keep))
(declare-function vellumory--document-file "vellumory" ())
(declare-function vellumory--choose "vellumory-install" (prompt collection))
(declare-function vellumory-open "vellumory" (file &optional no-select))
(declare-function vellumory-diff "vellumory-diff" (old &optional window))

(defgroup vellumory-edit nil "Reversible document edits." :group 'vellumory)

(defvar vellumory-virtual--parts)
(defvar vellumory--original-file)

(defun vellumory--gzip-p (file)
  "Non-nil if FILE begins as a gzip file does."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 2)
    (equal (buffer-string) "\x1f\x8b")))

(defun vellumory--pdf-p (file)
  "Whether FILE is a PDF, or may be one and is for the worker to try.
A PDF says so in its first kilobyte; a damaged one may not, and one
compressed with gzip, which is edited packed, does not."
  (or (not (file-readable-p file))
      (string-match-p "\\.pdf\\'" (downcase file))
      (vellumory--gzip-p file)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file nil 0 1024)
        (goto-char (point-min))
        (and (search-forward "%PDF-" nil t) t))))

(defun vellumory--edit-file ()
  "Return the local file that edits of this document change.
Signal a user error for virtual and converted documents, and for
documents not visited from a local file."
  (when (bound-and-true-p vellumory-virtual--parts)
    (user-error "A virtual document is composed from others: edit those (C-c C-c shows which)"))
  (when (bound-and-true-p vellumory--original-file)
    (user-error "%s is shown converted to PDF; its edits would not reach it"
                (file-name-nondirectory vellumory--original-file)))
  (when (bound-and-true-p vellumory--private-directory)
    (user-error "%s is decrypted or uncompressed by Emacs and only read: write a copy (%s) and edit that"
                (file-name-nondirectory buffer-file-name)
                (substitute-command-keys "\\<vellumory-mode-map>\\[vellumory-write-copy]")))
  (let ((file (or vellumory--source-file
                  (user-error "%s is remote or in an archive and only read: write a copy (%s) and edit that"
                              (file-name-nondirectory (or buffer-file-name (buffer-name)))
                              (substitute-command-keys "\\<vellumory-mode-map>\\[vellumory-write-copy]")))))
    (unless (vellumory--pdf-p file)
      (user-error "%s is not a PDF: Vellumory shows it, but highlights, notes and other edits are made in PDF files only"
                  (file-name-nondirectory file)))
    ;; An edit replaces the file by a new one written beside it.
    (unless (and (file-writable-p file) (file-writable-p (file-name-directory file)))
      (user-error "%s or its folder is read-only: write a copy (%s) and edit that"
                  (file-name-nondirectory file)
                  (substitute-command-keys "\\<vellumory-mode-map>\\[vellumory-write-copy]")))
    file))

(defun vellumory-write-copy (file)
  "Write a copy of this document to FILE and visit it, to edit that one.
For a document that cannot be changed where it is: its file or its folder
is read-only.  The copy is writable, and of a gzip-compressed document it
is the PDF itself, uncompressed."
  (interactive
   (list (read-file-name "Write a copy to: " nil nil nil
                         ;; Named after the document, not after a copy of it in the cache.
                         ;; Of paper.pdf.gz or paper.pdf.gpg that is paper-copy.pdf.
                         (concat (file-name-base (string-remove-suffix
                                                  ".pdf" (file-name-base (vellumory--document-file))))
                                 "-copy.pdf"))))
  (let ((source (or vellumory--source-file vellumory--file)))
    (when (file-directory-p file)
      (setq file (expand-file-name (concat (file-name-base (vellumory--document-file)) ".pdf") file)))
    (if (vellumory--gzip-p source)
        (progn
          (when (and (file-exists-p file)
                     (not (yes-or-no-p (format "File %s already exists; overwrite? " file))))
            (user-error "Not written"))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally source)
            (unless (and (fboundp 'zlib-available-p) (zlib-available-p)
                         (zlib-decompress-region (point-min) (point-max)))
              (user-error "%s could not be uncompressed" (file-name-nondirectory source)))
            (let ((coding-system-for-write 'no-conversion))
              (write-region nil nil file nil 'silent))))
      (copy-file source file 1))
    (set-file-modes file (logior (file-modes file) #o200))
    (find-file file)))

(defun vellumory--read-file ()
  "Return the local PDF that commands only reading this document read.
Unlike `vellumory--edit-file', a read-only file is fine: extracting or
exporting never changes it."
  (or vellumory--source-file vellumory--file
      (user-error "Only documents read from a local file can be exported")))

;;;; Marked pages, for export

(defvar-local vellumory--marked-pages nil "Pages (one-based) marked for export, in order.")

(declare-function vellumory--thumbnail-show-marks "vellumory-thumbnails" ())

(defun vellumory--marks-changed ()
  "Show the marks in the page previews and say how many there are."
  (when (fboundp 'vellumory--thumbnail-show-marks) (vellumory--thumbnail-show-marks))
  (message "%s" (if vellumory--marked-pages
                    (format "Marked for export: %s (%s exports them)"
                            (mapconcat #'number-to-string vellumory--marked-pages ", ")
                            (substitute-command-keys "\\[vellumory-export-marked-pages]"))
                  "No pages marked")))

;;;###autoload
(defun vellumory-mark-page (&optional page)
  "Mark PAGE (one-based; the current page by default) for export, or unmark it."
  (interactive)
  (let ((page (or page (1+ (or vellumory--current-page 0)))))
    (setq vellumory--marked-pages
          (if (memq page vellumory--marked-pages) (delq page vellumory--marked-pages)
            (sort (cons page vellumory--marked-pages) #'<)))
    (vellumory--marks-changed)))

;;;###autoload
(defun vellumory-unmark-all ()
  "Clear every page mark."
  (interactive)
  (setq vellumory--marked-pages nil)
  (vellumory--marks-changed))

(defun vellumory--export-default (pages)
  "A file name beside the document for an export of PAGES."
  (let ((file (vellumory--read-file)))
    (expand-file-name (format "%s-p%s.pdf" (file-name-base file)
                              (mapconcat #'number-to-string pages "_"))
                      (file-name-directory file))))

(defun vellumory--cli-reading (command args callback &optional buffer failure)
  "Run COMMAND with ARGS on this document, with its password if it has one.
The password goes through standard input.  CALLBACK, BUFFER and FAILURE are
as for `vellumory--cli'."
  (if (member vellumory--password '(nil ""))
      (vellumory--cli (cons command args) callback buffer nil failure)
    (vellumory--cli `(,command "--password-stdin" ,@args) callback buffer vellumory--password failure)))

(defun vellumory--overwrite (output)
  "The worker's argument to replace OUTPUT, as a list; nil for a new file.
Signal a user error if OUTPUT exists and is to stay."
  (when (file-exists-p output)
    (unless (yes-or-no-p (format "%s exists.  Replace it%s? " (abbreviate-file-name output)
                                 (if (vellumory--pdf-p output) " (it stays in its history)" "")))
      (user-error "Nothing written"))
    (list "--overwrite")))

(defun vellumory--extract (range output)
  "Write the pages RANGE names, as qpdf understands it, to a new document OUTPUT."
  (let ((output (expand-file-name output)))
    (vellumory--cli-reading "extract" `(,@(vellumory--overwrite output) ,(vellumory--read-file) ,range ,output)
                            (lambda (_)
                              (when (y-or-n-p (format "Wrote %s.  Open it? " (abbreviate-file-name output)))
                                (vellumory-open output))))))

(defun vellumory--export (pages output)
  "Write PAGES (one-based) of this document to a new document OUTPUT."
  (vellumory--extract (mapconcat #'number-to-string pages ",") output))

;;;###autoload
(defun vellumory-export-page (page output)
  "Write PAGE (one-based; the current page) to a new document OUTPUT."
  (interactive
   (let ((page (1+ (or vellumory--current-page 0))))
     (list page (read-file-name (format "Export page %d to: " page) nil nil nil
                                (file-name-nondirectory (vellumory--export-default (list page)))))))
  (vellumory--export (list page) output))

;;;###autoload
(defun vellumory-export-marked-pages (output)
  "Write the pages marked for export to a new document OUTPUT, in page order."
  (interactive
   (progn (unless vellumory--marked-pages
            (user-error "No pages marked (%s marks one)" (substitute-command-keys "\\[vellumory-mark-page]")))
          (list (read-file-name (format "Export pages %s to: "
                                        (mapconcat #'number-to-string vellumory--marked-pages ", "))
                                nil nil nil (file-name-nondirectory (vellumory--export-default vellumory--marked-pages))))))
  (vellumory--export vellumory--marked-pages output))

;;;; Printing

(defcustom vellumory-print-program "lp"
  "The program that prints: CUPS's lp, on Linux and macOS alike.
It is called as PROGRAM [ARGUMENT]... [-d PRINTER] [-n COPIES] [-P PAGES]
-t TITLE [-o OPTION]... -- FILE."
  :type 'string :group 'vellumory)

(defcustom vellumory-print-arguments nil
  "Arguments for `vellumory-print-program' that come before the others.
For example \"-h\" and a server, or \"-U\" and a user name."
  :type '(repeat string) :group 'vellumory)

(defcustom vellumory-print-options nil
  "Job options for every print, each NAME=VALUE as lp's -o takes it.
For example \"sides=two-sided-long-edge\" prints on both sides, \"media=a4\"
on A4 paper."
  :type '(repeat string) :group 'vellumory)

(defun vellumory--printers ()
  "The printers CUPS offers, its default first; nil without lpstat."
  (when (executable-find "lpstat")
    (let ((default (with-temp-buffer
                     (when (zerop (call-process "lpstat" nil t nil "-d"))
                       (and (string-match ": *\\([^ \n]+\\)" (buffer-string)) (match-string 1 (buffer-string))))))
          (all (with-temp-buffer
                 (when (zerop (call-process "lpstat" nil t nil "-e"))
                   (split-string (buffer-string) "\n" t)))))
      (delete-dups (delq nil (cons default all))))))

(defun vellumory--page-list (pages)
  "PAGES, one-based and ascending, as lp's page list: ranges joined by commas."
  (let (ranges)
    (dolist (page pages)
      (if (and ranges (= page (1+ (cdar ranges)))) (setcdr (car ranges) page) (push (cons page page) ranges)))
    (mapconcat (lambda (range) (if (= (car range) (cdr range)) (number-to-string (car range))
                                 (format "%d-%d" (car range) (cdr range))))
               (nreverse ranges) ",")))

(defun vellumory--print-file ()
  "The PDF to print: this document's file, or its conversion to PDF."
  (let ((file (vellumory--read-file)))
    (unless (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally file nil 0 1024)
              (search-forward "%PDF-" nil t))
      (user-error "Only PDF documents print: %s is not one" (file-name-nondirectory file)))
    file))

(defun vellumory--read-print-pages ()
  "Read the pages to print: all, this page, the marked ones, or a list."
  (let* ((current (1+ (or vellumory--current-page 0)))
         (choices `(("all" . nil) (,(format "this page (%d)" current) . (,current))
                    ,@(and vellumory--marked-pages
                           `((,(format "the marked pages (%s)" (vellumory--page-list vellumory--marked-pages))
                              . ,vellumory--marked-pages)))))
         (answer (completing-read "Pages (all, this page, marked, or such as 1-4,7): " choices nil nil nil nil
                                  "all")))
    (if-let* ((choice (assoc answer choices))) (cdr choice)
      (sort (delete-dups (vellumory--parse-pages answer)) #'<))))

;;;###autoload
(defun vellumory-print (printer pages copies)
  "Print PAGES (one-based, ascending; nil: all) of this document on PRINTER.
COPIES of it.  Interactively, choose the printer (CUPS's default first) and
the pages: all, this page, the marked pages, or a list such as 1-4,7.  A
numeric prefix argument gives the copies.  `vellumory-print-options' holds
options for every job, such as printing on both sides."
  (interactive
   (progn
     (vellumory--print-file)
     (unless (executable-find vellumory-print-program)
       (user-error "No %s to print with: install CUPS, or set `vellumory-print-program'" vellumory-print-program))
     (let ((printers (vellumory--printers)))
       (list (and printers (completing-read (format-prompt "Printer" (car printers)) printers nil t nil nil
                                            (car printers)))
             (vellumory--read-print-pages)
             (prefix-numeric-value current-prefix-arg)))))
  (let ((file (vellumory--print-file))
        (output (generate-new-buffer " *vellumory-print*")))
    (make-process
     :name "vellumory-print" :buffer output :noquery t :connection-type 'pipe
     :command `(,vellumory-print-program ,@vellumory-print-arguments ,@(and printer (list "-d" printer))
                ,@(and copies (> copies 1) (list "-n" (number-to-string copies)))
                ,@(and pages (list "-P" (vellumory--page-list pages)))
                "-t" ,(file-name-nondirectory file)
                ,@(mapcan (lambda (option) (list "-o" option)) vellumory-print-options)
                "--" ,file)
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (let ((said (with-current-buffer output (string-trim (buffer-string)))))
           (kill-buffer output)
           (message "%s" (if (zerop (process-exit-status process))
                             (format "Printing %s%s%s: %s" (if pages (format "pages %s" (vellumory--page-list pages)) "all pages")
                                     (if printer (format " on %s" printer) "")
                                     (if (and copies (> copies 1)) (format ", %d copies" copies) "")
                                     said)
                           (format "Vellumory: %s failed: %s" vellumory-print-program said)))))))))

(defun vellumory-edit--explain (failure)
  "FAILURE, a worker's error text, in plain words when its cause is known.
A worker older than the Lisp does not know the newer operations, as
after `vellumory-download-worker' fell back to an earlier release.  An
error of the system names a file: a program when it is a bare name."
  (cond
   ((not (stringp failure)) failure)
   ((string-match-p "\\`unknown operation " failure)
    (concat failure ": this worker program is older than the Lisp.  M-x vellumory-download-worker gets this version's when its release has one for this system; the README says how to build it"))
   ((string-search "zopfli support is not enabled" failure)
    "This qpdf is built without Zopfli, which this compression needs; `vellumory-compress' works without it")
   ((equal failure "no objects found") "This is not a PDF, or it is damaged beyond repair")
   ((string-match "\\`\\([^\n]*?\\) (error code: \\([0-9]+\\)[^\n]*)\n  file: \\(.+\\)\\'" failure)
    (let* ((what (match-string 1 failure)) (code (string-to-number (match-string 2 failure)))
           (name (match-string 3 failure))
           ;; Written beside the document first, under a name of its own.
           (file (abbreviate-file-name (replace-regexp-in-string "\\.\\(?:vellumory\\|pending\\)-[0-9-]+\\'" "" name))))
      (cond ((and (= code 2) (not (string-search "/" name)))
             (format "The program %s is not installed, or not in Emacs's PATH; M-x vellumory-doctor says more" name))
            ((= code 2) (format "No such file: %s" file))
            ((memq code '(1 13)) (format "No permission for %s" file))
            ((= code 28) (format "The disk is full: %s was not written" file))
            ((= code 30) (format "The file system is read-only: %s was not written" file))
            (t (format "%s: %s" what file)))))
   (t failure)))

;;;; Long runs: shown in the mode line, and stopped on request

(defvar vellumory--runs nil "The processes of `vellumory--cli' now running, newest first.")
(defvar vellumory--runs-timer nil "Shows the runs' time each second while one is long.")
(defconst vellumory--run-shown-after 2 "Seconds after which a run is shown.")

(defun vellumory--run-label (args input)
  "What a run with ARGS and INPUT is doing, in a word or two."
  (pcase (car args)
    ("edit" (let ((json (if (equal (nth 2 args) "-") input (nth 2 args))))
              (pcase (ignore-errors (alist-get 'op (json-parse-string json :object-type 'alist)))
                ("ocr" "Recognizing text") ("fix-metadata" "Repairing metadata") ((or "compress" "compress-more") "Compressing") ("linearize" "Linearizing")
                (_ "Editing"))))
    ((or "validate" "batch-validate" "preflight") "Validating")
    ("merge" "Merging") ("split" "Splitting") ("extract" "Extracting pages") ("diff" "Comparing")
    (_ "Working")))

(defun vellumory--runs-of (buffer)
  "The runs started for BUFFER, newest first."
  (seq-filter (lambda (run) (eq (process-get run 'vellumory-buffer) buffer)) vellumory--runs))

(defun vellumory--run-age (run)
  "Seconds since RUN began."
  (- (float-time) (process-get run 'vellumory-start)))

(defun vellumory--run-line ()
  "The mode line's text on this buffer's long runs, or nil without one."
  (when-let* ((runs (seq-filter (lambda (run) (>= (vellumory--run-age run) vellumory--run-shown-after))
                                (vellumory--runs-of (current-buffer)))))
    (concat " " (mapconcat (lambda (run)
                             (let ((seconds (floor (vellumory--run-age run))))
                               ;; The time first: a narrow mode line cuts the end.
                               (format "%d:%02d %s" (/ seconds 60) (% seconds 60)
                                       (process-get run 'vellumory-label))))
                           runs ", "))))

(defconst vellumory--run-construct '(:eval (vellumory--run-line)))

(defun vellumory--show-runs ()
  "Show the runs that have become long, and the time of those that are."
  (dolist (run vellumory--runs)
    (let ((buffer (process-get run 'vellumory-buffer)))
      (when (and (buffer-live-p buffer) (>= (vellumory--run-age run) vellumory--run-shown-after))
        (with-current-buffer buffer
          (unless (process-get run 'vellumory-shown)
            (process-put run 'vellumory-shown t)
            ;; Quitting Emacs now would lose what the run is about to write.
            (when (process-get run 'vellumory-writes) (set-process-query-on-exit-flag run t))
            (unless mode-line-process (setq-local mode-line-process vellumory--run-construct))
            (unless (active-minibuffer-window)
              (process-put run 'vellumory-said
                           (message "%s…  %s stops it" (process-get run 'vellumory-label)
                                    (substitute-command-keys "\\[vellumory-stop-running]")))))
          (force-mode-line-update))))))

(defun vellumory--run-began (run buffer args input)
  "Note that RUN, with ARGS and INPUT, began for BUFFER."
  (process-put run 'vellumory-buffer buffer)
  (process-put run 'vellumory-start (float-time))
  (process-put run 'vellumory-label (vellumory--run-label args input))
  (process-put run 'vellumory-writes (member (car args) '("edit" "merge" "split" "extract")))
  (push run vellumory--runs)
  (unless (timerp vellumory--runs-timer)
    (setq vellumory--runs-timer (run-with-timer 1 1 #'vellumory--show-runs))))

(defun vellumory--run-ended (run)
  "Note that RUN ended."
  (setq vellumory--runs (delq run vellumory--runs))
  ;; The echo area would go on saying that it runs.
  (when-let* ((said (process-get run 'vellumory-said)))
    (when (equal (current-message) said) (message nil)))
  (unless vellumory--runs
    (when (timerp vellumory--runs-timer) (cancel-timer vellumory--runs-timer))
    (setq vellumory--runs-timer nil))
  (let ((buffer (process-get run 'vellumory-buffer)))
    (when (and (buffer-live-p buffer) (not (vellumory--runs-of buffer)))
      (with-current-buffer buffer
        (when (eq mode-line-process vellumory--run-construct)
          (kill-local-variable 'mode-line-process)
          (force-mode-line-update))))))

(defun vellumory-stop-running ()
  "Stop the program running for this document: OCR, validation, an edit.
Started from elsewhere, choose among all that run.  The programs are
interrupted, so they remove their temporary files; what does not end
within 5 seconds is killed.  An edit replaces the document only when it is
complete: stopped before, it leaves it as it was."
  (interactive)
  (let* ((all (seq-filter #'process-live-p vellumory--runs))
         (runs (or (seq-filter #'process-live-p (vellumory--runs-of (current-buffer))) all)))
    (unless runs (user-error "Nothing is running"))
    (let* ((names (mapcar (lambda (run)
                            (cons (format "%s: %s, %d s" (process-get run 'vellumory-label)
                                          (buffer-name (process-get run 'vellumory-buffer))
                                          (vellumory--run-age run))
                                  run))
                          runs))
           (run (if (cdr names) (cdr (assoc (completing-read "Stop: " names nil t) names)) (car runs))))
      (process-put run 'vellumory-stopped t)
      (when (process-live-p run)
        (interrupt-process run)
        (run-with-timer 5 nil (lambda () (when (process-live-p run) (delete-process run))))))))

(defun vellumory--cli (args callback &optional buffer input failure)
  "Run the worker executable with ARGS; call CALLBACK with its parsed JSON.
Errors are reported as messages, and to FAILURE when given: a function
of the error's text, for callers that show a result somewhere or have
more to do.  BUFFER receives the reload afterwards.  INPUT, when given,
is written to the process's standard input."
  (let* ((output (generate-new-buffer " *vellumory-cli*"))
         ;; Each run its own: concurrent commands must not mix their errors.
         (errors-buffer (generate-new-buffer " *vellumory-cli-errors*"))
         (source (or buffer (current-buffer)))
         (process
          (let ((default-directory (vellumory--existing-directory))
                ;; What is written of a document Emacs decrypted goes with it.
                (process-environment
                 (if (bound-and-true-p vellumory--private-directory)
                     (cons (concat "XDG_CACHE_HOME=" vellumory--private-directory) process-environment)
                   process-environment)))
            (make-process
             :name "vellumory-cli" :buffer output :command (cons vellumory-program args)
             :connection-type 'pipe :noquery t :stderr errors-buffer
             :sentinel
             (lambda (process _event)
               (unless (process-live-p process)
                 (vellumory--run-ended process)
                 ;; Standard error is a pipe of its own and can end after
                 ;; the program: wait for the rest of what it said.
                 (let ((pipe (get-buffer-process errors-buffer)) (deadline (+ (float-time) 2)))
                   (while (and pipe (process-live-p pipe) (< (float-time) deadline))
                     (accept-process-output pipe 0.05)))
                 (let* ((ok (zerop (process-exit-status process)))
                        (text (with-current-buffer output (string-trim (buffer-string))))
                        (errors (with-current-buffer errors-buffer (string-trim (buffer-string))))
                        ;; The JSON is the last line: MuPDF may warn before it.
                        (json (ignore-errors
                                (json-parse-string (car (last (split-string (if ok text errors) "\n" t)))
                                                   :object-type 'alist :array-type 'array
                                                   :null-object nil :false-object nil))))
                   (kill-buffer output)
                   (when (buffer-live-p errors-buffer) (kill-buffer errors-buffer))
                   (if ok
                       (when (buffer-live-p source)
                         (with-current-buffer source (funcall callback json)))
                     (let ((said (if (process-get process 'vellumory-stopped)
                                     (concat (process-get process 'vellumory-label) ": stopped")
                                   (vellumory-edit--explain (or (alist-get 'error json) errors text)))))
                       (message "Vellumory: %s" said)
                       (when (and failure (buffer-live-p source))
                         (with-current-buffer source (funcall failure (format "%s" said)))))))))))))
    ;; Its default sentinel would write "Process … finished" after the
    ;; program's last line, which is the JSON read above.
    (when-let* ((pipe (get-buffer-process errors-buffer))) (set-process-sentinel pipe #'ignore))
    (vellumory--run-began process source args input)
    (when input
      (process-send-string process input)
      (process-send-eof process))
    process))

(defun vellumory--after-edit (result)
  "Reload the document and its history buffers, then report RESULT.
RESULT says whether the edit changed the document and names the state
it led to."
  (vellumory-reload t)
  (vellumory--history-refresh-buffers)
  (when (fboundp 'vellumory--annotation-list-refresh-buffers) (vellumory--annotation-list-refresh-buffers))
  (when (fboundp (quote vellumory--details-refresh-buffers)) (vellumory--details-refresh-buffers))
  (let ((node (alist-get 'node result)))
    ;; Never the format string itself: a label may hold a % sign (an opacity, a file name).
    (message "%s" (if (alist-get 'changed result)
                      (format "%s · state %d (undo with %s)" (alist-get 'label node) (alist-get 'index node)
                              (substitute-command-keys "\\[vellumory-undo]"))
                    "Already in that state"))))

(defun vellumory--edit (operation &optional failure success)
  "Apply OPERATION (an alist) to the visited document.
Operations carrying passwords go through standard input, never the command
line, which other users can read.  FAILURE, when given, is called with the
error's text in the document's buffer should the edit fail; SUCCESS without
arguments once it is recorded."
  (let* ((file (vellumory--edit-file))
         ;; The worker edits a document that needs a password with it, and
         ;; the result needs the same one.
         (operation (if (or (member vellumory--password '(nil "")) (assq 'password operation)) operation
                      (append operation `((password . ,vellumory--password)))))
         (json (json-serialize operation))
         (done (lambda (result)
                 (vellumory--after-edit result)
                 (when success (funcall success)))))
    ;; Every edit rewrites the file, which invalidates digital signatures.
    (when (and (> vellumory--signed 0)
               (not (yes-or-no-p
                     (format "%s is digitally signed; this edit invalidates %s (the signed version stays in the history).  Edit? "
                             (file-name-nondirectory file)
                             (if (= vellumory--signed 1) "its signature" (format "its %d signatures" vellumory--signed))))))
      (user-error "Not edited"))
    (if (seq-some (lambda (key) (assq key operation)) '(user owner password file-password))
        (vellumory--cli (list "edit" file "-") done nil json failure)
      (vellumory--cli (list "edit" file json) done nil nil failure))))

(defun vellumory--record-form (operation source)
  "Record OPERATION, made in this form, in the document of buffer SOURCE.
The form closes once that is done.  Refused, it stays as it was filled in."
  (unless (buffer-live-p source) (user-error "The document has been closed"))
  (let ((form (current-buffer)))
    (with-current-buffer source
      (vellumory--edit operation nil
                       (lambda ()
                         (when (buffer-live-p form)
                           (if-let* ((window (get-buffer-window form t))) (quit-window t window)
                             (kill-buffer form))))))))

;;;###autoload
(defun vellumory-stamp (file pages &optional under)
  "Draw the first page of FILE over PAGES, a qpdf page range such as 1-z.
With a prefix argument UNDER, draw it beneath them (a letterhead or
watermark behind the text)."
  (interactive (list (read-file-name "Stamp with the first page of: " nil nil t)
                     (read-string "On pages (1-z: all, 2-z, 1,3,5): " "1-z")
                     current-prefix-arg))
  (vellumory--edit `((op . "stamp") (file . ,(expand-file-name file)) (under . ,(if under t :false))
                     (pages . ,pages))))

(defun vellumory--read-modify-permission ()
  "Read what may be changed in an encrypted document.
One of qpdf's levels, each with all below it, or single permissions joined
by +, which the levels cannot say."
  (let ((level (completing-read
                "Changes allowed: "
                '("all" "annotate" "form" "assembly" "none" "single permissions") nil t nil nil "all")))
    (if (not (equal level "single permissions")) level
      (let ((parts (delete-dups
                    (completing-read-multiple "Allow (separated by commas): "
                                              '("assembly" "form" "annotate" "other") nil t))))
        (if parts (string-join parts "+") "none")))))

;;;###autoload
(defun vellumory-encrypt (user owner print modify extract &optional readable-metadata)
  "Encrypt with AES-256.  USER opens the document (empty: no password to open);
OWNER is needed to change the permissions PRINT, MODIFY and EXTRACT.
MODIFY is a level, each with all below it: all, annotate (annotations,
forms and assembly), form (forms and assembly), assembly or none.  Or it
is single permissions joined by +, of assembly, form, annotate and other:
\"form+annotate\" allows forms and annotations and no assembly.
Neither password is recorded in the history.
With a prefix argument, READABLE-METADATA, the title and the other metadata
in XMP stay readable without the password, so that a search can find them."
  (interactive (list (read-passwd "Password to open (empty for none): " t)
                     (read-passwd "Password to change permissions: " t)
                     (completing-read "Printing: " '("full" "low" "none") nil t nil nil "full")
                     (vellumory--read-modify-permission)
                     (y-or-n-p "Allow copying text and images? ")
                     current-prefix-arg))
  (vellumory--edit-password user
                            `((op . "encrypt") (user . ,user) (owner . ,owner) (print . ,print)
                              (modify . ,modify) (extract . ,(if extract t :false))
                              (readable-metadata . ,(if readable-metadata t :false)))))

;;;###autoload
(defun vellumory-copy-encryption (file password)
  "Encrypt this document as FILE is, which PASSWORD opens.
It gets the same passwords, permissions and method; PASSWORD, which is not
recorded, opens it from then on."
  (interactive (let ((file (read-file-name "Encrypt as this document is: " nil nil t)))
                 (list file (read-passwd (format "Password of %s (empty for none): " (file-name-nondirectory file))))))
  (vellumory--edit-password password
                            `((op . "copy-encryption") (file . ,(expand-file-name file))
                              (file-password . ,password))))

(defun vellumory--edit-password (password operation)
  "Apply OPERATION, after which PASSWORD opens the document (empty for none)."
  ;; The reader reopens the result with the password, which it has before
  ;; the edit ends: the changed file may be noticed first.  Should the edit
  ;; be refused or fail, the document keeps the one it had.
  (let* ((before vellumory--password) (buffer (current-buffer)) done
         (new (and (not (string-empty-p password)) password)))
    (setq vellumory--password new)
    (unwind-protect
        (progn
          ;; With what opens the document as it is now.
          (vellumory--edit (append operation `((password . ,(or before ""))))
                           (lambda (_said)
                             (when (equal vellumory--password new) (setq vellumory--password before))))
          (setq done t))
      (unless done
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (setq vellumory--password before)))))))

;;;###autoload
(defun vellumory-decrypt (password)
  "Remove encryption, given PASSWORD (to open, or the owner's)."
  (interactive (list (or vellumory--password (read-passwd "Password: "))))
  (vellumory--edit `((op . "decrypt") (password . ,password))))

(defun vellumory--parse-pages (spec)
  "Pages in SPEC such as \"1-3,7,9-8\", in order, one-based."
  (let ((count (length vellumory--pages)) pages)
    (dolist (part (split-string spec "[, ]+" t) (nreverse pages))
      (if (string-match "\\`\\([0-9]+\\|z\\)\\(?:-\\([0-9]+\\|z\\)\\)?\\'" part)
          (let* ((value (lambda (s) (if (equal s "z") count (string-to-number s))))
                 (from (funcall value (match-string 1 part)))
                 (to (if (match-string 2 part) (funcall value (match-string 2 part)) from)))
            (dolist (page (if (<= from to) (number-sequence from to) (number-sequence from to -1)))
              (unless (<= 1 page count) (user-error "Page %d is outside 1–%d" page count))
              (push page pages)))
        (user-error "Not a page range: %s" part)))))

(defun vellumory--read-pages (prompt)
  "Read one-based pages with PROMPT; the default is the current page."
  (let ((current (number-to-string (1+ (or vellumory--current-page 0)))))
    (vellumory--parse-pages (read-string (format "%s (e.g. 1-3,7, default %s): " prompt current)
                                         nil nil current))))

(defun vellumory--pages-arg (arg prompt)
  "Return one-based pages: read with PROMPT when ARG, else the current page."
  (if arg (vellumory--read-pages prompt) (list (1+ (or vellumory--current-page 0)))))

;;;###autoload
(defun vellumory-rotate-pages (&optional arg)
  "Rotate the current page clockwise; with ARG, pages read from the minibuffer."
  (interactive "P")
  (vellumory--edit `((op . "rotate") (pages . ,(vconcat (vellumory--pages-arg arg "Rotate pages")))
                     (degrees . 90))))

;;;###autoload
(defun vellumory-rotate-pages-counterclockwise (&optional arg)
  "Rotate the current page counterclockwise; with ARG, read pages."
  (interactive "P")
  (vellumory--edit `((op . "rotate") (pages . ,(vconcat (vellumory--pages-arg arg "Rotate pages")))
                     (degrees . -90))))

;;;###autoload
(defun vellumory-delete-pages (&optional arg)
  "Delete the current page; with ARG, pages read from the minibuffer.
The deleted pages remain in the history and come back with undo."
  (interactive "P")
  (let* ((doomed (vellumory--pages-arg arg "Delete pages"))
         (kept (cl-loop for page from 1 to (length vellumory--pages)
                        unless (memq page doomed) collect page)))
    (unless kept (user-error "A document needs at least one page"))
    (vellumory--edit `((op . "select") (pages . ,(vconcat kept))))))

;;;###autoload
(defun vellumory-keep-pages (spec)
  "Keep only the pages in SPEC, in that order: reorder, delete or duplicate."
  (interactive (list (read-string "Keep pages in this order (e.g. 3,1-2): ")))
  (vellumory--edit `((op . "select") (pages . ,(vconcat (vellumory--parse-pages spec))))))

;;;###autoload
(defun vellumory-move-page (to)
  "Move the current page so that it becomes page TO."
  (interactive (list (read-number "Move this page to position: " (1+ (or vellumory--current-page 0)))))
  (let* ((count (length vellumory--pages)) (from (1+ (or vellumory--current-page 0)))
         (others (delq from (number-sequence 1 count))))
    (unless (<= 1 to count) (user-error "Position outside 1–%d" count))
    (vellumory--edit `((op . "select") (pages . ,(vconcat (append (seq-take others (1- to)) (list from)
                                                                 (seq-drop others (1- to)))))))))

;;;###autoload
(defun vellumory-append-documents (files)
  "Append the pages of FILES to this document."
  (interactive (list (list (read-file-name "Append document: " nil nil t))))
  (vellumory--edit `((op . "append") (files . ,(vconcat (mapcar #'expand-file-name files))))))

;;;###autoload
(defun vellumory-interleave-documents (files &optional reverse group)
  "Interleave this document's pages with those of FILES.
A page of this document, then one of each file, and so on: the way to
join the front and back sides of a stack scanned in two passes.  With
REVERSE (a prefix argument), take the files' pages from the last one,
for back sides scanned without turning the stack over.  GROUP, one by
default, is how many pages to take at a time.  Pages left over when a
document is shorter follow at the end."
  (interactive (list (list (read-file-name "Interleave with document: " nil nil t))
                     current-prefix-arg))
  (vellumory--edit `((op . "interleave") (files . ,(vconcat (mapcar #'expand-file-name files)))
                     (group . ,(or group 1)) (reverse . ,(if reverse t :false)))))

;;;###autoload
(defun vellumory-compress ()
  "Compress losslessly: object streams and maximum Flate recompression."
  (interactive) (vellumory--edit '((op . "compress"))))

;;;###autoload
(defun vellumory-compress-more ()
  "Compress losslessly as `vellumory-compress' does, but smaller and slowly.
Zopfli searches for the shortest streams, which takes some hundred times
longer.  The mode line shows it while it runs, and `vellumory-stop-running'
stops it."
  (interactive) (vellumory--edit '((op . "compress-more"))))

(defconst vellumory-transformations
  '(("Flatten annotations and form fields into the pages" . "flatten-annotations")
    ("Turn page rotation into page content" . "flatten-rotation")
    ("Generate the appearances of form fields" . "generate-appearances")
    ("Join each page's content streams into one" . "coalesce-contents")
    ("Turn inline images into image objects" . "externalize-inline-images")
    ("Remove encryption, signature and permission restrictions" . "remove-restrictions")
    ("Remove the information dictionary" . "remove-info")
    ("Remove the XMP metadata" . "remove-xmp")
    ("Remove the interactive form" . "remove-form")
    ("Remove the structure tree (tags)" . "remove-structure")
    ("Recompress images as JPEG where smaller (lossy)" . "optimize-images"))
  "Transformations of a whole document that qpdf offers: label and name.")

;;;###autoload
(defun vellumory-transform (kind)
  "Apply one of qpdf's transformations of the whole document, KIND.
Flatten annotations or rotation, generate form appearances, remove the
form, the tags, the metadata or the restrictions, and others (see
`vellumory-transformations').  Like every edit it is recorded, and undo
brings back the document as it was."
  (interactive
   (list (cdr (assoc (vellumory--choose "Transform: " vellumory-transformations)
                     vellumory-transformations))))
  (unless (rassoc kind vellumory-transformations) (user-error "No transformation named %s" kind))
  (vellumory--edit `((op . "transform") (kind . ,kind))))

;;;###autoload
(defun vellumory-recompress-images (quality smallest)
  "Recompress images as JPEG of QUALITY, 0 to 100, where that is smaller.
Images narrower or lower than SMALLEST pixels stay as they are.  This loses
detail, also in images that are JPEG already; undo brings it back."
  (interactive (vellumory--read-image-quality))
  (vellumory--edit `((op . "recompress-images") (quality . ,quality) (smallest . ,smallest))))

(defun vellumory--read-image-quality ()
  "Read the arguments of `vellumory-recompress-images'."
  (let ((quality (read-number "JPEG quality (0 to 100): " 75)))
    (unless (and (natnump quality) (<= quality 100)) (user-error "The quality is a whole number from 0 to 100"))
    (let ((smallest (read-number "Leave images smaller than this many pixels: " 128)))
      (unless (natnump smallest) (user-error "The size is a whole number of pixels"))
      (list quality smallest))))

;;;; qpdf with options of one's own

(defvar vellumory--qpdf-options nil
  "What qpdf's help lists, once asked for: an alist for each option.")

(defvar vellumory--qpdf-history nil "Options given to `vellumory-qpdf'.")

(defun vellumory--qpdf-options ()
  "The options of the installed qpdf, each an alist, or nil.
Each has its `option', what it is `about', and whether it `reports' and
is `offered' for edits."
  (or vellumory--qpdf-options
      (setq vellumory--qpdf-options
            (with-temp-buffer
              (when (eql 0 (let ((default-directory (vellumory--existing-directory)))
                             (ignore-errors (call-process vellumory-program nil '(t nil) nil "qpdf-options"))))
                (goto-char (point-min))
                (ignore-errors (json-parse-buffer :object-type 'alist :array-type 'list :false-object nil)))))))

(defun vellumory--qpdf-option-at-point ()
  "Complete a qpdf option before point, for `completion-at-point-functions'."
  (let ((start (save-excursion (skip-chars-backward "^ \t\n" (minibuffer-prompt-end)) (point))))
    (when (eq (char-after start) ?-)
      (let ((options (seq-filter (lambda (option) (or (alist-get 'offered option) (alist-get 'reports option)))
                                 (vellumory--qpdf-options))))
        (list start (point) (mapcar (lambda (option) (alist-get 'option option)) options)
              :annotation-function
              (lambda (name)
                (when-let* ((option (seq-find (lambda (option) (equal (alist-get 'option option) name)) options)))
                  (concat "  " (alist-get 'about option))))
              :exclusive 'no)))))

(defun vellumory--read-qpdf-options ()
  "Read options for qpdf as in a shell, completing them and file names."
  (let ((line (minibuffer-with-setup-hook
                  (:append (lambda ()
                             (add-hook 'completion-at-point-functions #'vellumory--qpdf-option-at-point -90 t)))
                (read-shell-command "qpdf options: " nil 'vellumory--qpdf-history))))
    (mapcar (lambda (word) (if (string-prefix-p "~/" word) (expand-file-name word) word))
            (split-string-shell-command line))))

(defun vellumory--qpdf-reports-p (options)
  "Whether one of OPTIONS has qpdf report in place of writing a document."
  (let ((names (mapcar (lambda (word) (replace-regexp-in-string "\\`-+" "--" (car (split-string word "=")))) options)))
    (seq-some (lambda (option) (and (alist-get 'reports option) (member (alist-get 'option option) names)))
              (vellumory--qpdf-options))))

(defun vellumory--qpdf-report (options)
  "Show what qpdf reports about this document with OPTIONS."
  (let ((document (current-buffer)) (file (vellumory--document-file)))
    (vellumory--cli-reading
     "qpdf" (list (vellumory--read-file) (json-serialize (vconcat options)))
     (lambda (result)
       (let ((buffer (vellumory--report-buffer "qpdf" file)))
         (with-current-buffer buffer
           (special-mode)
           (setq-local revert-buffer-function
                       (lambda (&rest _)
                         (unless (buffer-live-p document) (user-error "The PDF buffer has been closed"))
                         (with-current-buffer document (vellumory--qpdf-report options))))
           (setq header-line-format
                 (replace-regexp-in-string
                  "%" "%%" (format " qpdf %s · ended with %d" (string-join options " ") (alist-get 'status result)) t t))
           (let ((inhibit-read-only t))
             (erase-buffer)
             (insert (alist-get 'text result))
             (goto-char (point-min))))
         (display-buffer buffer))))))

;;;###autoload
(defun vellumory-qpdf (options)
  "Run qpdf with OPTIONS, a list of strings, on this document.
Options that change it make an edit like any other, recorded and undone as
all are.  With one that reports (such as --check, --show-linearization or
--json) the document stays as it is and the report is shown.  Leave out
the names of the document and of the result.

Not taken are options that write other files or over the document, and
those that name a password, which the history would keep: Vellumory has
commands of its own for splitting and for encryption.  File names are
relative to the document's directory."
  (interactive (list (vellumory--read-qpdf-options)))
  (unless options (user-error "No options for qpdf"))
  (if (vellumory--qpdf-reports-p options)
      (vellumory--qpdf-report options)
    (vellumory--edit `((op . "qpdf") (options . ,(vconcat options))))))

(defconst vellumory-pdf-versions '("2.0" "1.7" "1.6" "1.5" "1.4" "1.3" "1.2" "1.1" "1.0")
  "The versions of PDF.")

;;;###autoload
(defun vellumory-set-version (version)
  "Make the document say it is PDF VERSION, such as 1.7.
Only what it says changes: a feature that came later than VERSION stays in
the document, and a program that goes by the version may not show it."
  (interactive (list (vellumory--choose "PDF version: " vellumory-pdf-versions)))
  (vellumory--edit `((op . "version") (version . ,version))))

;;;###autoload
(defun vellumory-linearize ()
  "Linearize the document for fast incremental loading over a network."
  (interactive) (vellumory--edit '((op . "linearize"))))

;;;###autoload
(defun vellumory-set-page-labels (specs)
  "Set page labels from qpdf SPECS, e.g. \"1:r 5:D\" (roman from 1, decimal from 5)."
  (interactive (list (read-string "Page labels (first-page:[D|A|a|R|r][/start[/prefix]] …): ")))
  (vellumory--edit `((op . "labels") (specs . ,(vconcat (split-string specs nil t))))))

(defconst vellumory--relationships
  '("Source" "Data" "Alternative" "Supplement" "EncryptedPayload" "FormData" "Schema" "Unspecified")
  "How an associated file relates to the document (ISO 32000-2 14.13.2).")

;;;###autoload
(defun vellumory-attach-file (file key description &optional relationship)
  "Embed FILE in the document under KEY with DESCRIPTION.
With a prefix argument, also name its RELATIONSHIP to the document (Source,
Data, Supplement, ...), which makes it an associated file; PDF/A-3 and -4
documents get Unspecified without one."
  (interactive (let ((file (read-file-name "Attach file: " nil nil t)))
                 (list file (read-string "Attachment name: " (file-name-nondirectory file))
                       (read-string "Description: ")
                       (and current-prefix-arg
                            (vellumory--choose "Relationship to the document: " vellumory--relationships)))))
  (vellumory--edit `((op . "attach") (file . ,(expand-file-name file)) (key . ,key)
                     (description . ,description) (relationship . ,(or relationship "")))))

;;;###autoload
(defun vellumory-copy-attachments (file &optional prefix password)
  "Copy all files attached to the document FILE into this one.
Names both have get the name of FILE before them; with a prefix argument,
read a PREFIX for all of them.  PASSWORD, which is not recorded, opens FILE;
it is asked for when FILE needs one."
  (interactive (list (read-file-name "Copy the attachments of: " nil nil t)
                     (and current-prefix-arg (read-string "Put before their names: "))))
  (let ((file (expand-file-name file)) (reader (current-buffer)))
    (vellumory--edit `((op . "copy-attachments") (file . ,file) (prefix . ,(or prefix ""))
                       ,@(and password `((file-password . ,password))))
                     (lambda (said)
                       (when (and (null password) (string-search "invalid password" said))
                         ;; Not from within the process's sentinel.
                         (run-at-time
                          0 nil
                          (lambda ()
                            (when (buffer-live-p reader)
                              (with-current-buffer reader
                                (vellumory-copy-attachments
                                 file prefix
                                 (read-passwd (format "Password of %s: " (file-name-nondirectory file)))))))))))))

;;;###autoload
(defun vellumory-remove-attachment (key)
  "Remove the embedded file KEY."
  (interactive (list (read-string "Remove attachment: ")))
  (vellumory--edit `((op . "detach") (key . ,key))))

;;;###autoload
(defun vellumory-repair-metadata (flavour)
  "Repair the document's metadata with veraPDF's fixer, for FLAVOUR.
FLAVOUR is one of veraPDF's flavours such as \"2b\", or \"0\" for the
standard the document claims (PDF/A-1b when it claims none).  A document
that keeps every other rule of the standard gets its claim written; one
that does not loses a claim it makes, so that it no longer says what is
not true; missing XMP metadata is added; and for PDF/A-1 the Info
dictionary is made to agree with the XMP.  Nothing is changed where
nothing needs repair.  Recorded and undoable."
  (interactive
   (progn (require 'vellumory-validate)
          (list (cdr (assoc (vellumory--choose "Repair the metadata for: " vellumory-validation-profiles)
                            vellumory-validation-profiles)))))
  (message "Repairing the metadata with veraPDF…")
  (vellumory--edit `((op . "fix-metadata") (flavour . ,flavour))))

;;;###autoload
(defun vellumory-ocr (languages mode)
  "Add a searchable text layer with ocrmypdf in LANGUAGES (tesseract codes).
MODE skip leaves pages that already have text alone; redo replaces an
earlier OCR layer; force rasterizes every page first.  Recorded and undoable."
  (interactive (list (read-string "OCR languages (e.g. eng or deu+eng): " "eng")
                     (completing-read "Pages with text: " '("skip" "redo" "force") nil t nil nil "skip")))
  (message "Recognizing text; this can take a while…")
  (vellumory--edit `((op . "ocr") (languages . ,languages) (mode . ,mode))))

;;;###autoload
(defun vellumory-undo ()
  "Restore the state before the last edit."
  (interactive)
  (vellumory--cli (list "undo" (vellumory--edit-file)) #'vellumory--after-edit))

;;;###autoload
(defun vellumory-redo ()
  "Return to the most recent state after the current one."
  (interactive)
  (vellumory--cli (list "redo" (vellumory--edit-file)) #'vellumory--after-edit))

;;;###autoload
(defun vellumory-extract-pages (spec output)
  "Write the pages in SPEC to a new document OUTPUT; this one is unchanged."
  (interactive (list (read-string "Extract pages (qpdf range, e.g. 1-3,7): ")
                     (read-file-name "New document: ")))
  (vellumory--extract spec output))

;;;###autoload
(defun vellumory-split (every directory)
  "Split into documents of EVERY pages inside DIRECTORY."
  (interactive (list (read-number "Pages per document: " 1)
                     (read-directory-name "Into directory: ")))
  (let* ((file (vellumory--read-file))
         (pattern (expand-file-name (concat (file-name-base file) "-%d.pdf") directory)))
    (make-directory directory t)
    ;; Which names the parts get is known once they are written.
    (cl-labels ((split (arguments)
                  (vellumory--cli-reading
                   "split" `(,@arguments ,file ,(number-to-string every) ,pattern)
                   (lambda (_) (message "Split into %s" directory))
                   nil
                   (lambda (said)
                     (when (and (null arguments) (string-match-p " exists? already" said)
                                (yes-or-no-p (format "%s  Replace (a PDF stays in its history)? "
                                                     (car (split-string said " (--overwrite" t)))))
                       (split (list "--overwrite")))))))
      (split nil))))

;;;###autoload
(defun vellumory-export-text (output)
  "Write the text of every page to OUTPUT (form feeds between pages)."
  (interactive (list (read-file-name "Export text to: " nil nil nil
                                     (concat (file-name-base (vellumory--read-file)) ".txt"))))
  (when (and (file-exists-p output)
             (not (yes-or-no-p (format "%s exists.  Replace it? " (abbreviate-file-name output)))))
    (user-error "Nothing written"))
  (let ((output (expand-file-name output)) (file (vellumory--read-file))
        (password (unless (member vellumory--password '(nil "")) vellumory--password)))
    (let* ((default-directory (vellumory--existing-directory))
           (errors (generate-new-buffer " *vellumory-text-errors*"))
           (process
            (make-process
             :name "vellumory-text"
             :command `(,vellumory-program "text" ,@(and password '("--password-stdin")) ,file)
             :noquery t :connection-type 'pipe :coding 'utf-8
             :buffer (generate-new-buffer " *vellumory-text*")
             ;; Warnings are no part of the text.
             :stderr errors
             :sentinel
             (lambda (process _)
               (unless (process-live-p process)
                 (let ((ok (zerop (process-exit-status process))))
                   (when ok
                     (with-current-buffer (process-buffer process)
                       (let ((coding-system-for-write 'utf-8))
                         (write-region nil nil output nil 'silent))))
                   (kill-buffer (process-buffer process))
                   (when (buffer-live-p errors) (kill-buffer errors))
                   (if ok
                       (message "Wrote %s" output)
                     (message "Vellumory: the text could not be extracted; nothing was written"))))))))
      (when-let* ((pipe (get-buffer-process errors))) (set-process-sentinel pipe #'ignore))
      (when password
        (process-send-string process password)
        (process-send-eof process)))))

;;;; History tree

(defvar-local vellumory--history-file nil)
(defvar-local vellumory--history nil)

(defun vellumory--history-tree (nodes)
  "Lines (INDEX . PREFIX) of NODES in depth-first order, children oldest first.
A state with one successor continues straight below it; only where the
history branches are the successors drawn as branches and indented, so a
long run of edits stays at the margin.  Walked with a list of its own:
a history may be longer than Lisp may recurse."
  (let ((children (make-hash-table :test #'eql)) lines
        ;; Entries (INDEX PREFIX BELOW): the line's prefix, and that of the
        ;; lines under it.
        (todo (list (list 0 "" ""))))
    (cl-loop for node across nodes for i from 0
             when (alist-get 'parent node)
             do (push i (gethash (alist-get 'parent node) children)))
    (while todo
      (pcase-let* ((`(,i ,prefix ,below) (pop todo))
                   ;; Newest first, as collected: pushed in that order, the
                   ;; oldest is taken next.
                   (kids (gethash i children)))
        (push (cons i prefix) lines)
        (if (null (cdr kids))
            (when kids (push (list (car kids) below below) todo))
          (cl-loop for kid in kids for last = t then nil
                   do (push (list kid (concat below (if last "└─ " "├─ "))
                                  (concat below (if last "   " "│  ")))
                            todo)))))
    (nreverse lines)))

(defun vellumory--history-render ()
  "Redraw the history as a tree, with point on the current state."
  (let* ((inhibit-read-only t) (nodes (alist-get 'nodes vellumory--history))
         (head (alist-get 'head vellumory--history)) (target nil))
    (erase-buffer)
    (insert (propertize (abbreviate-file-name vellumory--history-file) 'face 'bold) "\n\n")
    (dolist (line (vellumory--history-tree nodes))
      (let* ((i (car line)) (node (aref nodes i)) (current (= i head)) (start (point)))
        (when current (setq target start))
        (insert (cdr line)
                (propertize (if current "● " "○ ") 'face (if current 'success 'shadow))
                (propertize (format-time-string "%Y-%m-%d %H:%M:%S"
                                                (/ (alist-get 'time node) 1000.0))
                            'face 'font-lock-comment-face)
                "  " (propertize (alist-get 'label node) 'face (if current 'bold 'default))
                (propertize (format "  %s" (substring (alist-get 'hash node) 0 10)) 'face 'shadow)
                "\n")
        (put-text-property start (point) 'vellumory-state i)))
    (insert "\n" (propertize (substitute-command-keys
                              "\\<vellumory-history-mode-map>\\[vellumory-history-checkout] make current  \
\\[vellumory-history-view] view without changing the file  \\[vellumory-history-diff] compare with now  \\[vellumory-history-refresh] refresh  \\[quit-window] quit")
                             'face 'shadow))
    (goto-char (or target (point-min)))))

(defun vellumory-history-refresh ()
  "Reload the history from the store."
  (interactive)
  (let ((buffer (current-buffer)) (file vellumory--history-file))
    (vellumory--cli (list "history" file)
                    (lambda (history)
                      (with-current-buffer buffer
                        (when (equal file vellumory--history-file)
                          (setq vellumory--history history)
                          (vellumory--history-render))))
                    buffer)))

(defun vellumory--history-refresh-buffers ()
  "Refresh every history buffer of this document's file."
  (let ((file vellumory--source-file))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'vellumory-history-mode) (equal vellumory--history-file file))
          (vellumory-history-refresh))))))

(defun vellumory--history-state ()
  "Return the index of the state on this line, or signal a user error."
  (or (get-text-property (point) 'vellumory-state) (user-error "No state on this line")))

(defun vellumory-history-checkout ()
  "Make the state at point current; the file is rewritten from its snapshot."
  (interactive)
  (let ((file vellumory--history-file) (state (vellumory--history-state)))
    (vellumory--cli (list "checkout" file (number-to-string state))
                    (lambda (_)
                      (vellumory-history-refresh)
                      (when-let* ((reader (find-buffer-visiting file)))
                        (with-current-buffer reader (vellumory-reload)))
                      (message "State %d is current" state)))))

(defun vellumory-history-view ()
  "Open the state at point read-only, leaving the file as it is."
  (interactive)
  (let ((file vellumory--history-file) (state (vellumory--history-state)))
    (vellumory--cli (list "snapshot" file (number-to-string state))
                    (lambda (result)
                      (let ((buffer (vellumory-open (alist-get 'path result))))
                        (with-current-buffer buffer
                          (rename-buffer (format "%s@%d" (file-name-nondirectory file) state) t)
                          ;; A snapshot is immutable: never offer to edit it.
                          (setq-local vellumory--source-file nil)))))))

(defun vellumory-history-diff ()
  "Compare the state at point with the current file.
The comparison takes this window, and leaves it with `quit-window': in
another one it would hide the document, which shows what was added."
  (interactive)
  (let ((file vellumory--history-file) (state (vellumory--history-state)) (window (get-buffer-window)))
    (vellumory--cli (list "snapshot" file (number-to-string state))
                    (lambda (result)
                      (let ((reader (or (find-buffer-visiting file) (vellumory-open file t))))
                        (with-current-buffer reader (vellumory-diff (alist-get 'path result) window)))))))

(defun vellumory-history-next () "Next state." (interactive)
  (forward-line 1) (while (and (not (eobp)) (not (get-text-property (point) 'vellumory-state))) (forward-line 1)))
(defun vellumory-history-previous () "Previous state." (interactive)
  (forward-line -1) (while (and (not (bobp)) (not (get-text-property (point) 'vellumory-state))) (forward-line -1)))

(defvar vellumory-history-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "RET" #'vellumory-history-checkout)
    (keymap-set map "c" #'vellumory-history-checkout)
    (keymap-set map "v" #'vellumory-history-view)
    (keymap-set map "d" #'vellumory-history-diff)
    (keymap-set map "g" #'vellumory-history-refresh)
    (keymap-set map "n" #'vellumory-history-next)
    (keymap-set map "p" #'vellumory-history-previous)
    (keymap-set map "j" #'vellumory-history-next)
    (keymap-set map "k" #'vellumory-history-previous)
    map))

(define-derived-mode vellumory-history-mode special-mode "PDF History"
  "Every state of a document as a tree.  Nothing here is ever deleted.
\\{vellumory-history-mode-map}"
  (buffer-disable-undo)
  (setq-local truncate-lines t revert-buffer-function (lambda (&rest _) (vellumory-history-refresh))))

;;;###autoload
(defun vellumory-history ()
  "Show this document's branching edit history."
  (interactive)
  (let* ((file (vellumory--edit-file))
         (name (format "*History: %s*" (file-name-nondirectory file)))
         ;; Its own, also beside another document of the same name.
         (buffer (or (seq-find (lambda (buffer)
                                 (and (eq (buffer-local-value 'major-mode buffer) 'vellumory-history-mode)
                                      (equal (buffer-local-value 'vellumory--history-file buffer) file)))
                               (buffer-list))
                     (generate-new-buffer name))))
    (with-current-buffer buffer
      (vellumory-history-mode)
      (setq vellumory--history-file file)
      (vellumory-history-refresh))
    (pop-to-buffer buffer)))

(provide 'vellumory-edit)
;;; vellumory-edit.el ends here
