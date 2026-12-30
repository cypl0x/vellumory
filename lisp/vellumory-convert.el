;;; vellumory-convert.el --- Documents read through a conversion to PDF -*- lexical-binding: t; -*-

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
;; The formats DocView reads through converters: DVI (dvipdfmx), PostScript
;; (ps2pdf), DjVu (ddjvu) and office documents (LibreOffice).  The conversion is
;; cached by the original's content and the converter, under
;; `vellumory-cache-directory', so a document converts once; then it is read
;; like any PDF: search, occur, selection, links, its reading position.  The
;; original is watched: a recompiled DVI converts again and is shown at the
;; same place, as DocView's auto-revert does.  While converting, the buffer
;; says so without changing its text, which stays the original's.

;;; Code:
(declare-function vellumory--existing-directory "vellumory-install" ())
(require 'cl-lib)
(require 'subr-x)
(require 'filenotify)
(declare-function vellumory-open "vellumory" (file &optional no-select))

(defvar vellumory--materialized)
(defvar vellumory--file)
(defvar vellumory--source-file)
(defvar vellumory--status)
(defvar vellumory--original-file)
(defvar vellumory-cache-directory)
(defvar vellumory-watch-file)
(defvar vellumory-program)
(declare-function vellumory-mode "vellumory" ())
(declare-function vellumory-reload "vellumory" ())

(defcustom vellumory-converters
  '((("dvi") "dvipdfmx" "-q" "-o" output input)
    (("ps" "eps") "ps2pdf" input output)
    (("djvu" "djv") "ddjvu" "-format=pdf" input output)
    (("odt" "ods" "odp" "odg" "doc" "docx" "xls" "xlsx" "ppt" "pptx" "rtf")
     "soffice" "--headless" "--convert-to" "pdf" "--outdir" directory input))
  "How documents become PDF: (EXTENSIONS PROGRAM ARGUMENT…).
Among the arguments `input' and `output' stand for the files, and `directory'
for one the program writes INPUT's name with the extension .pdf into.  An
entry whose program is not installed is skipped."
  :type '(repeat (cons (repeat string) (cons string (repeat sexp)))) :group 'vellumory)

(defcustom vellumory-native-office-extensions '("docx" "xlsx" "pptx" "hwpx")
  "Office formats MuPDF reads itself, when no converter for them is installed.
LibreOffice (in `vellumory-converters') lays a document out as an office
suite does; MuPDF reads its text (a spreadsheet's cells as tables) and
flows it into pages, as it does an e-book, leaving pictures out."
  :type '(repeat string) :group 'vellumory)

(defvar-local vellumory--original-watch nil "Watch on the original, to convert it again.")
(defvar-local vellumory--reconvert-timer nil)

(defun vellumory--converter (file)
  "The entry of `vellumory-converters' for FILE whose program is installed."
  (let ((extension (downcase (or (file-name-extension file) ""))))
    (seq-find (lambda (entry) (and (member extension (car entry)) (executable-find (cadr entry))))
              vellumory-converters)))

(defun vellumory--converted-file (file entry)
  "Where FILE converted by ENTRY is cached: by its content and the converter."
  (let* ((content (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally file)
                    (secure-hash 'sha256 (current-buffer))))
         ;; A DjVu file's conversion with its text is another than one without,
         ;; or than those of 0.1.5 to 0.1.7 (+text), whose words were misplaced
         ;; and which lack the outline and the links, or of 0.1.8 (+text3), with
         ;; blanks between letters that have boxes of their own.
         (hash (secure-hash 'sha256 (concat content (prin1-to-string (cdr entry))
                                            (if (vellumory--djvu-text-p file) "+text4" "")))))
    (expand-file-name (format "converted/%s/%s.pdf" (substring hash 0 2) hash) vellumory-cache-directory)))

(defcustom vellumory-conversion-cache-limit 1024
  "Megabytes of conversions kept in the cache, or nil for no limit.
A document read through a conversion to PDF (DjVu, DVI, PostScript, an
office document) is converted once and kept under
`vellumory-cache-directory'.  Past this size the conversions shown longest
ago are removed; one that a buffer shows is kept, and a removed one is
made again when its document is next opened."
  :type '(choice (const :tag "No limit" nil) (natnum :tag "Megabytes"))
  :group 'vellumory)

(defun vellumory--trim-conversions (kept)
  "Keep the cache of conversions within `vellumory-conversion-cache-limit'.
KEPT, the conversion just made, stays, and so does what a buffer shows."
  (when vellumory-conversion-cache-limit
    (let* ((root (expand-file-name "converted" vellumory-cache-directory))
           (shown (cons kept (delq nil (mapcar (lambda (buffer) (buffer-local-value 'vellumory--file buffer))
                                               (buffer-list)))))
           (files (and (file-directory-p root)
                       (mapcar (lambda (file) (cons file (file-attributes file)))
                               (directory-files-recursively root "\\.pdf\\'"))))
           (excess (- (apply #'+ (mapcar (lambda (entry) (file-attribute-size (cdr entry))) files))
                      (* vellumory-conversion-cache-limit 1048576))))
      (dolist (entry (sort files (lambda (a b)
                                   (time-less-p (file-attribute-modification-time (cdr a))
                                                (file-attribute-modification-time (cdr b))))))
        (when (and (> excess 0) (not (member (car entry) shown)))
          (ignore-errors
            (delete-file (car entry))
            (when (file-exists-p (concat (car entry) ".no-text")) (delete-file (concat (car entry) ".no-text")))
            (setq excess (- excess (file-attribute-size (cdr entry))))))))))

(defun vellumory--convert (file entry target callback &optional progress)
  "Convert FILE with ENTRY into TARGET; then CALLBACK with nil, or what failed.
A DjVu file the worker converts, on several cores at once; PROGRESS, if
non-nil, is then called with the pages done and all pages.  Where it
cannot (it is older, or qpdf is missing) ENTRY's program does."
  (if (and (vellumory--djvu-text-p file) (executable-find vellumory-program)
           (equal (cdr entry) '("ddjvu" "-format=pdf" input output)))
      (vellumory--convert-djvu file target
                               (lambda (done)
                                 (if done (funcall callback nil)
                                   (vellumory--convert-with file entry target callback)))
                               progress)
    (vellumory--convert-with file entry target callback)))

(defun vellumory--conversion-text-p (target added)
  "Record whether the text of the original was ADDED to its conversion TARGET.
Without its text a conversion is kept only for this worker: a newer one
may know how to add it."
  (let ((marker (concat target ".no-text")))
    (make-directory (file-name-directory target) t)
    (if added (when (file-exists-p marker) (delete-file marker))
      (write-region (vellumory--worker-stamp) nil marker nil 'silent)
      (message "Vellumory: the text of this DjVu file could not be added; its pages are shown without"))))

(defun vellumory--convert-djvu (file target callback progress)
  "Have the worker convert the DjVu FILE into TARGET; then CALLBACK.
CALLBACK is called with non-nil if it could.  PROGRESS is as for
`vellumory--convert'."
  (let* ((directory (make-temp-file "vellumory-convert-" t))
         (output (expand-file-name "out.pdf" directory))
         (default-directory (vellumory--existing-directory))
         (rest "") result)
    (make-process
     :name "vellumory-convert" :buffer nil :noquery t :connection-type 'pipe
     :command (list vellumory-program "djvu" (expand-file-name file) output)
     :filter
     (lambda (_process text)
       (let ((lines (split-string (concat rest text) "\n")))
         (setq rest (car (last lines)))
         (dolist (line (butlast lines))
           (when-let* ((reply (ignore-errors (json-parse-string line :object-type 'alist :null-object nil))))
             (if-let* ((done (alist-get 'done reply)))
                 (when progress (funcall progress done (alist-get 'pages reply)))
               (setq result reply))))))
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (let ((done (and (zerop (process-exit-status process)) result (file-exists-p output))))
           (when done
             (vellumory--conversion-text-p target (alist-get 'text result))
             (rename-file output target t)
             (vellumory--trim-conversions target))
           (delete-directory directory t)
           (funcall callback done)))))))

(defun vellumory--convert-with (file entry target callback)
  "Convert FILE with ENTRY's program into TARGET; CALLBACK as `vellumory--convert'."
  (let* ((directory (make-temp-file "vellumory-convert-" t))
         (output (expand-file-name (concat (file-name-base file) ".pdf") directory))
         (arguments (mapcar (lambda (argument)
                              (pcase argument
                                ('input (expand-file-name file)) ('output output) ('directory directory)
                                (_ argument)))
                            (cddr entry)))
         (log (generate-new-buffer " *vellumory-convert*"))
         ;; Relative references (a DVI's figures) resolve from the original's place.
         (default-directory (file-name-directory (expand-file-name file))))
    (let ((default-directory (vellumory--existing-directory)))
      (make-process
       :name "vellumory-convert" :buffer log :noquery t :connection-type 'pipe
       :command (cons (cadr entry) arguments)
       :sentinel
       (lambda (process _event)
         (unless (process-live-p process)
           (let ((failure (cond ((not (zerop (process-exit-status process)))
                                 (format "%s failed: %s" (cadr entry)
                                         (with-current-buffer log (string-trim (buffer-string)))))
                                ((not (file-exists-p output)) (format "%s wrote no PDF" (cadr entry)))))
                 (finish (lambda (failure)
                           (unless failure
                             (make-directory (file-name-directory target) t)
                             (rename-file output target t)
                             (vellumory--trim-conversions target))
                           (delete-directory directory t)
                           (funcall callback failure))))
             (kill-buffer log)
             (if (or failure (not (vellumory--djvu-text-p file))) (funcall finish failure)
               ;; ddjvu writes page images: the worker puts the file's text
               ;; under them.  Without it the pages are still read.
               (let ((default-directory (vellumory--existing-directory)))
                 (make-process
                  :name "vellumory-convert-text" :buffer nil :noquery t :connection-type 'pipe
                  :command (list vellumory-program "text-layer" (expand-file-name file) output)
                  :sentinel
                  (lambda (process _event)
                    (unless (process-live-p process)
                      (vellumory--conversion-text-p target (zerop (process-exit-status process)))
                      (funcall finish nil)))))))))))))

(defun vellumory--worker-stamp ()
  "The worker program and when it was last changed, as a string."
  (let ((program (executable-find vellumory-program)))
    (format "%s %s" program
            (and program (format-time-string "%s" (file-attribute-modification-time
                                                   (file-attributes (file-truename program))))))))

(defun vellumory--converted-p (target)
  "Whether TARGET, a cached conversion, is there to be shown.
One that lacks the text it should have counts only while the worker is
the one that could not add it."
  (and (file-exists-p target)
       (let ((marker (concat target ".no-text")))
         (or (not (file-exists-p marker))
             (equal (with-temp-buffer (insert-file-contents marker) (buffer-string))
                    (vellumory--worker-stamp))))))

(defun vellumory--djvu-text-p (file)
  "Whether FILE is a DjVu file whose text DjVuLibre's djvused can print."
  (and (member (downcase (or (file-name-extension file) "")) '("djvu" "djv"))
       (executable-find "djvused")
       t))

(defun vellumory--show-converted (target file)
  "Read TARGET, the conversion of FILE, in this buffer."
  (remove-overlays (point-min) (point-max) 'vellumory-converting t)
  ;; Shown now: the conversions shown longest ago go first.
  (ignore-errors (set-file-times target))
  (let ((vellumory--materialized target)) (vellumory-mode))
  (setq vellumory--original-file file)
  (setq-local mode-name (format "Vellumory %s" (upcase (or (file-name-extension file) ""))))
  (vellumory--watch-original file))

(defun vellumory--watch-original (file)
  "Convert FILE again when it changes, and show the new conversion."
  (when (and vellumory-watch-file (not vellumory--original-watch))
    (let ((buffer (current-buffer)))
      (setq vellumory--original-watch
            (ignore-errors
              (file-notify-add-watch
               (file-name-directory file) '(change)
               (lambda (event)
                 (when (and (buffer-live-p buffer) (member file (cddr event))
                            (memq (cadr event) '(changed created renamed attribute-changed)))
                   (with-current-buffer buffer
                     ;; A compiler writes in bursts: convert once it rests.
                     (when (timerp vellumory--reconvert-timer) (cancel-timer vellumory--reconvert-timer))
                     (setq vellumory--reconvert-timer
                           (run-with-timer 0.5 nil (lambda ()
                                                     (when (buffer-live-p buffer)
                                                       (with-current-buffer buffer (vellumory--reconvert))))))))))))
      ;; A change of major mode forgets the variable holding the watch.
      (add-hook 'kill-buffer-hook #'vellumory--unwatch-original nil t)
      (add-hook 'change-major-mode-hook #'vellumory--unwatch-original nil t))))

(defun vellumory--unwatch-original ()
  "Stop watching the original, and converting it again."
  (when (timerp vellumory--reconvert-timer) (cancel-timer vellumory--reconvert-timer))
  (when vellumory--original-watch (file-notify-rm-watch vellumory--original-watch))
  (setq vellumory--original-watch nil vellumory--reconvert-timer nil))

(defun vellumory--reconvert ()
  "Show the conversion of the original as it is now."
  (let* ((file vellumory--original-file) (entry (vellumory--converter file)) (buffer (current-buffer)))
    (when (and entry (file-readable-p file))
      (let ((target (vellumory--converted-file file entry)))
        (cl-flet ((show () (with-current-buffer buffer
                             (setq vellumory--file target vellumory--source-file target)
                             (vellumory-reload))))
          (if (vellumory--converted-p target) (show)
            (setq vellumory--status "Converting…")
            (force-mode-line-update)
            (vellumory--convert file entry target
                                (lambda (failure)
                                  (when (buffer-live-p buffer)
                                    (if failure (message "Vellumory: %s" failure) (show))))
                                (lambda (done pages)
                                  (when (buffer-live-p buffer)
                                    (with-current-buffer buffer
                                      (setq vellumory--status (format "Converting… %d/%d" done pages))
                                      (force-mode-line-update)))))))))))

(defvar vellumory-convert-wait nil
  "Seconds `vellumory-converted-mode' waits for a first conversion, or nil.
Nil, the default, shows the document when it is converted and returns at
once.  Bound to a number by callers that look at the buffer right after
visiting the file and must find a document there, as `org-noter' does.")

;;;###autoload
(defun vellumory-converted-mode ()
  "Read this file (DVI, PostScript, DjVu, an office document) converted to PDF.
The converter is the first installed one of `vellumory-converters' for its
extension; the conversion is cached and renewed when the file changes.
Without one, MuPDF reads `vellumory-native-office-extensions' itself."
  (interactive)
  (require 'vellumory)
  (let* ((file (or buffer-file-name (user-error "Only files are converted")))
         (entry (vellumory--converter file))
         (target (and entry (vellumory--converted-file file entry)))
         (buffer (current-buffer)))
    (cond
     ((and (not entry) (vellumory--native-office-p file))
      ;; Without LibreOffice, MuPDF reads it: better than not at all.
      (vellumory-mode)
      (setq-local mode-name (format "Vellumory %s" (upcase (file-name-extension file)))))
     ((not entry)
      (user-error "No converter for %s is installed (see `vellumory-converters')" (file-name-nondirectory file)))
     ((vellumory--converted-p target) (vellumory--show-converted target file))
     (t
      ;; Said, not written: the buffer's text stays the original's.
      (let ((overlay (make-overlay (point-min) (point-max))))
        (overlay-put overlay 'vellumory-converting t)
        (overlay-put overlay 'display (propertize (format "Converting %s with %s…"
                                                          (file-name-nondirectory file) (cadr entry))
                                                  'face 'shadow)))
      (setq buffer-read-only t)
      (let ((pending t))
        (vellumory--convert file entry target
                            (lambda (failure)
                              (setq pending nil)
                              (when (buffer-live-p buffer)
                                (with-current-buffer buffer
                                  (if (not failure) (vellumory--show-converted target file)
                                    (remove-overlays (point-min) (point-max) 'vellumory-converting t)
                                    (message "Vellumory: %s" failure)))))
                            (lambda (done pages)
                              (when (buffer-live-p buffer)
                                (with-current-buffer buffer
                                  (dolist (overlay (overlays-in (point-min) (point-max)))
                                    (when (overlay-get overlay 'vellumory-converting)
                                      (overlay-put overlay 'display
                                                   (propertize (format "Converting %s: %d of %d pages…"
                                                                       (file-name-nondirectory file) done pages)
                                                               'face 'shadow))))))))
        ;; A caller that needs the document now: see `vellumory-convert-wait'.
        (when vellumory-convert-wait
          (message "Converting %s with %s…" (file-name-nondirectory file) (cadr entry))
          (with-timeout (vellumory-convert-wait)
            (while pending (accept-process-output nil 0.05)))))))))

;;;###autoload
(defun vellumory--open-document (file &optional no-select)
  "Visit FILE as a document and return its buffer; select it unless NO-SELECT.
FILE is what a bookmark or a link names: a file some converter reads is
visited as its conversion, any other by `vellumory-open'."
  (if (not (vellumory--converter file)) (vellumory-open file no-select)
    (let ((buffer (find-file-noselect file)))
      (with-current-buffer buffer
        ;; Not when it is one already, or on its way to being one.
        (unless (or (derived-mode-p 'vellumory-mode)
                    (seq-some (lambda (overlay) (overlay-get overlay 'vellumory-converting))
                              (overlays-in (point-min) (point-max))))
          (vellumory-converted-mode)))
      (unless no-select (pop-to-buffer-same-window buffer))
      buffer)))

(defun vellumory--native-office-p (file)
  "Whether MuPDF reads FILE itself, as one of `vellumory-native-office-extensions'."
  (member (downcase (or (file-name-extension file) "")) vellumory-native-office-extensions))

;;;###autoload
(defun vellumory-converted-extensions ()
  "Extensions some installed converter reads, and office formats MuPDF reads."
  (delete-dups (append (cl-loop for (extensions program) in vellumory-converters
                                when (executable-find program) append extensions)
                       vellumory-native-office-extensions)))

(provide 'vellumory-convert)
;;; vellumory-convert.el ends here
