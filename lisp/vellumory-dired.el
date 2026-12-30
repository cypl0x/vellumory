;;; vellumory-dired.el --- Batch work on marked documents -*- lexical-binding: t; -*-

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
;; In Dired, `;' (`SPC m v' in Doom) acts on the marked documents:
;;   ; v  validate them in one veraPDF run
;;   ; e  apply one recorded, undoable edit to each (compress, OCR, language…)
;;   ; i  summarize format, claims, tagging and language
;;   ; m  merge them, in Dired order, into a new document
;;   ; o  list the lines matching a regexp in all of them, by document and page
;;   ; V  start a virtual document reading them in order
;; Results appear in a table; RET opens a document, `v' shows its full
;; validation report, `g' runs the batch again.

;;; Code:
(declare-function vellumory--choose "vellumory-install" (prompt collection))
(require 'cl-lib)
(require 'dired)
(require 'tabulated-list)

(defvar vellumory-program)
(defvar vellumory-validation-policy)
(declare-function vellumory--read-validation-profile "vellumory-validate" ())
(declare-function vellumory--validation-arguments "vellumory-validate" (flavour policy))
(defvar vellumory-transformations)
(defvar vellumory-pdf-versions)
(declare-function vellumory--read-image-quality "vellumory-edit" ())
(declare-function vellumory--overwrite "vellumory-edit" (output))
(declare-function vellumory--cli "vellumory-edit" (args callback &optional buffer input failure))
(declare-function vellumory-open "vellumory" (file &optional no-select))
(declare-function vellumory-occur-documents "vellumory-search" (regexp files))
(declare-function vellumory-virtual-create "vellumory-virtual" (files &optional name))
(declare-function vellumory-validate "vellumory-validate" (flavour &optional policy))
(declare-function vellumory--standards "vellumory-details" (info))
(declare-function vellumory--size-string "vellumory-details" (bytes))

(defvar-local vellumory-batch--rerun nil "Function that runs this batch again.")
(defvar-local vellumory-batch--flavour nil "The veraPDF profile of a validation batch.")

(defconst vellumory-dired-operations
  '(("Compress losslessly" . (lambda () '((op . "compress"))))
    ("Compress further (Zopfli, slow)" . (lambda () '((op . "compress-more"))))
    ("Recompress images (lossy)" .
     (lambda () (pcase-let ((`(,quality ,smallest) (vellumory--read-image-quality)))
                  `((op . "recompress-images") (quality . ,quality) (smallest . ,smallest)))))
    ("Set the PDF version" .
     (lambda () `((op . "version") (version . ,(vellumory--choose "PDF version: " vellumory-pdf-versions)))))
    ("Linearize (fast web view)" . (lambda () '((op . "linearize"))))
    ("Recognize text (OCR)" .
     (lambda () `((op . "ocr") (languages . ,(read-string "Tesseract languages: " "eng")) (mode . "skip"))))
    ("Set language" .
     (lambda () `((op . "metadata") (set (language . ,(read-string "Language tag (e.g. en-GB): ")))
                  (remove . []) (date . ,(format-time-string "%FT%T%:z")))))
    ("Set author" .
     (lambda () `((op . "metadata") (set (author . ,(read-string "Author: ")))
                  (remove . []) (date . ,(format-time-string "%FT%T%:z")))))
    ("Show the title in viewers' title bars" .
     (lambda () `((op . "metadata") (set (display-title . "true")) (remove . [])
                  (date . ,(format-time-string "%FT%T%:z")))))
    ("Remove page labels" . (lambda () '((op . "remove-labels"))))
    ("Transform (flatten, remove…)" .
     (lambda () `((op . "transform")
                  (kind . ,(cdr (assoc (vellumory--choose "Transform: " vellumory-transformations)
                                       vellumory-transformations)))))))
  "Whole-document edits for marked files.
Each is a name and a function that returns the operation.")

(defun vellumory-dired--files ()
  "Return the marked files that are regular files.
Signal a user error when there are none."
  (or (seq-filter #'file-regular-p (dired-get-marked-files))
      (user-error "No documents marked")))

(defun vellumory-batch--show (title columns rows rerun)
  "Display ROWS (lists of FILE and column strings) under TITLE.
COLUMNS are the `tabulated-list-format' entries after the Document
column; RERUN is a function that runs the batch again.  Return the
buffer."
  (let ((buffer (get-buffer-create "*Vellumory batch*")))
    (with-current-buffer buffer
      (vellumory-batch-mode)
      (setq tabulated-list-format (vconcat (cons '("Document" 28 t) columns))
            tabulated-list-entries (mapcar (lambda (row) (list (car row) (vconcat (cons (file-name-nondirectory (car row))
                                                                                          (cdr row)))))
                                           rows)
            vellumory-batch--rerun rerun
            header-line-format nil)
      (tabulated-list-init-header)
      (tabulated-list-print)
      (setq-local mode-line-process (format " %s" title)))
    (display-buffer buffer)
    buffer))

(defun vellumory-batch--profiles (result)
  "What the document of RESULT was validated against, the verdicts as tooltip."
  (let ((profiles (alist-get 'profiles result)))
    (cond ((> (length profiles) 1)
           (propertize (format "%d standards claimed" (length profiles))
                       'help-echo (mapconcat (lambda (p) (concat (if (alist-get 'compliant p) "✓ " "✗ ")
                                                                 (alist-get 'profile p)))
                                             profiles "\n")))
          ((alist-get 'assumed result) (propertize "none claimed (PDF/A-1b)" 'face 'shadow))
          (t (or (alist-get 'profile result) "")))))

(defun vellumory-batch--policy (policy)
  "One word on the result of POLICY, the failed rules as its tooltip."
  (let ((failed (alist-get 'failed policy)))
    (cond ((null failed) "—")
          ((> failed 0)
           (propertize (format "%d failed" failed) 'face 'warning
                       'help-echo (mapconcat (lambda (c) (alist-get 'message c))
                                             (seq-remove (lambda (c) (equal (alist-get 'status c) "passed"))
                                                         (alist-get 'checks policy))
                                             "\n")))
          ((zerop (alist-get 'passed policy)) (propertize "unchecked" 'face 'warning))
          (t (propertize "met" 'face 'success)))))

;;;###autoload
(defun vellumory-dired-validate (flavour &optional files)
  "Validate the marked FILES against FLAVOUR in one veraPDF run.
FLAVOUR is as for `vellumory-validate'.  Where `vellumory-validation-policy'
names a file, its rules are checked too, in a column of their own."
  (interactive (progn (require 'vellumory)
                      (list (vellumory--read-validation-profile))))
  (require 'vellumory)
  (let ((files (or files (vellumory-dired--files))) (policy vellumory-validation-policy))
    (message "Validating %d documents…" (length files))
    (vellumory--cli (append '("batch-validate") (vellumory--validation-arguments flavour policy) files)
                    (lambda (result)
                      (let ((buffer (vellumory-batch--show
                                     "validation"
                                     `(("Profile" 26 t) ("Result" 14 t) ("Failed rules" 12 t)
                                       ,@(and policy '(("Policy" 12 t))))
                                     (mapcar (lambda (r)
                                               `(,(alist-get 'file r)
                                                 ,(vellumory-batch--profiles r)
                                                 ,(cond ((alist-get 'error r)
                                                         (propertize "error" 'help-echo (alist-get 'error r)
                                                                     'face 'error))
                                                        ((eq (alist-get 'compliant r) t)
                                                         (propertize "compliant" 'face 'success))
                                                        (t (propertize "not compliant" 'face 'warning)))
                                                 ,(format "%s" (or (alist-get 'failed_rules r) "—"))
                                                 ,@(and policy (list (vellumory-batch--policy
                                                                      (alist-get 'policy r))))))
                                             (alist-get 'results result))
                                     (lambda () (vellumory-dired-validate flavour files)))))
                        (with-current-buffer buffer (setq vellumory-batch--flavour flavour))
                        (message "Validated %d documents" (length (alist-get 'results result))))))))

;;;###autoload
(defun vellumory-dired-edit (name &optional files operation)
  "Apply the edit NAME (see `vellumory-dired-operations') to each marked file.
Every edit is recorded in that document's own history and can be undone there.
Non-nil FILES replace the marked files, and non-nil OPERATION the
operation NAME would build; running the batch again passes both."
  (interactive (list (vellumory--choose "Edit marked documents: " vellumory-dired-operations)))
  (require 'vellumory)
  (let* ((files (or files (vellumory-dired--files)))
         (operation (or operation (funcall (cdr (assoc name vellumory-dired-operations)))))
         (json (json-serialize operation))
         ;; The runs report to a buffer of their own: the batch goes on when
         ;; the Dired buffer it was started from is killed meanwhile.
         (home (generate-new-buffer " *vellumory-batch-run*"))
         (rows nil) (pending nil))
    (cl-labels ((next ()
                  (if (null pending)
                      (progn
                        (vellumory-batch--show name '(("Result" 50 t)) (nreverse rows)
                                               (lambda () (vellumory-dired-edit name files operation)))
                        (kill-buffer home))
                    (let ((file (pop pending)))
                      (message "%s: %s (%d left)" name (file-name-nondirectory file) (length pending))
                      (vellumory-dired--edit-one file json home
                                                 (lambda (row) (push row rows) (next)))))))
      (vellumory-dired--signed
       files home
       (lambda (signed)
         ;; Every edit rewrites the file, which invalidates digital signatures:
         ;; asked once for the batch, as an edit of one document asks.
         (if (and signed
                  (not (yes-or-no-p
                        (format "%s digitally signed (%s); this edit invalidates the signatures (the signed versions stay in each history).  Edit them too? "
                                (if (cdr signed) (format "%d of the documents are" (length signed))
                                  "One of the documents is")
                                (mapconcat #'file-name-nondirectory (seq-take signed 3) ", ")))))
             (dolist (file files)
               (if (member file signed) (push (list file "left alone: digitally signed") rows)
                 (setq pending (nconc pending (list file)))))
           (setq pending (copy-sequence files)))
         (next))))))

(defun vellumory-dired--signed (files home done)
  "Call DONE with those of FILES that carry a digital signature.
The runs report to the buffer HOME.  A file that cannot be read counts
as unsigned: its edit says what is wrong with it."
  (let ((pending files) (signed nil))
    (cl-labels ((next ()
                  (if (null pending) (funcall done (nreverse signed))
                    (let ((file (pop pending)))
                      (vellumory--cli (list "info" file)
                                      (lambda (info)
                                        ;; A worker older than this question
                                        ;; reports no number.
                                        (when (> (or (alist-get 'signed info) 0) 0) (push file signed))
                                        (next))
                                      home nil (lambda (_said) (next)))))))
      (next))))

(defun vellumory-dired--edit-one (file json home done)
  "Run one edit of FILE, the serialized operation JSON.
The run reports to the buffer HOME.  Call DONE with its result row,
success or not."
  (vellumory--cli (list "edit" file json)
                  (lambda (result)
                    (funcall done
                             (list file
                                   (if (alist-get 'changed result)
                                       (let ((node (alist-get 'node result)))
                                         (format "state %s: %s" (alist-get 'index node) (alist-get 'label node)))
                                     "unchanged"))))
                  home nil
                  (lambda (said) (funcall done (list file (propertize said 'face 'error))))))

;;;###autoload
(defun vellumory-dired-info (&optional files)
  "Summarize format, claimed standards, tagging and language of marked FILES."
  (interactive)
  (require 'vellumory)
  (require 'vellumory-details)
  (let* ((files (or files (vellumory-dired--files))) (rows nil) (pending files))
    (cl-labels ((next ()
                  (if (null pending)
                      (vellumory-batch--show "summary"
                                             '(("Pages" 6 t) ("Format" 9 t) ("Claims" 14 t) ("Tagged" 7 t)
                                               ("Language" 9 t) ("Size" 10 t))
                                             (nreverse rows) (lambda () (vellumory-dired-info files)))
                    (let ((file (pop pending)))
                      (vellumory--cli (list "info" file)
                                      (lambda (info)
                                        (push (list file (format "%s" (alist-get 'pages info))
                                                    (or (alist-get 'format info) "")
                                                    (string-join (vellumory--standards info) ", ")
                                                    (if (eq (alist-get 'tagged info) t) "yes" "no")
                                                    (or (alist-get 'language info) "")
                                                    (vellumory--size-string (alist-get 'bytes info)))
                                              rows)
                                        (next))
                                      ;; One unreadable document does not keep
                                      ;; the others' summary from showing.
                                      nil nil
                                      (lambda (_said)
                                        (push (list file "?" "" "could not be read" "" "" "") rows)
                                        (next)))))))
      (next))))

;;;###autoload
(defun vellumory-dired-merge (output &optional files)
  "Merge the marked FILES, in Dired order, into the new document OUTPUT."
  (interactive (list (read-file-name "Merge into: " nil nil nil "merged.pdf")))
  (require 'vellumory)
  (let ((files (or files (vellumory-dired--files))) (output (expand-file-name output)))
    (vellumory--cli `("merge" ,@(vellumory--overwrite output) ,output ,@files)
                    (lambda (_)
                      (message "Merged %d documents into %s" (length files) (abbreviate-file-name output))
                      (when (derived-mode-p 'dired-mode) (revert-buffer))
                      (display-buffer (vellumory-open output t))))))

(defun vellumory-batch--file () "Return the document on this line." (or (tabulated-list-get-id) (user-error "No document on this line")))

(defun vellumory-batch-visit ()
  "Open the document on this line."
  (interactive)
  (pop-to-buffer (vellumory-open (vellumory-batch--file))))

(defun vellumory-batch-report ()
  "Show the full validation report of the document on this line."
  (interactive)
  (let ((flavour (or vellumory-batch--flavour "0")))
    (with-current-buffer (vellumory-open (vellumory-batch--file) t)
      (vellumory-validate flavour))))

(defun vellumory-batch-rerun ()
  "Run this batch again."
  (interactive)
  (if vellumory-batch--rerun (funcall vellumory-batch--rerun) (user-error "Nothing to run again")))

(defvar vellumory-batch-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "RET" #'vellumory-batch-visit)
    (keymap-set map "v" #'vellumory-batch-report)
    (keymap-set map "g" #'vellumory-batch-rerun)
    map))

(define-derived-mode vellumory-batch-mode tabulated-list-mode "PDF Batch"
  "Results of a batch over documents.
\\{vellumory-batch-mode-map}")

(defvar vellumory-dired-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "v" #'vellumory-dired-validate)
    (keymap-set map "e" #'vellumory-dired-edit)
    (keymap-set map "i" #'vellumory-dired-info)
    (keymap-set map "m" #'vellumory-dired-merge)
    (keymap-set map "o" #'vellumory-occur-documents)
    (keymap-set map "V" #'vellumory-virtual-create)
    map)
  "Batch commands on marked documents, under `;' in Dired.")
(fset 'vellumory-dired-map vellumory-dired-map)

(provide 'vellumory-dired)
;;; vellumory-dired.el ends here
