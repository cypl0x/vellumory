;;; vellumory-store.el --- Look after the snapshot store -*- lexical-binding: t; -*-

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
;; Every edit keeps the state before it, so the store of snapshots only
;; grows.  `vellumory-store' lists what it holds for each document: how many
;; states, how much room they take, and how much of that no other document
;; shares.  Space comes back in two steps.  Forgetting a document's history
;; (d) sets it aside and can be taken back (u); pruning (x) deletes the
;; forgotten histories and every snapshot no kept history names, and is the
;; one thing here that cannot be undone.  The documents themselves are
;; never touched.

;;; Code:
(require 'tabulated-list)
(require 'subr-x)

(defvar vellumory-program)
(declare-function vellumory--cli "vellumory-edit" (args callback &optional buffer input failure))
(declare-function vellumory-open "vellumory" (file))

(defvar-local vellumory-store--report nil
  "What the worker last said the store holds.")

(defvar vellumory-store--worker nil
  "The worker program last asked, and whether it has the store commands.")

(defun vellumory-store--size (bytes)
  "BYTES for a person to read."
  (if (numberp bytes) (file-size-human-readable bytes 'iec " ") "?"))

(defun vellumory-store--status (row)
  "What is unusual about the history ROW, as a word or two."
  (cond ((alist-get 'forgotten row) (propertize "forgotten" 'face 'warning))
        ((not (alist-get 'present row)) (propertize "file missing" 'face 'shadow))
        (t "")))

(defun vellumory-store--name (file)
  "FILE as its name first, then where it is: names are what one looks for."
  (concat (file-name-nondirectory file) "  "
          (propertize (abbreviate-file-name (file-name-directory file)) 'face 'shadow)))

(defun vellumory-store--by (key)
  "A sorting predicate for list entries by the number under KEY."
  (lambda (a b) (< (alist-get key (car a)) (alist-get key (car b)))))

(defun vellumory-store--summary (report)
  "One line on REPORT: how much the store holds and what pruning frees."
  (let* ((rows (append (alist-get 'histories report) nil))
         (set-aside (seq-count (lambda (row) (alist-get 'forgotten row)) rows))
         (free (alist-get 'reclaimable report)))
    (format "%d document%s, %s in %d snapshot%s%s"
            (- (length rows) set-aside) (if (= (- (length rows) set-aside) 1) "" "s")
            (vellumory-store--size (alist-get 'bytes report))
            (alist-get 'objects report) (if (= (alist-get 'objects report) 1) "" "s")
            (if (and (zerop set-aside) (zerop (alist-get 'objects free)))
                ""
              (format "; pruning frees %s (%d forgotten)"
                      (vellumory-store--size (alist-get 'bytes free)) set-aside)))))

(defun vellumory-store--render (report)
  "Show REPORT in the current store buffer."
  (setq vellumory-store--report report)
  (setq tabulated-list-entries
        (mapcar
         (lambda (row)
           (list row
                 (vector (vellumory-store--name (alist-get 'path row))
                         (number-to-string (alist-get 'states row))
                         (vellumory-store--size (alist-get 'bytes row))
                         (vellumory-store--size (alist-get 'own row))
                         (format-time-string "%Y-%m-%d %H:%M" (/ (alist-get 'time row) 1000))
                         (vellumory-store--status row))))
         (alist-get 'histories report)))
  (setq mode-line-process (concat " " (vellumory-store--summary report)))
  (tabulated-list-print t))

(defun vellumory-store--run (args then)
  "Run the worker with ARGS and call THEN with its answer in this buffer."
  (require 'vellumory)
  (unless (executable-find vellumory-program)
    (user-error "Vellumory's worker program `%s' was not found: M-x vellumory-doctor says how to get it"
                vellumory-program))
  ;; The prebuilt worker of 0.1.3 has no store commands.
  (unless (equal (car vellumory-store--worker) vellumory-program)
    (setq vellumory-store--worker
          (cons vellumory-program
                (eq 0 (ignore-errors (call-process vellumory-program nil nil nil "store" "--help"))))))
  (unless (cdr vellumory-store--worker)
    (user-error "This worker program is older than the Lisp and cannot list the store: it needs the worker of 0.1.4 or later, or one built from source"))
  (vellumory--cli args then (current-buffer)))

(defun vellumory-store-refresh (&optional then)
  "Read the store again.
THEN, when given, is called afterwards with the report."
  (interactive)
  (vellumory-store--run '("store")
                        (lambda (report)
                          (vellumory-store--render report)
                          (when then (funcall then report)))))

(defun vellumory-store--row ()
  "The history on this line."
  (or (tabulated-list-get-id) (user-error "No document on this line")))

(defun vellumory-store-visit ()
  "Open the document on this line."
  (interactive)
  (let ((file (alist-get 'path (vellumory-store--row))))
    (unless (file-exists-p file) (user-error "The file is gone: %s" (abbreviate-file-name file)))
    (vellumory-open file)))

(defun vellumory-store--forget (rows)
  "Set the histories ROWS aside and say how to take that back."
  (vellumory-store--run
   (cons "forget" (mapcar (lambda (row) (alist-get 'id row)) rows))
   (lambda (_)
     (vellumory-store-refresh
      (lambda (report)
        (message "Forgotten: %s.  %s restores, %s frees %s for good"
                 (if (cdr rows) (format "%d histories" (length rows))
                   (file-name-nondirectory (alist-get 'path (car rows))))
                 (substitute-command-keys "\\[vellumory-store-restore]")
                 (substitute-command-keys "\\[vellumory-store-prune]")
                 (vellumory-store--size (alist-get 'bytes (alist-get 'reclaimable report)))))))))

(defun vellumory-store-forget ()
  "Set the history of the document on this line aside.
The document stays as it is, and so do the snapshots until the store is
pruned; until then \\[vellumory-store-restore] brings the history back."
  (interactive)
  (let ((row (vellumory-store--row)))
    (when (alist-get 'forgotten row) (user-error "Already forgotten"))
    (vellumory-store--forget (list row))))

(defun vellumory-store-forget-missing ()
  "Set aside every history whose document is no longer where it was.
A moved or renamed document starts a new history at its next edit; the
old one stays behind under the old name."
  (interactive)
  (let ((rows (seq-filter (lambda (row) (not (or (alist-get 'present row) (alist-get 'forgotten row))))
                          (alist-get 'histories vellumory-store--report))))
    (unless rows (user-error "Every document with a history is still there"))
    (when (y-or-n-p (format "Forget the histor%s of %d missing document%s? "
                            (if (cdr rows) "ies" "y") (length rows) (if (cdr rows) "s" "")))
      (vellumory-store--forget rows))))

(defun vellumory-store-restore ()
  "Bring the forgotten history on this line back."
  (interactive)
  (let ((row (vellumory-store--row)))
    (unless (alist-get 'forgotten row) (user-error "This history is not forgotten"))
    (vellumory-store--run
     (list "restore" (alist-get 'id row))
     (lambda (_)
       (vellumory-store-refresh)
       (message "Restored the history of %s" (file-name-nondirectory (alist-get 'path row)))))))

(defun vellumory-store-prune ()
  "Delete the forgotten histories and the snapshots nothing names any more.
This cannot be undone, so it asks first and says how much goes.  Kept
histories lose nothing, and no document is touched."
  (interactive)
  (vellumory-store--run
   '("prune" "--dry-run")
   (lambda (plan)
     (if (and (zerop (alist-get 'objects plan)) (zerop (alist-get 'histories plan)))
         (message "Nothing to prune: forget a history first (%s)"
                  (substitute-command-keys "\\[vellumory-store-forget]"))
       (when (yes-or-no-p
              (format "Delete %d snapshot%s (%s) and %d forgotten histor%s for good? "
                      (alist-get 'objects plan) (if (= (alist-get 'objects plan) 1) "" "s")
                      (vellumory-store--size (alist-get 'bytes plan))
                      (alist-get 'histories plan) (if (= (alist-get 'histories plan) 1) "y" "ies")))
         (vellumory-store--run
          '("prune")
          (lambda (done)
            (vellumory-store-refresh)
            (message "Pruned: %s freed" (vellumory-store--size (alist-get 'bytes done))))))))))

(defvar vellumory-store-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "RET" #'vellumory-store-visit)
    (keymap-set map "d" #'vellumory-store-forget)
    (keymap-set map "D" #'vellumory-store-forget-missing)
    (keymap-set map "u" #'vellumory-store-restore)
    (keymap-set map "x" #'vellumory-store-prune)
    (keymap-set map "g" #'vellumory-store-refresh)
    map))

(define-derived-mode vellumory-store-mode tabulated-list-mode "PDF Store"
  "The snapshots Vellumory keeps, by document.
Size is what a document's states take; Frees is the part no other
document shares, which forgetting it and pruning would give back.
\\{vellumory-store-mode-map}"
  (setq tabulated-list-format
        `[("Document" 46 t) ("States" 7 ,(vellumory-store--by 'states) :right-align t)
          ("Size" 10 ,(vellumory-store--by 'bytes) :right-align t)
          ("Frees" 10 ,(vellumory-store--by 'own) :right-align t)
          ("Last change" 17 ,(vellumory-store--by 'time)) ("" 12 t)])
  (setq tabulated-list-sort-key '("Size" . t))
  (setq tabulated-list-padding 1)
  (tabulated-list-init-header))

;;;###autoload
(defun vellumory-store ()
  "List what the snapshot store holds, to forget histories and free space."
  (interactive)
  (let ((buffer (get-buffer-create "*Vellumory store*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'vellumory-store-mode) (vellumory-store-mode))
      (vellumory-store-refresh
       (lambda (report) (message "Store: %s" (vellumory-store--summary report)))))
    (pop-to-buffer buffer)))

(provide 'vellumory-store)
;;; vellumory-store.el ends here
