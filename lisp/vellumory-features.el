;;; vellumory-features.el --- What a document is made of -*- lexical-binding: t; -*-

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
;; `vellumory-features' lists the objects a document is made of, as veraPDF
;; extracts them: fonts, images, colour spaces, ICC profiles, output intents,
;; annotations, embedded files, pages and more.  The list is a tree that
;; opens level by level.  An object tells which pages use it, directly or
;; through another object, and a page leads to the objects it uses.

;;; Code:
(require 'cl-lib)
(require 'button)
(require 'subr-x)

(defvar vellumory--source-file)
(declare-function vellumory--report-buffer "vellumory-install" (kind file))
(declare-function vellumory--report-begin "vellumory-install" (buffer))
(declare-function vellumory--cli-reading "vellumory-edit" (command args callback &optional buffer failure))
(declare-function vellumory-goto-page "vellumory" (page))

(defconst vellumory-features-kinds
  '("actions" "annotations" "colorSpace" "ds" "embeddedFile" "exGSt" "font" "formXobject" "iccProfile"
    "imageXobject" "informationDict" "interactiveFormField" "lowLevelInfo" "metadata" "outlines"
    "outputIntent" "page" "pattern" "postscriptXobject" "properties" "shading" "signature")
  "The kinds of objects veraPDF extracts.")

(defvar-local vellumory-features--source nil "The document's buffer.")
(defvar-local vellumory-features--wanted nil "The kinds asked for, or nil for all.")
(defvar-local vellumory-features--tree nil "The top nodes of the list.")
(defvar-local vellumory-features--places nil "Object id → its node's ancestors and itself, from the top.")
(defvar-local vellumory-features--users nil "Object id → the ids and page numbers that name it.")

;;;; Nodes: alists of a name, attributes, a text and children

(defun vellumory-features--name (node) "NODE's name." (alist-get 'name node))
(defun vellumory-features--children (node) "NODE's children, a vector." (or (alist-get 'children node) []))
(defun vellumory-features--id (node) "The id of the object NODE describes or names." (alist-get 'id (alist-get 'attributes node)))

(defun vellumory-features--page (node)
  "The number of the page NODE describes, from 1, or nil."
  (when-let* (((equal (vellumory-features--name node) "page"))
              (number (alist-get 'orderNumber (alist-get 'attributes node))))
    (string-to-number number)))

(defun vellumory-features--reference-p (node)
  "Whether NODE only names an object that is described elsewhere."
  (and (vellumory-features--id node) (zerop (length (vellumory-features--children node)))
       (not (alist-get 'text node))))

(defun vellumory-features--index (top)
  "Record where the objects under the nodes TOP are described, and who uses them."
  (setq vellumory-features--places (make-hash-table :test #'equal)
        vellumory-features--users (make-hash-table :test #'equal))
  (cl-labels ((walk (node above user)
                (let ((id (vellumory-features--id node)) (path (cons node above)))
                  (when id
                    (when user (cl-pushnew user (gethash id vellumory-features--users) :test #'equal))
                    (unless (or (vellumory-features--reference-p node) (gethash id vellumory-features--places))
                      (puthash id (reverse path) vellumory-features--places)))
                  (let ((user (or (vellumory-features--page node) id user)))
                    (seq-doseq (child (vellumory-features--children node)) (walk child path user))))))
    (dolist (node top) (walk node nil nil))))

(defun vellumory-features--pages-using (id)
  "The numbers of the pages that use the object ID, also through others."
  (let ((seen (make-hash-table :test #'equal)) (queue (list id)) pages)
    (while queue
      (dolist (user (gethash (pop queue) vellumory-features--users))
        (unless (gethash user seen)
          (puthash user t seen)
          (if (integerp user) (push user pages) (push user queue)))))
    (sort pages #'<)))

;;;; Words

(defun vellumory-features--words (name)
  "NAME, veraPDF's for an element, as words: iccProfile is ICC profile."
  (if (string-search ":" name) name             ; an element of the XMP packet
    (let ((case-fold-search nil))
      (thread-last (replace-regexp-in-string "\\([a-z]\\)\\([A-Z]\\)" "\\1 \\2" name)
                   (downcase)
                   (replace-regexp-in-string "\\_<\\(?:icc\\|cmm\\|pdf\\|xmp\\|url\\|id\\)\\_>" #'upcase)
                   (replace-regexp-in-string "\\_<dicts\\_>" "dictionaries")
                   (replace-regexp-in-string "\\_<dict\\_>" "dictionary")
                   (replace-regexp-in-string "\\_<xobject" "XObject")
                   (replace-regexp-in-string "\\_<ex gst" "graphics state")))))

(defconst vellumory-features--telling
  '("title" "baseFont" "fontName" "fileName" "fullyQualifiedName" "name" "description"
    "outputConditionIdentifier" "family" "subType" "subtype" "type")
  "Children whose text tells objects of a kind apart, the best first.")

(defun vellumory-features--telling-text (node)
  "What tells NODE from others of its kind, or nil."
  (or (alist-get 'text node)
      (cl-loop for name in vellumory-features--telling
               thereis (cl-loop for child across (vellumory-features--children node)
                                thereis (and (equal (vellumory-features--name child) name)
                                             (alist-get 'text child))))))

(defun vellumory-features--label (node)
  "NODE in one line."
  (let* ((page (vellumory-features--page node))
         (reference (vellumory-features--reference-p node))
         (id (vellumory-features--id node))
         (described (if-let* ((reference) (path (gethash id vellumory-features--places))) (car (last path)) node))
         (count (length (vellumory-features--children node)))
         (telling (vellumory-features--telling-text described))
         (all (alist-get 'attributes node))
         (box (mapcar (lambda (key) (alist-get key all)) '(llx lly urx ury)))
         (attributes (if (not (memq nil box))
                         ;; A rectangle, as PDF writes it: left, bottom, right, top.
                         (list (mapconcat (lambda (n) (format "%g" (string-to-number n))) box " "))
                       (cl-loop for (key . value) in all
                                unless (memq key '(id orderNumber))
                                collect (if (eq key 'key) value
                                          (format "%s %s" (vellumory-features--words (symbol-name key)) value))))))
    (concat (propertize (if page (format "page %d" page) (vellumory-features--words (vellumory-features--name node)))
                        'face (if reference 'link 'font-lock-keyword-face))
            (if attributes (concat "  " (string-join attributes "  ")) "")
            (if telling (concat "  " (truncate-string-to-width (string-replace "\n" " " telling) 200 nil nil t)) "")
            (if id (propertize (concat "  " id) 'face 'shadow) "")
            (if (> count 0) (propertize (format "  (%d)" count) 'face 'shadow) ""))))

;;;; The tree in its buffer: a line knows its node and depth

(defvar vellumory-features--mouse-map
  (let ((map (make-sparse-keymap))) (keymap-set map "<mouse-2>" #'vellumory-features-click) map)
  "Keymap of a line's triangle and name, which a click follows as it does links.")

(defun vellumory-features--insert (node depth)
  "Insert the line of NODE at DEPTH."
  (let ((start (point)) (parent (> (length (vellumory-features--children node)) 0)))
    (insert (make-string (* 2 depth) ?\s) (if parent "▸ " "  "))
    (let ((name (point)))
      (insert (vellumory-features--label node))
      (when (or parent (vellumory-features--reference-p node))
        (add-text-properties (- name 2) (or (next-single-property-change name 'face) (point))
                             (list 'keymap vellumory-features--mouse-map 'follow-link t 'mouse-face 'highlight))))
    (insert "\n")
    (add-text-properties start (point) (list 'vellumory-node node 'vellumory-depth depth))))

(defun vellumory-features--insert-users (node depth)
  "Insert the pages that use the object NODE describes, at DEPTH."
  (when-let* ((id (vellumory-features--id node)) (pages (vellumory-features--pages-using id)))
    (let ((start (point)) (shown (take 30 pages)))
      (insert (make-string (* 2 depth) ?\s) "  "
              (propertize (if (cdr pages) "used on pages" "used on page") 'face 'font-lock-keyword-face) "  ")
      (dolist (page shown)
        (insert-text-button (number-to-string page) 'help-echo "Show this page"
                            'action (lambda (_) (vellumory-features--show-page page)))
        (insert " "))
      (when (nthcdr 30 pages) (insert (format "and %d more" (- (length pages) 30))))
      (insert "\n")
      (add-text-properties start (point) (list 'vellumory-depth depth)))))

(defun vellumory-features--node () "The node of this line." (get-text-property (line-beginning-position) 'vellumory-node))
(defun vellumory-features--depth () "The depth of this line." (get-text-property (line-beginning-position) 'vellumory-depth))

(defun vellumory-features--open-p ()
  "Whether what is under this line's node is shown."
  (let ((depth (vellumory-features--depth)))
    (save-excursion (forward-line 1)
                    (and (not (eobp)) depth (> (or (vellumory-features--depth) 0) depth)))))

(defun vellumory-features--mark (open)
  "Show this line's node as OPEN or closed."
  (save-excursion
    (beginning-of-line)
    (when (re-search-forward "[▸▾]" (line-end-position) t)
      (let ((properties (text-properties-at (match-beginning 0))))
        (replace-match (apply #'propertize (if open "▾" "▸") properties))))))

(defun vellumory-features--open ()
  "Show what is under this line's node."
  (when-let* ((node (vellumory-features--node))
              ((> (length (vellumory-features--children node)) 0))
              ((not (vellumory-features--open-p))))
    (let ((inhibit-read-only t) (depth (1+ (vellumory-features--depth))))
      (vellumory-features--mark t)
      (save-excursion
        (forward-line 1)
        (vellumory-features--insert-users node depth)
        (seq-doseq (child (vellumory-features--children node)) (vellumory-features--insert child depth))))))

(defun vellumory-features--close ()
  "Hide what is under this line's node."
  (when (vellumory-features--open-p)
    (let ((inhibit-read-only t) (depth (vellumory-features--depth)))
      (vellumory-features--mark nil)
      (save-excursion
        (forward-line 1)
        (let ((start (point)))
          (while (and (not (eobp)) (> (or (vellumory-features--depth) 0) depth)) (forward-line 1))
          (delete-region start (point)))))))

(defun vellumory-features-toggle (&optional all)
  "Open or close the node of this line.
With a prefix argument ALL, open everything under it."
  (interactive "P" vellumory-features-mode)
  (cond ((not all) (if (vellumory-features--open-p) (vellumory-features--close) (vellumory-features--open)))
        ((vellumory-features--node)
         (let ((size (cl-labels ((size (node) (cl-loop for child across (vellumory-features--children node)
                                                       sum (1+ (size child)))))
                       (size (vellumory-features--node))))
               (depth (vellumory-features--depth)))
           (when (or (< size 20000) (y-or-n-p (format "Show %d lines? " size)))
             (save-excursion
               (vellumory-features--open)
               (forward-line 1)
               (while (and (not (eobp)) (> (or (vellumory-features--depth) 0) depth))
                 (vellumory-features--open)
                 (forward-line 1))))))))

(defun vellumory-features--reveal (path)
  "Open the nodes of PATH, from the top, and go to the last one's line."
  (goto-char (point-min))
  (cl-loop for (node . deeper) on path do
           (while (and (not (eobp)) (not (eq (vellumory-features--node) node))) (forward-line 1))
           (when deeper (vellumory-features--open) (forward-line 1)))
  (back-to-indentation))

(defun vellumory-features--show-page (page)
  "Show PAGE, from 1, of the document."
  (let ((source vellumory-features--source))
    (unless (buffer-live-p source) (user-error "The document has been closed"))
    (pop-to-buffer source)
    (vellumory-goto-page page)))

(defun vellumory-features-visit ()
  "Show this line's page, or go to the object it names, or open or close it."
  (interactive nil vellumory-features-mode)
  (let ((node (vellumory-features--node)))
    (cond ((button-at (point)) (push-button))
          ((null node) (forward-button 1))
          ((vellumory-features--page node) (vellumory-features--show-page (vellumory-features--page node)))
          ((vellumory-features--reference-p node)
           (let ((path (or (gethash (vellumory-features--id node) vellumory-features--places)
                           (user-error "Its kind is not in the list (%s lists others)"
                                       (substitute-command-keys "\\[vellumory-features-choose]")))))
             (push-mark nil t)
             (vellumory-features--reveal path)
             (vellumory-features--open)))
          (t (vellumory-features-toggle)))))

(defun vellumory-features-click (event)
  "Open or close the node whose triangle EVENT clicks; on its name, visit it."
  (interactive "e" vellumory-features-mode)
  (mouse-set-point event)
  (if (memq (char-after) '(?▸ ?▾)) (vellumory-features-toggle) (vellumory-features-visit)))

(defun vellumory-features-up ()
  "Go to the node this line's is under."
  (interactive nil vellumory-features-mode)
  (let ((depth (or (vellumory-features--depth) 0)))
    (when (zerop depth) (user-error "Already at the top"))
    (while (>= (or (vellumory-features--depth) 0) depth) (forward-line -1))
    (back-to-indentation)))

(defun vellumory-features--choices ()
  "The objects to choose from, as (LABEL . ID): named ones first, by kind."
  (let (named others)
    (maphash (lambda (id path)
               (let* ((node (car (last path)))
                      (choice (cons (substring-no-properties (vellumory-features--label node)) id)))
                 (if (vellumory-features--telling-text node) (push choice named) (push choice others))))
             vellumory-features--places)
    (cl-flet ((sorted (choices) (sort choices (lambda (a b) (string< (car a) (car b))))))
      (append (sorted named) (sorted others)))))

(defun vellumory-features-find (id)
  "Go to the object ID, chosen by its kind and name."
  (interactive
   (let* ((choices (or (vellumory-features--choices) (user-error "No objects with names of their own here")))
          (table (lambda (string predicate action)
                   (if (eq action 'metadata)
                       `(metadata (category . vellumory-object) (display-sort-function . identity)
                                  (group-function
                                   . ,(lambda (label transform)
                                        (if transform label (substring label 0 (string-search "  " label))))))
                     (complete-with-action action choices string predicate)))))
     (list (cdr (assoc (completing-read "Object: " table nil t) choices))))
   vellumory-features-mode)
  (push-mark nil t)
  (vellumory-features--reveal (gethash id vellumory-features--places))
  (vellumory-features--open))

(defun vellumory-features--top (report)
  "The nodes REPORT starts with: the kinds, also those veraPDF calls resources."
  (cl-loop for node across (alist-get 'features report)
           append (if (equal (vellumory-features--name node) "documentResources")
                      (append (vellumory-features--children node) nil)
                    (list node))))

(defun vellumory-features--render (report)
  "Show REPORT, closed."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (setq vellumory-features--tree (vellumory-features--top report))
    (vellumory-features--index vellumory-features--tree)
    (if vellumory-features--tree
        (dolist (node vellumory-features--tree) (vellumory-features--insert node 0))
      (insert (propertize "The document has nothing of what was asked for.\n" 'face 'shadow)))
    (goto-char (point-min))))

(defun vellumory-features-again ()
  "List the document's objects again, as it is now."
  (interactive nil vellumory-features-mode)
  (let ((kinds vellumory-features--wanted) (source vellumory-features--source))
    (unless (buffer-live-p source) (user-error "The document has been closed"))
    (with-current-buffer source (vellumory-features kinds))))

(defun vellumory-features-choose (kinds)
  "List only objects of KINDS; of all kinds if there are none."
  (interactive (list (vellumory-features--read-kinds)) vellumory-features-mode)
  (setq vellumory-features--wanted kinds)
  (vellumory-features-again))

(defun vellumory-features--read-kinds ()
  "Ask for kinds of objects; nothing means all."
  (delete "" (completing-read-multiple "Kinds, separated by commas (default all): " vellumory-features-kinds nil t)))

(defvar vellumory-features-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "RET" #'vellumory-features-visit)
    (keymap-set map "TAB" #'vellumory-features-toggle)
    (keymap-set map "^" #'vellumory-features-up)
    (keymap-set map "s" #'vellumory-features-find)
    (keymap-set map "x" #'vellumory-features-choose)
    (keymap-set map "g" #'vellumory-features-again)
    (keymap-set map "n" #'next-line)
    (keymap-set map "p" #'previous-line)
    map))

(define-derived-mode vellumory-features-mode special-mode "PDF Objects"
  "Browse what a document is made of.
\\{vellumory-features-mode-map}"
  (buffer-disable-undo)
  (setq-local truncate-lines t))

;;;###autoload
(defun vellumory-features (&optional kinds)
  "List what the document is made of: fonts, images, colours, pages and more.
KINDS are the kinds of objects to list, from `vellumory-features-kinds';
nil means all.  With a prefix argument, ask for them.  veraPDF extracts them."
  (interactive (list (and current-prefix-arg (vellumory-features--read-kinds))))
  (let* ((file (or vellumory--source-file (user-error "Listing objects needs a local file")))
         (source (current-buffer))
         (buffer (vellumory--report-buffer "Objects" file)))
    (with-current-buffer buffer
      (vellumory-features-mode)
      (setq vellumory-features--source source vellumory-features--wanted kinds)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Looking at the document's objects with veraPDF…\n" 'face 'shadow))))
    (display-buffer buffer)
    (let ((in-report (vellumory--report-begin buffer)))
      (vellumory--cli-reading "features" `(,@(and kinds (list "--only" (string-join kinds ","))) ,file)
                              (lambda (report) (funcall in-report (lambda () (vellumory-features--render report))))
                              buffer
                              (lambda (said)
                                (funcall in-report
                                         (lambda ()
                                           (let ((inhibit-read-only t))
                                             (erase-buffer)
                                             (insert "The objects could not be listed: " said "\n")))))))))

(provide 'vellumory-features)
;;; vellumory-features.el ends here
