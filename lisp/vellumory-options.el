;;; vellumory-options.el --- Options changed while you read -*- lexical-binding: t; -*-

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
;; The options that shape how documents look and behave, changed from the
;; menus (`vellumory-dispatch-settings', `vellumory-dispatch-book', the
;; right-click menu) with the documents in view following at once.  A change
;; holds for the session.  `vellumory-options-save' keeps the changes through
;; Customize, `vellumory-options-copy' writes them as Lisp for an init file,
;; `vellumory-options-reset' returns to the defaults.
;;
;; An option is read after its Customize type: a switch is turned, one of a
;; few choices is the next of them, a number is typed.

;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'wid-edit)
(require 'cus-edit)

(defvar vellumory--pages)
(defvar vellumory-header-line)
(declare-function vellumory--header-line "vellumory" ())
(declare-function vellumory--layout-preserving "vellumory" ())
(declare-function vellumory--recolour "vellumory" ())

(defconst vellumory-options--known
  '((vellumory-page-gap "Gap between pages" "px")
    (vellumory-spread-gap "Gap between two pages side by side" "px")
    (vellumory-content-padding "Margin kept when fitting the content" "px")
    (vellumory-spread "Open with")
    (vellumory-single-page "Open one page at a time")
    (vellumory-open-as-book "Open in the book view")
    (vellumory-follow-document-display "Open as the document asks")
    (vellumory-show-thumbnails "Open with page previews")
    (vellumory-book-cover "Books start with a cover alone")
    (vellumory-book-adapt "One page in a tall window")
    (vellumory-book-spine "Fold between the pages" "px")
    (vellumory-book-margin "Margin around the pages" "px")
    (vellumory-book-turn-style "Page turn")
    (vellumory-book-turn "Time a turn takes" "s")
    (vellumory-theme "Page colours")
    (vellumory-desk-follows-pages "Surround in the pages' shade")
    (vellumory-smooth-scroll "Smooth scrolling")
    (vellumory-smooth-scroll-duration "Time a scroll takes" "s")
    (vellumory-wheel-step "A notch of the wheel" "px")
    (vellumory-header-line "Header line")
    (vellumory-watch-file "Reload when the file changes")
    (vellumory-thumbnail-width "Width of page previews" "px")
    (vellumory-link-preview "Preview links under the mouse")
    (vellumory-link-preview-delay "Wait before a link's preview" "s")
    (vellumory-note-preview "Show notes under the mouse")
    (vellumory-confirm-external-links "Ask before leaving the document")
    (vellumory-note-input "Notes are typed in")
    (vellumory-annotation-text-size "Size of text written on pages" "pt")
    (vellumory-present-transitions "Page transitions")
    (vellumory-present-follow-durations "Advance as the document asks")
    (vellumory-present-monitor "Present on")
    (vellumory-present-background "Colour around the pages"))
  "The options the menus offer, each as (VARIABLE LABEL [UNIT]).")

(defvar vellumory-options--changed nil
  "Options set from a menu in this session and not saved since.")

(defun vellumory-options-label (variable)
  "Return what the menus call VARIABLE."
  (or (nth 1 (assq variable vellumory-options--known)) (symbol-name variable)))

(defun vellumory-options-type (variable)
  "Return the Customize type of VARIABLE as its definition gives it."
  (get variable 'custom-type))

(defun vellumory-options-standard (variable)
  "Return the value VARIABLE has when nothing sets it."
  (eval (car (get variable 'standard-value)) t))

(defun vellumory-options-changed-p (variable)
  "Return non-nil if VARIABLE has another value than its standard one."
  (not (equal (default-value variable) (vellumory-options-standard variable))))

(defun vellumory-options--choices (type)
  "Return the constants of the Customize TYPE, a choice, as (VALUE . TAG) each."
  (and (eq (car-safe type) 'choice)
       (cl-loop for alternative in (cdr type)
                when (eq (car-safe alternative) 'const)
                collect (let ((value (car (last alternative))))
                          (cons value (or (plist-get (cdr alternative) :tag) (format "%s" value)))))))

(defun vellumory-options--other (type)
  "Return the alternative of the Customize TYPE, a choice, that is no constant."
  (and (eq (car-safe type) 'choice)
       (cl-find-if-not (lambda (alternative) (eq (car-safe alternative) 'const)) (cdr type))))

(defun vellumory-options-text (variable value)
  "Return VALUE of VARIABLE as the menus show it."
  (let* ((type (vellumory-options-type variable))
         (unit (nth 2 (assq variable vellumory-options--known)))
         (choice (assoc value (vellumory-options--choices type))))
    (cond ((eq type 'boolean) (if value "on" "off"))
          (choice (cdr choice))
          ((numberp value) (if unit (format "%s %s" value unit) (format "%s" value)))
          ((stringp value) value)
          (t (format "%S" value)))))

(defun vellumory-options-read (variable)
  "Ask for a new value of VARIABLE, after its Customize type, and return it.
A switch is turned and one of a few choices becomes the next without asking."
  (let* ((value (default-value variable)) (type (vellumory-options-type variable))
         (label (vellumory-options-label variable))
         (unit (nth 2 (assq variable vellumory-options--known)))
         (choices (vellumory-options--choices type)) (other (vellumory-options--other type))
         (number (lambda (prompt)
                   (read-number (format "%s%s: " prompt (if unit (format " (%s)" unit) ""))
                                (if (numberp value) value (vellumory-options-standard variable))))))
    (cond ((eq type 'boolean) (not value))
          ((and choices (not other))
           (car (or (cadr (member (assoc value choices) choices)) (car choices))))
          (choices
           ;; A number, or nothing for what the constant stands for.
           (let* ((none (car choices))
                  (typed (read-string (format "%s%s, empty for “%s”: " label (if unit (format " (%s)" unit) "")
                                              (cdr none))
                                      (and (not (equal value (car none))) (format "%s" value)))))
             (if (string-blank-p typed) (car none) (car (read-from-string typed)))))
          ((memq (or (car-safe type) type) '(number natnum integer float)) (funcall number label))
          ((eq type 'color) (read-color (format "%s: " label)))
          ((eq type 'string) (read-string (format "%s: " label) value))
          (t (car (read-from-string (read-string (format "%s (Lisp): " label) (format "%S" value))))))))

(defconst vellumory-options--laid-out
  '(vellumory-page-gap vellumory-spread-gap vellumory-content-padding vellumory-book-spine
    vellumory-book-margin vellumory-book-adapt)
  "Options that say where pages are: a change lays the documents in view out again.")

(defun vellumory-options-apply (&optional variable)
  "Show the documents in view after the options as they are now.
VARIABLE is the one that changed, when one did: only what it changes is
drawn again, and nothing for one that says how to behave from now on."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'vellumory-mode)
        (when (memq variable '(nil vellumory-header-line))
          (if vellumory-header-line (setq-local header-line-format '(:eval (vellumory--header-line)))
            (kill-local-variable 'header-line-format)))
        (when (and vellumory--pages (get-buffer-window buffer t))
          (with-selected-window (get-buffer-window buffer t)
            (cond ((memq variable '(nil vellumory-theme vellumory-desk-follows-pages)) (vellumory--recolour))
                  ((memq variable vellumory-options--laid-out) (vellumory--layout-preserving)))))))))

(defun vellumory-options-set (variable value)
  "Set VARIABLE to VALUE for this session; the documents in view follow.
VALUE must be one its Customize type allows."
  (unless (widget-apply (widget-convert (vellumory-options-type variable)) :match value)
    (user-error "%s cannot be %S" (vellumory-options-label variable) value))
  (customize-set-variable variable value)
  (cl-pushnew variable vellumory-options--changed)
  (vellumory-options-apply variable)
  value)

(defun vellumory-options-toggle (variable)
  "Change VARIABLE as the menus do: turn a switch, take the next choice, or ask."
  (vellumory-options-set variable (vellumory-options-read variable))
  (message "%s: %s" (vellumory-options-label variable) (vellumory-options-text variable (default-value variable))))

(defun vellumory-options--lisp ()
  "Return the options that differ from their defaults as Lisp for an init file."
  (let ((changed (cl-remove-if-not #'vellumory-options-changed-p (mapcar #'car vellumory-options--known))))
    (and changed
         (concat "(setq "
                 (mapconcat (lambda (variable)
                              (let ((value (default-value variable)))
                                (format "%s %s%S" variable
                                        (if (or (consp value) (and (symbolp value) value (not (eq value t)))) "'" "")
                                        value)))
                            changed "\n      ")
                 ")\n"))))

;;;###autoload
(defun vellumory-options-copy ()
  "Copy the options that differ from their defaults, as Lisp for an init file."
  (interactive)
  (if-let* ((lisp (vellumory-options--lisp)))
      (progn (kill-new lisp)
             (message "Copied, for your init file:\n%s" (string-trim-right lisp)))
    (message "Every option of the menus has its default")))

;;;###autoload
(defun vellumory-options-save ()
  "Keep the options changed from the menus for later sessions, through Customize."
  (interactive)
  (if (null vellumory-options--changed) (message "Nothing was changed from the menus since the last save")
    (dolist (variable vellumory-options--changed) (customize-mark-to-save variable))
    (condition-case err
        (progn (custom-save-all)
               (message "Saved %s" (mapconcat #'vellumory-options-label (reverse vellumory-options--changed) ", "))
               (setq vellumory-options--changed nil))
      (error (user-error "Customize could not save them (%s); `vellumory-options-copy' gives them as Lisp"
                         (error-message-string err))))))

;;;###autoload
(defun vellumory-options-reset ()
  "Return every option of the menus to its default, for this session."
  (interactive)
  (let ((changed (cl-remove-if-not #'vellumory-options-changed-p (mapcar #'car vellumory-options--known))))
    (cond ((null changed) (message "Every option of the menus has its default"))
          ((y-or-n-p (format "Return to the defaults: %s? " (mapconcat #'vellumory-options-label changed ", ")))
           (dolist (variable changed)
             (customize-set-variable variable (vellumory-options-standard variable))
             (cl-pushnew variable vellumory-options--changed))
           (vellumory-options-apply)
           (message "The defaults again; not saved")))))

(provide 'vellumory-options)
;;; vellumory-options.el ends here
