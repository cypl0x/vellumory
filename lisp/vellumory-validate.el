;;; vellumory-validate.el --- PDF/A, PDF/UA and WTPDF validation -*- lexical-binding: t; -*-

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
;; `vellumory-validate' runs veraPDF through `vellumory validate' and shows
;; the failed rules with their checks.  Checks that name a page jump there;
;; `next-error' (M-g n) walks them.  The verdict is veraPDF's: PDF/UA also has
;; requirements only a person can judge (meaningful alt text, reading order).

;;; Code:
(require 'text-property-search)
(require 'cl-lib)
(require 'button)

(defvar vellumory-program)
(defvar vellumory--source-file)
(declare-function vellumory--cli-reading "vellumory-edit" (command args callback &optional buffer failure))
(declare-function vellumory-goto-page "vellumory" (page))
(declare-function vellumory--report-buffer "vellumory-install" (kind file))
(declare-function vellumory--report-begin "vellumory-install" (buffer))
(declare-function vellumory--choose "vellumory-install" (prompt collection))

(defconst vellumory-validation-profiles
  '(("auto (from the document's metadata)" . "0")
    ("PDF/A-1a" . "1a") ("PDF/A-1b" . "1b") ("PDF/A-2a" . "2a") ("PDF/A-2b" . "2b")
    ("PDF/A-2u" . "2u") ("PDF/A-3a" . "3a") ("PDF/A-3b" . "3b") ("PDF/A-3u" . "3u")
    ("PDF/A-4" . "4") ("PDF/A-4e" . "4e") ("PDF/A-4f" . "4f")
    ("PDF/UA-1" . "ua1") ("PDF/UA-2" . "ua2")
    ("WTPDF 1.0 reuse" . "wt1r") ("WTPDF 1.0 accessibility" . "wt1a"))
  "Validation profiles of veraPDF and their --flavour values.")

(defcustom vellumory-validation-own-profiles nil
  "Validation profiles of your own, offered beside veraPDF's.
An alist of names and files in veraPDF's profile format (XML)."
  :type '(alist :key-type (string :tag "Name") :value-type (file :tag "Profile"))
  :group 'vellumory)

(defcustom vellumory-validation-policy nil
  "File of your own rules every validation checks as well, or nil.
Schematron (.sch) or XSLT (.xsl) about veraPDF's XML report: a title,
embedded fonts, a producer.  XSLT is a program: use files you trust."
  :type '(choice (const :tag "None" nil) (file :tag "Policy"))
  :group 'vellumory)

(defcustom vellumory-validation-default-flavour "1b"
  "What a document that claims no standard is validated against.
One of veraPDF's flavours, such as \"2b\" or \"ua1\"; veraPDF's own
choice is \"1b\", PDF/A-1b.  It counts where the choice is left to the
document (`auto'), and for the files of a batch."
  :type '(choice (const "1a") (const "1b") (const "2a") (const "2b") (const "2u") (const "3a")
                 (const "3b") (const "3u") (const "4") (const "4e") (const "4f") (const "ua1")
                 (const "ua2") (const "wt1r") (const "wt1a"))
  :group 'vellumory)

(defcustom vellumory-validation-max-failures nil
  "After how many failed checks veraPDF stops validating a document, or nil.
With nil it checks all of every document.  With a number the answer to
whether a document conforms comes sooner for one that does not, in a
batch of many say; the report then says that it stopped, and its counts
are of what was checked until then."
  :type '(choice (const :tag "Check everything" nil) (natnum :tag "Failed checks"))
  :group 'vellumory)

(defun vellumory--read-validation-profile ()
  "Ask what to validate against: a flavour of veraPDF or a profile's file name."
  (let* ((choices (append vellumory-validation-profiles vellumory-validation-own-profiles
                          '(("profile file…" . file))))
         (chosen (cdr (assoc (vellumory--choose "Validate against: " choices) choices))))
    (cond ((eq chosen 'file) (expand-file-name (read-file-name "Validation profile (XML): " nil nil t)))
          ((rassoc chosen vellumory-validation-profiles) chosen)
          (t (expand-file-name chosen)))))

(defun vellumory--validation-arguments (flavour policy)
  "The worker's arguments for FLAVOUR, a profile's file name too, and POLICY."
  (dolist (file (list flavour policy))
    (when (and file (file-remote-p file)) (user-error "Not a local file: %s" file)))
  (append (list (if (file-name-absolute-p flavour) "--profile" "--flavour") flavour)
          (and policy (list "--policy" (expand-file-name policy)))
          (and (equal flavour "0") (not (equal vellumory-validation-default-flavour "1b"))
               (list "--default-flavour" vellumory-validation-default-flavour))
          (and (natnump vellumory-validation-max-failures) (> vellumory-validation-max-failures 0)
               (list "--max-failures" (number-to-string vellumory-validation-max-failures)))))

(defvar-local vellumory--validation-source nil)
(defvar-local vellumory--validation-flavour nil "What this report validated against.")
(defvar-local vellumory--validation-policy nil "The policy file of this report, or nil.")
(defvar-local vellumory--validation-passed nil "Non-nil if this report lists the rules kept too.")
(defvar-local vellumory--validation-logs nil "Non-nil if this report has veraPDF's log too.")

(defun vellumory--validation-jump (page)
  "Show zero-based PAGE of the validated document."
  (let ((source vellumory--validation-source))
    (unless (buffer-live-p source) (user-error "The document has been closed"))
    (pop-to-buffer source)
    (vellumory-goto-page (1+ page))))

(defvar-local vellumory--validation-report nil "The report of veraPDF, once it has answered.")
(defvar-local vellumory--validation-failure nil "Why veraPDF gave no report, or nil.")
(defvar-local vellumory--preflight nil "Preflight findings, once known (a vector).")

(defun vellumory--validation-redraw ()
  "Show veraPDF's report or that it still works, then the checks beyond it."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (cond (vellumory--validation-report (vellumory--validation-render vellumory--validation-report))
          (vellumory--validation-failure
           (insert (propertize (format "The validation did not finish: %s\n\n" vellumory--validation-failure) 'face 'error)))
          (t (insert (propertize "Validating with veraPDF…\n\n" 'face 'shadow))))
    (vellumory--preflight-insert vellumory--preflight)
    (goto-char (point-min))))

(defun vellumory--preflight-insert (findings)
  "The FINDINGS of checks beyond veraPDF, their pages as buttons."
  (insert (propertize "Beyond veraPDF" 'face 'bold) "\n"
          (propertize "What breaks, leaks or surprises in any PDF, conformance claimed or not.\n" 'face 'shadow))
  (cond ((null findings) (insert (propertize "Checking…\n" 'face 'shadow)))
        ((zerop (length findings)) (insert (propertize "✓ Nothing found\n" 'face 'success)))
        (t (seq-doseq (finding findings)
             (let ((severity (alist-get 'severity finding)) (start (point)))
               (insert (propertize (pcase severity ("error" "✗ ") ("warning" "⚠ ") (_ "· "))
                                   'face (pcase severity ("error" 'error) ("warning" 'warning) (_ 'shadow)))
                       (alist-get 'message finding))
               (seq-doseq (page (alist-get 'pages finding))
                 (insert " ")
                 (insert-text-button (format "p. %d" page) 'help-echo "Show this page"
                                     'action (let ((zero (1- page))) (lambda (_) (vellumory--validation-jump zero)))))
               (insert "\n")
               (put-text-property start (point) 'vellumory-finding finding))))))

(defun vellumory--validation-group (checks)
  "CHECKS as (CHECK . COUNT), identical page and message counted once, in order."
  (let (groups)
    (seq-doseq (check checks)
      (let ((same (seq-find (lambda (g) (and (equal (alist-get 'page (car g)) (alist-get 'page check))
                                              (equal (alist-get 'message (car g)) (alist-get 'message check))))
                            groups)))
        (if same (setcdr same (1+ (cdr same))) (push (cons check 1) groups))))
    (nreverse groups)))

(defun vellumory--preflight-summary (findings)
  "One line counting FINDINGS by severity, or nil while unknown."
  (when findings
    (let ((counts (mapcar (lambda (severity) (seq-count (lambda (f) (equal (alist-get 'severity f) severity)) findings))
                          '("error" "warning" "note"))))
      (if (zerop (length findings)) "Beyond veraPDF: nothing found"
        (format "Beyond veraPDF: %s (below, b)"
                (string-join (delq nil (cl-mapcar (lambda (n name) (and (> n 0) (format "%d %s%s" n name (if (= n 1) "" "s"))))
                                                  counts '("error" "warning" "note")))
                             ", "))))))

(defun vellumory--policy-insert (policy)
  "Insert the result of POLICY, if there is one: its name and the failed checks."
  (when policy
    (let ((failed (alist-get 'failed policy)) (problem (alist-get 'error policy)))
      (insert (propertize "Policy " 'face 'bold) (file-name-nondirectory (alist-get 'file policy)) "  "
              (cond (problem (propertize problem 'face 'error))
                    ((> failed 0) (propertize (format "%d failed" failed) 'face 'error))
                    ;; A rule whose context is nowhere in the report checks nothing.
                    ((zerop (alist-get 'passed policy)) (propertize "nothing was checked" 'face 'warning))
                    (t (propertize "met" 'face 'success)))
              (if problem "" (format ", %d passed" (alist-get 'passed policy)))
              "\n")
      (pcase-dolist (`(,check . ,count)
                     (vellumory--validation-group
                      (seq-remove (lambda (c) (equal (alist-get 'status c) "passed")) (alist-get 'checks policy))))
        (insert (propertize "✗ " 'face 'error)
                (propertize (or (alist-get 'message check) "")
                            'help-echo (format "%s\nat %s" (alist-get 'test check) (alist-get 'location check)))
                (if (> count 1) (propertize (format "  ×%d" count) 'face 'shadow) "")
                "\n"))
      (insert "\n"))))

(defun vellumory--validation-verdict (compliant)
  "The word for COMPLIANT, in its colour."
  (if compliant (propertize "COMPLIANT" 'face 'success) (propertize "NOT COMPLIANT" 'face 'error)))

(defun vellumory--validation-counts (result)
  "One line on the rules and checks of RESULT, a report or one profile's part."
  (format "%s rules failed (%s checks), %s passed (%s checks)"
          (alist-get 'failed_rules result) (alist-get 'failed_checks result)
          (alist-get 'passed_rules result) (alist-get 'passed_checks result)))

(defun vellumory--validation-render (report)
  "Insert veraPDF's REPORT: the verdict, the counts, the policy, each failed rule.
Under each rule, identical checks share one line."
  (let ((inhibit-read-only t) (compliant (alist-get 'compliant report))
        ;; A document that claims several standards is checked against each.
        (profiles (alist-get 'profiles report)) shown)
    (if (< (length profiles) 2)
        (insert (propertize (or (alist-get 'profile report) "Validation") 'face 'bold) "  "
                (vellumory--validation-verdict compliant) "\n"
                (vellumory--validation-counts report) "\n")
      (insert (propertize (format "%d standards claimed" (length profiles)) 'face 'bold) "  "
              (if compliant (vellumory--validation-verdict t)
                (propertize (format "%d of them NOT MET"
                                    (seq-count (lambda (p) (not (alist-get 'compliant p))) profiles))
                            'face 'error))
              "\n")
      (seq-doseq (profile profiles)
        (insert (if (alist-get 'compliant profile) (propertize "✓ " 'face 'success) (propertize "✗ " 'face 'error))
                (alist-get 'profile profile) "\n"
                (propertize (concat "  " (vellumory--validation-counts profile) "\n") 'face 'shadow))))
    (when (alist-get 'assumed report)
      (insert (propertize (format "The document claims no standard; it was checked against %s.\n"
                                  (replace-regexp-in-string " validation profile\\'" ""
                                                            (or (alist-get 'profile report) "PDF/A-1b")))
                          'face 'warning)))
    (when-let* ((most (alist-get 'stopped_after report)))
      (insert (propertize (format "veraPDF stopped after %d failed %s (vellumory-validation-max-failures):\nthe counts are of what it had checked until then.\n"
                                  most (if (= most 1) "check" "checks"))
                          'face 'warning)))
    (when (alist-get 'decrypted report)
      (insert (propertize (concat "veraPDF could not read the document with its password, as happens with some AES-256 documents.\n"
                                  "A copy without the encryption was checked: that the document is encrypted, which\n"
                                  "PDF/A forbids, is not among the rules below.\n")
                          'face 'warning)))
    (insert (propertize "Machine validation by veraPDF; some PDF/UA requirements need human review.\n"
                        'face 'shadow)
            (if-let* ((summary (vellumory--preflight-summary vellumory--preflight)))
                (concat (propertize summary 'face 'bold) "\n\n")
              "\n"))
    (vellumory--policy-insert (alist-get 'policy report))
    (cl-loop for rule across (cl-remove "passed" (alist-get 'rules report)
                                        :key (lambda (rule) (alist-get 'status rule)) :test #'equal)
             do
             (when (and (> (length profiles) 1) (not (equal shown (alist-get 'profile rule))))
               (setq shown (alist-get 'profile rule))
               (insert (propertize (concat shown "\n") 'face 'bold) "\n"))
             (let ((start (point)))
               (insert (propertize "✗ " 'face 'error)
                       (propertize (format "%s §%s-%s" (alist-get 'specification rule) (alist-get 'clause rule)
                                           (alist-get 'test_number rule))
                                   'face 'font-lock-keyword-face)
                       (format "  %s×\n" (alist-get 'failed_checks rule))
                       "  " (alist-get 'description rule) "\n")
               (put-text-property start (point) 'vellumory-rule rule))
             ;; Identical checks (one rule failing 225 times on a page) are one line.
             (pcase-dolist (`(,check . ,count) (vellumory--validation-group (alist-get 'checks rule)))
               (let ((page (alist-get 'page check)) (start (point)))
                 (insert "    ")
                 (if page
                     (insert-text-button (format "page %d" (1+ page))
                                         'action (lambda (_) (vellumory--validation-jump page))
                                         'help-echo "Show this page")
                   (insert (propertize "document" 'face 'shadow)))
                 (insert " · " (or (alist-get 'message check) "")
                         (if (> count 1) (propertize (format "  ×%d" count) 'face 'shadow) "") "\n")
                 (put-text-property start (point) 'vellumory-check check)))
             (insert "\n"))
    (when vellumory--validation-passed
      (let ((kept (seq-filter (lambda (rule) (equal (alist-get 'status rule) "passed")) (alist-get 'rules report))))
        (insert (propertize (format "Rules kept (%d)\n" (length kept)) 'face 'bold) "\n")
        (setq shown nil)
        (seq-doseq (rule kept)
          (when (and (> (length profiles) 1) (not (equal shown (alist-get 'profile rule))))
            (setq shown (alist-get 'profile rule))
            (insert (propertize (concat shown "\n") 'face 'shadow)))
          (insert (propertize "✓ " 'face 'success)
                  (propertize (format "%s §%s-%s" (alist-get 'specification rule) (alist-get 'clause rule)
                                      (alist-get 'test_number rule))
                              'face 'font-lock-keyword-face)
                  "\n"
                  (propertize (concat "  " (alist-get 'description rule) "\n") 'face 'shadow)))
        (insert "\n")))
    (when-let* ((logs (and vellumory--validation-logs (alist-get 'logs report))))
      (insert (propertize (format "veraPDF's log (%d)\n" (length logs)) 'face 'bold) "\n")
      (if (seq-empty-p logs)
          (insert (propertize "Its parser noted nothing of the file.\n" 'face 'shadow))
        (seq-doseq (entry logs)
          (let ((count (alist-get 'occurrences entry)))
            (insert (propertize (format "%-8s" (downcase (or (alist-get 'level entry) ""))) 'face 'shadow)
                    (or (alist-get 'message entry) "")
                    (if (and (integerp count) (> count 1)) (propertize (format "  ×%d" count) 'face 'shadow) "")
                    "\n"))))
      (insert "\n"))))

(defun vellumory--validation-next-error (n &optional reset)
  "`next-error-function': visit the Nth next check that names a page.
A negative N visits earlier checks; RESET starts from the top."
  (when reset (goto-char (point-min)))
  (let ((search (if (> n 0) #'text-property-search-forward #'text-property-search-backward))
        (count (abs n)) found)
    ;; Each check is one line: leave the current one before searching.
    (if (< n 0) (beginning-of-line) (unless reset (end-of-line)))
    (while (and (> count 0)
                (setq found (funcall search 'vellumory-check nil
                                     (lambda (_ v) (and v (alist-get 'page v))) t)))
      (cl-decf count))
    (unless found (user-error "No more checks with pages"))
    (goto-char (prop-match-beginning found))
    (vellumory--validation-jump (alist-get 'page (prop-match-value found)))))

(defun vellumory-validation-next-rule () "Next failed rule." (interactive)
  (forward-line 1)
  (while (and (not (eobp)) (not (and (get-text-property (point) 'vellumory-rule)
                                     (looking-at "✗"))))
    (forward-line 1)))

(defun vellumory-validation-previous-rule () "Previous failed rule." (interactive)
  (forward-line -1)
  (while (and (not (bobp)) (not (and (get-text-property (point) 'vellumory-rule) (looking-at "✗"))))
    (forward-line -1)))

(defun vellumory-validation-beyond ()
  "Go to the checks beyond veraPDF."
  (interactive)
  (goto-char (point-min))
  (re-search-forward "^Beyond veraPDF$")
  (beginning-of-line)
  (when (eq (window-buffer) (current-buffer)) (recenter 0)))

(defun vellumory--validation-repeat (flavour policy &optional passed logs)
  "Validate this report's document again, against FLAVOUR and POLICY.
PASSED is whether to list the rules kept too: t does, the symbol `off'
does not, and nil does as this report.  LOGS is the same for veraPDF's log."
  (let ((source vellumory--validation-source)
        (logs (if (memq logs '(t nil)) (or logs vellumory--validation-logs) nil))
        (passed (if (memq passed '(t nil)) (or passed vellumory--validation-passed) nil)))
    (unless (buffer-live-p source) (user-error "The document has been closed"))
    (with-current-buffer source (vellumory-validate flavour (or policy 'none) passed logs))))

(defun vellumory-validation-toggle-passed ()
  "Validate again and list the rules the document keeps too, or no longer.
veraPDF then reports every rule of the standard it checked, not only
those the document fails."
  (interactive nil vellumory-validation-mode)
  (vellumory--validation-repeat vellumory--validation-flavour vellumory--validation-policy
                                (if vellumory--validation-passed 'off t)))

(defun vellumory-validation-again ()
  "Validate the document again, as this report did."
  (interactive nil vellumory-validation-mode)
  (vellumory--validation-repeat vellumory--validation-flavour vellumory--validation-policy))

(defun vellumory-validation-check-policy (file)
  "Validate again and check the rules of the policy FILE too.
With a prefix argument, validate without a policy."
  (interactive (list (unless current-prefix-arg
                       (read-file-name "Policy (Schematron .sch or XSLT .xsl): " nil nil t)))
               vellumory-validation-mode)
  (vellumory--validation-repeat vellumory--validation-flavour (and file (expand-file-name file))))

(defun vellumory-validation-toggle-logs ()
  "Validate again and show veraPDF's log too, or no longer.
That is what its parser noted of the file while reading it, down to the
finest level: which stream lacks its end-of-line marker, which object
could not be read.  Each message is there once, with how often it came."
  (interactive nil vellumory-validation-mode)
  (vellumory--validation-repeat vellumory--validation-flavour vellumory--validation-policy nil
                                (if vellumory--validation-logs 'off t)))

(defvar vellumory-validation-mode-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "g" #'vellumory-validation-again)
    (keymap-set map "P" #'vellumory-validation-check-policy)
    (keymap-set map "n" #'vellumory-validation-next-rule)
    (keymap-set map "p" #'vellumory-validation-previous-rule)
    (keymap-set map "b" #'vellumory-validation-beyond)
    (keymap-set map "a" #'vellumory-validation-toggle-passed)
    (keymap-set map "l" #'vellumory-validation-toggle-logs)
    (keymap-set map "TAB" #'forward-button)
    (keymap-set map "<backtab>" #'backward-button)
    map))

(define-derived-mode vellumory-validation-mode special-mode "PDF Validation"
  "Browse veraPDF results and the checks beyond them.
RET on a page shows it; \\[next-error] walks checks.
\\{vellumory-validation-mode-map}"
  (buffer-disable-undo)
  (setq-local truncate-lines nil next-error-function #'vellumory--validation-next-error))

;;;###autoload
(defun vellumory-validate (flavour &optional policy passed logs)
  "Validate against FLAVOUR and show the report.
FLAVOUR is one of veraPDF's profiles or the absolute name of a file with
one of your own (`vellumory-validation-own-profiles').  POLICY is a file
of rules of your own to check as well, by default
`vellumory-validation-policy'; the symbol `none' means no policy.
With PASSED the report lists the rules the document keeps too (\\`a' in
the report), with LOGS what veraPDF's parser noted of the file (\\`l')."
  (interactive (list (vellumory--read-validation-profile)))
  (let* ((file (or vellumory--source-file (user-error "Validation needs a local file")))
         (source (current-buffer))
         (policy (if (eq policy 'none) nil (or policy vellumory-validation-policy)))
         (arguments (append (vellumory--validation-arguments flavour policy) (and passed '("--passed"))
                            (and logs '("--logs"))))
         (buffer (vellumory--report-buffer "Validation" file)))
    (with-current-buffer buffer
      (vellumory-validation-mode)
      (setq vellumory--validation-source source vellumory--validation-report nil vellumory--preflight nil
            vellumory--validation-flavour flavour vellumory--validation-policy policy
            vellumory--validation-passed passed vellumory--validation-logs logs)
      (vellumory--validation-redraw))
    (display-buffer buffer)
    ;; The checks beyond veraPDF take milliseconds (seconds for a large
    ;; document that says it is linearized); show them while it works.
    (let ((in-report (vellumory--report-begin buffer)))
      (vellumory--cli-reading "preflight" (list file)
                              (lambda (findings)
                                (funcall in-report (lambda ()
                                                     (setq vellumory--preflight (or findings []))
                                                     (vellumory--validation-redraw))))
                              buffer)
      (vellumory--cli-reading "validate" `(,@arguments ,file)
                              (lambda (report)
                                (funcall in-report (lambda ()
                                                     (setq vellumory--validation-report report)
                                                     (vellumory--validation-redraw)
                                                     (setq next-error-last-buffer buffer))))
                              buffer
                              (lambda (said)
                                (funcall in-report (lambda ()
                                                     (setq vellumory--validation-failure said)
                                                     (vellumory--validation-redraw))))))))

(provide 'vellumory-validate)
;;; vellumory-validate.el ends here
