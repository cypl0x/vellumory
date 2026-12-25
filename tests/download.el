;;; download.el --- A new user meets a release's archive -*- lexical-binding: t; -*-

;;; Commentary:
;; Run by `Build.lean archive-check' in an Emacs with an empty home and
;; nothing of Nix's on the PATH.  Arguments: a PDF, and the directory that
;; holds the archive with its sum, or the word "released" to get both from
;; GitHub.  The Lisp is the repository's, as Doom, straight.el or package-vc
;; install it; the worker has to be downloaded, checked against its sum and
;; unpacked, it has to be this version's and not an earlier release's, and it
;; has to open the document.

;;; Code:
(setq load-prefer-newer t)
(add-to-list 'load-path (expand-file-name "lisp"))
(require 'vellumory)
(require 'vellumory-download)

(defvar download-directory nil "Where the archive and its sum are, in place of GitHub.")

(defun download-fail (format-string &rest arguments)
  "Say what failed, after FORMAT-STRING and ARGUMENTS, and end Emacs with an error."
  (message "✗ %s" (apply #'format format-string arguments))
  (kill-emacs 1))

(defun download-wait (what seconds test)
  "Wait up to SECONDS for TEST; end with an error naming WHAT when it fails."
  (let ((start (float-time)))
    (while (not (funcall test))
      (when (> (- (float-time) start) seconds) (download-fail "%s: not within %d s" what seconds))
      (accept-process-output nil 0.05))
    (message "✓ %s (%.1f s)" what (- (float-time) start))))

(defun download-local (url)
  "Stand in for GitHub: the bytes of the file URL names, as a release has it or not."
  (let ((file (expand-file-name (file-name-nondirectory url) download-directory)))
    (message "asked for %s" url)
    (unless (file-exists-p file) (signal 'vellumory-no-archive (list url)))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (buffer-string))))

(let ((file (pop command-line-args-left))
      (from (pop command-line-args-left)))
  (unless (and file from) (download-fail "arguments: a PDF, and a directory or \"released\""))
  (unless (equal from "released")
    (setq download-directory (expand-file-name from))
    (advice-add 'vellumory--fetch :override #'download-local))
  (when (vellumory-downloaded-program) (download-fail "a worker is downloaded already: this is no new user"))
  (when (executable-find "vellumory") (download-fail "there is a vellumory on the PATH already"))
  (let ((program (vellumory-download-worker)))
    (unless (file-executable-p program) (download-fail "no worker at %s" program))
    ;; An earlier release's worker is what a user gets while this one has no archive.
    (unless (string-search (concat "/" (vellumory--archive-name) "/") program)
      (download-fail "the worker is not of %s: %s" vellumory-version program))
    (message "✓ downloaded, checked and unpacked: %s" program)
    (let ((answer (with-temp-buffer
                    (unless (zerop (call-process program nil t nil "--version")) (download-fail "it does not run"))
                    (string-trim (buffer-string)))))
      (unless (string-search vellumory-version answer)
        (download-fail "it says %S, not %s" answer vellumory-version))
      (message "✓ it is %s" answer))
    (with-current-buffer (vellumory-open (expand-file-name file) t)
      (download-wait "it opens the document" 60 (lambda () (and vellumory--pages (> (length vellumory--pages) 0))))
      (unless (equal (car (process-command vellumory--process)) program)
        (download-fail "the document is read by %S" (process-command vellumory--process))))))

;;; download.el ends here
