;;; vellumory-download.el --- Download the prebuilt worker -*- lexical-binding: t; -*-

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
;; When a document opens and no worker is found, Vellumory offers to
;; download the prebuilt worker of its own version for this system from the
;; project's GitHub release (`vellumory-worker-auto-download' says whether
;; it asks).  The archive is checked against the SHA-256 sum published
;; beside it, unpacked with tar under `vellumory--worker-root', and found
;; there from then on.  Archives exist for x86_64 Linux and Apple silicon,
;; and for aarch64 Linux from 0.1.4;
;; elsewhere the README says how to build the worker.
;; `vellumory-download-worker' downloads it by hand.

;;; Code:
(require 'url)
(require 'subr-x)

(defvar vellumory-program)
(defvar url-http-response-status)

(defconst vellumory-version "0.1.9"
  "This package's version, which names the worker archive it downloads.")

(defcustom vellumory-worker-auto-download 'ask
  "What to do when a document opens and the worker program is not found.
`ask' offers to download the prebuilt worker of this version for this
system from the project's GitHub release; t downloads it without
asking; nil never downloads, and the README says how to install it.
Loading Vellumory never downloads anything, nor does a batch Emacs."
  :type '(choice (const :tag "Ask" ask) (const :tag "Download without asking" t)
                 (const :tag "Never" nil))
  :group 'vellumory)

(defcustom vellumory-release-url "https://github.com/cypl0x/vellumory/releases/download"
  "Where the prebuilt archives are: a release's files are under vVERSION/.
Only HTTPS is accepted."
  :type 'string :group 'vellumory)

(defun vellumory--worker-root ()
  "The directory prebuilt workers are unpacked in, beside Vellumory's data."
  (let ((data (getenv "XDG_DATA_HOME")))
    (expand-file-name "vellumory/workers"
                      (if (and data (file-name-absolute-p data)) data "~/.local/share"))))

(defun vellumory--archive-system ()
  "The archives' name for this system, or nil when there is no archive for it."
  (let ((machine (car (split-string system-configuration "-"))))
    (cond ((and (eq system-type 'gnu/linux) (equal machine "x86_64")) "x86_64-linux")
          ;; Releases up to 0.1.3 have no archive for it.
          ((and (eq system-type 'gnu/linux) (equal machine "aarch64")
                (version< "0.1.3" vellumory-version))
           "aarch64-linux")
          ((and (eq system-type 'darwin) (member machine '("aarch64" "arm64"))) "aarch64-darwin"))))

(defconst vellumory--earlier-releases '("0.1.8" "0.1.7" "0.1.6" "0.1.5" "0.1.4" "0.1.3")
  "Earlier releases, newest first, whose worker this Lisp can still use.
Their workers speak the same protocol; what they lack, the commands
that need it say.  Used when this version's release has no archive for
this system (yet): a macOS archive can follow its release by days.")

(defun vellumory--archive-name (&optional version)
  "The name of the archive of VERSION (this one) for this system, or nil."
  (when-let* ((system (vellumory--archive-system)))
    (format "vellumory-%s-%s" (or version vellumory-version) system)))

(defun vellumory-downloaded-program ()
  "The downloaded worker, if one is installed.
That of this version, else that of the newest earlier release which
`vellumory-download-worker' fell back to."
  (when (vellumory--archive-system)
    (seq-some (lambda (version)
                (let ((program (expand-file-name (concat (vellumory--archive-name version) "/bin/vellumory")
                                                 (vellumory--worker-root))))
                  (and (file-executable-p program) program)))
              (cons vellumory-version vellumory--earlier-releases))))

(define-error 'vellumory-no-archive "The release has no such file")

(defun vellumory--fetch (url)
  "The body of URL as a unibyte string; an error unless the server sends it."
  (unless (string-prefix-p "https://" url) (error "Refusing a download not over HTTPS: %s" url))
  (let ((buffer (url-retrieve-synchronously url t t 300)))
    (unless buffer (error "No answer from %s" url))
    (unwind-protect
        (with-current-buffer buffer
          (set-buffer-multibyte nil)
          (when (eql url-http-response-status 404) (signal 'vellumory-no-archive (list url)))
          (unless (eql url-http-response-status 200)
            (error "%s answered %s" url url-http-response-status))
          (goto-char (point-min))
          (unless (re-search-forward "\r?\n\r?\n" nil t) (error "No body from %s" url))
          (buffer-substring-no-properties (point) (point-max)))
      (kill-buffer buffer))))

(defun vellumory--install-archive (archive sum name)
  "Unpack ARCHIVE, the bytes of NAME.tar.xz, after checking it against SUM.
SUM is the text of its .sha256 file.  The archive goes to a scratch
directory first and its directory NAME is renamed into place, so an
interrupted install leaves no half worker.  Return the worker's path."
  (let ((expected (car (split-string sum))) (actual (secure-hash 'sha256 archive)))
    (unless (and expected (string= (downcase expected) actual))
      (error "%s.tar.xz does not match its SHA-256 sum (%s, expected %s)" name actual expected)))
  (unless (executable-find "tar") (error "Unpacking the worker needs tar"))
  (let* ((root (vellumory--worker-root))
         (scratch (progn (make-directory root t) (make-temp-file (expand-file-name ".unpack-" root) t)))
         (file (expand-file-name (concat name ".tar.xz") scratch)))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion)) (write-region archive nil file nil 'silent))
          (with-temp-buffer
            (unless (zerop (call-process "tar" nil t nil "-xJf" file "-C" scratch))
              (error "Could not unpack %s with tar: %s" name (string-trim (buffer-string)))))
          (let ((program (expand-file-name (concat name "/bin/vellumory") scratch))
                (target (expand-file-name name root)))
            (unless (file-executable-p program) (error "%s.tar.xz has no worker in bin" name))
            (when (file-exists-p target) (delete-directory target t))
            (rename-file (expand-file-name name scratch) target)
            (expand-file-name "bin/vellumory" target)))
      (delete-directory scratch t))))

;;;###autoload
(defun vellumory-download-worker ()
  "Download this version's prebuilt worker for this system and use it.
It comes from the project's GitHub release, is checked against the
SHA-256 sum published beside it, and is unpacked under
~/.local/share/vellumory/workers (`XDG_DATA_HOME'), where Vellumory
finds it from then on.  Return the worker's path.

When this version's release has no archive for this system (yet), the
newest earlier release's worker is taken instead, and said so; calling
this command again later gets this version's once it is there."
  (interactive)
  (unless (vellumory--archive-system)
    (user-error "No prebuilt worker for %s; the README says how to build it" system-configuration))
  ;; A release's archives are built one by one, and a system's can come
  ;; later than the release (or, for an old release, never).
  (let* ((found (seq-some
                 (lambda (version)
                   (let ((base (format "%s/v%s/%s.tar.xz" (string-remove-suffix "/" vellumory-release-url)
                                       version (vellumory--archive-name version))))
                     (condition-case nil
                         (progn (message "Downloading %s…" base)
                                (list version base (vellumory--fetch base)))
                       (vellumory-no-archive nil))))
                 (cons vellumory-version vellumory--earlier-releases)))
         (version (or (car found)
                      (user-error "Release %s has no prebuilt worker for %s (yet), nor has an earlier one: try again later, or build it as the README says"
                                  vellumory-version (vellumory--archive-system))))
         (sum (vellumory--fetch (concat (nth 1 found) ".sha256")))
         (program (vellumory--install-archive (nth 2 found) sum (vellumory--archive-name version))))
    (setq vellumory-program program)
    (if (equal version vellumory-version)
        (message "Vellumory's worker is %s" (abbreviate-file-name program))
      (message "Release %s has no worker for %s yet: using that of %s (%s).  What it lacks, the commands that need it say; M-x vellumory-download-worker tries again"
               vellumory-version (vellumory--archive-system) version (abbreviate-file-name program)))
    program))

(defun vellumory--offer-worker ()
  "When no worker is found: download one, as `vellumory-worker-auto-download' says.
Return non-nil when a worker is there afterwards."
  (when (and (not noninteractive) vellumory-worker-auto-download (vellumory--archive-name))
    (when (or (eq vellumory-worker-auto-download t)
              (eq (car (read-multiple-choice
                        (format "Vellumory's worker program was not found.  Download %s from GitHub?"
                                (vellumory--archive-name))
                        '((?d "download" "Download the prebuilt worker, check its SHA-256 sum and use it")
                          (?n "not now" "Leave it; M-x vellumory-download-worker or the README later"))))
                  ?d))
      (vellumory-download-worker))))

(provide 'vellumory-download)
;;; vellumory-download.el ends here
