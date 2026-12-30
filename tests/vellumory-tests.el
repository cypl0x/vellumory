;;; vellumory-tests.el --- Reader regression tests -*- lexical-binding: t; -*-
(require 'ert)
(setq load-prefer-newer t)
(require 'vellumory)

;; Emacs 29 and 30 in batch mode run no process sentinel once a file watch
;; has seen a change in its directory (interactively they do; Emacs 31 fixed
;; batch): there the tests watch no files, and the test of watching is skipped.
(defconst vellumory-test--batch-watch-ok (or (not noninteractive) (>= emacs-major-version 31)))
(unless vellumory-test--batch-watch-ok (setq-default vellumory-watch-file nil))

(ert-deftest vellumory-protocol-fragmentation ()
  (with-temp-buffer
    (let ((process (make-pipe-process :name "vellumory-test-pipe" :noquery t)) replies)
      (unwind-protect
          (progn
            (clrhash vellumory--worker-callbacks)
            (puthash 7 (cons (current-buffer) (lambda (r) (push r replies))) vellumory--worker-callbacks)
            (puthash 8 (cons (current-buffer) (lambda (r) (push r replies))) vellumory--worker-callbacks)
            (vellumory--filter process "{\"id\":7,\"res")
            (should-not replies)
            (vellumory--filter process "ult\":\"λ\"}\n{\"id\":8,\"error\":\"bad\"}\n")
            (should (= (length replies) 2))
            (should (equal (alist-get 'result (cadr replies)) "λ"))
            (should (= (hash-table-count vellumory--worker-callbacks) 0))
            (should (equal (process-get process 'fragment) "")))
        (delete-process process)))))

(ert-deftest vellumory-position-state-roundtrip ()
  (let ((vellumory-state-directory (make-temp-file "vellumory-state-" t)))
    (unwind-protect
        (with-temp-buffer
          (setq vellumory--file "/test/document.pdf" vellumory--hash "content-hash"
                vellumory--pages [((width . 612.0) (height . 792.0))]
                vellumory--last-position '((page . 0) (y . 123.25) (zoom . 1.15)))
          (vellumory--save-position)
          (should (equal vellumory--last-position (vellumory--load-position)))
          ;; Identical content under another name finds the same position.
          (setq vellumory--file "/elsewhere/renamed.pdf")
          (should (equal vellumory--last-position (vellumory--load-position)))
          (setq vellumory--file "/test/document.pdf")
          (dolist (key (list nil "content-hash"))
            (with-temp-file (vellumory--state-file key)
              (insert "{\"page\":\"wrong\",\"y\":0,\"zoom\":1}")))
          (should-not (vellumory--load-position)))
      (delete-directory vellumory-state-directory t))))

(ert-deftest vellumory-place-is-kept-by-name-and-by-content ()
  (let ((vellumory-state-directory (make-temp-file "vellumory-state-" t)))
    (unwind-protect
        (cl-flet ((page-of (file hash)
                    (with-temp-buffer
                      (setq vellumory--file file vellumory--hash hash)
                      (alist-get 'page (vellumory--load-position)))))
          (with-temp-buffer
            (setq vellumory--file "/test/document.pdf" vellumory--hash "content-hash"
                  vellumory--pages [((width . 612.0) (height . 792.0))]
                  vellumory--last-position '((page . 4) (y . 10.0) (zoom . 1.0)))
            (vellumory--save-position)
            (should (file-exists-p (vellumory--state-file)))
            (should (file-exists-p (vellumory--state-file "content-hash"))))
          ;; The same file with other contents (edited, compiled again).
          (should (eql (page-of "/test/document.pdf" "other-hash") 4))
          ;; The same contents under another name.
          (should (eql (page-of "/test/copy.pdf" "content-hash") 4))
          (should-not (page-of "/test/copy.pdf" "other-hash")))
      (delete-directory vellumory-state-directory t))))

(ert-deftest vellumory-page-colours-of-one-document-are-kept ()
  (let ((vellumory-state-directory (make-temp-file "vellumory-state-" t))
        (vellumory-theme nil))
    (unwind-protect
        (cl-flet ((saved-by (set)
                    (with-temp-buffer
                      (setq vellumory--file "/test/document.pdf" vellumory--hash "content-hash"
                            vellumory--pages [((width . 612.0) (height . 792.0))]
                            vellumory--last-position '((page . 2) (y . 10.0) (zoom . 1.0)))
                      (funcall set)
                      (vellumory--save-position))
                    (with-temp-buffer
                      (setq vellumory--file "/test/document.pdf" vellumory--hash "content-hash")
                      (let ((position (vellumory--load-position)))
                        (vellumory--adopt-saved-theme position)
                        (list (alist-get 'page position) (local-variable-p 'vellumory-theme)
                              vellumory-theme)))))
          ;; Following the default: nothing kept, so a changed default applies.
          (should (equal (saved-by #'ignore) '(2 nil nil)))
          (should (equal (saved-by (lambda () (setq-local vellumory-theme 'tint))) '(2 t tint)))
          ;; The original colours, chosen against another default, are a choice too.
          (let ((vellumory-theme 'invert))
            (should (equal (saved-by (lambda () (setq-local vellumory-theme nil))) '(2 t nil))))
          ;; Chosen by command; the default's own colours follow the default again.
          (cl-letf (((symbol-function 'vellumory--recolour) #'ignore))
            (should (equal (saved-by (lambda () (setq major-mode 'vellumory-mode) (vellumory-set-theme 'invert)))
                           '(2 t invert)))
            (should (equal (saved-by (lambda () (setq major-mode 'vellumory-mode)
                                       (vellumory-set-theme 'invert) (vellumory-set-theme nil)))
                           '(2 nil nil))))
          ;; A name this version does not know changes nothing.
          (with-temp-buffer
            (vellumory--adopt-saved-theme '((theme . "sepia")))
            (should-not (local-variable-p 'vellumory-theme))))
      (delete-directory vellumory-state-directory t))))

(ert-deftest vellumory-watch-survives-atomic-replacement ()
  (skip-unless vellumory-test--batch-watch-ok)
  (let ((directory (make-temp-file "vellumory-watch-" t)) (reloads 0))
    (unwind-protect
        (with-temp-buffer
          (setq vellumory--file (expand-file-name "document.pdf" directory)
                vellumory--source-file vellumory--file)
          (let ((file vellumory--file)) (with-temp-file file (insert "old")))
          (vellumory--watch-file)
          (skip-unless vellumory--watch)
          (unwind-protect
              (cl-letf (((symbol-function 'vellumory-reload) (lambda () (cl-incf reloads))))
                (dotimes (iteration 2)
                  (let ((temporary (expand-file-name "replacement" directory))
                        (deadline (+ (float-time) 3)))
                    (with-temp-file temporary (insert (format "new %d" iteration)))
                    (rename-file temporary vellumory--file t)
                    (while (and (<= reloads iteration) (< (float-time) deadline))
                      (let ((event (read-event nil nil .05)))
                        (when (and (consp event) (eq (car event) 'file-notify))
                          (file-notify-handle-event event))))
                    (should (= reloads (1+ iteration)))))
                ;; A change the document was read after (an edit of ours, which
                ;; reloads by itself) is not read a second time.
                (let ((temporary (expand-file-name "replacement" directory))
                      (deadline (+ (float-time) 1)))
                  (with-temp-file temporary (insert "edited"))
                  (rename-file temporary vellumory--file t)
                  (setq vellumory--read-stamp (vellumory--file-stamp vellumory--file))
                  (while (< (float-time) deadline)
                    (let ((event (read-event nil nil .05)))
                      (when (and (consp event) (eq (car event) 'file-notify))
                        (file-notify-handle-event event))))
                  (should (= reloads 2))))
            (vellumory--cleanup)))
      (delete-directory directory t))))

(ert-deftest vellumory-watch-on-a-converted-original-ends-with-the-mode ()
  (skip-unless vellumory-test--batch-watch-ok)
  (let ((directory (make-temp-file "vellumory-watch-" t)))
    (unwind-protect
        (with-temp-buffer
          (let ((file (expand-file-name "scan.djvu" directory)))
            (with-temp-file file (insert "original"))
            (vellumory--watch-original file)
            (skip-unless vellumory--original-watch)
            (let ((watch vellumory--original-watch))
              (should (file-notify-valid-p watch))
              (fundamental-mode)
              (should-not (file-notify-valid-p watch)))))
      (delete-directory directory t))))

(ert-deftest vellumory-worker-diagnostics-are-kept-to-a-limit ()
  (with-temp-buffer
    (let ((pipe (make-pipe-process :name "vellumory-test-diagnostics" :buffer (current-buffer) :noquery t))
          (vellumory--diagnostics-limit 100))
      (unwind-protect
          (progn
            (dotimes (line 50) (vellumory--diagnostics-filter pipe (format "warning number %d\n" line)))
            (should (<= (buffer-size) 100))
            (should (string-suffix-p "warning number 49\n" (buffer-string)))
            ;; Whole lines are kept.
            (should (string-prefix-p "warning number " (buffer-string))))
        (delete-process pipe)))))

(ert-deftest vellumory-note-is-written-in-a-buffer ()
  "The text of a note is typed in a buffer of its own, in the major mode
asked for and with its initial text; C-c C-c takes it without the blank
end, the buffer is gone afterwards; leaving without it gives the command
up; the minibuffer serves when that is asked for."
  (require 'vellumory-annotate)
  (let ((noninteractive nil) (vellumory-note-input 'buffer) (vellumory-note-major-mode #'text-mode) seen)
    (save-window-excursion
      (cl-letf (((symbol-function 'exit-recursive-edit) #'ignore)
                ((symbol-function 'recursive-edit)
                 (lambda ()
                   (setq seen (list major-mode vellumory-note-edit-mode (buffer-string)
                                    (key-binding (kbd "C-c C-c")) (key-binding (kbd "C-c C-k"))))
                   (goto-char (point-max))
                   (insert "\nsecond line\n\n")
                   (vellumory-note-edit-done))))
        (should (equal (vellumory--read-note "Note" "first") "first\nsecond line"))
        (should (equal seen '(text-mode t "first" vellumory-note-edit-done vellumory-note-edit-abort)))
        (should-not (seq-some (lambda (b) (string-prefix-p "*Vellumory: note" (buffer-name b))) (buffer-list))))
      (cl-letf (((symbol-function 'recursive-edit) #'ignore))
        (should-error (vellumory--read-note "Note") :type 'user-error)
        (should-not (seq-some (lambda (b) (string-prefix-p "*Vellumory: note" (buffer-name b))) (buffer-list))))
      (let ((vellumory-note-input 'minibuffer))
        (cl-letf (((symbol-function 'read-string) (lambda (prompt &optional initial &rest _) (list prompt initial))))
          (should (equal (vellumory--read-note "Comment" "x") '("Comment: " "x"))))))))

(ert-deftest vellumory-protocol-survives-reading-on-in-a-callback ()
  "A reply whose second half arrives while the callback of the one before
runs is whole; those that arrive complete meanwhile are handled in order."
  (let ((process (make-pipe-process :name "vellumory-nested" :noquery t))
        (vellumory--worker-callbacks (make-hash-table :test #'eql)) got)
    (unwind-protect
        (with-temp-buffer
          (cl-flet ((expect (id then)
                      (puthash id (cons (current-buffer)
                                        (lambda (reply) (push (alist-get 'result reply) got) (funcall then)))
                               vellumory--worker-callbacks)))
            (expect 1 (lambda () (vellumory--filter-1 process "56}\n{\"id\":3,\"result\":3}\n{\"id\":4,")))
            (expect 2 #'ignore) (expect 3 #'ignore) (expect 4 #'ignore)
            (vellumory--filter-1 process "{\"id\":1,\"result\":1}\n{\"id\":2,\"result\":7")
            (should (equal (reverse got) '(1 756 3)))
            (vellumory--filter-1 process "\"result\":4}\n")
            (should (equal (reverse got) '(1 756 3 4)))
            (should (equal (process-get process 'fragment) ""))))
      (delete-process process))))

(ert-deftest vellumory-text-terminals-do-not-lay-out-pages ()
  "A window in a text terminal's frame is none that shows pages.
Until the text is there, its header line has the status."
  (with-temp-buffer
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (should (equal (vellumory--windows) (list (selected-window))))
      (should (vellumory--window))
      ;; As in an Emacs that is not a batch one, whose frames are terminals'.
      (let ((noninteractive nil))
        (should-not (vellumory--windows))
        (should-not (vellumory--window))
        (should (= (vellumory--body-width) 800))
        (let ((vellumory--status "Opening…"))
          (should (equal (vellumory--header-line) " Opening…")))))))

(ert-deftest vellumory-long-runs-are-shown-and-stopped ()
  "A run is in the mode line once it is long, and an interrupt ends all of it."
  (let* ((directory (make-temp-file "vellumory-run-" t)) (trace (expand-file-name "trace" directory))
         (program (expand-file-name "slow" directory)) (vellumory-program program)
         (vellumory--runs nil) (vellumory--runs-timer nil) (vellumory--run-shown-after 0.1) said)
    (unwind-protect
        (progn
          ;; Like the worker: a program of its own below it, cleaning up when interrupted.
          (with-temp-file program
            (insert "#!/bin/sh\n[ \"$1\" = info ] && { echo '{}'; exit 0; }\n"
                    "/bin/sh -c 'trap \"echo cleaned >> " trace "; exit 1\" INT; echo began >> " trace
                    "; while :; do sleep 0.1; done'\n"))
          (set-file-modes program #o700)
          (should (equal (vellumory--run-label '("edit" "f" "-") "{\"op\":\"ocr\"}") "Recognizing text"))
          (should (equal (vellumory--run-label '("edit" "f" "{\"op\":\"rotate\"}") nil) "Editing"))
          (with-temp-buffer
            (should-error (vellumory-stop-running) :type 'user-error)
            (let ((run (vellumory--cli '("edit" "f" "-") #'ignore nil "{\"op\":\"ocr\"}" (lambda (text) (setq said text)))))
              (should-not mode-line-process)
              (should (vellumory-test--wait (lambda () (file-exists-p trace))))
              (sleep-for 0.2)
              (vellumory--show-runs)
              (should (string-match-p "\\` 0:0[0-9] Recognizing text\\'" (vellumory--run-line)))
              (should (eq mode-line-process vellumory--run-construct))
              (should (process-query-on-exit-flag run))
              ;; What the echo area said of it goes with it, another message stays.
              (should (string-prefix-p "Recognizing text…" (process-get run 'vellumory-said)))
              (let ((shown (process-get run 'vellumory-said)) (vellumory--runs vellumory--runs) cleared)
                (cl-letf (((symbol-function 'current-message) (lambda () shown))
                          ((symbol-function 'message) (lambda (format &rest _) (unless format (setq cleared t)))))
                  (vellumory--run-ended run)
                  (should cleared)
                  (setq shown "Another message" cleared nil)
                  (vellumory--run-ended run)
                  (should-not cleared)))
              (vellumory-stop-running)
              (should (vellumory-test--wait (lambda () said)))
              (should (equal said "Recognizing text: stopped"))
              (should (vellumory-test--wait
                       (lambda () (string-match-p "cleaned" (with-temp-buffer (insert-file-contents trace) (buffer-string)))))))
            (should-not mode-line-process)
            (should-not vellumory--runs)
            (should-not vellumory--runs-timer)
            ;; A short one leaves no trace of itself.
            (let (done)
              (vellumory--cli '("info" "f") (lambda (_) (setq done t)))
              (should (vellumory-test--wait (lambda () done)))
              (should-not vellumory--runs))))
      (when (timerp vellumory--runs-timer) (cancel-timer vellumory--runs-timer))
      (delete-directory directory t))))

(ert-deftest vellumory-documents-in-archives-survive-leaving-the-mode ()
  "A document in an archive is read, copied, and never replaced by its layout.
It has a name but no file: leaving the mode and saving once put the layout's
blank text into the archive, or into a remote file."
  (require 'tar-mode)
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (pdf (getenv "VELLUMORY_TEST_PDF"))
         (vellumory-program program) (directory (make-temp-file "vellumory-archive-" t))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-cache-directory (expand-file-name "cache" directory))
         (member (expand-file-name "paper.pdf" directory)) (archive (expand-file-name "a.tar" directory))
         (copy (expand-file-name "copy.pdf" directory)) (make-backup-files nil) listing buffer)
    (skip-unless (and program pdf (executable-find "tar")))
    (cl-flet ((bytes (file) (with-temp-buffer (set-buffer-multibyte nil)
                                              (insert-file-contents-literally file) (buffer-string))))
      (unwind-protect
          (save-window-excursion
            (copy-file pdf member)
            (let ((default-directory directory))
              (should (zerop (call-process "tar" nil nil nil "cf" "a.tar" "paper.pdf"))))
            (delete-file member)
            (setq listing (find-file-noselect archive))
            (with-current-buffer listing
              (goto-char (point-min)) (search-forward "paper.pdf")
              (tar-extract)
              (setq buffer (seq-find (lambda (b) (eq (buffer-local-value 'tar-superior-buffer b) listing))
                                     (buffer-list))))
            (with-current-buffer buffer
              (unless (derived-mode-p 'vellumory-mode) (vellumory-mode))
              (should (vellumory-test--wait (lambda () vellumory--pages)))
              (should-not vellumory--source-file)
              (should (equal (vellumory--document-file) buffer-file-name))
              (should (string-match-p "in an archive" (cadr (should-error (vellumory--edit-file) :type 'user-error))))
              (let ((reader (save-window-excursion (vellumory-write-copy copy) (find-buffer-visiting copy))))
                (when reader (kill-buffer reader)))
              (should (equal (bytes copy) (bytes pdf)))
              (fundamental-mode)
              (should (equal (encode-coding-string (buffer-string) 'no-conversion) (bytes pdf)))
              ;; Its copy trimmed from the cache, nothing is left to save.
              (vellumory-mode)
              (should (vellumory-test--wait (lambda () vellumory--pages)))
              (delete-file vellumory--file)
              (fundamental-mode)
              (should-not buffer-file-name)
              (should (zerop (buffer-size)))))
        (dolist (b (list buffer listing))
          (when (buffer-live-p b) (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b)))
        (delete-directory directory t)))))

(ert-deftest vellumory-documents-emacs-unpacks-leave-nothing-behind ()
  "A document Emacs uncompresses or decrypts is read from a private copy.
That copy goes with the buffer, and no preview of it is kept on disk."
  (require 'jka-compr)
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (pdf (getenv "VELLUMORY_TEST_PDF"))
         (bzip2 (executable-find "bzip2")) (vellumory-program program)
         (directory (make-temp-file "vellumory-unpacked-" t))
         (vellumory-state-directory (expand-file-name "state" directory))
         (process-environment (cons (concat "XDG_RUNTIME_DIR=" directory) process-environment))
         buffer private)
    (skip-unless (and program pdf bzip2))
    (let ((packed (expand-file-name "paper.pdf.bz2" directory)) (sent nil))
      (unwind-protect
          (progn
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (should (zerop (call-process bzip2 pdf '(t nil) nil "-c")))
              (let ((coding-system-for-write 'no-conversion)
                    (file-name-handler-alist nil))
                (write-region nil nil packed nil 'silent)))
            (should (vellumory--unpacked-by-emacs-p packed))
            (should-not (vellumory--unpacked-by-emacs-p (concat pdf ".gz")))
            (should-not (vellumory--unpacked-by-emacs-p pdf))
            ;; Asked of the name alone: nothing connects.
            (should (vellumory--unpacked-by-emacs-p "/ssh:nowhere.invalid:/paper.pdf.bz2"))
            (should-not (vellumory--unpacked-by-emacs-p "/ssh:nowhere.invalid:/paper.pdf"))
            (cl-letf* ((rpc (symbol-function 'vellumory--rpc))
                       ((symbol-function 'vellumory--rpc)
                        (lambda (method params &rest rest)
                          (when (equal method "render") (push params sent))
                          (apply rpc method params rest))))
              (setq buffer (find-file-noselect packed))
              (with-current-buffer buffer
                (unless (derived-mode-p 'vellumory-mode) (vellumory-mode))
                (should (vellumory-test--wait (lambda () vellumory--pages)))
                (setq private vellumory--private-directory)
                (should (= (file-modes private) #o700))
                (should (= (file-modes vellumory--file) #o600))
                (should (equal (file-name-nondirectory vellumory--file) "paper.pdf"))
                (should (zerop (call-process "cmp" nil nil nil pdf vellumory--file)))
                ;; The same bytes when read again, and when the text was decoded.
                (vellumory--unpack-privately)
                (should (zerop (call-process "cmp" nil nil nil pdf vellumory--file)))
                (with-temp-buffer
                  (insert "decoded") (set-buffer-modified-p nil)
                  (setq buffer-file-name packed buffer-file-coding-system 'utf-8)
                  (unwind-protect
                      (should (zerop (call-process "cmp" nil nil nil pdf (vellumory--unpack-privately t))))
                    (setq buffer-file-name nil)
                    (vellumory--forget-private-copy)))
                (should (equal (vellumory--document-file) packed))
                (should (equal (vellumory--state-keys) '(nil)))
                (should-error (vellumory--edit-file) :type 'user-error)
                (vellumory--request-preview 0 0)
                (should sent)
                (should-not (assq 'persist (car sent)))
                ;; Nor of one that needs a password; of others, yes.
                (let ((vellumory--private-directory nil))
                  (should-not (vellumory--confidential-p))
                  (let ((vellumory--password "secret")) (should (vellumory--confidential-p)))
                  (let ((vellumory--from-confidential t)) (should (vellumory--confidential-p))))))
            ;; A document out of it inherits that.
            (let* ((vellumory--opening-confidentially t) (inner (vellumory-open pdf t)))
              (unwind-protect
                  (with-current-buffer inner (should (vellumory--confidential-p)))
                (kill-buffer inner)))
            (kill-buffer buffer)
            (should-not (file-exists-p private)))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (delete-directory directory t)))))

(ert-deftest vellumory-gzip-compressed-documents-are-edited-packed ()
  "An edit of a gzip-compressed document leaves it compressed, and the copy
written of one is the PDF itself."
  (require 'vellumory-edit)
  (let ((pdf (getenv "VELLUMORY_TEST_PDF")) (gzip (executable-find "gzip"))
        (directory (make-temp-file "vellumory-gz-" t)))
    (skip-unless (and pdf gzip (fboundp 'zlib-available-p) (zlib-available-p)))
    (unwind-protect
        (let ((packed (expand-file-name "paper.pdf.gz" directory))
              (copy (expand-file-name "copy.pdf" directory)))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (should (zerop (call-process gzip pdf '(t nil) nil "-c")))
            (let ((coding-system-for-write 'no-conversion)) (write-region nil nil packed nil 'silent)))
          (should (vellumory--gzip-p packed))
          (should-not (vellumory--gzip-p pdf))
          (with-temp-buffer
            (setq-local vellumory--source-file packed vellumory--file packed)
            (should (equal (vellumory--edit-file) packed))
            (when-let* ((program (getenv "VELLUMORY_TEST_PROGRAM")))
              (let ((process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                               process-environment)))
                (should (zerop (call-process program nil nil nil "edit" packed
                                             "{\"op\":\"rotate\",\"pages\":[1],\"degrees\":90}")))
                (should (vellumory--gzip-p packed))
                (should (zerop (call-process gzip nil nil nil "-t" packed)))
                (should (zerop (call-process program nil nil nil "undo" packed)))))
            (cl-letf (((symbol-function 'find-file) #'ignore))
              (vellumory-write-copy copy)))
          (should-not (vellumory--gzip-p copy))
          (should (equal (with-temp-buffer (set-buffer-multibyte nil)
                                           (insert-file-contents-literally copy) (secure-hash 'sha256 (current-buffer)))
                         (with-temp-buffer (set-buffer-multibyte nil)
                                           (insert-file-contents-literally pdf) (secure-hash 'sha256 (current-buffer)))))
          (should (file-writable-p copy)))
      (delete-directory directory t))))

(ert-deftest vellumory-note-preview-holds-the-text-and-names-its-author ()
  "The buffer of the preview holds an annotation's text with its lines,
in the major mode asked for, under a line with type and author; hovering
an annotation with text is a function that still gives the plain help
where no frame can be shown, one without text a string."
  (require 'vellumory-annotate)
  (let* ((vellumory-note-major-mode #'text-mode)
         (note '((type . "Text") (author . "A. Reader") (contents . "first\n\nthird line\n\n")))
         (bare '((type . "Highlight") (author . "") (contents . "")))
         (buffer (vellumory--note-preview-fill note)))
    (unwind-protect
        (with-current-buffer buffer
          (should (equal (buffer-string) "first\n\nthird line"))
          (should (eq major-mode 'text-mode))
          (should buffer-read-only)
          (should (equal (substring-no-properties (apply #'concat header-line-format)) " Text · A. Reader"))
          (should (equal (substring-no-properties
                          (apply #'concat (buffer-local-value 'header-line-format
                                                              (vellumory--note-preview-fill bare))))
                         " Highlight")))
      (kill-buffer buffer))
    (should (equal (vellumory--annotation-echo bare) "Highlight"))
    (let ((echo (vellumory--annotation-echo note)))
      (should (functionp echo))
      ;; In batch there is no graphical frame: the help text it is.
      (should (equal (funcall echo (selected-window) nil nil) "Text · A. Reader: first\n\nthird line\n\n"))
      (should-not vellumory--note-preview))))

(defun vellumory-test--opened-again ()
  "Non-nil once the document of this buffer was opened by a worker again."
  (not (string-match-p "\\`\\(Worker stopped\\|Opening\\)" (or vellumory--status ""))))

(ert-deftest vellumory-worker-that-ends-is-started-again-up-to-a-limit ()
  "A worker that ends with a document open is replaced and the document
opened again; the third end within a minute is left alone and said so,
and a reload still starts one.  A worker asked to stop is not replaced."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (pdf (getenv "VELLUMORY_TEST_PDF"))
         (vellumory-program program)
         (vellumory-state-directory (make-temp-file "vellumory-restart-state-" t))
         (vellumory--worker-ends nil))
    (skip-unless (and program pdf))
    (let ((reader (vellumory-open pdf t)))
      (unwind-protect
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (let ((pages (length vellumory--pages)))
              (dotimes (_ 2)
                (let ((old vellumory--process))
                  (signal-process old 'SIGKILL)
                  (should (vellumory-test--wait
                           (lambda () (and (not (eq vellumory--process old))
                                           (process-live-p vellumory--process)
                                           (vellumory-test--opened-again)))))
                  (should (= (length vellumory--pages) pages))))
              (let ((old vellumory--process))
                (signal-process old 'SIGKILL)
                (should (vellumory-test--wait
                         (lambda () (string-match-p "not started again" (or vellumory--status "")))))
                (should (eq vellumory--process old))
                (should-not (process-live-p vellumory--worker)))
              (vellumory-reload)
              (should (vellumory-test--wait (lambda () (vellumory-test--opened-again))))
              ;; Asked to stop: no other is started.
              (let ((old vellumory--process) (ends (length vellumory--worker-ends)))
                (vellumory--stop-worker old)
                (should (vellumory-test--wait (lambda () (not (process-live-p old)))))
                (sit-for 0.2)
                (should (eq vellumory--process old))
                (should (= (length vellumory--worker-ends) ends)))))
        (kill-buffer reader)
        (delete-directory vellumory-state-directory t)))))

(ert-deftest vellumory-recenter-is-advised-when-emacs-rests ()
  "The advice around the primitive `recenter' waits for a timer where
there is idle time (advising it loads the native compiler), and is put on
at once in batch; it is asked for once only."
  (let ((vellumory--recenter-advice-due nil) (timers 0) (advised 0))
    (cl-letf (((symbol-function 'run-with-timer) (lambda (&rest _) (cl-incf timers)))
              ((symbol-function 'advice-add) (lambda (&rest _) (cl-incf advised))))
      (let ((noninteractive nil))
        (vellumory--advise-recenter)
        (vellumory--advise-recenter))
      (should (equal (list timers advised) '(1 0)))
      (setq vellumory--recenter-advice-due nil)
      (let ((noninteractive t)) (vellumory--advise-recenter))
      (should (equal (list timers advised) '(1 1))))))

(ert-deftest vellumory-wheel-is-the-reader-s-under-pixel-scroll-precision-mode ()
  "The global mode's keymap would take the vertical wheel from the reader."
  (require 'pixel-scroll)
  (let ((before pixel-scroll-precision-mode))
    (unwind-protect
        (progn
          (pixel-scroll-precision-mode 1)
          (with-temp-buffer
            (vellumory-mode)
            (dolist (event '(wheel-up wheel-down wheel-left wheel-right))
              (should (eq (key-binding (vector event)) 'vellumory-wheel))))
          (with-temp-buffer
            (should (eq (key-binding [wheel-down]) 'pixel-scroll-precision))))
      (pixel-scroll-precision-mode (if before 1 -1)))))

(ert-deftest vellumory-precision-wheel-direction-and-fractions ()
  (with-current-buffer (window-buffer (selected-window))
   (let ((vellumory--wheel-remainder 0.0) (distance 0))
    (cl-letf (((symbol-function 'vellumory-scroll) (lambda (pixels) (cl-incf distance pixels))))
      (dotimes (_ 4) (vellumory-wheel `(wheel-down (,(selected-window) 1 (0 . 0) 0) nil nil (0 . -0.25))))
      (should (= distance 1))
      (vellumory-wheel `(wheel-up (,(selected-window) 1 (0 . 0) 0) nil nil (0 . 13)))
      (should (= distance -12))))))

;;;; Scheduler

(defun vellumory-test--tiles (count)
  "Lay out COUNT one-tile rows, one per page, in the current buffer."
  (erase-buffer)
  (setq vellumory--width 600 vellumory--scale 1.0 vellumory--generation 1 vellumory--threads 2
        vellumory--hash "snapshot" vellumory--serial 0 vellumory--cost 4.0
        vellumory--pages (make-vector count '((width . 612.0) (height . 792.0)))
        vellumory--previews (make-hash-table :test #'eql)
        vellumory--links (make-hash-table :test #'eql)
        vellumory--inflight (make-hash-table :test #'eql)
        vellumory--callbacks (make-hash-table :test #'eql))
  (cl-loop for page below count collect
           (let* ((row (vellumory--row-create :page page :top 0 :bottom 192 :position (point)
                                              :offset (* page 192)))
                  (tile (vellumory--tile-create :row row :page page :left 0 :right 600 :position (point))))
             (setf (vellumory--row-tiles row) (vector tile))
             (insert (propertize " " 'vellumory-tile tile) "\n")
             tile)))

(defmacro vellumory-test--with-worker (sent cancelled &rest body)
  "Run BODY with a fake worker recording requests in SENT and cancellations in CANCELLED."
  (declare (indent 2))
  `(cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
             ((symbol-function 'vellumory--rpc)
              (lambda (method params callback &optional id)
                (let ((id (or id (cl-incf vellumory--serial))))
                  (when callback (puthash id callback vellumory--callbacks))
                  (push (list id method params) ,sent)
                  id)))
             ((symbol-function 'vellumory--cancel)
              (lambda (ids) (setq ,cancelled (append ids ,cancelled))))
             ((symbol-function 'create-image)
              (lambda (file &optional type _data-p &rest props)
                (append (list 'image :type type :file file) props))))
     ,@body))

(defun vellumory-test--reply (id reply)
  (let ((callback (gethash id vellumory--callbacks)))
    (remhash id vellumory--callbacks)
    (funcall callback (cons (cons 'id id) reply))))

(ert-deftest vellumory-pump-parallel-cancel-and-stale ()
  (with-temp-buffer
    (let ((tiles (vellumory-test--tiles 6)) sent cancelled)
      (vellumory-test--with-worker sent cancelled
        (setq vellumory--visible (seq-take tiles 3) vellumory--visible-and-near tiles
              vellumory--last-motion 0.0)
        (vellumory--pump)
        ;; Threads + 1 requests in flight, in priority order.
        (should (= (hash-table-count vellumory--inflight) 3))
        (should (equal (mapcar (lambda (r) (alist-get 'page (nth 2 r))) (reverse sent)) '(0 1 2)))
        (should (equal (mapcar (lambda (r) (alist-get 'priority (nth 2 r))) (reverse sent)) '(0 1 2)))
        (dotimes (_ 50) (vellumory--pump))
        (should (= (length sent) 3))
        ;; The viewport moves on: obsolete renders are cancelled, new ones sent.
        (setq vellumory--visible (last tiles 3))
        (vellumory--pump)
        (should (equal (sort (copy-sequence cancelled) #'<) '(1 2 3)))
        (should (= (hash-table-count vellumory--inflight) 3))
        (should (equal (mapcar (lambda (r) (alist-get 'page (nth 2 r))) (seq-take sent 3)) '(5 4 3)))
        ;; A cancelled reply is ignored; a fresh reply becomes a sharp image.
        (vellumory-test--reply 1 '((error . "cancelled") (cancelled . t)))
        (should (= (vellumory--tile-quality (nth 0 tiles)) 0))
        (vellumory-test--reply 4 '((result (path . "/run/x.ppm") (pixels . 115200) (ms . 5.0)
                                            (raster_ms . 0.2) (list_ms . 9.0) (built . t))))
        (should (= (vellumory--tile-quality (nth 3 tiles)) 2))
        (should (eq 'pbm (plist-get (cdr (vellumory--tile-image (nth 3 tiles))) :type)))
        (should (< vellumory--cost 4.0))
        ;; Replies from an older layout generation never display.
        (cl-incf vellumory--generation)
        (vellumory-test--reply 5 '((result (path . "/run/old.ppm") (pixels . 115200) (ms . 1.0))))
        (should (= (vellumory--tile-quality (nth 4 tiles)) 0))))))

(ert-deftest vellumory-nothing-ahead-of-what-is-in-view ()
  "Tiles near are asked for once those in view have come, or have failed."
  (with-temp-buffer
    (let ((tiles (vellumory-test--tiles 4)) sent cancelled)
      (vellumory-test--with-worker sent cancelled
        (cl-letf (((symbol-function 'vellumory--collect) (lambda (&rest _) tiles)))
          (cl-flet ((asked () (cl-loop for (id method params) in sent
                                       when (equal method "render")
                                       collect (cons (alist-get 'page params) id))))
            (setq vellumory--visible (seq-take tiles 1) vellumory--visible-and-near tiles
                  vellumory--last-motion 0.0)
            (vellumory--pump)
            (should (equal (mapcar #'car (asked)) '(0)))
            ;; It cannot be rendered: not asked for again, and the others are.
            (vellumory-test--reply (cdar (asked)) '((error . "no space")))
            (dotimes (_ 5) (vellumory--pump))
            (should (equal (mapcar #'car (asked)) '(3 2 1 0)))
            ;; Out of view and back, it is tried anew, and first again.
            (vellumory--release-tile (car tiles))
            (dolist (request (seq-take (asked) 3))
              (vellumory-test--reply (cdr request) '((error . "no space"))))
            (mapc #'vellumory--release-tile (cdr tiles))
            (setq sent nil)
            (clrhash vellumory--inflight)
            (dolist (tile tiles) (setf (vellumory--tile-job tile) nil))
            (vellumory--pump)
            (should (equal (mapcar #'car (asked)) '(0)))
            (vellumory-test--reply (cdar (asked)) '((result (path . "/run/x.ppm") (pixels . 1) (ms . 1.0))))
            (should (equal (mapcar #'car (asked)) '(3 2 1 0)))))))))

(ert-deftest vellumory-slow-pages-are-rendered-ahead ()
  "Where pages are slow, likely targets of a jump are rendered at rest.
One at a time, each once, and not while something in view is missing."
  (with-temp-buffer
    (let ((tiles (vellumory-test--tiles 9)) (vellumory-render-ahead-pages 2) sent cancelled)
      (cl-labels ((renders () (seq-filter (lambda (request) (equal (nth 1 request) "render")) sent))
                  (asked () (mapcar (lambda (request) (alist-get 'page (nth 2 request))) (reverse (renders))))
                (answer (list-ms)
                  (vellumory-test--reply
                   (caar (renders)) `((result (path . "/run/x.ppm") (pixels . 115200) (raster_ms . 1.0)
                                         (list_ms . ,list-ms) (built . t))))))
        (vellumory-test--with-worker sent cancelled
          (cl-letf (((symbol-function 'vellumory--collect) #'ignore))
            (setq vellumory--rows (vconcat (mapcar #'vellumory--tile-row tiles))
                  vellumory--page-rows (vconcat (number-sequence 0 8))
                  vellumory--current-page 3 vellumory--last-motion 0.0
                  vellumory--visible (list (nth 3 tiles)) vellumory--visible-and-near vellumory--visible
                  vellumory--back '(((page . 7) (y . 0))))
            ;; Fast pages: nothing beyond what is in view.
            (vellumory--pump)
            (answer 5.0)
            (should (equal (asked) '(3)))
            ;; Slow ones: the neighbours, the way back, the first and the last.
            (setq vellumory--page-ms 200.0)
            (vellumory--pump)
            (should (equal (asked) '(3 4)))
            (vellumory--pump)
            (should (equal (asked) '(3 4)))
            (should (equal vellumory--status "Ready"))
            (dotimes (_ 6) (answer 200.0))
            (should (equal (asked) '(3 4 2 5 1 7 0 8)))
            ;; Known to the worker, not decoded in Emacs, and not asked for again.
            (answer 200.0)
            (vellumory--pump)
            (should (= (length (asked)) 8))
            (should-not (vellumory--tile-image (nth 4 tiles)))
            ;; A page missing in view stops it.
            (clrhash vellumory--rendered)
            (vellumory--pump)
            (let ((ahead (caar (renders))))
              (should (equal (car (last (asked))) 4))
              (setq vellumory--visible (list (nth 6 tiles)) vellumory--visible-and-near vellumory--visible)
              (vellumory--pump)
              (should (memq ahead cancelled))
              (should (equal (car (last (asked))) 6)))
            ;; Switched off.
            (answer 200.0)
            (let ((count (length (asked))) (vellumory-render-ahead-pages nil))
              (clrhash vellumory--inflight)
              (vellumory--pump)
              (should (= (length (asked)) count)))))))))

(ert-deftest vellumory-adaptive-refocus-previews-then-sharp ()
  (with-temp-buffer
    (let ((tiles (vellumory-test--tiles 4)) sent cancelled)
      (vellumory-test--with-worker sent cancelled
        (setq vellumory--visible (seq-take tiles 2) vellumory--visible-and-near tiles)
        ;; Moving over expensive content: request cheap whole-page previews.
        (setq vellumory--cost 900.0 vellumory--last-motion (float-time))
        (vellumory--pump)
        (should (= (length sent) 2))
        (should (cl-every (lambda (r) (= (alist-get 'top (nth 2 r)) 0)) sent))
        (should (cl-every (lambda (r) (< (alist-get 'width (nth 2 r)) 600)) sent))
        (vellumory-test--reply 1 '((result (path . "/run/preview.ppm") (pixels . 100) (ms . 1.0))))
        (should (= (vellumory--tile-quality (nth 0 tiles)) 1))
        (should (eq 'slice (car (car (get-text-property (vellumory--tile-position (nth 0 tiles)) 'display)))))
        ;; Motion stops: visible tiles refocus to sharp ahead of prefetch.
        (setq vellumory--last-motion 0.0)
        (vellumory--pump)
        (should (equal (mapcar (lambda (r) (alist-get 'right (nth 2 r))) (seq-take sent 1)) '(600)))
        ;; Cheap content renders sharp even while moving.
        (clrhash vellumory--inflight) (setq sent nil)
        (setq vellumory--cost 1.0 vellumory--last-motion (float-time)
              vellumory--visible (last tiles 2))
        (vellumory--pump)
        (should (cl-every (lambda (r) (= (alist-get 'width (nth 2 r)) 600)) sent))))))

(ert-deftest vellumory-signature-change-rerenders-without-flashing ()
  (with-temp-buffer
    (let ((tiles (vellumory-test--tiles 1)) sent cancelled)
      (vellumory-test--with-worker sent cancelled
        (setq vellumory--visible tiles vellumory--visible-and-near tiles vellumory--last-motion 0.0)
        (vellumory--pump)
        (vellumory-test--reply 1 '((result (path . "/run/plain.ppm") (pixels . 1) (ms . 1.0))))
        (should-not (vellumory--needs-sharp (car tiles)))
        ;; A selection on the page changes the raster signature.
        (setq vellumory--selection '((0 "word" [((x0 . 1) (y0 . 2) (x1 . 3) (y1 . 2)
                                                  (x2 . 3) (y2 . 4) (x3 . 1) (y3 . 4))])))
        (should (vellumory--needs-sharp (car tiles)))
        (vellumory--pump)
        (let ((overlay (alist-get 'overlay (nth 2 (car sent)))))
          (should (equal (alist-get 'kinds overlay) [2]))
          (should (equal (alist-get 'quads overlay) [[1 2 3 2 3 4 1 4]]))
          (should (equal (alist-get 'blend overlay) "multiply")))
        ;; The old image stays on screen until the new raster arrives.
        (should (equal (plist-get (cdr (vellumory--tile-image (car tiles))) :file) "/run/plain.ppm"))
        (should (= (vellumory--tile-quality (car tiles)) 2))))))

(ert-deftest vellumory-theme-and-dark-overlays ()
  (with-temp-buffer
    (let ((vellumory-theme 'invert))
      (vellumory-test--tiles 1)
      (should (equal (vellumory--theme-params) "invert"))
      (setq vellumory--selection '((0 "x" [((x0 . 0) (y0 . 0) (x1 . 1) (y1 . 0) (x2 . 1) (y2 . 1) (x3 . 0) (y3 . 1))])))
      (let ((overlay (vellumory--page-overlay 0)))
        (should (equal (alist-get 'blend overlay) "normal"))
        (should (= (aref (aref (alist-get 'palette overlay) 2) 3) 110)))
      (setq vellumory-theme 'tint)
      (cl-letf (((symbol-function 'face-foreground) (lambda (&rest _) "white"))
                ((symbol-function 'face-background) (lambda (&rest _) "black"))
                ((symbol-function 'color-name-to-rgb)
                 (lambda (name &rest _) (pcase name ("white" '(1.0 1.0 1.0)) ("black" '(0.0 0.0 0.0))))))
        (should (equal (vellumory--theme-params) '((fg . #xffffff) (bg . 0))))
        ;; A terminal that does not tell its colours: the original, not black on black.
        (cl-letf (((symbol-function 'face-background) (lambda (&rest _) "unspecified-bg")))
          (should-not (vellumory--theme-params)))))))

(ert-deftest vellumory-thumbnails-use-only-spare-capacity ()
  (with-temp-buffer
    (let* ((tiles (vellumory-test--tiles 3))
           (first (vellumory--thumbnail-create :page 0 :width 48 :height 64 :position 1))
           (second (vellumory--thumbnail-create :page 1 :width 48 :height 64 :position 3))
           (visible (list first second)) sent cancelled)
      (setq vellumory--thumbnail-buffer (generate-new-buffer " *preview-test*"))
      (unwind-protect
          (vellumory-test--with-worker sent cancelled
            (with-current-buffer vellumory--thumbnail-buffer (insert " \n \n"))
            (cl-letf (((symbol-function 'vellumory--thumbnail-visible-items) (lambda () visible))
                      ((symbol-function 'vellumory--reading-position) (lambda (&rest _) nil)))
              (setq vellumory--visible tiles vellumory--visible-and-near tiles vellumory--last-motion 0.0)
              (vellumory--pump)
              (vellumory--update-thumbnails)
              ;; Reader tiles fill every slot; previews wait.
              (should (= (length sent) 3))
              (should (cl-every (lambda (r) (null (alist-get 'priority (nth 2 r)))) nil))
              (vellumory-test--reply 1 '((result (path . "/run/a.ppm") (pixels . 1) (ms . 1.0))))
              (vellumory-test--reply 2 '((result (path . "/run/b.ppm") (pixels . 1) (ms . 1.0))))
              (vellumory-test--reply 3 '((result (path . "/run/c.ppm") (pixels . 1) (ms . 1.0))))
              (vellumory--update-thumbnails)
              (let ((previews (cl-remove-if-not (lambda (r) (eql 1000 (alist-get 'priority (nth 2 r)))) sent)))
                (should (= (length previews) 2))
                (vellumory-test--reply (car (car previews))
                                       '((result (path . "/run/t.ppm") (pixels . 1)))))
              (should (memq (vellumory--thumbnail-state second) '(ready nil)))
              ;; Relayout cancels outstanding preview work.
              (with-current-buffer vellumory--thumbnail-buffer (setq-local vellumory--thumbnail-source nil))
              (vellumory--cancel-thumbnails)
              (should (= (hash-table-count vellumory--thumbnail-inflight) 0))
              (should cancelled)))
        (kill-buffer vellumory--thumbnail-buffer)))))

;;;; Links and selection

(ert-deftest vellumory-link-map-hint-labels-and-history ()
  (with-temp-buffer
    (let ((tiles (vellumory-test--tiles 3)) sent cancelled destination)
      (vellumory-test--with-worker sent cancelled
        (puthash 0 [((x0 . 61.2) (y0 . 10.2) (x1 . 122.4) (y1 . 20.4) (uri . "#page=3")
                     (external) (page . 2) (x . 0) (y . 120))
                    ((x0 . 0) (y0 . 500) (x1 . 10) (y1 . 510) (uri . "https://example.org")
                     (external . t) (page) (x . 0) (y . 0))]
                 vellumory--links)
        (let ((map (vellumory--link-map (car tiles))))
          ;; Only the link inside this 192 px strip; 1 px = 1.02 pt at width 600.
          (should (= (length map) 1))
          (should (equal (car (car map)) '(rect . ((60 . 10) . (120 . 20)))))
          ;; Within the document, a function: it starts the preview where one can
          ;; show, else says where the link goes.
          (should (equal (funcall (plist-get (nth 2 (car map)) 'help-echo) (selected-window) nil nil)
                         "Go to page 3")))
        (should (equal (vellumory--hint-labels 3 "ab") '("aa" "ab" "ba")))
        (should (equal (vellumory--hint-labels 2 "ab") '("a" "b")))
        (cl-letf (((symbol-function 'vellumory--restore-position) (lambda (p &rest _) (setq destination p)))
                  ((symbol-function 'vellumory--refresh) #'ignore)
                  ((symbol-function 'vellumory--reading-position)
                   (lambda (&rest _) (or destination '((page . 0) (y . 5))))))
          (vellumory--visit-link (aref (gethash 0 vellumory--links) 0))
          (should (equal destination '((page . 2) (y . 108))))
          (vellumory-history-back)
          (should (equal destination '((page . 0) (y . 5)))))
        ;; Unknown pages request links exactly once.
        (should-not (vellumory--ensure-links 1))
        (should-not (vellumory--ensure-links 1))
        (should (= 1 (cl-count "links" sent :key #'cadr :test #'equal)))))))

(ert-deftest vellumory-selection-orders-endpoints-across-pages ()
  (with-temp-buffer
    (let ((tiles (vellumory-test--tiles 3)) sent cancelled selected)
      (ignore tiles)
      (vellumory-test--with-worker sent cancelled
        (vellumory--select-range '(2 10 40) '(0 50 60) 'chars (lambda (s) (setq selected s)))
        (should (equal (mapcar (lambda (r) (alist-get 'page (nth 2 r))) (reverse sent)) '(0 1 2)))
        (let ((first (nth 2 (car (last sent)))) (middle (nth 2 (cadr sent))) (last (nth 2 (car sent))))
          (should (equal (alist-get 'start first) '((x . 50) (y . 60))))
          (should-not (alist-get 'end first))
          (should-not (or (alist-get 'start middle) (alist-get 'end middle)))
          (should (equal (alist-get 'end last) '((x . 10) (y . 40)))))
        (dolist (r (reverse sent))
          (vellumory-test--reply (car r) `((result (text . ,(format "p%d" (alist-get 'page (nth 2 r))))
                                                   (quads . [])))))
        (should (equal (mapcar #'cadr selected) '("p0" "p1" "p2")))
        (cl-letf (((symbol-function 'vellumory--refresh) #'ignore)
                  ((symbol-function 'gui-set-selection) #'ignore))
          (vellumory--set-selection selected))
        (should (equal (vellumory-selection-text) "p0\np1\np2"))
        (vellumory-copy-selection)
        (should (equal (current-kill 0) "p0\np1\np2"))))))

;;;; File visiting

(ert-deftest vellumory-file-buffer-never-writes-layout ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-visit-" t))
         (file (expand-file-name "visited document.pdf" directory))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program)
         (auto-mode-alist auto-mode-alist) (magic-mode-alist magic-mode-alist))
    (skip-unless (and program source))
    (copy-file source file)
    (let ((bytes (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally file)
                                   (buffer-string))))
      (vellumory-install)
      (unwind-protect
          (let ((buffer (find-file-noselect file)))
            (with-current-buffer buffer
              (should (derived-mode-p 'vellumory-mode))
              (should (equal vellumory--file (file-truename file)))
              (let ((deadline (+ (float-time) 10)))
                (while (and (not vellumory--pages) (< (float-time) deadline))
                  (accept-process-output vellumory--process .05)))
              (should (= (length vellumory--pages) 3))
              (should (> (length vellumory--rows) 3))
              ;; Saving never writes the layout into the document.
              (set-buffer-modified-p t)
              (save-buffer)
              (should-not (buffer-modified-p))
              (should (equal bytes (with-temp-buffer (set-buffer-multibyte nil)
                                                     (insert-file-contents-literally file) (buffer-string))))
              ;; Leaving the mode shows the real bytes again.
              (fundamental-mode)
              (should (equal (encode-coding-string (buffer-string) 'raw-text) bytes))
              (should-not (process-live-p vellumory--process)))
            (kill-buffer buffer)
            ;; `vellumory-open' works without `vellumory-install' and never runs
            ;; another mode first; its handler must not see unrelated files.
            (vellumory-uninstall)
            (make-symbolic-link file (expand-file-name "link.pdf" directory))
            (let ((opened (vellumory-open (expand-file-name "link.pdf" directory) t)))
              (with-current-buffer opened
                (should (derived-mode-p 'vellumory-mode))
                (let ((deadline (+ (float-time) 10)))
                  (while (and (not vellumory--pages) (< (float-time) deadline))
                    (accept-process-output vellumory--process .05)))
                (should (= (length vellumory--pages) 3))
                ;; Symlinked visits hand the worker a plain, unquoted path.
                (should (equal vellumory--file (file-truename file)))
                (should-not (string-prefix-p "/:" vellumory--file)))
              (should-not (rassq #'vellumory--file-handler file-name-handler-alist))
              (kill-buffer opened)))
        (delete-directory directory t)))))

(ert-deftest vellumory-materializes-non-file-buffers-by-content ()
  (let ((vellumory-cache-directory (make-temp-file "vellumory-cache-" t)))
    (unwind-protect
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert "%PDF-1.7 fake bytes")
          (let ((file (vellumory--materialize)))
            (should (string-prefix-p (expand-file-name "sources/" vellumory-cache-directory) file))
            (should (string-match-p (concat (secure-hash 'sha256 (current-buffer)) "\\.pdf\\'") file))
            (should (equal (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally file)
                                             (buffer-string))
                           "%PDF-1.7 fake bytes"))
            (should (equal file (vellumory--materialize)))))
      (delete-directory vellumory-cache-directory t))))

;;;; Navigation, previews and search

(defun vellumory-test--request (method params)
  (let ((deadline (+ (float-time) 10)) reply)
    (vellumory--rpc method params (lambda (r) (setq reply r)))
    (while (and (not reply) (< (float-time) deadline) (process-live-p vellumory--process))
      (accept-process-output vellumory--process .05))
    (should reply)
    reply))

(defun vellumory-test--navigation-data ()
  [((title . "Chapter\nOne") (depth . 0) (page . 0) (y . 192) (uri . "#page=1") (expanded . t))
   ((title . "Section") (depth . 1) (page . 1) (y . 0) (uri . "#page=2"))
   ((title . "Section") (depth . 1) (page . 2) (y . 120) (uri . "#page=3"))
   ((title . "Resources") (depth . 0) (page) (y . 0) (uri . "") (expanded))
   ((title . "Website") (depth . 1) (page) (y . 0) (uri . "https://lean-lang.org/"))])

(ert-deftest vellumory-outline-buttons-folding-and-imenu ()
  (save-window-excursion
    (with-temp-buffer
      (let ((source (current-buffer)) destination)
        (setq vellumory--hash "snapshot" vellumory--navigation-state 'ready
              vellumory--pages [((width . 612)) ((width . 792)) ((width . 568))]
              vellumory--labels ["i" "Ch-1" "Ch-2"]
              vellumory--outline (vellumory-test--navigation-data)
              vellumory--outline-buffer (generate-new-buffer " *contents-test*"))
        (unwind-protect
            (progn
              (with-current-buffer vellumory--outline-buffer (vellumory-outline-mode))
              (vellumory--update-outline-buffer)
              (cl-letf (((symbol-function 'vellumory--restore-position) (lambda (position &rest _) (setq destination position)))
                        ((symbol-function 'vellumory--refresh) #'ignore))
                (with-current-buffer vellumory--outline-buffer
                  (goto-char (point-min))
                  (should (looking-at-p "\\* Chapter One"))
                  (vellumory-outline-activate))
                (should (equal destination '((page . 0) (y . 192))))
                (with-current-buffer source
                  (let ((items (vellumory--imenu-index)))
                    (should (= (length items) 3))
                    (should-not (equal (car (nth 1 items)) (car (nth 2 items))))
                    (imenu (nth 2 items))))
                (should (equal destination '((page . 2) (y . 120)))))
              (with-current-buffer (buffer-local-value 'vellumory--outline-buffer source)
                (goto-char (point-min))
                (search-forward "Website")
                (should (invisible-p (1- (point))))
                (outline-show-all)
                (should-not (invisible-p (1- (point))))))
          (when (buffer-live-p (buffer-local-value 'vellumory--outline-buffer source))
            (kill-buffer (buffer-local-value 'vellumory--outline-buffer source))))))))

(ert-deftest vellumory-outline-single-root-is-open ()
  "Contents under one entry, a book's title, show its chapters at once; the
sections under them stay folded."
  (with-temp-buffer
    (let ((contents (generate-new-buffer " *contents-test*")))
      (setq vellumory--hash "snapshot" vellumory--navigation-state 'ready
            vellumory--outline [((title . "Book") (depth . 0) (page) (uri . "") (expanded))
                                ((title . "Chapter") (depth . 1) (page . 1) (uri . "#page=2") (expanded))
                                ((title . "Section") (depth . 2) (page . 2) (uri . "#page=3") (expanded))]
            vellumory--outline-buffer contents)
      (unwind-protect
          (progn
            (with-current-buffer contents (vellumory-outline-mode))
            (vellumory--update-outline-buffer)
            (with-current-buffer contents
              (goto-char (point-min))
              (search-forward "Chapter")
              (should-not (invisible-p (1- (point))))
              (search-forward "Section")
              (should (invisible-p (1- (point))))))
        (kill-buffer contents)))))

(ert-deftest vellumory-navigation-stale-replies-and-actions ()
  (with-temp-buffer
    (let (callbacks visited)
      (setq vellumory--hash "old" vellumory--pages [nil nil nil])
      (cl-letf (((symbol-function 'vellumory--rpc) (lambda (_method _params callback &optional _id) (push callback callbacks)))
                ((symbol-function 'browse-url) (lambda (uri &rest _) (setq visited uri))))
        (vellumory--load-navigation)
        (setq vellumory--hash "new")
        (vellumory--load-navigation)
        (funcall (cadr callbacks) '((result (hash . "old") (outline . []) (labels . ["old"]))))
        (should (eq vellumory--navigation-state 'loading))
        (funcall (car callbacks) `((result (hash . "new") (outline . ,(vellumory-test--navigation-data))
                                         (labels . ["i" "Ch-1" "Ch-2"]))))
        (should (eq vellumory--navigation-state 'ready))
        (should (equal (vellumory--page-description 1) "Ch-1 (2)"))
        (let ((external (aref vellumory--outline 4)))
          (should-error (vellumory--follow-outline (current-buffer) "old" external) :type 'user-error)
          (should-not visited)
          ;; An address in the contents is asked about as one on a page is.
          (let ((asked 0))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (cl-incf asked) nil)))
              (vellumory--follow-outline (current-buffer) "new" external)
              (should (eql asked 1))
              (should-not visited))
            (let ((vellumory-confirm-external-links nil))
              (vellumory--follow-outline (current-buffer) "new" external)))
          (should (equal visited "https://lean-lang.org/"))
          ;; What is no web address is asked about whatever the option says.
          (setq visited nil)
          (let ((vellumory-confirm-external-links nil))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
              (vellumory--open-uri "file:///etc/passwd")))
          (should-not visited))
        (should-error (vellumory--follow-outline (current-buffer) "new" '((uri . "javascript:alert(1)")))
                      :type 'user-error)
        ;; Going to a heading is a jump `vellumory-history-back' returns from.
        (let (shown)
          (cl-letf (((symbol-function 'vellumory--reading-position) (lambda (&rest _) '((page . 2) (y . 40))))
                    ((symbol-function 'vellumory--restore-position) (lambda (position &rest _) (setq shown position)))
                    ((symbol-function 'vellumory--refresh) #'ignore))
            (setq vellumory--back nil vellumory--forward '(((page . 0) (y . 0))) vellumory--last-motion 5.0)
            (vellumory--follow-outline (current-buffer) "new" (aref vellumory--outline 1))
            (should (equal shown '((page . 1) (y . 0))))
            (should (equal vellumory--back '(((page . 2) (y . 40)))))
            (should-not vellumory--forward)
            (should (= vellumory--last-motion 0.0))))))))

(ert-deftest vellumory-thumbnail-aspect-labels-and-buttons ()
  (save-window-excursion
    (with-temp-buffer
      (let ((source (current-buffer)) visited)
        (setq vellumory--hash "snapshot"
              vellumory--pages [((width . 612) (height . 792)) ((width . 792) (height . 612))]
              vellumory--labels ["i" "Chapter 1"]
              vellumory--thumbnail-buffer (generate-new-buffer " *preview-layout-test*"))
        (unwind-protect
            (progn
              (with-current-buffer vellumory--thumbnail-buffer (vellumory-thumbnails-mode))
              (vellumory--thumbnail-layout)
              (should (= (length vellumory--thumbnails) 2))
              (should (> (vellumory--thumbnail-height (aref vellumory--thumbnails 0))
                         (vellumory--thumbnail-height (aref vellumory--thumbnails 1))))
              (cl-letf (((symbol-function 'vellumory-goto-page) (lambda (page) (setq visited page))))
                (with-current-buffer vellumory--thumbnail-buffer
                  (should (string-match-p "Chapter 1 (2)" (buffer-string)))
                  (goto-char (point-min))
                  (vellumory-thumbnail-next)
                  (vellumory-thumbnail-visit))
                (should (= visited 2))
                (with-current-buffer (buffer-local-value 'vellumory--thumbnail-buffer source)
                  (goto-char (point-min))
                  (vellumory-thumbnail-visit))
                (should (= visited 1))
                (with-current-buffer source (setq vellumory--hash "changed"))
                (with-current-buffer (buffer-local-value 'vellumory--thumbnail-buffer source)
                  (should-error (vellumory-thumbnail-visit) :type 'user-error))))
          (kill-buffer (buffer-local-value 'vellumory--thumbnail-buffer source)))))))

(defun vellumory-test--search-result (query page ys)
  `((result (hash . "snapshot") (query . ,query) (page . ,page)
            (hits . ,(vconcat (mapcar (lambda (y)
                                      (vector `((x0 . 42) (y0 . ,y) (x1 . 80) (y1 . ,y)
                                                (x2 . 80) (y2 . ,(+ y 12)) (x3 . 42) (y3 . ,(+ y 12))))) ys))))))


(ert-deftest vellumory-search-direction-wrap-and-demand ()
  (with-temp-buffer
    (let (requests callbacks destination)
      (setq vellumory--hash "snapshot" vellumory--pages [nil nil nil])
      (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                ((symbol-function 'vellumory--rpc)
                 (lambda (_method params callback &optional _id) (push params requests) (push callback callbacks)))
                ((symbol-function 'vellumory--restore-position) (lambda (p &rest _) (setq destination p)))
                ((symbol-function 'vellumory--refresh) #'ignore))
        (vellumory--search-begin "needle" nil '((page . 0) (y . 150)))
        (should (= (length requests) 1))
        (funcall (pop callbacks) (vellumory-test--search-result "needle" 0 '(100 200)))
        (should (equal vellumory--search-current '(0 . 1)))
        (should (equal destination '((page . 0) (y . 164))))
        (should-not vellumory--search-job)
        (should (= (length requests) 1)) ; Finding a match does not scan the document.
        (vellumory-search-next)
        (should (= (alist-get 'page (car requests)) 1))
        (funcall (pop callbacks) (vellumory-test--search-result "needle" 1 nil))
        (should (= (alist-get 'page (car requests)) 2))
        (funcall (pop callbacks) (vellumory-test--search-result "needle" 2 '(50)))
        (should (equal vellumory--search-current '(2 . 0)))
        ;; Highlights for the current match are distinct.
        (should (equal (mapcar #'cdr (vellumory--search-page-quads 2)) '(t)))
        (should (equal (mapcar #'cdr (vellumory--search-page-quads 0)) '(nil nil)))
        (vellumory-search-next)
        (should (equal vellumory--search-current '(0 . 0)))
        (should (string-match-p "wrapped" vellumory--search-status))
        (vellumory-search-previous)
        (should (equal vellumory--search-current '(2 . 0)))
        (should (= (length requests) 3)) ; Repeated navigation uses page results.
        (vellumory-search-clear)
        (should-not vellumory--search-current)
        (should-not (vellumory--search-page-quads 2))
        (should-not vellumory--search-job)))))

(ert-deftest vellumory-search-replacement-cancellation-and-no-match ()
  (with-temp-buffer
    (let (requests callbacks)
      (setq vellumory--hash "snapshot" vellumory--pages [nil nil])
      (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                ((symbol-function 'vellumory--rpc)
                 (lambda (_method params callback &optional _id) (push params requests) (push callback callbacks)))
                ((symbol-function 'vellumory--refresh) #'ignore))
        (vellumory--search-begin "old" nil '((page . 0) (y . 0)))
        (vellumory--search-begin "new" nil '((page . 0) (y . 0)))
        (should (= (length requests) 1))
        (funcall (pop callbacks) (vellumory-test--search-result "old" 0 '(10)))
        (should-not vellumory--search-current)
        (should (= (hash-table-count vellumory--search-cache) 0))
        (should (equal (alist-get 'query (car requests)) "new"))
        (funcall (pop callbacks) (vellumory-test--search-result "new" 0 nil))
        (funcall (pop callbacks) (vellumory-test--search-result "new" 1 nil))
        (should (equal vellumory--search-status "No match"))
        (should-not vellumory--search-job)
        (should-not vellumory--search-busy)
        (vellumory--search-begin "cancel" nil '((page . 0) (y . 0)))
        (vellumory-search-clear)
        (funcall (pop callbacks) (vellumory-test--search-result "cancel" 0 '(10)))
        (should-not vellumory--search-current)
        (should-not vellumory--search-cache)
        (should-not vellumory--search-busy)))))

(ert-deftest vellumory-search-is-independent-of-render-slots-and-bounded ()
  (with-temp-buffer
    (let ((tiles (vellumory-test--tiles 2)) sent cancelled)
      (vellumory-test--with-worker sent cancelled
        (setq vellumory--visible tiles vellumory--visible-and-near tiles vellumory--last-motion 0.0)
        (vellumory--pump)
        (should (= (length sent) 2))
        ;; Search runs on the worker's document thread even while renders are busy.
        (vellumory--search-begin "query" nil '((page . 0) (y . 0)))
        (should (equal (cadr (car sent)) "search"))
        (vellumory-test--reply (car (car sent)) (vellumory-test--search-result "query" 0 nil))
        (should (equal (cadr (car sent)) "search"))
        (should (= (alist-get 'page (nth 2 (car sent))) 1))
        (vellumory-test--reply (car (car sent)) (vellumory-test--search-result "query" 1 nil))
        (should-not vellumory--search-busy)
        (dotimes (page 50) (vellumory--search-cache-put page '((hits . []))))
        (should (= (hash-table-count vellumory--search-cache) 16))
        (should-not (gethash 0 vellumory--search-cache))
        (should (gethash 49 vellumory--search-cache))))))

(ert-deftest vellumory-search-reports-incomplete-page ()
  (with-temp-buffer
    (setq vellumory--pages [nil nil] vellumory--search-query "query"
          vellumory--search-job '(:page 0 :direction -1 :first nil :remaining 2))
    (let ((result (alist-get 'result (vellumory-test--search-result "query" 0 '(10)))))
      (push '(truncated . t) result)
      (vellumory--search-step result)
      (should-not vellumory--search-current)
      (should-not vellumory--search-job)
      (should (string-match-p "Too many matches" vellumory--search-status)))))

(ert-deftest vellumory-real-worker-protocol ()
  (let ((vellumory-program (getenv "VELLUMORY_TEST_PROGRAM")))
    (skip-unless vellumory-program)
    (with-temp-buffer
      (unwind-protect
          (progn
            (vellumory--start)
            (let ((hello (alist-get 'result (vellumory-test--request "hello" nil))))
              (should (= 3 (alist-get 'protocol hello)))
              (should (>= (alist-get 'threads hello) 1)))
            (should (alist-get 'error (vellumory-test--request "render" nil)))
            (let ((opened (vellumory-test--request "open" `((path . ,(getenv "VELLUMORY_TEST_PDF"))))))
              (should (= 3 (length (alist-get 'pages (alist-get 'result opened))))))
            (let ((nav (alist-get 'result (vellumory-test--request "navigation" nil))))
              (should (equal (alist-get 'labels nav) ["i" "Ch-1" "Ch-2"]))
              (should (= (length (alist-get 'outline nav)) 5))
              (should (= (alist-get 'y (aref (alist-get 'outline nav) 2)) 120)))
            (let ((links (alist-get 'links (alist-get 'result (vellumory-test--request "links" '((page . 0)))))))
              (should (= (length links) 2))
              (should (cl-some (lambda (l) (eql (alist-get 'page l) 2)) links)))
            (let ((found (alist-get 'result (vellumory-test--request "search" '((page . 0) (query . "text"))))))
              (should (= (length (alist-get 'hits found)) 17))
              (should-not (alist-get 'truncated found)))
            (should (alist-get 'error (vellumory-test--request "search" '((page . 99) (query . "text")))))
            (should (alist-get 'error (vellumory-test--request "search" '((page . 0) (query . "text") (limit . "bad")))))
            (should (alist-get 'error (vellumory-test--request "search" '((page . 0) (query . "text") (case_sensitive . "bad")))))
            (let* ((reply (vellumory-test--request "render" '((page . 0) (width . 300) (left . 10) (right . 110)
                                                              (top . 1) (bottom . 100))))
                   (path (alist-get 'path (alist-get 'result reply))))
              (should (file-exists-p path))
              (should (= (alist-get 'pixels (alist-get 'result reply)) (* 100 99)))
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally path)
                (should (string-prefix-p "P6\n100 99\n255\n" (buffer-string)))))
            (let* ((overlay '((quads . [[0 0 10 0 10 10 0 10]]) (kinds . [0]) (palette . [[255 0 0 255]])))
                   (marked (vellumory-test--request "render" `((page . 0) (width . 300) (top . 0) (bottom . 10)
                                                               (overlay . ,overlay)))))
              (should (alist-get 'result marked)))
            (should (string-match-p "Vellumory" (alist-get 'text (alist-get 'result
                           (vellumory-test--request "text" '((page . 0)))))))
            ;; At rest every thread gives back its freed memory, then serves
            ;; again: renders and document work after a deep and a light rest.
            (should (alist-get 'result (vellumory-test--request "rest" '((deep . t)))))
            (should (alist-get 'result (vellumory-test--request "rest" nil)))
            (should (= (alist-get 'pixels (alist-get 'result (vellumory-test--request
                                                               "render" '((page . 1) (width . 200) (top . 0) (bottom . 20)))))
                       (* 200 20)))
            (should (alist-get 'result (vellumory-test--request "text" '((page . 1)))))
            (should (alist-get 'error (vellumory-test--request "open" '((path . "/nonexistent/vellumory.pdf")))))
            ;; A failed open preserves the previous immutable document.
            (should (alist-get 'result (vellumory-test--request "text" '((page . 2))))))
        (when (process-live-p vellumory--process) (delete-process vellumory--process))))))

(ert-deftest vellumory-views-record-no-undo ()
  "The read-only views are rebuilt, never edited: they keep no undo records."
  (dolist (library '(vellumory-navigation vellumory-details vellumory-diff vellumory-doctor vellumory-edit
                     vellumory-reflow vellumory-search vellumory-thumbnails vellumory-validate vellumory-features))
    (require library))
  (dolist (mode '(vellumory-features-mode vellumory-outline-mode vellumory-details-mode vellumory-diff-mode vellumory-doctor-mode
                  vellumory-history-mode vellumory-reflow-mode vellumory-occur-mode
                  vellumory-thumbnails-mode vellumory-validation-mode))
    (with-current-buffer (generate-new-buffer "view")
      (unwind-protect
          (progn
            (funcall mode)
            (let ((inhibit-read-only t)) (insert "* One\n** Two\n") (erase-buffer))
            (ert-info ((symbol-name mode)) (should (eq buffer-undo-list t))))
        (kill-buffer)))))

(ert-deftest vellumory-an-emptied-buffer-gives-its-room-back ()
  "The room of a document's bytes does not stay as the buffer's gap."
  (let* ((directory (make-temp-file "vellumory-gap-" t))
         (file (expand-file-name "big.pdf" directory)))
    (unwind-protect
        (with-current-buffer (generate-new-buffer "big.pdf")
          (unwind-protect
              (progn
                (set-buffer-multibyte nil)
                (insert "%PDF-1.7 " (make-string (* 3 1024 1024) ?x))
                (setq buffer-file-name file default-directory directory)
                (set-buffer-modified-p nil)
                (erase-buffer)
                (set-buffer-modified-p nil)
                ;; What this guards against: the room is still there.
                (should (> (gap-size) (* 3 1024 1024)))
                (vellumory--release-gap)
                (should (< (gap-size) 65536))
                (should (zerop (buffer-size)))
                (should (equal buffer-file-name file))
                (should (equal default-directory directory))
                (should-not (buffer-modified-p))
                (should-not (get-buffer " *vellumory-gap*"))
                ;; The buffer is an ordinary one afterwards.
                (insert "page")
                (should (equal (buffer-string) "page"))
                ;; A small gap is left alone, and so is a buffer with text.
                (let ((gap (gap-size)))
                  (vellumory--release-gap)
                  (should (= (gap-size) gap))))
            (set-buffer-modified-p nil)
            (kill-buffer)))
      (delete-directory directory t))))

(ert-deftest vellumory-visit-skips-reading-document-bytes ()
  (let* ((directory (make-temp-file "vellumory-handler-" t))
         (file (expand-file-name "big.pdf" directory))
         (other (expand-file-name "notes.txt" directory))
         (auto-mode-alist (cons (cons (vellumory--extension-regexp) 'vellumory-mode) auto-mode-alist))
         (file-name-handler-alist (cons (cons (vellumory--extension-regexp) #'vellumory--file-handler)
                                        file-name-handler-alist)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "%PDF-1.7 " (make-string 5000 ?x)))
          (with-temp-file other (insert "plain"))
          (with-temp-buffer
            (should (equal (insert-file-contents file t) (list file 0)))
            (should (zerop (buffer-size)))
            (should (equal buffer-file-name file))
            (should (verify-visited-file-modtime))
            (should-not (buffer-modified-p)))
          ;; Literal visits, partial reads and other files read normally.
          (with-temp-buffer
            (insert-file-contents-literally file t)
            (should (= (buffer-size) 5009)))
          (with-temp-buffer
            (insert-file-contents file nil 0 4)
            (should (equal (buffer-string) "%PDF")))
          (with-temp-buffer
            (insert-file-contents other t)
            (should (equal (buffer-string) "plain")))
          (let ((vellumory-visit-without-reading nil))
            (with-temp-buffer
              (insert-file-contents file t)
              (should (= (buffer-size) 5009))))
          ;; Other operations pass through untouched.
          (should (file-exists-p file))
          (should (= (file-attribute-size (file-attributes file)) 5009)))
      (delete-directory directory t))))

(ert-deftest vellumory-evil-normal-state-bindings ()
  (let ((evil-lisp (getenv "VELLUMORY_EVIL_LISP")))
    (skip-unless (and evil-lisp (file-directory-p evil-lisp)))
    (add-to-list 'load-path evil-lisp)
    ;; The shell's evil is compiled for its Emacs; another may not read it.
    (skip-unless (ignore-errors (require 'evil) t))
    (require 'vellumory-evil)
    (vellumory-evil-setup)
    (let ((state-map (evil-get-auxiliary-keymap vellumory-mode-map 'normal)))
      (dolist (binding '(("gg" . vellumory-evil-goto-first-page) ("G" . vellumory-evil-goto-last-page)
                         ("j" . vellumory-scroll-down) ("zi" . vellumory-zoom-in) ("/" . vellumory-search)
                         ("n" . vellumory-search-next) ("o" . vellumory-outline) ("y" . vellumory-copy-selection)))
        (should (eq (lookup-key state-map (kbd (car binding))) (cdr binding))))
      ;; Vellumory's selection, not evil's region drag, owns the mouse.
      (should (eq (lookup-key state-map [down-mouse-1]) #'vellumory-mouse-press))
      (should (eq (lookup-key state-map (kbd "C-o")) #'vellumory-history-back)))
    ;; A view's own keys outrank evil's: in the store d forgets, it does not delete text.
    (require 'vellumory-store)
    (let ((state-map (evil-get-auxiliary-keymap vellumory-store-mode-map 'normal)))
      (dolist (binding '(("d" . vellumory-store-forget) ("D" . vellumory-store-forget-missing)
                         ("u" . vellumory-store-restore) ("x" . vellumory-store-prune)
                         ("RET" . vellumory-store-visit)))
        (should (eq (lookup-key state-map (kbd (car binding))) (cdr binding)))))
    (should (eq (evil-initial-state 'vellumory-mode) 'normal))
    ;; Counts reach the page commands as prefix arguments.
    (with-temp-buffer
      (let (visited)
        (setq vellumory--pages (make-vector 9 nil))
        (cl-letf (((symbol-function 'vellumory-goto-page) (lambda (page) (setq visited page))))
          (let ((current-prefix-arg 5)) (call-interactively #'vellumory-evil-goto-last-page))
          (should (= visited 5))
          (call-interactively #'vellumory-evil-goto-last-page)
          (should (= visited 9))
          (call-interactively #'vellumory-evil-goto-first-page)
          (should (= visited 1)))))
    ;; Registers hold exact positions and work with `jump-to-register'.
    (with-temp-buffer
      (let (restored)
        (cl-letf (((symbol-function 'vellumory--reading-position) (lambda (&rest _) '((page . 3) (y . 42.5))))
                  ((symbol-function 'vellumory--restore-position) (lambda (p &rest _) (setq restored p)))
                  ((symbol-function 'vellumory--refresh) #'ignore))
          (vellumory-point-to-register ?q)
          (jump-to-register ?q)
          (should (equal restored '((page . 3) (y . 42.5)))))))))

(defun vellumory-test--wait (predicate &optional seconds)
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall predicate)))

(ert-deftest vellumory-edit-commands-undo-redo-and-history-tree ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-edit-" t))
         (file (expand-file-name "doc.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program))
    (skip-unless (and program source))
    (copy-file source file)
    (unwind-protect
        (let ((buffer (vellumory-open file t)) history)
          (with-current-buffer buffer
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 3))))
            ;; Delete the second page; the reader reloads the new state.
            (setq vellumory--current-page 1)
            (vellumory-delete-pages)
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 2))))
            (vellumory-undo)
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 3))))
            (vellumory-redo)
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 2))))
            (vellumory-undo)
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 3))))
            ;; A second branch from the original state.
            (setq vellumory--current-page 0)
            (vellumory-rotate-pages)
            (should (vellumory-test--wait
                     (lambda () (and vellumory--pages
                                     (= (alist-get 'width (aref vellumory--pages 0)) 792)))))
            (setq history (vellumory-history)))
          (with-current-buffer history
            (should (vellumory-test--wait (lambda () vellumory--history)))
            (let ((lines (split-string (buffer-string) "\n")))
              ;; Root, two children of the root, the current state marked.
              (should (= 3 (cl-count-if (lambda (l) (string-match-p "[●○] " l)) lines)))
              (should (cl-some (lambda (l) (string-match-p "├─ ○ .*keep pages 1,3" l)) lines))
              (should (cl-some (lambda (l) (string-match-p "└─ ● .*rotate pages 1" l)) lines))))
          ;; The tree renderer itself, on a deeper branching shape.
          (should (equal (mapcar #'cdr (vellumory--history-tree
                                        [((parent)) ((parent . 0)) ((parent . 1)) ((parent . 0))]))
                         '("" "├─ " "│  " "└─ ")))
          ;; A long run of edits stays at the margin, however long.
          (let ((chain (vconcat (cons '((parent)) (cl-loop for i below 5000 collect `((parent . ,i)))))))
            (should (equal (delete-dups (mapcar #'cdr (vellumory--history-tree chain))) '("")))
            (should (equal (mapcar #'car (vellumory--history-tree chain)) (number-sequence 0 5000))))
          (kill-buffer history)
          (kill-buffer buffer))
      (delete-directory directory t))))

(defun vellumory-test--file-bytes (file)
  "The SHA-256 sum of FILE's bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(ert-deftest vellumory-qpdf-options-edit-or-report ()
  "Options that change the document make an edit, ones that report a report."
  (let* ((vellumory--qpdf-options
          '(((option . "--linearize") (about . "linearize output") (reports) (offered . t))
            ((option . "--check") (about . "check document") (reports . t) (offered))
            ((option . "--encrypt") (about . "start encryption options") (reports) (offered))))
         (done nil))
    (cl-letf (((symbol-function 'vellumory--edit) (lambda (operation &rest _) (push operation done)))
              ((symbol-function 'vellumory--qpdf-report) (lambda (options) (push options done))))
      (should-error (vellumory-qpdf nil) :type 'user-error)
      (vellumory-qpdf '("--linearize" "--pages" "." "1-2" "--"))
      (should (equal done '(((op . "qpdf") (options . ["--linearize" "--pages" "." "1-2" "--"])))))
      (setq done nil)
      (dolist (options '(("--check") ("-check") ("--no-warn" "--check=x")))
        (vellumory-qpdf options)
        (should (equal (pop done) options)))
      ;; Words as a shell has them; a file name in quotes stays one word.
      (cl-letf (((symbol-function 'read-shell-command) (lambda (&rest _) "--overlay '~/my stamp.pdf' --")))
        (should (equal (vellumory--read-qpdf-options)
                       (list "--overlay" (expand-file-name "~/my stamp.pdf") "--")))))
    (cl-letf (((symbol-function 'minibuffer-prompt-end) #'point-min))
      (with-temp-buffer
        (insert "--check --lin")
        (pcase-let ((`(,start ,end ,names . ,rest) (vellumory--qpdf-option-at-point)))
          (should (equal (buffer-substring start end) "--lin"))
          ;; What neither reports nor edits is not proposed.
          (should (equal names '("--linearize" "--check")))
          (should (equal (funcall (plist-get rest :annotation-function) "--linearize") "  linearize output")))
        (insert " file")
        (should-not (vellumory--qpdf-option-at-point))))))

(ert-deftest vellumory-qpdf-options-reach-the-worker ()
  "An edit with options of one's own, its undo, a refusal and a report."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-qpdf-" t))
         (file (expand-file-name "doc.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory--qpdf-options nil)
         (vellumory-program program))
    (skip-unless (and program source))
    (copy-file source file)
    (unwind-protect
        (let ((buffer (vellumory-open file t)) (original (vellumory-test--file-bytes file)))
          (with-current-buffer buffer
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 3))))
            (should (> (length (vellumory--qpdf-options)) 100))
            (vellumory-qpdf '("--pages" "." "1-2" "--"))
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 2))))
            (vellumory-undo)
            (should (vellumory-test--wait (lambda () (equal (vellumory-test--file-bytes file) original))))
            (vellumory-qpdf '("--show-npages"))
            (should (vellumory-test--wait (lambda () (get-buffer "*qpdf: doc.pdf*"))))
            (with-current-buffer "*qpdf: doc.pdf*"
              (should (equal (buffer-string) "3\n"))
              (should (string-match-p "--show-npages · ended with 0" header-line-format)))
            (vellumory-qpdf '("--replace-input"))
            (should (vellumory-test--wait (lambda () (null vellumory--runs))))
            (should (equal (vellumory-test--file-bytes file) original))))
      (dolist (name '("doc.pdf" "*qpdf: doc.pdf*"))
        (when (get-buffer name) (kill-buffer name)))
      (delete-directory directory t))))

(ert-deftest vellumory-transform-is-a-recorded-edit ()
  "One of qpdf's transformations, by name: recorded, undone, refused when unknown."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-transform-" t))
         (file (expand-file-name "doc.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program))
    (skip-unless (and program source))
    (copy-file source file)
    (unwind-protect
        (let ((buffer (vellumory-open file t)) history (original (vellumory-test--file-bytes file)))
          (with-current-buffer buffer
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 3))))
            (should-error (vellumory-transform "no-such-transformation") :type 'user-error)
            (should (equal (vellumory-test--file-bytes file) original))
            (vellumory-transform "coalesce-contents")
            (should (vellumory-test--wait
                     (lambda () (not (equal (vellumory-test--file-bytes file) original)))))
            (setq history (vellumory-history)))
          (with-current-buffer history
            (should (vellumory-test--wait
                     (lambda () (string-match-p "● .*join each page's content streams into one"
                                                (buffer-string))))))
          (with-current-buffer buffer
            (vellumory-undo)
            (should (vellumory-test--wait (lambda () (equal (vellumory-test--file-bytes file) original)))))
          ;; Interleaved with itself: twice the pages; undo brings back three.
          (with-current-buffer buffer
            (vellumory-interleave-documents (list source))
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 6))))
            (vellumory-undo)
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 3)))))
          ;; Every name the Lisp offers is one the worker knows.
          (dolist (entry vellumory-transformations)
            (let ((copy (expand-file-name (concat (cdr entry) ".pdf") directory)))
              (copy-file source copy)
              (with-temp-buffer
                (should (zerop (call-process program nil t nil "edit" copy
                                             (json-encode `((op . "transform") (kind . ,(cdr entry)))))))
                (should (string-match-p "\"changed\":true" (buffer-string))))))
          (kill-buffer history)
          (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest vellumory-manual-names-every-option ()
  "Each user option is in the manual, where the checkout has it."
  (let* ((lisp (file-name-directory (locate-library "vellumory")))
         (manual (expand-file-name "../docs/vellumory.org" lisp))
         (missing nil))
    (skip-unless (file-readable-p manual))
    (with-temp-buffer
      (insert-file-contents manual)
      (let ((text (buffer-string)))
        (dolist (file (directory-files lisp t "\\`vellumory.*\\.el\\'"))
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (while (re-search-forward "^(defcustom \\([a-z0-9-]+\\)" nil t)
              (unless (string-match-p (concat (regexp-quote (match-string 1)) "\\_>") text)
                (push (match-string 1) missing)))))))
    (should-not missing)))

(ert-deftest vellumory-autoloads-are-current ()
  "The generated autoloads are current: they autoload what fresh ones would.
Names, not forms: each Emacs version writes them a little differently."
  ;; Library names are relative to the output file, so generate beside copies.
  (let* ((lisp (file-name-directory (locate-library "vellumory")))
         (copy (make-temp-file "vellumory-autoloads-" t))
         (fresh (expand-file-name "vellumory-autoloads.el" copy)))
    (dolist (file (directory-files lisp t "\\`vellumory.*\\.el\\'"))
      (unless (string-suffix-p "-autoloads.el" file)
        (copy-file file (expand-file-name (file-name-nondirectory file) copy))))
    (unwind-protect
        (cl-flet ((forms (file)
                    (with-temp-buffer
                      (insert-file-contents file)
                      (goto-char (point-min))
                      (let (forms)
                        (condition-case nil (while t (push (read (current-buffer)) forms))
                          (end-of-file (nreverse forms)))))))
          (let ((inhibit-message t))
            (loaddefs-generate copy fresh (list "vellumory-autoloads.el")))
          (cl-flet ((names (file)
                      (sort (delq nil (mapcar (lambda (form)
                                                (and (memq (car-safe form) '(autoload custom-autoload defvar))
                                                     (format "%S %S" (car form) (cadr form))))
                                              (forms file)))
                            #'string<)))
            (should (equal (names (expand-file-name "vellumory-autoloads.el" lisp)) (names fresh)))))
      (delete-directory copy t))))

(ert-deftest vellumory-install-does-not-load-the-reader ()
  (let ((default-directory (file-name-directory (locate-library "vellumory"))))
    (should (zerop (call-process
                    (expand-file-name invocation-name invocation-directory) nil nil nil
                    "--batch" "-Q" "-L" "." "-l" "vellumory-autoloads"
                    "--eval" "(progn (vellumory-install) (when (featurep 'vellumory) (kill-emacs 3)) (unless (eq (alist-get \"x.pdf\" auto-mode-alist nil nil (lambda (r f) (string-match-p r f))) 'vellumory-mode) (kill-emacs 4)) (dolist (f '(vellumory-mode vellumory-open vellumory-converted-mode vellumory-virtual-mode vellumory-follow-mode)) (unless (fboundp f) (kill-emacs 6))))")))
    ;; Without the generated autoloads too, as a configuration loading the file
    ;; does (the review's did, and found `vellumory-converted-extensions' void).
    (should (zerop (call-process
                    (expand-file-name invocation-name invocation-directory) nil nil nil
                    "--batch" "-Q" "-L" "." "-l" "vellumory-install"
                    "--eval" "(progn (vellumory-install) (when (featurep 'vellumory) (kill-emacs 3)) (when (and (executable-find \"dvipdfmx\") (not (eq (assoc-default \"x.dvi\" auto-mode-alist (function string-match-p)) 'vellumory-converted-mode))) (kill-emacs 5)))")))))

(ert-deftest vellumory-details-parsing-and-real-report ()
  (should (equal (vellumory--pdf-date "D:20080929101841-07'00'") "2008-09-29 10:18:41 −07:00"))
  (should (equal (vellumory--pdf-date "D:20080918111951Z") "2008-09-18 11:19:51 UTC"))
  (should (equal (vellumory--pdf-date "D:2024") "2024-01-01 00:00:00"))
  (let ((xmp "<rdf:Description pdfaid:part=\"2\" pdfaid:conformance=\"B\"/><pdfuaid:part>1</pdfuaid:part>"))
    (should (equal (vellumory--standards `((xmp . ,xmp))) '("PDF/A-2b" "PDF/UA-1"))))
  (should-not (vellumory--standards '((xmp))))
  (let ((vellumory-program (getenv "VELLUMORY_TEST_PROGRAM")))
    (skip-unless vellumory-program)
    (with-temp-buffer
      (unwind-protect
          (progn
            (vellumory--start)
            (vellumory-test--request "open" `((path . ,(getenv "VELLUMORY_TEST_PDF"))))
            (let ((info (alist-get 'result (vellumory-test--request "info" nil)))
                  (page (alist-get 'result (vellumory-test--request "page-info" '((page . 1))))))
              (should (equal (alist-get 'format info) "PDF 1.7"))
              (should (= (alist-get 'pages info) 3))
              (should (= (alist-get 'links info) 2))
              (should (= (alist-get 'rotate page) 90))
              (should (equal (alist-get 'media_box page) [0 0 612 792]))
              (let ((source (current-buffer)))
                (with-temp-buffer
                  (vellumory--info-render source info page)
                  (should (string-match-p "PDF 1.7 · 3 pages" (buffer-string)))
                  (should (string-match-p "not embedded: Helvetica" (buffer-string)))
                  (should (string-match-p "no (inaccessible to screen readers)" (buffer-string)))
                  (should (string-match-p "MediaBox +\\[0 0 612 792\\] +215.9 × 279.4 mm" (buffer-string)))))))
        (when (process-live-p vellumory--process) (delete-process vellumory--process))))))

(ert-deftest vellumory-validation-with-rules-of-ones-own ()
  "A profile file and a policy reach the worker, and the report shows the policy."
  (let ((vellumory-validation-own-profiles '(("House" . "/tmp/house.xml"))) calls)
    (cl-letf (((symbol-function 'vellumory--choose) (lambda (_ choices) (should (assoc "PDF/A-2b" choices)) "House")))
      (should (equal (vellumory--read-validation-profile) "/tmp/house.xml")))
    (cl-letf (((symbol-function 'vellumory--choose) (lambda (&rest _) "PDF/A-2b")))
      (should (equal (vellumory--read-validation-profile) "2b")))
    (cl-letf (((symbol-function 'vellumory--choose) (lambda (&rest _) "profile file…"))
              ((symbol-function 'read-file-name) (lambda (&rest _) "/tmp/other.xml")))
      (should (equal (vellumory--read-validation-profile) "/tmp/other.xml")))
    (should-error (vellumory--validation-arguments "2b" "/ssh:host:/house.sch") :type 'user-error)
    (cl-letf (((symbol-function 'vellumory--cli) (lambda (args &rest _) (push args calls)))
              ((symbol-function 'display-buffer) #'ignore))
      (unwind-protect
          (with-temp-buffer
            (setq-local vellumory--source-file "/tmp/doc.pdf")
            (let ((validated (lambda () (seq-find (lambda (c) (equal (car c) "validate")) calls)))
                  (vellumory-validation-policy "/tmp/house.sch"))
              (vellumory-validate "2b")
              (should (equal (funcall validated) '("validate" "--flavour" "2b" "--policy" "/tmp/house.sch" "/tmp/doc.pdf")))
              (with-current-buffer "*Validation: doc.pdf*"
                (vellumory-validation-check-policy nil)
                (should (equal (funcall validated) '("validate" "--flavour" "2b" "/tmp/doc.pdf")))
                ;; Again is as this report was: still without the policy.
                (setq calls nil)
                (vellumory-validation-again)
                (should (equal (funcall validated) '("validate" "--flavour" "2b" "/tmp/doc.pdf")))
                (vellumory-validation-check-policy "/tmp/b.sch")
                (should (member "/tmp/b.sch" (funcall validated))))
              (vellumory-validate "/tmp/house.xml" 'none)
              (should (equal (funcall validated) '("validate" "--profile" "/tmp/house.xml" "/tmp/doc.pdf")))))
        (when (get-buffer "*Validation: doc.pdf*") (kill-buffer "*Validation: doc.pdf*"))))
    (let ((said (lambda (policy) (with-temp-buffer (vellumory--policy-insert policy) (buffer-string)))))
      (should (equal (funcall said nil) ""))
      (should (equal (funcall said '((file . "/x/h.sch") (failed . 2) (passed . 1)
                                     (checks . [((status . "failed") (message . "Needs a title."))
                                                ((status . "failed") (message . "Needs a title."))
                                                ((status . "passed") (message . "Fine."))])))
                     "Policy h.sch  2 failed, 1 passed\n✗ Needs a title.  ×2\n\n"))
      (should (string-match-p "h.sch  met, 1 passed" (funcall said '((file . "/x/h.sch") (failed . 0) (passed . 1)
                                                                     (checks . [])))))
      (should (string-match-p "nothing was checked" (funcall said '((file . "/x/h.sch") (failed . 0) (passed . 0)
                                                                    (checks . [])))))
      (should (string-match-p "did not check" (funcall said '((file . "/x/h.sch") (error . "veraPDF did not check"))))))))

(ert-deftest vellumory-validation-of-every-claimed-standard ()
  "A document that meets one of its standards and not the other is not compliant."
  (let ((report '((compliant) (profile . "PDF/A-4f, PDF/UA-2") (failed_rules . 1) (failed_checks . 1)
                  (passed_rules . 11) (passed_checks . 98)
                  (profiles . [((profile . "PDF/A-4f") (compliant . t) (failed_rules . 0) (failed_checks . 0)
                                (passed_rules . 5) (passed_checks . 50))
                               ((profile . "PDF/UA-2") (compliant) (failed_rules . 1) (failed_checks . 1)
                                (passed_rules . 6) (passed_checks . 48))])
                  (rules . [((profile . "PDF/UA-2") (specification . "ISO 14289-2:2024") (clause . "8.4.4")
                             (test_number . 1) (description . "A language") (failed_checks . 1) (checks . []))]))))
    (with-temp-buffer
      (vellumory-validation-mode)
      (vellumory--validation-render report)
      (let ((text (buffer-string)))
        (should (string-match-p "\\`2 standards claimed  1 of them NOT MET\n✓ PDF/A-4f\n" text))
        (should (string-match-p "^✗ PDF/UA-2\n  1 rules failed" text))
        (should (string-match-p "^PDF/UA-2\n\n✗ ISO 14289-2:2024 §8.4.4-1" text))
        (should-not (string-match-p "claims no standard" text))))
    (should (equal (substring-no-properties (vellumory-batch--profiles report)) "2 standards claimed"))
    (with-temp-buffer
      (vellumory-validation-mode)
      (vellumory--validation-render '((assumed . t) (compliant) (profile . "PDF/A-1b validation profile")
                                      (stopped_after . 1) (rules . [])))
      (should (string-match-p "claims no standard; it was checked against PDF/A-1b\\.\n" (buffer-string)))
      (should (string-match-p "veraPDF stopped after 1 failed check (" (buffer-string)))
      (should-not (string-match-p "A copy without the encryption" (buffer-string))))
    (with-temp-buffer
      (vellumory-validation-mode)
      (vellumory--validation-render '((decrypted . t) (compliant) (profile . "PDF/A-2b") (rules . [])))
      (should (string-match-p "A copy without the encryption was checked" (buffer-string))))
    ;; With the rules kept (veraPDF --passed): after the failed ones, and
    ;; not among those that n and p walk.
    (let ((every '((compliant) (profile . "PDF/A-2b") (failed_rules . 1) (failed_checks . 1)
                   (passed_rules . 1) (passed_checks . 3)
                   (rules . [((specification . "ISO 19005-2:2011") (clause . "6.1.2") (test_number . 1)
                              (status . "passed") (description . "The header") (failed_checks . 0) (checks . []))
                             ((specification . "ISO 19005-2:2011") (clause . "6.1.3") (test_number . 1)
                              (status . "failed") (description . "The ID") (failed_checks . 1) (checks . []))]))))
      (with-temp-buffer
        (vellumory-validation-mode)
        (vellumory--validation-render every)
        (should (string-match-p "^✗ ISO 19005-2:2011 §6.1.3-1" (buffer-string)))
        (should-not (string-match-p "6\\.1\\.2\\|Rules kept" (buffer-string))))
      (with-temp-buffer
        (vellumory-validation-mode)
        (setq vellumory--validation-passed t)
        (vellumory--validation-render every)
        (should (string-match-p "✗ ISO 19005-2:2011 §6.1.3-1  1×\n  The ID\n\nRules kept (1)\n\n✓ ISO 19005-2:2011 §6.1.2-1\n  The header\n"
                                (buffer-string)))
        (goto-char (point-min))
        (let ((rules 0) match)
          (while (setq match (text-property-search-forward 'vellumory-rule)) (setq rules (1+ rules)))
          (should (= rules 1)))))
    (should (eq (keymap-lookup vellumory-validation-mode-map "a") #'vellumory-validation-toggle-passed))
    ;; veraPDF's log, when asked for: each message once, with how often.
    (let ((logged '((compliant) (profile . "PDF/A-2b") (rules . [])
                    (logs . [((level . "FINE") (message . "End of stream doesn't contain EOL marker")
                              (occurrences . 3))]))))
      (with-temp-buffer
        (vellumory-validation-mode)
        (vellumory--validation-render logged)
        (should-not (string-match-p "veraPDF's log" (buffer-string)))
        (setq vellumory--validation-logs t)
        (let ((inhibit-read-only t)) (erase-buffer))
        (vellumory--validation-render logged)
        (should (string-match-p "^veraPDF's log (1)\n\nfine    End of stream doesn't contain EOL marker  ×3\n"
                                (buffer-string)))
        (let ((inhibit-read-only t)) (erase-buffer))
        (vellumory--validation-render '((compliant . t) (profile . "PDF/A-2b") (rules . []) (logs . [])))
        (should (string-match-p "^veraPDF's log (0)\n\nIts parser noted nothing of the file\\.\n" (buffer-string)))))
    (should (eq (keymap-lookup vellumory-validation-mode-map "l") #'vellumory-validation-toggle-logs))
    ;; What is asked of veraPDF beyond the flavour: only what differs from its own.
    (let ((vellumory-validation-default-flavour "1b") (vellumory-validation-max-failures nil))
      (should (equal (vellumory--validation-arguments "0" nil) '("--flavour" "0")))
      (setq vellumory-validation-default-flavour "2b" vellumory-validation-max-failures 1)
      (should (equal (vellumory--validation-arguments "0" nil)
                     '("--flavour" "0" "--default-flavour" "2b" "--max-failures" "1")))
      (should (equal (vellumory--validation-arguments "ua1" nil) '("--flavour" "ua1" "--max-failures" "1"))))))

(ert-deftest vellumory-metadata-repaired-by-verapdf ()
  "veraPDF's metadata fixer is an edit: it removes a claim that is not true,
says what it did, is undone, and leaves nothing of its working copy."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (fixture (getenv "VELLUMORY_PDFA4_FIXTURE"))
         (directory (make-temp-file "vellumory-repair-" t))
         (file (expand-file-name "doc.pdf" directory)) (temporary (expand-file-name "tmp" directory))
         (run (lambda (&rest arguments)
                (with-temp-buffer
                  (let ((code (apply #'call-process program nil t nil arguments)))
                    (goto-char (point-min))
                    (cons code (ignore-errors (json-parse-buffer :object-type 'alist))))))))
    (skip-unless (and program fixture (executable-find "verapdf") (executable-find "qpdf")))
    (unwind-protect
        (let ((process-environment
               (append (list (concat "TMPDIR=" temporary)
                             (concat "VELLUMORY_STORE=" (expand-file-name "store" directory)))
                       process-environment))
              (bytes (lambda () (with-temp-buffer (set-buffer-multibyte nil)
                                                  (insert-file-contents-literally file) (buffer-string)))))
          (make-directory temporary)
          ;; PDF/A-4 is PDF 2.0: with a header that says 1.4 its claim is false.
          (should (zerop (call-process "qpdf" nil nil nil "--force-version=1.4"
                                       (expand-file-name "doc.pdf" fixture) file)))
          (let ((before (funcall bytes)))
            (pcase-let ((`(,code . ,result)
                         (funcall run "edit" file (json-serialize '((op . "fix-metadata") (flavour . "4f"))))))
              (should (zerop code))
              (should (eq (alist-get 'changed result) t))
              (should (string-prefix-p "repair metadata with veraPDF (as 4f): Identification schema removed"
                                       (alist-get 'label (alist-get 'node result)))))
            (should-not (equal (funcall bytes) before))
            ;; It claims PDF/UA-2 and WTPDF still: the fixer wants one of them named.
            (with-temp-buffer
              (should-not (zerop (call-process program nil t nil "edit" file
                                               (json-serialize '((op . "fix-metadata"))))))
              (should (string-search "The document claims several standards (PDF/UA-2" (buffer-string))))
            (should (zerop (car (funcall run "undo" file))))
            (should (equal (funcall bytes) before))
            (should-not (directory-files temporary nil directory-files-no-dot-files-regexp))
            (should (equal (vellumory--run-label '("edit" "f" "-") "{\"op\":\"fix-metadata\"}")
                           "Repairing metadata"))))
      (delete-directory directory t))))

(ert-deftest vellumory-validation-where-verapdf-refuses-the-password ()
  "veraPDF cannot read some AES-256 documents with the right password.
The worker then validates a copy without the encryption and says so; a wrong
password is still veraPDF's error, and nothing of the copy stays."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (verapdf (executable-find "verapdf"))
         (directory (make-temp-file "vellumory-refused-" t))
         (file (expand-file-name "doc.pdf" directory)) (stub (expand-file-name "bin/verapdf" directory))
         (temporary (expand-file-name "tmp" directory))
         (run (lambda (password &rest arguments)
                (with-temp-buffer
                  (insert password)
                  ;; What it says of a failure is on standard error.
                  (let ((code (apply #'call-process-region (point-min) (point-max) program t t nil arguments)))
                    (goto-char (point-min))
                    (cons code (ignore-errors (json-parse-buffer :object-type 'alist))))))))
    (skip-unless (and program source verapdf (executable-find "qpdf")))
    (unwind-protect
        (progn
          (make-directory (file-name-directory stub)) (make-directory temporary)
          ;; A veraPDF that refuses every password, and is itself otherwise.
          (with-temp-file stub
            (insert "#!/bin/sh\nfor a in \"$@\"; do case \"$a\" in @*) exit 8;; esac; done\nexec "
                    (shell-quote-argument verapdf) " \"$@\"\n"))
          (set-file-modes stub #o755)
          (copy-file source file)
          (let ((process-environment
                 (append (list (concat "PATH=" (file-name-directory stub) path-separator (getenv "PATH"))
                               (concat "TMPDIR=" temporary)
                               (concat "VELLUMORY_STORE=" (expand-file-name "store" directory)))
                         process-environment)))
            (should (zerop (car (funcall run (json-serialize '((op . "encrypt") (user . "s3 \"cret") (owner . "own")
                                                               (print . "full") (modify . "all") (extract . t)))
                                         "edit" file "-"))))
            (pcase-let ((`(,code . ,report) (funcall run "s3 \"cret" "validate" "--password-stdin" "--flavour" "2b" file)))
              (should (zerop code))
              (should (eq (alist-get 'decrypted report) t))
              (should (stringp (alist-get 'profile report)))
              (should (vectorp (alist-get 'rules report))))
            (pcase-let ((`(,code . ,report) (funcall run "s3 \"cret" "features" "--password-stdin" file)))
              (should (zerop code))
              (should (vectorp (alist-get 'features report))))
            (pcase-let ((`(,code . ,report) (funcall run "wrong" "validate" "--password-stdin" "--flavour" "2b" file)))
              (should-not (zerop code))
              (should (string-match-p "veraPDF: encrypted" (alist-get 'error report))))
            (should-not (directory-files temporary nil directory-files-no-dot-files-regexp))))
      (delete-directory directory t))))

(ert-deftest vellumory-jump-waits-for-its-page-under-wayland-only ()
  "A jump waits for sharp tiles on a Wayland display, within its budget, not elsewhere."
  (with-temp-buffer
    (let ((vellumory-jump-wait 0.05) (wayland t) (due 3) (waits 0))
      (setq-local vellumory--process (start-process "vellumory-test-sleep" nil "sleep" "30")
                  vellumory--visible '(tile))
      (set-process-query-on-exit-flag vellumory--process nil)
      (unwind-protect
          (cl-letf (((symbol-function 'vellumory--wayland-p) (lambda () wayland))
                    ((symbol-function 'vellumory--needs-sharp) (lambda (_) (> due 0)))
                    ((symbol-function 'input-pending-p) #'ignore)
                    ((symbol-function 'accept-process-output)
                     (lambda (&rest _) (cl-incf waits) (cl-decf due))))
            ;; Until the tiles are sharp.
            (vellumory--await-sharp)
            (should (= waits 3))
            ;; Not under X.
            (setq wayland nil due 3 waits 0)
            (vellumory--await-sharp)
            (should (= waits 0))
            ;; Not when switched off.
            (setq wayland t)
            (let ((vellumory-jump-wait nil)) (vellumory--await-sharp))
            (should (= waits 0))
            ;; No longer than the wait, whatever comes.
            (cl-letf (((symbol-function 'accept-process-output)
                       (lambda (&rest _) (cl-incf waits) (sleep-for 0.02))))
              (setq due 1000)
              (vellumory--await-sharp)
              (should (<= 1 waits 4))))
        (delete-process vellumory--process)))))

(ert-deftest vellumory-reading-record-waits-for-the-pages ()
  "Input at rest while a document opens does not bring in the reading record.
The next refresh at rest does, once, when the pages are known; after that
only input that comes to rest does."
  (with-temp-buffer
    (let ((looks 0) (buffer (current-buffer)) (vellumory--pages nil))
      (cl-letf (((symbol-function 'vellumory--refresh) #'ignore)
                ((symbol-function 'vellumory--save-position-rested) #'ignore)
                ((symbol-function 'vellumory--tick-again) #'ignore)
                ((symbol-function 'vellumory-reading-look) (lambda () (cl-incf looks))))
        (vellumory--rested buffer)
        (vellumory--tick buffer)
        (should (= looks 0))
        (setq vellumory--pages [t])
        (vellumory--tick buffer)
        (should (= looks 1))
        (vellumory--tick buffer)
        (should (= looks 1))
        (vellumory--rested buffer)
        (should (= looks 2))
        ;; Its pages unknown again, as it is read anew: the time still counts.
        (setq vellumory--pages nil)
        (vellumory--rested buffer)
        (should (= looks 3))))))

(ert-deftest vellumory-refresh-only-while-emacs-rests ()
  "The repeated refresh is an idle timer past the rest so far, or none.
It comes after a second at first, then ever later, up to half a minute."
  (with-temp-buffer
    (let ((idle 0.2))
      (cl-letf (((symbol-function 'current-idle-time) (lambda () (and idle (seconds-to-time idle)))))
        (unwind-protect
            (progn
              (vellumory--tick-again (current-buffer))
              (should (timer--idle-delay vellumory--timer))
              (should (< (abs (- (float-time (timer--time vellumory--timer)) 1.2)) 0.01))
              (let ((first vellumory--timer))
                (setq idle 1.2)
                (vellumory--tick-again (current-buffer))
                (should-not (memq first timer-idle-list))
                (should (< (abs (- (float-time (timer--time vellumory--timer)) 2.4)) 0.01)))
              (setq idle 100)
              (vellumory--tick-again (current-buffer))
              (should (< (abs (- (float-time (timer--time vellumory--timer)) 130)) 0.01))
              ;; Not at rest, as when a command opens a document: nothing by the clock.
              (setq idle nil)
              (vellumory--tick-again (current-buffer))
              (should-not vellumory--timer))
          (when (timerp vellumory--timer) (cancel-timer vellumory--timer)))))))

(ert-deftest vellumory-released-images-freed-at-rest ()
  "Released images are freed once reading rested, and waited for no longer than that."
  (let ((vellumory--flush-timer nil) (freed 0) (vellumory--gc-activity (float-time)))
    (cl-letf (((symbol-function 'vellumory--free-released) (lambda () (cl-incf freed)))
              ((symbol-function 'vellumory--animating-p) #'ignore)
              ((symbol-function 'input-pending-p) #'ignore))
      (unwind-protect
          (progn
            ;; A view that moved a moment ago: look again when its rest ends.
            (vellumory--flush-released)
            (should (= freed 0))
            (should (timerp vellumory--flush-timer))
            (should-not (timer--idle-delay vellumory--flush-timer))
            (should (<= (- (float-time (timer--time vellumory--flush-timer)) (float-time)) 0.5))
            (cancel-timer vellumory--flush-timer)
            (setq vellumory--gc-activity (- (float-time) 1))
            (vellumory--flush-released)
            (should (= freed 1))
            (should-not vellumory--flush-timer))
        (when (timerp vellumory--flush-timer) (cancel-timer vellumory--flush-timer))))))

(ert-deftest vellumory-position-saved-at-rest-and-once ()
  "The position is saved once Emacs rested two seconds, and only when it changed."
  (with-temp-buffer
    (setq-local vellumory--file "/doc.pdf" vellumory--pages [t])
    (let ((idle 3) (position '((page . 1) (y . 0))) (saved 0))
      (cl-letf (((symbol-function 'current-idle-time) (lambda () (and idle (seconds-to-time idle))))
                ((symbol-function 'vellumory--reading-position) (lambda (&rest _) position))
                ((symbol-function 'vellumory--theme-state) (lambda () nil))
                ((symbol-function 'vellumory--view-state) (lambda () nil))
                ((symbol-function 'vellumory--save-position)
                 ;; Without waiting for the disk: a key may come meanwhile.
                 (lambda (&optional quick) (should quick) (cl-incf saved))))
        (vellumory--save-position-rested)
        (vellumory--save-position-rested)
        (should (= saved 1))
        (setq position '((page . 2) (y . 40)) idle 1)
        (vellumory--save-position-rested)
        (should (= saved 1))
        (setq idle nil)
        (vellumory--save-position-rested)
        (should (= saved 1))
        (setq idle 2)
        (vellumory--save-position-rested)
        (should (= saved 2))))))

(ert-deftest vellumory-position-saved-quickly-leaves-the-content-s ()
  "A quick save replaces the file's own state only, and never renames over it."
  (let ((vellumory-state-directory (make-temp-file "vellumory-state-" t))
        (position '((page . 1) (y . 0) (zoom . 1.0))) (rename (symbol-function 'rename-file)) over)
    (unwind-protect
        (with-temp-buffer
          (setq-local vellumory--file "/doc.pdf" vellumory--pages [t] vellumory--hash "abc")
          (cl-letf (((symbol-function 'vellumory--reading-position) (lambda (&rest _) position))
                    ((symbol-function 'vellumory--theme-state) #'ignore)
                    ((symbol-function 'vellumory--view-state) #'ignore)
                    ((symbol-function 'rename-file)
                     (lambda (from to &optional ok) (push (file-exists-p to) over) (funcall rename from to ok))))
            (vellumory--save-position)
            (setq position '((page . 7) (y . 40) (zoom . 1.0)) over nil)
            (vellumory--save-position t)
            (should (equal over '(nil)))
            (should (= (file-modes (vellumory--state-file)) #o600))
            (should (= (length (directory-files vellumory-state-directory nil "[^.]")) 2))
            (should (= (alist-get 'page (vellumory--load-position)) 7))
            ;; The file's own state lost: the content's, as last saved in full.
            (write-region "" nil (vellumory--state-file) nil 'quiet)
            (should (= (alist-get 'page (vellumory--load-position)) 1))
            (vellumory--save-position)
            (delete-file (vellumory--state-file))
            (should (= (alist-get 'page (vellumory--load-position)) 7))))
      (delete-directory vellumory-state-directory t))))

(ert-deftest vellumory-cursor-does-not-blink-over-a-page ()
  "Blinking rests while the selected window shows a document, and only then."
  (let ((blink-cursor-mode t) calls)
    (cl-letf (((symbol-function 'blink-cursor-suspend) (lambda () (push 'suspend calls)))
              ((symbol-function 'blink-cursor-check) (lambda () (push 'check calls))))
      (save-window-excursion
        (with-temp-buffer
          (set-window-buffer (selected-window) (current-buffer))
          (vellumory--cursor-rests)
          (should (equal calls '(check)))
          (setq major-mode 'vellumory-mode)
          (setq-local cursor-type nil)
          (vellumory--cursor-rests)
          (should (equal calls '(suspend check)))
          ;; A cursor that is shown, as while text is selected by keys, blinks.
          (setq-local cursor-type 'bar)
          (vellumory--cursor-rests)
          (should (equal calls '(check suspend check)))
          (let ((blink-cursor-mode nil))
            (vellumory--cursor-rests)
            (should (= (length calls) 3))))))))

(ert-deftest vellumory-preview-only-where-it-pays ()
  "At rest a page that renders quickly is shown sharp, not as a preview first."
  (let ((vellumory-immediate-budget 14) (moving nil) (cost 5.0))
    (cl-letf (((symbol-function 'vellumory--moving-p) (lambda () moving))
              ((symbol-function 'vellumory--expected-raster-ms) (lambda (_tile) cost)))
      (should-not (vellumory--preview-worth-p 'tile))
      (setq cost 40.0)
      (should (vellumory--preview-worth-p 'tile))
      (setq cost 5.0 moving t)
      (should (vellumory--preview-worth-p 'tile)))))

(ert-deftest vellumory-validation-report-and-next-error ()
  (let ((report '((compliant) (profile . "PDF/A-2b validation profile") (failed_rules . 2) (failed_checks . 3)
                  (passed_rules . 10) (passed_checks . 99)
                  (rules . [((specification . "ISO 19005-2:2011") (clause . "6.1.3") (test_number . 1)
                             (description . "The file trailer dictionary shall contain the ID keyword")
                             (failed_checks . 1)
                             (checks . [((context . "root") (message . "Missing ID") (page))]))
                            ((specification . "ISO 19005-2:2011") (clause . "6.2.11.4.1") (test_number . 1)
                             (description . "Fonts shall be embedded") (failed_checks . 2)
                             (checks . [((message . "Helvetica not embedded") (page . 0))
                                        ((message . "Helvetica not embedded") (page . 2))]))])))
        (source (generate-new-buffer " *source*")) visited)
    (unwind-protect
        (with-temp-buffer
          (vellumory-validation-mode)
          (setq vellumory--validation-source source)
          (vellumory--validation-render report)
          (should (string-match-p "NOT COMPLIANT" (buffer-string)))
          (should (string-match-p "ISO 19005-2:2011 §6.1.3-1  1×" (buffer-string)))
          (should (string-match-p "page 3 · Helvetica not embedded" (buffer-string)))
          (cl-letf (((symbol-function 'vellumory-goto-page) (lambda (p) (setq visited p)))
                    ((symbol-function 'pop-to-buffer) #'ignore))
            ;; next-error skips checks without pages and visits each page once.
            (funcall next-error-function 1 t)
            (should (= visited 1))
            (funcall next-error-function 1)
            (should (= visited 3))
            (should-error (funcall next-error-function 1) :type 'user-error)
            ;; previous-error goes back to the check before the last one.
            (funcall next-error-function -1)
            (should (= visited 1))))
      (kill-buffer source))))

(ert-deftest vellumory-features-tree-uses-and-references ()
  "The list of a document's objects opens level by level; an object knows its
pages, also through another object, and what a page names leads to it."
  (require 'vellumory-features)
  (should (equal (mapcar #'vellumory-features--words
                         '("iccProfile" "imageXobject" "lowLevelInfo" "exGSt" "documentId" "dc:title"
                           "informationDict" "propertiesDicts"))
                 '("ICC profile" "image XObject" "low level info" "graphics state" "document ID" "dc:title"
                   "information dictionary" "properties dictionaries")))
  (cl-labels ((node (name &optional attributes text &rest children)
                `((name . ,name) ,@(and attributes `((attributes . ,attributes))) ,@(and text `((text . ,text)))
                  ,@(and children `((children . ,(vconcat children))))))
              (names (id) (node "font" `((id . ,id))))
              (line () (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
              (lines () (split-string (buffer-string) "\n" t)))
    (let ((report `((features . ,(vector (node "informationDict" nil nil (node "entry" '((key . "Title")) "A paper"))
                                         (node "pages" nil nil
                                               (node "page" '((orderNumber . "1")) nil
                                                     (node "resources" nil nil (names "f1")))
                                               (node "page" '((orderNumber . "2")) nil
                                                     (node "resources" nil nil (node "xobject" '((id . "x1")))))
                                               (node "page" '((orderNumber . "3"))))
                                         (node "documentResources" nil nil
                                               (node "fonts" nil nil
                                                     (node "font" '((id . "f1")) nil (node "type" nil "Type1")
                                                           (node "baseFont" nil "ABC+Times")))
                                               (node "xobjects" nil nil
                                                     (node "xobject" '((id . "x1")) nil
                                                           (node "resources" nil nil (names "f1") (names "gone")))))))))
          (source (generate-new-buffer " *source*")) visited)
      (unwind-protect
          (with-temp-buffer
            (vellumory-features-mode)
            (setq vellumory-features--source source)
            (vellumory-features--render report)
            (should (equal (lines) '("▸ information dictionary  (1)" "▸ pages  (3)" "▸ fonts  (1)" "▸ XObjects  (1)")))
            (should (equal (vellumory-features--pages-using "f1") '(1 2)))
            (should (equal (vellumory-features--pages-using "x1") '(2)))
            ;; Open, close, and the same lines as before.
            (let ((closed (buffer-string)))
              (vellumory-features-toggle)
              (should (equal (nth 1 (lines)) "    entry  Title  A paper"))
              (vellumory-features-toggle)
              (should (equal (buffer-string) closed)))
            ;; From a page to its font, described elsewhere.
            (forward-line 1)
            (vellumory-features-toggle '(4))
            (should (re-search-forward "^ +font  ABC\\+Times  f1$" nil t))
            (vellumory-features-visit)
            (should (equal (line) "  ▾ font  ABC+Times  f1  (2)"))
            (forward-line 1)
            (should (equal (line) "      used on pages  1 2 "))
            (should (equal (substring-no-properties
                            (vellumory-features--label
                             (node "mediaBox" '((lly . "0.000") (llx . "-9.500") (urx . "612.000") (ury . "792.000")))))
                           "media box  -9.5 0 612 792"))
            (cl-letf (((symbol-function 'vellumory-goto-page) (lambda (p) (setq visited p)))
                      ((symbol-function 'pop-to-buffer) #'ignore))
              (forward-button 2)
              (vellumory-features-visit)
              (should (= visited 2))
              (goto-char (point-min))
              (re-search-forward "page 3")
              (vellumory-features-visit)
              (should (= visited 3)))
            (vellumory-features-up)
            (should (string-match-p "pages" (line)))
            ;; Objects with a name of their own come first.
            (should (equal (mapcar #'cdr (vellumory-features--choices)) '("f1" "x1")))
            ;; A click on the triangle, and on the name.
            (vellumory-features--render report)
            (cl-letf (((symbol-function 'mouse-set-point) #'ignore))
              (should (eq (get-text-property (point) 'keymap) vellumory-features--mouse-map))
              (vellumory-features-click nil)
              (should (equal (line) "▾ information dictionary  (1)"))
              (forward-char 3)
              (should (eq (get-text-property (point) 'keymap) vellumory-features--mouse-map))
              (vellumory-features-click nil)
              (should (equal (line) "▸ information dictionary  (1)")))
            ;; An object whose kind was not asked for.
            (vellumory-features-find "x1")
            (vellumory-features-toggle '(4))
            (re-search-forward "gone")
            (should-error (vellumory-features-visit) :type 'user-error))
        (kill-buffer source)))))

(ert-deftest vellumory-features-of-a-document ()
  "The worker's own report of a document's objects, of all kinds and of one;
without veraPDF the list says what is missing."
  (require 'vellumory-features)
  (require 'vellumory-doctor)
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (file (getenv "VELLUMORY_TEST_PDF")) (vellumory-program program)
         (buffer (format "*Objects: %s*" (file-name-nondirectory file)))
         (verapdf (alist-get 'verapdf (alist-get 'tools (vellumory-doctor--worker-hello program)))))
    (unwind-protect
        (if (and verapdf (or (file-executable-p verapdf) (executable-find verapdf)))
            (with-temp-buffer
              (setq-local vellumory--source-file file vellumory--password nil)
              (dolist (kinds '(nil ("page")))
                (vellumory-features kinds)
                (with-current-buffer buffer
                  (with-timeout (60 (ert-fail (buffer-string)))
                    (while (not vellumory-features--tree) (accept-process-output nil 0.05)))
                  (should (string-match-p "^▸ pages  (3)$" (buffer-string)))
                  (should (eq (null kinds) (and (string-match-p "low level info" (buffer-string)) t)))
                  (setq vellumory-features--tree nil))))
          (with-temp-buffer
            (setq-local vellumory--source-file file vellumory--password nil)
            (vellumory-features)
            (with-current-buffer buffer
              (with-timeout (20 (ert-fail (buffer-string)))
                (while (not (string-match-p "could not be listed: .*verapdf.*not found" (buffer-string)))
                  (accept-process-output nil 0.05))))))
      (when (get-buffer buffer) (kill-buffer buffer)))))

(ert-deftest vellumory-syntax-view-follow-imenu-and-commit ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-syntax-" t))
         (file (expand-file-name "doc.pdf" directory))
         (process-environment (append (list (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                            (concat "XDG_CACHE_HOME=" (expand-file-name "cache" directory)))
                                      process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program))
    (skip-unless (and program source))
    (copy-file source file)
    (unwind-protect
        (let ((reader (vellumory-open file t)) syntax)
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () (eq vellumory--navigation-state 'ready))))
            (should (equal (alist-get 'title (aref vellumory--outline 0)) "Reading"))
            (let ((pop-up-windows nil))
              (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (setq syntax b))))
                (vellumory-syntax)
                (should (vellumory-test--wait (lambda () syntax))))))
          (with-current-buffer syntax
            (should (derived-mode-p 'vellumory-syntax-mode))
            (should buffer-read-only)
            (should (assoc "Pages" (vellumory--syntax-imenu)))
            (should (cl-some (lambda (e) (equal (car e) "1 0 Catalog")) (vellumory--syntax-imenu)))
            ;; Follow the catalog's reference to its outline dictionary.
            (goto-char (point-min))
            (re-search-forward "/Outlines \\([0-9]+\\) 0 R")
            (let ((target (match-string 1)))
              (goto-char (match-beginning 1))
              (vellumory-syntax-follow)
              (should (looking-at (concat target " 0 obj"))))
            ;; Edit a title in the syntax and adopt it as a recorded state.
            (read-only-mode -1)
            (goto-char (point-min))
            (re-search-forward "/Title (Reading)")
            (replace-match "/Title (Reading glasses)" t t)
            (vellumory-syntax-commit))
          (with-current-buffer reader
            (should (vellumory-test--wait
                     (lambda () (and (eq vellumory--navigation-state 'ready)
                                     (equal (alist-get 'title (aref vellumory--outline 0)) "Reading glasses")))))
            (vellumory-undo)
            (should (vellumory-test--wait
                     (lambda () (and (eq vellumory--navigation-state 'ready)
                                     (equal (alist-get 'title (aref vellumory--outline 0)) "Reading"))))))
          (kill-buffer syntax)
          (kill-buffer reader))
      (delete-directory directory t))))

(ert-deftest vellumory-diff-words-pages-and-reader-highlights ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-diff-" t))
         (old (expand-file-name "old.pdf" directory))
         (new (expand-file-name "new.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program))
    (skip-unless (and program source))
    (copy-file source old)
    ;; Same-length replacement keeps every xref offset valid.
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally source)
      (goto-char (point-min))
      (search-forward "Line 3: text and shapes")
      (replace-match "Line 3: data and shapes" t t)
      (let ((coding-system-for-write 'no-conversion)) (write-region nil nil new)))
    (unwind-protect
        (let ((reader (vellumory-open new t)) report)
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (setq vellumory--current-page 1)
            (vellumory-delete-pages)
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 2))))
            (cl-letf (((symbol-function 'display-buffer) #'ignore))
              (vellumory-diff old))
            (setq report (get-buffer (format "*Diff: %s*" (file-name-nondirectory new))))
            (should (vellumory-test--wait (lambda () vellumory--diff-added)))
            ;; The single changed word is highlighted on the first page.
            (should (= (length (alist-get 0 vellumory--diff-added)) 1)))
          (with-current-buffer report
            (should (string-match-p "1 page changed, 0 added, 1 removed" (buffer-string)))
            (should (string-match-p "− text" (buffer-string)))
            (should (string-match-p "+ data" (buffer-string)))
            (should (string-match-p "pages +3 → 2" (buffer-string))))
          (kill-buffer report)
          (with-current-buffer reader (should-not vellumory--diff-added))
          (kill-buffer reader))
      (delete-directory directory t))))

(ert-deftest vellumory-org-links-store-follow-export ()
  (require 'vellumory-org)
  (should (equal (vellumory-org--parse "~/a.pdf::12::340.5") '("~/a.pdf" 11 340.5)))
  (should (equal (vellumory-org--parse "~/a.pdf") '("~/a.pdf" nil nil)))
  (should (equal (vellumory-org-export "/d/a.pdf::3" "See" 'html nil) "<a href=\"file:///d/a.pdf#page=3\">See</a>"))
  (should (equal (vellumory-org-export "/d/a.pdf::3" "See" 'latex nil) "\\href{file:///d/a.pdf\\#page=3}{See}"))
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (vellumory-program program)
         (vellumory-state-directory (make-temp-file "vellumory-org-state-" t)))
    (skip-unless (and program source))
    (let ((buffer (vellumory-open source t)))
      (with-current-buffer buffer
        (should (vellumory-test--wait (lambda () (eq vellumory--navigation-state 'ready))))
        (cl-letf (((symbol-function 'vellumory--reading-position)
                   (lambda (&rest _) '((page . 2) (y . 150.0) (zoom . 1.0)))))
          (let (org-store-link-plist)
            (vellumory-org-store)
            (should (string-suffix-p "::3::150.0" (plist-get org-store-link-plist :link)))
            ;; The nearest outline heading names the place.
            (should (equal (plist-get org-store-link-plist :description) "Geometry (p. Ch-2 (3))"))
            (setq vellumory--selection '((2 "a quoted   passage" [])))
            (vellumory-org-store)
            (should (equal (plist-get org-store-link-plist :description) "“a quoted passage”"))
            (setq vellumory--selection nil))))
      (let (restored)
        (cl-letf (((symbol-function 'vellumory--restore-position) (lambda (p &rest _) (setq restored p)))
                  ((symbol-function 'pop-to-buffer-same-window) #'ignore))
          (vellumory-org-follow (concat source "::2::64") nil)
          (should (equal restored '((page . 1) (y . 64))))
          (vellumory-org-follow-pdftools (concat source "::3++0.5") nil)
          (should (equal restored '((page . 2) (y . 0) (y-share . 0.5)))))
        ;; Page 3 is cropped to 568 × 748 points: half its height is 374.
        (with-current-buffer buffer
          (let (sought)
            (cl-letf (((symbol-function 'vellumory--seek) (lambda (offset &rest _) (setq sought offset))))
              (vellumory--restore-position restored)
              (should (= sought (vellumory--offset-of 2 374.0)))))))
      (kill-buffer buffer))
    (delete-directory vellumory-state-directory t)))

(ert-deftest vellumory-strips-ahead-are-decoded-after-the-awaited-ones ()
  "Decoding strips outside the window waits for those in it, then goes one by one."
  (with-temp-buffer
    (let ((tiles (vellumory-test--tiles 4)) decoded sent cancelled)
      (vellumory-test--with-worker sent cancelled
        (cl-letf (((symbol-function 'vellumory--decode) (lambda (tile) (push tile decoded)))
                  ((symbol-function 'run-with-timer) (lambda (&rest _) 'timer)))
          (setq vellumory--visible (list (nth 0 tiles)) vellumory--visible-and-near (seq-take tiles 3))
          (setf (vellumory--tile-job (nth 0 tiles)) 7)
          (dolist (tile (cdr tiles)) (vellumory--show-sharp tile "/run/a.ppm" nil))
          (should (eq vellumory--decode-timer 'timer))
          ;; The visible one is on its way.
          (vellumory--decode-next (current-buffer))
          (should-not decoded)
          (should (eq vellumory--decode-timer 'timer))
          (setf (vellumory--tile-job (nth 0 tiles)) nil)
          (vellumory--decode-next (current-buffer))
          (should (equal decoded (list (nth 1 tiles))))
          ;; Shown meanwhile: the redisplay has decoded it.  The last is not near.
          (push (nth 2 tiles) vellumory--visible)
          (vellumory--decode-next (current-buffer))
          (should (= (length decoded) 1))
          (should-not vellumory--to-decode)
          (should-not vellumory--decode-timer))))))

(ert-deftest vellumory-links-arriving-after-sharp-tiles-gain-maps ()
  (with-temp-buffer
    (let ((tiles (vellumory-test--tiles 1)) display sent cancelled)
      (vellumory-test--with-worker sent cancelled
        (setq vellumory--visible tiles vellumory--visible-and-near tiles vellumory--last-motion 0.0)
        (vellumory--pump)
        (vellumory-test--reply 1 '((result (path . "/run/a.ppm") (pixels . 1) (raster_ms . 1.0))))
        (setq display (get-text-property (vellumory--tile-position (car tiles)) 'display))
        (should (eq (car display) 'image))
        (should (equal (plist-get (cdr display) :map) (list vellumory--no-area)))
        ;; The page's links arrive later: the existing raster gains its map.
        (should-not (vellumory--ensure-links 0))
        (let ((request (cl-find "links" sent :key #'cadr :test #'equal)))
          (vellumory-test--reply (car request)
                                 '((result (links . [((x0 . 10) (y0 . 10) (x1 . 100) (y1 . 30) (uri . "https://e.org")
                                                      (external . t) (page) (x . 0) (y . 0))])))))
        (should (eq (nth 1 (car (plist-get (cdr display) :map))) 'vellumory-link))
        ;; In the very image shown: another would be decoded again.
        (should (eq display (get-text-property (vellumory--tile-position (car tiles)) 'display)))
        ;; Without any new raster request.
        (should (= 1 (cl-count "render" sent :key #'cadr :test #'equal)))))))

(defvar TeX-view-program-list)
(defvar TeX-view-program-selection)
(ert-deftest vellumory-sync-forward-backward-and-viewer ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (fixture (getenv "VELLUMORY_SYNCTEX_FIXTURE"))
         (vellumory-program program)
         (vellumory-state-directory (make-temp-file "vellumory-sync-state-" t))
         (vellumory-sync-flash-seconds 60))
    (skip-unless (and program fixture))
    (let* ((source (expand-file-name "doc.tex" fixture))
           (pdf (expand-file-name "doc.pdf" fixture))
           (tex (find-file-noselect source))
           reader)
      (unwind-protect
          (progn
            (with-current-buffer tex
              (goto-char (point-min)) (forward-line 6)  ; line 7, page two
              (cl-letf (((symbol-function 'display-buffer) #'ignore))
                (vellumory-sync-forward)))
            (should (vellumory-test--wait (lambda () (setq reader (find-buffer-visiting pdf)))))
            (with-current-buffer reader
              (should (vellumory-test--wait (lambda () (assq 1 vellumory--sync-flash))))
              (should-not (assq 0 vellumory--sync-flash))
              ;; The renderer draws the found line as the current match.
              (should (vellumory-test--wait (lambda () vellumory--pages)))
              (let ((overlay (vellumory--page-overlay 1)))
                (should (equal (alist-get 'kinds overlay) [1])))
              ;; Backward from the middle of that box lands on line 7.
              (let* ((quad (car (alist-get 1 vellumory--sync-flash)))
                     (x (/ (+ (aref quad 0) (aref quad 2)) 2)) (y (/ (+ (aref quad 1) (aref quad 5)) 2)))
                ;; As a click into the reader's window while the TeX buffer is
                ;; current: the location must be read in the reader.
                (set-window-buffer (selected-window) reader)
                (cl-letf (((symbol-function 'vellumory--event-location)
                           (lambda (_) (should (derived-mode-p 'vellumory-mode)) (list 1 x y))))
                  (with-current-buffer tex
                    (goto-char (point-min))
                    (vellumory-sync-backward `(C-mouse-1 (,(selected-window) 1 (10 . 10) 0))))
                  (should (vellumory-test--wait
                           (lambda () (with-current-buffer tex (= (line-number-at-pos) 7)))))))))
        (when reader (kill-buffer reader))
        (kill-buffer tex)
        (delete-directory vellumory-state-directory t))))
  ;; AUCTeX viewer selection: first, once, whatever ran before.
  (let ((TeX-view-program-list nil)
        (TeX-view-program-selection '((output-pdf "Evince") (output-dvi "xdvi"))))
    (vellumory-sync-select-viewer)
    (vellumory-sync-select-viewer)
    (should (equal TeX-view-program-selection
                   '((output-pdf "Vellumory") (output-pdf "Evince") (output-dvi "xdvi"))))
    (should (equal TeX-view-program-list '(("Vellumory" vellumory-sync-view))))
    (let ((vellumory-sync-tex-viewer nil) (TeX-view-program-selection nil))
      (vellumory-sync-select-viewer)
      (should-not TeX-view-program-selection))))

(ert-deftest vellumory-metadata-form-operation-and-round-trip ()
  (require 'vellumory-metadata)
  (should (equal (vellumory-metadata--iso-date "D:20261028054000+01'00'") "2026-10-28T05:40:00+01:00"))
  (should (equal (vellumory-metadata--iso-date "D:19800101000000+00'00'") "1980-01-01T00:00:00Z"))
  (should (equal (vellumory-metadata--iso-date "D:2026") "2026-01-01"))
  (let ((op (vellumory-metadata--operation '(("title" . "New") ("author" . "") ("display-title" . "yes")
                                             ("subject" . "Same"))
                                           '(("title" . "Old") ("author" . "A") ("display-title" . "no")
                                             ("subject" . "Same"))
                                           "2026-10-28T05:40:00+01:00")))
    (should (equal (alist-get 'set op) '((title . "New") (display-title . "true"))))
    (should (equal (alist-get 'remove op) ["author"]))
    (should (equal (alist-get 'date op) "2026-10-28T05:40:00+01:00")))
  (should-error (vellumory-metadata--operation '(("title" . "A")) '(("title" . "A")) "") :type 'user-error)
  (should-error (vellumory-metadata--operation '(("display-title" . "maybe")) '(("display-title" . "no")) "")
                :type 'user-error)
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-metadata-" t))
         (file (expand-file-name "doc.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program))
    (skip-unless (and program source))
    (copy-file source file)
    (unwind-protect
        (let ((reader (vellumory-open file t)) form)
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            ;; The form appears when the report arrives.
            (vellumory-edit-metadata)
            (should (vellumory-test--wait
                     (lambda () (setq form (get-buffer "*Metadata: doc.pdf*"))
                       (and form (buffer-local-value 'vellumory-metadata--original form))))))
          (with-current-buffer form
            (should (derived-mode-p 'vellumory-metadata-mode))
            (should (equal (alist-get "language" (vellumory-metadata--values) nil nil #'equal) ""))
            ;; Labels are read-only; values are typed after them.
            (goto-char (point-min))
            (let ((label (text-property-search-forward 'vellumory-metadata-field "title" #'equal)))
              (save-excursion
                (goto-char (1+ (prop-match-beginning label)))
                (should-error (insert "x") :type 'text-read-only)))
            ;; Right after the label is where the value is typed.
            (insert "Field guide")
            (text-property-search-forward 'vellumory-metadata-field "language" #'equal)
            (end-of-line) (insert "en-GB")
            (text-property-search-forward 'vellumory-metadata-field "display-title" #'equal)
            (delete-region (point) (line-end-position)) (insert "yes")
            (cl-letf (((symbol-function 'quit-window) #'ignore))
              (vellumory-metadata-commit)))
          (let (info)
            (should (vellumory-test--wait
                     (lambda ()
                       (with-current-buffer reader
                         (vellumory--rpc "info" nil (lambda (reply) (setq info (alist-get 'result reply)))))
                       (accept-process-output nil 0.2)
                       (equal (alist-get 'title info) "Field guide"))
                     20))
            (should (equal (alist-get 'language info) "en-GB"))
            (should (eq (alist-get 'display_title info) t))
            (should (string-match-p "<rdf:li xml:lang=\"x-default\">Field guide</rdf:li>" (alist-get 'xmp info))))
          (kill-buffer form)
          (kill-buffer reader))
      (delete-directory directory t))))

(defun vellumory-test--embedded-source-p (info name)
  "Whether INFO lists NAME as the document's associated Org source."
  (seq-some (lambda (attachment)
              (and (equal (alist-get 'key attachment) name)
                   (equal (alist-get 'relationship attachment) "Source")
                   (equal (alist-get 'mimetype attachment) "text/x-org")
                   (eq (alist-get 'associated attachment) t)))
            (alist-get 'attachments info)))

(ert-deftest vellumory-org-export-accessible-archival-pdf ()
  (require 'vellumory-org)
  (should (equal (vellumory-org--flavour "ua-2") "ua2"))
  (should (equal (vellumory-org--flavour "a-4f") "4f"))
  (should (equal (vellumory-org--document-metadata "de")
                 "\\DocumentMetadata{lang=de, pdfstandard=ua-2, pdfstandard=a-4f, tagging=on}"))
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM"))
         (directory (make-temp-file "vellumory-export-" t))
         (org (expand-file-name "doc.org" directory))
         ;; LuaLaTeX writes its font database here, and the embedding edit its snapshots.
         (process-environment (append (list (concat "TEXMFVAR=" (expand-file-name "texmf-var" directory))
                                            (concat "VELLUMORY_STORE=" (expand-file-name "store" directory)))
                                      process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program)
         pdf)
    ;; Exporting needs Org 9.7 (Emacs 30); the export refuses older ones.
    (skip-unless (version<= "9.7" (org-version)))
    (skip-unless (and program (executable-find "lualatex") (executable-find "kpsewhich")
                      (car (process-lines-ignore-status "kpsewhich" "pdfmanagement-testphase.sty"))))
    (with-temp-file org
      (insert "#+TITLE: Vellumory export test\n#+AUTHOR: A. Person\n#+LANGUAGE: en-GB\n\n"
              "* Introduction\nSome *bold* text and a [[https://example.org][link]].\n\n"
              "- first\n- second\n\n| Name | Value |\n|------+-------|\n| a    |     1 |\n\n"
              "* Mathematics\nInline $e^{i\\pi} + 1 = 0$ and\n\\[ \\int_0^1 x^2\\,dx = \\frac{1}{3} \\]\n"))
    (unwind-protect
        (let ((source (find-file-noselect org)))
          (with-current-buffer source
            (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
              (setq pdf (vellumory-org-export-pdf))))
          (should (file-exists-p pdf))
          (should (vellumory-test--wait (lambda () (= (length (cdr vellumory-org-export-results)) 2)) 120))
          ;; veraPDF accepts it as both accessible and archival.
          (should (eq (alist-get "ua-2" (cdr vellumory-org-export-results) nil nil #'equal) t))
          (should (eq (alist-get "a-4f" (cdr vellumory-org-export-results) nil nil #'equal) t))
          (let ((reader (find-buffer-visiting pdf)) info)
            (with-current-buffer reader
              (should (vellumory-test--wait (lambda () vellumory--pages)))
              (vellumory--rpc "info" nil (lambda (reply) (setq info (alist-get 'result reply)))))
            (should (vellumory-test--wait (lambda () info)))
            (should (equal (alist-get 'title info) "Vellumory export test"))
            (should (equal (alist-get 'language info) "en-GB"))
            (should (eq (alist-get 'tagged info) t))
            ;; The Org text travels inside, as the document's source.
            (should (vellumory-test--embedded-source-p info "doc.org"))
            (with-temp-buffer
              (vellumory--info-render reader info nil)
              (should (string-match-p "doc\\.org .* · text/x-org · source of the document · Org source of this document"
                                      (buffer-string))))
            (kill-buffer reader))
          (kill-buffer source))
      (delete-directory directory t))))

(ert-deftest vellumory-dired-batch-validate-edit-summarize-merge ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (file-name-as-directory (make-temp-file "vellumory-dired-" t)))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program)
         (files (list (expand-file-name "a.pdf" directory) (expand-file-name "b.pdf" directory)))
         (batch (lambda () (and (get-buffer "*Vellumory batch*")
                                (with-current-buffer "*Vellumory batch*" tabulated-list-entries)))))
    (skip-unless (and program source))
    ;; It validates too: with the worker's veraPDF (its own in the Nix
    ;; package), else one on PATH.
    (skip-unless (progn (require 'vellumory-doctor)
                        (let ((verapdf (alist-get 'verapdf (alist-get 'tools (vellumory-doctor--worker-hello program)))))
                          (and verapdf (or (file-executable-p verapdf) (executable-find verapdf))))))
    (dolist (file files) (copy-file source file))
    (unwind-protect
        (cl-letf (((symbol-function 'display-buffer) #'ignore))
          (require 'dired)
          (vellumory-install)
          ;; The prefix is bound without loading the batch code first.
          (should (eq (keymap-lookup dired-mode-map ";") 'vellumory-dired-map))
          (with-current-buffer (dired-noselect directory)
            (should (eq (keymap-lookup dired-mode-map "; v") 'vellumory-dired-validate))
            (dired-mark-files-regexp "\\.pdf\\'")
            (should (equal (vellumory-dired--files) files))
            (when (get-buffer "*Vellumory batch*") (kill-buffer "*Vellumory batch*"))
            (vellumory-dired-validate "2b")
            (should (vellumory-test--wait (lambda () (= (length (funcall batch)) 2)) 60))
            (should (cl-every (lambda (entry) (equal (substring-no-properties (aref (cadr entry) 2)) "not compliant"))
                              (funcall batch)))
            (kill-buffer "*Vellumory batch*")
            ;; With a policy of one's own, its result has a column.
            (let ((vellumory-validation-policy (expand-file-name "house.sch" directory)))
              (write-region (concat "<sch:schema xmlns:sch=\"http://purl.oclc.org/dsdl/schematron\" queryBinding=\"xslt\">"
                                    "<sch:pattern name=\"x\"><sch:rule context=\"/report/jobs/job/validationReport\">"
                                    "<sch:assert test=\"@isCompliant='true'\">Must be valid.</sch:assert>"
                                    "</sch:rule></sch:pattern></sch:schema>")
                            nil vellumory-validation-policy nil 'quiet)
              (vellumory-dired-validate "2b" files)
              (should (vellumory-test--wait (lambda () (= (length (funcall batch)) 2)) 60))
              (should (cl-every (lambda (entry)
                                  (let ((policy (aref (cadr entry) 4)))
                                    (and (equal (substring-no-properties policy) "1 failed")
                                         (equal (get-text-property 0 'help-echo policy) "Must be valid."))))
                                (funcall batch)))
              (kill-buffer "*Vellumory batch*"))
            ;; One recorded edit per document.
            (vellumory-dired-edit "Set language" nil
                                  '((op . "metadata") (set (language . "en-GB")) (remove . [])
                                    (date . "2026-10-28T06:30:00+01:00")))
            (should (vellumory-test--wait (lambda () (= (length (funcall batch)) 2)) 60))
            (should (cl-every (lambda (entry) (string-prefix-p "state 1: set metadata (language)"
                                                               (aref (cadr entry) 1)))
                              (funcall batch)))
            (kill-buffer "*Vellumory batch*")
            (vellumory-dired-info)
            (should (vellumory-test--wait (lambda () (= (length (funcall batch)) 2)) 30))
            (should (cl-every (lambda (entry) (and (equal (aref (cadr entry) 1) "3")
                                                   (equal (aref (cadr entry) 5) "en-GB")))
                              (funcall batch)))
            (let ((merged (expand-file-name "merged.pdf" directory)))
              (cl-letf (((symbol-function 'vellumory-open) (lambda (&rest _) (current-buffer))))
                (vellumory-dired-merge merged))
              (should (vellumory-test--wait (lambda () (file-exists-p merged)) 30))
              (let (info)
                (vellumory--cli (list "info" merged) (lambda (result) (setq info result)))
                (should (vellumory-test--wait (lambda () info) 30))
                (should (= (alist-get 'pages info) 6))))
            (kill-buffer)))
      (when (get-buffer "*Vellumory batch*") (kill-buffer "*Vellumory batch*"))
      (delete-directory directory t))))

(ert-deftest vellumory-layout-indexes-every-page ()
  "Each page's first row is where its tiles begin, with and without spreads;
 gap rows separate spreads and do not end the document.  The layout counts
rows as it goes (walking the list per page made it quadratic: 1.3 s on a
5,019-page book).  Each row begins a line and each tile is the character
its position names: the layout counts positions, inserting the text once."
  (with-temp-buffer
    (setq vellumory--pages (vconcat (cl-loop for i below 301
                                             collect `((width . 600.0) (height . ,(if (zerop (% i 7)) 900.0 800.0)))))
          vellumory--labels [])
    (pcase-dolist (`(,spread . ,zoom) '((nil . 1.0) (book . 1.0) (pairs . 1.0) (nil . 4.0) (book . 4.0)))
      (setq vellumory--spread spread vellumory--zoom zoom)
      (vellumory--layout-1)
      (let ((pages-of (lambda (index) (mapcar #'vellumory--tile-page (vellumory--row-tiles (aref vellumory--rows index))))))
        (dotimes (page (length vellumory--pages))
          (let ((index (aref vellumory--page-rows page)))
            (should (memq page (funcall pages-of index)))
            (should (or (zerop index) (not (memq page (funcall pages-of (1- index))))))))
        (should-not (vellumory--row-gap (aref vellumory--rows (1- (length vellumory--rows)))))
        (should (= (cl-count-if #'vellumory--row-gap vellumory--rows) (1- (length (vellumory--spreads)))))
        (cl-loop for row across vellumory--rows for index from 0
                 do (should (= (vellumory--row-position row)
                               (save-excursion (goto-char (vellumory--row-position row)) (line-beginning-position))))
                 (should (= (count-lines (point-min) (vellumory--row-position row)) index))
                 (cl-loop for tile across (vellumory--row-tiles row)
                          do (should (eq (get-text-property (vellumory--tile-position tile) 'vellumory-tile) tile))))
        (should (= (count-lines (point-min) (point-max)) (length vellumory--rows)))
        ;; Blanks share their display specs, or every garbage collection walks
        ;; one for each; but never neighbours, which Emacs would draw as one.
        ;; A released tile takes a shared one again.
        (let ((specs (make-hash-table :test #'eq)))
          (cl-loop for tile across (vellumory--row-tiles (aref vellumory--rows 0)) do (vellumory--release-tile tile))
          (cl-loop for position from (point-min) below (point-max)
                   for before = nil then spec
                   for spec = (get-text-property position 'display)
                   when spec do (should-not (eq spec before)) (puthash spec t specs))
          (should (< (hash-table-count specs) 24)))
        ;; Zoomed past the window, rows hold several tiles side by side.
        (when (> zoom 1) (should (cl-some (lambda (row) (> (length (vellumory--row-tiles row)) 2)) vellumory--rows)))))))

(ert-deftest vellumory-spread-layout-and-navigation ()
  (with-temp-buffer
    (setq vellumory--pages (vector '((width . 600.0) (height . 800.0)) '((width . 600.0) (height . 800.0))
                                   '((width . 600.0) (height . 700.0)) '((width . 600.0) (height . 800.0))
                                   '((width . 600.0) (height . 800.0)))
          vellumory--zoom 1.0 vellumory--labels [])
    (setq vellumory--spread 'book)
    (should (equal (vellumory--spreads) '((nil 0) (1 2) (3 4))))
    (vellumory--layout-1)
    ;; Two columns share the window: each page gets half of it, less the gutter.
    (should (= vellumory--width (floor (/ (- 800 16 vellumory-spread-gap) 2.0))))
    (should (<= (vellumory--row-width) 800))
    (should (= (aref vellumory--page-rows 1) (aref vellumory--page-rows 2)))
    (should (equal (vellumory--spread-pages 2) '(1 2)))
    (let* ((first (aref vellumory--rows (aref vellumory--page-rows 1)))
           (shorter (vellumory--page-height 2))
           (spread-rows (cl-remove-if-not (lambda (row) (and (= (vellumory--row-page row) 1)
                                                              (not (vellumory--row-gap row))))
                                          vellumory--rows)))
      ;; The first rows of a spread hold tiles of both pages, left then right.
      (should (equal (mapcar #'vellumory--tile-page (vellumory--row-tiles first)) '(1 2)))
      ;; A row ends where the shorter page does; below it only the taller page has tiles.
      (should (cl-find shorter spread-rows :key #'vellumory--row-bottom))
      (should (cl-every (lambda (row) (equal (mapcar #'vellumory--tile-page (vellumory--row-tiles row))
                                             (if (< (vellumory--row-top row) shorter) '(1 2) '(1))))
                        spread-rows)))
    ;; The cover stands alone, on the right.
    (should (equal (mapcar #'vellumory--tile-page (vellumory--row-tiles (aref vellumory--rows 0))) '(0)))
    (should (= (vellumory--step-page 0 1) 1))
    (should (= (vellumory--step-page 1 1) 3))
    (should (= (vellumory--step-page 4 1) 4))
    (should (= (vellumory--step-page 3 -1) 1))
    (should (= (vellumory--step-page 2 -1) 0))
    (setq vellumory--current-page 1)
    (should (equal (vellumory--page-string) "2–3/5"))
    (setq vellumory--spread 'pairs)
    (should (equal (vellumory--spreads) '((0 1) (2 3) (4 nil))))
    (setq vellumory--spread nil)
    (should (equal (vellumory--spreads) '((0) (1) (2) (3) (4))))
    (vellumory--layout-1)
    (should (= vellumory--width (- 800 16)))
    (should (= (vellumory--step-page 1 1) 2))))

(ert-deftest vellumory-book-view-layout ()
  "The book view fits whole spreads, gives a lone page its side, shades the fold
and exchanges the sides from right to left."
  (with-temp-buffer
    (setq vellumory--pages (make-vector 5 '((width . 600.0) (height . 1200.0)))
          vellumory--zoom 1.7 vellumory--labels [])
    ;; One fold-out does not make the other pages small.
    (aset vellumory--pages 4 '((width . 600.0) (height . 3600.0)))
    (let ((vellumory-book-cover t)) (vellumory--enter-book-view))
    (should (eq vellumory--spread 'book))
    (should vellumory--single)
    (vellumory--layout-1)
    ;; 800 x 600 without a window: the height is what limits.
    (should (= vellumory--columns 2))
    (should (= vellumory--width (/ (- 600 16) 2)))
    (should (<= (vellumory--page-height 1) (- 600 16)))
    (should (equal (vellumory--spreads) '((nil 0) (1 2) (3 4))))
    ;; Positions are counted, not searched: every tile is where its row says.
    (cl-loop for row across vellumory--rows do
             (cl-loop for tile across (vellumory--row-tiles row) do
                      (should (eq (get-text-property (vellumory--tile-position tile) 'vellumory-tile) tile))))
    ;; An offset in the gap above the first page is that page's.
    (should (= (vellumory--row-page (vellumory--row-near 3)) 0))
    (should-not (vellumory--row-gap (vellumory--row-near 3)))
    (setq vellumory--rtl t)
    (vellumory--layout-1)
    (should (equal (vellumory--spreads) '((0 nil) (2 1) (4 3))))
    (should (equal (vellumory--spread-pages 2) '(1 2)))
    (should (= (vellumory--step-page 1 1) 3))
    (setq vellumory--current-page 1)
    (should (equal (vellumory--page-string) "2–3/5"))
    ;; Left again: as it was.
    (vellumory--leave-book-view)
    (should-not vellumory--single)
    (should-not vellumory--spread)
    (should (= vellumory--zoom 1.7))))

(ert-deftest vellumory-book-view-is-remembered-with-its-zoom ()
  "The view chosen for a document comes back; a zoom of the other view does not."
  (with-temp-buffer
    (should-not (vellumory--view-state))
    (let ((vellumory-book-cover nil)) (vellumory--enter-book-view))
    (should (equal (vellumory--view-state) '((zoom_of . "book"))))
    (setq vellumory--view-chosen t vellumory--rtl t vellumory--direction-chosen t)
    (let ((state (append '((page . 3) (zoom . 1.3)) (vellumory--view-state))))
      (should (equal (alist-get 'book state) "pairs"))
      (with-temp-buffer
        (should (equal (alist-get 'zoom (vellumory--adopt-saved-view state)) 1.3))
        (should (eq vellumory--spread 'pairs))
        (should (eq vellumory--book-view 'page))
        (should vellumory--rtl))))
  ;; Left by hand where the book view is the default.
  (with-temp-buffer
    (vellumory--enter-book-view)
    (should-not (alist-get 'zoom (vellumory--adopt-saved-view '((page . 1) (zoom . 2.0)))))
    (vellumory--adopt-saved-view '((page . 1) (zoom . 2.0) (book . "off")))
    (should-not vellumory--book-view)))

(ert-deftest vellumory-book-view-one-push-one-turn ()
  "A trackpad's push turns once however long it goes on; jitter does not."
  (with-temp-buffer
    (should-not (vellumory--push-turns-p 5))
    (should (vellumory--push-turns-p 8))
    (dotimes (_ 20) (should-not (vellumory--push-turns-p 40)))
    ;; After a pause it is a new one.
    (setq vellumory--wheeled (- (float-time) 1))
    (should (vellumory--push-turns-p -30))))

(ert-deftest vellumory-occur-and-isearch-style-stepping ()
  (let ((pages ["Alpha line\nbeta Alpha" "nothing" "ALPHA"]))
    ;; Lower case folds, upper case does not: as `occur' decides.
    (should (equal (mapcar #'car (vellumory--occur-matches pages "alpha")) '(0 0 2)))
    (should (equal (mapcar #'car (vellumory--occur-matches pages "Alpha")) '(0 0)))
    (should (equal (nth 1 (car (vellumory--occur-matches pages "be+ta"))) "beta Alpha")))
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (vellumory-program program)
         (vellumory-state-directory (make-temp-file "vellumory-occur-state-" t)))
    (skip-unless (and program source))
    (let ((reader (vellumory-open source t)) occur)
      (unwind-protect
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (cl-letf (((symbol-function 'display-buffer) #'ignore))
              (vellumory-occur "Line [0-9]+: text"))
            (should (vellumory-test--wait
                     (lambda () (and (setq occur (get-buffer (format "*Occur: %s*" (buffer-name reader))))
                                     (buffer-local-value 'vellumory--occur-source occur)))))
            (with-current-buffer occur
              (should (string-match-p "\\`[0-9]+ matches for “Line \\[0-9\\]\\+: text” on 3 pages" (buffer-string)))
              ;; A list not yet visited: `next-error' starts with its first match.
              (save-current-buffer
                (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
                  (vellumory--occur-next-error 1 nil)))
              (should (string-match-p "Line 1: text" (buffer-substring (line-beginning-position)
                                                                       (line-end-position))))
              (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer))
                (vellumory-occur-goto)))
            ;; The exact matched text is searched and highlighted from its page.
            (should (equal vellumory--search-query "Line 1: text"))
            (should (vellumory-test--wait (lambda () vellumory--search-current)))
            (should (= (car vellumory--search-current) 0))
            (with-current-buffer occur
              (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
                (vellumory--occur-next-error 1 nil)
                (should (string-match-p "Line 2: text" (buffer-substring (line-beginning-position)
                                                                         (line-end-position))))))
            ;; C-s in the search minibuffer: first match of new input, then the next.
            (vellumory-search-clear)
            (with-temp-buffer
              (insert "Line 3")
              (setq vellumory--search-session (list reader nil '((page . 0) (y . 0))))
              (vellumory--search-minibuffer-step 1)
              (with-current-buffer reader
                (should (equal vellumory--search-query "Line 3"))
                (should (vellumory-test--wait (lambda () vellumory--search-current))))
              (let ((first (with-current-buffer reader vellumory--search-current)))
                (vellumory--search-minibuffer-step 1)
                (should (vellumory-test--wait
                         (lambda () (not (equal first (with-current-buffer reader vellumory--search-current))))))))
            ;; An empty C-s brings back the last search.
            (let ((vellumory-search-history '("Continuous")))
              (with-temp-buffer
                (setq vellumory--search-session (list reader nil nil))
                (vellumory--search-minibuffer-step 1)
                (should (equal (buffer-string) "Continuous")))))
        (when (buffer-live-p occur) (kill-buffer occur))
        (kill-buffer reader)
        (delete-directory vellumory-state-directory t)))))

(ert-deftest vellumory-noter-session-follows-and-navigates ()
  (let* ((noter (getenv "VELLUMORY_ORG_NOTER_LISP"))
         (program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (file-name-as-directory (make-temp-file "vellumory-noter-" t)))
         (document (expand-file-name "doc.pdf" directory))
         (notes (expand-file-name "notes.org" directory))
         (vellumory-program program)
         (vellumory-state-directory (expand-file-name "state" directory))
         notes-buffer reader)
    (skip-unless (and noter (file-directory-p noter) program source))
    ;; The shell's org-noter is compiled for its Emacs; another may not read it.
    (skip-unless (let ((load-path (cons noter load-path))) (ignore-errors (require 'org-noter) t)))
    (add-to-list 'load-path noter)
    (add-to-list 'load-path (expand-file-name "modules" noter))
    (require 'org-noter)
    (vellumory-install)
    (should (featurep 'vellumory-noter))
    (should (memq 'vellumory-mode org-noter-supported-modes))
    (copy-file source document)
    (with-temp-file notes
      (insert "* Reading notes\n:PROPERTIES:\n:NOTER_DOCUMENT: doc.pdf\n:END:\n"))
    (unwind-protect
        (let ((org-noter-always-create-frame nil) (org-noter-auto-save-last-location nil)
              (org-noter-notes-window-location 'horizontal-split))
          (setq notes-buffer (find-file-noselect notes))
          (with-current-buffer notes-buffer (goto-char (point-min)) (org-noter))
          (setq reader (find-buffer-visiting document))
          (should (eq (buffer-local-value 'major-mode reader) 'vellumory-mode))
          (should (vellumory-test--wait (lambda () (buffer-local-value 'vellumory--pages reader))))
          ;; The session sets up its windows from an idle timer; batch Emacs is
          ;; never idle, so run them as an idle command loop would.
          (should (vellumory-test--wait (lambda () (mapc #'timer-event-handler (copy-sequence timer-idle-list))
                                          (get-buffer-window reader))))
          (with-current-buffer reader
            (should org-noter--session)
            (should (equal (org-noter--doc-approx-location) '(1 . 0)))
            ;; A note's place opens the reader there.
            (org-noter--doc-goto-location '(3 . 0.5))
            (should (= (alist-get 'page (vellumory--reading-position (get-buffer-window reader))) 2))
            ;; It is in view with some of the page above it, and highlighted.
            ;; Batch Emacs scrolls by whole strips: what is asked for counts.
            (let* ((y (* 0.5 (cdr (vellumory-noter--size 1)))) asked
                   (spy (lambda (position &rest _) (setq asked position))))
              (advice-add 'vellumory--restore-position :before spy)
              (unwind-protect (org-noter--doc-goto-location '(2 0.5 . 0.25))
                (advice-remove 'vellumory--restore-position spy))
              (should (equal asked `((page . 1) (y . ,(- y vellumory-sync-context-points)))))
              (pcase-let ((`((1 ,quad)) vellumory--sync-flash))
                (should (= (aref quad 1) y))
                (should (= (aref quad 0) (* 0.25 (car (vellumory-noter--size 1)))))))
            (let ((org-noter-arrow-delay -1) (vellumory--sync-flash nil))
              (org-noter--doc-goto-location '(3 0.5 . 0.25))
              (should-not vellumory--sync-flash))
            ;; Reading mode shows in the session's dedicated window, and the
            ;; pages again, and the window stays the session's.
            (let ((window (get-buffer-window reader)))
              (set-window-dedicated-p window t)
              (with-selected-window window (vellumory-reflow))
              (should (eq (buffer-local-value 'major-mode (window-buffer window)) 'vellumory-reflow-mode))
              (should (window-dedicated-p window))
              (with-selected-window window (vellumory-reflow-quit))
              (should (eq (window-buffer window) reader))
              (should (window-dedicated-p window)))
            (vellumory--update-page)
            (should (equal (org-noter--doc-approx-location) '(3 . 0)))
            (should (equal (org-noter--get-current-view) [paged 3]))
            (should (equal (org-noter--pretty-print-location '(3 . 0)) "3"))
            (should (equal (org-noter--pretty-print-location '(3 0.25 . 0.5)) "(3 0.25 . 0.5)")))
          ;; The outline becomes headings at their pages.
          (with-current-buffer (org-noter--session-notes-buffer (buffer-local-value 'org-noter--session reader))
            (org-noter-create-skeleton)
            (should (string-match-p "\\*\\* Geometry" (buffer-substring-no-properties (point-min) (point-max))))
            (should (string-match-p ":NOTER_PAGE: 3" (buffer-substring-no-properties (point-min) (point-max)))))
          (org-noter-kill-session (buffer-local-value 'org-noter--session reader)))
      (dolist (buffer (list reader notes-buffer))
        (when (buffer-live-p buffer) (with-current-buffer buffer (set-buffer-modified-p nil)) (kill-buffer buffer)))
      (delete-directory directory t))))

(ert-deftest vellumory-encryption-passwords-stay-off-the-command-line ()
  ;; Operations with passwords go through standard input.
  (let (calls)
    (cl-letf (((symbol-function 'vellumory--cli) (lambda (args _callback &optional _buffer input _failure)
                                                   (push (list args input) calls)))
              ((symbol-function 'vellumory--edit-file) (lambda () "/doc.pdf")))
      (vellumory--edit '((op . "encrypt") (user . "u-secret") (owner . "o-secret") (print . "full")
                         (modify . "all") (extract . t)))
      (vellumory--edit '((op . "rotate") (pages . [1]) (degrees . 90))))
    (pcase-let ((`((,rotate ,rotate-input) (,encrypt ,encrypt-input)) calls))
      (should (equal encrypt '("edit" "/doc.pdf" "-")))
      (should (string-match-p "u-secret" encrypt-input))
      (should-not (cl-some (lambda (arg) (string-match-p "secret" arg)) encrypt))
      (should (equal (nth 2 rotate) (json-serialize '((op . "rotate") (pages . [1]) (degrees . 90)))))
      (should-not rotate-input)))
  ;; The reader has the new password while the edit runs, and the one it
  ;; had again when the edit fails.
  (with-temp-buffer
    (setq-local vellumory--password "old" vellumory--signed 0)
    (let (failed during)
      (cl-letf (((symbol-function 'vellumory--cli)
                 (lambda (_args _callback &optional _buffer _input failure) (setq failed failure)))
                ((symbol-function 'vellumory--edit-file) (lambda () "/doc.pdf")))
        (vellumory-encrypt "new" "owner" "full" "form+annotate" t)
        (setq during vellumory--password)
        (funcall failed "qpdf: the disk is full"))
      (should (equal during "new"))
      (should (equal vellumory--password "old"))))
  ;; What may be changed: a level, or single permissions joined by +.
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "form")))
    (should (equal (vellumory--read-modify-permission) "form")))
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "single permissions"))
            ((symbol-function 'completing-read-multiple) (lambda (&rest _) (list "form" "annotate" "form"))))
    (should (equal (vellumory--read-modify-permission) "form+annotate")))
  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "single permissions"))
            ((symbol-function 'completing-read-multiple) (lambda (&rest _) nil)))
    (should (equal (vellumory--read-modify-permission) "none")))
  ;; Opening an encrypted document asks for its password, again when wrong.
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-encrypted-" t))
         (file (expand-file-name "doc.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program)
         (answers '("wrong" "s3cret-user")) prompts done)
    (skip-unless (and program source))
    (copy-file source file)
    (vellumory--cli (list "edit" file "-") (lambda (_) (setq done t)) nil
                    (json-serialize '((op . "encrypt") (user . "s3cret-user") (owner . "s3cret-owner")
                                      (print . "full") (modify . "all") (extract . t))))
    (should (vellumory-test--wait (lambda () done) 30))
    (unwind-protect
        (cl-letf (((symbol-function 'read-passwd) (lambda (prompt &rest _) (push prompt prompts) (pop answers))))
          (let ((reader (vellumory-open file t)))
            (with-current-buffer reader
              (should (vellumory-test--wait (lambda () vellumory--pages) 20))
              (should (= (length vellumory--pages) 3))
              (should (equal vellumory--password "s3cret-user"))
              ;; It is edited, exported and encrypted anew with that password,
              ;; and nothing asks for it again.
              (let ((encrypted (lambda (password file)
                                 (with-temp-buffer
                                   (and (zerop (call-process "qpdf" nil t nil (concat "--password=" password)
                                                             "--show-encryption" file))
                                        (string-match-p "^R = 6" (buffer-string))))))
                    (part (expand-file-name "part.pdf" directory)))
                (skip-unless (executable-find "qpdf"))
                (vellumory-delete-pages)
                (should (vellumory-test--wait (lambda () (= (length vellumory--pages) 2)) 30))
                (should (funcall encrypted "s3cret-user" file))
                (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
                  (vellumory-extract-pages "1" part)
                  (should (vellumory-test--wait (lambda () (and (file-exists-p part) (null vellumory--runs))) 30)))
                (should (funcall encrypted "s3cret-user" part))
                (vellumory-encrypt "another" "owner" "full" "all" t)
                (should (vellumory-test--wait (lambda () (funcall encrypted "another" file)) 30))
                (should (vellumory-test--wait (lambda () (null vellumory--runs)) 30))
                (should (equal vellumory--password "another"))))
            (should (= (length prompts) 2))
            (should (string-prefix-p "Wrong password" (car prompts)))
            (kill-buffer reader)))
      (delete-directory directory t))))

(ert-deftest vellumory-copies-attachments-and-encryption-of-another-document ()
  "Both ask for the other document's password, and the reader goes on with the new one."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-copies-" t))
         (file (expand-file-name "doc.pdf" directory)) (other (expand-file-name "other.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program) (began (symbol-function 'vellumory--run-began)) commands asked done)
    (skip-unless (and program source))
    (copy-file source file)
    (copy-file source other)
    (dolist (operation `(((op . "attach") (file . ,source) (key . "a.pdf"))
                         ((op . "encrypt") (user . "s3cret") (owner . "s3-owner"))))
      (setq done nil)
      (vellumory--cli (list "edit" other "-") (lambda (_) (setq done t)) nil (json-serialize operation))
      (should (vellumory-test--wait (lambda () done) 30)))
    (unwind-protect
        (cl-letf (((symbol-function 'read-passwd) (lambda (prompt &rest _) (push prompt asked) "s3cret"))
                  ((symbol-function 'vellumory--run-began)
                   (lambda (process &rest rest) (push (process-command process) commands)
                     (apply began process rest))))
          (let ((reader (vellumory-open file t)))
            (with-current-buffer reader
              (should (vellumory-test--wait (lambda () vellumory--pages) 20))
              (vellumory-copy-attachments other)
              ;; Refused without the password, asked for, and done with it.
              (should (vellumory-test--wait
                       (lambda () (and asked (null vellumory--runs))) 30))
              (should (equal asked '("Password of other.pdf: ")))
              (should (string-search "\"key\":\"a.pdf\""
                                     (with-output-to-string
                                       (call-process program nil (list standard-output nil) nil "info" file))))
              (vellumory-copy-encryption other "s3cret")
              (should (vellumory-test--wait (lambda () (null vellumory--runs)) 30))
              (should (equal vellumory--password "s3cret"))
              (should-not (zerop (call-process program nil nil nil "text" file)))
              ;; Asked for nothing more: the reader has the password.
              (vellumory-rotate-pages)
              (should (vellumory-test--wait (lambda () (null vellumory--runs)) 30))
              (should (= (length asked) 1)))
            (should-not (cl-some (lambda (command) (string-search "s3cret" (string-join command " "))) commands))
            (kill-buffer reader)))
      (delete-directory directory t))))

(ert-deftest vellumory-locked-document-is-read-by-every-command ()
  "Syntax, validation, text and comparison of a PDF that needs a password.
Nothing readable of it stays in a file, and no command line has the password."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-locked-" t))
         (file (expand-file-name "doc.pdf" directory)) (old (expand-file-name "old.pdf" directory))
         (runtime (expand-file-name "runtime" directory)) (cache (expand-file-name "cache" directory))
         (process-environment (append (list (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                            (concat "XDG_RUNTIME_DIR=" runtime) (concat "XDG_CACHE_HOME=" cache))
                                      process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program) (private "\\`vellumory-private-")
         (began (symbol-function 'vellumory--run-began))
         done syntax commands)
    (skip-unless (and program source))
    (make-directory runtime) (set-file-modes runtime #o700)
    (copy-file source file)
    (vellumory--cli (list "edit" file "-") (lambda (_) (setq done t)) nil
                    (json-serialize '((op . "encrypt") (user . "s3 \"cret") (owner . "s3-owner")
                                      (print . "full") (modify . "all") (extract . t))))
    (should (vellumory-test--wait (lambda () done) 30))
    (copy-file file old)
    (unwind-protect
        (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) "s3 \"cret"))
                  ((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (setq syntax buffer)))
                  ((symbol-function 'vellumory--run-began)
                   (lambda (process &rest rest) (push (process-command process) commands)
                     (apply began process rest))))
          (let ((reader (vellumory-open file t)))
            (with-current-buffer reader
              (should (vellumory-test--wait (lambda () (eq vellumory--navigation-state 'ready)) 20))
              (vellumory-syntax)
              (should (vellumory-test--wait (lambda () (and syntax (null vellumory--runs))) 30)))
            (should-not (directory-files runtime nil private))
            (should-not (file-exists-p (expand-file-name "vellumory/qdf" cache)))
            (with-current-buffer syntax
              (should (derived-mode-p 'vellumory-syntax-mode))
              (let ((whole (buffer-string)))
                (read-only-mode -1)
                (goto-char (point-min))
                (search-forward "/Title (Reading)")
                (replace-match "/Title (Reading glasses)" t t)
                (cl-letf (((symbol-function 'yes-or-no-p) #'always)) (vellumory-syntax-discard))
                (should (equal (buffer-string) whole)))
              (read-only-mode -1)
              (goto-char (point-min))
              (search-forward "/Title (Reading)")
              (replace-match "/Title (Reading glasses)" t t)
              (vellumory-syntax-commit))
            (with-current-buffer reader
              (should (vellumory-test--wait
                       (lambda () (and (eq vellumory--navigation-state 'ready) (null vellumory--runs)
                                       (equal (alist-get 'title (aref vellumory--outline 0)) "Reading glasses")))
                       30))
              (should-not (directory-files runtime nil private))
              ;; Still encrypted: without the password it is not read.
              (should-not (zerop (call-process program nil nil nil "text" file)))
              (let ((text (expand-file-name "doc.txt" directory)))
                (vellumory-export-text text)
                (should (vellumory-test--wait (lambda () (file-exists-p text)) 20))
                (should (string-match-p "Line 3" (with-temp-buffer (insert-file-contents text) (buffer-string)))))
              (cl-letf (((symbol-function 'display-buffer) #'ignore))
                (vellumory-diff old)
                (should (vellumory-test--wait (lambda () (null vellumory--runs)) 30))
                (with-current-buffer "*Diff: doc.pdf*"
                  (should-not (string-match-p "did not finish\\|Comparing…" (buffer-string)))
                  (kill-buffer))
                (vellumory-validate "2b" 'none)
                ;; Nothing runs for a moment between our own checks and veraPDF's.
                (vellumory-test--wait
                 (lambda ()
                   (and (null vellumory--runs)
                        (or (not (executable-find "verapdf"))
                            (with-current-buffer "*Validation: doc.pdf*"
                              (or vellumory--validation-report
                                  (string-match-p "did not finish" (buffer-string)))))))
                 120)
                ;; What is still running, and what the report says, if it failed.
                (should-not (mapcar #'process-command vellumory--runs))
                (with-current-buffer "*Validation: doc.pdf*"
                  (let ((failed (and (string-match "did not finish.*" (buffer-string)) (match-string 0 (buffer-string)))))
                    ;; Without veraPDF the report says so, and keeps saying
                    ;; it; a packaged worker may have one Emacs does not see.
                    (when (or failed (executable-find "verapdf"))
                      (should (equal (and failed t) (not (executable-find "verapdf"))))
                      (when failed (should (string-search "needs verapdf" failed))))))
                (with-current-buffer "*Validation: doc.pdf*"
                  (should (> (length vellumory--preflight) 0))
                  (when (executable-find "verapdf") (should vellumory--validation-report))
                  (kill-buffer))))
            (should (cl-some (lambda (command) (member "--password-stdin" command)) commands))
            (should-not (cl-some (lambda (command) (string-search "cret" (string-join command " "))) commands))
            (kill-buffer syntax)
            (kill-buffer reader)))
      (delete-directory directory t))))

(ert-deftest vellumory-noter-session-on-a-document-not-yet-converted ()
  "A session on a DjVu file starts the first time too: the conversion is
waited for, and the notes name the DjVu file."
  (let* ((noter (getenv "VELLUMORY_ORG_NOTER_LISP")) (fixtures (getenv "VELLUMORY_CONVERT_FIXTURES"))
         (program (getenv "VELLUMORY_TEST_PROGRAM"))
         (directory (file-name-as-directory (make-temp-file "vellumory-noter-djvu-" t)))
         (document (expand-file-name "doc.djvu" directory))
         (notes (expand-file-name "notes.org" directory))
         (vellumory-program program)
         (vellumory-cache-directory (expand-file-name "cache" directory))
         (vellumory-state-directory (expand-file-name "state" directory))
         (auto-mode-alist auto-mode-alist) (magic-mode-alist magic-mode-alist)
         (file-name-handler-alist file-name-handler-alist)
         notes-buffer reader)
    (skip-unless (and noter (file-directory-p noter) program fixtures (executable-find "ddjvu")))
    (skip-unless (let ((load-path (cons noter load-path))) (ignore-errors (require 'org-noter) t)))
    (add-to-list 'load-path noter)
    (add-to-list 'load-path (expand-file-name "modules" noter))
    (require 'org-noter)
    (vellumory-install)
    (copy-file (expand-file-name "doc.djvu" fixtures) document)
    (set-file-modes document #o644)
    (with-temp-file notes
      (insert "* Reading notes\n:PROPERTIES:\n:NOTER_DOCUMENT: doc.djvu\n:END:\n"))
    (unwind-protect
        (let ((org-noter-always-create-frame nil) (org-noter-auto-save-last-location nil)
              (inhibit-message t))
          (setq notes-buffer (find-file-noselect notes))
          (with-current-buffer notes-buffer (goto-char (point-min)) (org-noter))
          (setq reader (find-buffer-visiting document))
          (should (eq (buffer-local-value 'major-mode reader) 'vellumory-mode))
          (with-current-buffer reader
            (should org-noter--session)
            (should (equal (vellumory-noter--buffer-file-name) document))))
      (dolist (buffer (list reader notes-buffer))
        (when (buffer-live-p buffer) (with-current-buffer buffer (set-buffer-modified-p nil)) (kill-buffer buffer)))
      (delete-directory directory t))))

(ert-deftest vellumory-evil-org-noter-keys-win-in-sessions ()
  (let ((evil-lisp (getenv "VELLUMORY_EVIL_LISP")) (noter (getenv "VELLUMORY_ORG_NOTER_LISP")))
    (skip-unless (and evil-lisp noter (file-directory-p evil-lisp) (file-directory-p noter)))
    (add-to-list 'load-path evil-lisp)
    (add-to-list 'load-path noter)
    (skip-unless (ignore-errors (require 'evil) t))
    (require 'vellumory-evil)
    (vellumory-evil-setup)
    (require 'org-noter-core)
    (with-temp-buffer
      (vellumory-mode)
      (evil-local-mode 1)
      (evil-normal-state)
      (should-not (eq (key-binding "i") 'org-noter-insert-note))
      (org-noter-doc-mode 1)
      ;; What evil does before the next command.
      (evil-normalize-keymaps)
      (should (eq (key-binding "i") 'org-noter-insert-note))
      (should (eq (key-binding "q") 'org-noter-kill-session))
      (should (eq (key-binding (kbd "M-i")) 'org-noter-insert-precise-note))
      (org-noter-doc-mode -1)
      (evil-normalize-keymaps)
      (should-not (eq (key-binding "q") 'org-noter-kill-session)))))

(ert-deftest vellumory-line-highlight-is-empty-in-both-hl-line-paths ()
  (require 'hl-line)
  (with-temp-buffer
    (vellumory-mode)
    (let ((inhibit-read-only t)) (insert "a strip\nanother strip\n"))
    (goto-char (point-max))
    ;; The local mode moves its overlay through `hl-line-move'.
    (let ((overlay (make-overlay 1 1)))
      (hl-line-move overlay)
      (should (= (overlay-start overlay) (overlay-end overlay)))
      (delete-overlay overlay))
    ;; The window-sticky global mode passes the range on as positions.
    (when (fboundp 'global-hl-line-window-redisplay)
      (let ((global-hl-line-buffers t) (window (selected-window)))
        (set-window-buffer window (current-buffer))
        (global-hl-line-window-redisplay window)
        (let ((overlay (window-parameter window 'hl-line-overlay)))
          (when overlay
            (should (= (overlay-start overlay) (overlay-end overlay)))))))))

(ert-deftest vellumory-annotations-mark-list-edit-delete-undo ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-annotate-" t))
         (file (expand-file-name "doc.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program)
         (vellumory-annotation-author "Reader"))
    (skip-unless (and program source))
    (copy-file source file)
    (unwind-protect
        (let ((reader (vellumory-open file t)) listing)
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (let ((annotations-of
                   (lambda (page)
                     (let (result)
                       (vellumory--rpc "annotations" `((page . ,page))
                                       (lambda (reply) (setq result (alist-get 'annotations (alist-get 'result reply)))))
                       (vellumory-test--wait (lambda () result))
                       result)))
                  (hash vellumory--hash) done)
              ;; Select as a drag would, then highlight: the text becomes the contents.
              (vellumory--select-range '(0 40 182) '(0 330 190) 'chars
                                       (lambda (selections) (vellumory--set-selection selections) (setq done t)))
              (should (vellumory-test--wait (lambda () done)))
              (should (string-match-p "Line 1" (vellumory-selection-text)))
              (vellumory-highlight)
              (should-not vellumory--selection)
              (should (vellumory-test--wait (lambda () (not (equal hash vellumory--hash))) 20))
              (let ((found (funcall annotations-of 0)))
                (should (= (length found) 1))
                (should (equal (alist-get 'type (aref found 0)) "Highlight"))
                (should (string-match-p "Line 1" (alist-get 'contents (aref found 0))))
                (should (equal (alist-get 'author (aref found 0)) "Reader")))
              ;; Hovering it shows its text.
              (vellumory--ensure-annotations 0)
              (should (vellumory-test--wait (lambda () (vectorp (vellumory--ensure-annotations 0)))))
              (let ((areas (cl-loop for row across vellumory--rows
                                    when (= (vellumory--row-page row) 0)
                                    append (cl-loop for tile across (vellumory--row-tiles row)
                                                    append (vellumory--annotation-areas tile)))))
                ;; With text, the help is a function that would also start the
                ;; preview; without a graphical frame it gives the text.
                (should (cl-some (lambda (area)
                                   (let ((help (plist-get (nth 2 area) 'help-echo)))
                                     (string-match-p "\\`Highlight · Reader: Line 1"
                                                     (if (functionp help) (funcall help (selected-window) nil nil)
                                                       help))))
                                 areas)))
              ;; A note where one clicks.
              (setq hash vellumory--hash)
              (vellumory-add-note '(1 400 100) "Check this")
              (should (vellumory-test--wait (lambda () (not (equal hash vellumory--hash))) 20))
              (should (equal (alist-get 'type (aref (funcall annotations-of 1) 0)) "Text"))
              ;; The list: edit the highlight, delete the note.
              (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
                (vellumory-annotations))
              (should (vellumory-test--wait
                       (lambda () (and (setq listing (get-buffer (format "*Annotations: %s*" (buffer-name reader))))
                                       (= (length (buffer-local-value 'tabulated-list-entries listing)) 2)))))
              (with-current-buffer listing
                (goto-char (point-min))
                (while (not (equal (alist-get 'type (tabulated-list-get-id)) "Highlight")) (forward-line 1))
                (setq hash (buffer-local-value 'vellumory--hash reader))
                (vellumory-annotation-list-edit "Revised"))
              (should (vellumory-test--wait (lambda () (not (equal hash vellumory--hash))) 20))
              (should (equal (alist-get 'contents (aref (funcall annotations-of 0) 0)) "Revised"))
              (with-current-buffer listing
                (vellumory-annotation-list-refresh)
                (should (vellumory-test--wait (lambda () (= (length tabulated-list-entries) 2))))
                (goto-char (point-min))
                (while (not (equal (alist-get 'type (tabulated-list-get-id)) "Text")) (forward-line 1))
                (setq hash (buffer-local-value 'vellumory--hash reader))
                (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                  (vellumory-annotation-list-delete)))
              (should (vellumory-test--wait (lambda () (not (equal hash vellumory--hash))) 20))
              (should (= (length (funcall annotations-of 1)) 0))
              ;; Every step is undoable, back to the original bytes.
              (dotimes (_ 4)
                (setq hash vellumory--hash)
                (vellumory-undo)
                (should (vellumory-test--wait (lambda () (not (equal hash vellumory--hash))) 20)))
              (should (equal (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally file)
                                               (buffer-string))
                             (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally source)
                                               (buffer-string))))))
          (when (buffer-live-p listing) (kill-buffer listing))
          (kill-buffer reader))
      (delete-directory directory t))))

(ert-deftest vellumory-annotations-recolour-fade-and-move ()
  "An annotation's colour, opacity and place change as recorded edits.
Moving keeps it on its page; the place a drag would land is drawn."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-restyle-" t))
         (file (expand-file-name "doc.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program))
    (skip-unless (and program source))
    (copy-file source file)
    (unwind-protect
        (let ((reader (vellumory-open file t)))
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (let* ((hash vellumory--hash)
                   (edited (lambda (change)
                             (setq hash vellumory--hash)
                             (funcall change)
                             (should (vellumory-test--wait (lambda () (not (equal hash vellumory--hash))) 20))))
                   (note (lambda ()
                           (vellumory--ensure-annotations 1)
                           (vellumory-test--wait (lambda () (vectorp (vellumory--ensure-annotations 1))))
                           (cons '(page . 1) (aref (vellumory--ensure-annotations 1) 0))))
                   (near (lambda (a b) (< (abs (- a b)) 0.01))))
              (funcall edited (lambda () (vellumory-add-note '(1 400 100) "Check this")))
              ;; Found where it is drawn, and dragging moves it; not beside it.
              (let* ((a (funcall note)) (rect (alist-get 'rect a))
                     (inside (list 1 (/ (+ (aref rect 0) (aref rect 2)) 2) (/ (+ (aref rect 1) (aref rect 3)) 2))))
                (should (equal (alist-get 'object (apply #'vellumory--annotation-at inside)) (alist-get 'object a)))
                (should (vellumory--movable-annotation-at inside))
                (should-not (vellumory--annotation-at 1 (- (aref rect 0) 5) (aref rect 1)))
                ;; Colour and opacity, drawn anew.
                (funcall edited (lambda () (vellumory-annotation-set-color a "#1a73e8")))
                (let ((a (funcall note)))
                  (should (cl-every near (alist-get 'color a) '(0.102 0.451 0.909)))
                  (should (equal (vellumory--annotation-color-name a) "#1a73e8"))
                  (funcall edited (lambda () (vellumory-annotation-set-opacity a 50))))
                (should (= (alist-get 'opacity (funcall note)) 0.5))
                (should-error (vellumory-annotation-set-opacity a 150) :type 'user-error)
                ;; Where a drag would land is drawn, in the hint colour.
                (setq vellumory--annotation-drag (cons 1 (vellumory--rect-quad 10 10 30 30)))
                (let ((overlay (vellumory--page-overlay 1)))
                  (should (equal (aref (alist-get 'kinds overlay) (1- (length (alist-get 'kinds overlay)))) 3)))
                (setq vellumory--annotation-drag nil)
                ;; A move stays on the page: far past its edge, it stops there.
                (let ((size (aref vellumory--pages 1)))
                  (should (equal (vellumory--annotation-moved-within a 1e6 -1e6)
                                 (list (- (alist-get 'width size) (aref rect 2)) (- (aref rect 1))))))
                ;; Moved where the next click lands.
                (cl-letf (((symbol-function 'read-event)
                           (lambda (&rest _) (list 'mouse-1 (list (selected-window) 1 '(0 . 0) 0))))
                          ((symbol-function 'vellumory--event-location) (lambda (_) '(1 300 200))))
                  (funcall edited (lambda () (vellumory-move-annotation (funcall note)))))
                (let ((moved (alist-get 'rect (funcall note))))
                  (should (funcall near (aref moved 0) 300))
                  (should (funcall near (aref moved 1) 200))
                  (should (funcall near (- (aref moved 2) (aref moved 0)) (- (aref rect 2) (aref rect 0))))))
              ;; Text written on the page: FreeText of the text size, from the click.
              (should-error (vellumory-add-text '(0 100 300) " ") :type 'user-error)
              (let ((vellumory-annotation-text-size 16))
                (funcall edited (lambda () (vellumory-add-text '(0 100 300) "Inline remark"))))
              (vellumory--ensure-annotations 0)
              (should (vellumory-test--wait (lambda () (vectorp (vellumory--ensure-annotations 0)))))
              (let* ((text (cl-find "FreeText" (vellumory--ensure-annotations 0)
                                    :key (lambda (a) (alist-get 'type a)) :test #'equal))
                     (rect (alist-get 'rect text)))
                (should (equal (alist-get 'contents text) "Inline remark"))
                (should (funcall near (aref rect 0) 100))
                (should (> (- (aref rect 3) (aref rect 1)) 16))
                (should (vellumory--movable-annotation-at (list 0 (1+ (aref rect 0)) (1+ (aref rect 1))))))
              ;; Each was an edit: undone, the document is as it was.
              (dotimes (_ 5) (funcall edited #'vellumory-undo))
              (should (equal (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally file)
                                               (buffer-string))
                             (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally source)
                                               (buffer-string))))))
          (kill-buffer reader))
      (delete-directory directory t))))

(ert-deftest vellumory-signed-documents-warn-before-edits-and-report ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (fixture (getenv "VELLUMORY_SIGNED_FIXTURE"))
         (directory (make-temp-file "vellumory-signed-" t))
         (file (expand-file-name "signed.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program)
         (bytes (lambda () (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally file)
                                             (buffer-string)))))
    (skip-unless (and program fixture))
    (copy-file (expand-file-name "signed.pdf" fixture) file)
    (set-file-modes file #o644)
    (unwind-protect
        (let ((reader (vellumory-open file t)) (original (funcall bytes)) info opened)
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (should (= vellumory--signed 1))
            (setq opened vellumory--hash)
            ;; Declining leaves the signed file as it is.
            (let (asked)
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (setq asked prompt) nil)))
                (should-error (vellumory-rotate-pages) :type 'user-error))
              (should (string-match-p "digitally signed; this edit invalidates its signature" asked)))
            (should (equal (funcall bytes) original))
            ;; Accepting edits it.
            (let ((hash vellumory--hash))
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
                (vellumory-rotate-pages))
              (should (vellumory-test--wait (lambda () (not (equal hash vellumory--hash))) 20)))
            (should-not (equal (funcall bytes) original))
            ;; The report shows why: the signature no longer matches the bytes.
            (let (signatures)
              (vellumory--rpc "signatures" nil (lambda (reply) (setq signatures (alist-get 'result reply))))
              (should (vellumory-test--wait (lambda () signatures)))
              (with-temp-buffer
                (vellumory--info-signatures signatures)
                (setq info (buffer-string))))
            (should (string-match-p "Signatures (1)" info))
            (should (string-match-p "Vellumory Test Signer" info))
            (should (string-match-p "Integrity +broken" info))
            (vellumory-undo)
            (should (vellumory-test--wait (lambda () (equal (funcall bytes) original)) 20))
            ;; The reader, and so the worker answering, has reopened the restored file.
            (should (vellumory-test--wait (lambda () (equal vellumory--hash opened)) 20))
            (let (signatures)
              (vellumory--rpc "signatures" nil (lambda (reply) (setq signatures (alist-get 'result reply))))
              (should (vellumory-test--wait (lambda () signatures)))
              (with-temp-buffer
                (vellumory--info-signatures signatures)
                (should (string-match-p "Integrity +intact" (buffer-string)))
                (should (string-match-p "not trusted: self-signed certificate" (buffer-string))))))
          (kill-buffer reader))
      (delete-directory directory t))))

(ert-deftest vellumory-dired-edit-asks-once-about-signed-documents ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (fixture (getenv "VELLUMORY_SIGNED_FIXTURE"))
         (plain (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-signed-batch-" t))
         (signed (expand-file-name "signed.pdf" directory))
         (other (expand-file-name "plain.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-program program)
         (bytes (lambda (file) (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally file)
                                                 (buffer-string))))
         (rows (lambda () (and (get-buffer "*Vellumory batch*")
                               (with-current-buffer "*Vellumory batch*" tabulated-list-entries)))))
    (skip-unless (and program fixture plain))
    (copy-file (expand-file-name "signed.pdf" fixture) signed)
    (copy-file plain other)
    (set-file-modes signed #o644)
    (set-file-modes other #o644)
    (unwind-protect
        (let ((original (funcall bytes signed)) (before (funcall bytes other)) asked)
          (when (get-buffer "*Vellumory batch*") (kill-buffer "*Vellumory batch*"))
          ;; Declined: the signed one is left alone, the other is edited.
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (push prompt asked) nil))
                    ((symbol-function 'display-buffer) #'ignore))
            (vellumory-dired-edit "Compress losslessly" (list signed other) '((op . "linearize")))
            (should (vellumory-test--wait (lambda () (= (length (funcall rows)) 2)) 60)))
          (should (= (length asked) 1))
          (should (string-match-p "One of the documents is digitally signed (signed\\.pdf)" (car asked)))
          (should (equal (funcall bytes signed) original))
          (should-not (equal (funcall bytes other) before))
          (should (equal (aref (cadr (assoc signed (funcall rows))) 1) "left alone: digitally signed")))
      (when (get-buffer "*Vellumory batch*") (kill-buffer "*Vellumory batch*"))
      (delete-directory directory t))))

(defvar vellumory-form-test--hash nil)
(ert-deftest vellumory-form-fill-in-the-form-buffer ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (fixture (getenv "VELLUMORY_FORM_FIXTURE"))
         (directory (make-temp-file "vellumory-form-" t))
         (file (expand-file-name "form.pdf" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program))
    (skip-unless (and program fixture))
    (copy-file (expand-file-name "form.pdf" fixture) file)
    (set-file-modes file #o644)
    (unwind-protect
        (let ((reader (vellumory-open file t)) form)
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (vellumory-fill-form)
            (should (vellumory-test--wait
                     (lambda () (and (setq form (get-buffer "*Form: form.pdf*"))
                                     (buffer-local-value 'vellumory-form--fields form))))))
          (with-current-buffer form
            (let ((go (lambda (name) (goto-char (point-min))
                        (text-property-search-forward 'vellumory-form-field name #'equal))))
              (should (string-match-p "Reference (\\(.*\\)) \\[read-only\\]\\|reference \\[read-only\\]" (buffer-string)))
              ;; Values are typed after the labels; read-only fields refuse.
              (funcall go "fullname") (insert "Ada Lovelace")
              (funcall go "agree") (delete-region (point) (line-end-position)) (insert "yes")
              (funcall go "colour") (insert "green")
              (funcall go "reference") (should-error (insert "x") :type 'text-read-only)
              ;; A value that is not a choice is refused before anything runs.
              (save-excursion (funcall go "colour") (delete-region (point) (line-end-position)) (insert "purple"))
              (should-error (vellumory-form--operation vellumory-form--fields (vellumory-form--values))
                            :type 'user-error)
              (save-excursion (funcall go "colour") (delete-region (point) (line-end-position)) (insert "green"))
              (let ((operation (vellumory-form--operation vellumory-form--fields (vellumory-form--values))))
                (should (equal (gethash "colour" (alist-get 'values operation)) "Green"))
                (should (equal (gethash "agree" (alist-get 'values operation)) "Yes"))
                (should-not (gethash "reference" (alist-get 'values operation))))
              (cl-letf (((symbol-function 'quit-window) #'ignore))
                (with-current-buffer reader (setq-local vellumory-form-test--hash vellumory--hash))
                (vellumory-form-commit))))
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () (not (equal vellumory-form-test--hash vellumory--hash))) 20))
            (let (fields)
              (vellumory--rpc "form-fields" nil (lambda (reply) (setq fields (alist-get 'result reply))))
              (should (vellumory-test--wait (lambda () fields)))
              (let ((value (lambda (name) (alist-get 'value (seq-find (lambda (f) (equal (alist-get 'name f) name))
                                                                        fields)))))
                (should (equal (funcall value "fullname") "Ada Lovelace"))
                (should (equal (funcall value "agree") "Yes"))
                (should (equal (funcall value "colour") "Green"))
                (should (equal (funcall value "reference") "R-17")))))
          (kill-buffer form)
          (kill-buffer reader))
      (delete-directory directory t))))

(ert-deftest vellumory-form-click-to-fill-hit-testing-and-values ()
  (with-temp-buffer
    (setq vellumory--hash "h" vellumory--pages [((width . 612) (height . 792))]
          vellumory--form-fields
          (cons "h" (vector '((name . "fullname") (type . "text") (value . "") (page . 0) (rect . [180 124 352 138]))
                            '((name . "agree") (type . "checkbox") (value . "Off") (page . 0) (rect . [180 140 190 150])
                              (states . ["Yes"]))
                            '((name . "colour") (type . "combobox") (value . "") (page . 0) (rect . [180 160 230 172])
                              (options . ["Red" "Green" "Blue"]))
                            '((name . "reference") (type . "text") (value . "R-17") (read_only . t) (page . 0)
                              (rect . [180 180 260 192])))))
    (should (equal (alist-get 'name (vellumory--form-field-at 0 200 130)) "fullname"))
    (should-not (vellumory--form-field-at 0 100 130))
    (should-not (vellumory--form-field-at 1 200 130))
    (let (edits)
      (cl-letf (((symbol-function 'vellumory--edit) (lambda (op) (push op edits)))
                ((symbol-function 'read-string) (lambda (&rest _) "Ada"))
                ((symbol-function 'completing-read)
                 (lambda (_prompt choices &rest _) (should (equal choices '("Red" "Green" "Blue"))) "Blue")))
        ;; A checkbox toggles without asking.
        (vellumory-fill-field (vellumory--form-field-at 0 185 145))
        (vellumory-fill-field (vellumory--form-field-at 0 200 130))
        (vellumory-fill-field (vellumory--form-field-at 0 200 165))
        (should-error (vellumory-fill-field (vellumory--form-field-at 0 200 185)) :type 'user-error))
      (setq edits (nreverse edits))
      (should (equal (gethash "agree" (alist-get 'values (nth 0 edits))) "Yes"))
      (should (equal (gethash "fullname" (alist-get 'values (nth 1 edits))) "Ada"))
      (should (equal (gethash "colour" (alist-get 'values (nth 2 edits))) "Blue")))))

(ert-deftest vellumory-clicks-inside-image-map-areas-are-bound ()
  "A click inside a link, annotation or form field area arrives prefixed with
the area's id; each must reach the reader's mouse commands."
  (with-temp-buffer
    (vellumory-mode)
    (dolist (area vellumory--map-areas)
      (should (eq (key-binding (vector area 'down-mouse-1)) 'vellumory-mouse-press))
      (should (eq (key-binding (vector area 'double-mouse-1)) 'vellumory-mouse-select-word))
      (should (eq (key-binding (vector area 'wheel-down)) 'vellumory-wheel))
      (should (eq (key-binding (vector area 'C-mouse-1)) 'vellumory-sync-backward))
      ;; The right-click menu too: a link's, an annotation's.
      (should (eq (key-binding (vector area 'down-mouse-3)) 'vellumory-context-menu))
      (should (eq (key-binding (vector area 'mouse-3)) 'ignore)))))

(ert-deftest vellumory-opens-as-the-document-asks ()
  "/PageLayout chooses the spread unless the user set one; /PageMode is kept
for the sidebar; the option turns both off."
  (with-temp-buffer
    (let ((vellumory-spread nil) (vellumory-follow-document-display t))
      (vellumory--follow-document-display '((page_layout . "TwoColumnRight") (page_mode . "UseOutlines")))
      (should (eq vellumory--spread 'book))
      (should (equal vellumory--page-mode "UseOutlines"))
      (vellumory--follow-document-display '((page_layout . "TwoPageLeft") (page_mode . "")))
      (should (eq vellumory--spread 'pairs))
      ;; Two pages at a time, not in columns: the book view.
      (should vellumory--book-view)
      (should-not vellumory--rtl)
      (vellumory--leave-book-view)
      (vellumory--follow-document-display '((page_layout . "SinglePage") (page_mode . "UseNone")
                                            (reading_direction . "R2L")))
      (should-not vellumory--book-view)
      (should vellumory--rtl)
      (should-not vellumory--spread))
    (let ((vellumory-spread 'pairs) (vellumory-follow-document-display t))
      (setq vellumory--spread 'pairs)
      (vellumory--follow-document-display '((page_layout . "TwoColumnRight")))
      (should (eq vellumory--spread 'pairs)))
    (let ((vellumory-spread nil) (vellumory-follow-document-display nil))
      (setq vellumory--spread nil vellumory--page-mode nil)
      (vellumory--follow-document-display '((page_layout . "TwoColumnRight") (page_mode . "UseOutlines")))
      (should-not vellumory--spread)
      (should-not vellumory--page-mode))))

(defmacro vellumory-test--presenting (pages &rest body)
  "Run BODY in a presentation buffer of a reader with PAGES; drawing is stubbed."
  (declare (indent 1))
  `(let ((source (generate-new-buffer " *presented*")) (shown 0) (quit 0))
     (unwind-protect
         (with-temp-buffer
           (with-current-buffer source (setq vellumory--pages ,pages))
           (setq vellumory-present--source source)
           (cl-letf (((symbol-function 'vellumory-present--show) (lambda () (cl-incf shown)))
                     ((symbol-function 'vellumory-present-quit) (lambda () (interactive) (cl-incf quit))))
             ,@body))
       (kill-buffer source))))

(ert-deftest vellumory-present-fits-and-centres-pages ()
  (vellumory-test--presenting [((width . 612) (height . 792)) ((width . 792) (height . 612))]
    (should (equal (vellumory-present--geometry 0 1920 1080) '(835 1080 542 0)))
    (should (equal (vellumory-present--geometry 1 1920 1080) '(1398 1080 261 0)))
    (should (equal (vellumory-present--geometry 1 1024 768) '(994 768 15 0)))
    (should (equal (vellumory-present--geometry 0 600 1200) '(600 776 0 212)))))

(ert-deftest vellumory-present-pages-screens-and-typed-numbers ()
  (vellumory-test--presenting [((width . 612) (height . 792)) ((width . 612) (height . 792))
                               ((width . 612) (height . 792))]
    (vellumory-present--go 0)
    (vellumory-present-next)
    (should (and (= vellumory-present--page 1) (eq vellumory-present--state 'normal)))
    (vellumory-present-last)
    (should (= vellumory-present--page 2))
    ;; Past the last page the end screen, then leaving.
    (vellumory-present-next)
    (should (and (eq vellumory-present--state 'end) (= vellumory-present--page 2)))
    (vellumory-present-previous)
    (should (and (eq vellumory-present--state 'normal) (= vellumory-present--page 2)))
    (vellumory-present-next)
    (vellumory-present-next)
    (should (= quit 1))
    (vellumory-present-first)
    (vellumory-present-previous)
    (should (= vellumory-present--page 0))
    ;; Black and white screens toggle; a page key returns to the same page.
    (vellumory-present-black)
    (should (eq vellumory-present--state 'black))
    (vellumory-present-black)
    (should (eq vellumory-present--state 'normal))
    (vellumory-present-white)
    (vellumory-present-next)
    (should (and (eq vellumory-present--state 'normal) (= vellumory-present--page 0)))
    ;; Digits, a correction and RET jump; an impossible number does not.
    (dolist (key '(?3 ?1))
      (let ((last-command-event key)) (vellumory-present-digit)))
    (vellumory-present-backspace)
    (should (equal vellumory-present--digits "3"))
    (vellumory-present-return)
    (should (= vellumory-present--page 2))
    (let ((last-command-event ?9)) (vellumory-present-digit))
    (vellumory-present-return)
    (should (and (= vellumory-present--page 2) (equal vellumory-present--digits "")))
    (should (> shown 10))))

(ert-deftest vellumory-present-follows-page-durations ()
  (vellumory-test--presenting [((width . 612) (height . 792)) ((width . 612) (height . 792))]
    (let (timers)
      (cl-letf (((symbol-function 'run-at-time) (lambda (seconds &rest _) (push seconds timers) 'timer)))
        (setq vellumory-present--info '((0 (duration . 2.5)) (1 (duration))))
        (vellumory-present--arm-duration 0 vellumory-present--generation)
        (vellumory-present--arm-duration 1 vellumory-present--generation)
        ;; A page changed meanwhile: its old /Dur no longer applies.
        (vellumory-present--arm-duration 0 (1- vellumory-present--generation))
        (let ((vellumory-present-follow-durations nil))
          (vellumory-present--arm-duration 0 vellumory-present--generation)))
      (should (equal timers '(2.5))))))

(ert-deftest vellumory-sidebar-tabs-show-views-and-availability ()
  "The sidebar's header names both views: the current one marked, the other a
button; Contents is disabled, with the reason, when the document has none."
  (let ((source (generate-new-buffer " *reader*")))
    (unwind-protect
        (with-temp-buffer
          (vellumory-thumbnails-mode)
          (setq vellumory--thumbnail-source source)
          (cl-flet ((tab (name) (let* ((line (vellumory--sidebar-tabs 'pages "RET visit"))
                                       (start (string-search name line)))
                                  (text-properties-at start line))))
            (with-current-buffer source (setq vellumory--outline [] vellumory--navigation-state 'ready))
            (should (memq 'bold (flatten-tree (plist-get (tab "Pages") 'face))))
            (should-not (plist-get (tab "Contents") 'keymap))
            (should (string-match-p "no contents" (plist-get (tab "Contents") 'help-echo)))
            (with-current-buffer source (setq vellumory--navigation-state 'loading))
            (should (string-match-p "loading" (plist-get (tab "Contents") 'help-echo)))
            (with-current-buffer source
              (setq vellumory--outline [((title . "Reading") (page . 0))] vellumory--navigation-state 'ready))
            (should (eq (plist-get (tab "Contents") 'keymap) vellumory--sidebar-tab-map))
            (should (eq (lookup-key vellumory--sidebar-tab-map [header-line mouse-1]) 'vellumory-sidebar-switch))
            (should (string-match-p "s switch" (vellumory--sidebar-tabs 'pages "RET visit")))))
      (kill-buffer source))))

(ert-deftest vellumory-evil-snipe-is-off-where-its-keys-are-bound ()
  "A view that binds a key evil-snipe takes is on the list that turns it off.
Keys a view inherits are its parent mode's, which evil-snipe knows."
  (skip-unless (require 'evil nil t))
  (require 'vellumory-evil)
  (pcase-dolist (`(,feature . ,map) vellumory-evil--views)
    (require feature)
    (dolist (key '("s" "S" "f" "F" "t" "T"))
      (when-let* ((command (keymap-lookup (symbol-value map) key))
                  ((commandp command))
                  ((not (eq command (when-let* ((parent (keymap-parent (symbol-value map))))
                                      (keymap-lookup parent key))))))
        (ert-info ((format "%s in %s" key map))
          (should (memq (intern (string-remove-suffix "-map" (symbol-name map)))
                        vellumory-evil--snipe-free-modes)))))))

(ert-deftest vellumory-evil-snipe-leaves-document-keys-alone ()
  "Under Doom's evil-snipe, s f t in a document are Vellumory's."
  (skip-unless (require 'evil-snipe nil t))
  (dolist (mode '(vellumory-mode vellumory-thumbnails-mode vellumory-outline-mode))
    (should (memq mode evil-snipe-disabled-modes))))

(ert-deftest vellumory-present-transitions-are-slices-of-both-pages ()
  "Each drawn /Trans style is rows of slices of the old and new page that
cover the page exactly at every moment; other styles cut."
  (cl-flet ((at (style p &rest more) (vellumory-present--compose `((style . ,style) ,@more) p 100 50)))
    (should (equal (at "Wipe" 0.5) '(((new 0 0 50 50) (old 50 0 50 50)))))
    (should (equal (at "Wipe" 1.0) '(((new 0 0 100 50)))))
    (should (equal (at "Push" 0.25) '(((new 75 0 25 50) (old 0 0 75 50)))))
    (should (equal (at "Uncover" 0.5 '(direction . 270)) '(((new 0 0 100 25)) ((old 0 0 100 25)))))
    (should (equal (at "Cover" 0.5 '(direction . 180)) '(((old 0 0 50 50) (new 0 0 50 50)))))
    (should (equal (at "Split" 0.5 '(dimension . "V") '(motion . "O"))
                   '(((old 0 0 25 50) (new 25 0 50 50) (old 75 0 25 50)))))
    (should (equal (at "Split" 0.5) '(((new 0 0 100 12)) ((old 0 12 100 26)) ((new 0 38 100 12)))))
    (should (equal (at "Box" 0.5 '(motion . "O"))
                   '(((old 0 0 100 12)) ((old 0 12 25 25) (new 25 12 50 25) (old 75 12 25 25))
                     ((old 0 37 100 13)))))
    (should (equal (length (at "Blinds" 0.0)) vellumory-present--blinds))
    (should-not (at "Dissolve" 0.5))
    (should-not (at "R" 0.5))
    ;; Every frame tiles the page: rows as wide as it, as tall together.
    (dolist (style '("Wipe" "Push" "Cover" "Uncover" "Split" "Box" "Blinds"))
      (dolist (more '(nil ((direction . 90)) ((direction . 180)) ((direction . 270)) ((direction . "None"))
                      ((dimension . "V")) ((motion . "O")) ((dimension . "V") (motion . "O"))))
        (dolist (p '(0.0 0.13 0.5 0.77 1.0))
          (let ((rows (apply #'at style p more)))
            (should (= (apply #'+ (mapcar (lambda (row) (nth 4 (car row))) rows)) 50))
            (dolist (row rows)
              (should (= (apply #'+ (mapcar (lambda (s) (nth 3 s)) row)) 100))
              (should (cl-every (lambda (s) (= (nth 4 s) (nth 4 (car row)))) row))
              (dolist (s row)
                (should (and (<= 0 (nth 1 s)) (<= (+ (nth 1 s) (nth 3 s)) 100)
                             (<= 0 (nth 2 s)) (<= (+ (nth 2 s) (nth 4 s)) 50)))))))))))

(ert-deftest vellumory-present-transition-only-between-equal-pages ()
  (vellumory-test--presenting [((width . 612) (height . 792)) ((width . 612) (height . 792))
                               ((width . 792) (height . 612))]
    (let ((wipe '((style . "Wipe") (duration . 0.4))))
      (cl-letf (((symbol-function 'vellumory-present--fit)
                 (lambda (page) (if (= page 2) '(800 618 0 30) '(500 647 150 0)))))
        (setq vellumory-present--info `((1 (transition . ,wipe)) (2 (transition . ,wipe))
                                        (0 (transition)))
              vellumory-present--shown '(0 image 500 647))
        (should (equal (vellumory-present--transition-to 1) wipe))
        ;; A page of another size, the page shown, no /Trans, or the option off: a cut.
        (should-not (vellumory-present--transition-to 2))
        (should-not (vellumory-present--transition-to 0))
        (setq vellumory-present--shown '(2 image 800 618))
        (should-not (vellumory-present--transition-to 0))
        (setq vellumory-present--shown '(0 image 500 647))
        (let ((vellumory-present-transitions nil)) (should-not (vellumory-present--transition-to 1)))
        ;; Blended styles are drawn too; a style not drawn cuts.
        (setf (alist-get 1 vellumory-present--info) '((transition (style . "Dissolve"))))
        (should (vellumory-present--transition-to 1))
        (setf (alist-get 1 vellumory-present--info) '((transition (style . "R"))))
        (should-not (vellumory-present--transition-to 1))))))

(defun vellumory-test--line (block y text)
  "A line of TEXT at Y in BLOCK as the worker reports it: 5 points a character from x 10."
  `((block . ,block) (box . [10 ,(- y 5) ,(+ 10 (* 5 (length text))) ,(+ y 5)])
    (chars . ,(vconcat (cl-loop for c across text for i from 0
                                collect (vector (string c) (+ 10 (* 5 i)) y (+ 15 (* 5 i)) y))))))

(defmacro vellumory-test--with-caret (&rest body)
  "BODY with two pages of known text, drawing and scrolling stubbed; `selected'
holds the endpoints of the last selection asked for."
  (declare (indent 0))
  `(with-temp-buffer
     (let ((table (make-hash-table :test #'eql)) selected)
       (puthash 0 (vector (vellumory-test--line 0 105 "Hello world") (vellumory-test--line 0 117 "foo, bar")
                          (vellumory-test--line 1 145 "Next"))
                table)
       (puthash 1 (vector (vellumory-test--line 0 105 "Page two")) table)
       (setq vellumory--hash "h" vellumory--pages [((width . 612) (height . 792)) ((width . 612) (height . 792))]
             vellumory--chars (cons "h" table))
       (cl-letf (((symbol-function 'vellumory--refresh) #'ignore)
                 ((symbol-function 'vellumory-caret--reveal) #'ignore)
                 ((symbol-function 'vellumory--select-range)
                  (lambda (start end _mode _callback) (setq selected (list start end)))))
         ,@body))))

(ert-deftest vellumory-caret-moves-by-character-word-line-and-block ()
  (vellumory-test--with-caret
    (cl-flet ((at (pos) (setq vellumory-caret--pos pos))
              (is (pos) (should (equal vellumory-caret--pos pos))))
      ;; Characters: a line's end is a stop, then the next line.
      (at '(0 0 10)) (vellumory-caret-forward-char) (is '(0 0 11))
      (vellumory-caret-forward-char) (is '(0 1 0))
      (vellumory-caret-backward-char) (is '(0 0 11))
      ;; Words as evil's w b e: punctuation is a word of its own.
      (at '(0 0 0)) (vellumory-caret-forward-word) (is '(0 0 6))
      (vellumory-caret-forward-word) (is '(0 1 0))
      (vellumory-caret-forward-word) (is '(0 1 3))
      (vellumory-caret-forward-word) (is '(0 1 5))
      (vellumory-caret-backward-word) (is '(0 1 3))
      (vellumory-caret-backward-word) (is '(0 1 0))
      (vellumory-caret-backward-word) (is '(0 0 6))
      (at '(0 0 0)) (vellumory-caret-end-of-word) (is '(0 0 4))
      (vellumory-caret-line-end) (is '(0 0 11))
      (vellumory-caret-line-start) (is '(0 0 0))
      ;; Lines keep the column, past a short line and onto the next page.
      (at '(0 0 7)) (vellumory-caret-next-line) (is '(0 1 7))
      (vellumory-caret-next-line) (is '(0 2 4))
      (vellumory-caret-next-line) (is '(1 0 7))
      (vellumory-caret-previous-line) (is '(0 2 4))
      (vellumory-caret-forward-char) (should-not vellumory-caret--goal)
      ;; Blocks.
      (at '(0 0 3)) (vellumory-caret-next-block) (is '(0 2 0))
      (vellumory-caret-next-block) (is '(1 0 0))
      (at '(0 1 4)) (vellumory-caret-previous-block) (is '(0 0 0))
      (at '(0 2 0)) (vellumory-caret-previous-block) (is '(0 0 0))
      ;; The end of the document.
      (at '(1 0 8)) (should-error (vellumory-caret-forward-char) :type 'user-error))))

(ert-deftest vellumory-caret-selects-inclusively-by-characters-and-lines ()
  (vellumory-test--with-caret
    (setq vellumory-caret-mode t vellumory-caret--pos '(0 0 6))
    (vellumory-caret-toggle-selection)
    (should (equal vellumory-caret--anchor '(0 0 6)))
    ;; The caret's own character is included, either way round.
    (vellumory-caret--move '(0 1 2))
    (should (equal selected '((0 40 105) (0 25 117))))
    (setq vellumory-caret--anchor '(0 1 2) vellumory-caret--pos '(0 0 6))
    (vellumory-caret--select)
    (should (equal selected '((0 40 105) (0 25 117))))
    ;; Whole lines.
    (vellumory-caret-toggle-line-selection)
    (should (eq vellumory-caret--unit 'lines))
    (should (equal selected '((0 10 105) (0 50 117))))
    ;; v turns a line selection into a character one; again, it ends it.
    (vellumory-caret-toggle-selection)
    (should (and vellumory-caret--anchor (eq vellumory-caret--unit 'chars)))
    (vellumory-caret-toggle-selection)
    (should-not vellumory-caret--anchor)
    ;; o swaps the ends.
    (setq vellumory-caret--anchor '(0 0 0) vellumory-caret--pos '(0 0 4))
    (vellumory-caret-exchange)
    (should (equal (list vellumory-caret--anchor vellumory-caret--pos) '((0 0 4) (0 0 0))))))

(ert-deftest vellumory-caret-bar-and-click-placement ()
  (vellumory-test--with-caret
    (setq vellumory-caret-mode t vellumory-caret--pos '(0 0 2))
    (cl-letf (((symbol-function 'vellumory--points-per-pixel) (lambda (_) 0.5)))
      (should (equal (vellumory--caret-quads 0) (list (vellumory--rect-quad 19.625 100 20.375 110)))))
    (should-not (vellumory--caret-quads 1))
    (vellumory-caret--place-at 0 33 118)
    (should (equal vellumory-caret--pos '(0 1 5)))
    ;; Shifted motions select as they go.
    (setq vellumory-caret--anchor nil)
    (funcall (lookup-key vellumory-caret-mode-map (kbd "S-<right>")))
    (should (equal vellumory-caret--anchor '(0 1 5)))
    (should (equal vellumory-caret--pos '(0 1 6)))))

(ert-deftest vellumory-caret-state-in-the-header-line ()
  "The header line says caret, visual or visual line, with the keys to go on."
  (vellumory-test--with-caret
    (should (equal (vellumory-caret--indicator) ""))
    (setq vellumory-caret-mode t vellumory-caret--pos '(0 0 0))
    (should (string-match-p "CARET.*v select" (vellumory-caret--indicator)))
    (vellumory-caret-toggle-selection)
    (should (string-match-p "VISUAL .*y copy" (vellumory-caret--indicator)))
    (vellumory-caret-toggle-line-selection)
    (should (string-match-p "VISUAL LINE" (vellumory-caret--indicator)))))

(ert-deftest vellumory-consult-line-candidates-preview-and-choice ()
  "Every line is a candidate carrying its page; moving shows the page, leaving
returns, choosing shows the line highlighted."
  (cl-letf (((symbol-function 'vellumory--page-description) (lambda (page) (format "p%d" (1+ page)))))
    (let ((lines (vellumory--document-lines ["Title\n\nFirst line  \n" "Second page\nlast"])))
      (should (equal (mapcar #'vellumory--line-of lines)
                     '((0 . "Title") (0 . "First line") (1 . "Second page") (1 . "last"))))
      (should (string-match-p "\\`p2 +Second page\\'" (substring-no-properties (nth 2 lines))))
      (with-temp-buffer
        (let (moves shown)
          (cl-letf (((symbol-function 'vellumory--restore-position) (lambda (position &rest _) (push position moves)))
                    ((symbol-function 'vellumory--refresh) #'ignore)
                    ((symbol-function 'vellumory-search-clear) #'ignore)
                    ((symbol-function 'vellumory--search-begin)
                     (lambda (query sensitive origin) (setq shown (list query sensitive origin)))))
            (let ((state (vellumory--line-preview (current-buffer) '((page . 7) (y . 3.0)))))
              (funcall state 'preview (nth 2 lines))
              (should (equal (car moves) '((page . 1) (y . 0))))
              (funcall state 'exit nil)
              (should (equal (car moves) '((page . 7) (y . 3.0))))
              (funcall state 'return (nth 1 lines))
              (should (equal shown '("First line" t ((page . 0) (y . 0))))))))))))

(defvar consult--narrow)

(ert-deftest vellumory-consult-heading-candidates-preview-and-choice ()
  "Headings by their path of titles, with level and page label; moving shows
each place, leaving returns, choosing follows the entry.  Without consult it
is the plain completion."
  (with-temp-buffer
    (setq major-mode 'vellumory-mode vellumory--outline (vellumory-test--navigation-data)
          vellumory--labels ["i" "Ch-1" "Ch-2"] vellumory--pages [nil nil nil] vellumory--hash "h"
          vellumory--navigation-state 'ready)
    (cl-letf (((symbol-function 'consult--tofu-encode) (lambda (n) (string (+ #x100000 n))))
              ((symbol-function 'consult--annotate-align) (lambda (_candidate annotation) annotation)))
      (let* ((candidates (vellumory--heading-candidates))
             (entry (lambda (n) (get-text-property 0 'vellumory-heading (nth n candidates)))))
        (should (equal (mapcar (lambda (candidate) (substring-no-properties candidate 0 -1)) candidates)
                       '("Chapter One" "Chapter One/Section" "Chapter One/Section" "Resources" "Resources/Website")))
        ;; Equal paths stay apart, by their hidden suffix.
        (should (= (length (delete-dups (copy-sequence candidates))) 5))
        (should (equal (mapcar (lambda (c) (get-text-property 0 'vellumory-heading-level c)) candidates)
                       '(1 2 2 1 2)))
        (should (eq (get-text-property 0 'face (nth 1 candidates)) 'outline-1))
        (should (eq (get-text-property (length "Chapter One/") 'face (nth 1 candidates)) 'outline-2))
        (should (equal (funcall entry 2) (aref vellumory--outline 2)))
        ;; Page labels come from the document's buffer, not the minibuffer's.
        (should (equal (with-temp-buffer (mapcar #'vellumory--heading-annotation candidates))
                       '("i (1)" "Ch-1 (2)" "Ch-2 (3)" "" "https://lean-lang.org/")))
        (let (moves followed)
          (cl-letf (((symbol-function 'vellumory--restore-position) (lambda (position &rest _) (push position moves)))
                    ((symbol-function 'vellumory--refresh) #'ignore)
                    ((symbol-function 'vellumory--follow-outline)
                     (lambda (source hash chosen) (setq followed (list source hash chosen)))))
            (let ((state (vellumory--heading-preview (current-buffer) '((page . 7) (y . 3.0)))))
              (funcall state 'preview (funcall entry 2))
              (should (equal (car moves) '((page . 2) (y . 120))))
              ;; A link has no place in the document: the view stays where it was.
              (funcall state 'preview (funcall entry 4))
              (should (equal (car moves) '((page . 7) (y . 3.0))))
              (funcall state 'preview (funcall entry 1))
              (funcall state 'exit nil)
              (should (equal (car moves) '((page . 7) (y . 3.0))))
              (funcall state 'return (funcall entry 2))
              (should (equal followed (list (current-buffer) "h" (funcall entry 2)))))))
        (let ((require (symbol-function 'require)) options plain)
          (cl-letf (((symbol-function 'require)
                     (lambda (feature &rest rest) (or (eq feature 'consult) (apply require feature rest))))
                    ((symbol-function 'consult--read) (lambda (&rest arguments) (setq options arguments) nil))
                    ((symbol-function 'vellumory--reading-position) (lambda (&rest _) '((page . 0) (y . 0)))))
            (vellumory-consult-heading 2))
          (should (= (length (car options)) 5))
          (should (eq (plist-get (cdr options) :initial-narrow) ?2))
          (let ((consult--narrow ?1)
                (predicate (plist-get (plist-get (cdr options) :narrow) :predicate)))
            (should (equal (mapcar (lambda (c) (substring-no-properties c 0 -1)) (seq-filter predicate (car options)))
                           '("Chapter One" "Resources"))))
          (cl-letf (((symbol-function 'require)
                     (lambda (feature &rest rest) (unless (eq feature 'consult) (apply require feature rest))))
                    ((symbol-function 'vellumory-goto-heading) (lambda () (setq plain t))))
            (vellumory-consult-heading))
          (should plain))))))

(ert-deftest vellumory-consult-heading-multi-across-documents ()
  "Headings of every open document, grouped by it; a preview shows another
document in the window, leaving puts back the window's document, its place
and what the others remembered; choosing switches to the document."
  (let* ((window (selected-window)) (before (window-buffer window))
         (a (generate-new-buffer "a.pdf")) (b (generate-new-buffer "b.pdf")) moves followed)
    (unwind-protect
        (progn
          (dolist (buffer (list a b))
            (with-current-buffer buffer
              (setq major-mode 'vellumory-mode vellumory--outline (vellumory-test--navigation-data)
                    vellumory--labels ["i" "Ch-1" "Ch-2"] vellumory--pages [nil nil nil]
                    vellumory--hash (buffer-name) vellumory--navigation-state 'ready
                    vellumory--window-positions nil)))
          (with-current-buffer b
            (insert (make-string 400 ?x))
            (setq vellumory--window-positions (list (cons window (cons '((page . 5)) '(1 . 1))))
                  vellumory--last-position '((page . 6))))
          ;; The start Emacs keeps for b, from a window that showed it.
          (set-window-buffer window b)
          (set-window-start window 120)
          (set-window-buffer window a)
          (cl-letf (((symbol-function 'consult--tofu-encode) (lambda (n) (string (+ #x100000 n))))
                    ((symbol-function 'vellumory--reading-position)
                     (lambda (&rest _) (if (eq (current-buffer) a) '((page . 9)) '((page . 4)))))
                    ((symbol-function 'vellumory--restore-position)
                     (lambda (position &optional into)
                       ;; As the real one records the window's place, and the
                       ;; refresh after it the reading place; it moves the start.
                       (setf (alist-get into vellumory--window-positions) (cons position (quote (1 . 1))))
                       (setq vellumory--last-position position)
                       (set-window-start into (point-max))
                       (push (list (buffer-name) position) moves)))
                    ((symbol-function 'vellumory--refresh) #'ignore)
                    ((symbol-function 'vellumory--follow-outline)
                     (lambda (buffer hash entry) (setq followed (list buffer hash entry (window-buffer window))))))
            (let* ((candidates (with-current-buffer b (vellumory--heading-candidates t)))
                   (target (lambda (n) (get-text-property 0 'vellumory-heading-target (nth n candidates)))))
              (should (string-prefix-p "b.pdf Chapter One/Section" (nth 1 candidates)))
              (should (equal (vellumory--heading-group (nth 1 candidates) nil) "b.pdf"))
              (should (equal (substring-no-properties (vellumory--heading-group (nth 1 candidates) t) 0 -1)
                             "Chapter One/Section"))
              (should (equal (funcall target 2) (cons b (cons "b.pdf" (aref (buffer-local-value (quote vellumory--outline) b) 2)))))
              (let ((state (vellumory--headings-preview window))
                    (of-a (with-current-buffer a
                            (get-text-property 0 'vellumory-heading-target (nth 1 (vellumory--heading-candidates t))))))
                (funcall state 'preview (funcall target 2))
                (should (eq (window-buffer window) b))
                (should (equal (car moves) '("b.pdf" ((page . 2) (y . 120)))))
                (funcall state 'preview of-a)
                (should (eq (window-buffer window) a))
                (funcall state 'exit nil)
                (should (eq (window-buffer window) a))
                ;; a back where it was read, b remembering the window as before.
                (should (equal (car moves) '("a.pdf" ((page . 9)))))
                (should (equal (buffer-local-value (quote vellumory--window-positions) b)
                               (list (cons window (cons (quote ((page . 5))) (quote (1 . 1)))))))
                (should (equal (buffer-local-value (quote vellumory--last-position) b) (quote ((page . 6)))))
                ;; b shows from the start it had before the preview.
                (set-window-buffer window b)
                (should (= (window-start window) 120))
                (set-window-buffer window a)
                (funcall state 'return (funcall target 2))
                (should (equal followed (list b "b.pdf" (aref (buffer-local-value (quote vellumory--outline) b) 2) b)))))))
      (set-window-buffer window before)
      (kill-buffer a)
      (kill-buffer b))))

(ert-deftest vellumory-embark-targets-selection-or-page ()
  (with-temp-buffer
    (setq major-mode 'vellumory-mode vellumory--current-page 4)
    (cl-letf (((symbol-function 'vellumory-selection-text) (lambda () nil)))
      (should (equal (vellumory-embark-target) '(vellumory-page "5"))))
    (cl-letf (((symbol-function 'vellumory-selection-text) (lambda () "chosen words")))
      (should (equal (vellumory-embark-target) '(vellumory-text "chosen words")))))
  (with-temp-buffer (should-not (vellumory-embark-target)))
  (when (require 'embark nil t)
    (should (eq (car embark-target-finders) 'vellumory-embark-target))
    (should (eq (lookup-key vellumory-embark-page-map "x") 'vellumory-extract-pages))
    (should (eq (keymap-parent vellumory-embark-text-map) embark-general-map)))
  (when (require 'consult nil t)
    (should (memq 'vellumory-consult-source-documents consult-buffer-sources))))

(ert-deftest vellumory-bidi-reordering-only-for-right-to-left-labels ()
  "Pages are images: reordering is off, unless a page label is right to left."
  (dolist (case '((["i" "ii" "1" "Ch-2"] . nil) (["א" "ב"] . t) (["1" "صفحة ٢"] . t)))
    (with-temp-buffer
      (setq-local bidi-display-reordering t)
      (setq vellumory--hash "h")
      (cl-letf (((symbol-function 'vellumory--rpc)
                 (lambda (_method _params callback &rest _)
                   (funcall callback `((result (hash . "h") (outline . []) (labels . ,(car case)))))))
                ((symbol-function 'vellumory--update-outline-buffer) #'ignore)
                ((symbol-function 'vellumory--reset-thumbnails) #'ignore))
        (vellumory--load-navigation)
        (should (eq bidi-display-reordering (cdr case)))))))

(ert-deftest vellumory-one-worker-for-every-document ()
  "Requests name their document, replies return to the buffer that asked, and
leaving closes the document; the last one out stops the worker."
  (let* ((sent nil)
         (process (make-pipe-process :name "vellumory-test-worker" :noquery t))
         (vellumory--worker process)
         (a (generate-new-buffer " *doc-a*")) (b (generate-new-buffer " *doc-b*")))
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (_process string) (push (json-parse-string (string-trim string) :object-type 'alist) sent))))
          (clrhash vellumory--worker-callbacks)
          (dolist (spec (list (cons a 1) (cons b 2)))
            (with-current-buffer (car spec)
              (setq vellumory--process process vellumory--doc (cdr spec)
                    vellumory--inflight (make-hash-table :test #'eql))))
          (let (got-a got-b)
            (with-current-buffer a (vellumory--rpc "text" '((page . 0)) (lambda (r) (setq got-a (list (current-buffer) r)))))
            (with-current-buffer b (vellumory--rpc "links" '((page . 3)) (lambda (r) (setq got-b (current-buffer)))))
            (should (equal (mapcar (lambda (m) (alist-get 'doc (alist-get 'params m))) sent) '(2 1)))
            (should (equal (alist-get 'page (alist-get 'params (cadr sent))) 0))
            ;; Replies in any order reach their own buffers.
            (let ((ids (mapcar (lambda (m) (alist-get 'id m)) sent)))
              (vellumory--filter process (format "{\"id\":%d,\"result\":1}\n{\"id\":%d,\"result\":2}\n"
                                                 (car ids) (cadr ids))))
            (should (eq got-b b))
            (should (eq (car got-a) a))
            (should (equal (alist-get 'result (cadr got-a)) 2)))
          ;; hello and cancel name no document.
          (setq sent nil)
          (with-current-buffer a (vellumory--cancel '(5)))
          (should-not (assq 'doc (alist-get 'params (car sent))))
          ;; Leaving: a closes its document, b, the last, stops the worker.
          (setq sent nil)
          (with-current-buffer a (vellumory--leave-worker))
          (should (equal (alist-get 'method (car sent)) "close"))
          (should (equal (alist-get 'doc (alist-get 'params (car sent))) 1))
          (should (process-live-p process))
          (let (eof)
            (cl-letf (((symbol-function 'process-send-eof) (lambda (p) (setq eof p))))
              (with-current-buffer b (vellumory--leave-worker)))
            ;; The worker is asked to exit, so that it removes its rasters.
            (should (eq eof process))
            ;; and no new document joins it on its way out.
            (should-not vellumory--worker)))
      (when (process-live-p process) (delete-process process))
      (kill-buffer a) (kill-buffer b))))

(ert-deftest vellumory-missing-or-empty-documents-say-so ()
  "Not MuPDF's \"no objects found\": the file is missing, or empty."
  (should-error (vellumory-open "/nonexistent/vellumory/none.pdf") :type 'user-error)
  (with-temp-buffer
    (setq buffer-file-name "/nonexistent/vellumory/gone.pdf")
    (should (string-match-p "\\`No such file: " (vellumory--open-error "no objects found"))))
  (let ((empty (make-temp-file "vellumory-empty-" nil ".pdf")))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name empty vellumory--file empty)
          (should (equal (vellumory--open-error "no objects found") "The document is empty"))
          (with-temp-file empty (insert "%PDF-1.7\n"))
          (should (equal (vellumory--open-error "broken") "broken")))
      (delete-file empty))))

(ert-deftest vellumory-a-worker-exiting-leaves-the-next-ones-requests ()
  "The old worker's sentinel must not drop what a newer worker was asked."
  (let* ((old (make-pipe-process :name "vellumory-test-old" :noquery t))
         (new (make-pipe-process :name "vellumory-test-new" :noquery t))
         (vellumory--worker new)
         (a (generate-new-buffer " *on-old*")) (b (generate-new-buffer " *on-new*")))
    (unwind-protect
        (progn
          (clrhash vellumory--worker-callbacks)
          (with-current-buffer a (setq vellumory--process old vellumory--inflight (make-hash-table)))
          (with-current-buffer b (setq vellumory--process new vellumory--inflight (make-hash-table)))
          (puthash 1 (cons a #'ignore) vellumory--worker-callbacks)
          (puthash 2 (cons b #'ignore) vellumory--worker-callbacks)
          (delete-process old)
          (vellumory--sentinel old "killed\n")
          (should-not (gethash 1 vellumory--worker-callbacks))
          (should (gethash 2 vellumory--worker-callbacks))
          (should (eq vellumory--worker new))
          (should (string-prefix-p "Worker stopped" (buffer-local-value 'vellumory--status a))))
      (dolist (p (list old new)) (when (process-live-p p) (delete-process p)))
      (kill-buffer a) (kill-buffer b))))

(ert-deftest vellumory-validation-shows-checks-beyond-verapdf ()
  "Preflight findings appear under veraPDF's report, pages as buttons;
before an answer the section says it is checking."
  (with-temp-buffer
    (vellumory-validation-mode)
    (vellumory--validation-redraw)
    (should (string-match-p "Validating with veraPDF…" (buffer-string)))
    (should (string-match-p "Beyond veraPDF\nWhat breaks.*\nChecking…" (buffer-string)))
    (setq vellumory--preflight [])
    (vellumory--validation-redraw)
    (should (string-match-p "✓ Nothing found" (buffer-string)))
    (setq vellumory--preflight
          (vector '((severity . "error") (code . "broken-links") (message . "Links that lead nowhere.") (pages . [3 7]))
                  '((severity . "note") (code . "no-title") (message . "No title.") (pages . []))))
    (setq vellumory--validation-report
          '((profile . "PDF/A-2B") (compliant . t) (failed_rules . 0) (failed_checks . 0)
            (passed_rules . 10) (passed_checks . 99) (rules . [])))
    (vellumory--validation-redraw)
    (let ((text (buffer-string)))
      (should (< (string-search "COMPLIANT" text) (string-search "Beyond veraPDF" text)))
      (should (string-match-p "✗ Links that lead nowhere\\. p\\. 3 p\\. 7" text))
      (should (string-match-p "· No title\\." text)))
    (goto-char (point-min))
    (search-forward "p. 7")
    (let (jumped)
      (cl-letf (((symbol-function 'vellumory--validation-jump) (lambda (page) (setq jumped page))))
        (push-button (1- (point))))
      (should (= jumped 6)))))

(ert-deftest vellumory-validation-groups-identical-checks-and-sums-up ()
  (let ((checks (vector '((page . 0) (message . "DeviceRGB")) '((page . 0) (message . "DeviceRGB"))
                        '((page . 1) (message . "DeviceRGB")) '((page . 0) (message . "Other")))))
    (should (equal (mapcar #'cdr (vellumory--validation-group checks)) '(2 1 1)))
    (should (equal (alist-get 'page (car (nth 1 (vellumory--validation-group checks)))) 1)))
  (should-not (vellumory--preflight-summary nil))
  (should (equal (vellumory--preflight-summary []) "Beyond veraPDF: nothing found"))
  (should (equal (vellumory--preflight-summary
                  (vector '((severity . "error")) '((severity . "note")) '((severity . "note"))))
                 "Beyond veraPDF: 1 error, 2 notes (below, b)"))
  (with-temp-buffer
    (vellumory-validation-mode)
    (setq vellumory--preflight (vector '((severity . "note") (message . "No title.") (pages . [])))
          vellumory--validation-report
          `((profile . "PDF/A-2B") (compliant . nil) (failed_rules . 1) (failed_checks . 3)
            (passed_rules . 1) (passed_checks . 1)
            (rules . [((specification . "ISO") (clause . "6.2.4.3") (test_number . 2) (failed_checks . 3)
                       (description . "DeviceRGB")
                       (checks . [((page . 0) (message . "RGB")) ((page . 0) (message . "RGB"))
                                  ((page . 0) (message . "RGB"))]))])))
    (vellumory--validation-redraw)
    (should (string-match-p "Beyond veraPDF: 1 note (below, b)" (buffer-string)))
    (should (= 1 (how-many "page 1 · RGB  ×3" (point-min) (point-max))))
    (vellumory-validation-beyond)
    (should (looking-at "Beyond veraPDF$"))))

(ert-deftest vellumory-previews-are-kept-across-sessions ()
  "Whole-page previews ask the worker to keep them; sharp strips do not."
  (with-temp-buffer
    (let (sent)
      (setq vellumory--pages [((width . 612) (height . 792))] vellumory--width 600 vellumory--scale 1.0
            vellumory--generation 1 vellumory--inflight (make-hash-table :test #'eql))
      (cl-letf (((symbol-function 'vellumory--rpc) (lambda (method params &rest _) (push (cons method params) sent) 1)))
        (vellumory--request-preview 0 3))
      (should (eq (alist-get 'persist (cdr (car sent))) t)))))

(ert-deftest vellumory-org-export-typst-archival-accessible-pdf ()
  "The Typst route: PDF/A-3a and PDF/UA-1 with the Org source inside, both
accepted by veraPDF, for a document whose language has a region (Typst takes
them apart)."
  ;; ox-typst needs Org 9.7; Emacs 29 ships 9.6.
  (skip-unless (version<= "9.7" (org-version)))
  (require 'vellumory-org)
  (should (equal (vellumory-org--typst-language "#set text(lang: \"en-GB\")\n" 'typst nil)
                 "#set text(lang: \"en\", region: \"GB\")\n"))
  (should (equal (vellumory-org--typst-language "#set text(lang: \"de\")\n" 'typst nil) "#set text(lang: \"de\")\n"))
  (should (equal (vellumory-org--flavour "a-2a") "2a"))
  (should (vellumory-org--source-allowed-p '("a-3a" "ua-1")))
  (should (vellumory-org--source-allowed-p '("ua-2" "a-4f")))
  (should-not (vellumory-org--source-allowed-p '("a-2a" "ua-1")))
  (should-not (vellumory-org--source-allowed-p '("a-4")))
  (should (equal (vellumory-org--flavour "ua-1") "ua1"))
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (lisp (getenv "VELLUMORY_OX_TYPST_LISP"))
         (directory (make-temp-file "vellumory-typst-" t))
         (org (expand-file-name "doc.org" directory))
         ;; The embedding edit keeps its snapshots here.
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-program program)
         pdf)
    (skip-unless (and program lisp (executable-find "typst")))
    (add-to-list 'load-path lisp)
    (with-temp-file org
      (insert "#+TITLE: Vellumory Typst export\n#+AUTHOR: A. Person\n#+LANGUAGE: en-GB\n\n"
              "* Introduction\nSome *bold* text and a [[https://example.org][link]].\n\n"
              "- first\n- second\n\n| Name | Value |\n|------+-------|\n| a    |     1 |\n"))
    (unwind-protect
        (let ((source (find-file-noselect org)))
          (with-current-buffer source
            (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
              (setq pdf (vellumory-org-export-typst))))
          (should (file-exists-p pdf))
          (should (vellumory-test--wait (lambda () (= (length (cdr vellumory-org-export-results)) 2)) 120))
          (should (eq (alist-get "a-3a" (cdr vellumory-org-export-results) nil nil #'equal) t))
          (should (eq (alist-get "ua-1" (cdr vellumory-org-export-results) nil nil #'equal) t))
          (let ((reader (find-buffer-visiting pdf)) info)
            (with-current-buffer reader
              (should (vellumory-test--wait (lambda () vellumory--pages)))
              (vellumory--rpc "info" nil (lambda (reply) (setq info (alist-get 'result reply)))))
            (should (vellumory-test--wait (lambda () info)))
            (should (vellumory-test--embedded-source-p info "doc.org"))))
      (dolist (buffer (buffer-list))
        (when (string-prefix-p directory (or (buffer-file-name buffer) "")) (kill-buffer buffer)))
      (delete-directory directory t))))

(ert-deftest vellumory-attach-file-relationship ()
  "With a prefix argument an attachment names its relationship to the document."
  (require 'vellumory-edit)
  (let (sent)
    (cl-letf (((symbol-function 'vellumory--edit) (lambda (operation) (setq sent operation)))
              ((symbol-function 'read-file-name) (lambda (&rest _) "/notes/doc.org"))
              ((symbol-function 'read-string) (lambda (_prompt &optional initial &rest _) (or initial "Org source")))
              ((symbol-function 'completing-read)
               (lambda (_prompt collection &rest _) (should (member "Supplement" collection)) "Source")))
      (let ((current-prefix-arg '(4))) (call-interactively #'vellumory-attach-file))
      (should (equal (alist-get 'relationship sent) "Source"))
      (should (equal (alist-get 'key sent) "doc.org"))
      (should (equal (alist-get 'description sent) "Org source"))
      (let ((current-prefix-arg nil)) (call-interactively #'vellumory-attach-file))
      (should (equal (alist-get 'relationship sent) "")))))

(ert-deftest vellumory-occur-across-documents ()
  "Matching lines of several documents, by document and page, as pdf-occur
lists them: one document open in a reader (its text reused), one not; RET opens
the match's own document there, highlighted."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-occur-docs-" t))
         (first (expand-file-name "first.pdf" directory)) (second (expand-file-name "second.pdf" directory))
         (vellumory-program program)
         (vellumory-state-directory (expand-file-name "state" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         occur opened)
    (skip-unless (and program source))
    (copy-file source first) (copy-file source second)
    (let ((reader (vellumory-open first t)))
      (unwind-protect
          (progn
            (with-current-buffer reader (should (vellumory-test--wait (lambda () vellumory--pages))))
            ;; Every open document, then the files given.
            (should (member (file-truename first) (vellumory--occur-files)))
            (cl-letf (((symbol-function 'display-buffer) #'ignore))
              (vellumory-occur-documents "Line 1[0-9]: text" (list first second)))
            (should (vellumory-test--wait
                     (lambda () (and (setq occur (get-buffer "*Occur: documents*"))
                                     (> (buffer-size occur) 0)))))
            (with-current-buffer occur
              (should (string-match-p "\\`[0-9]+ matches for “Line 1\\[0-9\\]: text” in 2 of 2 documents"
                                      (buffer-string)))
              (should (string-match-p (regexp-quote (abbreviate-file-name second)) (buffer-string)))
              ;; The first match of the second document opens it.
              (goto-char (point-min))
              (search-forward (abbreviate-file-name second))
              (forward-line 1)
              (should (equal (nth 2 (get-text-property (next-single-property-change (point) 'vellumory-occur)
                                                       'vellumory-occur))
                             second))
              (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer))
                (vellumory-occur-goto)
                (setq opened (current-buffer))))
            (should (equal (buffer-local-value 'vellumory--source-file opened) (file-truename second)))
            (with-current-buffer opened
              (should (string-match-p "\\`Line 1[0-9]: text\\'" vellumory--search-query))
              (should (vellumory-test--wait (lambda () vellumory--search-current)))))
        (when (buffer-live-p occur) (kill-buffer occur))
        (dolist (buffer (list reader opened)) (when (buffer-live-p buffer) (kill-buffer buffer)))
        (delete-directory directory t)))))

(ert-deftest vellumory-virtual-documents ()
  "A pdf-tools .vpdf file opens as one composed document: its page specs and
regions understood, the header naming each page's source, M-} to the next
source, edits refused, C-c C-c to its list and back."
  (require 'vellumory-virtual)
  (should (equal (vellumory-virtual--page-spec 3) '(3 3 nil)))
  (should (equal (vellumory-virtual--page-spec '(1 . 4)) '(1 4 nil)))
  (should (equal (vellumory-virtual--page-spec '(nil 0 0 1 0.5)) '(1 0 (0 0 1 0.5))))
  (should (equal (vellumory-virtual--page-spec '(2 0 0 1 1)) '(2 2 nil)))
  (should (equal (vellumory-virtual--page-spec '((2 . 3) 0 0.5 1 1)) '(2 3 (0 0.5 1 1))))
  (should-error (vellumory-virtual--page-spec '(2 0 0 1)) :type 'user-error)
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-virtual-" t))
         (vpdf (expand-file-name "all.vpdf" directory))
         (vellumory-program program)
         (vellumory-state-directory (expand-file-name "state" directory))
         (process-environment (append (list (concat "XDG_CACHE_HOME=" (expand-file-name "cache" directory))
                                            (concat "VELLUMORY_STORE=" (expand-file-name "store" directory)))
                                      process-environment))
         (magic-mode-alist (cons (cons vellumory-virtual-magic #'vellumory-virtual-mode) magic-mode-alist))
         buffer)
    (skip-unless (and program source))
    (copy-file source (expand-file-name "a.pdf" directory))
    (copy-file source (expand-file-name "b.pdf" directory))
    (with-temp-file vpdf
      (insert ";; %VPDF 1.0\n((\"a.pdf\" 3 (1 . 2))\n (\"b.pdf\" (1 0 0 1 0.5)))\n"))
    (unwind-protect
        (progn
          (setq buffer (find-file-noselect vpdf))
          (switch-to-buffer buffer)
          (with-current-buffer buffer
            (should (eq major-mode 'vellumory-mode))
            (should vellumory-virtual-view-mode)
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            ;; a.pdf pages 3, 1, 2, then the top half of b.pdf's page 1.
            (should (= (length vellumory--pages) 4))
            (should (= (alist-get 'height (aref vellumory--pages 3))
                       (/ (alist-get 'height (aref vellumory--pages 1)) 2)))
            (should (string-match-p "a\\.pdf p\\. 3" (vellumory-virtual--header)))
            (vellumory-virtual-next-document)
            (should (vellumory-test--wait (lambda () (eql vellumory--current-page 3))))
            (should (string-match-p "b\\.pdf p\\. 1" (vellumory-virtual--header)))
            (should-error (vellumory--edit-file) :type 'user-error)
            ;; The list again, unchanged, and back to the composition.
            (vellumory-virtual-edit)
            (should (eq major-mode 'vellumory-virtual-edit-mode))
            (should (string-prefix-p ";; %VPDF 1.0" (buffer-string)))
            (should-not (buffer-modified-p))
            (vellumory-virtual-mode)
            (should (eq major-mode 'vellumory-mode))
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (should-not (buffer-modified-p))
            ;; An edited list stays unsaved while its composition is shown,
            ;; comes back as edited, and is what saving writes.
            (vellumory-virtual-edit)
            (goto-char (point-max))
            (insert ";; kept\n")
            (vellumory-virtual-mode)
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (vellumory--refresh t)
            (should (buffer-modified-p))
            (vellumory-virtual-edit)
            (should (buffer-modified-p))
            (should (string-suffix-p ";; kept\n" (buffer-string)))
            (vellumory-virtual-mode)
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (let ((inhibit-message t)) (save-buffer))
            (should-not (buffer-modified-p))
            (should (eq major-mode 'vellumory-mode))
            (should (string-suffix-p ";; kept\n" (with-temp-buffer (insert-file-contents vpdf) (buffer-string))))
            (vellumory-virtual-edit)
            (should-not (buffer-modified-p))))
      (when (buffer-live-p buffer) (with-current-buffer buffer (set-buffer-modified-p nil)) (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest vellumory-search-regexp-matches-and-geometry ()
  "Regexp search, as pdf-isearch's: matches found in the page's characters,
each a quad per line it covers that agrees with the worker's literal search;
a match may span lines; an incomplete regexp matches nothing."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (vellumory-program program)
         (vellumory-state-directory (make-temp-file "vellumory-regexp-state-" t)))
    (skip-unless (and program source))
    (let ((reader (vellumory-open source t)))
      (unwind-protect
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (let* ((result (vellumory--regexp-page-result 0 "Line 1[0-9]: text" nil))
                   (hits (alist-get 'hits result)))
              ;; The first page of the fixture has lines 1–17.
              (should (= (length hits) 8))
              (should (cl-every (lambda (hit) (= (length hit) 1)) hits)))
            ;; The same text, found literally by the worker, has the same quad.
            (let* ((regexp (aref (aref (alist-get 'hits (vellumory--regexp-page-result 0 "Line 12: text" t)) 0) 0))
                   literal)
              (vellumory--rpc "search" '((page . 0) (query . "Line 12: text") (case_sensitive . t))
                              (lambda (reply) (setq literal (aref (aref (alist-get 'hits (alist-get 'result reply)) 0) 0))))
              (should (vellumory-test--wait (lambda () literal)))
              (dolist (key '(x0 x1 x2 x3 y0 y1 y2 y3))
                (should (< (abs (- (alist-get key regexp) (alist-get key literal))) 1.5))))
            ;; Across a line break: two quads.
            (let ((hits (alist-get 'hits (vellumory--regexp-page-result 0 "boundaries\\.\nLine 2:" nil))))
              (should (= (length hits) 1))
              (should (= (length (aref hits 0)) 2)))
            (should (= (length (alist-get 'hits (vellumory--regexp-page-result 0 "Line [" nil))) 0))
            ;; Through the search itself, on characters not fetched yet (the wait
            ;; for them once let a timer pump the search again): highlights and a
            ;; current match.
            (setq vellumory--chars nil)
            (vellumory--search-begin "Line [0-9]+: text" nil '((page . 0) (y . 0)) t)
            (should vellumory--search-regexp)
            (should (vellumory-test--wait (lambda () vellumory--search-current)))
            (should (equal (car vellumory--search-current) 0))
            (should (> (length (vellumory--search-page-quads 0)) 10))
            ;; M-r flips the session to text and back.
            (let ((vellumory--search-session (list reader nil '((page . 0) (y . 0)) t)))
              (cl-letf (((symbol-function 'minibuffer-contents-no-properties) (lambda () "Line 3: text")))
                (vellumory-search-minibuffer-toggle-regexp))
              (should-not (nth 3 vellumory--search-session))
              (should-not vellumory--search-regexp)
              (should (equal vellumory--search-query "Line 3: text"))))
        (kill-buffer reader)))))

(ert-deftest vellumory-epub-reflows-with-text-size ()
  "EPUB opens like any document, laid out as `vellumory-reflow-text-size' asks;
the text-scale keys change that size, the document is laid out anew at the same
share of it; in a PDF they zoom."
  (should (string-match-p (vellumory--extension-regexp) "book.epub"))
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (fixture (getenv "VELLUMORY_EPUB_FIXTURE"))
         (vellumory-program program)
         (vellumory-state-directory (make-temp-file "vellumory-epub-state-" t))
         (vellumory-reflow-text-size 11))
    (skip-unless (and program fixture))
    (let ((reader (vellumory-open (expand-file-name "book.epub" fixture) t)) before)
      (unwind-protect
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (should vellumory--reflowable)
            (setq before (length vellumory--pages))
            (let ((text nil))
              (vellumory--with-document-text (lambda (pages) (setq text (mapconcat #'identity pages " "))))
              (should (vellumory-test--wait (lambda () text)))
              (should (string-match-p "Chapter one" text)))
            (let ((hash vellumory--hash))
              (vellumory-text-scale-adjust 6)
              (should (vellumory-test--wait (lambda () (and (not (equal hash vellumory--hash)) vellumory--pages))))
              (should (> (length vellumory--pages) before))
              (should (= vellumory--reflow-size 17)))
            ;; Pressed six times at once, every layout aims for the same place.
            (vellumory-text-scale-adjust 0)
            (should (vellumory-test--wait (lambda () (and (not vellumory--reflow-fraction) (= (length vellumory--pages) before)))))
            (switch-to-buffer reader)
            (vellumory-goto-page (1- before))
            (let ((place (vellumory--book-place)))
              (should (> place 0.4))
              (dotimes (_ 6) (vellumory-text-larger))
              (should (= vellumory--reflow-size 17))
              (should (vellumory-test--wait (lambda () (null vellumory--reflow-fraction))))
              (should (> (length vellumory--pages) before))
              (should (equal vellumory--pending-position (vellumory--book-position place)))
              (dotimes (_ 6) (vellumory-text-smaller))
              (should (= vellumory--reflow-size 11)))
            (vellumory-text-scale-adjust 0)
            (should (vellumory-test--wait (lambda () (= (length vellumory--pages) before)))))
        (kill-buffer reader)))
    ;; In a PDF the same keys zoom.
    (let ((reader (vellumory-open (getenv "VELLUMORY_TEST_PDF") t)))
      (unwind-protect
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (should-not vellumory--reflowable)
            (let ((zoom vellumory--zoom))
              (vellumory-text-scale-adjust 1)
              (should (> vellumory--zoom zoom))))
        (kill-buffer reader)))))

(ert-deftest vellumory-print-hands-lp-the-pages-printer-and-copies ()
  "Printing calls CUPS's lp with the printer, copies, page list, title and
options; the pages compact into ranges; documents other than PDF refuse."
  (should (equal (vellumory--page-list '(1 2 3 5 7 8)) "1-3,5,7-8"))
  (should (equal (vellumory--page-list '(4)) "4"))
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (echo (and program (expand-file-name "vellumoryTests" (file-name-directory program))))
         (directory (make-temp-file "vellumory-print-" t))
         (vellumory-program program)
         (vellumory-state-directory (expand-file-name "state" directory))
         ;; The test binary prints its arguments as JSON: lp's place.
         (vellumory-print-program echo)
         (vellumory-print-arguments '("--echo-args"))
         (vellumory-print-options '("sides=two-sided-long-edge"))
         (said nil))
    (skip-unless (and program source (file-executable-p echo)))
    (unwind-protect
        (let ((reader (vellumory-open source t)))
          (with-current-buffer reader
            (should (vellumory-test--wait (lambda () vellumory--pages)))
            (cl-letf (((symbol-function 'message) (lambda (format &rest args) (setq said (apply #'format format args)))))
              (vellumory-print "Office" '(1 2 3) 2)
              (should (vellumory-test--wait (lambda () said))))
            (should (string-prefix-p "Printing pages 1-3 on Office, 2 copies: " said))
            ;; What lp was given, as the stub printed it back.
            (should (equal (json-parse-string (substring said (length "Printing pages 1-3 on Office, 2 copies: ")))
                           (vconcat (list "-d" "Office" "-n" "2" "-P" "1-3" "-t" (file-name-nondirectory source)
                                          "-o" "sides=two-sided-long-edge" "--" source))))
            ;; All pages, the default printer, one copy: no options for them.
            (setq said nil)
            (cl-letf (((symbol-function 'message) (lambda (format &rest args) (setq said (apply #'format format args)))))
              (vellumory-print nil nil 1)
              (should (vellumory-test--wait (lambda () said))))
            (should (string-prefix-p "Printing all pages: " said))
            (kill-buffer reader))
          ;; Not a PDF: refused before anything runs.
          (let ((text (expand-file-name "notes.txt" directory)))
            (with-temp-file text (insert "plain text"))
            (with-temp-buffer
              (setq-local vellumory--source-file text)
              (should-error (vellumory--print-file) :type 'user-error))))
      (delete-directory directory t))))

(ert-deftest vellumory-mobi-and-office-without-converters ()
  "MOBI books visit as documents; office documents too when no converter is
installed, MuPDF reading them itself."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM"))
         (mobi (getenv "VELLUMORY_TEST_MOBI")) (docx (getenv "VELLUMORY_TEST_DOCX"))
         (directory (make-temp-file "vellumory-books-" t))
         (vellumory-program program)
         (vellumory-state-directory (expand-file-name "state" directory))
         (vellumory-cache-directory (expand-file-name "cache" directory))
         (vellumory-converters nil)
         (auto-mode-alist auto-mode-alist) (magic-mode-alist magic-mode-alist)
         (file-name-handler-alist file-name-handler-alist))
    (skip-unless (and program mobi docx))
    (require 'vellumory-convert)
    (vellumory-install)
    (should (eq (assoc-default "x.mobi" auto-mode-alist #'string-match-p) 'vellumory-mode))
    (should (eq (assoc-default "x.docx" auto-mode-alist #'string-match-p) 'vellumory-converted-mode))
    (unwind-protect
        (pcase-dolist (`(,source ,name ,text) `((,mobi "book.mobi" "Call me Ishmael")
                                                (,docx "report.docx" "Revenue rose")))
          (let ((file (expand-file-name name directory)) buffer)
            (copy-file source file)
            (setq buffer (find-file-noselect file))
            (unwind-protect
                (with-current-buffer buffer
                  (should (derived-mode-p 'vellumory-mode))
                  (should (vellumory-test--wait (lambda () vellumory--pages)))
                  (let (result)
                    (vellumory--rpc "text" '((page . 0)) (lambda (reply) (setq result (alist-get 'result reply))))
                    (should (vellumory-test--wait (lambda () result)))
                    (should (string-match-p text (alist-get 'text result)))))
              (kill-buffer buffer))))
      (delete-directory directory t))))

(ert-deftest vellumory-conversions-are-kept-to-a-limit ()
  (require 'vellumory-convert)
  (let* ((vellumory-cache-directory (make-temp-file "vellumory-cache-" t))
         (vellumory-conversion-cache-limit 2)
         (megabyte (make-string 1048576 ?x))
         (file (lambda (name age)
                 (let ((path (expand-file-name (format "converted/ab/%s.pdf" name) vellumory-cache-directory)))
                   (make-directory (file-name-directory path) t)
                   (write-region megabyte nil path nil 'silent)
                   (set-file-times path (time-subtract nil age))
                   path))))
    (unwind-protect
        (let ((oldest (funcall file "oldest" 300)) (shown (funcall file "shown" 200))
              (recent (funcall file "recent" 100)) (new (funcall file "new" 0)))
          (write-region "stamp" nil (concat oldest ".no-text") nil 'silent)
          (with-temp-buffer
            (setq vellumory--file shown)
            (vellumory--trim-conversions new)
            ;; Four megabytes, two allowed: the oldest goes, with its marker;
            ;; then the next oldest that no buffer shows.
            (should-not (file-exists-p oldest))
            (should-not (file-exists-p (concat oldest ".no-text")))
            (should (file-exists-p shown))
            (should-not (file-exists-p recent))
            (should (file-exists-p new)))
          (let ((vellumory-conversion-cache-limit nil) (again (funcall file "again" 400)))
            (vellumory--trim-conversions new)
            (should (file-exists-p again))))
      (delete-directory vellumory-cache-directory t))))

(ert-deftest vellumory-large-documents-open-without-a-question ()
  "Emacs asks before it opens a large file, but not a document, one read
through a conversion included."
  (let ((auto-mode-alist '(("\\.djvu\\'" . vellumory-converted-mode) ("\\.log\\'" . text-mode))))
    (cl-flet ((asks (name) (let (asked)
                             (vellumory--large-file-advice (lambda (&rest _) (setq asked t)) 20000000 "open" name t)
                             asked)))
      (should-not (asks "/tmp/book.pdf"))
      (should-not (asks "/tmp/Scan.DJVU"))
      (should (asks "/tmp/server.log")))))

(ert-deftest vellumory-djvu-is-converted-by-the-worker-or-without-it ()
  "The worker converts a DjVu file and says how far it is; one that cannot,
as an older worker, leaves it to the converter's own program."
  (require 'vellumory-convert)
  (let ((program (getenv "VELLUMORY_TEST_PROGRAM")) (fixtures (getenv "VELLUMORY_CONVERT_FIXTURES"))
        (directory (file-name-as-directory (make-temp-file "vellumory-djvu-" t))))
    (skip-unless (and program fixtures (executable-find "ddjvu") (executable-find "djvused")))
    (unwind-protect
        (let* ((vellumory-cache-directory (expand-file-name "cache" directory))
               (file (expand-file-name "doc.djvu" fixtures)) (entry (vellumory--converter file)))
          (pcase-dolist (`(,vellumory-program ,reports) `((,program ((1 1))) (,(executable-find "false") nil)))
            (let ((target (expand-file-name (format "%s.pdf" (length reports)) directory)) (answer 'none) seen)
              (vellumory--convert file entry target (lambda (failure) (setq answer failure))
                                  (lambda (done pages) (push (list done pages) seen)))
              (should (vellumory-test--wait (lambda () (not (eq answer 'none))) 20))
              (should-not answer)
              (should (file-exists-p target))
              (should (equal seen reports))
              ;; Only the worker could add the text.
              (should (eq (file-exists-p (concat target ".no-text")) (null reports))))))
      (delete-directory directory t))))

(ert-deftest vellumory-converted-formats ()
  "DVI, PostScript and DjVu, as DocView reads them, through a conversion to PDF:
read like any document, the conversion cached, edits refused, the original's
bytes back when leaving, and a recompiled DVI shown converted anew."
  (require 'vellumory-convert)
  ;; The converters are what it tests; the package build has them.
  (skip-unless (and (executable-find "dvipdfmx") (executable-find "ddjvu")))
  (should (equal (cadr (vellumory--converter "a.dvi")) "dvipdfmx"))
  (let ((vellumory-converters '((("odt") "no-such-converter" input))))
    (should-not (vellumory--converter "a.odt")))
  ;; Installed: DVI and DjVu visit as documents, PostScript stays in ps-mode.
  (let ((auto-mode-alist auto-mode-alist) (magic-mode-alist magic-mode-alist)
        (file-name-handler-alist file-name-handler-alist))
    (when (and (executable-find "dvipdfmx") (executable-find "ddjvu"))
      (vellumory-install)
      (should (eq (assoc-default "x.dvi" auto-mode-alist #'string-match-p) 'vellumory-converted-mode))
      (should (eq (assoc-default "x.djvu" auto-mode-alist #'string-match-p) 'vellumory-converted-mode))
      (should-not (eq (assoc-default "x.ps" auto-mode-alist #'string-match-p) 'vellumory-converted-mode))))
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (fixtures (getenv "VELLUMORY_CONVERT_FIXTURES"))
         (directory (make-temp-file "vellumory-convert-" t))
         (vellumory-program program)
         (vellumory-cache-directory (expand-file-name "cache" directory))
         (vellumory-state-directory (expand-file-name "state" directory)))
    (skip-unless (and program fixtures (executable-find "dvipdfmx") (executable-find "ps2pdf")
                      (executable-find "ddjvu")))
    (unwind-protect
        (pcase-dolist (`(,name ,pages ,text) '(("doc.dvi" 2 "Converted") ("doc.ps" 2 "Converted") ("doc.djvu" 1 "Hidden café layer")
                                               ("turned.djvu" 1 "Hidden café layer")))
          (let* ((file (expand-file-name name directory)) buffer)
            (copy-file (expand-file-name name fixtures) file)
            (set-file-modes file #o644)
            (setq buffer (find-file-noselect file))
            (unwind-protect
                (with-current-buffer buffer
                  (vellumory-converted-mode)
                  (should (vellumory-test--wait (lambda () (and (derived-mode-p 'vellumory-mode) vellumory--pages)) 20))
                  (should (= (length vellumory--pages) pages))
                  (should (equal vellumory--original-file file))
                  (should (string-prefix-p (expand-file-name "converted/" vellumory-cache-directory) vellumory--file))
                  (when text
                    (let (got)
                      (vellumory--with-document-text (lambda (texts) (setq got (mapconcat #'identity texts " "))))
                      (should (vellumory-test--wait (lambda () got)))
                      (should (string-match-p text got))))
                  ;; A word of the DjVu file's text is found where the file
                  ;; says it is: 100 to 300 of 827 pixels across, its top
                  ;; 129 of 1169 down.  On the page turned to the left its
                  ;; line goes up: 129 of 1169 across, 527 to 727 of 827 down.
                  (when (equal name "turned.djvu")
                    (let (quad (size (aref vellumory--pages 0)))
                      (vellumory--rpc "search" '((page . 0) (query . "Hidden") (case_sensitive . t))
                                      (lambda (reply)
                                        (setq quad (aref (aref (alist-get 'hits (alist-get 'result reply)) 0) 0))))
                      (should (vellumory-test--wait (lambda () quad)))
                      (cl-flet ((among (keys total) (mapcar (lambda (key) (/ (alist-get key quad) (alist-get total size))) keys)))
                        (let ((across (among '(x0 x1 x2 x3) 'width)) (down (among '(y0 y1 y2 y3) 'height)))
                          (should (< (abs (- (apply #'min across) (/ 129.0 1169))) 0.002))
                          (should (< (abs (- (apply #'max across) (/ 169.0 1169))) 0.002))
                          (should (< (abs (- (apply #'min down) (/ 527.0 827))) 0.002))
                          (should (< (abs (- (apply #'max down) (/ 727.0 827))) 0.002))))))
                  (when (equal name "doc.djvu")
                    (let (quad (size (aref vellumory--pages 0)))
                      (vellumory--rpc "search" '((page . 0) (query . "Hidden") (case_sensitive . t))
                                      (lambda (reply)
                                        (setq quad (aref (aref (alist-get 'hits (alist-get 'result reply)) 0) 0))))
                      (should (vellumory-test--wait (lambda () quad)))
                      (should (< (abs (- (/ (alist-get 'x0 quad) (alist-get 'width size)) (/ 100.0 827))) 0.002))
                      (should (< (abs (- (/ (alist-get 'x1 quad) (alist-get 'width size)) (/ 300.0 827))) 0.002))
                      (should (< (abs (- (/ (alist-get 'y0 quad) (alist-get 'height size)) (/ 129.0 1169))) 0.002))
                      (should (< (abs (- (/ (alist-get 'y2 quad) (alist-get 'height size)) (/ 169.0 1169))) 0.002))))
                  ;; A conversion left without its text counts only for the
                  ;; worker that could not add it.
                  (let ((marker (concat vellumory--file ".no-text")))
                    (should (vellumory--converted-p vellumory--file))
                    (write-region "/an/older/worker 1" nil marker nil 'silent)
                    (should-not (vellumory--converted-p vellumory--file))
                    (write-region (vellumory--worker-stamp) nil marker nil 'silent)
                    (should (vellumory--converted-p vellumory--file))
                    (delete-file marker))
                  ;; Bookmarks and links name the original, not the cached
                  ;; conversion, and opening it leads back here.
                  (should (equal (vellumory--document-file) file))
                  (should (equal (alist-get 'filename (cdr (vellumory--bookmark-record))) file))
                  (should (eq (vellumory--open-document file t) buffer))
                  (should (derived-mode-p 'vellumory-mode))
                  (should-error (vellumory--edit-file) :type 'user-error)
                  (when (equal name "doc.dvi")
                    ;; Recompiled: one page now.
                    (let ((hash vellumory--hash))
                      (copy-file (expand-file-name "short.dvi" fixtures) file t)
                      (set-file-modes file #o644)
                      (vellumory--reconvert)
                      (should (vellumory-test--wait (lambda () (and (not (equal hash vellumory--hash))
                                                                    (= (length vellumory--pages) 1)))
                                                    20))))
                  ;; Leaving the reader puts the original back.
                  (fundamental-mode)
                  (should (equal (buffer-substring-no-properties (point-min) (min (point-max) 3))
                                 (with-temp-buffer (insert-file-contents-literally file nil 0 2)
                                                   (buffer-string)))))
              (kill-buffer buffer))))
      (delete-directory directory t))))

(ert-deftest vellumory-history-comparison-leaves-the-document-in-view ()
  "A comparison from the history tree takes the tree's window, and gives it back."
  (let ((reader (generate-new-buffer "compared.pdf")) (tree (generate-new-buffer "*History: compared.pdf*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer reader)
          (setq-local vellumory--source-file "/nowhere/compared.pdf")
          (let ((document (selected-window)) (below (split-window)))
            (select-window below)
            (switch-to-buffer tree)
            (vellumory-history-mode)
            (setq vellumory--history-file "/nowhere/compared.pdf")
            (cl-letf (((symbol-function 'vellumory--history-state) (lambda () 1))
                      ((symbol-function 'vellumory--cli) (lambda (_ callback) (funcall callback '((path . "/nowhere/old.pdf")))))
                      ((symbol-function 'vellumory--cli-reading) #'ignore)
                      ((symbol-function 'find-buffer-visiting) (lambda (&rest _) reader)))
              (vellumory-history-diff))
            (should (eq (window-buffer document) reader))
            (should (equal (buffer-name (window-buffer below)) "*Diff: compared.pdf*"))
            (quit-window nil below)
            (should (eq (window-buffer below) tree))))
      (dolist (buffer (list reader tree (get-buffer "*Diff: compared.pdf*")))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defvar gcmh-mode)

(ert-deftest vellumory-collects-garbage-when-reading-rests ()
  "Moves of the view keep collection out of their redisplay until reading rests."
  (skip-unless (not (fboundp 'igc-info)))
  (let ((gc-cons-threshold 800000) (vellumory--gc-saved nil) (vellumory--gc-activity 0.0) (gcmh-mode nil) (idle nil) (collected nil)
        (vellumory--gc-timer nil) (cancelled 0))
    (cl-letf (((symbol-function 'run-with-timer) (lambda (_secs _repeat fn &rest _) (push fn idle) (timer-create)))
              ((symbol-function 'cancel-timer) (lambda (_) (cl-incf cancelled)))
              ((symbol-function 'garbage-collect-maybe) (lambda (factor) (push factor collected))))
      (vellumory--defer-gc)
      (should (= gc-cons-threshold vellumory-gc-threshold))
      (should (equal idle '(vellumory--collect-deferred)))
      ;; A next move before reading rests keeps the first one's record, and
      ;; puts the one timer off: none runs between the steps of reading.
      (vellumory--defer-gc)
      (should (= vellumory--gc-saved 800000))
      (should (= (length idle) 2))
      (should (= cancelled 1))
      ;; Moments after a move the collection waits for reading to rest.
      (vellumory--collect-deferred)
      (should (= (length idle) 3))
      (should (= gc-cons-threshold vellumory-gc-threshold))
      (setq vellumory--gc-activity (- (float-time) 10))
      ;; While a scroll animates, the collection waits for its end.
      (with-temp-buffer
        (setq vellumory--animation (timer-create))
        (vellumory--collect-deferred))
      (should (= (length idle) 4))
      (should (= gc-cons-threshold vellumory-gc-threshold))
      (vellumory--collect-deferred)
      (should (= gc-cons-threshold 800000))
      (should-not vellumory--gc-saved)
      (should (equal collected '(2)))
      ;; A threshold set by something else meanwhile is kept.
      (vellumory--defer-gc)
      (setq gc-cons-threshold 123456 vellumory--gc-activity (- (float-time) 10))
      (vellumory--collect-deferred)
      (should (= gc-cons-threshold 123456))
      ;; Left to gcmh when it is on.
      (setq gcmh-mode t)
      (vellumory--defer-gc)
      (should (= gc-cons-threshold 123456)))))

(ert-deftest vellumory-view-keys-win-in-evil-normal-state ()
  "A view's own keys outrank evil's normal state (the history tree's c, d, v;
the validation report's n, p, b); the syntax view's q closes it while it is
read-only and is a letter, or evil's macro recording, while editing."
  (require 'vellumory-syntax)
  (with-temp-buffer
    (vellumory-syntax-mode)
    (setq buffer-read-only t)
    (should (eq (key-binding "q") #'quit-window))
    (setq buffer-read-only nil)
    (should (eq (key-binding "q") #'self-insert-command)))
  (let ((evil-lisp (getenv "VELLUMORY_EVIL_LISP")))
    (skip-unless (and evil-lisp (file-directory-p evil-lisp)))
    (add-to-list 'load-path evil-lisp)
    (skip-unless (ignore-errors (require 'evil) t))
    (require 'vellumory-evil)
    (vellumory-evil-setup)
    (with-temp-buffer
      (vellumory-syntax-mode)
      (evil-local-mode 1)
      (unwind-protect
          (progn
            (evil-normal-state)
            (setq buffer-read-only t)
            (should (eq (key-binding "q") #'quit-window))
            (setq buffer-read-only nil)
            (should (eq (key-binding "q") #'evil-record-macro)))
        (evil-local-mode -1)))
    (require 'vellumory-edit)
    (require 'vellumory-validate)
    (dolist (case '((vellumory-history-mode "c" vellumory-history-checkout) (vellumory-history-mode "d" vellumory-history-diff)
                    (vellumory-history-mode "v" vellumory-history-view) (vellumory-history-mode "RET" vellumory-history-checkout)
                    (vellumory-validation-mode "n" vellumory-validation-next-rule)
                    (vellumory-validation-mode "b" vellumory-validation-beyond)))
      (with-temp-buffer
        (funcall (car case))
        (evil-local-mode 1)
        (unwind-protect
            (progn (evil-normal-state)
                   (should (equal (list (car case) (nth 1 case) (key-binding (kbd (nth 1 case))))
                                  (list (car case) (nth 1 case) (nth 2 case)))))
          (evil-local-mode -1))))))

(ert-deftest vellumory-diff-geometry-words ()
  "A turned or cropped page's geometry reads as words in the comparison."
  (require 'vellumory-diff)
  (should (equal (vellumory--diff-geometry 90) "90°"))
  (should (equal (vellumory--diff-geometry nil) "none"))
  (should (equal (vellumory--diff-geometry [0 0 612 792]) "612 × 792 pt at 0, 0"))
  (should (equal (vellumory--diff-geometry [36 36 576.5 756]) "540.5 × 720 pt at 36, 36")))

(ert-deftest vellumory-edits-refuse-read-only-documents ()
  "An edit of a read-only document (one in the Nix store) says so at once,
instead of failing in the worker on the temporary file it writes."
  (require 'vellumory-edit)
  (let* ((directory (make-temp-file "vellumory-read-only-" t))
         (file (expand-file-name "doc.pdf" directory)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "%PDF-1.4\n"))
          (set-file-modes directory #o500)
          (with-temp-buffer
            (setq vellumory--source-file file)
            (should (string-match-p "read-only"
                                    (cadr (should-error (vellumory--edit-file) :type 'user-error))))))
      (set-file-modes directory #o700)
      (delete-directory directory t))))


(ert-deftest vellumory-dispatch-keys ()
  "? and C-c C-v open the menu in a document."
  (should (eq (keymap-lookup vellumory-mode-map "?") #'vellumory-dispatch))
  (should (eq (keymap-lookup vellumory-mode-map "C-c C-v") #'vellumory-dispatch)))

(ert-deftest vellumory-context-menus-everywhere ()
  "A right click has a menu in the reader, its sidebars and its views."
  (require 'vellumory)
  (dolist (file '("vellumory-thumbnails" "vellumory-navigation" "vellumory-edit" "vellumory-validate"
                  "vellumory-diff" "vellumory-details" "vellumory-search" "vellumory-annotate" "vellumory-dired"
                  "vellumory-reflow" "vellumory-features"))
    (require (intern file)))
  (pcase-dolist (`(,_ . ,map) vellumory-context--maps)
    (should (equal (list map (keymap-lookup (symbol-value map) "<down-mouse-3>"))
                   (list map #'vellumory-context-menu))))
  ;; A view's menu holds its own commands, named by their documentation.
  (with-temp-buffer
    (vellumory-history-mode)
    (let* ((menu (vellumory--context-menu (make-sparse-keymap) `(mouse-3 ,(posn-at-point))))
           (labels (let (all) (map-keymap (lambda (_ item) (when (eq (car-safe item) 'menu-item) (push (nth 1 item) all))) menu) all)))
      (should (member (vellumory-context--label #'vellumory-history-checkout) labels))
      (should (member "Close" labels)))))

(ert-deftest vellumory-options-are-read-set-and-written ()
  "An option of the menus is changed after its type, shown in words, refused
when it does not fit, written as Lisp when it is not the default, and reset."
  (require 'vellumory-options)
  (require 'vellumory-book)
  ;; Every option of the menus exists, fits its own type and has a label.
  (pcase-dolist (`(,variable ,label . ,_) vellumory-options--known)
    (should (custom-variable-p variable))
    (should (widget-apply (widget-convert (vellumory-options-type variable)) :match (default-value variable)))
    (should (stringp label)))
  (let ((vellumory-book-spine 14) (vellumory-book-turn-style 'leaf) (vellumory-book-turn 0.32)
        (vellumory-smooth-scroll t) (vellumory-options--changed nil) applied)
    (cl-letf (((symbol-function 'vellumory-options-apply) (lambda (&optional variable) (push variable applied)))
              ((symbol-function 'customize-set-variable) #'set))
      ;; A switch turns, a choice becomes the next and comes round again.
      (should (eq (vellumory-options-read 'vellumory-smooth-scroll) nil))
      (should (equal (vellumory-options-text 'vellumory-smooth-scroll t) "on"))
      (should (equal (cl-loop repeat 4 collect (vellumory-options-set 'vellumory-book-turn-style
                                                                      (vellumory-options-read 'vellumory-book-turn-style)))
                     '(slide fade nil leaf)))
      (should (equal (vellumory-options-text 'vellumory-book-turn-style 'slide) "The pages slide"))
      ;; A number is asked for; nothing typed is what the constant stands for.
      (cl-letf (((symbol-function 'read-number) (lambda (&rest _) 30)))
        (vellumory-options-set 'vellumory-book-spine (vellumory-options-read 'vellumory-book-spine)))
      (should (equal (vellumory-options-text 'vellumory-book-spine vellumory-book-spine) "30 px"))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "")))
        (should (eq (vellumory-options-read 'vellumory-book-turn) nil)))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "0.5")))
        (should (equal (vellumory-options-read 'vellumory-book-turn) 0.5)))
      (should-error (vellumory-options-set 'vellumory-book-spine -3) :type 'user-error)
      (should-error (vellumory-options-set 'vellumory-book-turn-style 'curl) :type 'user-error)
      (should (= vellumory-book-spine 30))
      (should (equal (delete-dups (copy-sequence applied)) '(vellumory-book-spine vellumory-book-turn-style)))
      (should (memq 'vellumory-book-spine vellumory-options--changed))
      ;; As Lisp: what is not the default, symbols quoted.
      (setq vellumory-book-turn-style 'fade)
      (let ((lisp (vellumory-options--lisp)))
        (should (string-match-p "vellumory-book-spine 30" lisp))
        (should (string-match-p "vellumory-book-turn-style 'fade" lisp))
        (should (equal (car (read-from-string lisp))
                       (car (read-from-string (with-temp-buffer (vellumory-options-copy) (current-kill 0)))))))
      ;; Only the options bound here: the suite's own settings stay as they are.
      (let ((vellumory-options--known
             (seq-filter (lambda (entry) (memq (car entry) '(vellumory-book-spine vellumory-book-turn-style
                                                             vellumory-book-turn vellumory-smooth-scroll)))
                         vellumory-options--known)))
        (cl-letf (((symbol-function 'y-or-n-p) #'always)) (vellumory-options-reset)))
      (should (= vellumory-book-spine 14))
      (should (eq vellumory-book-turn-style 'leaf)))))

(ert-deftest vellumory-context-menu-follows-the-view ()
  "The right-click menu ticks the view in effect, offers turning and the book's
settings in the book view only, and its switches change the options."
  (require 'vellumory-context)
  (require 'vellumory-options)
  (require 'vellumory-book)
  (cl-labels ((entries (menu)
                (let (all)
                  (map-keymap (lambda (_ item)
                                (pcase item
                                  (`(menu-item ,label . ,rest)
                                   (push (list label (car rest) (cdr (plist-get (cdr rest) :button))) all))
                                  (`(,(and label (pred stringp)) . ,(and sub (pred keymapp)))
                                   (push (cons label (entries sub)) all))))
                              menu)
                  (nreverse all))))
    (with-temp-buffer
      (setq major-mode 'vellumory-mode)
      (let* ((vellumory--book-view nil) (vellumory--single nil) (vellumory--spread 'pairs) (vellumory--rtl nil)
             (vellumory-header-line t) (vellumory-options--changed nil)
             (click `(mouse-3 ,(posn-at-point)))
             (menu (entries (vellumory--context-menu (make-sparse-keymap) click)))
             (view (cdr (assoc "View" menu))))
        (should (equal (nth 2 (assoc "Continuous pages" view)) t))
        (should (equal (nth 2 (assoc "Book view" view)) nil))
        (should (equal (nth 2 (assoc "Two pages, in pairs" view)) t))
        (should (assoc "Fit the content" view))
        (should-not (assoc "Book" menu))
        (should-not (assoc "Turn forward" menu))
        (dolist (label '("Page colours" "Sidebar" "Document" "Settings" "All commands…"))
          (should (assoc label menu)))
        ;; A switch of the settings turns its option, for this session.
        (let ((switch (assoc "Header line" (cdr (assoc "Settings" menu)))))
          (should (equal (nth 2 switch) t))
          (cl-letf (((symbol-function 'vellumory-options-apply) #'ignore)
                    ((symbol-function 'customize-set-variable) #'set))
            (call-interactively (nth 1 switch)))
          (should-not vellumory-header-line))
        ;; In the book view: turning, the cover, and how pages turn.
        (setq vellumory--book-view 'page vellumory--single t vellumory--spread 'book)
        (let* ((vellumory-book-turn-style 'slide) (vellumory-book-turn 0.2)
               (menu (entries (vellumory--context-menu (make-sparse-keymap) click)))
               (view (cdr (assoc "View" menu))) (book (cdr (assoc "Book" menu))))
          (should (assoc "Turn forward" menu))
          (should (equal (nth 2 (assoc "Book view" view)) t))
          (should (equal (nth 2 (assoc "One page at a time" view)) nil))
          (should (equal (nth 2 (assoc "First page alone, as a cover" view)) t))
          (should-not (assoc "Fit the content" view))
          (should (equal (nth 2 (assoc "The pages slide" book)) t))
          (should (equal (nth 2 (assoc "The leaf goes over" book)) nil))
          (should (equal (nth 2 (assoc "Quickly (0.2 s)" book)) t)))))))

(ert-deftest vellumory-dispatch-opens-everywhere ()
  "The menu opens from the generated autoloads alone, in a document, a plain
buffer, Dired and Org, and every entry names a defined or autoloaded command.
In another Emacs: a menu left open in batch keeps its keys active."
  (should (equal (vellumory-test--dispatch-probe) "ok")))

(defun vellumory-test--dispatch-probe ()
  "Run the menu checks in a fresh Emacs; return its last line."
  (let ((lisp (file-name-directory (locate-library "vellumory"))))
    (with-temp-buffer
      (call-process
       (expand-file-name invocation-name invocation-directory) nil t nil
       "--batch" "-Q" "-L" lisp "--eval"
       (prin1-to-string
        `(progn
           (load "vellumory-autoloads" nil t)
           ;; First, before a menu on a key has loaded anything: the
           ;; right-click menu of a book no page of which was turned yet.
           (require 'vellumory)
           (require 'vellumory-context)
           (with-temp-buffer
             (setq vellumory--book-view t)
             (vellumory-context--common (make-sparse-keymap)))
           (dolist (mode '(fundamental-mode dired-mode org-mode vellumory-mode))
             (with-temp-buffer
               (let ((major-mode mode))
                 (dolist (menu '(vellumory-dispatch vellumory-dispatch-settings vellumory-dispatch-book))
                   (call-interactively menu)
                   (transient-quit-all)))))
           (let (missing)
             (with-temp-buffer
               (insert-file-contents ,(expand-file-name "vellumory-dispatch.el" lisp))
               (while (re-search-forward "(\"[^\"]+\" \"[^\"]+\" \\([a-z0-9-]+\\)" nil t)
                 (let ((command (intern (match-string 1))))
                   (unless (or (fboundp command) (get command 'transient--suffix)) (push command missing)))))
             (princ (if missing (format "missing %S" missing) "ok"))))))
      (car (last (split-string (buffer-string) "\n" t))))))

(ert-deftest vellumory-details-edit-metadata-in-place ()
  "Editing a metadata value in the details applies one recorded metadata edit."
  (require 'vellumory-details)
  (let (sent)
    (with-temp-buffer
      (let ((source (current-buffer)))
        (with-temp-buffer
          (setq vellumory--info-source source)
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Field notes"))
                    ((symbol-function 'vellumory--edit) (lambda (operation) (setq sent operation))))
            (vellumory--details-edit-field 'title "Title" "Draft")))))
    (should (equal sent '((op . "metadata") (set . ((title . "Field notes"))))))
    (should (equal (json-serialize sent) "{\"op\":\"metadata\",\"set\":{\"title\":\"Field notes\"}}"))))

(ert-deftest vellumory-doctor-checks ()
  "The doctor's checks each have a known status; with the built worker,
it answers hello in the protocol this Lisp speaks."
  (require 'vellumory-doctor)
  (let ((sections (vellumory-doctor--sections)))
    (should (>= (length sections) 6))
    (pcase-dolist (`(,_ . ,checks) sections)
      (dolist (check checks)
        (should (memq (plist-get check :status) '(ok info warn error)))
        (should (stringp (plist-get check :title))))))
  (let ((worker (expand-file-name "../.lake/build/bin/vellumory" (file-name-directory (locate-library "vellumory")))))
    (skip-unless (file-executable-p worker))
    (let ((hello (vellumory-doctor--worker-hello worker)))
      (should (consp hello))
      (should (eql (alist-get 'protocol hello) vellumory-doctor--protocol))
      ;; And the programs it runs, which the doctor then needs nowhere else.
      (should (equal (sort (mapcar #'car (alist-get 'tools hello)) #'string<) '(ocrmypdf qpdf verapdf))))))

(ert-deftest vellumory-night-mode-and-auto-colours ()
  "`auto' inverts pages with a dark theme only; night mode inverts one
document and, turned off, returns it to the configured colours."
  (with-temp-buffer
    (let ((vellumory-theme 'auto))
      (cl-letf (((symbol-function 'frame-parameter) (lambda (_ parameter) (and (eq parameter 'background-mode) 'dark))))
        (should (eq (vellumory--theme) 'invert)))
      (cl-letf (((symbol-function 'frame-parameter) (lambda (_ parameter) (and (eq parameter 'background-mode) 'light))))
        (should (null (vellumory--theme)))))
    (let ((major-mode 'vellumory-mode))
      (vellumory-night-mode 1)
      (should (eq vellumory-theme 'invert))
      (vellumory-night-mode -1)
      (should-not (local-variable-p 'vellumory-theme)))))

(ert-deftest vellumory-paper-takes-the-page-colours ()
  "Unrendered pages show the colour paper will have once drawn: as is,
the theme's background with `tint', black when inverted."
  (with-temp-buffer
    (let ((vellumory-theme nil))
      (vellumory--update-paper)
      (should-not vellumory--paper-remap))
    (let ((vellumory-theme 'invert))
      (vellumory--update-paper)
      (should (equal (plist-get (cadr (assq 'vellumory-paper face-remapping-alist)) :background)
                     (vellumory--invert-luminance (face-background 'vellumory-paper nil t))))
      (should (equal (vellumory--invert-luminance "white") "#000000"))
      (should (equal (vellumory--invert-luminance "black") "#ffffff")))
    (let ((vellumory-theme 'tint))
      (vellumory--update-paper)
      (should (equal (plist-get (cadr (assq 'vellumory-paper face-remapping-alist)) :background)
                     (face-background 'default nil t)))
      (should (= (cl-count 'vellumory-paper face-remapping-alist :key #'car) 1)))))

(ert-deftest vellumory-surround-takes-the-page-colours ()
  "What surrounds pages is a shade of their paper; pages in their original
colours, a customized face and the option leave the face alone."
  (with-temp-buffer
    (let ((desk (lambda () (vellumory--update-paper)
                  (plist-get (cadr (assq 'vellumory-desk face-remapping-alist)) :background))))
      (let ((vellumory-theme nil)) (should-not (funcall desk)))
      (let ((vellumory-theme 'invert))
        (should (equal (funcall desk) "#232323"))
        (let ((vellumory-desk-follows-pages nil)) (should-not (funcall desk)))
        (unwind-protect (progn (put 'vellumory-desk 'saved-face '((t :background "red")))
                               (should-not (funcall desk)))
          (put 'vellumory-desk 'saved-face nil))
        (should (funcall desk)))
      ;; A light theme's paper has a darker surround.
      (cl-letf (((symbol-function 'vellumory--paper-colour) (lambda () "white")))
        (should (equal (funcall desk) "#dbdbdb"))))))

(ert-deftest vellumory-edits-refuse-what-is-not-a-pdf ()
  "An EPUB is refused by name; a PDF is one by its start or its name."
  (let ((directory (make-temp-file "vellumory-kind-" t)))
    (unwind-protect
        (cl-flet ((file (name text) (let ((file (expand-file-name name directory)))
                                      (write-region text nil file nil 'quiet) file)))
          (with-temp-buffer
            (setq-local vellumory--source-file (file "book.epub" "PK\3\4mimetype"))
            (should (string-match-p "book.epub is not a PDF"
                                    (cadr (should-error (vellumory--edit-file) :type 'user-error))))
            (dolist (pdf (list (file "download" "junk\n%PDF-1.7\n") (file "damaged.PDF" "junk")))
              (setq vellumory--source-file pdf)
              (should (equal (vellumory--edit-file) pdf)))))
      (delete-directory directory t))))

(ert-deftest vellumory-theme-commands ()
  "Page-colour commands set the document's colours and redraw its pages and
previews, from its sidebar too; a number or \\[universal-argument] picks one."
  (let ((document (generate-new-buffer " document")) (sidebar (generate-new-buffer " previews")) calls)
    (unwind-protect
        (cl-letf (((symbol-function 'vellumory--layout-preserving) (lambda () (push 'pages calls)))
                  ((symbol-function 'vellumory--thumbnail-layout) (lambda () (push 'previews calls)))
                  ((symbol-function 'completing-read) (lambda (&rest _) "inverted with a dark theme")))
          (with-current-buffer document
            (setq major-mode 'vellumory-mode)
            (setq-local vellumory--pages [1] vellumory--previews (make-hash-table)
                        vellumory--thumbnail-buffer sidebar))
          (with-current-buffer sidebar
            (setq-local vellumory--thumbnail-source document)
            (vellumory-theme-invert)
            (should (eq (buffer-local-value 'vellumory-theme document) 'invert))
            (should (equal calls '(previews pages)))
            (vellumory-cycle-theme)
            (should (null (buffer-local-value 'vellumory-theme document)))
            (vellumory-cycle-theme 1)
            (should (eq (buffer-local-value 'vellumory-theme document) 'tint))
            (vellumory-cycle-theme '(4))
            (should (eq (buffer-local-value 'vellumory-theme document) 'auto))))
      (kill-buffer document)
      (kill-buffer sidebar))))

(ert-deftest vellumory-info-finds-the-manual-beside-the-worker ()
  "The manual is found beside a Nix-installed worker when the Lisp comes
from elsewhere (straight.el), as well as beside the Lisp itself."
  (let* ((prefix (make-temp-file "vellumory-prefix-" t))
         (manual (expand-file-name "share/emacs/site-lisp/vellumory/vellumory.info" prefix))
         (program (expand-file-name "bin/vellumory" prefix)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory manual) t)
          (make-directory (file-name-directory program) t)
          (with-temp-file manual (insert "manual"))
          (with-temp-file program (insert "#!/bin/sh\n"))
          (set-file-modes program #o755)
          (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) "/nonexistent/vellumory-install.el")))
            (let ((vellumory-program program))
              (should (equal (vellumory-info--file) manual)))))
      (delete-directory prefix t))))

(ert-deftest vellumory-missing-worker-is-said-plainly ()
  "Opening a document without the worker program says what is missing and
where to look, instead of Emacs's \"Searching for program\" error."
  (let ((vellumory-program "/nonexistent/vellumory"))
    (with-temp-buffer
      (let ((err (should-error (vellumory-mode) :type 'user-error)))
        (should (string-search "worker program" (cadr err)))
        (should (string-search "vellumory-doctor" (cadr err)))))))

(ert-deftest vellumory-deep-rest-waits-for-quiet ()
  "The worker is told to drop its caches only once nothing has been read for
`vellumory-deep-rest-delay' seconds; before that the check is put off, and
nil turns it off.  The request goes to the shared worker, whatever buffer
is current (the rest timers run in any)."
  (let ((vellumory-deep-rest-delay 30) (vellumory--deep-rest-timer nil) (sent nil))
    (cl-letf (((symbol-function 'vellumory--tell-worker) (lambda (method &optional params) (push (cons method params) sent))))
      (unwind-protect
          (progn
            (let ((vellumory--gc-activity (- (float-time) 10)))
              (vellumory--deep-rest)
              (should-not sent)
              (should (timerp vellumory--deep-rest-timer))
              (should (< 15 (- (float-time (timer--time vellumory--deep-rest-timer)) (float-time)) 25)))
            (cancel-timer vellumory--deep-rest-timer)
            (let ((vellumory--gc-activity (- (float-time) 40)))
              (vellumory--deep-rest)
              (should (equal sent '(("rest" (deep . t)))))
              (should-not vellumory--deep-rest-timer))
            (let ((vellumory-deep-rest-delay nil) (vellumory--gc-activity 0.0))
              (setq sent nil)
              (vellumory--deep-rest)
              (should-not sent)))
        (when (timerp vellumory--deep-rest-timer) (cancel-timer vellumory--deep-rest-timer)))))
  ;; Without a document's buffer current, the request still reaches the worker.
  (let ((vellumory--worker (make-pipe-process :name "vellumory-test-worker" :noquery t))
        (vellumory--worker-serial 7) (written nil))
    (unwind-protect
        (cl-letf (((symbol-function 'process-send-string) (lambda (_ string) (setq written string))))
          (with-temp-buffer (vellumory--tell-worker "rest" '((deep . t))))
          (should (equal (json-parse-string (string-trim written) :object-type 'alist)
                         '((id . 8) (method . "rest") (params (deep . t))))))
      (delete-process vellumory--worker))))

(ert-deftest vellumory-org-link-preview-shows-the-page ()
  "`org-link-preview' (Org 9.8) shows a vellumory: link's page in its place:
rendered once into the content-addressed cache, then found there."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (cache (make-temp-file "vellumory-preview-" t))
         (process-environment (cons (concat "XDG_CACHE_HOME=" cache) process-environment))
         (vellumory-program program))
    (skip-unless (and program source (fboundp 'org-link-preview) (image-type-available-p 'pbm)))
    (require 'vellumory-org)
    (unwind-protect
        (let (paths)
          (dotimes (_ 2)
            (with-temp-buffer
              (org-mode)
              (insert (format "See [[vellumory:%s::2]].\n" source))
              (org-link-preview-region t t (point-min) (point-max))
              (let ((overlay (car (seq-filter (lambda (o) (overlay-get o 'org-image-overlay))
                                              (overlays-in (point-min) (point-max))))))
                (should overlay)
                (should (vellumory-test--wait (lambda () (eq (car-safe (overlay-get overlay 'display)) 'image)) 30))
                ;; Shown at the preview width, without the link's underline across it.
                (should (eq (plist-get (cdr (overlay-get overlay 'display)) :width) vellumory-org-preview-width))
                (should (eq (overlay-get overlay 'face) 'default))
                (push (plist-get (cdr (overlay-get overlay 'display)) :file) paths))))
          ;; The same raster, from the cache, under the cache directory.
          (should (equal (car paths) (cadr paths)))
          (should (string-prefix-p (file-truename cache) (file-truename (car paths))))
          (should (file-exists-p (car paths))))
      (delete-directory cache t))))

(ert-deftest vellumory-metadata-form-writes-only-what-was-changed ()
  "A value of several lines, or with spaces around it, is not rewritten cut."
  (let ((source (generate-new-buffer " *vellumory-test-source*")))
    (unwind-protect
        (with-temp-buffer
          (with-current-buffer source (setq-local vellumory--source-file "/tmp/doc.pdf"))
          (setq-local vellumory-metadata--source source)
          (vellumory-metadata--render '((title . "line one\nline two") (producer . " padded ") (author . "A")))
          (should (equal (alist-get "title" (vellumory-metadata--values) nil nil #'equal) "line one\nline two"))
          (should (equal (alist-get "producer" (vellumory-metadata--values) nil nil #'equal) " padded "))
          (goto-char (point-min))
          (search-forward "Author:")
          (end-of-line)
          (insert "B")
          (let ((operation (vellumory-metadata--operation (vellumory-metadata--values)
                                                          vellumory-metadata--original "D")))
            (should (equal (alist-get 'set operation) '((author . "AB"))))
            (should (equal (alist-get 'remove operation) []))))
      (kill-buffer source))))

(ert-deftest vellumory-text-terminals-show-the-text ()
  "A window that cannot show pages shows the document's text instead, without
the sidebar of pictures, at the place left; it follows the file, and leaving
it leaves the document."
  (let* ((dir (make-temp-file "vellumory-tty-" t))
         (file (expand-file-name "paper.pdf" dir))
         (vellumory-state-directory (expand-file-name "state" dir))
         (program (getenv "VELLUMORY_TEST_PROGRAM")) (fixture (getenv "VELLUMORY_TEST_PDF"))
         (vellumory-program program)
         (vellumory-show-thumbnails t)
         (text (lambda () (let ((buffer (window-buffer)))
                            (and (eq (buffer-local-value 'major-mode buffer) 'vellumory-reflow-mode)
                                 (buffer-local-value 'vellumory-reflow--first buffer))))))
    (skip-unless (and program fixture))
    (copy-file fixture file)
    (unwind-protect
        (cl-letf (((symbol-function 'vellumory--shows-pages-p) #'ignore))
          (save-window-excursion
            (delete-other-windows)
            (switch-to-buffer "*scratch*")
            (dolist (page '(0 2))
              (switch-to-buffer (vellumory-open file t))
              ;; Batch Emacs has no redisplay to run the window hooks.
              (when vellumory--pages (vellumory--narrow-window-reflow (selected-window)))
              (should (vellumory-test--wait text))
              (should (one-window-p))
              (should (vellumory-test--wait
                       (lambda () (with-current-buffer (window-buffer)
                                    (equal page (car (vellumory-reflow--here)))))))
              (with-current-buffer (window-buffer)
                (vellumory-reflow-goto-page 3)
                (with-current-buffer vellumory-reflow--source
                  (setq vellumory--last-position '((page . 2) (y . 0) (zoom . 1.0))))
                (let ((generation vellumory-reflow--generation))
                  (with-current-buffer vellumory-reflow--source (vellumory-reload))
                  (should (vellumory-test--wait (lambda () (and (> vellumory-reflow--generation generation)
                                                                vellumory-reflow--first)))))
                (vellumory-reflow-quit))
              (should-not (memq (buffer-local-value 'major-mode (window-buffer))
                                '(vellumory-mode vellumory-reflow-mode))))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest vellumory-terminal-cells-are-what-kitty-reads ()
  "An image goes out in pieces no longer than the protocol allows, wrapped
for tmux when in tmux, and its cells name their row and column."
  (require 'vellumory-terminal)
  (should (= 297 (length vellumory-terminal--marks)))
  (let* ((png (make-string 9000 ?A))
         (commands (vellumory-terminal--commands 66051 png 70 38)))
    (should (= 3 (length commands)))
    (should (string-prefix-p "a=T,U=1,q=2,f=100,i=66051,c=70,r=38,m=1;AAA" (car commands)))
    (should (string-prefix-p "m=0;" (nth 2 commands)))
    (should (equal png (mapconcat (lambda (command) (cadr (split-string command ";"))) commands)))
    (should (equal "\e_Gm=0;A\e\\" (vellumory-terminal--wrap "m=0;A" nil)))
    (should (equal "\ePtmux;\e\e_Gm=0;A\e\e\\\e\\" (vellumory-terminal--wrap "m=0;A" t))))
  (let ((line (vellumory-terminal--line 66051 1 70 nil)))
    (should (= 70 (length line)))
    (should (equal "#010203" (plist-get (get-text-property 0 'face line) :foreground)))
    (should (get-text-property 0 'composition line))
    (should-not (get-text-property 1 'composition line)))
  (should (get-text-property 69 'composition (vellumory-terminal--line 66051 1 70 t)))
  ;; An A4 page 100 cells of 10x20 pixels wide: 70 lines, filled by the picture.
  (pcase-let ((`(,rows ,width) (vellumory-terminal--geometry '((width . 595.0) (height . 842.0)) 100 '(10 . 20))))
    (should (= rows 70))
    (should (<= (* rows 20) (* width (/ 842.0 595)) (+ (* rows 20) 2)))
    (should (<= width 1000))))

(defun vellumory-test--terminal-page (page)
  "The image numbers of PAGE, from the top, if all of it is shown in a terminal."
  (let ((numbers (mapcar (lambda (part) (cdr (assq part vellumory-terminal--shown))) (vellumory-terminal--parts page))))
    (and (not (memq nil numbers)) numbers)))

(ert-deftest vellumory-terminals-that-draw-images-show-pages ()
  "In such a terminal a document shows its pages, sends each near one once,
gives the images back that are far away, and leaves at the place reached."
  (require 'vellumory-terminal)
  (let* ((dir (make-temp-file "vellumory-tty-" t))
         (file (expand-file-name "paper.pdf" dir))
         (vellumory-state-directory (expand-file-name "state" dir))
         (program (getenv "VELLUMORY_TEST_PROGRAM")) (fixture (getenv "VELLUMORY_TEST_PDF"))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" dir))
                                    process-environment))
         (vellumory-program program) (vellumory-terminal--keep 2) sent)
    (skip-unless (and program fixture))
    (copy-file fixture file)
    (unwind-protect
        (cl-letf (((symbol-function 'vellumory--shows-pages-p) #'ignore)
                  ((symbol-function 'vellumory-terminal--draws-p) #'always)
                  ((symbol-function 'vellumory-terminal--facts) (lambda (_) '(:draws t)))
                  ((symbol-function 'vellumory-terminal--measure-cell) (lambda (_) '(10 . 20)))
                  ((symbol-function 'vellumory-terminal--send)
                   (lambda (commands) (setq sent (append sent commands)))))
          (save-window-excursion
            (delete-other-windows)
            (switch-to-buffer "*scratch*")
            (switch-to-buffer (vellumory-open file t))
            (when vellumory--pages (vellumory--narrow-window-reflow (selected-window)))
            (should (vellumory-test--wait
                     (lambda () (with-current-buffer (window-buffer)
                                  (and (eq major-mode 'vellumory-terminal-mode)
                                       (vellumory-test--terminal-page 0) (vellumory-test--terminal-page 1))))))
            (with-current-buffer (window-buffer)
              (goto-char (point-min))
              (should (eq vellumory-terminal--placeholder (char-after)))
              (should (seq-some (lambda (command) (string-prefix-p "a=T,U=1" command)) sent))
              (let ((count (length sent)))
                (vellumory-terminal--refresh)
                (should (= count (length sent))))
              (vellumory-terminal-goto-page 3)
              (should (vellumory-test--wait (lambda () (vellumory-test--terminal-page 2))))
              (vellumory-terminal--refresh)
              (should-not (memq 0 (mapcar (lambda (entry) (vellumory-terminal--part-page (car entry)))
                                          vellumory-terminal--shown)))
              (should (seq-some (lambda (command) (string-prefix-p "a=d,d=I" command)) sent))
              ;; A graphical command leaves these pages alone.
              (let ((size (buffer-size)))
                (should-error (vellumory--layout) :type 'user-error)
                (should (= size (buffer-size))))
              ;; Like a book: a cover, then two by two, turned together.
              (vellumory-toggle-book-view)
              (should (equal '(nil 0) (aref vellumory-terminal--spreads 0)))
              (should (equal '(1 2) (aref vellumory-terminal--spreads 2)))
              (should (= 1 (car (vellumory-terminal--here))))
              (should (vellumory-test--wait (lambda () (and (vellumory-test--terminal-page 1)
                                                            (vellumory-test--terminal-page 2)))))
              (goto-char (aref vellumory-terminal--starts 1))
              (should (= (- (line-end-position) (point)) (* 2 vellumory-terminal--columns)))
              (vellumory-terminal-up 1)
              (should (= 0 (car (vellumory-terminal--here))))
              ;; The cover is drawn to its last line, beside an empty place.
              (should (vellumory-test--wait (lambda () (vellumory-test--terminal-page 0))))
              (goto-char (aref vellumory-terminal--starts 0))
              (dotimes (_ (aref vellumory-terminal--rows 0))
                (should (equal (string ?\s vellumory-terminal--placeholder)
                               (buffer-substring-no-properties (+ (point) vellumory-terminal--columns -1)
                                                               (+ (point) vellumory-terminal--columns 1))))
                (forward-line 1))
              (vellumory-toggle-book-view)
              (should (equal '(2) (aref vellumory-terminal--spreads 2)))
              ;; Found text is marked in the page's picture, and gone to.
              (vellumory-terminal-goto-page 1)
              (let ((source vellumory-terminal--source))
                (cl-flet ((marked (page kind)
                            (vellumory-test--wait
                             (lambda ()
                               (and (vellumory-test--terminal-page page)
                                    (seq-some (lambda (part)
                                                (seq-contains-p
                                                 (alist-get 'kinds (alist-get part vellumory-terminal--marked)) kind))
                                              (vellumory-terminal--parts page)))))))
                  (with-current-buffer source
                    (vellumory--search-begin "vellumory" nil (vellumory--place)))
                  (should (marked 0 1))
                  (vellumory-terminal-search-next)
                  (should (marked 1 1))
                  (should (= 1 (car (vellumory-terminal--here))))
                  (vellumory-terminal-history-back)
                  (should (= 0 (car (vellumory-terminal--here))))
                  (vellumory-terminal-escape)
                  (should (vellumory-test--wait (lambda () (null vellumory-terminal--marked))))
                  ;; The caret selects; its keys are here while it is on.
                  (vellumory-terminal-visual)
                  (should vellumory-terminal-caret-mode)
                  (call-interactively (key-binding (kbd "w")))
                  (should (marked 0 2))
                  (should (marked 0 5))
                  ;; Only what a step changes is sent again.
                  (should (vellumory-test--wait (lambda () (null vellumory-terminal--asked))))
                  (let ((before (vellumory-test--terminal-page 0)))
                    (should (> (length before) 3))
                    (call-interactively (key-binding (kbd "l")))
                    (should (vellumory-test--wait (lambda () (and (null vellumory-terminal--asked)
                                                                  (not (equal before (vellumory-test--terminal-page 0)))))))
                    (should (>= 2 (length (seq-difference (vellumory-test--terminal-page 0) before)))))
                  (let (kill-ring)
                    (call-interactively (key-binding (kbd "y")))
                    (should (string-prefix-p "Vellumory" (car kill-ring))))
                  (should-not vellumory-terminal-caret-mode)
                  ;; An annotation changes the file; the pages show the new one.
                  (vellumory-terminal-visual)
                  (call-interactively (key-binding (kbd "w")))
                  (should (marked 0 2))
                  (let ((hash (buffer-local-value 'vellumory--hash source)))
                    (call-interactively (key-binding (kbd "a h")))
                    (should (vellumory-test--wait
                             (lambda () (and (not (equal hash (buffer-local-value 'vellumory--hash source)))
                                             (vellumory-test--terminal-page 0)))))
                    (when vellumory-terminal-caret-mode (vellumory-terminal--caret #'vellumory-caret-quit))
                    (vellumory-terminal-undo)
                    (should (vellumory-test--wait
                             (lambda () (and (equal hash (buffer-local-value 'vellumory--hash source))
                                             (vellumory-test--terminal-page 0))))))))
              (vellumory-terminal-goto-page 3)
              (let ((source vellumory-terminal--source))
                (vellumory-terminal-quit)
                (should (= 2 (alist-get 'page (buffer-local-value 'vellumory--last-position source))))))
            (should-not (memq (buffer-local-value 'major-mode (window-buffer))
                              '(vellumory-mode vellumory-terminal-mode)))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest vellumory-reflow-shows-held-pages-again-and-renders-each-once ()
  "Reading on renders only the pages that arrive; a jump back to a page
still held shows it, though no reply comes for it."
  (require 'vellumory-reflow)
  (let ((source (generate-new-buffer " *vellumory-test-reflow-source*"))
        (renders 0) queue buffer)
    (cl-letf (((symbol-function 'vellumory--rpc)
               (lambda (_method params callback &rest _)
                 (setq queue (append queue (list (list (alist-get 'page params) (current-buffer) callback))))))
              ((symbol-function 'vellumory--page-description) (lambda (page) (number-to-string (1+ page)))))
      (let ((answer
             (lambda ()
               (while queue
                 (pcase-let ((`(,page ,asker ,callback) (pop queue)))
                   (with-current-buffer asker
                     (funcall callback
                              `((result . ,(format "<vellumory-page size=\"10\"><p y=\"0.1\">%s</p></vellumory-page>"
                                                   (mapconcat (lambda (_) (format "page %d words" page))
                                                              (number-sequence 1 160) " "))))))))))
            (count (lambda (&rest _) (cl-incf renders))))
        (advice-add 'vellumory-reflow--render :before count)
        (unwind-protect
            (save-window-excursion
              (with-current-buffer source
                (setq vellumory--pages (make-vector 40 '((width . 612) (height . 792)))))
              (setq buffer (vellumory-reflow--buffer-for source))
              (set-window-buffer (selected-window) buffer)
              (with-current-buffer buffer
                (setq vellumory-reflow--width 70 vellumory-reflow--target (cons 0 0.0))
                (vellumory-reflow--fetch '(0 1 2))
                (funcall answer)
                (dotimes (page 16)
                  (when-let* ((bounds (vellumory-reflow--page-bounds page)))
                    (set-window-start (selected-window) (car bounds))
                    (vellumory-reflow--want)
                    (let ((before renders))
                      (funcall answer)
                      ;; Two pages are asked for at a time.
                      (should (<= (- renders before) 2)))))
                (should (> vellumory-reflow--first 0))
                (vellumory-reflow-goto-page 1)
                (funcall answer)
                (should (eql vellumory-reflow--first 0))
                (should (> (buffer-size) 1000))))
          (advice-remove 'vellumory-reflow--render count)
          (when (buffer-live-p buffer) (kill-buffer buffer))
          (kill-buffer source))))))

(ert-deftest vellumory-cli-tells-its-caller-of-a-failure ()
  "A run that fails calls the failure function, with the worker's words."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM"))
         (directory (make-temp-file "vellumory-cli-" t))
         (process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory))
                                    process-environment))
         (vellumory-program program)
         said answered)
    (skip-unless program)
    (unwind-protect
        (with-temp-buffer
          (vellumory--cli (list "info" (expand-file-name "missing.pdf" directory))
                          (lambda (_) (setq answered t)) nil nil
                          (lambda (text) (setq said text)))
          (should (vellumory-test--wait (lambda () said)))
          (should (stringp said))
          (should-not answered))
      (delete-directory directory t))))

(ert-deftest vellumory-compress-more-is-its-own-edit ()
  "The slow compression is asked for by name, and a qpdf without it explained."
  (let (operation)
    (cl-letf (((symbol-function 'vellumory--edit) (lambda (op &rest _) (setq operation op))))
      (call-interactively (keymap-lookup vellumory-edit-map "C"))
      (should (equal operation '((op . "compress-more"))))
      (call-interactively (keymap-lookup vellumory-edit-map "c"))
      (should (equal operation '((op . "compress")))))
    (should (equal (vellumory--run-label '("edit" "f" "{\"op\":\"compress-more\"}") nil) "Compressing"))
    (should (string-match-p "built without Zopfli"
                            (vellumory-edit--explain
                             "qpdf failed (2): qpdf: QPDF_ZOPFLI=force, and zopfli support is not enabled")))))

(ert-deftest vellumory-edit-explains-an-old-worker ()
  "An operation the worker does not know is said as a too old worker."
  (should (string-match-p "older than the Lisp.*vellumory-download-worker"
                          (vellumory-edit--explain "unknown operation transform")))
  (should (equal (vellumory-edit--explain "qpdf failed") "qpdf failed"))
  ;; The system's errors: a bare name is a program, a path a file.
  (pcase-dolist (`(,said . ,plain)
                 '(("no such file or directory (error code: 2)\n  file: ocrmypdf" . "The program ocrmypdf is not installed")
                   ("no such file or directory (error code: 2)\n  file: /x/none.pdf" . "No such file: /x/none\\.pdf\\'")
                   ("permission denied (error code: 13)\n  file: /x/store" . "No permission for /x/store\\'")
                   ("resource exhausted (error code: 28, no space left on device)\n  file: /x/paper.pdf.vellumory-12-34"
                    . "The disk is full: /x/paper\\.pdf was not written")
                   ("device busy (error code: 16)\n  file: /x/a.pdf" . "device busy: /x/a\\.pdf")
                   ("no objects found" . "not a PDF")))
    (should (string-match-p plain (vellumory-edit--explain said))))
  (should-not (vellumory-edit--explain nil)))

(ert-deftest vellumory-download-worker-checks-unpacks-and-uses-it ()
  "This version's archive for this system is fetched with its sum, checked,
unpacked under the data directory and used; one that does not match its
sum installs nothing and leaves the worker there."
  (skip-unless (and (executable-find "tar") (executable-find "xz")))
  (let* ((root (make-temp-file "vellumory-workers-" t))
         (process-environment (cons (concat "XDG_DATA_HOME=" root) process-environment))
         (vellumory-version "0.0.9") (system-type 'gnu/linux) (system-configuration "x86_64-pc-linux-gnu")
         (vellumory-release-url "https://example.org/releases/download/")
         (vellumory-program "vellumory")
         (name "vellumory-0.0.9-x86_64-linux") (source (expand-file-name "source" root))
         (tarball (expand-file-name "archive.tar.xz" root)) fetched)
    (unwind-protect
        (progn
          (make-directory (expand-file-name (concat name "/bin") source) t)
          (let ((worker (expand-file-name (concat name "/bin/vellumory") source)))
            (with-temp-file worker (insert "#!/bin/sh\necho worker\n"))
            (set-file-modes worker #o755))
          (should (zerop (call-process "tar" nil nil nil "-cJf" tarball "-C" source name)))
          (let* ((archive (with-temp-buffer (set-buffer-multibyte nil)
                                            (insert-file-contents-literally tarball) (buffer-string)))
                 (sum (format "%s  %s.tar.xz\n" (secure-hash 'sha256 archive) name))
                 (url (format "https://example.org/releases/download/v0.0.9/%s.tar.xz" name))
                 (installed (expand-file-name (concat "vellumory/workers/" name "/bin/vellumory") root)))
            (cl-letf (((symbol-function 'vellumory--fetch)
                       (lambda (address) (push address fetched) (if (string-suffix-p ".sha256" address) sum archive))))
              (should-not (vellumory-downloaded-program))
              (should (equal (vellumory-download-worker) installed))
              (should (equal fetched (list (concat url ".sha256") url)))
              (should (equal vellumory-program installed))
              (should (equal (vellumory-downloaded-program) installed))
              ;; Unpacked in a scratch directory that is gone.
              (should (equal (directory-files (expand-file-name "vellumory/workers" root) nil "\\`[^.]") (list name)))
              (should-not (directory-files (expand-file-name "vellumory/workers" root) nil "\\`\\.unpack-"))
              (setq sum (concat (make-string 64 ?0) "  " name ".tar.xz\n"))
              (should-error (vellumory-download-worker))
              (should (equal (vellumory-downloaded-program) installed)))))
      (delete-directory root t))))

(ert-deftest vellumory-download-only-where-archives-are-and-over-https ()
  "Archives exist for x86_64 Linux, Apple silicon and (after 0.1.3) aarch64 Linux, over HTTPS
only, and a batch Emacs never downloads one."
  (let ((system-type 'gnu/linux) (system-configuration "x86_64-pc-linux-gnu"))
    (should (equal (vellumory--archive-system) "x86_64-linux")))
  (let ((system-type 'darwin) (system-configuration "aarch64-apple-darwin24.1.0"))
    (should (equal (vellumory--archive-system) "aarch64-darwin")))
  ;; aarch64 Linux: from the release after 0.1.3 on.
  (let ((system-type 'gnu/linux) (system-configuration "aarch64-unknown-linux-gnu"))
    (let ((vellumory-version "0.1.3")) (should-not (vellumory--archive-system)))
    (let ((vellumory-version "0.1.4")) (should (equal (vellumory--archive-system) "aarch64-linux"))))
  (dolist (configuration '("riscv64-unknown-linux-gnu" "x86_64-w64-mingw32"))
    (let ((system-type (if (string-match-p "mingw" configuration) 'windows-nt 'gnu/linux))
          (system-configuration configuration))
      (should-not (vellumory--archive-system))))
  (should-error (vellumory--fetch "http://example.org/vellumory.tar.xz"))
  ;; A release without this system's archive is said as that, not as a 404.
  (let ((system-type 'gnu/linux) (system-configuration "x86_64-pc-linux-gnu"))
    (cl-letf (((symbol-function 'vellumory--fetch)
               (lambda (url) (signal 'vellumory-no-archive (list url)))))
      (should (string-match-p "has no prebuilt worker for x86_64-linux"
                              (cadr (should-error (vellumory-download-worker) :type 'user-error)))))
    ;; With an earlier release that has one, its worker is taken, and found
    ;; again; this version's takes its place once it can be had.
    (skip-unless (and (executable-find "tar") (executable-find "xz")))
    (let* ((root (make-temp-file "vellumory-fallback-" t))
           (process-environment (cons (concat "XDG_DATA_HOME=" root) process-environment))
           (vellumory-version "0.0.9") (vellumory--earlier-releases '("0.0.8"))
           (vellumory-program "vellumory") (missing t) (built nil)
           ;; Each archive is made once: tar keeps times in whole seconds,
           ;; so one made again a second later has other bytes than the
           ;; one its sum was taken of.
           (archive-of
            (lambda (name)
              (or (cdr (assoc name built))
                  (let ((source (expand-file-name (concat "source-" name) root))
                        (tarball (expand-file-name (concat name ".tar.xz") root)))
                    (make-directory (expand-file-name (concat name "/bin") source) t)
                    (let ((worker (expand-file-name (concat name "/bin/vellumory") source)))
                      (with-temp-file worker (insert "#!/bin/sh\necho worker\n"))
                      (set-file-modes worker #o755))
                    (should (zerop (call-process "tar" nil nil nil "-cJf" tarball "-C" source name)))
                    (let ((bytes (with-temp-buffer (set-buffer-multibyte nil)
                                                   (insert-file-contents-literally tarball) (buffer-string))))
                      (push (cons name bytes) built)
                      bytes)))))
           (installed (lambda (version)
                        (expand-file-name (format "vellumory/workers/vellumory-%s-x86_64-linux/bin/vellumory" version)
                                          root))))
      (unwind-protect
          (cl-letf (((symbol-function 'vellumory--fetch)
                     (lambda (url)
                       (let* ((version (if (string-match-p "/v0\\.0\\.9/" url) "0.0.9" "0.0.8"))
                              (name (format "vellumory-%s-x86_64-linux" version)))
                         (when (and missing (equal version "0.0.9")) (signal 'vellumory-no-archive (list url)))
                         (let ((archive (funcall archive-of name)))
                           (if (string-suffix-p ".sha256" url)
                               (format "%s  %s.tar.xz\n" (secure-hash 'sha256 archive) name)
                             archive))))))
            (should (equal (vellumory-download-worker) (funcall installed "0.0.8")))
            (should (equal (vellumory-downloaded-program) (funcall installed "0.0.8")))
            (setq missing nil)
            (should (equal (vellumory-download-worker) (funcall installed "0.0.9")))
            (should (equal (vellumory-downloaded-program) (funcall installed "0.0.9"))))
        (delete-directory root t))))
  (let ((vellumory-worker-auto-download t)
        (system-type 'gnu/linux) (system-configuration "x86_64-pc-linux-gnu"))
    (cl-letf (((symbol-function 'vellumory-download-worker) (lambda () (error "Downloaded in batch"))))
      (should-not (vellumory--offer-worker)))))

(ert-deftest vellumory-version-is-the-package-header ()
  "The version the download names is the package's, from its header."
  (require 'lisp-mnt)
  (should (equal vellumory-version (lm-version (locate-library "vellumory.el")))))

(ert-deftest vellumory-store-lists-forgets-restores-and-prunes ()
  "The store view: a forgotten history comes back; pruning frees its snapshots."
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (directory (make-temp-file "vellumory-store-" t))
         (file (expand-file-name "doc.pdf" directory))
         (other (expand-file-name "other.pdf" directory))
         (store (expand-file-name "store" directory))
         (process-environment (cons (concat "VELLUMORY_STORE=" store) process-environment))
         (vellumory-program program)
         (snapshots (lambda () (length (directory-files-recursively (expand-file-name "objects" store)
                                                                    "\\.pdf\\'"))))
         asked)
    (skip-unless (and program source))
    (require 'vellumory-store)
    (copy-file source file)
    (copy-file source other)
    (unwind-protect
        (let ((rotate "{\"op\":\"rotate\",\"pages\":[1],\"degrees\":90}"))
          (should (zerop (call-process program nil nil nil "edit" file rotate)))
          (should (zerop (call-process program nil nil nil "edit" file "{\"op\":\"select\",\"pages\":[3,1]}")))
          (should (zerop (call-process program nil nil nil "edit" other "{\"op\":\"select\",\"pages\":[2]}")))
          ;; The first state is shared by both documents: four snapshots, not five.
          (should (= (funcall snapshots) 4))
          (save-window-excursion
            (vellumory-store)
            (with-current-buffer "*Vellumory store*"
              (cl-flet ((row (name)
                          (cl-find-if (lambda (row) (string-suffix-p name (alist-get 'path row)))
                                      (mapcar #'car tabulated-list-entries)))
                        (at (name)
                          (goto-char (point-min))
                          (while (not (string-suffix-p name (or (alist-get 'path (tabulated-list-get-id)) "")))
                            (forward-line 1)
                            (when (eobp) (error "No line for %s" name)))))
                (should (vellumory-test--wait (lambda () (= (length tabulated-list-entries) 2))))
                (should (= (alist-get 'states (row "doc.pdf")) 3))
                ;; Two of its three states are its own; the first is shared.
                (should (< 0 (alist-get 'own (row "doc.pdf")) (alist-get 'bytes (row "doc.pdf"))))
                (should (string-match-p "2 documents, .* in 4 snapshots\\'" mode-line-process))
                ;; Nothing forgotten: pruning has nothing to do and does not ask.
                (let (said)
                  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (setq asked t) t))
                            ((symbol-function 'message)
                             (lambda (format-string &rest arguments)
                               (setq said (apply #'format format-string arguments)))))
                    (vellumory-store-prune)
                    (should (vellumory-test--wait (lambda () (string-match-p "Nothing to prune" (or said "")))))
                    (should-not asked)))
                ;; Forgetting keeps the snapshots and can be taken back.
                (at "doc.pdf")
                (vellumory-store-forget)
                (should (vellumory-test--wait (lambda () (alist-get 'forgotten (row "doc.pdf")))))
                (should (= (funcall snapshots) 4))
                (should (string-match-p "pruning frees .* (1 forgotten)" mode-line-process))
                (at "doc.pdf")
                (should-error (vellumory-store-forget) :type 'user-error)
                (vellumory-store-restore)
                (should (vellumory-test--wait (lambda () (not (alist-get 'forgotten (row "doc.pdf"))))))
                (should (zerop (call-process program nil nil nil "undo" file)))
                (should (zerop (call-process program nil nil nil "redo" file)))
                ;; A refused prune deletes nothing.
                (at "doc.pdf")
                (vellumory-store-forget)
                (should (vellumory-test--wait (lambda () (alist-get 'forgotten (row "doc.pdf")))))
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (setq asked t) nil)))
                  (vellumory-store-prune)
                  (should (vellumory-test--wait (lambda () asked)))
                  (should (= (funcall snapshots) 4)))
                ;; An accepted one frees what only the forgotten history named.
                (cl-letf (((symbol-function 'yes-or-no-p)
                           (lambda (prompt) (should (string-match-p "2 snapshots .* 1 forgotten history" prompt)) t)))
                  (vellumory-store-prune)
                  (should (vellumory-test--wait (lambda () (= (length tabulated-list-entries) 1))))
                  (should (= (funcall snapshots) 2)))
                ;; The other document still reaches its first, shared state.
                (should (zerop (call-process program nil nil nil "undo" other)))
                ;; A document that is gone is marked, and forgotten on request.
                (delete-file other)
                (vellumory-store-refresh)
                (should (vellumory-test--wait (lambda () (not (alist-get 'present (row "other.pdf"))))))
                (at "other.pdf")
                (should-error (vellumory-store-visit) :type 'user-error)
                (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                  (vellumory-store-forget-missing))
                (should (vellumory-test--wait (lambda () (alist-get 'forgotten (row "other.pdf")))))))))
      (when (get-buffer "*Vellumory store*") (kill-buffer "*Vellumory store*"))
      (delete-directory directory t))))

(ert-deftest vellumory-store-says-when-the-worker-is-older ()
  "A worker without the store commands is named as the reason, not run."
  (require 'vellumory-store)
  (let* ((directory (make-temp-file "vellumory-old-worker-" t))
         (old (expand-file-name "vellumory" directory))
         (vellumory-store--worker nil)
         (vellumory-program old))
    (unwind-protect
        (progn
          ;; As the worker of 0.1.3 answers a command it does not know.
          (with-temp-file old (insert "#!/bin/sh\nexit 1\n"))
          (set-file-modes old #o755)
          (with-temp-buffer
            (let ((err (should-error (vellumory-store-refresh) :type 'user-error)))
              (should (string-match-p "older than the Lisp" (cadr err)))))
          (should (equal vellumory-store--worker (cons old nil))))
      (delete-directory directory t))))

;;;; The reading record and the dashboard

(require 'vellumory-dashboard)

(defmacro vellumory-test--with-record (&rest body)
  "Run BODY with a reading record of its own, in `directory'."
  (declare (indent 0))
  `(let* ((directory (file-truename (make-temp-file "vellumory-reading-" t)))
          (vellumory-state-directory (expand-file-name "state" directory))
          (vellumory-reading-log t) (vellumory-reading-exclude nil) (vellumory-reading-goal nil)
          (vellumory-reading-day-start 0) (vellumory-reading-page-seconds '(5 . 300))
          (vellumory-reading--now nil) (vellumory-reading--sitting nil) (vellumory-reading--cache nil)
          (vellumory-reading--described (make-hash-table :test #'equal))
          (vellumory-dashboard--covers (make-hash-table :test #'equal))
          (vellumory-dashboard--queue nil) (vellumory-dashboard--asked (make-hash-table :test #'equal)))
     (unwind-protect (progn ,@body)
       (delete-directory directory t))))

(defun vellumory-test--read (file pages start &optional count)
  "Record that PAGES, a list of (PAGE . SECONDS), of FILE were read from START on."
  (let ((id (vellumory-reading-id file)))
    (vellumory-reading--append
     `((d . ,id) (o . ,start) (f . ,file) (n . ,(or count 10)))
     `((d . ,id) (t . ,start) (e . ,(+ start (apply #'+ (mapcar #'cdr pages)))) (n . ,(or count 10))
       (r . ,(vconcat (mapcar (lambda (pair) (vector (car pair) (cdr pair))) pages)))))
    id))

(ert-deftest vellumory-reading-time-goes-to-the-pages-shown ()
  "Time belongs to the pages shown; a long pause counts up to the limit only."
  (vellumory-test--with-record
    (let ((time 1000000.0))
      (cl-letf (((symbol-function 'float-time) (lambda (&rest _) time)))
        (vellumory-reading--count '("a" (1) 10))
        (setq time (+ time 40))
        (vellumory-reading--count '("a" (2 3) 10))
        (setq time (+ time 5000))
        (vellumory-reading--count '("b" (1) 4))
        ;; Of the first document all is written, as another one is read now.
        (should-not vellumory-reading--sitting)
        (setq time (+ time 7))
        (vellumory-reading-leave)))
    (vellumory-reading--append '((d . "a") (f . "/a.pdf")) '((d . "b") (f . "/b.pdf")))
    (let* ((documents (vellumory-reading-documents))
           (a (cl-find "a" documents :key #'vellumory-doc-id :test #'equal))
           (b (cl-find "b" documents :key #'vellumory-doc-id :test #'equal)))
      (should (equal (nth 2 (car (vellumory-doc-sittings a))) '((1 . 40) (2 . 150) (3 . 150))))
      (should (= 7 (plist-get (vellumory-reading-figures b) :seconds)))
      (should (= #o600 (file-modes (vellumory-reading-file)))))))

(ert-deftest vellumory-reading-figures-say-how-far-and-how-long ()
  "Progress, pace, time left, and when a document counts as finished."
  (vellumory-test--with-record
    (let ((start (- (floor (float-time)) 1000)))
      (vellumory-test--read "/x.pdf" '((1 . 60) (2 . 60) (3 . 2) (4 . 60)) start)
      ;; A glance at another page does not move the reader's place.
      (vellumory-test--read "/x.pdf" '((9 . 2)) (+ start 300))
      ;; Read once: what follows is read by itself, and adds up with it.
      (should (= 1 (length (vellumory-reading-documents))))
      ;; A line a crash cut short costs only itself.
      (write-region "{\"d\":\"zz\",\"t\":12\n" nil (vellumory-reading-file) t 'quiet)
      (vellumory-test--read "/y.pdf" '((1 . 30) (2 . 30) (4 . 30)) start 4)
      (let ((x (vellumory-reading-figures (car (cl-remove "/x.pdf" (vellumory-reading-documents)
                                                          :key #'vellumory-doc-file :test-not #'equal))))
            (y (vellumory-reading-figures (car (cl-remove "/y.pdf" (vellumory-reading-documents)
                                                          :key #'vellumory-doc-file :test-not #'equal)))))
        (should (= 3 (plist-get x :read)))
        (should (= 60 (plist-get x :average)))
        (should (= 0.4 (plist-get x :progress)))
        (should (= 360 (plist-get x :left)))
        (should (eq 'reading (plist-get x :status)))
        (should (eq 'finished (plist-get y :status)))
        (should-not (plist-get y :left))))))

(ert-deftest vellumory-reading-streaks-count-days-in-a-row ()
  "Today, not over yet, does not end a row; a day without reading does."
  (let ((days (make-hash-table)) (today (vellumory-reading-today)))
    (dolist (ago '(1 2 3 6 7 8 9)) (puthash (- today ago) '(600 3 nil) days))
    (puthash (- today 4) '(20 0 nil) days)
    (should (equal '(3 . 4) (vellumory-reading-streaks days)))
    (remhash (- today 1) days)
    (should (equal '(0 . 4) (vellumory-reading-streaks days)))))

(ert-deftest vellumory-reading-record-is-made-by-reading ()
  "A document shown is recorded; not a confidential or an excluded one."
  (vellumory-test--with-record
    (let ((file (expand-file-name "paper.pdf" directory)) (time 1000000.0))
      (write-region "" nil file nil 'quiet)
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (cl-letf (((symbol-function 'float-time) (lambda (&rest _) time)))
            (setq major-mode 'vellumory-mode)
            (setq-local vellumory--pages (make-vector 3 '((width . 1) (height . 1))) vellumory--current-page 1
                        vellumory--source-file file vellumory--spread-of [])
            (let ((vellumory-reading-exclude '("paper"))) (vellumory-reading-look))
            (should-not (file-exists-p (vellumory-reading-file)))
            (setq-local vellumory--password "secret")
            (vellumory-reading-look)
            (should-not (file-exists-p (vellumory-reading-file)))
            (setq-local vellumory--password nil)
            (vellumory-reading-look)
            (setq time (+ time 30))
            (vellumory-reading-look)
            (vellumory-reading-leave)
            (setq major-mode 'fundamental-mode))))
      (let ((document (car (vellumory-reading-documents))))
        (should (equal file (vellumory-doc-file document)))
        (should (equal '((2 . 30)) (nth 2 (car (vellumory-doc-sittings document)))))
        ;; Forgetting it leaves no trace.
        (vellumory-reading-forget (list document))
        (should-not (vellumory-reading-documents))
        (with-temp-buffer
          (insert-file-contents (vellumory-reading-file))
          (should (= (point-min) (point-max))))))))

(ert-deftest vellumory-dashboard-lists-marks-filters-and-tells-more ()
  "The dashboard's sections, marks, filter, details and day view."
  (vellumory-test--with-record
    (let* ((one (expand-file-name "one.pdf" directory)) (two (expand-file-name "two.epub" directory))
           (start (- (floor (float-time)) 400)) (vellumory-program "no-such-worker"))
      (write-region "" nil one nil 'quiet)
      (vellumory-test--read one '((1 . 60) (2 . 60) (3 . 60)) start)
      (vellumory-test--read two '((1 . 60)) (- start 900000))
      (save-window-excursion
        (vellumory-dashboard)
        (unwind-protect
            (cl-flet ((says (regexp) (save-excursion (goto-char (point-min)) (re-search-forward regexp nil t)))
                      (at (name) (goto-char (point-min)) (re-search-forward "Documents  ") (search-forward name)))
              (should (says "Today +3 min +3 pages"))
              (should (says "page 3 of 10, about 7 min left"))
              ;; A file that is gone is not offered to go on with, but listed.
              (should (= 1 (how-many "two\\.epub" (point-min) (says "Statistics"))))
              (at "one.pdf")
              (vellumory-dashboard-finish)
              (should-not (says "Continue reading"))
              (should (equal one (vellumory-doc-file (vellumory-dashboard--at 'vellumory-document))))
              (vellumory-dashboard-finish)
              (should (says "Continue reading"))
              (vellumory-dashboard-filter "epub")
              (should (says "1 of 2 with \"epub\""))
              (vellumory-dashboard-filter "")
              (at "two.epub")
              (should-error (vellumory-dashboard-visit) :type 'user-error)
              (at "one.pdf")
              ;; Its annotations, as the worker listed them; a line goes to the page.
              (puthash (vellumory-doc-id (vellumory-dashboard--at 'vellumory-document))
                       '(((page . 2) (type . "Highlight") (contents . "a point\nto keep") (author . "Ada"))
                         ((page . 3) (type . "Text") (contents . "")))
                       vellumory-dashboard--notes)
              (vellumory-dashboard-details)
              (should (says "A page takes +60 s"))
              (should (says "pages 1 to 3"))
              (should (says "Notes and highlights +2"))
              (goto-char (point-min))
              (should (re-search-forward "page 2 +Highlight +a point to keep +Ada" nil t))
              (should (= 2 (vellumory-dashboard--at 'vellumory-page)))
              (should (says "page 3 +Text +no text"))
              ;; Read again when the view is refreshed.
              (vellumory-dashboard--forget-notes)
              (should (= 0 (hash-table-count vellumory-dashboard--notes)))
              (vellumory-dashboard-day)
              (should (says "pages 1 to 3 +one\\.pdf"))
              (vellumory-dashboard-previous-day)
              (should (= vellumory-dashboard--day (1- (vellumory-reading-today)))))
          (dolist (name '("*Vellumory*" "*Vellumory reading*")) (when (get-buffer name) (kill-buffer name))))))))

(ert-deftest vellumory-dashboard-is-there-before-any-document ()
  "In a fresh Emacs, by the autoloads alone, each command finds what it needs."
  (vellumory-test--with-record
    (let ((file (expand-file-name "a.pdf" directory)) (lisp (file-name-directory (locate-library "vellumory"))))
      (write-region "" nil file nil 'quiet)
      (dolist (form `((vellumory-dashboard) (vellumory-reading-add '(,file))
                      (vellumory-reading-export ,(expand-file-name "a.csv" directory))
                      (with-temp-buffer (org-mode) (org-dblock-write:vellumory-reading nil))))
        (with-temp-buffer
          (let ((process-environment (cons (concat "XDG_STATE_HOME=" directory) process-environment)))
            (should (equal (cons form 0)
                           (cons form (call-process (expand-file-name invocation-name invocation-directory) nil t nil
                                                    "-Q" "--batch" "-L" lisp "-l" "vellumory-autoloads"
                                                    "--eval" (prin1-to-string form)))))))))))

(ert-deftest vellumory-dashboard-knows-a-renamed-document ()
  "What was read under a file's old name counts for the file that is there."
  (vellumory-test--with-record
    (let ((new (expand-file-name "new.pdf" directory)) (start (- (floor (float-time)) 4000)))
      (write-region "" nil new nil 'quiet)
      (dolist (file (list (expand-file-name "old.pdf" directory) new))
        (vellumory-reading--append `((d . ,(vellumory-test--read file '((2 . 50)) start)) (h . "same")))
        (cl-incf start 1000))
      ;; Changed since it was renamed, it is still the same one.
      (vellumory-reading--append `((d . ,(vellumory-reading-id new)) (h . "other")))
      (let ((entries (vellumory-dashboard--documents)))
        (should (= 1 (length entries)))
        (should (equal new (vellumory-doc-file (caar entries))))
        (should (= 100 (plist-get (cdar entries) :seconds)))
        ;; Forgetting it forgets what it was called before.
        (cl-letf (((symbol-function 'yes-or-no-p) #'always) ((symbol-function 'vellumory-dashboard--draw) #'ignore))
          (vellumory-dashboard-forget (caar entries)))
        (should-not (vellumory-reading-documents))))))

(ert-deftest vellumory-reading-record-survives-crashes-and-other-emacsen ()
  "A cut last line costs itself only; late lines, forgetting elsewhere, buffers."
  (vellumory-test--with-record
    (let* ((start (- (floor (float-time)) 9000)) (record (vellumory-reading-file))
           (ids (lambda () (sort (mapcar #'vellumory-doc-file (vellumory-reading-documents)) #'string<))))
      (vellumory-test--read "/a.pdf" '((5 . 60)) (+ start 5000))
      (write-region "{\"d\":\"zz" nil record t 'quiet)
      (vellumory-test--read "/b.pdf" '((1 . 60)) start)
      (should (equal '("/a.pdf" "/b.pdf") (funcall ids)))
      ;; Written late: neither the place nor the last time go back.
      (vellumory-test--read "/a.pdf" '((2 . 60)) start)
      (let* ((a (cl-find "/a.pdf" (vellumory-reading-documents) :key #'vellumory-doc-file :test #'equal))
             (figures (vellumory-reading-figures a)))
        (should (= 5 (plist-get figures :page)))
        (should (= (+ start 5060) (plist-get figures :last)))
        (should (= (+ start 5000) (caar (vellumory-doc-sittings a)))))
      ;; Another Emacs forgets what is being read here: it is introduced again.
      (vellumory-reading--introduce "c" "/c.pdf" "h" 9)
      (let ((vellumory-reading--described (make-hash-table :test #'equal)))
        (vellumory-reading-forget (list (make-vellumory-doc :id "c"))))
      (should (equal '("/a.pdf" "/b.pdf") (funcall ids)))
      (setq vellumory-reading--sitting (list "c" 9 (- start 100) (- start 10) (list (cons 1 90.0))))
      (vellumory-reading--write)
      (should (equal '("/a.pdf" "/b.pdf" "/c.pdf") (funcall ids)))
      ;; What is added while something is forgotten is kept.
      (let ((flush (symbol-function 'flush-lines)) added)
        (cl-letf (((symbol-function 'flush-lines)
                   (lambda (&rest arguments)
                     (unless added (setq added t) (vellumory-test--read "/d.pdf" '((1 . 60)) start))
                     (apply flush arguments))))
          (vellumory-reading-forget (list (make-vellumory-doc :id "c")))))
      (should (equal '("/a.pdf" "/b.pdf" "/d.pdf") (funcall ids)))
      ;; Nothing is asked though a buffer visits the record.
      (let ((buffer (find-file-noselect record)) (create-lockfiles t))
        (unwind-protect (cl-letf (((symbol-function 'userlock--ask-user-about-supersession-threat)
                                   (lambda (&rest _) (error "Asked"))))
                          (vellumory-test--read "/e.pdf" '((1 . 60)) start)
                          (vellumory-test--read "/f.pdf" '((1 . 60)) start))
          (kill-buffer buffer)))
      (should (= 5 (length (funcall ids)))))))

(ert-deftest vellumory-reading-asks-a-slow-directory-once ()
  "A server that is away delays the dashboard once, not for each document."
  (require 'vellumory-reading)
  (let ((vellumory-reading--slow nil) (asked nil) (there (symbol-function 'file-exists-p)))
    (cl-letf (((symbol-function 'file-exists-p)
               (lambda (file)
                 (if (not (string-prefix-p "/away/" file)) (funcall there file)
                   (push file asked) (sleep-for 0.6) nil))))
      (should-not (vellumory-reading--there-p "/away/a.pdf"))
      (should (vellumory-reading--there-p "/away/b.pdf"))
      (should (equal '("/away/a.pdf") asked))
      ;; Others are asked as ever, this one again after a while.
      (should-not (vellumory-reading--there-p "/nowhere-at-all/c.pdf"))
      (setcdr (assoc "/away/" vellumory-reading--slow) (- (float-time) 301))
      (should-not (vellumory-reading--there-p "/away/b.pdf"))
      (should (= 2 (length asked))))))

(ert-deftest vellumory-reading-statistics-count-pages-hours-and-days-once ()
  "A page once a day; seconds in the hours they fell in; days by the clock."
  (vellumory-test--with-record
    (let ((start (floor (float-time (encode-time '(0 30 13 11 11 2026 nil -1 nil))))) (hours (make-vector 24 0)))
      ;; One page for six minutes, written down six times.
      (dotimes (i 6) (vellumory-test--read "/a.pdf" '((7 . 60)) (+ start (* 60 i))))
      (let ((days (vellumory-reading-days (vellumory-reading-documents))))
        (should (equal '(360 1) (seq-take (gethash (vellumory-reading-day start) days) 2))))
      (vellumory-dashboard--spread hours start (+ start 7200) 3600)
      (should (equal '(900 1800 900) (mapcar #'round (list (aref hours 13) (aref hours 14) (aref hours 15))))))
    ;; Where the clock was put forward that night, half past four is after four.
    (let ((vellumory-reading-day-start 4) (zone (getenv "TZ")))
      (unwind-protect
          (progn
            (set-time-zone-rule "CET-1CEST,M3.5.0,M10.5.0/3")
            (cl-flet ((day (hour minute date month)
                        (- (vellumory-reading-day (float-time (encode-time (list 0 minute hour date month 2026 nil -1 nil))))
                           (calendar-absolute-from-gregorian (list month date 2026)))))
              (should (equal '(-1 0 -1 0) (list (day 3 30 29 3) (day 4 30 29 3) (day 3 30 25 10) (day 4 30 25 10))))))
        (set-time-zone-rule zone)))))

(ert-deftest vellumory-reading-marks-give-way-to-reading ()
  "What was to be read is being read, then finished; unmarking is a choice too."
  (vellumory-test--with-record
    (let* ((file (expand-file-name "a.pdf" directory)) (now (floor (float-time)))
           (status (lambda () (plist-get (vellumory-reading-figures (car (vellumory-reading-joined))) :status))))
      (write-region "" nil file nil 'quiet)
      (vellumory-reading-add (list file))
      (should (eq 'to-read (funcall status)))
      (vellumory-test--read file '((1 . 60)) (+ now 10) 4)
      (should (eq 'reading (funcall status)))
      (vellumory-test--read file '((2 . 60) (3 . 60) (4 . 60)) (+ now 80) 4)
      (should (eq 'finished (funcall status)))
      ;; Neither an excluded document nor any with the record turned off.
      (let ((vellumory-reading-exclude '("a\\.pdf"))) (should-error (vellumory-reading-add (list file)) :type 'user-error))
      (let ((vellumory-reading-log nil)) (should-error (vellumory-reading-add (list file)) :type 'user-error)))))

(ert-deftest vellumory-dashboard-fetches-nothing-of-what-was-forgotten ()
  "The answer for a document forgotten meanwhile is dropped."
  (vellumory-test--with-record
    (let ((file (expand-file-name "a.pdf" directory)) then)
      (write-region "" nil file nil 'quiet)
      (vellumory-test--read file '((1 . 60)) 1000000)
      (cl-letf (((symbol-function 'vellumory-dashboard--next) #'ignore)
                ((symbol-function 'vellumory-dashboard--draw) #'ignore) ((symbol-function 'yes-or-no-p) #'always))
        (vellumory-dashboard--describe (car (vellumory-reading-documents)))
        (setq then (nth 2 (car vellumory-dashboard--queue)))
        (vellumory-dashboard-forget (car (vellumory-reading-documents)))
        (should-not vellumory-dashboard--queue)
        (funcall then '((title . "Secret title") (format . "PDF")))
        (with-temp-buffer (insert-file-contents (vellumory-reading-file)) (should-not (search-forward "Secret" nil t)))
        ;; Read again, it is asked for again.
        (vellumory-test--read file '((1 . 60)) 1000000)
        (vellumory-dashboard--describe (car (vellumory-reading-documents)))
        (should vellumory-dashboard--queue)))))

(ert-deftest vellumory-reading-starts-with-known-documents-and-exports ()
  "The first start lists documents with a saved position; exports hold them."
  (vellumory-test--with-record
    (let* ((file (expand-file-name "known, \"one\".pdf" directory)) (old (expand-file-name "old.pdf" directory))
           (locked (expand-file-name "locked.pdf" directory)) (read (expand-file-name "read.pdf" directory))
           (file-name-history (list file "/tmp/none.pdf" "/tmp/x.txt" old locked read))
           (recentf-list nil) (save-place-alist nil) asked)
      (make-directory vellumory-state-directory t)
      (pcase-dolist (`(,name . ,more) `((,file . ",\"confidential\":false") (,old . "") (,read . "")
                                        (,locked . ",\"confidential\":true")))
        (write-region "" nil name nil 'quiet)
        (write-region (format "{\"page\":4,\"y\":0,\"zoom\":1.0%s}" more) nil (vellumory--state-file name) nil 'quiet))
      ;; Something was read before the dashboard was first opened.
      (vellumory-test--read read '((1 . 60)) 1000000)
      (dotimes (_ 2) (vellumory-reading-start (lambda (file _ then) (push (cons file then) asked))))
      ;; Of a position of 0.1.8 the worker is asked whether it takes a password.
      (should (equal (list old) (mapcar #'car asked)))
      (should (equal (sort (list file read) #'string<)
                     (sort (mapcar #'vellumory-doc-file (vellumory-reading-documents)) #'string<)))
      (should (= 1 (vellumory-doc-page (cl-find read (vellumory-reading-documents) :key #'vellumory-doc-file :test #'equal))))
      (funcall (cdar asked) '((title . "Old") (format . "PDF") (pages . 9)))
      (should (equal "Old" (vellumory-doc-title (cl-find old (vellumory-reading-documents) :key #'vellumory-doc-file :test #'equal))))
      (vellumory-reading-forget (seq-remove (lambda (document) (equal file (vellumory-doc-file document)))
                                            (vellumory-reading-documents)))
      (should (= 5 (vellumory-doc-page (car (vellumory-reading-documents)))))
      (dolist (kind '("csv" "org" "json"))
        (let ((output (expand-file-name (concat "out." kind) directory)))
          (vellumory-reading-export output)
          (with-temp-buffer
            (insert-file-contents output)
            (pcase kind
              ("csv" (should (search-forward "known, \"\"one\"\".pdf\"" nil t)))
              ("org" (should (search-forward "| reading | 5 |" nil t)))
              ("json" (should (equal file (alist-get 'file (aref (json-parse-buffer :object-type 'alist) 0)))))))))
      (should-error (vellumory-reading-export (expand-file-name "out.txt" directory)) :type 'user-error)
      ;; A name with brackets is one link in the Org table.
      (let ((odd (expand-file-name "paper [2020].pdf" directory)))
        (vellumory-test--read odd '((1 . 60)) (- (floor (float-time)) 100))
        (with-temp-buffer
          (org-mode)
          (org-dblock-write:vellumory-reading nil)
          (goto-char (point-min))
          (search-forward "[[")
          (should (equal odd (org-element-property :path (org-element-context)))))))))

(defun vellumory-test--changed-copy (source file)
  "Write SOURCE with a comment at its end as FILE: other bytes, the same pages."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally source)
    (goto-char (point-max))
    (insert "\n% changed\n")
    (let ((coding-system-for-write 'no-conversion)) (write-region nil nil (concat file ".new") nil 'silent)))
  (rename-file (concat file ".new") file t))

(defmacro vellumory-test--with-document (buffer file &rest body)
  "Run BODY in BUFFER, a reader on FILE, a copy of the test document, shown."
  (declare (indent 2) (debug (symbolp symbolp body)))
  `(let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
          (directory (file-name-as-directory (make-temp-file "vellumory-document-" t)))
          (vellumory-state-directory (expand-file-name "state" directory))
          (vellumory-program program)
          (,file (expand-file-name "build/doc.pdf" directory)))
     (skip-unless (and program source))
     (make-directory (file-name-directory ,file))
     (copy-file source ,file)
     (let ((,buffer (vellumory-open ,file t)))
       (unwind-protect
           (save-window-excursion
             (delete-other-windows)
             (switch-to-buffer ,buffer)
             (should (vellumory-test--wait (lambda () (eq vellumory--navigation-state 'ready))))
             ,@body)
         (when (buffer-live-p ,buffer) (kill-buffer ,buffer))
         (delete-directory directory t)))))

(ert-deftest vellumory-layout-keeps-the-place-of-every-window ()
  (vellumory-test--with-document buffer _file
    (let ((other (split-window)))
      (cl-flet ((pages () (mapcar (lambda (window) (alist-get 'page (vellumory--reading-position window)))
                                  (list (selected-window) other))))
        (vellumory--restore-position '((page . 1) (y . 0)) (selected-window))
        (vellumory--restore-position '((page . 2) (y . 0)) other)
        (vellumory--note-windows)
        (let ((before (pages)))
          (should-not (equal (car before) 0))
          (should-not (equal (cadr before) 0))
          (vellumory-zoom-in)
          (should (equal before (pages)))
          (vellumory-night-mode 'toggle)
          (should (equal before (pages)))
          (let ((generation vellumory--generation))
            (vellumory-reload)
            (should (vellumory-test--wait (lambda () (/= generation vellumory--generation)))))
          (should (equal before (pages))))))))

(ert-deftest vellumory-layout-does-not-ask-about-a-changed-file ()
  (vellumory-test--with-document buffer file
    (setq-local vellumory-watch-file nil)
    (when vellumory--reload-timer (cancel-timer vellumory--reload-timer))
    (set-file-times file (time-add nil 100))
    (should-not (verify-visited-file-modtime))
    (cl-letf (((symbol-function 'ask-user-about-supersession-threat) (lambda (_) (error "Asked"))))
      (vellumory-zoom-in))
    ;; And the change is still one: `r' unpacks or fetches the file again.
    (should-not (verify-visited-file-modtime))))

(ert-deftest vellumory-buffers-are-not-cloned ()
  (vellumory-test--with-document buffer _file
    (should-error (clone-indirect-buffer nil nil))
    (should-error (clone-buffer))
    ;; Made by other means, its end leaves the document alone.
    (let ((clone (make-indirect-buffer buffer "clone" t)))
      (kill-buffer clone)
      (should (process-live-p vellumory--process))
      (should vellumory--pages))))

(ert-deftest vellumory-reload-clears-a-selection-of-another-text ()
  (vellumory-test--with-document buffer file
    (cl-flet ((select () (setq vellumory--selection '((0 "words" [])))))
      (dolist (case '((nil . nil) (t . t)))
        (let ((hash vellumory--hash))
          (select)
          (vellumory-test--changed-copy file file)
          (vellumory-reload (car case))
          (should (vellumory-test--wait (lambda () (not (equal hash vellumory--hash)))))
          (should (eq (cdr case) (and vellumory--selection t))))))))

(ert-deftest vellumory-watch-outlives-its-directory ()
  (skip-unless vellumory-test--batch-watch-ok)
  (vellumory-test--with-document buffer file
    (skip-unless vellumory--watch)
    ;; The worker does not hold the directory, which would never be gone.
    (when (file-directory-p "/proc/self")
      (should (equal "/" (file-truename (format "/proc/%d/cwd" (process-id vellumory--worker))))))
    (cl-flet ((events (predicate seconds)
                (let ((deadline (+ (float-time) seconds)))
                  (while (and (not (funcall predicate)) (< (float-time) deadline))
                    (let ((event (read-event nil nil .05)))
                      (when (eq (car-safe event) 'file-notify) (file-notify-handle-event event))))
                  (funcall predicate))))
      (delete-directory (file-name-directory file) t)
      (should (events (lambda () (null vellumory--watch)) 5))
      (make-directory (file-name-directory file))
      (let ((hash vellumory--hash))
        (vellumory-test--changed-copy source file)
        (should (events (lambda () (not (equal hash vellumory--hash))) 8)))
      (should (file-notify-valid-p vellumory--watch)))))

(ert-deftest vellumory-saved-state-has-each-key-once ()
  (with-temp-buffer
    (let* ((vellumory-state-directory (make-temp-file "vellumory-keys-" t)))
      (unwind-protect
          (progn
            (setq vellumory--source-file "/d/a.pdf" vellumory--file "/d/a.pdf" vellumory--pages [t t]
                  vellumory--last-position '((page . 1) (y . 2.0) (theme . "invert") (book . "book")))
            (vellumory--save-position)
            (with-temp-buffer
              (insert-file-contents (car (directory-files vellumory-state-directory t "json\\'")))
              ;; The colours were cleared since: they do not come back.
              (should-not (search-forward "theme" nil t))))
        (delete-directory vellumory-state-directory t)))))

(ert-deftest vellumory-night-mode-says-what-is-shown ()
  (with-temp-buffer
    (vellumory--adopt-saved-theme '((theme . "invert")))
    (should vellumory-night-mode)
    (vellumory--adopt-saved-theme '((theme . "original")))
    (should-not vellumory-night-mode)))

(ert-deftest vellumory-occur-finds-the-very-match ()
  (let* ((page "apple pie\n  \n an apple, an apple \nApple")
         (matches (vellumory--occur-matches (vector page) "apple")))
    (should (equal '(0 1 2 0)
                   (mapcar (pcase-lambda (`(,_ ,line ,start ,end ,before))
                             (vellumory--occur-nth (substring line start end) line start before))
                           matches))))
  (vellumory-test--with-document buffer _file
    (let (occur)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'display-buffer) #'ignore)) (vellumory-occur "text"))
            (should (vellumory-test--wait
                     (lambda () (and (setq occur (get-buffer (format "*Occur: %s*" (buffer-name buffer))))
                                     (buffer-local-value 'vellumory--occur-source occur)))))
            (dolist (line '(4 2))
              (with-current-buffer occur
                (goto-char (point-min))
                (forward-line line)
                (save-current-buffer
                  (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer)) (vellumory-occur-goto))))
              (should (vellumory-test--wait (lambda () vellumory--search-current)))
              (should (equal vellumory--search-current (cons 0 (1- line))))))
        (when (buffer-live-p occur) (kill-buffer occur))))))

(ert-deftest vellumory-occur-goes-on-without-a-document-it-cannot-read ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (source (getenv "VELLUMORY_TEST_PDF"))
         (vellumory-program program) (bad (make-temp-file "vellumory-bad-" nil ".pdf" "not a PDF")) shown)
    (skip-unless (and program source))
    (unwind-protect
        (cl-letf (((symbol-function 'display-buffer) (lambda (buffer &rest _) (setq shown buffer))))
          (vellumory-occur-documents "Line 1: text" (list bad source))
          (should (vellumory-test--wait (lambda () shown)))
          (with-current-buffer shown
            (should (string-match-p "in 1 of 2 documents" (buffer-string)))))
      (when shown (kill-buffer shown))
      (delete-file bad))))

(ert-deftest vellumory-org-export-writes-an-address ()
  (require 'vellumory-org)
  (should (equal (vellumory-org-export "~/a & \"b\".pdf::7" "x" 'html nil)
                 (format "<a href=\"file://%s/a%%20%%26%%20%%22b%%22.pdf#page=7\">x</a>" (expand-file-name "~"))))
  (should (equal (vellumory-org-export "papers/ü.pdf" nil 'html nil) "<a href=\"papers/%C3%BC.pdf\">papers/ü.pdf</a>"))
  (should (equal (vellumory-org-export "/d/a b_c.pdf::3" nil 'latex nil)
                 "\\href{file:///d/a\\%20b_c.pdf\\#page=3}{/d/a b\\_c.pdf::3}")))

(ert-deftest vellumory-commands-say-that-a-document-is-still-opening ()
  (with-temp-buffer
    (dolist (command '(vellumory-previous-page vellumory-fit-page vellumory-recenter vellumory-cycle-spread))
      (should-error (call-interactively command) :type 'user-error))))

(ert-deftest vellumory-exports-ask-before-they-replace ()
  (vellumory-test--with-document buffer file
    (let* ((process-environment (cons (concat "VELLUMORY_STORE=" (expand-file-name "store" directory)) process-environment))
           (target (expand-file-name "other.pdf" directory)) (asked nil) (answer nil)
           (size (lambda () (file-attribute-size (file-attributes target)))) (before nil))
      (copy-file file target)
      (setq before (funcall size))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (push prompt asked) answer))
                ((symbol-function 'y-or-n-p) #'ignore))
        (should-error (vellumory-export-page 1 target) :type 'user-error)
        (should-error (vellumory-extract-pages "1" target) :type 'user-error)
        (should-error (vellumory-export-text target) :type 'user-error)
        (should-error (vellumory-dired-merge target (list file target)) :type 'user-error)
        (should (= 4 (length asked)))
        (should (= before (funcall size)))
        (setq answer t)
        (vellumory-export-page 1 target)
        (should (vellumory-test--wait (lambda () (/= before (funcall size)))))
        ;; A part that is there: known once the parts are written.
        (setq asked nil answer nil)
        (let ((part (expand-file-name "doc-2.pdf" directory)))
          (with-temp-file part (insert "mine"))
          (vellumory-split 1 directory)
          (should (vellumory-test--wait (lambda () asked)))
          (should (string-search "doc-2.pdf" (car asked)))
          (should (= 4 (file-attribute-size (file-attributes part))))
          (setq answer t)
          ;; Until it says so, parts are still being written into the
          ;; directory, which is deleted after this.
          (let (done)
            (cl-letf (((symbol-function 'message)
                       (lambda (format &rest _) (when (and format (string-prefix-p "Split into" format)) (setq done t)))))
              (vellumory-split 1 directory)
              (should (vellumory-test--wait (lambda () done))))
            (should (/= 4 (file-attribute-size (file-attributes part))))))))))

(ert-deftest vellumory-histories-of-two-documents-of-one-name ()
  (let* ((program (getenv "VELLUMORY_TEST_PROGRAM")) (vellumory-program program) (said nil) buffers)
    (unwind-protect
        (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (push buffer buffers)))
                  ((symbol-function 'vellumory--history-render) #'ignore)
                  ((symbol-function 'vellumory--cli) (lambda (args callback &rest _) (push (cons (cadr args) callback) said))))
          (dolist (file '("/one/paper.pdf" "/two/paper.pdf" "/one/paper.pdf"))
            (cl-letf (((symbol-function 'vellumory--edit-file) (lambda () file))) (vellumory-history)))
          (should (eq (car buffers) (nth 2 buffers)))
          (should-not (eq (car buffers) (cadr buffers)))
          (dolist (reply said) (funcall (cdr reply) (list (car reply))))
          (dolist (buffer buffers)
            (should (equal (list (buffer-local-value 'vellumory--history-file buffer))
                           (buffer-local-value 'vellumory--history buffer)))))
      (mapc #'kill-buffer (delete-dups buffers)))))

(ert-deftest vellumory-a-refused-form-stays-open ()
  (let ((source (generate-new-buffer "source")) (form (generate-new-buffer "form")) done)
    (unwind-protect
        (cl-letf (((symbol-function 'vellumory--edit-file) (lambda () "/d/a.pdf"))
                  ((symbol-function 'vellumory--after-edit) #'ignore)
                  ((symbol-function 'vellumory--cli) (lambda (_args callback &rest _) (setq done callback))))
          (with-current-buffer form (vellumory--record-form '((op . "metadata")) source))
          ;; Nothing has been answered, or the worker refused it.
          (should (buffer-live-p form))
          (with-current-buffer source (funcall done nil))
          (should-not (buffer-live-p form)))
      (when (buffer-live-p form) (kill-buffer form))
      (kill-buffer source))))

(ert-deftest vellumory-annotation-edits-name-the-state-they-are-for ()
  (with-temp-buffer
    (setq vellumory--hash "now")
    (let (sent)
      (cl-letf (((symbol-function 'vellumory--edit) (lambda (operation &rest _) (push operation sent))))
        (vellumory--annotation-change '((page . 0) (object . 7)) "annotation-delete")
        (vellumory--annotation-change '((page . 0) (object . 7) (state . "then")) "annotation-delete"))
      (should (equal '("then" "now") (mapcar (lambda (operation) (alist-get 'state operation)) sent))))))

(ert-deftest vellumory-virtual-lists-with-mistakes-stay-as-typed ()
  (require 'vellumory-virtual)
  (vellumory-test--with-document _buffer file
    (let* ((directory (file-name-directory file))
           (process-environment (cons (concat "XDG_CACHE_HOME=" (expand-file-name "cache" directory)) process-environment))
           (vellumory-cache-directory (expand-file-name "vellumory" directory))
           (magic-mode-alist (cons (cons vellumory-virtual-magic #'vellumory-virtual-mode) magic-mode-alist))
           (list-file (expand-file-name "all.vpdf" directory)) (inhibit-message t)
           ;; A compressed source where there is a program to make one.
           (gzip (executable-find "gzip")) (name (if gzip "doc.pdf.gz" "doc.pdf")))
      (when gzip (call-process gzip nil nil nil "-k" file))
      (cl-flet ((show (text)
                  (with-temp-file list-file (insert ";; %VPDF 1.0\n" text))
                  ;; ERT of Emacs 29 turns this on: a mode's error would end
                  ;; the visit then, instead of being told.
                  (let ((debug-on-error nil)) (find-file-noselect list-file)))
                (done (buffer) (with-current-buffer buffer (set-buffer-modified-p nil)) (kill-buffer buffer)))
        ;; A list that is none can be corrected at once.
        (let ((shown (show "((\"doc.pdf\" 1)")))
          (with-current-buffer shown
            (should (eq major-mode 'vellumory-virtual-edit-mode))
            (goto-char (point-max)) (insert ")")
            (vellumory-virtual-mode)
            (should (eq major-mode 'vellumory-mode)))
          (done shown))
        ;; A mistake made while editing leaves what was typed.
        (let ((shown (show (format "((%S 1))" name))))
          (with-current-buffer shown
            (should (eq major-mode 'vellumory-mode))
            (should (string-search (concat name " p. 1") (vellumory-virtual--header)))
            (vellumory-virtual-edit)
            (goto-char (point-min)) (search-forward " 1)") (replace-match " 99)")
            (let ((typed (buffer-string)))
              (should (string-match-p (concat "99–99 are not within .*" (regexp-quote name))
                                      (cadr (should-error (vellumory-virtual-mode) :type 'user-error))))
              (should (equal typed (buffer-string)))
              (should (buffer-modified-p))))
          (done shown))
        ;; A source is converted as if visited, and named as in the list.
        (with-temp-file (expand-file-name "a.odd" directory))
        (let ((vellumory-converters `((("odd") "cp" ,file output))))
          (let ((shown (show "((\"a.odd\"))")))
            (with-current-buffer shown
              (should (eq major-mode 'vellumory-mode))
              (should (string-match-p "a\\.odd p\\. 1" (vellumory-virtual--header))))
            (done shown)))
        ;; A dollar sign in a name is no variable.
        (let ((default-directory directory) made)
          (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (setq made buffer))))
            (vellumory-virtual-create (list (expand-file-name "a$HOME.pdf" directory)) "x.vpdf"))
          (with-current-buffer made
            (copy-file file (expand-file-name "a$HOME.pdf" directory))
            (vellumory-virtual-mode)
            (should (eq major-mode 'vellumory-mode)))
          (done made))))))

(ert-deftest vellumory-reports-are-of-one-document-and-one-run ()
  (let* ((one (vellumory--report-buffer "Metadata" "/one/a.pdf")) (two (vellumory--report-buffer "Metadata" "/two/a.pdf"))
         asked shown)
    (unwind-protect
        (progn
          (should-not (eq one two))
          (with-current-buffer one (special-mode))
          (should (eq one (vellumory--report-buffer "Metadata" "/one/a.pdf")))
          (should-not (eq one (setq shown (vellumory--report-buffer "Syntax" "/one/a.pdf"))))
          (kill-buffer shown)
          ;; Validated twice: the first run's late answer is not the second's,
          ;; and what went wrong stays when the other checks answer after it.
          (with-temp-buffer
            (setq vellumory--source-file "/one/a.pdf")
            (cl-letf (((symbol-function 'display-buffer) (lambda (buffer &rest _) (setq shown buffer)))
                      ((symbol-function 'vellumory--cli-reading)
                       (lambda (command _args callback &optional _buffer failure) (push (list command callback failure) asked))))
              (vellumory-validate "1b")
              (vellumory-validate "ua1"))
            (pcase-let ((`(("validate" ,_ ,fails) ("preflight" ,finds ,_) ("validate" ,late ,_) ,_) asked))
              (funcall late '((compliant . t) (profile . "PDF/A-1b") (rules . [])))
              (with-current-buffer shown
                (should (string-search "Validating with" (buffer-string)))
                (funcall fails "stopped")
                (funcall finds [])
                (should (string-search "did not finish: stopped" (buffer-string)))
                (should (string-search "Nothing found" (buffer-string)))
                (should-not (string-search "Validating with" (buffer-string)))))))
      (mapc (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer))) (list one two shown)))))
