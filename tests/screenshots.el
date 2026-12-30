;;; screenshots.el --- Scenes for the README's screenshots -*- lexical-binding: t; -*-

;;; Commentary:
;; Loaded into a review Emacs by `Review.lean screenshots', which calls
;; `vellumory-shot' with each scene's name and captures the frame once it
;; returns.  Every scene starts from one window and builds its state with the
;; commands a reader would use, so the pictures show what those commands do.

;;; Code:
(require 'vellumory)
(require 'vellumory-edit)
(load (expand-file-name "tests/gui-tests.el" (getenv "VELLUMORY_REVIEW_ROOT")) nil t)

(defvar vellumory-shot-files nil
  "Documents the scenes read, as (NAME . FILE), set by the caller.")

(defun vellumory-shot--file (name)
  "The file the caller gave for NAME."
  (or (alist-get name vellumory-shot-files nil nil #'equal) (error "No document %s" name)))

(defun vellumory-shot--wait (predicate &optional seconds)
  "Process input and output until PREDICATE holds or SECONDS (20) pass."
  (let ((deadline (+ (float-time) (or seconds 20))))
    (while (and (< (float-time) deadline) (not (funcall predicate)))
      (accept-process-output nil 0.05)
      (redisplay t))))

(defun vellumory-shot--open (name)
  "Show document NAME alone in the selected window, rendered sharp."
  (delete-other-windows)
  (find-file (vellumory-shot--file name))
  (vellumory-shot--wait (lambda () vellumory--pages))
  (vellumory-gui--settle))

(defun vellumory-shot--settle-on (buffer)
  "Let BUFFER's document finish rendering, then the frame redisplay."
  (with-current-buffer buffer (vellumory-gui--settle))
  (sit-for 0.5)
  (redisplay t))

(defun vellumory-shot--report (name &optional text)
  "Wait until the buffer named NAME exists and holds text (TEXT, when given)."
  (vellumory-shot--wait (lambda () (let ((b (get-buffer name)))
                                     (and b (> (buffer-size b) 40)
                                          (or (null text) (with-current-buffer b
                                                            (save-excursion (goto-char (point-min))
                                                                            (search-forward text nil t)))))))
                        120))

(defun vellumory-shot (scene)
  "Set up SCENE, a symbol, in the selected frame, with a clear echo area."
  (vellumory-shot-1 scene)
  (message nil)
  (redisplay t))

(defun vellumory-shot-1 (scene)
  "Set up SCENE, a symbol, in the selected frame."
  (pcase scene
    ('reading
     ;; The book's front: a whole page, the previews beside it.
     (vellumory-shot--open "book")
     (vellumory-goto-page 2)
     (vellumory-fit-page)
     (vellumory--show-thumbnails)
     (vellumory-shot--settle-on (current-buffer)))
    ('search
     ;; Continuous pages, previews beside them, a search's matches on the page.
     (vellumory-shot--open "tracemonkey")
     (vellumory-goto-page 2)
     (vellumory--show-thumbnails)
     (select-window (get-buffer-window (vellumory-shot--file-buffer "tracemonkey")))
     (vellumory--search-begin "trace" nil nil)
     (vellumory-shot--wait (lambda () (not vellumory--search-job)) 10)
     (vellumory-shot--settle-on (current-buffer)))
    ('contents
     (vellumory-shot--open "book")
     (vellumory-goto-page 12)
     (vellumory--show-outline)
     (vellumory-shot--settle-on (vellumory-shot--file-buffer "book")))
    ('spread
     (vellumory-shot--open "book")
     (vellumory-goto-page 2)
     (vellumory-cycle-spread)
     (vellumory-shot--settle-on (current-buffer)))
    ('info
     (vellumory-shot--open "book")
     (vellumory-details)
     (vellumory-shot--report (format "*Details: %s*" (file-name-nondirectory (vellumory-shot--file "book"))))
     (vellumory-shot--settle-on (vellumory-shot--file-buffer "book")))
    ('validation
     (vellumory-shot--open "tracemonkey")
     (vellumory-validate "1b")
     ;; veraPDF's verdict, not only the notes found beyond it.
     (vellumory-shot--report (format "*Validation: %s*" (file-name-nondirectory (vellumory-shot--file "tracemonkey")))
                             "validation profile")
     (vellumory-shot--settle-on (vellumory-shot--file-buffer "tracemonkey")))
    ('history
     ;; Rotate, compress, undo the compression, rotate back: a branch.
     (vellumory-shot--open "editable")
     (let ((buffer (current-buffer)))
       (dolist (step (list (lambda () (vellumory-rotate-pages)) #'vellumory-compress #'vellumory-undo
                           (lambda () (vellumory-rotate-pages-counterclockwise))))
         (with-current-buffer buffer
           (let ((before (vellumory-shot--head buffer)))
             (funcall step)
             (vellumory-shot--wait (lambda () (not (equal before (vellumory-shot--head buffer)))) 60))))
       (with-current-buffer buffer (vellumory-history))
       (vellumory-shot--report (format "*History: %s*" (buffer-name buffer)))
       (vellumory-shot--settle-on buffer)))
    ('diff
     (vellumory-shot--open "revised")
     (vellumory-diff (vellumory-shot--file "draft"))
     (vellumory-shot--report (format "*Diff: %s*" (file-name-nondirectory (vellumory-shot--file "revised"))))
     (vellumory-shot--settle-on (vellumory-shot--file-buffer "revised")))
    ('syntax
     (vellumory-shot--open "draft")
     (vellumory-syntax)
     (vellumory-shot--report (format "*Syntax: %s*" (file-name-nondirectory (vellumory-shot--file "draft"))))
     (vellumory-shot--settle-on (vellumory-shot--file-buffer "draft")))
    ('menu
     ;; Every command in one menu, opened with ?.
     (vellumory-shot--open "book")
     (vellumory-goto-page 2)
     (vellumory-fit-page)
     (vellumory-dispatch)
     (sit-for 0.5))
    ('book
     ;; The book view: one spread, whole and centred, the fold between.
     (vellumory-shot--book))
    ('turn
     ;; A leaf on its way over.
     (vellumory-shot--book)
     (vellumory-shot-turn 0.4))
    ('book-menu
     (vellumory-shot--book)
     (vellumory-dispatch-book)
     (sit-for 0.5))
    ('context
     ;; The caller clicks the right button beside the pages.
     (vellumory-shot--book))
    ('settings
     ;; Every option a key away, over continuous pages.
     (vellumory-shot--open "tracemonkey")
     (vellumory-goto-page 2)
     (vellumory-shot--settle-on (current-buffer))
     (vellumory-dispatch-settings)
     (sit-for 0.5))
    ('reflow
     ;; Reading mode: a page with a heading, links, a figure and its caption.
     (vellumory-shot--open "book")
     (vellumory-goto-page 101)
     (vellumory-reflow)
     (let ((reflow (window-buffer)))
       (vellumory-shot--wait (lambda () (with-current-buffer reflow
                                          (and vellumory-reflow--first (null vellumory-reflow--target)))))
       (sit-for 0.5)))
    ('preview
     ;; The mouse resting on a link within the book: where it leads.
     (vellumory-shot--open "book")
     (vellumory-goto-page 101)
     (vellumory-gui--settle)
     (let ((window (selected-window)) (link nil) (x 0) (y 0))
       (vellumory-shot--wait (lambda () (vectorp (gethash 100 vellumory--links))))
       ;; Find a link within the book in the window, as the pointer would.
       (pcase-let ((`(,left ,top ,right ,bottom) (window-body-pixel-edges window)))
         (cl-loop for py from (+ top 20) below (- bottom 20) by 4 until link do
                  (cl-loop for px from left below right by 4 until link do
                           (let* ((posn (posn-at-x-y px py (selected-frame)))
                                  (location (vellumory--event-location posn))
                                  (found (and location (apply #'vellumory--link-at location))))
                             (when (and found (natnump (alist-get 'page found)))
                               (setq link found x (+ px 3) y (+ py 2)))))))
       (unless link (error "No link within the book on this page"))
       (set-mouse-pixel-position (selected-frame) x y)
       (vellumory--link-preview-hover window link)
       ;; The scene, not the pointer, decides when it closes.
       (cancel-timer (plist-get vellumory--link-preview :watch))
       (cancel-timer (plist-get vellumory--link-preview :timer))
       (vellumory--link-preview-show window link)
       (vellumory-shot--wait (lambda () (and (frame-live-p vellumory--link-preview-frame)
                                             (frame-visible-p vellumory--link-preview-frame))))
       (sit-for 0.5)))
    ('dashboard
     (vellumory-shot--dashboard))
    ('download
     ;; A paper opened from Dired with no worker anywhere: the offer to
     ;; download it.  The question waits for a key, so the paper opens from a
     ;; timer: this scene returns, the frame is captured with the question in
     ;; it, and the review Emacs is ended unanswered (the last scene).
     (let* ((paper (vellumory-shot--file "tracemonkey"))
            (copy (expand-file-name "paper.pdf" (file-name-directory paper)))
            (nowhere (make-temp-file "vellumory-no-workers-" t)))
       (copy-file paper copy t)
       (dired (file-name-directory copy))
       (dired-goto-file copy)
       (run-at-time 0.1 nil (lambda ()
                              (let ((vellumory-program (expand-file-name "vellumory" nowhere))
                                    (process-environment (cons (concat "XDG_DATA_HOME=" nowhere)
                                                               process-environment)))
                                (ignore-errors (find-file copy)))))))
    (_ (error "Unknown scene %s" scene))))

(defun vellumory-shot--dashboard ()
  "Show the dashboard on an invented record: eleven weeks of four documents."
  (require 'vellumory-dashboard)
  (setq vellumory-state-directory (file-name-as-directory (make-temp-file "vellumory-shot-state-" t)))
  (random "vellumory")                  ; The same record each time.
  (let ((noon (vellumory-reading-day-time (vellumory-reading-today))) (now (float-time)))
    ;; NAME, first day and last day before today, pages, pages read by then.
    (pcase-dolist (`(,name ,from ,to ,count ,read) '(("pdf32000" 76 1 756 310) ("tracemonkey" 40 31 14 14)
                                                    ("editable" 9 2 14 9) ("draft" 5 5 1 1)))
      (let* ((file (vellumory-shot--file name)) (id (vellumory-reading-id file)) (page 0)
             (days (number-sequence from to -1)) (share (/ (float read) (length days))) (due 0.0))
        (vellumory-reading--append `((d . ,id) (o . ,(floor (- noon (* from 86400)))) (f . ,file) (n . ,count)))
        (dolist (day days)
          (setq due (+ due share))
          (let ((start (+ (- noon (* day 86400)) (* 3600 (- (random 12) 4)))) pages (seconds 0))
            ;; Not every day, and never later than now.
            (when (and (< page (floor (+ due 0.001))) (or (= day to) (< (random 10) 7)))
              (while (< page (floor (+ due 0.001)))
                (let ((time (+ 40 (random 110))))
                  ;; The record counts pages from 1.
                  (setq page (1+ page) seconds (+ seconds time))
                  (push (vector page time) pages)))
              (setq start (min start (- now seconds 60)))
              (vellumory-reading--append `((d . ,id) (t . ,(floor start)) (e . ,(floor (+ start seconds)))
                                           (n . ,count) (r . ,(vconcat (nreverse pages))))))))))
    (vellumory-shot--open "pdf32000")
    (vellumory-goto-page 311)
    (vellumory-shot--settle-on (current-buffer))
    (vellumory-dashboard)
    (delete-other-windows)
    ;; Titles and covers come from the worker one after another.
    (vellumory-shot--wait (lambda () (and (null vellumory-dashboard--queue) (not (process-live-p vellumory-dashboard--process)))) 60)
    (sit-for 1.5)
    (goto-char (point-min))
    (redisplay t)))

(defvar vellumory-shot-book-page 200 "The page the book scenes open at.")

(defun vellumory-shot--book ()
  "Show the long document in the book view, without the page previews."
  (vellumory-shot--open "pdf32000")
  ;; It asks for its contents beside it; the spread has the frame here.
  (unless (one-window-p) (vellumory-sidebar-toggle))
  (unless vellumory--book-view (vellumory-toggle-book-view))
  (vellumory-goto-page vellumory-shot-book-page)
  (vellumory-shot--settle-on (current-buffer)))

(defvar vellumory-shot--turn-seconds nil "Non-nil while turns are held.")
(defconst vellumory-shot--held 100000.0 "Seconds a held turn would take.")

(defun vellumory-shot--slowly (step &rest arguments)
  "Call STEP, which draws a frame of a turn, with ARGUMENTS as if turns took hours.
The option itself stays as it is: menus in the picture show its value."
  (let ((vellumory-book-turn vellumory-shot--held)) (apply step arguments)))

(defun vellumory-shot-turn-hold ()
  "Make the next turn of the document in view last until it is ended; return t."
  (require 'vellumory-book)
  (unless vellumory-shot--turn-seconds
    (setq vellumory-shot--turn-seconds t)
    (advice-add 'vellumory-book--ask :around #'vellumory-shot--slowly))
  (with-current-buffer (window-buffer (vellumory-shot--document-window))
    (setq vellumory-book--turned 0.0))
  t)

(defun vellumory-shot--document-window ()
  "The window of the document, also while a menu is open below it."
  (or (seq-find (lambda (window) (with-current-buffer (window-buffer window) (derived-mode-p 'vellumory-mode)))
                (cons (frame-selected-window) (window-list nil 'no-minibuffer)))
      (frame-selected-window)))

(defun vellumory-shot-turn (progress)
  "Hold the turn to the next spread at PROGRESS, 0 to 1; return t.
It moves a turn that a key began after `vellumory-shot-turn-hold', or begins
one itself; `vellumory-shot-turn-end' ends it."
  (require 'vellumory-book)
  (with-current-buffer (window-buffer (vellumory-shot--document-window))
    ;; A key's turn begins once Emacs has read the key.
    (when vellumory-shot--turn-seconds (vellumory-shot--wait (lambda () vellumory-book--turn) 3))
    (unless vellumory-book--turn
      (vellumory-shot-turn-hold)
      (let ((executing-kbd-macro nil)) (vellumory-next-page))
      (unless vellumory-book--turn
        (error "The page did not turn in view: %S"
               (let ((page (alist-get 'page (vellumory--reading-position (selected-window)))))
                 (list (vellumory--page-string) vellumory-book-turn-style
                       :may (vellumory-book--may-turn-p (selected-window))
                       :pending (input-pending-p) :turned vellumory-book--turned :seconds vellumory-book-turn
                       :sideways (vellumory--turns-sideways-p)
                       :strips (and (vellumory-book--strips page) t)
                       :before (and (vellumory-book--strips (max 0 (- page 2))) t)
                       :bounds (vellumory--spread-bounds page (selected-window))
                       :heights (vellumory-book--heights page) (vellumory-book--heights (max 0 (- page 2))))))))
    (let ((turn vellumory-book--turn) (frames vellumory-book--frames))
      (plist-put turn :start (- (float-time) (* vellumory-shot--held progress)))
      (vellumory-shot--wait (lambda () (> vellumory-book--frames (+ frames 2))) 5)
      (redisplay t)))
  t)

(defun vellumory-shot-turn-end ()
  "End a turn held by `vellumory-shot-turn': the next spread is there.  Return t."
  (when vellumory-shot--turn-seconds
    (with-current-buffer (window-buffer (vellumory-shot--document-window)) (vellumory-book--finish))
    (advice-remove 'vellumory-book--ask #'vellumory-shot--slowly)
    (setq vellumory-shot--turn-seconds nil))
  t)

(defun vellumory-shot-reset ()
  "Close every document and its views, leaving one window."
  (when (bound-and-true-p transient--prefix) (ignore-errors (transient-quit-all)))
  (vellumory-shot-turn-end)
  (when (fboundp (quote vellumory-link-preview-hide)) (vellumory-link-preview-hide))
  (dolist (buffer (buffer-list))
    (when (and (buffer-live-p buffer)
               (string-prefix-p "vellumory-" (symbol-name (buffer-local-value 'major-mode buffer))))
      (vellumory-gui--kill buffer)))
  (delete-other-windows))

(defun vellumory-shot--file-buffer (name)
  "The buffer visiting document NAME."
  (find-buffer-visiting (vellumory-shot--file name)))

(defun vellumory-shot--head (buffer)
  "BUFFER's position in its document's history, as the reader last saw it."
  (with-current-buffer buffer (list vellumory--hash (buffer-modified-tick))))

(provide 'screenshots)
;;; screenshots.el ends here
