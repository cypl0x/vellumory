;;; tour.el --- Helpers for the README's tour -*- lexical-binding: t; -*-

;;; Commentary:
;; Loaded by `Review.lean tour' into the Doom it films, after screenshots.el.
;; The tour itself is a list of keys and frames in scripts/Review.lean; these
;; functions only wait until what a key started has been drawn.

;;; Code:
(defun vellumory-tour--document-window ()
  "The window of the document being read, also while the minibuffer is active."
  (or (and (active-minibuffer-window) (minibuffer-selected-window))
      (frame-selected-window)))

(defun vellumory-tour-settle ()
  "Let the document in view finish rendering, then the frame redisplay.
Return t, for the caller's emacsclient."
  (let ((buffer (window-buffer (vellumory-tour--document-window))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when (derived-mode-p 'vellumory-mode) (vellumory-gui--settle)))))
  (sit-for 0.3)
  (redisplay t)
  t)

(defun vellumory-tour-open (file)
  "Show FILE alone in the selected window, rendered sharp; return t."
  (delete-other-windows)
  (find-file file)
  (vellumory-shot--wait (lambda () vellumory--pages))
  (vellumory-tour-settle))

(provide 'vellumory-tour)
;;; tour.el ends here
