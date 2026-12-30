;;; vellumory-book.el --- Turning the pages of the book view -*- lexical-binding: t; -*-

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
;; In the book view (`vellumory-toggle-book-view') turning a page shows the
;; leaf going over, from the outer edge to the fold and on to the other side,
;; or the pages sliding or fading (`vellumory-book-turn-style').
;; The worker bends it, from the strips already drawn of both spreads, so
;; nothing is rendered for it.  The new spread is there from the start, below
;; the frames: any key ends the turn at once and acts on that spread.

;;; Code:
(declare-function image-flush "image.c" (spec &optional frame))
;; Emacs 32 since 2026-08-16; used only when `image-type-available-p' says so.
(declare-function canvas-refresh "image.c" (image &optional reload-data))
(require 'cl-lib)
(require 'subr-x)

(defvar vellumory--book-view)
(defvar vellumory--columns)
(defvar vellumory--generation)
(defvar vellumory--page-rows)
(defvar vellumory--process)
(defvar vellumory--rows)
(defvar vellumory--rtl)
(defvar vellumory--scale)
(defvar vellumory--spread)
(defvar vellumory--width)
(defvar vellumory-smooth-scroll)
(declare-function vellumory--desk-colour "vellumory" ())
(declare-function vellumory--body-height "vellumory" ())
(declare-function vellumory--page-height "vellumory" (page &optional width))
(declare-function vellumory--reading-position "vellumory" (&optional window))
(declare-function vellumory--row-bottom "vellumory" (row))
(declare-function vellumory--row-gap "vellumory" (row))
(declare-function vellumory--row-position "vellumory" (row))
(declare-function vellumory--row-tiles "vellumory" (row))
(declare-function vellumory--row-top "vellumory" (row))
(declare-function vellumory--row-width "vellumory" ())
(declare-function vellumory--rpc "vellumory" (method params callback &optional id))
(declare-function vellumory--spine-colours "vellumory" ())
(declare-function vellumory--spread-bounds "vellumory" (page window))
(declare-function vellumory--spread-gap "vellumory" ())
(declare-function vellumory--spread-pages "vellumory" (page))
(declare-function vellumory--tile-image "vellumory" (tile))
(declare-function vellumory--tile-left "vellumory" (tile))
(declare-function vellumory--tile-page "vellumory" (tile))
(declare-function vellumory--tile-quality "vellumory" (tile))
(declare-function vellumory--turns-sideways-p "vellumory" ())
(declare-function vellumory--windows "vellumory" ())

(defcustom vellumory-book-turn 0.32
  "Seconds a page of the book view takes to turn, or nil to turn at once.
Pages turned in quick succession go at once in any case, as do all while
`vellumory-smooth-scroll' is nil."
  :type '(choice (const :tag "At once" nil) (number :tag "Seconds"))
  :group 'vellumory)

(defcustom vellumory-book-turn-style 'leaf
  "How a page of the book view is seen to turn.
`leaf': the leaf goes over, bent, with its shadow.  `slide': the pages
leave to one side and the next come from the other.  `fade': the pages
become the next ones where they are.  nil: they change at once."
  :type '(choice (const :tag "The leaf goes over" leaf) (const :tag "The pages slide" slide)
                 (const :tag "The pages fade" fade) (const :tag "At once" nil))
  :group 'vellumory)

(defconst vellumory-book--patience 0.08
  "Seconds to wait for the first frame of a turn; then the page turns at once.")

(defvar-local vellumory-book--turn nil "The turn being drawn, as a plist, or nil.")
(defvar-local vellumory-book--turned 0.0 "When a page was last turned here.")
(defvar-local vellumory-book--frames 0 "Frames drawn of the latest turn.")

(defun vellumory-book--right-p (page)
  "Return non-nil if PAGE is the right one of its spread."
  (and (= vellumory--columns 2)
       (not (eq (and vellumory--rtl t) (if (eq vellumory--spread 'book) (cl-evenp page) (cl-oddp page))))))

(defun vellumory-book--device (pixels)
  "Return PIXELS of the layout in device pixels."
  (round (* vellumory--scale pixels)))

(defun vellumory-book--strips (page)
  "Return the strips drawn of the spread of PAGE, each \"X Y FILE\" in device pixels.
Nil unless all of it is there, sharp."
  (let ((index (aref vellumory--page-rows page)) (whole t) row strips)
    (while (and whole (< index (length vellumory--rows))
                (not (vellumory--row-gap (setq row (aref vellumory--rows index)))))
      (cl-loop for tile across (vellumory--row-tiles row) do
               (if-let* ((image (vellumory--tile-image tile))
                         ((= (vellumory--tile-quality tile) 2))
                         (file (plist-get (cdr image) :file)))
                   (push (format "%d %d %s"
                                 (vellumory-book--device
                                  (+ (vellumory--tile-left tile)
                                     (if (vellumory-book--right-p (vellumory--tile-page tile))
                                         (+ vellumory--width (vellumory--spread-gap)) 0)))
                                 (vellumory-book--device (vellumory--row-top row)) file)
                         strips)
                 (setq whole nil)))
      (cl-incf index))
    (and whole (vconcat (nreverse strips)))))

(defun vellumory-book--heights (page)
  "Return (HEIGHT . FOLD) of the spread of PAGE in pixels: all of it, and its fold."
  (let ((heights (mapcar #'vellumory--page-height (vellumory--spread-pages page))))
    (cons (apply #'max heights) (if (cdr heights) (apply #'min heights) 0))))

(defun vellumory-book--extent (page)
  "Return (START . END), the text of the spread of PAGE without its last newline."
  (let* ((first (aref vellumory--page-rows page)) (index first))
    (while (and (< index (length vellumory--rows)) (not (vellumory--row-gap (aref vellumory--rows index))))
      (cl-incf index))
    (cons (vellumory--row-position (aref vellumory--rows first))
          (1- (if (< index (length vellumory--rows)) (vellumory--row-position (aref vellumory--rows index))
                (point-max))))))

(defun vellumory-book--may-turn-p (window)
  "Return non-nil if a turn can be shown in WINDOW now."
  (and vellumory-book-turn (> vellumory-book-turn 0) vellumory-book-turn-style vellumory-smooth-scroll
       (display-graphic-p (window-frame window)) (not noninteractive) (not executing-kbd-macro)
       (not (input-pending-p))
       (> (- (float-time) vellumory-book--turned) (* 1.2 vellumory-book-turn))
       (equal (vellumory--windows) (list window))
       (vellumory--turns-sideways-p)))

(defun vellumory-book-turning (turn)
  "Call TURN, which turns pages, and show the leaf going over if that can be."
  (let* ((window (selected-window)) (page (alist-get 'page (vellumory--reading-position window)))
         (old (and page (vellumory-book--may-turn-p window)
                   (vellumory-book--strips page)))
         (generation vellumory--generation))
    (vellumory-book--finish)
    (funcall turn)
    (let ((next (alist-get 'page (vellumory--reading-position window))))
      (unless (or (null page) (eql next page))
        (when-let* ((old) ((= generation vellumory--generation))
                    (bounds (vellumory--spread-bounds next window))
                    ;; All of the spread is in view, or would be but for the
                    ;; lines a menu or key hints take for a moment.
                    ((<= (- (cdr bounds) (car bounds))
                         (max 0 (- (vellumory--body-height) (window-body-height window t)))))
                    (heights (vellumory-book--heights next)) (former (vellumory-book--heights page))
                    ;; Pages of another shape have no leaf in common.
                    ((< (abs (- (car heights) (car former))) (* 0.03 (car heights))))
                    (new (vellumory-book--strips next)))
          (vellumory-book--start window next old new former heights (> next page)))
        (setq vellumory-book--turned (float-time))))))

(defun vellumory-book--request (old new former heights leftward)
  "The worker's request for the turn from the strips OLD to NEW, but its progress.
FORMER and HEIGHTS are the `vellumory-book--heights' of both.  A leaf that
does not go LEFTWARD is drawn as one that does, from the end."
  (let* ((width (vellumory-book--device (vellumory--row-width)))
         (two (= vellumory--columns 2))
         (spine (if two (vellumory-book--device vellumory--width) 0))
         (right (if two (vellumory-book--device (+ vellumory--width (vellumory--spread-gap))) 0))
         (colours (and two (vellumory--spine-colours)))
         (byte (lambda (c) (min 255 (max 0 (round (* 255 c))))))
         (desk (mapcar byte (color-name-to-rgb (or (vellumory--desk-colour) (face-background 'vellumory-desk nil t)))))
         (fold (and colours
                    (cl-loop for x below (- right spine)
                             append (mapcar byte (nth (min (1- (length colours)) (floor (/ x vellumory--scale)))
                                                      colours)))))
         (rows (mapcar (lambda (h) (if fold (vellumory-book--device (cdr h)) 0))
                       (if leftward (list former heights) (list heights former)))))
    `((old . ,(if leftward old new)) (new . ,(if leftward new old))
      (width . ,width) (height . ,(vellumory-book--device (car heights)))
      (spine . ,spine) (fold . ,(vconcat fold)) (fold_rows . ,(vconcat rows))
      (desk . ,(+ (ash (nth 0 desk) 16) (ash (nth 1 desk) 8) (nth 2 desk)))
      (style . ,(symbol-name vellumory-book-turn-style))
      (priority . 0))))

(defun vellumory-book--start (window page old new former heights forward)
  "Draw the turn to the spread of PAGE, which WINDOW shows by now.
OLD and NEW are the strips of both spreads, FORMER and HEIGHTS their
heights.  FORWARD goes on in the document, otherwise back."
  (let* ((leftward (not (eq forward (and vellumory--rtl t))))
         (canvas (and (bound-and-true-p vellumory-present-canvas) (image-type-available-p 'canvas)))
         (request (append (and canvas '((format . "argb") (slot . 8)))
                          (vellumory-book--request old new former heights leftward)))
         (extent (vellumory-book--extent page))
         (turn (list :window window :canvas canvas :request request :leftward leftward
                     :width (vellumory--row-width) :height (car heights)
                     :generation vellumory--generation :extent extent
                     :start (float-time) :overlay nil :image nil :timer nil :waiting nil :asked 0.0))
         (deadline (+ (float-time) vellumory-book--patience)))
    (setq vellumory-book--turn turn vellumory-book--frames 0)
    (vellumory-book--ask turn (current-buffer))
    ;; The new spread must not flash up first: the turn starts with a frame.
    (while (and (eq vellumory-book--turn turn) (not (plist-get turn :overlay)) (< (float-time) deadline)
                (process-live-p vellumory--process))
      (accept-process-output vellumory--process 0.005))
    (if (not (and (eq vellumory-book--turn turn) (plist-get turn :overlay))) (vellumory-book--finish)
      ;; Point is an anchor, not a place: leave it under the frames.
      (setq disable-point-adjustment t)
      (add-hook 'pre-command-hook #'vellumory-book--finish nil t)
      (let ((buffer (current-buffer)))
        (plist-put turn :timer
                   (run-at-time 0 (/ 1.0 60)
                                (lambda ()
                                  (if (buffer-live-p buffer)
                                      (with-current-buffer buffer (vellumory-book--ask turn buffer))
                                    ;; Killed in the middle of the turn, by a program.
                                    (cancel-timer (plist-get turn :timer))))))))))

(defun vellumory-book--ask (turn buffer)
  "Ask for the frame TURN is at in BUFFER, unless one is under way; end it in time."
  (when (eq vellumory-book--turn turn)
    (let ((passed (/ (- (float-time) (plist-get turn :start)) vellumory-book-turn)))
      (cond
       ((or (>= passed 1.0) (/= (plist-get turn :generation) vellumory--generation)
            (not (window-live-p (plist-get turn :window)))
            (not (eq (window-buffer (plist-get turn :window)) buffer)))
        (vellumory-book--finish))
       ((not (plist-get turn :waiting))
        (plist-put turn :waiting t)
        (plist-put turn :asked (float-time))
        (let* ((eased (* passed passed (- 3 (* 2 passed)))) ; slow at both ends, as a hand
               (progress (if (plist-get turn :leftward) eased (- 1.0 eased))))
          (vellumory--rpc "turn-frame" `((progress . ,progress) ,@(plist-get turn :request))
                          (lambda (reply)
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (plist-put turn :waiting nil)
                                (when (eq vellumory-book--turn turn)
                                  (if-let* ((path (alist-get 'path (alist-get 'result reply))))
                                      (progn
                                        ;; The worker bends the next one while this is drawn, but
                                        ;; no more of them than a screen shows: then the timer asks.
                                        (when (and (plist-get turn :overlay)
                                                   (> (- (float-time) (plist-get turn :asked)) 0.008))
                                          (vellumory-book--ask turn buffer))
                                        (when (eq vellumory-book--turn turn) (vellumory-book--show turn path)))
                                    ;; A strip gone meanwhile: the page is there.
                                    (vellumory-book--finish)))))))))))))

(defun vellumory-book--show (turn path)
  "Show the frame of TURN in the file PATH over the new spread."
  (let ((width (plist-get turn :width)) (height (plist-get turn :height))
        (extent (plist-get turn :extent)) (former (plist-get turn :image)))
    (cl-incf vellumory-book--frames)
    (if (and former (plist-get turn :canvas)) (canvas-refresh former t)
      (let ((image (if (plist-get turn :canvas)
                       (list 'image :type 'canvas :id (gensym "vellumory-turn-")
                             :data-width (vellumory-book--device width) :data-height (vellumory-book--device height)
                             :file path :scale (/ 1.0 vellumory--scale) :ascent 100
                             :transform-smoothing (/= vellumory--scale 1.0))
                     (create-image path 'pbm nil :scale 1.0 :width width :height height
                                   :ascent 100 :transform-smoothing (/= vellumory--scale 1.0)))))
        (unless (plist-get turn :overlay)
          (plist-put turn :overlay (make-overlay (car extent) (cdr extent))))
        (overlay-put (plist-get turn :overlay) 'display image)
        (plist-put turn :image image)
        (when former (image-flush former t))))))

(defun vellumory-book--finish ()
  "End the turn being drawn, if any: the new spread is there."
  (when-let* ((turn vellumory-book--turn))
    (setq vellumory-book--turn nil)
    (remove-hook 'pre-command-hook #'vellumory-book--finish t)
    (when (timerp (plist-get turn :timer)) (cancel-timer (plist-get turn :timer)))
    (when (overlayp (plist-get turn :overlay)) (delete-overlay (plist-get turn :overlay)))
    (when (plist-get turn :image) (image-flush (plist-get turn :image) t))))

(provide 'vellumory-book)
;;; vellumory-book.el ends here
