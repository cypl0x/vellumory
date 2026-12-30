;;; vellumory-terminal.el --- Pages in a text terminal -*- lexical-binding: t; -*-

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

;; Emacs draws no images in a text terminal, but some terminals do: kitty's
;; graphics protocol has a way for programs that know nothing of images.  A
;; picture is sent to the terminal once, under a number.  After that a cell
;; with the character U+10EEEE stands for a piece of it: the cell's colour is
;; the number, and two combining characters say which row and column of the
;; picture it is.  To Emacs, and to tmux and ssh between the two, that is
;; text: it scrolls, is covered by other windows and drawn again like any.
;;
;; The buffer has every page of the document as lines of such cells, blank
;; until a window comes near them.  `vellumory-reflow' shows the document's
;; text instead, which is all other terminals get.

;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'vellumory-caret)

(defvar vellumory--pages)
(defvar vellumory--outline)
(defvar vellumory--last-position)
(defvar vellumory--status)
(defvar vellumory--book-view)
(defvar vellumory--spread)
(defvar vellumory--rtl)
(defvar vellumory--selection)
(declare-function vellumory--page-overlay "vellumory-select" (page))
(declare-function vellumory--select-and-set "vellumory-select" (start end mode))
(declare-function vellumory--link-at "vellumory-select" (page x y))
(declare-function vellumory--visit-link "vellumory-select" (link))
(declare-function vellumory-clear-selection "vellumory-select" ())
(declare-function vellumory-copy-selection "vellumory-select" ())
(declare-function vellumory-follow-link "vellumory-select" ())
(declare-function vellumory--ensure-links "vellumory-select" (page))
(declare-function vellumory-highlight "vellumory-annotate" (&optional comment))
(declare-function vellumory-underline "vellumory-annotate" (&optional comment))
(declare-function vellumory-strike-out "vellumory-annotate" (&optional comment))
(declare-function vellumory-squiggly "vellumory-annotate" (&optional comment))
(declare-function vellumory-undo "vellumory-edit" ())
(declare-function vellumory-redo "vellumory-edit" ())
(declare-function vellumory-history-back "vellumory-select" ())
(declare-function vellumory-history-forward "vellumory-select" ())
(declare-function vellumory-search "vellumory-search" (&optional sensitive regexp))
(declare-function vellumory-search-regexp "vellumory-search" (&optional sensitive))
(declare-function vellumory-search-next "vellumory-search" ())
(declare-function vellumory-search-previous "vellumory-search" ())
(declare-function vellumory-search-clear "vellumory-search" ())
(defvar vellumory--view-chosen)
(declare-function vellumory--enter-book-view "vellumory" (&optional spread))
(declare-function vellumory--leave-book-view "vellumory" ())
(declare-function vellumory--save-position "vellumory" (&optional quick))
(declare-function vellumory--windows "vellumory" ())
(declare-function vellumory--layout-preserving "vellumory" ())
(defvar vellumory-program)
(declare-function vellumory--rpc "vellumory" (method params callback &optional id))
(declare-function vellumory--theme-params "vellumory" ())
(declare-function vellumory-cycle-theme "vellumory" ())
(declare-function vellumory--choose "vellumory-install" (prompt collection))
(declare-function vellumory--page-description "vellumory-navigation" (page))
(declare-function vellumory--outline-description "vellumory-navigation" (entry index))
(declare-function vellumory-reflow "vellumory-reflow" (&optional window automatic))
(declare-function vellumory-reflow--show-in "vellumory-reflow" (window buffer))

(defcustom vellumory-terminal-images 'auto
  "Whether documents show their pages in a text terminal, as images.
`auto' does where the terminal is known to draw them: kitty and Ghostty, also
through tmux when its option `allow-passthrough' is on.  Without images, or
with nil, a terminal shows the document's text."
  :type '(choice (const :tag "Where the terminal can" auto) (const :tag "Always" t)
                 (const :tag "Never: show the text" nil))
  :group 'vellumory)

(defconst vellumory-terminal--known "kitty\\|ghostty"
  "Terminals, by the name in TERM, that draw images from placeholder cells.")

(defconst vellumory-terminal--placeholder #x10EEEE "The cell that stands for a piece of an image.")

(defconst vellumory-terminal--marks
  (vconcat (mapcar (lambda (hex) (string-to-number hex 16)) (split-string "\
0305 030D 030E 0310 0312 033D 033E 033F 0346 034A 034B 034C 0350 0351 0352
0357 035B 0363 0364 0365 0366 0367 0368 0369 036A 036B 036C 036D 036E 036F
0483 0484 0485 0486 0487 0592 0593 0594 0595 0597 0598 0599 059C 059D 059E
059F 05A0 05A1 05A8 05A9 05AB 05AC 05AF 05C4 0610 0611 0612 0613 0614 0615
0616 0617 0657 0658 0659 065A 065B 065D 065E 06D6 06D7 06D8 06D9 06DA 06DB
06DC 06DF 06E0 06E1 06E2 06E4 06E7 06E8 06EB 06EC 0730 0732 0733 0735 0736
073A 073D 073F 0740 0741 0743 0745 0747 0749 074A 07EB 07EC 07ED 07EE 07EF
07F0 07F1 07F3 0816 0817 0818 0819 081B 081C 081D 081E 081F 0820 0821 0822
0823 0825 0826 0827 0829 082A 082B 082C 082D 0951 0953 0954 0F82 0F83 0F86
0F87 135D 135E 135F 17DD 193A 1A17 1A75 1A76 1A77 1A78 1A79 1A7A 1A7B 1A7C
1B6B 1B6D 1B6E 1B6F 1B70 1B71 1B72 1B73 1CD0 1CD1 1CD2 1CDA 1CDB 1CE0 1DC0
1DC1 1DC3 1DC4 1DC5 1DC6 1DC7 1DC8 1DC9 1DCB 1DCC 1DD1 1DD2 1DD3 1DD4 1DD5
1DD6 1DD7 1DD8 1DD9 1DDA 1DDB 1DDC 1DDD 1DDE 1DDF 1DE0 1DE1 1DE2 1DE3 1DE4
1DE5 1DE6 1DFE 20D0 20D1 20D4 20D5 20D6 20D7 20DB 20DC 20E1 20E7 20E9 20F0
2CEF 2CF0 2CF1 2DE0 2DE1 2DE2 2DE3 2DE4 2DE5 2DE6 2DE7 2DE8 2DE9 2DEA 2DEB
2DEC 2DED 2DEE 2DEF 2DF0 2DF1 2DF2 2DF3 2DF4 2DF5 2DF6 2DF7 2DF8 2DF9 2DFA
2DFB 2DFC 2DFD 2DFE 2DFF A66F A67C A67D A6F0 A6F1 A8E0 A8E1 A8E2 A8E3 A8E4
A8E5 A8E6 A8E7 A8E8 A8E9 A8EA A8EB A8EC A8ED A8EE A8EF A8F0 A8F1 AAB0 AAB2
AAB3 AAB7 AAB8 AABE AABF AAC1 FE20 FE21 FE22 FE23 FE24 FE25 FE26 10A0F 10A38
1D185 1D186 1D187 1D188 1D189 1D1AA 1D1AB 1D1AC 1D1AD 1D242 1D243 1D244")))
  "The combining characters that count rows and columns, from 0 on.
kitty publishes them as rowcolumn-diacritics.txt.")

(defconst vellumory-terminal--keep 9 "Pages whose images the terminal keeps.")

(defconst vellumory-terminal--band 8
  "Lines of a page in one image.
A page is several: when the caret moves or another match is the current one,
only the images that differ are made and sent again.  Each is called a part
and has a number, see `vellumory-terminal--part'.")

(defvar-local vellumory-terminal--source nil "The document this buffer shows.")
(defvar-local vellumory-terminal--buffer nil "In a document: the buffer with its pages for terminals.")
(defvar-local vellumory-terminal--starts nil "Vector: the marker where each page begins.")
(defvar-local vellumory-terminal--rows nil "Vector: the lines of each page.")
(defvar-local vellumory-terminal--spreads nil
  "Vector: for each page the pages shown side by side with it, from the left.
nil stands for an empty place, as beside a book's cover.")
(defvar-local vellumory-terminal--errors nil "Alist (PART . TEXT): what is shown in place of a page.")
(defvar-local vellumory-terminal--shown nil "Alist (PART . IMAGE NUMBER), last shown first.")
(defvar-local vellumory-terminal--asked nil "Parts asked of the worker.")
(defvar-local vellumory-terminal--marked nil
  "Alist (PART . OVERLAY): what is marked on the parts shown, as drawn.")
(defvar-local vellumory-terminal--generation 0 "Bumped when replies in flight no longer apply.")
(defvar-local vellumory-terminal--columns nil "Cells across a page.")
(defvar-local vellumory-terminal--cell nil "Size of a cell in pixels, (WIDTH . HEIGHT), at the last layout.")
(defvar-local vellumory-terminal--window-width nil "Columns of the window it was laid out for.")
(defvar-local vellumory-terminal--zoom 1.0 "Width of a page, as a share of the window's.")
(defvar vellumory-terminal--serial nil
  "Number of the image sent last.
It starts at random: other programs in panes of one tmux send images to
the same terminal.")

;;;; The terminal

(defun vellumory-terminal--tmux (frame format)
  "What the tmux FRAME is in says to FORMAT, or nil without tmux."
  (when-let* ((tmux (getenv "TMUX" frame))
              ((executable-find "tmux")))
    (with-temp-buffer
      (when (eql 0 (apply #'call-process "tmux" nil '(t nil) nil "-S" (car (split-string tmux ","))
                          "display-message" "-p"
                          (append (when-let* ((pane (getenv "TMUX_PANE" frame))) (list "-t" pane)) (list format))))
        (string-trim (buffer-string))))))

(defun vellumory-terminal--facts (frame)
  "What is known of FRAME's terminal, a plist, asked once per terminal.
:tmux is non-nil inside tmux, :draws if it draws images, :cell is the size
of a cell in pixels, (WIDTH . HEIGHT), if tmux knows it."
  (or (terminal-parameter frame 'vellumory-terminal)
      (let* ((said (vellumory-terminal--tmux
                    frame "#{client_termname} #{client_cell_width} #{client_cell_height} #{allow-passthrough}"))
             (words (and said (split-string said " ")))
             (name (if said (car words) (or (tty-type frame) "")))
             (width (string-to-number (or (nth 1 words) "0")))
             (height (string-to-number (or (nth 2 words) "0")))
             (facts (list :tmux (and (getenv "TMUX" frame) t)
                          :draws (and (or (string-match-p vellumory-terminal--known name)
                                          (and (not said)
                                               (or (getenv "KITTY_WINDOW_ID" frame)
                                                   (equal (getenv "TERM_PROGRAM" frame) "ghostty"))))
                                      (or (not said) (member (nth 3 words) '("on" "all")))
                                      t)
                          :cell (and (> width 0) (> height 0) (cons width height)))))
        (set-terminal-parameter frame 'vellumory-terminal facts)
        facts)))

(defun vellumory-terminal--draws-p (window)
  "Non-nil if WINDOW is in a text terminal that can show pages.
A cell's colour is an image's number, so it takes one of 24 bits."
  (let ((frame (window-frame window)))
    (and vellumory-terminal-images (not noninteractive) (not (display-graphic-p frame))
         (>= (display-color-cells frame) 16777216)
         (or (eq vellumory-terminal-images t) (plist-get (vellumory-terminal--facts frame) :draws)))))

(defun vellumory-terminal--wrap (command tmux)
  "COMMAND, a graphics command's text, as a terminal takes it.
With TMUX, as tmux passes it on to the terminal it runs in."
  (let ((escape (concat "\e_G" command "\e\\")))
    (if tmux (concat "\ePtmux;" (string-replace "\e" "\e\e" escape) "\e\\") escape)))

(defun vellumory-terminal--commands (number png columns rows)
  "The commands that send PNG, in base64, as image NUMBER of COLUMNS by ROWS cells.
A command holds at most 4096 characters of it."
  (let ((length (length png)) (start 0) commands)
    (while (or (null commands) (< start length))
      (let ((end (min length (+ start 4096))))
        (push (concat (when (= start 0) (format "a=T,U=1,q=2,f=100,i=%d,c=%d,r=%d," number columns rows))
                      (format "m=%d;" (if (< end length) 1 0))
                      (substring png start end))
              commands)
        (setq start end)))
    (nreverse commands)))

(defun vellumory-terminal--send (commands)
  "Send graphics COMMANDS to the terminals that show this buffer."
  (let (done)
    (dolist (window (get-buffer-window-list nil nil t))
      (let ((terminal (frame-terminal (window-frame window))))
        (unless (or (memq terminal done) (display-graphic-p (window-frame window)))
          (push terminal done)
          (let ((tmux (plist-get (vellumory-terminal--facts (window-frame window)) :tmux)))
            (send-string-to-terminal (mapconcat (lambda (command) (vellumory-terminal--wrap command tmux)) commands)
                                     terminal)))))))

;;;; The pages as text

(defun vellumory-terminal--line (number row columns each)
  "The cells of ROW of image NUMBER, COLUMNS wide.
A cell without marks continues the one before it, so the first is enough;
with EACH every cell has its own, for a line whose beginning may be out of
the window."
  (let ((cell (lambda (column)
                (let ((parts (list vellumory-terminal--placeholder '(Bc . Bc) (aref vellumory-terminal--marks row)
                                   '(Bc . Bc) (aref vellumory-terminal--marks column))))
                  (compose-string (string vellumory-terminal--placeholder) 0 1 parts)))))
    (propertize (if each (mapconcat cell (number-sequence 0 (1- columns)))
                  (concat (funcall cell 0) (make-string (1- columns) vellumory-terminal--placeholder)))
                'face (list :foreground (format "#%06x" number)))))

(defun vellumory-terminal--geometry (size columns cell)
  "(ROWS WIDTH) of a page of SIZE, an alist, COLUMNS cells wide.
CELL is a cell's size in pixels.  WIDTH is that of the picture, in pixels:
so wide that it fills ROWS whole lines, and the terminal need not scale it."
  (let* ((width (alist-get 'width size)) (height (alist-get 'height size))
         (rows (max 1 (min (length vellumory-terminal--marks)
                           (floor (/ (* columns (car cell) height) width (cdr cell)))))))
    (list rows (max 1 (min (* columns (car cell)) (ceiling (/ (* rows (cdr cell) width) (float height))))))))

(defun vellumory-terminal--part (page band) "The number of BAND, counted from 0, of PAGE." (+ (* 64 page) band))
(defun vellumory-terminal--part-page (part) "The page PART is of." (/ part 64))
(defun vellumory-terminal--part-top (part) "The line of its page PART begins at." (* vellumory-terminal--band (% part 64)))

(defun vellumory-terminal--part-rows (part)
  "The lines of PART: fewer in a page's last one."
  (min vellumory-terminal--band
       (- (aref vellumory-terminal--rows (vellumory-terminal--part-page part)) (vellumory-terminal--part-top part))))

(defun vellumory-terminal--parts (page)
  "The parts of PAGE, from the top."
  (cl-loop for band from 0 below (ceiling (aref vellumory-terminal--rows page) vellumory-terminal--band)
           collect (vellumory-terminal--part page band)))

(defun vellumory-terminal--measure-cell (frame)
  "The size of a cell of FRAME's terminal in pixels, (WIDTH . HEIGHT).
tmux knows it of the terminal it runs in; otherwise the kernel does, which
the worker asks.  Where neither does, cells are half as wide as high."
  (or (plist-get (vellumory-terminal--facts frame) :cell)
      (when-let* ((name (terminal-name (frame-terminal frame)))
                  ;; The terminal Emacs was started in goes by a name that
                  ;; means another one, or none, to other processes.
                  (input (format "/proc/%d/fd/0" (emacs-pid)))
                  (name (cond ((not (equal name "/dev/tty")) name)
                              ((file-exists-p input) input)
                              (t (alist-get 'ttname (process-attributes (emacs-pid))))))
                  (said (with-temp-buffer
                          (and (eq 0 (ignore-errors (call-process vellumory-program nil '(t nil) nil "cell" name)))
                               (mapcar #'string-to-number (split-string (buffer-string))))))
                  ((and (= 2 (length said)) (> (car said) 0) (> (cadr said) 0))))
        (cons (car said) (cadr said)))
      '(10 . 20)))

(defun vellumory-terminal--layout ()
  "Lay the pages out as blank lines, for the window's width and the zoom."
  (let* ((window (or (get-buffer-window nil t) (selected-window)))
         (margins (window-margins window))
         (whole (+ (window-body-width window) (or (car margins) 0) (or (cdr margins) 0)))
         (cell (setq vellumory-terminal--cell (vellumory-terminal--measure-cell (window-frame window))))
         (pages (buffer-local-value 'vellumory--pages vellumory-terminal--source))
         (spreads (vellumory-terminal--spread-pages (length pages)))
         (places (apply #'max 1 (mapcar #'length spreads)))
         (columns (max 8 (min (length vellumory-terminal--marks)
                              (round (* vellumory-terminal--zoom
                                        (if (vellumory-terminal--book-p)
                                            (vellumory-terminal--book-columns
                                             pages places (- whole 2) (1- (window-body-height window)) cell)
                                          (- whole 2)))))))
         (inhibit-read-only t))
    (vellumory-terminal--forget)
    (cl-incf vellumory-terminal--generation)
    (setq vellumory-terminal--asked nil vellumory-terminal--errors nil vellumory-terminal--marked nil
          vellumory-terminal--spreads (make-vector (length pages) nil)
          vellumory-terminal--columns columns vellumory-terminal--window-width whole
          vellumory-terminal--starts (make-vector (length pages) nil)
          vellumory-terminal--rows (make-vector (length pages) 0))
    (let ((margin (max 0 (/ (- whole (* places columns)) 2))))
      ;; One column more than the page: without, its lines count as cut off.
      (set-window-margins window margin (max 0 (1- margin))))
    (erase-buffer)
    (dolist (spread spreads)
      (let ((start (point-marker)) (shown (delq nil (copy-sequence spread))) (most 1))
        (dolist (page shown)
          (let ((rows (car (vellumory-terminal--geometry (aref pages page) columns cell))))
            (setq most (max most rows))
            (aset vellumory-terminal--starts page start)
            (aset vellumory-terminal--spreads page spread)
            (aset vellumory-terminal--rows page rows)))
        ;; A book's next pages do not look in from below.
        (when (vellumory-terminal--book-p) (setq most (max most (1- (window-body-height window)))))
        (insert (propertize (make-string (1+ most) ?\n) 'vellumory-page (apply #'min shown)))))))

(defun vellumory-terminal--book-p ()
  "Non-nil if the document is read as a book: two pages at a time."
  (buffer-local-value 'vellumory--book-view vellumory-terminal--source))

(defun vellumory-terminal--spread-pages (count)
  "The COUNT pages as lists of those side by side, from the left."
  (if (not (vellumory-terminal--book-p)) (mapcar #'list (number-sequence 0 (1- count)))
    (with-current-buffer vellumory-terminal--source
      (let ((page (if (eq vellumory--spread 'pairs) 0 -1)) spreads)
        (while (< page count)
          (let ((spread (list (and (>= page 0) page) (and (< (1+ page) count) (1+ page)))))
            (push (if vellumory--rtl (nreverse spread) spread) spreads))
          (cl-incf page 2))
        (nreverse spreads)))))

(defun vellumory-terminal--book-columns (pages places width height cell)
  "Columns of a page so that PLACES of PAGES fit into WIDTH by HEIGHT cells.
CELL is a cell's size in pixels."
  (let ((shape (apply #'min (mapcar (lambda (size) (/ (alist-get 'width size) (float (alist-get 'height size)))) pages))))
    (min (/ width places)
         (floor (/ (* height (cdr cell) shape) (car cell))))))

(defun vellumory-terminal--draw (page &optional top count)
  "Fill the lines of PAGE, and of the page beside it, with what there is.
With TOP and COUNT, only COUNT lines from TOP on."
  (let* ((inhibit-read-only t) (columns vellumory-terminal--columns)
         (spread (aref vellumory-terminal--spreads page)) (shown (delq nil (copy-sequence spread)))
         (window (get-buffer-window nil t))
         (each (and window (> (* columns (length spread)) (window-body-width window)))))
    (save-excursion
      (goto-char (aref vellumory-terminal--starts page))
      (forward-line (or top 0))
      (cl-loop
       with rows = (apply #'max (mapcar (lambda (page) (aref vellumory-terminal--rows page)) shown))
       for row from (or top 0) below (if count (min rows (+ top count)) rows) do
        (let ((start (point)))
          ;; Insert, then delete: a marker of the page stays before its text.
          (goto-char (line-end-position))
          (let ((end (point)))
            (insert (propertize (mapconcat (lambda (page) (vellumory-terminal--piece page row columns each)) spread)
                                'vellumory-page (apply #'min shown)))
            (delete-region start end))
          (forward-line 1))))))

(defun vellumory-terminal--piece (page row columns each)
  "What stands in ROW of PAGE, COLUMNS wide: cells of its image, text or blanks.
EACH is as in `vellumory-terminal--line'."
  (let* ((part (and page (vellumory-terminal--part page (/ row vellumory-terminal--band))))
         (row-there (% row vellumory-terminal--band))
         (number (and part (cdr (assq part vellumory-terminal--shown))))
         (text (and part (cdr (assq part vellumory-terminal--errors)))))
    (cond ((and number (< row (aref vellumory-terminal--rows page)))
           (vellumory-terminal--line number row-there columns each))
          ((and text (= row-there 0)) (truncate-string-to-width text columns nil ?\s))
          (t (make-string columns ?\s)))))

(defun vellumory-terminal--forget (&optional pages)
  "Delete the images of PAGES, or all, from the terminal."
  (let ((gone (if pages (seq-filter (lambda (entry) (memq (vellumory-terminal--part-page (car entry)) pages))
                                    vellumory-terminal--shown)
                vellumory-terminal--shown)))
    (when gone
      (vellumory-terminal--send (mapcar (lambda (entry) (format "a=d,d=I,q=2,i=%d;" (cdr entry))) gone))
      (setq vellumory-terminal--shown (seq-difference vellumory-terminal--shown gone)))))

(defun vellumory-terminal--visible ()
  "The parts in the windows that show this buffer, then those near them."
  (let ((parts (seq-mapcat #'vellumory-terminal--parts (vellumory-terminal--visible-pages)))
        (views (mapcar (lambda (window) (cons (line-number-at-pos (window-start window)) (window-body-height window)))
                       (get-buffer-window-list nil nil t)))
        (starts (make-hash-table)))
    (cl-flet ((in-view-p (part)
                (let* ((page (vellumory-terminal--part-page part))
                       (top (+ (or (gethash page starts)
                                   (puthash page (line-number-at-pos (aref vellumory-terminal--starts page)) starts))
                               (vellumory-terminal--part-top part))))
                  (seq-some (pcase-lambda (`(,from . ,height))
                              (and (< top (+ from height)) (> (+ top (vellumory-terminal--part-rows part)) from)))
                            views))))
      (append (seq-filter #'in-view-p parts) (seq-remove #'in-view-p parts)))))

(defun vellumory-terminal--visible-pages ()
  "The pages in the windows that show this buffer, then their neighbours."
  (let (visible (count (length vellumory-terminal--starts)))
    (dolist (window (get-buffer-window-list nil nil t))
      (let ((from (get-text-property (window-start window) 'vellumory-page))
            (to (save-excursion
                  (goto-char (window-start window))
                  (forward-line (window-body-height window))
                  (get-text-property (max (point-min) (1- (point))) 'vellumory-page))))
        (when (and from to) (setq visible (append visible (number-sequence from to))))))
    (when visible
      ;; A page's lines are its neighbour's too: ask for both.
      (let ((all (delete-dups (append visible (seq-mapcat #'vellumory-terminal--beside visible)))))
        (delete-dups
         (seq-mapcat #'vellumory-terminal--beside
                     (seq-filter (lambda (page) (< -1 page count))
                                 (append all (list (1+ (apply #'max all)) (1- (apply #'min all)))))))))))

(defun vellumory-terminal--beside (page)
  "The pages shown side by side with PAGE, itself among them."
  (delq nil (copy-sequence (aref vellumory-terminal--spreads page))))

(defun vellumory-terminal--refresh (&rest _)
  "Ask for what is in view and has no image yet; drop pages far away."
  (when (and vellumory-terminal--starts (buffer-live-p vellumory-terminal--source))
    (let ((wanted (vellumory-terminal--visible)) (rank -1) (overlays (make-hash-table)))
      (dolist (part wanted)
        (cl-incf rank)
        (let* ((entry (assq part vellumory-terminal--shown)) (page (vellumory-terminal--part-page part))
               (overlay (with-memoization (gethash page overlays) (list (vellumory-terminal--overlay page))))
               (marks (vellumory-terminal--marks-of part (car overlay))))
          (when entry (setq vellumory-terminal--shown (cons entry (delq entry vellumory-terminal--shown))))
          ;; The picture there stays until the one with other marks comes.
          (unless (or (memq part vellumory-terminal--asked)
                      (and entry (equal marks (alist-get part vellumory-terminal--marked))))
            (vellumory-terminal--ask part rank marks))))
      (let ((near (mapcar #'vellumory-terminal--part-page wanted))
            (recent (delete-dups (mapcar (lambda (entry) (vellumory-terminal--part-page (car entry)))
                                         vellumory-terminal--shown))))
        (when-let* ((far (seq-remove (lambda (page) (memq page near)) (nthcdr vellumory-terminal--keep recent))))
          (vellumory-terminal--forget far)
          (mapc #'vellumory-terminal--draw far))))))

(defun vellumory-terminal--overlay (page)
  "What is marked on PAGE: matches, the selection, link hints, the caret."
  (with-current-buffer vellumory-terminal--source (vellumory--page-overlay page)))

(defun vellumory-terminal--marks-of (part overlay)
  "What of OVERLAY, that of its page, is on PART, or nil."
  (when overlay
    (let* ((page (vellumory-terminal--part-page part)) (top (vellumory-terminal--part-top part))
           (line (/ (float (alist-get 'height (aref (buffer-local-value 'vellumory--pages vellumory-terminal--source) page)))
                    (aref vellumory-terminal--rows page)))
           ;; With a little of the lines around, for what is smoothed there.
           (from (* line (- top 0.1))) (to (* line (+ top (vellumory-terminal--part-rows part) 0.1)))
           quads kinds)
      (cl-loop for quad across (alist-get 'quads overlay) for kind across (alist-get 'kinds overlay)
               for ys = (list (aref quad 1) (aref quad 3) (aref quad 5) (aref quad 7))
               when (and (< (apply #'min ys) to) (> (apply #'max ys) from))
               do (push quad quads) (push kind kinds))
      (when quads
        `((quads . ,(vconcat (nreverse quads))) (kinds . ,(vconcat (nreverse kinds)))
          ,@(seq-remove (lambda (entry) (memq (car entry) '(quads kinds))) overlay))))))

(defun vellumory-terminal--ask (part rank marks)
  "Ask the worker for the picture of PART with MARKS, the RANKth wanted."
  (push part vellumory-terminal--asked)
  (let* ((buffer (current-buffer)) (generation vellumory-terminal--generation)
         (columns vellumory-terminal--columns) (cell vellumory-terminal--cell)
         (page (vellumory-terminal--part-page part))
         (top (* (cdr cell) (vellumory-terminal--part-top part)))
         (bottom (+ top (* (cdr cell) (vellumory-terminal--part-rows part)))))
    (with-current-buffer vellumory-terminal--source
      ;; Known by the time one of them is clicked.
      (vellumory--ensure-links page)
      (let* ((size (aref vellumory--pages page)) (theme (vellumory--theme-params))
             (width (cadr (vellumory-terminal--geometry size columns cell))))
        (vellumory--rpc
         "render" `((page . ,page) (width . ,width) (top . ,top) (bottom . ,bottom)
                    (priority . ,rank) (png . t) ,@(and theme `((theme . ,theme)))
                    ,@(and marks `((overlay . ,marks))))
         (lambda (reply)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (when (= generation vellumory-terminal--generation)
                 (setq vellumory-terminal--asked (delq part vellumory-terminal--asked))
                 (setf (alist-get part vellumory-terminal--marked nil t) marks)
                 (vellumory-terminal--arrived part reply)
                 ;; The marks may have moved on meanwhile: one picture at a time.
                 (unless (equal marks (vellumory-terminal--marks-of part (vellumory-terminal--overlay page)))
                   (vellumory-terminal--refresh)))))))))))

(defun vellumory-terminal--arrived (part reply)
  "Show PART's picture from the worker's REPLY."
  (let ((page (vellumory-terminal--part-page part)) (top (vellumory-terminal--part-top part))
        (rows (vellumory-terminal--part-rows part))
        (png (alist-get 'png (alist-get 'result reply))))
    (cond
     ((not (get-buffer-window nil t)))
     (png
      (setq vellumory-terminal--serial
            (if vellumory-terminal--serial (1+ (mod vellumory-terminal--serial #xfffffe))
              (+ #x10000 (random #xe00000))))
      (let ((number vellumory-terminal--serial) (columns vellumory-terminal--columns))
        (vellumory-terminal--send
         (vellumory-terminal--commands number png columns rows))
        (let ((old (assq part vellumory-terminal--shown)))
          (setq vellumory-terminal--shown (cons (cons part number) (delq old vellumory-terminal--shown)))
          (vellumory-terminal--draw page top rows)
          (when old
            ;; First the new one is on the screen, then the old one goes.
            (redisplay)
            (vellumory-terminal--send (list (format "a=d,d=I,q=2,i=%d;" (cdr old))))))))
     (t
      ;; Said once for the page.
      (unless (seq-some (lambda (entry) (= page (vellumory-terminal--part-page (car entry)))) vellumory-terminal--errors)
        (push (cons part (format "[Page %d could not be drawn: %s]" (1+ page)
                                 (or (alist-get 'error reply) "this worker is too old")))
              vellumory-terminal--errors)
        (vellumory-terminal--draw page top rows))
      ;; Shown as it is: not asked for again and again.
      (push part vellumory-terminal--asked)))))

;;;; Places

(defun vellumory-terminal--here ()
  "(PAGE . Y) at the top of the window, Y a fraction of the page."
  (let* ((start (if-let* ((window (get-buffer-window nil t))) (window-start window) (point)))
         (page (or (get-text-property start 'vellumory-page) 0)))
    (cons page (min 1.0 (/ (float (count-lines (aref vellumory-terminal--starts page) start))
                           (aref vellumory-terminal--rows page))))))

(defun vellumory-terminal--show (page y)
  "Show PAGE from Y, a fraction of its height, at the top of the window."
  (let ((page (max 0 (min page (1- (length vellumory-terminal--starts))))))
    (goto-char (aref vellumory-terminal--starts page))
    (forward-line (round (* y (aref vellumory-terminal--rows page))))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-point window (point))
      (set-window-start window (point)))
    (vellumory-terminal--refresh)))

(defun vellumory-terminal--remember ()
  "Make the place shown here the document's reading position."
  (when (and vellumory-terminal--starts (buffer-live-p vellumory-terminal--source))
    (pcase-let ((`(,page . ,y) (vellumory-terminal--here)))
      (with-current-buffer vellumory-terminal--source
        (setq vellumory--last-position
              `((page . ,page) (y . ,(* y (alist-get 'height (aref vellumory--pages page))))
                (zoom . ,(or (alist-get 'zoom vellumory--last-position) 1.0))))))))

;;;; What the document does, seen here

(defun vellumory-terminal--follow ()
  "In a document: show its reading position in the terminal."
  (let* ((position vellumory--last-position) (page (alist-get 'page position))
         (y (/ (or (alist-get 'y position) 0) (float (alist-get 'height (aref vellumory--pages page))))))
    (with-current-buffer vellumory-terminal--buffer (vellumory-terminal--show page (max 0 (min 1 y))))))

(defun vellumory-terminal--pages-in-view ()
  "In a document: the pages the terminal's window shows."
  (with-current-buffer vellumory-terminal--buffer
    (let ((window (get-buffer-window nil t)))
      (save-excursion
        (goto-char (window-start window))
        (delete-dups
         (cl-loop repeat (window-body-height window) until (eobp)
                  for page = (get-text-property (point) 'vellumory-page)
                  when page append (vellumory-terminal--beside page)
                  do (forward-line 1)))))))

(defun vellumory-terminal--reveal (page top bottom)
  "In a document: scroll the terminal so that TOP to BOTTOM of PAGE show.
They are in points.  What shows already stays where it is."
  (let ((height (float (alist-get 'height (aref vellumory--pages page)))))
    (with-current-buffer vellumory-terminal--buffer
      (let* ((window (get-buffer-window nil t)) (rows (aref vellumory-terminal--rows page))
             (first (line-number-at-pos (aref vellumory-terminal--starts page)))
             (shown (line-number-at-pos (window-start window))) (lines (window-body-height window)))
        (unless (and (>= (+ first (floor (* rows (/ top height)))) shown)
                     (<= (+ first (ceiling (* rows (/ bottom height)))) (+ shown lines)))
          (vellumory-terminal--show page (max 0 (- (/ top height) (/ (/ lines 3.0) rows)))))))))

(defun vellumory-terminal--call (command)
  "Run COMMAND, one of the document's, in it; its pages here follow."
  (unless (buffer-live-p vellumory-terminal--source) (user-error "The document was closed"))
  (vellumory-terminal--remember)
  (setq this-command command)
  (with-current-buffer vellumory-terminal--source (call-interactively command))
  (when (derived-mode-p 'vellumory-terminal-mode) (vellumory-terminal--refresh)))

(defmacro vellumory-terminal--define (&rest names)
  "Define commands that run the document's own from its pages in a terminal.
NAMES are pairs (NAME COMMAND DOC)."
  `(progn ,@(mapcar (pcase-lambda (`(,name ,command ,doc))
                      `(defun ,name () ,doc (interactive) (vellumory-terminal--call #',command)))
                    names)))

(vellumory-terminal--define
 (vellumory-terminal-search vellumory-search "Find text, as `vellumory-search' does.")
 (vellumory-terminal-search-regexp vellumory-search-regexp "Find matches of a regexp.")
 (vellumory-terminal-search-next vellumory-search-next "Go to the next match.")
 (vellumory-terminal-search-previous vellumory-search-previous "Go to the match before.")
 (vellumory-terminal-search-clear vellumory-search-clear "Remove the marks of a search.")
 (vellumory-terminal-follow-link vellumory-follow-link "Label the links in view and follow one.")
 (vellumory-terminal-history-back vellumory-history-back "Return to where the last jump began.")
 (vellumory-terminal-history-forward vellumory-history-forward "Undo going back.")
 (vellumory-terminal-copy vellumory-copy-selection "Copy the selected text.")
 (vellumory-terminal-highlight vellumory-highlight "Highlight the selected text.")
 (vellumory-terminal-underline vellumory-underline "Underline the selected text.")
 (vellumory-terminal-strike-out vellumory-strike-out "Strike out the selected text.")
 (vellumory-terminal-squiggly vellumory-squiggly "Underline the selected text with a squiggle.")
 (vellumory-terminal-undo vellumory-undo "Undo the last edit.")
 (vellumory-terminal-redo vellumory-redo "Do the edit undone again."))

(defvar vellumory-terminal-annotate-map
  (let ((map (make-sparse-keymap)))
    (keymap-set map "h" #'vellumory-terminal-highlight)
    (keymap-set map "u" #'vellumory-terminal-underline)
    (keymap-set map "s" #'vellumory-terminal-strike-out)
    (keymap-set map "q" #'vellumory-terminal-squiggly)
    map)
  "Keys to mark the selected text, on pages in a terminal.")

(defun vellumory-terminal-escape ()
  "Remove the selection, or else the marks of a search."
  (interactive)
  (vellumory-terminal--call (if (buffer-local-value 'vellumory--selection vellumory-terminal--source)
                                #'vellumory-clear-selection #'vellumory-search-clear)))

(defvar vellumory-terminal-caret-mode-map
  (let ((map (make-sparse-keymap)))
    (map-keymap
     (lambda (event command)
       ;; Keys after a prefix (C-x C-x) are left to Emacs.
       (when (commandp command)
         (define-key map (vector event)
                     (lambda () (interactive) (vellumory-terminal--caret command)))))
     vellumory-caret-mode-map)
    ;; In a terminal the escape key is ESC, which begins other keys.
    map)
  "The caret's keys, on pages in a terminal.")

(define-minor-mode vellumory-terminal-caret-mode
  "Move the document's caret, as `vellumory-caret-mode' does, from a terminal."
  :lighter " Caret" :keymap vellumory-terminal-caret-mode-map)

(defun vellumory-terminal--caret (command)
  "Run the caret's COMMAND; leave its keys when the caret is gone."
  (unwind-protect (vellumory-terminal--call command)
    (let ((on (and (buffer-live-p vellumory-terminal--source)
                   (buffer-local-value 'vellumory-caret-mode vellumory-terminal--source))))
      (unless (eq (and on t) (and vellumory-terminal-caret-mode t)) (vellumory-terminal-caret-mode (if on 1 -1))))))

(defun vellumory-terminal-caret ()
  "Move a caret through the text of the page, to select and copy."
  (interactive)
  (vellumory-terminal--caret #'vellumory-caret-mode))

(defun vellumory-terminal-visual ()
  "Select from the caret at the top of the view, as evil's v does."
  (interactive)
  (vellumory-terminal--caret #'vellumory-visual))

(defun vellumory-terminal--location (posn)
  "(PAGE X Y), in points, of what is under POSN, or nil."
  (when-let* ((window (posn-window posn)) ((windowp window)) ((null (posn-area posn)))
              (at (posn-point posn)) (page (get-text-property at 'vellumory-page)))
    (let* ((column (+ (car (posn-x-y posn)) (window-hscroll window))) (spread (aref vellumory-terminal--spreads page))
           (page (nth (/ column vellumory-terminal--columns) spread)))
      (when page
        (let* ((row (- (line-number-at-pos at) (line-number-at-pos (aref vellumory-terminal--starts page))))
               (size (aref (buffer-local-value 'vellumory--pages vellumory-terminal--source) page)))
          (when (< -1 row (aref vellumory-terminal--rows page))
            (list page
                  (* (alist-get 'width size) (/ (+ 0.5 (% column vellumory-terminal--columns)) vellumory-terminal--columns))
                  (* (alist-get 'height size) (/ (+ 0.5 row) (aref vellumory-terminal--rows page))))))))))

(defun vellumory-terminal-mouse (event)
  "Follow the link under EVENT, or select text by dragging from it."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (when-let* ((start (vellumory-terminal--location (event-start event))))
    (let* ((source vellumory-terminal--source) (last start) (moved nil)
           (select (lambda () (with-current-buffer source (vellumory--select-and-set start last 'chars)))))
      (track-mouse
        ;; Not `read-event', which leaves the terminal's bytes undecoded.
        (cl-loop for next = (read-key nil t)
                 while (mouse-movement-p next)
                 do (when-let* ((here (vellumory-terminal--location (event-start next))) ((not (equal here last))))
                      (setq moved t last here)
                      (funcall select))
                 finally (when-let* (((eq (event-basic-type next) 'mouse-1))
                                     (here (vellumory-terminal--location (event-end next)))
                                     ((not (equal here last))))
                           ;; A terminal may report no movement, only the end.
                           (setq moved t last here))))
      (if moved (funcall select)
        (with-current-buffer source
          (let ((link (apply #'vellumory--link-at start)))
            (cond (link (vellumory--visit-link link))
                  (vellumory-caret-mode (apply #'vellumory-caret--place-at start))
                  (t (vellumory-clear-selection)))))))))

(defun vellumory-terminal--mouse-unit (event unit)
  "Select the UNIT, `words' or `lines', under EVENT."
  (when-let* ((here (vellumory-terminal--location (event-start event))))
    (with-current-buffer vellumory-terminal--source (vellumory--select-and-set here here unit))))
(defun vellumory-terminal-mouse-word (event) "Select the word under EVENT." (interactive "e")
  (vellumory-terminal--mouse-unit event 'words))
(defun vellumory-terminal-mouse-line (event) "Select the line under EVENT." (interactive "e")
  (vellumory-terminal--mouse-unit event 'lines))

(defun vellumory-terminal--cursor (&optional frame)
  "Hide the cursor in windows of FRAME that show pages, and only there.
A text terminal draws one whatever `cursor-type' says."
  (dolist (window (window-list frame 'never))
    (let ((pages (eq (buffer-local-value 'major-mode (window-buffer window)) 'vellumory-terminal-mode)))
      ;; Again and again: `blink-cursor-mode' shows it at every key.
      (when (or pages (window-parameter window 'vellumory-terminal-cursor))
        (set-window-parameter window 'vellumory-terminal-cursor pages)
        (internal-show-cursor window (not pages))))))

(defun vellumory-terminal--after-command ()
  "Ask for what a command brought into view, and remember the place."
  (vellumory-terminal--cursor)
  (vellumory-terminal--refresh)
  (vellumory-terminal--remember))

(defun vellumory-terminal--again ()
  "Lay the pages out again, at the same place."
  (pcase-let ((`(,page . ,y) (vellumory-terminal--here)))
    (vellumory-terminal--layout)
    (vellumory-terminal--show page y)))

(defun vellumory-terminal--resized (window)
  "Lay the pages out again if WINDOW's width changed."
  (let* ((margins (window-margins window))
         (whole (+ (window-body-width window) (or (car margins) 0) (or (cdr margins) 0))))
    (if (eql whole vellumory-terminal--window-width) (vellumory-terminal--refresh)
      (let ((buffer (current-buffer)))
        (run-at-time 0 nil (lambda ()
                             (when (and (buffer-live-p buffer) (get-buffer-window buffer t))
                               (with-current-buffer buffer (vellumory-terminal--again)))))))))

(defun vellumory-terminal--reloaded ()
  "Show the pages of this document anew: its file, or its colours, changed."
  (when (buffer-live-p vellumory-terminal--buffer)
    (with-current-buffer vellumory-terminal--buffer
      (if (get-buffer-window nil t) (vellumory-terminal--again)
        (setq vellumory-terminal--starts nil)))))

;;;; Commands

(defun vellumory-terminal--close ()
  "Take this buffer's images from the terminal, as it is killed."
  (ignore-errors (vellumory-terminal--forget)))

(defun vellumory-terminal (&optional window)
  "Show this document's pages in WINDOW, in a terminal that draws images."
  (let* ((window (or window (selected-window))) (source (current-buffer))
         (position (or vellumory--last-position '((page . 0) (y . 0))))
         (page (alist-get 'page position))
         (y (/ (or (alist-get 'y position) 0) (float (alist-get 'height (aref vellumory--pages page)))))
         (buffer vellumory-terminal--buffer))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer (format "*Pages: %s*" (buffer-name source))))
      (with-current-buffer buffer
        (vellumory-terminal-mode)
        (setq vellumory-terminal--source source))
      (setq vellumory-terminal--buffer buffer)
      (add-hook 'kill-buffer-hook
                (lambda () (when (buffer-live-p buffer) (kill-buffer buffer))) nil t))
    (require 'vellumory-reflow)
    (vellumory-reflow--show-in window buffer)
    (with-current-buffer buffer
      (vellumory-terminal--layout)
      (vellumory-terminal--show page y))))

(defun vellumory-terminal-text ()
  "Read the text of this document instead of its pages."
  (interactive)
  (vellumory-terminal--remember)
  (set-window-margins (selected-window) nil nil)
  (with-current-buffer vellumory-terminal--source (vellumory-reflow (selected-window) t)))

(defun vellumory-terminal-quit ()
  "Leave the document."
  (interactive)
  (let ((window (selected-window)) (pages (current-buffer)) (source vellumory-terminal--source))
    (vellumory-terminal--remember)
    (vellumory-terminal--forget)
    (setq vellumory-terminal--starts nil)
    (set-window-margins window nil nil)
    (when (buffer-live-p source) (vellumory-reflow--show-in window source))
    ;; Up to Emacs 30 the window would go back to the pages, shown last.
    (set-window-prev-buffers window (assq-delete-all pages (window-prev-buffers window)))
    (set-window-next-buffers window (delq pages (window-next-buffers window)))
    (quit-window nil window)))

(defun vellumory-terminal-goto-page (page)
  "Go to one-based PAGE."
  (interactive (list (read-number "Page: " (1+ (car (vellumory-terminal--here))))))
  (unless (<= 1 page (length vellumory-terminal--starts)) (user-error "Page outside document"))
  (vellumory-terminal--show (1- page) 0))

(defun vellumory-terminal-next-page (count)
  "Go to the next page, or the COUNTth; in the book view to the next two."
  (interactive "p")
  (vellumory-terminal--turn count))

(defun vellumory-terminal--turn (count)
  "Go COUNT pages on, or as many times to the pages beside each other."
  (let ((page (car (vellumory-terminal--here))) (step (if (< count 0) -1 1)))
    (dotimes (_ (abs count))
      (let* ((beside (vellumory-terminal--beside page))
             (next (if (> step 0) (1+ (apply #'max beside)) (1- (apply #'min beside)))))
        (when (< -1 next (length vellumory-terminal--starts))
          (setq page (apply #'min (vellumory-terminal--beside next))))))
    (vellumory-terminal--show page 0)))

(defun vellumory-terminal-previous-page (count)
  "Go to the start of this page, or of the previous one, or the COUNTth before."
  (interactive "p")
  (pcase-let ((`(,page . ,y) (vellumory-terminal--here)))
    (ignore page)
    (vellumory-terminal--turn (- (if (> y 0) (1- count) count)))))

(defun vellumory-terminal-first-page () "Go to the first page." (interactive) (vellumory-terminal--show 0 0))
(defun vellumory-terminal-last-page () "Go to the last page." (interactive)
  (vellumory-terminal--show (1- (length vellumory-terminal--starts)) 0))

(defun vellumory-terminal--scroll (lines)
  "Scroll by LINES, down when positive, not beyond the document's ends.
The book view, whose pages are whole in the window, is turned instead."
  (if (and (vellumory-terminal--book-p) (<= vellumory-terminal--zoom 1))
      (vellumory-terminal--turn (if (< lines 0) -1 1))
    (let ((window (selected-window)))
      (goto-char (window-start window))
      (forward-line lines)
      (when (eobp) (forward-line -1))
      (set-window-start window (point)))))

(defun vellumory-terminal-toggle-book-view ()
  "Show two pages side by side, whole, like an open book, or as before again.
The first page is alone, as a cover.  The choice is remembered for the
document, in graphical frames too."
  (interactive)
  (let ((page (car (vellumory-terminal--here))) book)
    (with-current-buffer vellumory-terminal--source
      (if vellumory--book-view (vellumory--leave-book-view) (vellumory--enter-book-view))
      (setq book vellumory--book-view vellumory--view-chosen t)
      (when (vellumory--windows) (vellumory--layout-preserving)))
    (setq vellumory-terminal--zoom 1.0)
    (set-window-hscroll (selected-window) 0)
    (vellumory-terminal--layout)
    (vellumory-terminal--show page 0)
    (vellumory-terminal--remember)
    (with-current-buffer vellumory-terminal--source (vellumory--save-position))
    (message (if book "Book view" "Continuous pages"))))

(defun vellumory-terminal-down (count) "Scroll down COUNT lines." (interactive "p") (vellumory-terminal--scroll count))
(defun vellumory-terminal-up (count) "Scroll up COUNT lines." (interactive "p") (vellumory-terminal--scroll (- count)))
(defun vellumory-terminal-half-down () "Scroll down half a window." (interactive)
  (vellumory-terminal--scroll (/ (window-body-height) 2)))
(defun vellumory-terminal-half-up () "Scroll up half a window." (interactive)
  (vellumory-terminal--scroll (- (/ (window-body-height) 2))))
(defun vellumory-terminal-screen-down () "Scroll down a window, less two lines." (interactive)
  (vellumory-terminal--scroll (- (window-body-height) 2)))
(defun vellumory-terminal-screen-up () "Scroll up a window, less two lines." (interactive)
  (vellumory-terminal--scroll (- 2 (window-body-height))))

(defun vellumory-terminal--set-zoom (zoom)
  "Show pages ZOOM times as wide as the window."
  (setq vellumory-terminal--zoom (max 0.2 (min 4.0 zoom)))
  (vellumory-terminal--again)
  (when (<= vellumory-terminal--zoom 1) (set-window-hscroll (selected-window) 0)))

(defun vellumory-terminal-zoom-in () "Make the pages larger." (interactive)
  (vellumory-terminal--set-zoom (* vellumory-terminal--zoom 1.2)))
(defun vellumory-terminal-zoom-out () "Make the pages smaller." (interactive)
  (vellumory-terminal--set-zoom (/ vellumory-terminal--zoom 1.2)))
(defun vellumory-terminal-fit-width () "Make the pages as wide as the window." (interactive)
  (vellumory-terminal--set-zoom 1.0))

(defun vellumory-terminal-fit-page ()
  "Make the page as high as the window."
  (interactive)
  (let* ((page (car (vellumory-terminal--here))) (rows (aref vellumory-terminal--rows page)))
    (vellumory-terminal--set-zoom (* vellumory-terminal--zoom (/ (float (1- (window-body-height))) rows)))
    (vellumory-terminal--show page 0)))

(defun vellumory-terminal-right () "Show more of the page's right." (interactive) (scroll-left 8))
(defun vellumory-terminal-left () "Show more of the page's left." (interactive) (scroll-right 8))

(defun vellumory-terminal-cycle-theme ()
  "Show the pages in the next of the page colours."
  (interactive)
  (with-current-buffer vellumory-terminal--source (vellumory-cycle-theme))
  (vellumory-terminal--again))

(defun vellumory-terminal-outline ()
  "Go to an entry of the contents, chosen in the minibuffer."
  (interactive)
  (let ((entries (buffer-local-value 'vellumory--outline vellumory-terminal--source)) (index -1))
    (when (seq-empty-p entries) (user-error "This document has no contents"))
    (let* ((choices (mapcar (lambda (entry)
                              (cons (with-current-buffer vellumory-terminal--source
                                      (vellumory--outline-description entry (cl-incf index)))
                                    entry))
                            entries))
           (entry (cdr (assoc (vellumory--choose "Contents: " choices) choices)))
           (page (alist-get 'page entry)))
      (unless page (user-error "This entry has no supported destination"))
      (vellumory-terminal--show
       page (/ (or (alist-get 'y entry) 0)
               (float (alist-get 'height (aref (buffer-local-value 'vellumory--pages vellumory-terminal--source) page))))))))

(defun vellumory-terminal--header ()
  "The header line: the page, the document and the most needed keys."
  (if (not (and vellumory-terminal--starts (buffer-live-p vellumory-terminal--source))) ""
    (let ((page (car (vellumory-terminal--here))))
      ;; A mode line reads % as its own: each is doubled.
      (concat " " (format "Page %s of %d   %d%%%%"
                          (string-replace "%" "%%" (with-current-buffer vellumory-terminal--source
                                                       (vellumory--page-description page)))
                          (length vellumory-terminal--starts) (round (* 100 vellumory-terminal--zoom)))
              "  · " (string-replace "%" "%%" (buffer-name vellumory-terminal--source))
              (with-current-buffer vellumory-terminal--source (vellumory-caret--indicator))
              (propertize (substitute-command-keys
                           "   \\<vellumory-terminal-mode-map>\\[vellumory-terminal-text] text  \\[vellumory-terminal-quit] quit")
                          'face 'shadow)))))

(defvar vellumory-terminal-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (pcase-dolist (`(,key . ,command)
                   '(("q" . vellumory-terminal-quit) ("C-c C-r" . vellumory-terminal-text)
                     ("t" . vellumory-terminal-text)
                     ("j" . vellumory-terminal-down) ("k" . vellumory-terminal-up)
                     ("<down>" . vellumory-terminal-down) ("<up>" . vellumory-terminal-up)
                     ("C-n" . vellumory-terminal-down) ("C-p" . vellumory-terminal-up)
                     ("d" . vellumory-terminal-half-down) ("u" . vellumory-terminal-half-up)
                     ("SPC" . vellumory-terminal-screen-down) ("DEL" . vellumory-terminal-screen-up)
                     ("C-v" . vellumory-terminal-screen-down) ("M-v" . vellumory-terminal-screen-up)
                     ("<next>" . vellumory-terminal-screen-down) ("<prior>" . vellumory-terminal-screen-up)
                     ("n" . vellumory-terminal-next-page) ("p" . vellumory-terminal-previous-page)
                     ("g" . vellumory-terminal-goto-page) ("M-g g" . vellumory-terminal-goto-page)
                     ("<" . vellumory-terminal-first-page) (">" . vellumory-terminal-last-page)
                     ("l" . vellumory-terminal-right) ("h" . vellumory-terminal-left)
                     ("<right>" . vellumory-terminal-right) ("<left>" . vellumory-terminal-left)
                     ("+" . vellumory-terminal-zoom-in) ("=" . vellumory-terminal-zoom-in)
                     ("-" . vellumory-terminal-zoom-out) ("0" . vellumory-terminal-fit-width)
                     ("P" . vellumory-terminal-fit-page) ("b" . vellumory-terminal-toggle-book-view)
                     ("C" . vellumory-terminal-cycle-theme) ("o" . vellumory-terminal-outline)
                     ("/" . vellumory-terminal-search) ("C-s" . vellumory-terminal-search)
                     ("C-M-s" . vellumory-terminal-search-regexp)
                     ("M-n" . vellumory-terminal-search-next) ("M-p" . vellumory-terminal-search-previous)
                     ("M-s c" . vellumory-terminal-search-clear) ("C-g" . vellumory-terminal-escape)
                     ("f" . vellumory-terminal-follow-link)
                     ("B" . vellumory-terminal-history-back) ("N" . vellumory-terminal-history-forward)
                     ("v" . vellumory-terminal-caret) ("M-w" . vellumory-terminal-copy)
                     ("<remap> <undo>" . vellumory-terminal-undo)
                     ("<remap> <undo-only>" . vellumory-terminal-undo)
                     ("<remap> <undo-redo>" . vellumory-terminal-redo)
                     ("<down-mouse-1>" . vellumory-terminal-mouse) ("<mouse-1>" . ignore)
                     ("<drag-mouse-1>" . ignore) ("<double-down-mouse-1>" . ignore)
                     ("<triple-down-mouse-1>" . ignore)
                     ("<double-mouse-1>" . vellumory-terminal-mouse-word)
                     ("<triple-mouse-1>" . vellumory-terminal-mouse-line)))
      (keymap-set map key command))
    (keymap-set map "a" vellumory-terminal-annotate-map)
    map)
  "Keys of pages in a text terminal.")

(define-derived-mode vellumory-terminal-mode special-mode "Vellumory-Pages"
  "A document's pages in a text terminal, from `vellumory-terminal'.
\\{vellumory-terminal-mode-map}"
  (buffer-disable-undo)
  (setq-local truncate-lines t
              cursor-type nil
              auto-hscroll-mode nil
              scroll-margin 0
              scroll-conservatively 101
              bidi-display-reordering nil
              ;; Another background or colour in a cell would be another image.
              hl-line-range-function #'ignore
              global-hl-line-mode nil
              show-trailing-whitespace nil
              display-line-numbers nil
              header-line-format '(:eval (vellumory-terminal--header))
              revert-buffer-function (lambda (&rest _) (vellumory-terminal--again)))
  ;; Where a page goes on past the window's edge no sign says so.
  (setq buffer-display-table (make-display-table))
  (set-display-table-slot buffer-display-table 'truncation ?\s)
  (when (bound-and-true-p hl-line-mode) (hl-line-mode -1))
  ;; Not only in this buffer: a window that shows another one gets it back.
  (add-hook 'window-buffer-change-functions #'vellumory-terminal--cursor)
  (add-hook 'post-command-hook #'vellumory-terminal--after-command nil t)
  (add-hook 'window-size-change-functions #'vellumory-terminal--resized nil t)
  (add-hook 'kill-buffer-hook #'vellumory-terminal--close nil t))

(provide 'vellumory-terminal)
;;; vellumory-terminal.el ends here
