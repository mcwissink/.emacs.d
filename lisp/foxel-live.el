;;; foxel-live.el --- The page as it is, drawn with text -*- lexical-binding: t; -*-

;;; Commentary:

;; The usual view of foxel.el reduces a page to a document.  Applications
;; such as chats are no documents, so this view leaves the page as it is: the
;; browser lays it out for a grid of characters the size of the window,
;; foxel-live.js reads that grid many times a second, and this file draws it.
;; Text is text, in the colours of the page; pictures are cut out of a
;; screenshot.  Keys and clicks are real ones, sent to the browser.
;;
;; `foxel-live-mode' turns it on in a foxel buffer.  `foxel-typing-mode',
;; which is evil's insert state, sends what is typed to the page.

;;; Code:

(require 'foxel)
(require 'face-remap)

(declare-function evil-insert-state "evil-states")
(declare-function evil-normal-state "evil-states")
(declare-function evil-define-minor-mode-key "evil-core")
(declare-function evil-get-minor-mode-keymap "evil-core")
(defvar evil-local-mode)
(defvar evil-state)
(defvar foxel-live-mode)
(defvar foxel-typing-mode)

(defcustom foxel-live-cell-width 8
  "How many pixels of the page one character stands for, across.
Less makes the page wider than the window has room for otherwise, so that
more of it fits; `foxel-live-zoom-out' changes it in one buffer."
  :type 'number :group 'foxel)

(defcustom foxel-live-pictures t
  "Whether to show pictures, on graphical frames."
  :type 'boolean :group 'foxel)

(defconst foxel-live--script-file (expand-file-name "foxel-live.js" (file-name-directory foxel--script-file)))
(defvar foxel-live--script nil "Cons of modification time and foxel-live.js as JSON.")

(defvar-local foxel-live--timer nil)
(defvar-local foxel-live--asked nil "When the frame now awaited was asked for, or nil.")
(defvar-local foxel-live--errors 0 "How many frames in a row have failed.")
(defvar-local foxel-live--active 0 "When something last happened.")
(defvar-local foxel-live--seq 0 "Number of the frame on show.")
(defvar-local foxel-live--geometry nil "Plist :cols :rows :cw :ch :width :height of the grid.")
(defvar-local foxel-live--sized nil "Size last asked of the browser window.")
(defvar-local foxel-live--rows nil "Vector of the rows on show.")
(defvar-local foxel-live--caret nil "(ROW . COLUMN) of the caret in the page, or nil.")
(defvar-local foxel-live--editing nil "Non-nil if the page has a focused field.")
(defvar-local foxel-live--cell nil "Width in pixels of the page of one cell here.")
(defvar-local foxel-live--image nil "Image of the page that pictures are cut out of.")
(defvar-local foxel-live--shown nil "Which pictures the image shows, as a number.")
(defvar-local foxel-live--shot 0 "When the image was taken.")
(defvar-local foxel-live--shooting nil)
(defvar-local foxel-live--settling 0 "Screenshots still due, for pictures that fade in.")
(defvar-local foxel-live--input nil "Input not yet sent, newest first.")
(defvar-local foxel-live--sending nil)
(defvar-local foxel-live--expect nil "What is being waited for, as (WHAT DOC URL SINCE).")
(defvar-local foxel-live--remap nil)
(defvar-local foxel-live--saved nil "Local settings to restore.")
(defvar-local foxel-live--typing-asked nil "When to type into the field that a click focuses.")

;;;; Talking to the page

(defun foxel-live--run (op arg callback)
  "Run operation OP of foxel-live.js with plist ARG in this buffer's tab."
  (let ((time (file-attribute-modification-time (file-attributes foxel-live--script-file))))
    (unless (equal time (car foxel-live--script))
      (setq foxel-live--script
            (cons time (with-temp-buffer
                         (insert-file-contents foxel-live--script-file)
                         (foxel--json (buffer-string)))))))
  (foxel--request foxel--tab "POST" "/execute/sync"
                  (concat "{\"script\":" (cdr foxel-live--script) ",\"args\":"
                          (foxel--json (vector op (or arg (make-hash-table)))) "}")
                  callback))

(defun foxel-live--window ()
  "The window to draw for."
  (if (eq (window-buffer) (current-buffer)) (selected-window) (get-buffer-window nil 'visible)))

(defun foxel-live--measure (window)
  "Work out the grid for WINDOW."
  (let* ((graphic (display-graphic-p (window-frame window)))
         (width (if graphic (window-font-width window) 1))
         (height (if graphic (window-default-line-height window) 1))
         (cols (max 20 (1- (/ (window-body-width window graphic) width))))
         (rows (max 4 (/ (window-body-height window graphic) height)))
         ;; Firefox makes no window narrower than 500 pixels.
         (cw (max (or foxel-live--cell foxel-live-cell-width) (/ 500.0 cols)))
         ;; Cells keep their proportions, or pictures would lose theirs.
         (ch (* cw (if graphic (/ (float height) width) 2.1))))
    (list :cols cols :rows rows :cw cw :ch ch :width width :height height :graphic graphic)))

(defun foxel-live--fit (size)
  "Give the browser window the size of the grid, if SIZE is another.
SIZE is the page's width and height and what the window has around it."
  (let* ((g foxel-live--geometry)
         (width (ceiling (* (plist-get g :cols) (plist-get g :cw))))
         (height (max 300 (ceiling (* (plist-get g :rows) (plist-get g :ch))))))
    (unless (or (and (= width (nth 0 size)) (= height (nth 1 size)))
                ;; Asked before, and this is what came of it.
                (equal foxel-live--sized (list width height (nth 0 size) (nth 1 size))))
      (setq foxel-live--sized (list width height (nth 0 size) (nth 1 size)))
      (foxel--request foxel--tab "POST" "/window/rect"
                      (foxel--json (list :width (+ width (nth 2 size)) :height (+ height (nth 3 size))))
                      (lambda (&rest _) (foxel-live--soon))))))

;;;; The loop

(defun foxel-live--soon (&optional delay)
  "Look at the page after DELAY seconds, by default at once."
  (when foxel-live-mode
    (when foxel-live--timer (cancel-timer foxel-live--timer))
    (let ((buffer (current-buffer)))
      (setq foxel-live--timer
            (run-at-time (or delay 0) nil
                         (lambda ()
                           (when (buffer-live-p buffer)
                             (with-current-buffer buffer
                               (setq foxel-live--timer nil)
                               (when foxel-live-mode (foxel-live--look))))))))))

(defun foxel-live--stir ()
  "Note that something happens here, so look often for a while."
  (setq foxel-live--active (float-time))
  (foxel-live--soon))

(defun foxel-live--pause ()
  "How long to wait before looking again."
  (let ((since (- (float-time) foxel-live--active))
        (idle (if-let* ((idle (current-idle-time))) (float-time idle) 0)))
    (cond ((or foxel-live--expect (< since 1.5)) 0.03)
          ((< since 8) 0.12)
          ((> idle 300) 3)
          ((and (< since 60) (eq (window-buffer) (current-buffer))) 0.3)
          (t 0.6))))

(defun foxel-live--look ()
  "Ask for the next frame."
  (let ((window (foxel-live--window)))
    (cond
     ((and foxel-live--asked (< (- (float-time) foxel-live--asked) 50)))
     ((not window) (foxel-live--soon 0.5))
     ((not (and foxel--tab (foxel--live-p))))  ; nothing to look at until something is loaded
     (t
      (setq foxel-live--geometry (foxel-live--measure window)
            foxel-live--asked (float-time))
      (let ((g foxel-live--geometry))
        (foxel-live--run
         "frame" (list :cols (plist-get g :cols) :rows (plist-get g :rows)
                       :cw (plist-get g :cw) :ch (plist-get g :ch) :seen foxel-live--seq
                       :graphics (if (and foxel-live-pictures (plist-get g :graphic)) t :false))
         (lambda (value err)
           (setq foxel-live--asked nil)
           (when foxel-live-mode
             (cond
              ((equal (plist-get err :error) "engine"))
              ((or err (null value))    ; one document is replacing another
               (foxel-live--waited nil)
               (when (= (cl-incf foxel-live--errors) 10)
                 (setq foxel--message (or (plist-get err :message) "The page does not respond"))
                 (force-mode-line-update))
               (foxel-live--soon (if (< foxel-live--errors 20) 0.15 2)))
              (t (when (>= foxel-live--errors 10) (setq foxel--message nil))
                 (setq foxel-live--errors 0)
                 (foxel-live--arrived (foxel--parse value) g)
                 ;; The page may have been drawn while input was arriving.
                 (unless foxel-live--timer (foxel-live--soon (foxel-live--pause)))))))))))))

(defun foxel-live--arrived (state g)
  "Show STATE, which foxel-live.js reported for the grid G."
  (let ((frame (plist-get state :frame)) (url (plist-get state :url)) (title (plist-get state :title))
        (fresh (not (equal (plist-get state :doc) foxel--doc))))
    (setq foxel--doc (plist-get state :doc)
          foxel-live--editing (eql 1 (plist-get state :editing)))
    (unless (and (equal url foxel--url) (equal title (plist-get foxel--page :title)))
      (let ((elsewhere (not (equal url foxel--url))))
        (setq foxel--url url
              ;; Only the title is known; the document view fetches the rest.
              foxel--page (list :title (if (string-empty-p (or title "")) (foxel--host url) title))
              foxel--raw nil)
        (foxel--rename)
        (if (or elsewhere (null foxel--visited)) (foxel-live--visit)
          (setf (car (car foxel--visited)) (plist-get foxel--page :title))))
      (force-mode-line-update))
    (foxel-live--fit (plist-get state :size))
    (when frame
      (setq foxel-live--active (max foxel-live--active (- (float-time) 1))
            foxel-live--seq (plist-get state :seq)
            foxel-live--caret (when-let* ((c (plist-get frame :caret))) (cons (car c) (cadr c))))
      (foxel-live--draw frame g fresh))
    (foxel-live--waited state)
    (foxel-live--shoot-maybe state)
    (when foxel-live--typing-asked
      (cond (foxel-live--editing (setq foxel-live--typing-asked nil)
                                 (when (eq (window-buffer) (current-buffer)) (foxel-live-type)))
            ((> (float-time) foxel-live--typing-asked) (setq foxel-live--typing-asked nil))))))

(defun foxel-live--visit ()
  (setq foxel--visited
        (seq-take (cons (cons (plist-get foxel--page :title) foxel--url)
                        (cl-delete foxel--url foxel--visited :key #'cdr :test #'equal))
                  500)))

(defun foxel-live--await (what old)
  "Show that WHAT is awaited: `document', `page', `travel' or `change'.
OLD identifies the document before that.
This is what `foxel--watch' does in this view."
  (setq foxel--message nil
        foxel-live--expect (list what old foxel--url (float-time)))
  (foxel--busy (cond ((eq what 'change) "Working")
                     (foxel--target (foxel--awaiting foxel--target))
                     (t (foxel--awaiting foxel--url))))
  (foxel-live--stir))

(defun foxel-live--waited (state)
  "Take the loading indicator down if STATE is what was awaited."
  (pcase foxel-live--expect
    (`(,what ,doc ,url ,since)
     (let* ((elapsed (- (float-time) since))
            (new (and state (not (equal (plist-get state :doc) doc))))
            (moved (and state (not (equal (plist-get state :url) url))))
            (complete (equal (plist-get state :ready) "complete")))
       (when (or new moved) (foxel--busy "Loading"))
       (when (pcase what
               ('change (and state (> elapsed 0.3) (or complete (> elapsed 10))))
               ('document (or (and new complete) (> elapsed 40)))
               (_ (or (and (or new moved) complete) (> elapsed (if (eq what 'travel) 4 15)))))
         (setq foxel-live--expect nil)
         (foxel--loaded)
         (when (eq what 'travel) (unless (or new moved) (setq foxel--message "No further history")))
         (foxel--adopt-popups))))))

;;;; Drawing

(defun foxel-live--faces (styles)
  "Turn STYLES into a vector of faces."
  (vconcat
   (mapcar (pcase-lambda (`(,fg ,bg ,flags ,under ,over))
             (append (list :background bg)
                     (when fg (list :foreground fg))
                     (unless (zerop (logand flags 1)) '(:weight bold))
                     (unless (zerop (logand flags 2)) '(:slant italic))
                     (unless (zerop (logand flags 4)) '(:strike-through t))
                     (cond (under (list :underline under))
                           ((/= 0 (logand flags 8)) '(:underline t)))
                     (when over (list :overline over))))
           styles)))

(defvar foxel-live--fonts (cons nil nil)
  "Cons of the default font and a table of the characters it has or lacks.")

(defun foxel-live--foreign (string)
  "Make those characters of STRING smaller that come from another font.
Such a font may be taller and would push the rows apart.  Return non-nil
if there are any."
  (when (string-match-p "[^[:ascii:]]" string)
    (let ((name (face-font 'default)) found)
      (unless (equal name (car foxel-live--fonts))
        (setq foxel-live--fonts (cons name (cons (ignore-errors (font-at 0 nil "a"))
                                                 (make-hash-table)))))
      (dotimes (i (length string))
        (let ((char (aref string i)) (font (cadr foxel-live--fonts)) (known (cddr foxel-live--fonts)))
          (when (> char 127)
            (when (eq 'unknown (gethash char known 'unknown))
              (puthash char (and font (font-has-char-p font char)) known))
            (unless (gethash char known)
              (setq found t)
              (if (eq char ?│) (aset string i ?\s)
                (put-text-property i (1+ i) 'face (append '(:height 0.75) (get-text-property i 'face string)) string))))))
      found)))

(defun foxel-live--slice (columns x y g)
  "Display property for COLUMNS cells of grid G showing the page at X, Y."
  (let ((scale (/ (plist-get g :width) (float (plist-get g :cw)))))
    (list (list 'slice (round (* scale x)) (round (* scale y))
                (* columns (plist-get g :width)) (plist-get g :height))
          foxel-live--image)))

(defun foxel-live--row (runs faces items g)
  "Draw RUNS, which are one row of the grid G, as a string."
  (let ((column 0) (shifted nil) (parts nil))
    (pcase-dolist (`(,text ,style ,item ,x ,y) runs)
      (let ((string (if (stringp text) (foxel--sanitize text) (make-string text ?\s))))
        (if (integerp text)
            (progn
              (put-text-property 0 text 'foxel-picture (list column text x y) string)
              (if foxel-live--image
                  (put-text-property 0 text 'display (foxel-live--slice text x y g) string)
                (put-text-property 0 text 'face (list :background (foxel-live--ground)) string)))
          (put-text-property 0 (length string) 'face (aref faces style) string)
          ;; Fonts disagree about the width of what is not Latin; the next
          ;; space puts the rest of the row back in its place.
          (when-let* ((space (and shifted (string-search " " string))))
            (put-text-property space (1+ space) 'display
                               `(space :align-to ,(+ column space 1)) string)
            (setq shifted nil))
          (when (and (plist-get g :graphic) (foxel-live--foreign string)) (setq shifted t)))
        (unless (zerop item)
          (add-text-properties 0 (length string) (aref items (1- item)) string))
        (cl-incf column (if (integerp text) text (string-width string)))
        (push string parts)))
    (apply #'concat (nreverse parts))))

(defvar-local foxel-live--ground nil "Background colour of the page.")
(defun foxel-live--ground () (or foxel-live--ground "#808080"))

(defun foxel-live--items (items)
  "Turn ITEMS into a vector of text properties."
  (vconcat
   (mapcar (lambda (item)
             (let ((label (foxel--sanitize (or (plist-get item :label) ""))) (href (plist-get item :href)))
               (list 'foxel-item (list :type (intern (plist-get item :type)) :live (plist-get item :id)
                                       :href href :label label)
                     'mouse-face 'highlight 'pointer 'hand
                     'help-echo (if (or (null href) (string-empty-p label)) (or href label)
                                  (concat label "\n" href)))))
           items)))

(defun foxel-live--draw (frame g &optional all)
  "Draw FRAME on the grid G: the rows that changed, or ALL of them."
  (let* ((faces (foxel-live--faces (plist-get frame :styles)))
         (items (foxel-live--items (plist-get frame :items)))
         (count (length (plist-get frame :rows)))
         (old (and (not all) (= count (length foxel-live--rows)) foxel-live--rows))
         (new (make-vector count nil))
         (inhibit-read-only t)
         (typing (and foxel-typing-mode foxel-live--caret))
         ;; Rows are replaced as wholes, so points are kept as places.
         (points (mapcar (lambda (w) (cons w (foxel-live--place (and w (window-point w)))))
                         (cons nil (get-buffer-window-list nil nil t)))))
    (setq foxel-live--ground (plist-get frame :ground))
    (foxel-live--backdrop)
    (with-silent-modifications
      (unless old (erase-buffer) (insert (make-string (1- count) ?\n)))
      (goto-char (point-min))
      (cl-loop for runs in (plist-get frame :rows) for i from 0 do
               (let ((string (foxel-live--row runs faces items g)))
                 (aset new i string)
                 (unless (and old (equal-including-properties string (aref old i)))
                   (delete-region (point) (pos-eol))
                   (insert string))
                 (forward-line 1))))
    (setq foxel-live--rows new)
    (pcase-dolist (`(,window . ,place) points)
      (let ((place (if (and typing (or (null window) (eq window (selected-window)))) foxel-live--caret place)))
        (foxel-live--goto place)
        (when window
          (set-window-point window (point))
          (set-window-start window (point-min) t)
          (set-window-hscroll window 0))))
    (when (eq (window-buffer) (current-buffer)) (goto-char (window-point)))))

(defun foxel-live--place (&optional position)
  "The cell at POSITION, by default point, as (ROW . COLUMN)."
  (save-excursion
    (when position (goto-char position))
    (cons (1- (line-number-at-pos)) (string-width (buffer-substring-no-properties (pos-bol) (point))))))

(defun foxel-live--goto (place)
  "Move point to PLACE, a (ROW . COLUMN)."
  (goto-char (point-min))
  (forward-line (max 0 (car place)))
  (let ((end (pos-eol)) (width 0))
    (while (and (< width (cdr place)) (< (point) end))
      (cl-incf width (max 0 (char-width (char-after))))
      (forward-char 1))))

(defun foxel-live--backdrop ()
  "Make the rest of the window look like the page's background."
  (unless (equal foxel-live--ground (cdr foxel-live--remap))
    (when (car foxel-live--remap) (face-remap-remove-relative (car foxel-live--remap)))
    (setq foxel-live--remap
          (cons (face-remap-add-relative 'default :background foxel-live--ground
                                         :foreground (if (color-dark-p (color-name-to-rgb foxel-live--ground))
                                                         "#ffffff" "#000000"))
                foxel-live--ground))))

;;;; Pictures

(defun foxel-live--shoot-maybe (state)
  "Take a new screenshot if the pictures described by STATE call for one."
  (let ((shows (plist-get state :pictures)) (age (- (float-time) foxel-live--shot)))
    (cond
     ((or (null shows) foxel-live--shooting))
     ((not (equal shows foxel-live--shown))
      (setq foxel-live--settling 2)
      (foxel-live--shoot shows))
     ;; Moving pictures cost more, so they get a slower beat when unwatched.
     ((and (eql 1 (plist-get state :moving))
           (> age (if (eq (window-buffer) (current-buffer)) 0.25 1)))
      (foxel-live--shoot shows))
     ((and (> foxel-live--settling 0) (> age 0.5))
      (cl-decf foxel-live--settling)
      (foxel-live--shoot shows))
     ((and (> age 5) (< (- (float-time) foxel-live--active) 6))
      (foxel-live--shoot shows)))))

(defun foxel-live--shoot (shows)
  "Take a screenshot, in which the pictures numbered SHOWS appear."
  (setq foxel-live--shooting t)
  (let ((g foxel-live--geometry))
    (foxel--request
     foxel--tab "GET" "/screenshot" nil
     (lambda (value err)
       (setq foxel-live--shooting nil foxel-live--shot (float-time))
       (when (and value (not err) foxel-live-mode)
         (setq foxel-live--shown shows)
         (foxel-live--expose (base64-decode-string value) g))))))

(defun foxel-live--expose (data g)
  "Show the PNG image DATA in all the pictures of the grid G."
  (cl-flet ((int (at) (cl-loop with n = 0 for i from at below (+ at 4)
                               do (setq n (+ (* 256 n) (aref data i))) finally return n)))
    (let ((scale (/ (plist-get g :width) (float (plist-get g :cw)))) (old foxel-live--image))
      (unless (and old (equal data (plist-get (cdr old) :data)))
        (setq foxel-live--image
              (list 'image :type 'png :data data :ascent (foxel-live--ascent)
                    :width (round (* scale (int 16))) :height (round (* scale (int 20)))
                    :transform-smoothing t))
        (with-silent-modifications
          (let ((inhibit-read-only t) (position (point-min)))
            (while (setq position (text-property-not-all position (point-max) 'foxel-picture nil))
              (let* ((end (next-single-property-change position 'foxel-picture nil (point-max)))
                     (place (get-text-property position 'foxel-picture)))
                (remove-text-properties position end '(face nil))
                (put-text-property position end 'display
                                   (apply #'foxel-live--slice (append (cdr place) (list g))))
                (setq position end)))))
        ;; What is on show differs from the strings it was made of.
        (when foxel-live--rows
          (save-excursion
            (goto-char (point-min))
            (dotimes (i (length foxel-live--rows))
              (aset foxel-live--rows i (buffer-substring (pos-bol) (pos-eol)))
              (forward-line 1))))
        (when old (image-flush old t))))))

(defun foxel-live--ascent ()
  "Which part of a line is above its baseline, in percent."
  (let ((info (ignore-errors (font-info (face-font 'default)))))
    (if (not info) 80
      (let ((ascent (aref info 8)) (descent (aref info 9)))
        (round (* 100.0 ascent) (max 1 (+ ascent descent)))))))

;;;; Input

;; While one input is on its way to the browser others may arrive; they are
;; sent together, in order.

(defun foxel-live--send (input)
  "Send INPUT to the page: (keys ACTION...), (wheel X Y DX DY),
(click X Y BUTTON COUNT) or (text STRING)."
  (foxel--needs-page)
  (let ((last (car foxel-live--input)))
    (cond ((and (eq (car input) 'keys) (eq (car last) 'keys))
           (setf (cdr last) (append (cdr last) (cdr input))))
          ((and (eq (car input) 'wheel) (eq (car last) 'wheel))
           (cl-incf (nth 3 last) (nth 3 input))
           (cl-incf (nth 4 last) (nth 4 input)))
          (t (push (copy-sequence input) foxel-live--input))))
  (foxel-live--flush)
  (setq foxel-live--active (float-time)))

(defun foxel-live--flush ()
  "Send the oldest input that waits, unless one is on its way."
  (when (and foxel-live--input (not foxel-live--sending))
    (let ((input (car (last foxel-live--input)))
          (done (lambda (_ err)
                  (setq foxel-live--sending nil)
                  (when err (setq foxel--message (plist-get err :message)))
                  (when (equal (plist-get err :error) "engine") (setq foxel-live--input nil))
                  (if foxel-live--input (foxel-live--flush))
                  (foxel-live--stir))))
      (setq foxel-live--input (nbutlast foxel-live--input)
            foxel-live--sending t)
      (if (eq (car input) 'text)
          (foxel-live--run "insert" (list :text (cadr input)) done)
        (foxel--request
         foxel--tab "POST" "/actions"
         (foxel--json
          (list :actions
                (vector
                 (pcase input
                   (`(keys . ,actions) (list :type "key" :id "keys" :actions (vconcat actions)))
                   (`(wheel ,x ,y ,dx ,dy)
                    (list :type "wheel" :id "wheel"
                          :actions (vector (list :type "scroll" :duration 0 :x x :y y :deltaX dx :deltaY dy))))
                   (`(click ,x ,y ,button ,count)
                    (list :type "pointer" :id "mouse" :parameters '(:pointerType "mouse")
                          :actions
                          (vconcat (list (list :type "pointerMove" :duration 0 :x x :y y))
                                   (mapcan (lambda (_) (list (list :type "pointerDown" :button button)
                                                             (list :type "pointerUp" :button button)))
                                           (number-sequence 1 count)))))))))
         done)))))

(defun foxel-live--pixel (place)
  "The middle of the cell PLACE, as (X Y) in the page."
  (let ((g (or foxel-live--geometry (user-error "Nothing drawn yet"))))
    (list (min (floor (* (+ 0.5 (cdr place)) (plist-get g :cw))) (1- (floor (* (plist-get g :cols) (plist-get g :cw)))))
          (floor (* (+ 0.5 (car place)) (plist-get g :ch))))))

(defun foxel-live--event-place (event)
  "The cell that EVENT, a mouse event, points at."
  (let* ((posn (event-start event)) (g foxel-live--geometry) (at (posn-x-y posn))
         (row (if (posn-point posn) (1- (line-number-at-pos (posn-point posn)))
                (/ (cdr at) (plist-get g :height)))))
    (cons (max 0 (min row (1- (plist-get g :rows))))
          (max 0 (min (/ (car at) (plist-get g :width)) (1- (plist-get g :cols)))))))

(defun foxel-live--click (place &optional button count)
  "Click BUTTON, COUNT times, in the cell PLACE."
  (setq foxel--target nil)
  (apply #'foxel-live--send (list `(click ,@(foxel-live--pixel place) ,(or button 0) ,(or count 1))))
  (foxel-live--await 'change foxel--doc)
  ;; A field that this puts the caret in is there to be typed in.
  (when (eq 0 (or button 0)) (setq foxel-live--typing-asked (+ (float-time) 1))))

(defun foxel-live--point-place ()
  "The cell to act on for point: in a picture, its middle."
  (let ((place (foxel-live--place)) (picture (get-text-property (point) 'foxel-picture)))
    (if picture (cons (car place) (+ (car picture) (/ (cadr picture) 2))) place)))

(defun foxel-live-click (&optional new)
  "Click what is at point.  With NEW, open the link there in a new buffer."
  (interactive "P")
  (let ((href (plist-get (foxel--item) :href)))
    (if (and new href (string-match-p "\\`https?:" href)) (foxel href t)
      (foxel-live--click (foxel-live--point-place)))))

(defun foxel-live-click-new ()
  "Open the link at point in a new buffer."
  (interactive)
  (unless (plist-get (foxel--item) :href) (user-error "No link here"))
  (foxel-live-click t))

(defun foxel-live--open (picture)
  "Do `foxel-open' for the cell at point; PICTURE is as there."
  (let* ((place (foxel-live--point-place)) (pixel (foxel-live--pixel place))
         (href (plist-get (foxel--item) :href)) (page foxel--url))
    (if (and href (not picture) (not (get-text-property (point) 'foxel-picture)))
        (foxel--open href)
      (foxel-live--run
       "media" (list :x (car pixel) :y (cadr pixel))
       (lambda (json _)
         (let ((found (and (stringp json) (foxel--parse json))))
           (condition-case err
               (foxel--open-best (plist-get found :link) (plist-get found :src)
                                 (intern (or (plist-get found :kind) "image")) picture page)
             (user-error (message "%s" (error-message-string err))))))))))

(defun foxel-live-menu ()
  "Click what is at point with the right button."
  (interactive)
  (foxel-live--click (foxel-live--point-place) 2))

(defun foxel-live-mouse (event)
  "Click in the page where EVENT is."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (when foxel-live--geometry
    (let ((place (foxel-live--event-place event)))
      (foxel-live--goto place)
      ;; Emacs reports a double click after the first of the two.
      (foxel-live--click place (if (eq (event-basic-type event) 'mouse-3) 2 0)))))

(defun foxel-live-wheel (event)
  "Turn the wheel over the page as in EVENT."
  (interactive "e")
  (with-current-buffer (window-buffer (posn-window (event-start event)))
    (when (and foxel-live-mode foxel-live--geometry)
      (let ((step (if-let* ((pixels (cdr-safe (nth 4 event))) ((/= 0 pixels))) (abs (round pixels))
                    (* 60 (event-line-count event)))) (at (foxel-live--pixel (foxel-live--event-place event))))
        (foxel-live--send
         (pcase (event-basic-type event)
           ((or 'wheel-up 'mouse-4) `(wheel ,@at 0 ,(- step)))
           ((or 'wheel-down 'mouse-5) `(wheel ,@at 0 ,step))
           ('wheel-left `(wheel ,@at ,(- step) 0))
           (_ `(wheel ,@at ,step 0))))))))

(defun foxel-live--scroll (rows &optional to)
  "Scroll what is at point by ROWS, or TO its \"start\" or \"end\"."
  (foxel--needs-page)
  (pcase-let ((`(,x ,y) (foxel-live--pixel (foxel-live--place))))
    (foxel-live--run "scroll" (append (list :x x :y y :dy (round (* rows (plist-get foxel-live--geometry :ch))))
                                      (when to (list :to to)))
                     #'ignore)
    (foxel-live--stir)))

(defun foxel-live--height () (plist-get foxel-live--geometry :rows))
(defun foxel-live-scroll-down (&optional n)
  "Scroll what is at point down by N rows, by default half the window."
  (interactive "P")
  (foxel-live--scroll (if n (prefix-numeric-value n) (/ (foxel-live--height) 2))))
(defun foxel-live-scroll-up (&optional n)
  "Scroll what is at point up by N rows, by default half the window."
  (interactive "P")
  (foxel-live--scroll (- (if n (prefix-numeric-value n) (/ (foxel-live--height) 2)))))
(defun foxel-live-page-down () "Scroll down by a window." (interactive) (foxel-live--scroll (- (foxel-live--height) 3)))
(defun foxel-live-page-up () "Scroll up by a window." (interactive) (foxel-live--scroll (- 3 (foxel-live--height))))
(defun foxel-live-line-down () "Scroll down a little." (interactive) (foxel-live--scroll 3))
(defun foxel-live-line-up () "Scroll up a little." (interactive) (foxel-live--scroll -3))
(defun foxel-live-start () "Scroll to the start." (interactive) (foxel-live--scroll 0 "start"))
(defun foxel-live-end () "Scroll to the end." (interactive) (foxel-live--scroll 0 "end"))

(defun foxel-live-down (n)
  "Move down N rows, scrolling the page at the edge."
  (interactive "p")
  (let* ((place (foxel-live--place)) (row (+ (car place) n)) (last (1- (length foxel-live--rows))))
    (foxel-live--goto (cons (max 0 (min last row)) (cdr place)))
    (cond ((> row last) (foxel-live--scroll (+ 2 (- row last))))
          ((< row 0) (foxel-live--scroll (- row 2))))))

(defun foxel-live-up (n)
  "Move up N rows, scrolling the page at the edge."
  (interactive "p")
  (foxel-live-down (- n)))

(defun foxel-live--stops ()
  "Where each item starts, as an alist of its number and position."
  (let ((position (point-min)) stops)
    (while position
      (when-let* ((id (plist-get (get-text-property position 'foxel-item) :live)))
        (unless (assq id stops) (push (cons id position) stops)))
      (setq position (next-single-property-change position 'foxel-item)))
    (nreverse stops)))

(defun foxel-live-next (&optional step)
  "Go to the next thing that can be clicked, or STEP things on."
  (interactive "p")
  (let* ((stops (or (foxel-live--stops) (user-error "Nothing to click here")))
         (here (plist-get (get-text-property (point) 'foxel-item) :live))
         (stops (if (< step 0) (reverse stops) stops)) (point (point))
         (next (seq-find (lambda (stop) (and (not (eql (car stop) here))
                                             (if (< step 0) (< (cdr stop) point) (> (cdr stop) point))))
                         stops)))
    (goto-char (cdr (or next (car stops))))))

(defun foxel-live-previous () "Go to the previous thing that can be clicked." (interactive) (foxel-live-next -1))

(defun foxel-live-jump ()
  "Choose something to click by name, and click it."
  (interactive)
  (let* ((names (mapcar (lambda (stop)
                          (let* ((item (get-text-property (cdr stop) 'foxel-item)) (label (plist-get item :label)))
                            (cons (concat (if (string-empty-p label) (symbol-name (plist-get item :type)) label)
                                          (propertize (format " <%d>" (car stop)) 'invisible t))
                                  (cdr stop))))
                        (or (foxel-live--stops) (user-error "Nothing to click here"))))
         (choice (completing-read "Click: " (lambda (string predicate action)
                                              (if (eq action 'metadata) '(metadata (display-sort-function . identity))
                                                (complete-with-action action names string predicate)))
                                  nil t)))
    (goto-char (or (cdr (assoc choice names)) (user-error "Nothing chosen")))
    (foxel-live-click)))

(defun foxel-live-zoom-out (&optional step)
  "Fit more of the page into the window."
  (interactive)
  (setq foxel-live--cell (max 4 (min 24 (* (or foxel-live--cell foxel-live-cell-width) (or step 0.87)))))
  (foxel-live--stir))
(defun foxel-live-zoom-in () "Fit less of the page into the window." (interactive) (foxel-live-zoom-out (/ 0.87)))
(defun foxel-live-zoom-reset ()
  "Fit as much into the window as `foxel-live-cell-width' says."
  (interactive) (setq foxel-live--cell nil) (foxel-live--stir))

;;;; Typing

(defconst foxel-live--keys
  '((return . "\uE007") (?\r . "\uE007") (?\n . "\uE007") (kp-enter . "\uE007") (tab . "\uE004") (?\t . "\uE004")
    (backtab . "\uE004") (backspace . "\uE003") (?\d . "\uE003") (delete . "\uE017") (deletechar . "\uE017")
    (escape . "\uE00C") (?\e . "\uE00C") (left . "\uE012") (up . "\uE013") (right . "\uE014") (down . "\uE015")
    (home . "\uE011") (end . "\uE010") (prior . "\uE00E") (next . "\uE00F") (insert . "\uE016")
    (f1 . "\uE031") (f2 . "\uE032") (f3 . "\uE033") (f4 . "\uE034") (f5 . "\uE035") (f6 . "\uE036")
    (f7 . "\uE037") (f8 . "\uE038") (f9 . "\uE039") (f10 . "\uE03A") (f11 . "\uE03B") (f12 . "\uE03C"))
  "Emacs keys and the characters that stand for them in WebDriver.")

(defun foxel-live--key-actions (event)
  "What to send for the key EVENT, or nil if it has no equal in a browser."
  (let* ((named (or (assq event foxel-live--keys)
                    (assq (event-basic-type event) foxel-live--keys)))
         (plain (and (characterp event) (>= event ?\s) (not named)))
         (base (cond (named (cdr named)) (plain (string event))
                     ((characterp (event-basic-type event)) (string (event-basic-type event)))))
         (modifiers (unless (or plain (memq event '(?\t ?\r ?\n ?\e ?\d)))
                      (delq nil (mapcar (lambda (m) (pcase m ('control "\uE009") ('meta "\uE00A") ('shift "\uE008")))
                                        (append (event-modifiers event) (when (eq event 'backtab) '(shift))))))))
    (when base
      (let ((down (lambda (k) (list :type "keyDown" :value k))) (up (lambda (k) (list :type "keyUp" :value k))))
        (append (mapcar down modifiers) (list (funcall down base) (funcall up base))
                (mapcar up (reverse modifiers)))))))

(defun foxel-live-send-key (&optional event)
  "Send the key just pressed, or EVENT, to the page."
  (interactive)
  (foxel-live--send (cons 'keys (or (foxel-live--key-actions (or event last-command-event))
                                    (user-error "A browser knows no such key")))))

(defun foxel-live-quote-key ()
  "Read a key and send it to the page, whatever it means in Emacs."
  (interactive)
  (foxel-live-send-key (let ((inhibit-quit t)) (prog1 (read-event "Key for the page: ") (setq quit-flag nil)))))

(defun foxel-live-escape () "Send Escape to the page." (interactive) (foxel-live-send-key 'escape))
(defun foxel-live-delete-word () "Delete a word in the page." (interactive) (foxel-live-send-key 'C-backspace))

(defun foxel-live-paste ()
  "Paste the last killed text into the page."
  (interactive)
  (foxel-live--send (list 'text (substring-no-properties (current-kill 0)))))

(defun foxel-live-type ()
  "Send what is typed to the page, until Escape."
  (interactive)
  (setq foxel-live--typing-asked nil)
  (foxel-typing-mode 1)
  (when foxel-live--caret (foxel-live--goto foxel-live--caret)))

(defun foxel-live-stop-typing ()
  "Give the keys back to Emacs."
  (interactive)
  (foxel-typing-mode -1))

(defvar foxel-typing-mode-map
  (let ((map (make-keymap)))
    ;; Every character, since many of them are commands in this buffer.
    (set-char-table-range (nth 1 map) (cons ?\s (max-char t)) #'foxel-live-send-key)
    (dolist (key '("RET" "<return>" "S-<return>" "C-<return>" "M-<return>" "TAB" "<tab>" "<backtab>" "S-<tab>"
                   "DEL" "<backspace>" "C-<backspace>" "<delete>" "<deletechar>" "<left>" "<right>" "<up>" "<down>"
                   "S-<left>" "S-<right>" "S-<up>" "S-<down>" "C-<left>" "C-<right>" "C-<up>" "C-<down>"
                   "M-<up>" "M-<down>" "M-<left>" "M-<right>" "C-S-<left>" "C-S-<right>"
                   "<home>" "<end>" "<prior>" "<next>" "C-<home>" "C-<end>"
                   "C-a" "C-b" "C-e" "C-f" "C-k" "C-l" "C-p" "C-n" "C-t" "C-/" "C-z" "C-S-z"))
      (keymap-set map key #'foxel-live-send-key))
    (keymap-set map "C-w" #'foxel-live-delete-word)
    (keymap-set map "M-DEL" #'foxel-live-delete-word)
    (keymap-set map "C-q" #'foxel-live-quote-key)
    (dolist (key '("C-y" "C-v" "C-S-v" "S-<insert>" "<remap> <yank>")) (keymap-set map key #'foxel-live-paste))
    (dolist (key '("<escape>" "C-g" "C-c C-c")) (keymap-set map key #'foxel-live-stop-typing))
    map)
  "Keys while typing into the page.")

(define-minor-mode foxel-typing-mode
  "Send what is typed to the page shown by `foxel-live-mode'.
Escape ends it; C-q sends the next key as it is, even Escape."
  :lighter " Typing" :interactive nil
  (when (bound-and-true-p evil-local-mode)
    (cond ((and foxel-typing-mode (not (eq evil-state 'insert))) (evil-insert-state))
          ((and (not foxel-typing-mode) (eq evil-state 'insert)) (evil-normal-state)))))

;;;; Mode

(defconst foxel-live--bindings
  ;; emacs keys, evil keys, command; nil for none
  '(("RET" "RET" foxel-live-click) ("M-RET" "M-RET" foxel-live-click-new)
    ("i" "i" foxel-live-type)
    ("x" "x" foxel-live-menu)
    ("TAB" "TAB" foxel-live-next) ("<backtab>" "<backtab>" foxel-live-previous)
    ("f" "f" foxel-live-jump)
    ("n" "j" foxel-live-down) ("p" "k" foxel-live-up) ("C-n" nil foxel-live-down) ("C-p" nil foxel-live-up)
    ("<down>" "<down>" foxel-live-down) ("<up>" "<up>" foxel-live-up)
    ("d" "C-d" foxel-live-scroll-down) ("u" "C-u" foxel-live-scroll-up)
    ("SPC" "C-f" foxel-live-page-down) ("S-SPC" "C-b" foxel-live-page-up)
    ("C-v" "<next>" foxel-live-page-down) ("M-v" "<prior>" foxel-live-page-up)
    (nil "C-e" foxel-live-line-down) (nil "C-y" foxel-live-line-up)
    ("<" "gg" foxel-live-start) (">" "G" foxel-live-end)
    ("e" "<escape>" foxel-live-escape)
    ("C-q" "C-q" foxel-live-quote-key) ("y" "p" foxel-live-paste)
    ("-" "-" foxel-live-zoom-out) ("+" "+" foxel-live-zoom-in) ("=" "=" foxel-live-zoom-reset)
    ("." "." foxel-live-refresh))
  "Keys of `foxel-live-mode': plain, in evil normal state, and command.")

(defconst foxel-live--mouse
  '(("<down-mouse-1>" ignore) ("<drag-mouse-1>" foxel-live-mouse) ("<mouse-1>" foxel-live-mouse)
    ("<double-mouse-1>" foxel-live-mouse) ("<triple-mouse-1>" foxel-live-mouse)
    ("<down-mouse-3>" ignore) ("<mouse-3>" foxel-live-mouse) ("<mouse-2>" foxel-live-mouse)
    ("<wheel-up>" foxel-live-wheel) ("<wheel-down>" foxel-live-wheel)
    ("<wheel-left>" foxel-live-wheel) ("<wheel-right>" foxel-live-wheel)
    ("<double-wheel-up>" foxel-live-wheel) ("<double-wheel-down>" foxel-live-wheel)
    ("<triple-wheel-up>" foxel-live-wheel) ("<triple-wheel-down>" foxel-live-wheel)
    ("<mouse-4>" foxel-live-wheel) ("<mouse-5>" foxel-live-wheel)))

(defvar foxel-live-mode-map
  (let ((map (make-sparse-keymap)))
    (pcase-dolist (`(,key ,_ ,command) foxel-live--bindings) (when key (keymap-set map key command)))
    (pcase-dolist (`(,key ,command) foxel-live--mouse) (keymap-set map key command))
    map))

(defun foxel-live-refresh ()
  "Draw the page again from scratch."
  (interactive)
  (setq foxel-live--seq 0 foxel-live--rows nil foxel-live--shown nil foxel-live--sized nil)
  (foxel-live--stir))

(defconst foxel-live--settings
  '((truncate-lines . t) (word-wrap) (line-spacing . 0) (scroll-margin . 0) (overline-margin . 0) (auto-hscroll-mode)
    (bidi-paragraph-direction . left-to-right) (cursor-in-non-selected-windows) (wrap-prefix) (line-prefix)
    (auto-window-vscroll) (mouse-wheel-mode))
  "Local settings of this view.")

;;;###autoload
(define-minor-mode foxel-live-mode
  "Show the page of this foxel buffer as it is, drawn with text, and live.
Clicks and keys go to the page; `i' types into it and Escape stops that.

\\{foxel-live-mode-map}
With evil, normal state has its own keys; see `foxel-live--bindings'."
  :lighter " Live" :interactive (foxel-mode)
  (if foxel-live-mode
      (progn
        (unless (derived-mode-p 'foxel-mode)
          (setq foxel-live-mode nil)
          (user-error "This is not a foxel buffer"))
        (setq foxel--live t foxel--article nil
              foxel-live--saved (mapcar (lambda (s) (cons (car s) (and (local-variable-p (car s))
                                                                       (list (symbol-value (car s))))))
                                        foxel-live--settings)
              foxel-live--seq 0 foxel-live--rows nil foxel-live--asked nil foxel-live--sized nil
              foxel-live--shown nil foxel-live--shooting nil foxel-live--sending nil foxel-live--input nil
              foxel-live--expect nil)
        (pcase-dolist (`(,variable . ,value) foxel-live--settings) (set (make-local-variable variable) value))
        (cl-incf foxel--watch)          ; the document view stops looking
        (add-hook 'kill-buffer-hook #'foxel-live--stop nil t)
        (add-hook 'window-size-change-functions #'foxel-live--resized nil t)
        (add-hook 'evil-insert-state-entry-hook #'foxel-live--insert-entered nil t)
        (add-hook 'evil-insert-state-exit-hook #'foxel-live--insert-left nil t)
        (cond ((and foxel--tab (foxel--live-p)) (foxel-live--await 'change foxel--doc))
              (foxel--loading)          ; the page is on its way
              (foxel--url (foxel--load foxel--url))))
    (setq foxel--live nil)
    (foxel-typing-mode -1)
    (foxel-live--stop)
    (remove-hook 'kill-buffer-hook #'foxel-live--stop t)
    (remove-hook 'window-size-change-functions #'foxel-live--resized t)
    (remove-hook 'evil-insert-state-entry-hook #'foxel-live--insert-entered t)
    (remove-hook 'evil-insert-state-exit-hook #'foxel-live--insert-left t)
    (when (car foxel-live--remap) (face-remap-remove-relative (car foxel-live--remap)))
    (setq foxel-live--remap nil foxel-live--rows nil)
    (pcase-dolist (`(,variable . ,value) foxel-live--saved)
      (if value (set variable (car value)) (kill-local-variable variable)))
    (foxel--loaded)
    (with-silent-modifications (let ((inhibit-read-only t)) (erase-buffer)))
    (when (and foxel--tab (foxel--live-p))
      (foxel-live--run "off" nil #'ignore)
      (foxel--enlarge)
      (setq foxel--raw nil foxel--doc nil)
      (foxel--watch 'change nil))))

(defun foxel-live--insert-entered ()
  "Type into the page, however insert state was entered."
  (unless foxel-typing-mode (foxel-typing-mode 1)))

(defun foxel-live--insert-left ()
  ;; Not through the mode, which would leave insert state once more.
  (setq foxel-typing-mode nil))

(defun foxel-live--resized (_window)
  (foxel-live--stir))

(defun foxel-live--stop ()
  (when foxel-live--timer (cancel-timer foxel-live--timer))
  (when foxel-live--image (image-flush foxel-live--image t))
  (setq foxel-live--timer nil foxel-live--image nil))

(with-eval-after-load 'evil
  (pcase-dolist (`(,_ ,key ,command) foxel-live--bindings)
    (when key (evil-define-minor-mode-key 'normal 'foxel-live-mode (kbd key) command)))
  (pcase-dolist (`(,key ,command) foxel-live--mouse)
    (evil-define-minor-mode-key '(normal insert motion) 'foxel-live-mode (kbd key) command))
  ;; Evil's own insert keys would come before those of a minor mode.
  (evil-define-minor-mode-key 'insert 'foxel-typing-mode (kbd "C-g") #'foxel-live-stop-typing)
  (set-keymap-parent (evil-get-minor-mode-keymap 'insert 'foxel-typing-mode) foxel-typing-mode-map))

(provide 'foxel-live)
;;; foxel-live.el ends here
