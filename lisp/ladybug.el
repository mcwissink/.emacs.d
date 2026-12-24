;;; ladybug.el --- An opinionated web browser on the Ladybird engine -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))
;; Keywords: hypermedia, web

;;; Commentary:

;; A web browser that never shows you a web page.  Headless Ladybird loads
;; the page for real (JavaScript, cookies, logins), ladybug.js reduces the
;; live DOM to a handful of block types, and this file draws those blocks
;; the same way for every site:
;;
;;     Title
;;     host · author · date
;;     content                      only what the page is about
;;     ▸ Navigation, Sidebar, ...   folded; RET opens
;;
;; Ads, consent banners, share buttons and other decoration are dropped.
;; Every buffer is one engine tab: killing the buffer closes the tab.
;;
;; Start with M-x ladybug.  To use it for links everywhere in Emacs:
;;     (setq browse-url-browser-function #'ladybug-browse-url)
;;
;; The transport is the WebDriver protocol, spoken to `ladybird-driver' on a
;; random loopback port.  Images and downloads are fetched with curl.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'url-parse)
(require 'url-util)
(require 'browse-url)
(require 'sqlite)

(declare-function evil-define-key* "evil-core")
(declare-function evil-set-initial-state "evil-core")
(declare-function evil-local-set-key "evil-core")
(declare-function bookmark-prop-get "bookmark")
(declare-function bookmark-make-record-default "bookmark")

(defgroup ladybug nil
  "Web browser on the Ladybird engine."
  :group 'hypermedia)

(defcustom ladybug-driver-program
  (or (executable-find "ladybird-driver")
      (let ((next (expand-file-name
                   "ladybird-driver"
                   (file-name-directory
                    (file-truename (or (executable-find "ladybird") "/opt/ladybird/bin/ladybird"))))))
        (and (file-executable-p next) next))
      "ladybird-driver")
  "The Ladybird WebDriver executable."
  :type 'string)

(defcustom ladybug-profile-directory (locate-user-emacs-file "ladybug-profile")
  "Directory of the Ladybird profile holding cookies and logins."
  :type 'directory)

(defcustom ladybug-search-url "https://noai.duckduckgo.com/?q=%s"
  "Where to send input that is not a URL.  %s is the query."
  :type 'string)

(defcustom ladybug-width 88
  "Text is never wider than this many columns."
  :type 'natnum)

(defcustom ladybug-proportional t
  "Whether prose is set in a proportional font, on graphical frames.
The font is that of the face `ladybug-prose'.  Code, tables and form
fields always keep the default font, so that they line up."
  :type 'boolean)

(defcustom ladybug-images t
  "Whether new buffers show content images."
  :type 'boolean)

(defcustom ladybug-image-max-size '(640 . 420)
  "Largest (WIDTH . HEIGHT) in pixels at which an image is shown."
  :type '(cons natnum natnum))

(defcustom ladybug-download-directory "~/Downloads/"
  "Where `ladybug-download' saves files."
  :type 'directory)

(defcustom ladybug-idle-shutdown 120
  "Seconds after the last buffer is killed before the engine is stopped."
  :type 'natnum)

(defface ladybug-prose '((t :inherit variable-pitch)) "Running text, if `ladybug-proportional'.")
(defface ladybug-title '((t :inherit bold :height 1.5)) "Page titles.")
(defface ladybug-h1 '((t :inherit outline-1 :weight bold :height 1.25)) "Level 1 and 2 headings.")
(defface ladybug-h2 '((t :inherit outline-2 :weight bold :height 1.1)) "Level 3 headings.")
(defface ladybug-h3 '((t :inherit outline-3 :weight bold)) "Deeper headings.")
(defface ladybug-meta '((t :inherit shadow)) "Secondary text.")
(defface ladybug-link '((t :inherit link)) "Links.")
(defface ladybug-button '((t :inherit (bold font-lock-function-name-face))) "Buttons.")
(defface ladybug-field '((t :inherit widget-field)) "Form field values.")
(defface ladybug-label '((t :inherit font-lock-variable-name-face)) "Form field labels.")
(defface ladybug-section '((t :inherit (bold shadow))) "Fold lines of page regions.")
(defface ladybug-code '((t :inherit font-lock-constant-face)) "Inline code.")
(defface ladybug-pre '((t :inherit font-lock-string-face)) "Code blocks.")
(defface ladybug-pending '((t :inherit highlight)) "The item whose effect is awaited.")
(defface ladybug-error '((t :inherit error)) "Problems.")

(defconst ladybug--script-file
  (expand-file-name "ladybug.js" (file-name-directory (or load-file-name buffer-file-name))))

;;;; Engine

(defvar ladybug--process nil "The running ladybird-driver, or nil.")
(defvar ladybug--port nil)
(defvar ladybug--session nil "Session path prefix once the engine is ready.")
(defvar ladybug--agent "Mozilla/5.0" "User agent the engine reported.")
(defvar ladybug--keeper nil "A blank tab that keeps the session alive.")
(defvar ladybug--current nil "Tab handle the session is switched to.")
(defvar ladybug--queue nil "Jobs waiting, oldest first.")
(defvar ladybug--busy nil "Non-nil while a job is in flight.")
(defvar ladybug--script nil "ladybug.js as a JSON string literal.")
(defvar ladybug--shutdown-timer nil)
(defvar-local ladybug--visual nil "In a tab's buffer, its visual view if there is one.")
(defvar ladybug--unrestored nil "Saved logins the running engine has not been given yet.")
(defvar ladybug--restoring nil "Non-nil while the keeper tab is busy restoring a login.")
(defvar-local ladybug--tab nil "Engine tab handle of this buffer.")

(defun ladybug--json (object)
  "Encode OBJECT as unibyte JSON."
  (encode-coding-string (json-serialize object :null-object nil :false-object :false) 'utf-8))

(defun ladybug--parse (string)
  "Decode the JSON in STRING to plists and lists."
  (json-parse-string (if (multibyte-string-p string) string (decode-coding-string string 'utf-8))
                     :object-type 'plist :array-type 'list
                     :null-object nil :false-object nil))

(defun ladybug--http (method path body callback)
  "Send METHOD PATH with JSON BODY to the driver.
CALLBACK gets the reply's value and nil, or nil and an error plist."
  (let* ((chunks nil) (size 0) (need nil) (finished nil) (timer nil) (proc nil)
         (finish
          (lambda (&optional why)
            (unless finished
              (setq finished t)
              (when timer (cancel-timer timer))
              (when proc (delete-process proc))
              (let* ((raw (apply #'concat (nreverse chunks)))
                     (start (string-search "\r\n\r\n" raw))
                     (value (condition-case nil
                                (plist-get (ladybug--parse (substring raw (+ start 4))) :value)
                              (error (setq why (or why "Bad reply from the engine")) nil))))
                (cond
                 (why (funcall callback nil (list :error "transport" :message why)))
                 ((and (consp value) (keywordp (car value)) (plist-get value :error))
                  (funcall callback nil value))
                 (t (funcall callback value nil))))))))
    (condition-case err
        (progn
          (setq proc
                (make-network-process
                 :name "ladybug-http" :host "127.0.0.1" :service ladybug--port
                 :coding 'binary :noquery t
                 :filter
                 (lambda (_ data)
                   (push data chunks)
                   (cl-incf size (length data))
                   (unless need
                     (let* ((case-fold-search t)
                            (raw (apply #'concat (reverse chunks)))
                            (end (string-search "\r\n\r\n" raw)))
                       (when (and end (string-match "^content-length: *\\([0-9]+\\)" raw))
                         (setq need (+ end 4 (string-to-number (match-string 1 raw)))))))
                   (when (and need (>= size need)) (funcall finish)))
                 :sentinel (lambda (&rest _) (funcall finish))))
          (setq timer (run-at-time 45 nil finish "The engine did not answer"))
          (process-send-string
           proc (concat method " " path " HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n"
                        (when body
                          (format "Content-Type: application/json\r\nContent-Length: %d\r\n"
                                  (length body)))
                        "\r\n" body)))
      (error (funcall finish (error-message-string err))))))

(defun ladybug--live-p ()
  (process-live-p ladybug--process))

(defconst ladybug--supervisor
  "exec 3<&0; \"$@\" 3<&- & p=$!; { cat <&3 >/dev/null; kill $p; } 2>/dev/null & wait $p"
  "Shell script that runs the driver until its standard input closes.
That happens however Emacs ends, so no engine is ever left behind.")

(defun ladybug--start ()
  "Start the engine unless it runs already."
  (unless (ladybug--live-p)
    (unless (executable-find ladybug-driver-program)
      (user-error "Cannot find ladybird-driver; set `ladybug-driver-program'"))
    (setq ladybug--session nil ladybug--current nil ladybug--busy nil
          ladybug--port nil ladybug--keeper nil ladybug--restoring nil
          ladybug--script
          (with-temp-buffer
            (insert-file-contents ladybug--script-file)
            (ladybug--json (buffer-string))))
    (let ((output "")
          (profile (expand-file-name ladybug-profile-directory))
          (default-directory temporary-file-directory))
      (with-file-modes #o700 (make-directory profile t))
      (ladybug--visual-sweep)
      (setq ladybug--process
            (make-process
             :name "ladybug-engine" :noquery t :connection-type 'pipe
             :command `("sh" "-c" ,ladybug--supervisor "sh" ,ladybug-driver-program "--headless" "--port" "0"
                        "--profile-path" ,profile
                        ,@(when-let* ((map (ladybug--prepare-restore)))
                            (list "--resource-map" map)))
             :filter (lambda (proc text)
                       (unless ladybug--port
                         (setq output (concat output text))
                         (when (and (eq proc ladybug--process)
                                    (string-match "Listening on 127\\.0\\.0\\.1:\\([0-9]+\\)" output))
                           (setq ladybug--port (string-to-number (match-string 1 output)))
                           (ladybug--connect))))
             :sentinel (lambda (proc _)
                         (when (and (eq proc ladybug--process) (not (process-live-p proc)))
                           (ladybug--engine-gone "The engine stopped"))))))))

(defun ladybug--connect ()
  "Open the WebDriver session, then let the queue run."
  (let ((fail (lambda (err)
                (ladybug--engine-gone (or (plist-get err :message) "No session")))))
    (ladybug--http
     "POST" "/session"
     (ladybug--json
      '(:capabilities (:alwaysMatch (:pageLoadStrategy "none" :unhandledPromptBehavior "ignore"
                                     :timeouts (:script 20000)))))
     (lambda (value err)
       (if err (funcall fail err)
         (let ((path (concat "/session/" (plist-get value :sessionId))))
           (setq ladybug--agent (or (plist-get (plist-get value :capabilities) :userAgent)
                                    ladybug--agent))
           (ladybug--http
            "POST" (concat path "/window/rect") (ladybug--json '(:width 1280 :height 1600))
            (lambda (&rest _)
              (ladybug--http
               "GET" (concat path "/window") nil
               (lambda (handle err)
                 (if err (funcall fail err)
                   (setq ladybug--session path
                         ladybug--keeper handle ladybug--current handle)
                   (ladybug--pump))))))))))))

(defun ladybug--engine-gone (why)
  "Forget the engine and tell every buffer WHY."
  (let ((proc ladybug--process) (jobs ladybug--queue))
    (setq ladybug--process nil ladybug--session nil ladybug--queue nil
          ladybug--busy nil ladybug--current nil ladybug--port nil)
    (when (process-live-p proc) (delete-process proc))
    (dolist (buffer (ladybug--buffers))
      (with-current-buffer buffer
        (setq ladybug--tab nil)
        (ladybug--idle why)))
    (dolist (job jobs)
      (funcall (plist-get job :callback) nil (list :error "engine" :message why)))))

(defun ladybug-stop ()
  "Stop the engine.  Buffers stay readable; the next action restarts it."
  (interactive)
  (ladybug--vault-save)
  (when (ladybug--live-p)
    (when ladybug--session
      (let ((done nil) (end (+ (float-time) 2)))
        (ladybug--http "DELETE" ladybug--session nil (lambda (&rest _) (setq done t)))
        (while (and (not done) (< (float-time) end))
          (accept-process-output nil 0.05))))
    (ladybug--engine-gone "Engine stopped")))

(add-hook 'kill-emacs-hook #'ladybug-stop)

;; The session has one "current tab", so jobs run strictly one at a time.

(defun ladybug--request (tab method path body callback)
  "Queue METHOD PATH (below the session) with BODY for TAB.
CALLBACK receives a value and an error plist, in the buffer current now."
  (let ((buffer (current-buffer)))
    (ladybug--start)
    (ladybug--enqueue tab method path body
                      (lambda (value err)
                        (when (buffer-live-p buffer)
                          (with-current-buffer buffer
                            (funcall callback value err)))))))

(defun ladybug--enqueue (tab method path body callback)
  "Like `ladybug--request', but tied to no buffer."
  (setq ladybug--queue
        (append ladybug--queue
                (list (list :tab tab :method method :path path :body body :callback callback))))
  (ladybug--pump))

(defun ladybug--pump ()
  "Run the next job, if the engine is free."
  (when (and ladybug--session ladybug--queue (not ladybug--busy))
    (let* ((job (car ladybug--queue)) (tab (or (plist-get job :tab) ladybug--keeper)))
      (setq ladybug--busy t)
      (if (equal tab ladybug--current)
          (ladybug--send job)
        (ladybug--http "POST" (concat ladybug--session "/window")
                       (ladybug--json (list :handle tab))
                       (lambda (_ err)
                         (if err (ladybug--finish job nil err)
                           (setq ladybug--current tab)
                           (ladybug--send job))))))))

(defun ladybug--send (job)
  (ladybug--http
   (plist-get job :method) (concat ladybug--session (plist-get job :path)) (plist-get job :body)
   (lambda (value err)
     (if (equal (plist-get err :error) "unexpected alert open")
         ;; Not from here: this is a process filter.
         (run-at-time 0 nil #'ladybug--answer-dialog job err)
       (ladybug--finish job value err)))))

(defun ladybug--finish (job value err)
  (setq ladybug--busy nil
        ladybug--queue (delq job ladybug--queue))
  (unwind-protect (funcall (plist-get job :callback) value err)
    (ladybug--pump)
    (when (and ladybug--unrestored ladybug--session
               (not ladybug--restoring) (null ladybug--queue))
      (ladybug--restore (car ladybug--unrestored) #'ignore))))

(defun ladybug--answer-dialog (job err)
  "Put the JavaScript dialog described by ERR to the user, then retry JOB."
  (let* ((text (ladybug--sanitize (or (plist-get (plist-get err :data) :text) "")))
         (yes (condition-case nil
                  (with-local-quit (y-or-n-p (format "Page says: %s — OK? " text)))
                (quit nil))))
    (ladybug--http "POST" (concat ladybug--session (if yes "/alert/accept" "/alert/dismiss")) "{}"
                   (lambda (&rest _)
                     (setq ladybug--busy nil)
                     (if (memq job ladybug--queue) (ladybug--pump))))))

(defun ladybug--run (op arg callback)
  "Run operation OP of ladybug.js with plist ARG in this buffer's tab."
  (ladybug--request ladybug--tab "POST" "/execute/sync"
                    (concat "{\"script\":" ladybug--script ",\"args\":"
                            (ladybug--json (vector op (or arg (make-hash-table)))) "}")
                    callback))

;;;; Buffer state

(defvar-local ladybug--url nil)
(defvar-local ladybug--target nil "URL last asked for, which a failed load never reports.")
(defvar-local ladybug--doc nil "Identity of the document last drawn.")
(defvar-local ladybug--page nil "Page model last drawn.")
(defvar-local ladybug--raw nil "JSON the model was parsed from.")
(defvar-local ladybug--message nil "State for the header line.")
(defvar-local ladybug--loading nil "What is being waited for, as text, or nil.")
(defvar-local ladybug--loading-since 0)
(defvar-local ladybug--spinner nil "Timer that animates the loading indicator.")
(defvar-local ladybug--mark nil "Overlay on the item that was acted on.")
(defvar-local ladybug--watch 0 "Serial number of the current watch.")
(defvar-local ladybug--open nil "Kinds of the sections that are unfolded.")
(defvar-local ladybug--article nil "Non-nil in article view.")
(defvar-local ladybug--show-images t)
(defvar-local ladybug--positions nil "Alist of URL to point, for going back.")
(defvar-local ladybug--restore nil "Non-nil if the next page is a revisit.")
(defvar ladybug--visited nil "Visited pages, newest first, as (TITLE . URL).")
(defvar ladybug-url-history nil "Minibuffer history of `ladybug'.")

(defun ladybug--buffers ()
  (seq-filter (lambda (b) (eq (buffer-local-value 'major-mode b) 'ladybug-mode)) (buffer-list)))

(defun ladybug--idle (&optional message)
  (cl-incf ladybug--watch)
  (setq ladybug--message message)
  (ladybug--loaded))

;; The indicator is in two places: beside the item acted on, where the eyes
;; are, and in the header line, which stays put while scrolling.

(defun ladybug--busy (what)
  "Show that this buffer waits for WHAT, a short text."
  (unless ladybug--loading (setq ladybug--loading-since (float-time)))
  (setq ladybug--loading what)
  (unless ladybug--spinner
    (let ((buffer (current-buffer)) timer)
      (setq timer (run-at-time 0.1 0.1 (lambda ()
                                         (if (buffer-live-p buffer)
                                             (with-current-buffer buffer (ladybug--spin))
                                           (cancel-timer timer))))
            ladybug--spinner timer)))
  (ladybug--spin))

(defun ladybug--loaded ()
  "Take the loading indicator down."
  (when ladybug--spinner (cancel-timer ladybug--spinner))
  (setq ladybug--spinner nil ladybug--loading nil)
  (ladybug--unmark)
  (force-mode-line-update))

(defun ladybug--spin ()
  "Show the next step of the animation, if anyone can see it."
  (when (get-buffer-window nil 'visible)
    (when (overlayp ladybug--mark)
      (overlay-put ladybug--mark 'after-string
                   (propertize (concat " " (ladybug--spinner-frame)) 'face 'warning)))
    (force-mode-line-update)))

(defun ladybug--spinner-frame ()
  (let ((frames (if (char-displayable-p ?⠋) "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏" "|/-\\")))
    (string (aref frames (mod (truncate (* 10 (float-time))) (length frames))))))

(defun ladybug--unmark ()
  (when (overlayp ladybug--mark) (delete-overlay ladybug--mark))
  (setq ladybug--mark nil))

(defun ladybug--mark-item (ref)
  "Mark item REF as awaited, preferably where point is."
  (ladybug--unmark)
  (cl-flet ((here-p (p) (equal ref (plist-get (get-text-property p 'ladybug-item) :ref))))
    (let ((position (if (and (< (point) (point-max)) (here-p (point))) (point) (point-min))))
      (while (and position (not (here-p position)))
        (setq position (next-single-property-change position 'ladybug-item)))
      (when position
        (setq ladybug--mark
              (make-overlay (if (and (> position (point-min)) (here-p (1- position)))
                                (previous-single-property-change position 'ladybug-item nil (point-min))
                              position)
                            (next-single-property-change position 'ladybug-item nil (point-max))))
        (overlay-put ladybug--mark 'face 'ladybug-pending)))))

(defun ladybug--loading-text ()
  "The state of loading, for the corner of the header line."
  (let ((seconds (truncate (- (float-time) ladybug--loading-since))))
    (concat ladybug--loading "…"
            (when (>= seconds 2) (format " %ds" seconds))
            (when (>= seconds 6) "  C-c C-k stops"))))

(defun ladybug--sanitize (string)
  "Remove control and direction-override characters from STRING."
  (replace-regexp-in-string "[\u0000-\u0008\u000b-\u001f\u007f-\u009f\u202a-\u202e\u2066-\u2069]" "" string))

(defun ladybug--host (url)
  (string-remove-prefix "www." (or (url-host (url-generic-parse-url (or url ""))) "")))

(defun ladybug--header ()
  "Header line: state, site and title."
  (let ((escape (lambda (s) (string-replace "%" "%%" (ladybug--sanitize (or s ""))))))
    (concat " "
            (cond (ladybug--loading (propertize (concat (ladybug--spinner-frame) " ") 'face 'warning))
                  ((string-prefix-p "http:" (or ladybug--url "")) (propertize "insecure " 'face 'ladybug-error)))
            (propertize (funcall escape (ladybug--host ladybug--url)) 'face 'bold)
            "  " (propertize (funcall escape (plist-get ladybug--page :title)) 'face 'ladybug-meta)
            (when ladybug--article (propertize "  article" 'face 'ladybug-meta))
            (when ladybug--message
              (concat "  " (propertize (funcall escape ladybug--message) 'face 'warning)))
            (when ladybug--loading
              (let ((text (concat " " (funcall escape (ladybug--loading-text)) " ")))
                (concat (propertize " " 'display `(space :align-to (- right ,(string-width text))))
                        (propertize text 'face 'warning)))))))

;;;; Logins

;; Ladybird keeps cookies and local storage in memory only while a driver
;; controls it.  So they are kept here: read from each page once it has
;; settled, and put back after a restart.  To put them back without asking
;; the network, the engine is told (--resource-map) to answer the path
;; `/.ladybug' of every known origin with an empty local file, which is
;; enough of a document to own cookies and storage.

(defconst ladybug--blank-path "/.ladybug")
(defvar ladybug--captures nil "What pages stored since the last save, newest first.")
(defvar ladybug--save-timer nil)

(defun ladybug--vault-file ()
  (expand-file-name "ladybug-logins.json" ladybug-profile-directory))

(defun ladybug--origin (url)
  (and (string-match "\\`https?://[^/?#]+" (or url "")) (match-string 0 url)))

(defun ladybug--url-host (url) (or (url-host (url-generic-parse-url url)) ""))

(defun ladybug--site (host)
  "The last two labels of HOST, a rough idea of who runs it."
  (string-join (last (split-string host "\\.") 2) "."))

(defun ladybug--vault-read ()
  "Saved logins, a plist of :cookies and :storage without expired cookies."
  (let ((vault (ignore-errors
                 (with-temp-buffer
                   (insert-file-contents (ladybug--vault-file))
                   (ladybug--parse (buffer-string))))))
    (list :cookies (seq-filter (lambda (c) (> (or (plist-get c :expiry) 0) (float-time)))
                               (plist-get vault :cookies))
          :storage (plist-get vault :storage))))

(defun ladybug--host-within-p (host domain)
  (or (equal host domain) (string-suffix-p (concat "." domain) host)))

(defun ladybug--vault-merge (vault capture)
  "Return VAULT updated by CAPTURE.
A page sees every cookie that applies to it, so a saved one that it
should have seen but did not has been deleted: that is how logouts work."
  (let* ((origin (plist-get capture :origin)) (host (ladybug--url-host origin))
         (secure (string-prefix-p "https:" origin))
         (path (plist-get capture :path))
         (key (lambda (c) (list (plist-get c :domain) (plist-get c :path) (plist-get c :name))))
         (wide (mapcar key (seq-filter (lambda (c) (plist-get c :wide)) (plist-get vault :cookies))))
         (kept (seq-remove (lambda (c)
                             (and (ladybug--host-within-p host (plist-get c :domain))
                                  (or (plist-get c :wide) (equal host (plist-get c :domain)))
                                  (or secure (not (plist-get c :secure)))
                                  (string-prefix-p (plist-get c :path) path)))
                           (plist-get vault :cookies)))
         (new (mapcar (lambda (c)
                        (let ((domain (string-remove-prefix "." (plist-get c :domain))))
                          (list :name (plist-get c :name) :value (plist-get c :value)
                                :path (plist-get c :path) :domain domain
                                :secure (plist-get c :secure)
                                :httpOnly (plist-get c :httpOnly)
                                :sameSite (plist-get c :sameSite) :expiry (plist-get c :expiry)
                                ;; Seen from a subdomain, so meant for all of them.
                                :wide (and (or (not (equal host domain))
                                               (member (list domain (plist-get c :path) (plist-get c :name)) wide))
                                           t)
                                :scheme (if secure "https" "http"))))
                      ;; Without an expiry a cookie is meant to be forgotten.
                      (seq-filter (lambda (c) (plist-get c :expiry)) (plist-get capture :cookies))))
         (storage (cl-remove origin (plist-get vault :storage)
                             :key (lambda (s) (plist-get s :origin)) :test #'equal)))
    ;; A page on this machine may see secure cookies without https.
    (setq kept (let ((keys (mapcar key new))) (seq-remove (lambda (c) (member (funcall key c) keys)) kept)))
    (list :cookies (append new kept)
          :storage (seq-take (if (plist-get capture :items)
                                 (cons (list :origin origin :items (plist-get capture :items)) storage)
                               storage)
                             200))))

(defun ladybug--vectors (object)
  "Turn the lists of plists in OBJECT into vectors for `json-serialize'."
  (cond ((and (consp object) (keywordp (car object)))
         (cl-loop for (k v) on object by #'cddr
                  append (list k (cond ((and (null v) (memq k '(:cookies :storage :items))) [])
                                       ((null v) :false)
                                       (t (ladybug--vectors v))))))
        ((consp object) (vconcat (mapcar #'ladybug--vectors object)))
        (t object)))

(defun ladybug--vault-save ()
  "Write what was captured.  Merge, as another Emacs may have saved too."
  (when ladybug--save-timer (cancel-timer ladybug--save-timer) (setq ladybug--save-timer nil))
  (when ladybug--captures
    (let* ((vault (seq-reduce
                   (lambda (vault capture)
                     (if-let* ((delta (plist-get capture :delta))) (ladybug--vault-apply vault delta)
                       (ladybug--vault-merge vault capture)))
                   (reverse ladybug--captures) (ladybug--vault-read)))
           (file (ladybug--vault-file))
           (coding-system-for-write 'binary)
           (write-region-inhibit-fsync nil) temp)
      (with-file-modes #o600
        (setq temp (make-temp-file (concat file ".")))
        (write-region (ladybug--json (ladybug--vectors vault)) nil temp nil 'silent)
        (rename-file temp file t))
      (setq ladybug--captures nil))))

(defun ladybug--capture (&optional callback)
  "Remember the cookies and storage visible to this buffer's page.
Then call CALLBACK with those cookies, including short-lived ones."
  (when-let* ((origin (ladybug--origin ladybug--url)))
    (let ((path (let ((p (url-filename (url-generic-parse-url (ladybug--no-fragment ladybug--url)))))
                  (if (string-empty-p p) "/" (car (split-string p "?")))))
          cookies)
      (ladybug--request
       ladybug--tab "GET" "/cookie" nil
       (lambda (value err)
         (unless err
           (setq cookies value)
           (ladybug--run "storage" nil
                         (lambda (value err)
                           ;; Ignore a page that has moved on meanwhile.
                           (when (and (not err) (equal (plist-get value :origin) origin))
                             (setq ladybug--unrestored
                                   (cl-delete origin ladybug--unrestored :key #'car :test #'equal))
                             (push (list :origin origin :path path :cookies cookies
                                         :items (plist-get value :items))
                                   ladybug--captures)
                             (unless ladybug--save-timer
                               (setq ladybug--save-timer (run-at-time 3 nil #'ladybug--vault-save))))
                           (when callback (funcall callback cookies))))))))))

(defun ladybug--prepare-restore ()
  "Queue the saved logins; return the file for --resource-map, or nil."
  (let ((vault (ladybug--vault-read)) (table (make-hash-table :test #'equal)))
    (dolist (cookie (plist-get vault :cookies))
      (push cookie (car (or (gethash (format "%s://%s" (plist-get cookie :scheme) (plist-get cookie :domain)) table)
                            (puthash (format "%s://%s" (plist-get cookie :scheme) (plist-get cookie :domain))
                                     (list nil nil) table)))))
    (dolist (entry (plist-get vault :storage))
      (let ((origin (plist-get entry :origin)))
        (setf (cadr (or (gethash origin table) (puthash origin (list nil nil) table)))
              (plist-get entry :items))))
    (setq ladybug--unrestored nil)
    (maphash (lambda (origin data) (push (cons origin data) ladybug--unrestored)) table)
    (when ladybug--unrestored
      (let ((blank (expand-file-name "ladybug-blank.html" ladybug-profile-directory))
            (map (expand-file-name "ladybug-map.json" ladybug-profile-directory))
            (coding-system-for-write 'binary))
        (with-file-modes #o600
          (write-region "<!doctype html><title></title>" nil blank nil 'silent)
          (write-region (ladybug--json
                         (list :substitutions
                               (vconcat (mapcar (lambda (entry)
                                                  (list :url (concat (car entry) ladybug--blank-path) :file blank
                                                        :content_type "text/html" :status_code 200))
                                                ladybug--unrestored))))
                        nil map nil 'silent))
        map))))

(defun ladybug--restore (entry callback)
  "Give the engine the saved login ENTRY, then call CALLBACK."
  (pcase-let ((`(,origin ,cookies ,items ,gone ,gone-items) entry)
              (tab ladybug--keeper) (deadline (+ (float-time) 8)))
    (setq ladybug--unrestored (delq entry ladybug--unrestored)
          ladybug--restoring t)
    (cl-labels
        ((done () (setq ladybug--restoring nil) (funcall callback))
         (probe (&rest _)
           (ladybug--enqueue
            tab "POST" "/execute/sync"
            (ladybug--json
             (list :script "if (location.origin !== arguments[0]) return false;
try { for (const k of arguments[2]) localStorage.removeItem(k) } catch {}
for (const [k, v] of arguments[1]) try { localStorage.setItem(k, v) } catch {}
return true"
                   :args (vector origin (vconcat (mapcar #'vconcat items)) (vconcat gone-items))))
            (lambda (value _)
              (cond ((eq value t) (drop gone))
                    ((< (float-time) deadline) (run-at-time 0.01 nil #'probe))
                    (t (done))))))
         (drop (names)
           (if (null names) (next cookies)
             (ladybug--enqueue tab "DELETE" (concat "/cookie/" (url-hexify-string (car names))) nil
                               (lambda (&rest _) (drop (cdr names))))))
         (next (rest)
           (if (null rest) (done)
             (let ((c (car rest)))
               (ladybug--enqueue
                tab "POST" "/cookie"
                (ladybug--json
                 (list :cookie
                       (append
                        (cl-loop for k in '(:name :value :path :expiry)
                                 when (plist-get c k) append (list k (plist-get c k)))
                        (list :secure (if (plist-get c :secure) t :false)
                              :httpOnly (if (plist-get c :httpOnly) t :false))
                        (when (member (plist-get c :sameSite) '("None" "Lax" "Strict"))
                          (list :sameSite (plist-get c :sameSite)))
                        (when (plist-get c :wide) (list :domain (plist-get c :domain))))))
                (lambda (&rest _) (next (cdr rest))))))))
      (ladybug--enqueue tab "POST" "/url" (ladybug--json (list :url (concat origin ladybug--blank-path)))
                        #'probe))))

(defun ladybug--restore-for (url callback)
  "Restore the logins that may matter to URL, then call CALLBACK."
  (let* ((wanted (ladybug--site (ladybug--url-host url)))
         (entry (seq-find (lambda (e) (equal wanted (ladybug--site (ladybug--url-host (car e)))))
                          ladybug--unrestored)))
    (cond (ladybug--restoring         ; perhaps this very site
           (run-at-time 0.01 nil #'ladybug--restore-for url callback))
          (entry (ladybug--restore entry (lambda () (ladybug--restore-for url callback))))
          (t (funcall callback)))))

(defun ladybug-forget-site ()
  "Log out of this site: delete its cookies and storage, saved ones too."
  (interactive)
  (ladybug--needs-page)
  (ladybug--request ladybug--tab "DELETE" "/cookie" nil
                    (lambda (&rest _)
                      (ladybug--run "forget" nil
                                    (lambda (&rest _)
                                      (ladybug--capture)
                                      (message "Forgot %s" (ladybug--host ladybug--url)))))))

;;;; Loading

(defun ladybug--resolve (input)
  "Turn INPUT into a URL: as is, with a scheme added, or as a search."
  (let ((input (string-trim input)))
    (cond
     ((string-match-p "\\`\\(https?\\|file\\|data\\|about\\):" input) input)
     ((string-match-p "\\`\\(localhost\\|[0-9]+\\(\\.[0-9]+\\)\\{3\\}\\)\\(:[0-9]+\\)?\\(/\\|\\'\\)" input)
      (concat "http://" input))
     ((string-match-p "\\`[^][:space:]/?]+\\.[[:alpha:]][[:alnum:]-]+\\(:[0-9]+\\)?\\([/?#]\\S-*\\)?\\'" input)
      (concat "https://" input))
     (t (format ladybug-search-url (url-hexify-string input))))))

(defun ladybug--read-url (prompt)
  (let* ((visited (mapcar (lambda (v) (cons (truncate-string-to-width
                                             (format "%s  %s" (cdr v) (car v)) 160)
                                            (cdr v)))
                          ladybug--visited))
         (here (thing-at-point 'url t))
         (input (completing-read prompt
                                 (lambda (string pred action)
                                   (if (eq action 'metadata)
                                       '(metadata (category . ladybug-page) (display-sort-function . identity))
                                     (complete-with-action action visited string pred)))
                                 nil nil nil 'ladybug-url-history here)))
    (when (string-empty-p input) (user-error "Nothing to open"))
    (or (cdr (assoc input visited)) (ladybug--resolve input))))

(defun ladybug--new-buffer (&optional tab)
  "Make a buffer for TAB, or for a tab yet to be opened."
  (when ladybug--shutdown-timer
    (cancel-timer ladybug--shutdown-timer)
    (setq ladybug--shutdown-timer nil))
  (let ((buffer (generate-new-buffer "*ladybug*")))
    (with-current-buffer buffer
      (ladybug-mode)
      (setq ladybug--tab tab))
    buffer))

;;;###autoload
(defun ladybug (url &optional new)
  "Browse URL, or search the web for it.
Reuse the current ladybug buffer unless NEW (the prefix argument)."
  (interactive (list (ladybug--read-url "Open or search: ") current-prefix-arg))
  (let ((buffer (if (and (derived-mode-p 'ladybug-mode) (not new))
                    (current-buffer)
                  (ladybug--new-buffer))))
    (pop-to-buffer-same-window buffer)
    (ladybug--load (ladybug--resolve url))
    buffer))

(defun ladybug-new (url)
  "Browse URL in a new buffer."
  (interactive (list (ladybug--read-url "Open in new buffer: ")))
  (ladybug url t))

;;;###autoload
(defun ladybug-browse-url (url &rest _)
  "Browse URL in a new buffer; for `browse-url-browser-function'.
Links that belong to another program, such as tel:, go to the desktop."
  (interactive (browse-url-interactive-arg "URL: "))
  (if (let ((case-fold-search t))
        (and (string-match-p "\\`[a-z][a-z0-9+-]*:" url)
             (not (string-match-p "\\`\\(?:https?\\|file\\|data\\|about\\|localhost\\):" url))))
      (browse-url-default-browser url)
    (ladybug url t)))

(defun ladybug--with-tab (callback)
  "Call CALLBACK once this buffer has an engine tab."
  (if (and ladybug--tab (ladybug--live-p))
      (funcall callback)
    (ladybug--busy (if (ladybug--live-p) "Opening" "Starting the engine"))
    (ladybug--request nil "POST" "/window/new" (ladybug--json '(:type "tab"))
                      (lambda (value err)
                        (if err (ladybug--idle (plist-get err :message))
                          (setq ladybug--tab (plist-get value :handle))
                          (funcall callback))))))

(defun ladybug--remember-position ()
  (when ladybug--url
    (setf (alist-get ladybug--url ladybug--positions nil nil #'equal) (point))))

(defun ladybug--load (url)
  "Navigate this buffer to URL."
  (ladybug--remember-position)
  (setq ladybug--restore nil ladybug--message nil ladybug--target url)
  (unless ladybug--page
    (setq ladybug--url url)
    (with-silent-modifications          ; better than a void
      (erase-buffer)
      (insert (propertize (ladybug--sanitize url) 'face 'ladybug-meta) "\n")))
  (ladybug--busy (ladybug--awaiting url))
  (ladybug--with-tab
   (lambda ()
     (let ((buffer (current-buffer)))
       (ladybug--restore-for
        url (lambda ()
              (when (buffer-live-p buffer)
                (with-current-buffer buffer (ladybug--navigate url)))))))))

(defun ladybug--awaiting (url)
  (concat "Waiting for " (ladybug--host url)))

(defun ladybug--navigate (url)
  "Send this buffer's tab to URL and watch it arrive."
  (ladybug--run "status" nil
                (lambda (before _)
                  (let ((old (and before (plist-get (ladybug--parse before) :doc))))
                    (ladybug--request ladybug--tab "POST" "/url" (ladybug--json (list :url url))
                                      (lambda (_ err)
                                        (cond (err (ladybug--idle (plist-get err :message)))
                                              ;; Only the fragment differs, so that loaded nothing.
                                              ((and (string-search "#" url)
                                                    (equal (ladybug--no-fragment url) (ladybug--no-fragment ladybug--url)))
                                               (ladybug--request ladybug--tab "POST" "/refresh" "{}"
                                                                 (lambda (&rest _) (ladybug--watch 'document old))))
                                              (t (ladybug--watch 'document old)))))))))

(defun ladybug--watch (expect old)
  "Follow the tab until it settles, drawing as content arrives.
EXPECT is what the preceding action should cause: `document', a new
document replacing the one identified by OLD; `page', a new document or a
changed URL; `travel', the same but soon, as there may be no history; or
`change', possibly nothing at all."
  (let* ((serial (cl-incf ladybug--watch)) (buffer (current-buffer))
         (start (float-time)) (url ladybug--url) (drawn nil) (errors 0) (arrived nil))
    (setq ladybug--message nil)
    (ladybug--busy (cond ((eq expect 'change) "Working")
                         (ladybug--target (ladybug--awaiting ladybug--target))
                         (t (ladybug--awaiting ladybug--url))))
    (cl-labels
        ((again (delay)
           (run-at-time delay nil
                        (lambda ()
                          (when (buffer-live-p buffer)
                            (with-current-buffer buffer
                              (when (= serial ladybug--watch) (tick)))))))
         (tick ()
           (ladybug--run "status" nil
                         (lambda (value err)
                           (when (= serial ladybug--watch)
                             (if (or err (null value)) (trouble err)
                               (setq errors 0)
                               (step (ladybug--parse value)))))))
         (trouble (err)
           ;; Scripts fail briefly while one document replaces another.
           (if (< (cl-incf errors) 12) (again 0.25)
             (ladybug--idle (or (plist-get err :message) "The page does not respond"))))
         (step (status)
           (let* ((elapsed (- (float-time) start))
                  (new (not (equal (plist-get status :doc) old)))
                  (moved (not (equal (plist-get status :url) url)))
                  (quiet (/ (plist-get status :quiet) 1000.0))
                  (stirred (> (or (plist-get status :changes) 0) 0))
                  (complete (equal (plist-get status :ready) "complete"))
                  (due (pcase expect
                         ('document new)
                         ((or 'page 'travel) (or new moved (and stirred (> elapsed 3))))
                         (_ (or new stirred (> elapsed 0.4))))))
             (when (and due (not arrived)) (setq arrived elapsed))
             (when (and due (or new moved))
               (ladybug--busy (if drawn "Finishing" "Loading")))
             (cond
              ((not due)
               (if (< elapsed (pcase expect ('document 40) ('travel 4) (_ 15)))
                   (again (cond ((< elapsed 0.3) 0.03) ((< elapsed 2) 0.1) (t 0.3)))
                 (ladybug--idle (if (eq expect 'travel) "No further history"
                                  "No new page arrived; d downloads the link at point"))
                 (ladybug--extract nil)))
              ((or (and complete (> quiet 0.5)) (> (- elapsed arrived) 9))
               (ladybug--extract
                (lambda (page)
                  (when (= serial ladybug--watch)
                    (if (and (zerop (or (plist-get page :size) 0)) (< (- elapsed arrived) 8))
                        (again 0.4)     ; an application still starting up
                      (ladybug--loaded)
                      (unless (plist-get page :main) (ladybug--render)) ; say so
                      (ladybug--adopt-popups)
                      (ladybug--capture)
                      ;; Once more, for whatever trickles in late.
                      (run-at-time 2.5 nil
                                   (lambda ()
                                     (when (buffer-live-p buffer)
                                       (with-current-buffer buffer
                                         (when (= serial ladybug--watch)
                                           (ladybug--extract nil)))))))))))
              ((and (not (equal (plist-get status :ready) "loading"))
                    (or (not drawn)
                        ;; Effects of a click should show promptly.
                        (> (- elapsed drawn) (if (or new moved) 1.5 0.5))))
               (setq drawn elapsed)
               (ladybug--extract (lambda (_) (again 0.2))))
              (t (again 0.15))))))
      (tick))))

(defun ladybug--extract (callback)
  "Fetch the page model, draw it if it changed, and call CALLBACK with it."
  (ladybug--run
   "extract" (list :article (if ladybug--article t :false))
   (lambda (value err)
     (let* ((reply (and value (ladybug--parse value)))
            (page (plist-get reply :page))
            (failed (plist-get reply :failed))
            (body (and value (string-search "\"page\":" value)))
            (raw (and body (substring value body))))
       (cond
        (err (setq ladybug--message (plist-get err :message)))
        ((and failed (not (string-empty-p failed)))
         (when ladybug--target (setq ladybug--url ladybug--target))
         (setq ladybug--message "Load failed" ladybug--raw nil
               ladybug--doc (plist-get reply :doc)
               failed (string-remove-suffix " Show details Try again" failed)
               ladybug--page (list :title "This page did not load" :size 1
                                   :main (list (list :t "p" :c (list failed)))))
         (ladybug--render t))
        (page
         (let* ((url (plist-get reply :url))
                (fresh (not (and (equal (plist-get reply :doc) ladybug--doc)
                                 (equal (ladybug--no-fragment url)
                                        (ladybug--no-fragment ladybug--url))))))
           (setq ladybug--url url ladybug--doc (plist-get reply :doc))
           (when (or fresh (not (equal raw ladybug--raw)))
             (setq ladybug--page page ladybug--raw raw)
             (ladybug--rename)
             (ladybug--render fresh)
             (when fresh (ladybug--visit))))))
       (force-mode-line-update)
       (when callback (funcall callback page))))))

(defun ladybug--no-fragment (url)
  (car (split-string (or url "") "#")))

(defun ladybug--rename ()
  (let ((title (truncate-string-to-width
                (ladybug--sanitize (string-replace "\n" " " (or (plist-get ladybug--page :title) ""))) 50 nil nil "…")))
    (rename-buffer (format "*ladybug: %s*" title) t)))

(defun ladybug--visit ()
  "Note the page as visited and move to where reading should start."
  (setq ladybug--visited
        (seq-take (cons (cons (plist-get ladybug--page :title) ladybug--url)
                        (cl-delete ladybug--url ladybug--visited :key #'cdr :test #'equal))
                  500))
  (let ((position (and ladybug--restore (alist-get ladybug--url ladybug--positions nil nil #'equal)))
        (fragment (cadr (split-string ladybug--url "#"))))
    (setq ladybug--restore nil)
    (cond (position (ladybug--goto (min position (point-max))))
          (fragment (ladybug--goto-id (url-unhex-string fragment))))))

(defun ladybug--goto (position)
  (goto-char position)
  (dolist (window (get-buffer-window-list nil nil t))
    (set-window-point window position)))

(defun ladybug--goto-id (id)
  "Move to the block that page fragment ID names; nil if there is none."
  (let ((position (point-min)) found)
    (while (and position (not found))
      (if (member id (get-text-property position 'ladybug-ids))
          (setq found position)
        (setq position (next-single-property-change position 'ladybug-ids))))
    (when found
      (ladybug--goto found)
      (dolist (window (get-buffer-window-list nil nil t))
        (set-window-start window found))
      t)))

(defun ladybug--adopt-popups ()
  "Give buffers to tabs the page opened by itself."
  (ladybug--request
   ladybug--tab "GET" "/window/handles" nil
   (lambda (handles _)
     (let ((known (cons ladybug--keeper
                        (mapcar (lambda (b) (buffer-local-value 'ladybug--tab b)) (ladybug--buffers)))))
       (dolist (handle handles)
         ;; A buffer still waiting for its tab may be the owner.
         (unless (or (member handle known) (memq nil known))
           (let ((buffer (ladybug--new-buffer handle)))
             (with-current-buffer buffer (ladybug--watch 'document nil))
             (message "The page opened %s" (buffer-name buffer)))))))))

;;;; Drawing

(defvar ladybug--indent "" "Prefix of each line being drawn.")
(defvar ladybug--first nil "Prefix for the next line only, such as a bullet.")
(defvar ladybug--columns 80)
(defvar ladybug--label-width 0 "Width that labels of neighbouring fields share.")

(defvar-keymap ladybug--mouse-map
  "<mouse-2>" #'ladybug-act-mouse)

(defun ladybug--active (string item face)
  "Make STRING an activatable ITEM with FACE."
  (add-face-text-property 0 (length string) face t string)
  (add-text-properties 0 (length string)
                       (list 'ladybug-item item 'mouse-face 'highlight 'follow-link t
                             'keymap ladybug--mouse-map
                             'help-echo (or (plist-get item :href) (plist-get item :label)))
                       string)
  string)

(defun ladybug--inline (content)
  "Render inline CONTENT to a propertized string."
  (mapconcat
   (lambda (part)
     (cond
      ((stringp part) (ladybug--sanitize part))
      ((plist-get part :field) (ladybug--field-string (plist-get part :field)))
      ((plist-get part :btn)
       (if ladybug--article ""
         (let ((label (ladybug--sanitize (plist-get part :x))))
           (ladybug--active
            (pcase (plist-get part :open)
              (1 (concat "▾ " label))
              (0 (concat "▸ " label))
              (_ (format (if (plist-get part :on) "[*%s]" "[%s]") label)))
            (list :type 'button :ref (plist-get part :btn) :label label)
            (if (plist-get part :disabled) 'ladybug-meta 'ladybug-button)))))
      (t
       (let ((string (ladybug--sanitize (plist-get part :x))) faces)
         (when (plist-get part :b) (push 'bold faces))
         (when (plist-get part :i) (push 'italic faces))
         (when (plist-get part :s) (push '(:strike-through t) faces))
         (when (plist-get part :c) (push 'ladybug-code faces))
         (when faces (add-face-text-property 0 (length string) faces nil string))
         (if (plist-get part :ref)
             (ladybug--active string
                              (list :type 'link :ref (plist-get part :ref) :href (plist-get part :href))
                              (if (plist-get part :dim) 'default 'ladybug-link))
           string)))))
   content ""))

(defun ladybug--fill (string width)
  "Break STRING into a list of lines of at most WIDTH columns."
  (mapcan
   (lambda (paragraph)
     (if (<= (string-width paragraph) width)
         (list (string-trim paragraph))
       (with-temp-buffer
         (insert (string-trim paragraph))
         (let ((fill-column (max 10 width)) (left-margin 0)
               (sentence-end-double-space nil) (colon-double-space nil)
               (adaptive-fill-mode nil) (fill-prefix nil) (indent-tabs-mode nil)
               (fill-nobreak-predicate nil))
           (fill-region-as-paragraph (point-min) (point-max) nil t))
         (split-string (string-trim-right (buffer-string)) "\n"))))
   (split-string string "\n")))

(defvar ladybug--prose-frame nil
  "While drawing, the frame prose is measured for; nil for the default font.")
(defvar ladybug--widths (make-hash-table :test #'equal)
  "Face to a table of words to their width in pixels.")
(defvar ladybug--widths-fonts nil "The fonts `ladybug--widths' holds for.")

(defun ladybug--prose-setup (window)
  "Prepare to draw prose for WINDOW; return its frame if it is proportional."
  (let ((frame (if window (window-frame window) (selected-frame))))
    (when (and ladybug-proportional (display-graphic-p frame))
      (let ((fonts (cons frame (mapcar (lambda (face) (face-font face frame))
                                       '(default ladybug-prose ladybug-title ladybug-h1 ladybug-h2 ladybug-code)))))
        (unless (equal fonts ladybug--widths-fonts)
          (clrhash ladybug--widths)
          (setq ladybug--widths-fonts fonts)))
      frame)))

(defun ladybug--pixels (string start end)
  "Width in pixels of STRING between START and END."
  (let ((total 0))
    (while (< start end)
      (let* ((stop (next-single-property-change start 'face string end))
             (face (get-text-property start 'face string))
             (words (or (gethash face ladybug--widths)
                        (puthash face (make-hash-table :test #'equal) ladybug--widths)))
             (word (substring-no-properties string start stop)))
        (cl-incf total (or (gethash word words)
                           (puthash word
                                    (with-selected-frame ladybug--prose-frame
                                      (string-pixel-width (propertize word 'face face)))
                                    words)))
        (setq start stop)))
    total))

(defun ladybug--fill-pixels (string limit)
  "Break STRING, without newlines, into lines at most LIMIT pixels wide."
  (let ((size (length string)) (position 0) (line 0) (end 0) (x 0) lines)
    (while (< position size)
      (let* ((space (string-match "[ \t]*" string position))
             (start (match-end 0))
             (stop (cond ((>= start size) size)
                         ;; Scripts without spaces may break after any letter.
                         ((aref (char-category-set (aref string start)) ?|) (1+ start))
                         (t (or (string-match "[ \t]\\|\\c|" string (1+ start)) size))))
             (gap (if (= line end) 0 (ladybug--pixels string space start)))
             (width (ladybug--pixels string start stop)))
        (if (and (> end line) (> (+ x gap width) limit))
            (progn (push (substring string line end) lines)
                   (setq line start x width))
          (when (= line end) (setq line start))
          (cl-incf x (+ gap width)))
        (setq end stop position stop)))
    (nreverse (cons (string-trim-right (substring string line end)) lines))))

(defun ladybug--prose (string &optional scale)
  "Break STRING, running text, into lines that fit the page.
SCALE is how much larger than the default its font is."
  (if (not ladybug--prose-frame)
      (ladybug--fill string (round (ladybug--width) (or scale 1)))
    (let ((position 0) (size (length string))
          (limit (* (ladybug--width) (frame-char-width ladybug--prose-frame))))
      (while (< position size)
        (let ((next (next-single-property-change position 'face string size)))
          (unless (memq 'ladybug-code (ensure-list (get-text-property position 'face string)))
            (add-face-text-property position next 'ladybug-prose t string))
          (setq position next)))
      (mapcan (lambda (paragraph) (ladybug--fill-pixels (string-trim paragraph) limit))
              (split-string string "\n")))))

(defun ladybug--width ()
  (max 12 (- ladybug--columns (string-width ladybug--indent))))

(defun ladybug--line (string)
  "Insert STRING as one line below the current prefix."
  (insert (or ladybug--first ladybug--indent) string "\n")
  (setq ladybug--first nil))

(defun ladybug--gap ()
  "Leave a blank line, unless a bullet waits or nothing precedes."
  (unless (or ladybug--first (bobp)
              ;; A quote bar alone counts as blank too.
              (save-excursion (forward-line -1) (looking-at-p "[┃ ]*$")))
    (insert (string-trim-right ladybug--indent) "\n")))

(defun ladybug--paragraph (string)
  (mapc #'ladybug--line (ladybug--fill string (ladybug--width))))

(defmacro ladybug--indented (more &rest body)
  "Draw BODY with MORE added to the line prefix."
  (declare (indent 1))
  `(let ((ladybug--indent (concat ladybug--indent ,more))) ,@body))

(defun ladybug--compact-p (block)
  "Non-nil if BLOCK needs no blank line next to its own kind."
  (equal (plist-get block :t) "field"))

(defun ladybug--blocks (blocks &optional tight)
  "Draw BLOCKS; TIGHT omits the blank lines between them."
  (let ((ladybug--label-width
         (cl-loop for b in blocks
                  when (and (ladybug--compact-p b)
                            (not (member (plist-get b :kind) '("checkbox" "radio"))))
                  maximize (min 28 (string-width (or (plist-get b :label) "")))))
        previous)
    (dolist (block blocks)
      (unless (or tight (and previous (ladybug--compact-p previous) (ladybug--compact-p block)))
        (ladybug--gap))
      (let ((start (point)))
        (ladybug--block block)
        (when (and (plist-get block :ids) (< start (point)))
          (put-text-property start (1+ start) 'ladybug-ids (plist-get block :ids))))
      (setq previous block))))

(defun ladybug--block (block)
  "Draw BLOCK, ending at the start of a line."
  (pcase (plist-get block :t)
    ("p" (let ((text (ladybug--inline (plist-get block :c))))
           (unless (string-blank-p text) (mapc #'ladybug--line (ladybug--prose text)))))
    ("h" (let* ((level (plist-get block :level))
                (text (ladybug--inline (plist-get block :c)))
                (face (cond ((<= level 2) 'ladybug-h1) ((= level 3) 'ladybug-h2) (t 'ladybug-h3)))
                (start (point)))
           (add-face-text-property 0 (length text) face t text)
           (mapc #'ladybug--line (ladybug--prose text (if (<= level 2) 1.25 1.1)))
           (put-text-property start (1+ start) 'ladybug-heading level)))
    ("li" (ladybug--list block))
    ((or "quote" "dd")
     (ladybug--indented (if (equal (plist-get block :t) "dd") "    "
                          (propertize "┃ " 'face 'ladybug-meta))
       (ladybug--blocks (plist-get block :b) (equal (plist-get block :t) "dd"))))
    ("pre" (dolist (line (split-string (ladybug--sanitize (plist-get block :text)) "\n"))
             ;; Code is never refilled; long lines run on.
             (ladybug--line (concat "  " (propertize line 'face 'ladybug-pre)))))
    ("table" (ladybug--table block))
    ("img" (ladybug--image block))
    ("hr" (ladybug--line (propertize (make-string (min 24 (ladybug--width)) ?─) 'face 'ladybug-meta)))
    ("field" (unless ladybug--article (ladybug--paragraph (ladybug--field-string block))))
    ("embed" (ladybug--line
              (ladybug--active
               (format "▶ %s: %s" (capitalize (plist-get block :kind))
                       (let ((label (ladybug--sanitize (or (plist-get block :label) ""))))
                         (if (string-empty-p label) (ladybug--host (plist-get block :url)) label)))
               (list :type 'external :href (plist-get block :url)) 'ladybug-link)))))

(defun ladybug--list (block)
  (let* ((items (plist-get block :items))
         (number (or (plist-get block :start) 1))
         (ordered (plist-get block :ordered))
         (pad (length (number-to-string (+ number (length items)))))
         (tight (seq-every-p (lambda (item)
                               (seq-every-p (lambda (b) (member (plist-get b :t) '("li" "field"))) (cdr item)))
                             items)))
    (dolist (item items)
      (unless tight (ladybug--gap))
      (let* ((bullet (if ordered (concat (string-pad (number-to-string number) pad nil t) ". ") "• "))
             (first (concat (or ladybug--first ladybug--indent) (propertize bullet 'face 'ladybug-meta))))
        (ladybug--indented (make-string (length bullet) ?\s)
          (setq ladybug--first first)
          (ladybug--blocks item tight)
          (setq ladybug--first nil)))
      (cl-incf number))))

(defun ladybug--table (block)
  "Draw a data table: aligned columns, or records if it cannot fit."
  (let* ((rows (mapcar (lambda (row) (mapcar (lambda (c) (string-replace "\n" " " (ladybug--inline c))) row))
                       (plist-get block :rows)))
         (heads (plist-get block :head))
         (count (length (car rows)))
         (space (- (ladybug--width) (* 2 (1- count))))
         (widths (cl-loop for x below count
                          collect (max 1 (cl-loop for row in rows maximize (string-width (nth x row)))))))
    (if (and (> (apply #'+ widths) space) (< (/ space (max 1 count)) 9))
        (let ((names (and heads (nth (car heads) rows))))
          (cl-loop for row in rows for y from 0
                   unless (memq y heads)
                   do (ladybug--gap)
                   (cl-loop for cell in row for x from 0
                            unless (string-blank-p cell)
                            do (ladybug--paragraph
                                (concat (when (and names (not (string-blank-p (nth x names))))
                                          (concat (propertize (substring-no-properties (nth x names)) 'face 'ladybug-label) "  "))
                                        cell)))))
      ;; Take from the widest column until everything fits.
      (let ((excess (- (apply #'+ widths) space)))
        (while (> excess 0)
          (let* ((widest (apply #'max widths))
                 (next (apply #'max 8 (remove widest widths)))
                 (cut (max 1 (min excess (- widest next)))))
            (setf (nth (cl-position widest widths) widths) (- widest cut))
            (cl-decf excess cut))))
      (cl-loop
       for row in rows for y from 0
       do (let* ((cells (cl-loop for cell in row for w in widths collect (ladybug--fill cell w)))
                 (height (apply #'max (mapcar #'length cells))))
            (dotimes (i height)
              (let ((line (string-trim-right
                           (cl-loop for cell in cells for w in widths
                                    concat (string-pad (or (nth i cell) "")
                                                       (+ w 2 (- (length (or (nth i cell) ""))
                                                                 (string-width (or (nth i cell) "")))))))))
                (when (memq y heads) (add-face-text-property 0 (length line) 'bold t line))
                (ladybug--line line)))
            (when (and heads (= y (car (last heads))))
              (ladybug--line (propertize (mapconcat (lambda (w) (make-string w ?─)) widths "  ")
                                         'face 'ladybug-meta))))))))

(defun ladybug--field-string (field)
  "The one way any form control looks."
  (let* ((kind (plist-get field :kind))
         (label (ladybug--sanitize (or (plist-get field :label) "")))
         (value (ladybug--sanitize (or (plist-get field :value) "")))
         (box (pcase kind
                ("checkbox" (if (plist-get field :on) "[x]" "[ ]"))
                ("radio" (if (plist-get field :on) "(•)" "( )")))))
    (concat
     (if box
         (ladybug--active (concat box " " label) (list :type 'field :field field :ref (plist-get field :ref)) 'default)
       (let ((shown (string-replace "\n" " ⏎ " (truncate-string-to-width value 40 nil nil "…"))))
         (concat (propertize (string-pad label (max (length label) (or ladybug--label-width 0)))
                             'face 'ladybug-label)
                 (if (string-empty-p label) "" "  ")
                 (ladybug--active
                  (concat "▏" (string-pad (cond ((not (string-empty-p shown)) shown)
                                                ((equal kind "file") "choose a file")
                                                (t (ladybug--sanitize (or (plist-get field :hint) ""))))
                                          24)
                          (if (equal kind "select") "▾▕" " ▕"))
                  (list :type 'field :field field :ref (plist-get field :ref) :label label)
                  'ladybug-field))))
     (when (plist-get field :required) (propertize " required" 'face 'ladybug-meta))
     (when (plist-get field :error)
       (propertize (concat "  " (ladybug--sanitize (plist-get field :error))) 'face 'ladybug-error)))))

(defconst ladybug--section-names
  '(("nav" . "Navigation") ("aside" . "Sidebar") ("more" . "More on this page") ("footer" . "Footer")))

(defun ladybug--draw-sections ()
  "Draw the folded page regions, always in the same order."
  (pcase-dolist (`(,kind . ,name) ladybug--section-names)
    (when-let* ((parts (seq-filter (lambda (s) (equal (plist-get s :kind) kind))
                                   (plist-get ladybug--page :sections))))
      (let ((open (member kind ladybug--open))
            (links (apply #'+ (mapcar (lambda (s) (plist-get s :links)) parts)))
            (start (point)))
        (when open (ladybug--gap))
        (setq start (point))
        (ladybug--line
         (concat (ladybug--active (concat (if open "▾ " "▸ ") name)
                                  (list :type 'section :kind kind :label name :ref kind) 'ladybug-section)
                 (when (> links 0)
                   (propertize (format "  %d link%s" links (if (= links 1) "" "s")) 'face 'ladybug-meta))))
        (put-text-property start (1+ start) 'ladybug-heading 1)
        (when open
          (ladybug--indented "  "
            (dolist (part parts)
              (unless (string-empty-p (plist-get part :label))
                (ladybug--gap)
                (ladybug--line (propertize (ladybug--sanitize (plist-get part :label)) 'face 'ladybug-label)))
              (ladybug--blocks (plist-get part :blocks)
                               (not (string-empty-p (plist-get part :label))))))
          (ladybug--gap))))))

(defun ladybug--render (&optional fresh)
  "Draw the page model.  Keep point in place unless FRESH."
  (let* ((inhibit-read-only t)
         (window (get-buffer-window nil t))
         (page ladybug--page)
         (ladybug--indent "") (ladybug--first nil)
         (ladybug--prose-frame (ladybug--prose-setup window))
         (ladybug--columns (min ladybug-width (if window (- (window-body-width window) 2) ladybug-width)))
         (spots (unless fresh
                  (mapcar (lambda (w)
                            (list w (ladybug--spot (if w (window-point w) (point)))
                                  (and w (count-screen-lines
                                         (window-start w)
                                         (save-excursion (goto-char (window-point w)) (pos-bol))
                                         nil w))))
                          (or (get-buffer-window-list nil nil t) (list nil))))))
    (ladybug--unmark)
    (with-silent-modifications
      (erase-buffer)
      (mapc #'ladybug--line
            (ladybug--prose (propertize (ladybug--sanitize (or (plist-get page :title) "")) 'face 'ladybug-title)
                            1.5))
      (ladybug--line
       (propertize (ladybug--sanitize
                    (string-join (seq-remove (lambda (s) (or (null s) (string-empty-p s)))
                                             (list (ladybug--host ladybug--url)
                                                   (plist-get page :author) (plist-get page :date)))
                                 " · "))
                   'face 'ladybug-meta))
      (when (plist-get page :dialog)
        (ladybug--gap)
        (ladybug--line (propertize "Dialog" 'face 'ladybug-label))
        (ladybug--indented (propertize "┃ " 'face 'warning)
          (ladybug--blocks (plist-get page :dialog)))
        (insert "\n"))
      (ladybug--blocks (plist-get page :main))
      (when (and (null (plist-get page :main)) (null (plist-get page :dialog)) (not ladybug--loading))
        (ladybug--gap)
        (mapc
         #'ladybug--line
         (ladybug--prose
          (propertize "Nothing readable here. It may be a drawing, a video, or a bot check: S shows a screenshot, & opens the page in the desktop browser."
                      'face 'ladybug-meta))))
      (unless ladybug--article
        (ladybug--gap)
        (ladybug--draw-sections))
      (goto-char (point-min)))
    (if fresh (ladybug--goto (point-min))
      (pcase-dolist (`(,w ,spot ,above) spots)
        (let ((position (ladybug--find-spot spot)))
          (if (not (window-live-p w)) (goto-char position)
            (set-window-point w position)
            (with-selected-window w
              (goto-char position)
              (recenter (min (max 0 above) (1- (window-body-height w)))))))))))

(defun ladybug--spot (position)
  "Describe POSITION so that it can be found after drawing again."
  (save-excursion
    (goto-char position)
    (let ((ref (plist-get (get-text-property (point) 'ladybug-item) :ref)))
      (list ref (buffer-substring-no-properties (pos-bol) (pos-eol))
            (line-number-at-pos) (current-column)))))

(defun ladybug--find-spot (spot)
  "Find SPOT again: the same item, else the same text, else the same line."
  (pcase-let ((`(,ref ,text ,line ,column) spot))
    (save-excursion
      (goto-char (point-min))
      (forward-line (1- line))
      (let ((guess (point)) best)
        (cl-flet ((consider (p) (when (or (null best) (< (abs (- p guess)) (abs (- best guess))))
                                  (setq best p))))
          (when ref
            (let ((p (point-min)))
              (while (setq p (next-single-property-change p 'ladybug-item))
                (when (equal ref (plist-get (get-text-property p 'ladybug-item) :ref)) (consider p)))))
          (unless (or best (string-blank-p text))
            (goto-char (point-min))
            (while (re-search-forward (concat "^" (regexp-quote text) "$") nil t)
              (consider (pos-bol)))
            (when best (goto-char best) (move-to-column column) (setq best (point)))))
        (or best guess)))))

;;;; Images

(defvar ladybug--image-cache (make-hash-table :test #'equal) "URL to image data, or `failed'.")
(defvar ladybug--image-queue nil "Thunks starting further downloads.")
(defvar ladybug--image-active 0)
(defconst ladybug--image-parallel 6)

(defun ladybug--image (block)
  "Draw image BLOCK as a caption line that the picture will cover."
  (let* ((alt (string-replace "\n" " " (ladybug--sanitize (or (plist-get block :alt) ""))))
         (src (plist-get block :src))
         (item (if (plist-get block :ref)
                   (list :type 'link :ref (plist-get block :ref) :href (plist-get block :href))
                 (list :type 'image :href src :ref src)))
         (caption (truncate-string-to-width
                   (concat "▣ " (if (string-empty-p alt) "image" alt)) (ladybug--width) nil nil "…"))
         (text (ladybug--active caption item 'ladybug-meta)))
    (put-text-property 0 (length text) 'ladybug-image src text)
    (let ((start (point)))
      (ladybug--line text)
      (when (and ladybug--show-images (display-images-p))
        (let ((data (gethash src ladybug--image-cache)))
          (cond ((eq data 'failed))
                (data (ladybug--show-image src data start (point)))
                (t (ladybug--fetch-image src))))))))

(defun ladybug--show-image (src data start end)
  "Cover the captions of SRC between START and END with image DATA."
  (when-let* ((image (ignore-errors
                       (create-image data nil t :scale 1 :ascent 'center
                                     :max-width (car ladybug-image-max-size)
                                     :max-height (cdr ladybug-image-max-size)))))
    (with-silent-modifications
      (save-excursion
        (goto-char start)
        (while (< (point) end)
          (let ((next (next-single-property-change (point) 'ladybug-image nil end)))
            (when (equal src (get-text-property (point) 'ladybug-image))
              (put-text-property (point) next 'display image))
            (goto-char next)))))))

(defun ladybug--image-arrived (buffer src data)
  (when (> (hash-table-count ladybug--image-cache) 300) (clrhash ladybug--image-cache))
  (puthash src (if (and data (image-type-from-data data)) data 'failed) ladybug--image-cache)
  (when (and (buffer-live-p buffer) (stringp (gethash src ladybug--image-cache)))
    (with-current-buffer buffer
      (when ladybug--show-images
        (ladybug--show-image src data (point-min) (point-max))))))

(defun ladybug--fetch-image (src)
  "Get SRC in the background and show it in this buffer."
  (let ((buffer (current-buffer))
        (referer (concat (replace-regexp-in-string "\\`\\(https?://[^/]+\\).*" "\\1" (or ladybug--url "")) "/")))
    (cond
     ((string-match "\\`data:image/[^,]*;base64," src)
      (let ((data (ignore-errors (base64-decode-string (url-unhex-string (substring src (match-end 0)))))))
        (run-at-time 0 nil #'ladybug--image-arrived buffer src data)))
     ((string-match-p "\\`https?://" src)
      (setq ladybug--image-queue
            (append ladybug--image-queue
                    (list (lambda ()
                            (if (and (buffer-live-p buffer) (not (gethash src ladybug--image-cache)))
                                (ladybug--curl (list "--max-time" "20" "--max-filesize" "10000000"
                                                     "-H" "Accept: image/webp,image/png,image/svg+xml,image/*;q=0.8"
                                                     "-e" referer "--url" src)
                                               nil
                                               (lambda (ok data)
                                                 (cl-decf ladybug--image-active)
                                                 (ladybug--image-arrived buffer src (and ok data))
                                                 (ladybug--pump-images)))
                              (cl-decf ladybug--image-active)
                              (ladybug--pump-images))))))
      (ladybug--pump-images)))))

(defun ladybug--pump-images ()
  (while (and ladybug--image-queue (< ladybug--image-active ladybug--image-parallel))
    (cl-incf ladybug--image-active)
    (funcall (pop ladybug--image-queue))))

(defun ladybug--curl (args config callback)
  "Run curl with ARGS, feeding it CONFIG on standard input.
CALLBACK gets success and the output as a unibyte string."
  (let* ((buffer (generate-new-buffer " *ladybug-curl*" t))
         (proc (make-process
                :name "ladybug-curl" :buffer buffer :noquery t :connection-type 'pipe
                :coding 'binary :stderr nil
                :command `("curl" "-q" "-fsSLg" "--proto" "=http,https" "-A" ,ladybug--agent
                           ,@(when config '("-K" "-")) ,@args)
                :sentinel (lambda (proc _)
                            (unless (process-live-p proc)
                              (let ((ok (zerop (process-exit-status proc)))
                                    (data (with-current-buffer buffer (buffer-string))))
                                (kill-buffer buffer)
                                (funcall callback ok data)))))))
    (with-current-buffer buffer (set-buffer-multibyte nil))
    (when config
      (process-send-string proc config)
      (process-send-eof proc))))

;;;; Acting on things

(defun ladybug--item ()
  (or (get-text-property (point) 'ladybug-item)
      (and (eolp) (not (bolp)) (get-text-property (1- (point)) 'ladybug-item))))

(defconst ladybug--file-regexp
  "\\.\\(pdf\\|epub\\|zip\\|gz\\|tgz\\|xz\\|bz2\\|zst\\|7z\\|rar\\|iso\\|dmg\\|exe\\|msi\\|deb\\|rpm\\|jar\\|apk\\|mp3\\|flac\\|docx?\\|xlsx?\\|pptx?\\)\\'")

(defun ladybug--file-url-p (url)
  (let ((case-fold-search t))
    (string-match-p ladybug--file-regexp (car (split-string url "[?#]")))))

(defun ladybug-act (&optional new)
  "Do the obvious thing with the item at point.
Follow a link (in a NEW buffer with a prefix argument), press a button,
edit a field, or fold a section."
  (interactive "P")
  (let* ((item (or (ladybug--item) (user-error "Nothing to act on here")))
         (href (plist-get item :href)))
    (pcase (plist-get item :type)
      ('section (ladybug--toggle-section (plist-get item :kind)))
      ('button (ladybug--click item 'change))
      ('field (ladybug--edit (plist-get item :field)))
      ('image (ladybug href new))
      ('external (if (string-match-p "\\`https?:" href) (ladybug href new)
                   (user-error "Cannot open %s" href)))
      ('link
       (cond
        ((null href) (ladybug--click item 'change))
        ((string-prefix-p "mailto:" href) (browse-url-mail href))
        ((not (string-match-p "\\`\\(https?\\|javascript\\|blob\\|file\\|data\\|about\\):" href))
         (user-error "Not opening %s" (ladybug--sanitize href)))
        ((and new (string-match-p "\\`https?:" href)) (ladybug href t))
        ((and (string-search "#" href)
              (equal (ladybug--no-fragment href) (ladybug--no-fragment ladybug--url))
              (progn (push-mark nil t)
                     (ladybug--goto-id (url-unhex-string (cadr (split-string href "#")))))))
        ((and (string-match-p "\\`https?:" href) (ladybug--file-url-p href)
              (y-or-n-p (format "Download %s? " (file-name-nondirectory (car (split-string href "[?#]"))))))
         (ladybug-download href))
        (t (ladybug--click item (if (string-match-p "\\`https?:" href) 'page 'change))))))))

(defun ladybug-act-mouse (event)
  "Act on the item clicked in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (ladybug-act))

(defun ladybug-act-new ()
  "Follow the link at point in a new buffer."
  (interactive)
  (ladybug-act t))

(defun ladybug--needs-page ()
  "Signal an error, or reload, if the engine no longer holds this page."
  (unless (and ladybug--tab (ladybug--live-p))
    (if ladybug--url (progn (ladybug--load ladybug--url)
                            (user-error "The engine was restarted; reloading"))
      (user-error "No page here"))))

(defun ladybug--perform (op arg expect &optional href)
  "Run OP with ARG and watch for EXPECT.
If the element is gone from the page, go to HREF or draw again."
  (ladybug--needs-page)
  (ladybug--remember-position)
  (setq ladybug--message nil ladybug--target href)
  (ladybug--mark-item (plist-get arg :ref))
  (ladybug--busy (if (and (eq expect 'page) href) (ladybug--awaiting href) "Working"))
  (let ((old ladybug--doc))
    (ladybug--run op arg
                  (lambda (value err)
                    (cond (err (ladybug--idle (plist-get err :message)))
                          ((plist-get value :invalid)
                           (ladybug--watch 'change old)
                           (message "Not sent. %s" (ladybug--sanitize (plist-get value :invalid))))
                          ((plist-get value :gone)
                           (if (and href (string-match-p "\\`https?:" href)) (ladybug--load href)
                             (message "That changed on the page; showing the current state")
                             (ladybug--watch 'change old)))
                          (t (ladybug--watch expect old)))))))

(defun ladybug--click (item expect)
  (ladybug--perform "click" (list :ref (plist-get item :ref)) expect (plist-get item :href)))

(defun ladybug--edit (field)
  "Ask for a new value for FIELD and put it in the page."
  (when (plist-get field :disabled) (user-error "This field is disabled"))
  (let* ((ref (plist-get field :ref)) (kind (plist-get field :kind))
         (value (or (plist-get field :value) "")) (options (plist-get field :options))
         (label (plist-get field :label))
         (prompt (format "%s: " (if (string-empty-p (or label "")) kind (ladybug--sanitize label))))
         (set (lambda (new &optional submit)
                (ladybug--perform "set" (list :ref ref :value new :submit (if submit t :false))
                                  (if submit 'page 'change)))))
    (pcase kind
      ((or "checkbox" "radio") (ladybug--click (list :ref ref) 'change))
      ("select"
       (let* ((multiple (plist-get field :multiple))
              ;; Distinguish options that share a label.
              (names (cl-loop for o in options for i from 0
                              collect (if (cl-find o options :end i :test #'equal) (format "%s <%d>" o i) o)))
              (choice (if multiple (completing-read-multiple prompt names nil t)
                        (list (completing-read prompt names nil t nil nil value)))))
         (ladybug--perform "set" (list :ref ref :indices
                                       (vconcat (delq nil (mapcar (lambda (c) (cl-position c names :test #'equal)) choice))))
                           'change)))
      ("textarea" (ladybug--edit-long prompt value set))
      ("rich" (ladybug--edit-long prompt value set))
      ("password" (funcall set (read-passwd prompt)))
      ("file" (ladybug--upload ref (expand-file-name (read-file-name prompt nil nil t))))
      ("search" (funcall set (read-string prompt value) t))
      (_ (let ((hint (cdr (assoc kind '(("date" . "YYYY-MM-DD") ("time" . "HH:MM") ("month" . "YYYY-MM")
                                        ("week" . "YYYY-Www") ("datetime-local" . "YYYY-MM-DDTHH:MM")
                                        ("color" . "#rrggbb"))))))
           (when hint (setq prompt (format "%s(%s) " prompt hint)))
           (funcall set (if options (completing-read prompt options nil nil value)
                          (read-string prompt value))))))))

(defun ladybug--edit-long (prompt value set)
  "Edit VALUE in a buffer of its own, then call SET."
  (let ((buffer (current-buffer)))
    (string-edit prompt value
                 (lambda (new)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer (funcall set new))))
                 :abort-callback #'ignore)))

(defun ladybug--upload (ref file)
  "Attach FILE to the file input REF."
  (ladybug--needs-page)
  (ladybug--run "element" (list :ref ref)
                (lambda (value err)
                  (let ((id (and (consp value) (cadr value))))
                    (if (or err (not (stringp id))) (message "The file field is gone")
                      (ladybug--request ladybug--tab "POST" (format "/element/%s/value" id)
                                        (ladybug--json (list :text file))
                                        (lambda (_ err)
                                          (if err (message "%s" (plist-get err :message))
                                            (ladybug--watch 'change ladybug--doc)))))))))

(defun ladybug-submit ()
  "Submit the form around the nearest field at or before point."
  (interactive)
  (let ((position (point)) item)
    (cl-flet ((field-at (p) (let ((i (get-text-property p 'ladybug-item)))
                              (and (eq (plist-get i :type) 'field) i))))
      (setq item (field-at position))
      (while (and (not item) (> position (point-min)))
        (setq position (previous-single-property-change position 'ladybug-item nil (point-min))
              item (field-at position)))
      (unless item (user-error "No form field before point"))
      (ladybug--perform "submit" (list :ref (plist-get item :ref)) 'page))))

(defun ladybug-site-search ()
  "Search this site through its own search box."
  (interactive)
  (ladybug--needs-page)
  (ladybug--run "search" nil
                (lambda (value _)
                  (let ((buffer (current-buffer)))
                    (run-at-time
                     0 nil
                     (lambda ()
                       (with-current-buffer buffer
                         (if (not value) (message "No search box on this page")
                           (ladybug--perform "set" (list :ref (plist-get value :ref) :submit t
                                                         :value (read-string (format "Search %s: " (ladybug--host ladybug--url))))
                                             'page)))))))))

(defun ladybug--toggle-section (kind)
  (setq ladybug--open (if (member kind ladybug--open) (remove kind ladybug--open)
                        (cons kind ladybug--open)))
  (ladybug--render))

(defun ladybug-toggle-sections ()
  "Unfold every page region, or fold them all."
  (interactive)
  (setq ladybug--open (unless ladybug--open (mapcar #'car ladybug--section-names)))
  (ladybug--render))

(defun ladybug-toggle-navigation ()
  "Fold or unfold the site navigation and go to it."
  (interactive)
  (unless (seq-some (lambda (s) (equal (plist-get s :kind) "nav")) (plist-get ladybug--page :sections))
    (user-error "This page has no navigation"))
  (ladybug--toggle-section "nav")
  (when (member "nav" ladybug--open)
    (push-mark nil t)
    (goto-char (point-min))
    (while (not (equal (plist-get (get-text-property (point) 'ladybug-item) :kind) "nav"))
      (goto-char (next-single-property-change (point) 'ladybug-item nil (point-max))))))

;;;; Moving around

(defun ladybug--move (direction)
  "Go to the next item in DIRECTION, 1 or -1."
  (let* ((step (if (> direction 0) #'next-single-property-change #'previous-single-property-change))
         (here (plist-get (ladybug--item) :ref)) (position (point)) found)
    (while (and (not found) (setq position (funcall step position 'ladybug-item)))
      (let ((item (get-text-property position 'ladybug-item)))
        (when (and item (not (equal (plist-get item :ref) here)))
          (setq found position))))
    (unless found (user-error "No more items"))
    ;; Land on the start of an item reached from behind.
    (goto-char (if (and (< direction 0) (> found (point-min))
                        (eq (get-text-property (1- found) 'ladybug-item) (get-text-property found 'ladybug-item)))
                   (previous-single-property-change found 'ladybug-item nil (point-min))
                 found))))

(defun ladybug-next () "Go to the next link, button or field." (interactive) (ladybug--move 1))
(defun ladybug-previous () "Go to the previous link, button or field." (interactive) (ladybug--move -1))

(defun ladybug--headings ()
  "Headings of the buffer as (TEXT LEVEL POSITION)."
  (let ((position (point-min)) result)
    (while position
      (when-let* ((level (get-text-property position 'ladybug-heading)))
        (push (list (save-excursion (goto-char position)
                                    (string-trim (buffer-substring-no-properties (pos-bol) (pos-eol))))
                    level position)
              result))
      (setq position (next-single-property-change position 'ladybug-heading)))
    (nreverse result)))

(defun ladybug-next-heading ()
  "Go to the next heading."
  (interactive)
  (goto-char (or (seq-find (lambda (p) (> p (point))) (mapcar #'caddr (ladybug--headings)))
                 (user-error "No heading below"))))

(defun ladybug-previous-heading ()
  "Go to the previous heading."
  (interactive)
  (goto-char (or (car (last (seq-filter (lambda (p) (< p (point))) (mapcar #'caddr (ladybug--headings)))))
                 (user-error "No heading above"))))

(defun ladybug-next-field ()
  "Go to the next form field, starting over at the end."
  (interactive)
  (let ((fields (cl-loop with p = (point-min)
                         while p
                         when (eq (plist-get (get-text-property p 'ladybug-item) :type) 'field) collect p
                         do (setq p (next-single-property-change p 'ladybug-item)))))
    (goto-char (or (seq-find (lambda (p) (> p (point))) fields) (car fields)
                   (user-error "No form fields on this page")))))

(defun ladybug-jump (&optional new)
  "Choose any link or button on the page by name and act on it.
With a prefix argument open it in a NEW buffer."
  (interactive "P")
  (let ((position (point-min)) seen choices)
    (while position
      (let* ((item (get-text-property position 'ladybug-item))
             (end (next-single-property-change position 'ladybug-item)))
        (when (and item (not (member (plist-get item :ref) seen)))
          (push (plist-get item :ref) seen)
          (let ((text (string-trim (replace-regexp-in-string
                                    "[ \n]+" " " (buffer-substring-no-properties position (or end (point-max)))))))
            (unless (string-empty-p text)
              (push (cons (if (assoc text choices) (format "%s <%d>" text (length choices)) text) position) choices))))
        (setq position end)))
    (setq choices (nreverse choices))
    (let ((choice (completing-read "Go: " (lambda (string pred action)
                                            (if (eq action 'metadata)
                                                '(metadata (display-sort-function . identity))
                                              (complete-with-action action choices string pred)))
                                   nil t)))
      (goto-char (cdr (assoc choice choices)))
      (ladybug-act new))))

(defun ladybug--travel (path)
  "Go through the engine's history: PATH is /back or /forward."
  (ladybug--needs-page)
  (ladybug--remember-position)
  (setq ladybug--restore t ladybug--target nil)
  (ladybug--busy (if (equal path "/back") "Going back" "Going forward"))
  (let ((old ladybug--doc))
    (ladybug--request ladybug--tab "POST" path "{}"
                      (lambda (_ err)
                        (if err (ladybug--idle (plist-get err :message))
                          (ladybug--watch 'travel old))))))

(defun ladybug-back () "Go back one page." (interactive) (ladybug--travel "/back"))
(defun ladybug-forward () "Go forward one page." (interactive) (ladybug--travel "/forward"))

(defun ladybug-reload ()
  "Load the page again."
  (interactive)
  (unless ladybug--url (user-error "No page here"))
  (if (not (and ladybug--tab (ladybug--live-p))) (ladybug--load ladybug--url)
    (setf (alist-get ladybug--url ladybug--positions nil nil #'equal) (point))
    (setq ladybug--restore t ladybug--target nil)
    (ladybug--busy "Reloading")
    (let ((old ladybug--doc))
      (ladybug--request ladybug--tab "POST" "/refresh" "{}"
                        (lambda (_ err)
                          (if err (ladybug--idle (plist-get err :message))
                            (ladybug--watch 'document old)))))))

(defun ladybug-refresh ()
  "Show the page as it is now, without loading it again."
  (interactive)
  (ladybug--needs-page)
  (ladybug--extract nil))

(defun ladybug-cancel ()
  "Stop waiting for the page to settle."
  (interactive)
  (ladybug--idle)
  (when (and ladybug--tab (ladybug--live-p)) (ladybug--extract nil)))

(defun ladybug-up ()
  "Go to the parent of this URL."
  (interactive)
  (let* ((url (directory-file-name (car (split-string (or ladybug--url "") "[?#]"))))
         (up (file-name-directory url)))
    (if (and up (string-match-p "\\`https?://[^/]+/" up)) (ladybug--load up)
      (user-error "Already at the top"))))

;;;; Views and export

(defun ladybug-toggle-article ()
  "Switch between the whole page and just its article."
  (interactive)
  (setq ladybug--article (not ladybug--article) ladybug--raw nil)
  (if (and ladybug--tab (ladybug--live-p)) (ladybug--extract nil) (ladybug--render)))

(defun ladybug-toggle-images ()
  "Show or hide images in this buffer."
  (interactive)
  (setq ladybug--show-images (not ladybug--show-images))
  (ladybug--render))

(defun ladybug-screenshot ()
  "Show the page as the engine paints it."
  (interactive)
  (ladybug--needs-page)
  (let ((title (plist-get ladybug--page :title)))
    (ladybug--request ladybug--tab "GET" "/screenshot" nil
                      (lambda (value err)
                        (if err (message "%s" (plist-get err :message))
                          (with-current-buffer (get-buffer-create "*ladybug-screenshot*")
                            (let ((inhibit-read-only t))
                              (fundamental-mode)
                              (erase-buffer)
                              (set-buffer-multibyte nil)
                              (insert (base64-decode-string value))
                              (image-mode)
                              (setq header-line-format (string-replace "%" "%%" (ladybug--sanitize (or title "")))))
                            (pop-to-buffer (current-buffer))))))))

(defun ladybug--url-at-point ()
  (let ((href (plist-get (ladybug--item) :href)))
    (or href ladybug--url (user-error "No URL here"))))

(defun ladybug-external ()
  "Open the page in the desktop browser."
  (interactive)
  (funcall (or browse-url-secondary-browser-function #'browse-url-default-browser)
           (or ladybug--url (user-error "No page here"))))

(defun ladybug-copy-url (&optional page)
  "Copy the URL of the link at point, or of the page.
With a prefix argument always take the PAGE."
  (interactive "P")
  (let ((url (if page ladybug--url (ladybug--url-at-point))))
    (kill-new url)
    (message "Copied %s" url)))

(defun ladybug-download (url)
  "Save URL, by default the link at point, with the cookies of this page."
  (interactive (list (ladybug--url-at-point)))
  (unless (string-match-p "\\`https?://" url) (user-error "Cannot download %s" url))
  (let* ((name (replace-regexp-in-string
                "[/\0]\\|\\`\\.+" "_"
                (url-unhex-string (file-name-nondirectory (car (split-string url "[?#]"))))))
         (directory (file-name-as-directory (expand-file-name ladybug-download-directory)))
         (file (read-file-name "Save as: " directory nil nil (if (string-empty-p name) "index.html" name)))
         (file (expand-file-name file))
         (fetch
          (lambda (cookies)
            (ladybug--curl
             (list "-o" file "--url" url)
             ;; On standard input, where other users cannot see it.
             (and cookies (format "header = \"Cookie: %s\"\n"
                                  (replace-regexp-in-string "[\\\"]" "\\\\\\&" cookies)))
             (lambda (ok _)
               (if (not ok) (message "Download of %s failed" url)
                 (message "Saved %s" (abbreviate-file-name file))
                 (when (string-suffix-p ".pdf" file t) (find-file-other-window file))))))))
    (when (and (file-exists-p file) (not (y-or-n-p (format "Overwrite %s? " file))))
      (user-error "Not overwritten"))
    (make-directory (file-name-directory file) t)
    (message "Downloading %s…" (file-name-nondirectory file))
    (if (not (and ladybug--tab (ladybug--live-p)
                  (string-prefix-p "https:" url)
                  (equal (url-host (url-generic-parse-url url))
                         (url-host (url-generic-parse-url (or ladybug--url ""))))))
        (funcall fetch nil)
      (ladybug--request ladybug--tab "GET" "/cookie" nil
                        (lambda (cookies _)
                          (funcall fetch
                                   (and cookies
                                        (mapconcat (lambda (c) (replace-regexp-in-string
                                                                "[\r\n]" ""
                                                                (format "%s=%s" (plist-get c :name) (plist-get c :value))))
                                                   cookies "; "))))))))

;;;; Visual view

;; The same page as Ladybird paints it, drawn by `ladybird
;; --headless=terminal' in a ghostel terminal.  That is a second browser, so
;; the tab is handed over: it starts from a throwaway profile whose database
;; is given our logins, and on the way back its address (asked over the
;; DevTools port) and whatever changed in its cookies and local storage are
;; carried home.  What lives only in the page, such as half-filled forms and
;; scroll position, stays behind.

(declare-function ghostel-exec "ghostel")
(declare-function ghostel-send-key "ghostel")
(defvar ghostel-cell-pixel-scale)
(defvar ghostel-exit-functions)
(defvar ghostel-kill-buffer-on-exit)
(defvar ghostel-query-before-killing)

(defcustom ladybug-visual-program
  (let ((next (expand-file-name "ladybird" (or (file-name-directory ladybug-driver-program) "/"))))
    (if (file-executable-p next) next "ladybird"))
  "The Ladybird browser executable."
  :type 'string)

(defvar-local ladybug--visual-tab nil "In a visual view, the buffer of its tab.")
(defvar-local ladybug--visual-state nil
  "In a visual view, a plist of :port :directory :seed :start and :url.")

(defvar-keymap ladybug-visual-mode-map
  "C-c C-v" #'ladybug-visual
  "C-q" #'ladybug-visual)

(define-minor-mode ladybug-visual-mode
  "Keys for the visual view of a ladybug tab.
C-c C-v and C-q return to the text; everything else goes to the page."
  :lighter " Visual" :keymap ladybug-visual-mode-map)

(defun ladybug-visual ()
  "Switch this tab between text and the page as Ladybird paints it."
  (interactive)
  (cond (ladybug--visual-tab (ladybug--visual-leave))
        ((not (derived-mode-p 'ladybug-mode)) (user-error "Not a ladybug buffer"))
        ((buffer-live-p ladybug--visual) (switch-to-buffer ladybug--visual))
        ((not (display-graphic-p)) (user-error "The visual view needs a graphical frame"))
        ((not (require 'ghostel nil t)) (user-error "The visual view needs the ghostel package"))
        ((not (ladybug--origin ladybug--url)) (user-error "Only web pages have a visual view"))
        ((and ladybug--tab (ladybug--live-p))
         (message "Opening the visual view…")
         (ladybug--capture #'ladybug--visual-enter))
        (t (ladybug--needs-page))))

(defconst ladybug--same-site '("Default" "None" "Strict" "Lax") "In the order Ladybird numbers them.")

(defun ladybug--visual-database (directory)
  (expand-file-name "data/Ladybird.db" directory))

(defun ladybug--cookie-key (cookie)
  (list (plist-get cookie :domain) (plist-get cookie :path) (plist-get cookie :name)))

(defun ladybug--visual-seed (directory cookies storage)
  "Make a profile in DIRECTORY that holds COOKIES and STORAGE."
  (let ((file (ladybug--visual-database directory))
        (now (truncate (* 1000 (float-time)))) db)
    (make-directory (file-name-directory file) t)
    ;; Copy the engine's own database, so that the schema is always right.
    (setq db (sqlite-open (ladybug--visual-database (expand-file-name ladybug-profile-directory))))
    (unwind-protect (sqlite-execute db "VACUUM INTO ?" (list file)) (sqlite-close db))
    (setq db (sqlite-open file))
    (unwind-protect
        (with-sqlite-transaction db
          (sqlite-execute db "DELETE FROM Cookies")
          (sqlite-execute db "DELETE FROM WebStorage")
          (dolist (c cookies)
            (sqlite-execute
             db "INSERT OR REPLACE INTO Cookies (name, value, same_site, creation_time, last_access_time,
expiry_time, domain, path, secure, http_only, host_only, persistent) VALUES (?,?,?,?,?,?,?,?,?,?,?,?)"
             (list (plist-get c :name) (plist-get c :value)
                   (or (seq-position ladybug--same-site (plist-get c :sameSite)) 0) now now
                   (if (plist-get c :expiry) (* 1000 (truncate (plist-get c :expiry))) 32503680000000)
                   (plist-get c :domain) (plist-get c :path)
                   (if (plist-get c :secure) 1 0) (if (plist-get c :httpOnly) 1 0)
                   (if (plist-get c :wide) 0 1) (if (plist-get c :expiry) 1 0))))
          (dolist (s storage)
            (pcase-dolist (`(,k ,v) (plist-get s :items))
              (sqlite-execute
               db "INSERT OR REPLACE INTO WebStorage (storage_endpoint, storage_key, bottle_key, bottle_value,
last_access_time) VALUES (2,?,?,?,?)"
               (list (plist-get s :origin) k v now)))))
      (sqlite-close db))))

(defun ladybug--visual-read (directory)
  "The cookies and local storage of the profile in DIRECTORY, as a vault."
  (let ((db (sqlite-open (ladybug--visual-database directory))) storage)
    (unwind-protect
        (list
         :cookies
         (mapcar
          (pcase-lambda (`(,name ,value ,same-site ,expiry ,domain ,path ,secure ,http-only ,host-only ,persistent))
            (list :name name :value value :path path :domain (string-remove-prefix "." domain)
                  :secure (eql secure 1) :httpOnly (eql http-only 1)
                  :sameSite (nth same-site ladybug--same-site)
                  :expiry (and (eql persistent 1) (/ expiry 1000))
                  :wide (eql host-only 0)))
          (sqlite-select db "SELECT name, value, same_site, expiry_time, domain, path, secure, http_only,
host_only, persistent FROM Cookies WHERE partition_key = ''"))
         :storage
         (progn
           (pcase-dolist (`(,origin ,k ,v)
                          (sqlite-select db "SELECT storage_key, bottle_key, bottle_value FROM WebStorage
WHERE storage_endpoint = 2"))
             (push (list k v) (alist-get origin storage nil nil #'equal)))
           (mapcar (lambda (s) (list :origin (car s) :items (cdr s))) storage)))
      (sqlite-close db))))

(defun ladybug--visual-enter (live)
  "Show this tab in the visual view.  LIVE are the cookies the page sees."
  (ladybug--vault-save)
  (let* ((tab (current-buffer)) (url ladybug--url) (host (ladybug--url-host url))
         (vault (ladybug--vault-read))
         (session (cl-loop for c in live
                           unless (plist-get c :expiry)
                           collect (let ((domain (string-remove-prefix "." (plist-get c :domain))))
                                     (append (list :domain domain :wide (not (equal domain host))) c))))
         (seed (list :cookies (append session (plist-get vault :cookies))
                     :storage (plist-get vault :storage)))
         (directory (with-file-modes #o700
                      (make-temp-file (expand-file-name "visual-" ladybug-profile-directory) t)))
         (port (let ((probe (make-network-process :name "ladybug-port" :server t :noquery t
                                                  :host "127.0.0.1" :service t :family 'ipv4)))
                 (prog1 (process-contact probe :service) (delete-process probe))))
         (scale (if (integerp (bound-and-true-p ghostel-cell-pixel-scale)) ghostel-cell-pixel-scale
                  (max 1 (ceiling (if (fboundp 'frame-scale-factor) (frame-scale-factor) 1)))))
         (visual (generate-new-buffer (replace-regexp-in-string "\\`\\*ladybug" "*ladybug-visual" (buffer-name))))
         (windows (get-buffer-window-list tab nil t)) started)
    (unwind-protect
        (progn
          (with-file-modes #o700
            (ladybug--visual-seed directory (plist-get seed :cookies) (plist-get seed :storage)))
          ;; Shown first: the terminal takes its size from the window.
          (dolist (w windows) (set-window-buffer w visual))
          (with-current-buffer visual
            (setq default-directory (file-name-as-directory directory))
            (let ((process (ghostel-exec visual ladybug-visual-program
                                         (list "--headless=terminal" "--profile-path" directory
                                               (format "--devtools=%d" port)
                                               (format "--device-pixel-ratio=%d" scale) url))))
              (when (processp process) (set-process-query-on-exit-flag process nil)))
            (setq-local ghostel-kill-buffer-on-exit t
                        ghostel-query-before-killing nil)
            (setq ladybug--visual-tab tab
                  ladybug--visual-state (list :port port :directory directory :seed seed :start url :url nil))
            (add-hook 'ghostel-exit-functions #'ladybug--visual-exited nil t)
            (add-hook 'kill-buffer-hook #'ladybug--visual-finish nil t)
            (ladybug-visual-mode)
            ;; evil-ghostel would pass C-q on, and the address would be lost.
            (when (fboundp 'evil-local-set-key)
              (dolist (state '(insert normal))
                (evil-local-set-key state (kbd "C-q") #'ladybug-visual))))
          (setq ladybug--visual visual started t)
          ;; Once it is gone its process id, which names the log, is too.
          (run-at-time 1 nil (lambda ()
                               (when (buffer-live-p visual)
                                 (with-current-buffer visual
                                   (when ladybug--visual-state
                                     (setq ladybug--visual-state
                                           (plist-put ladybug--visual-state :logs
                                                      (ladybug--visual-logs directory))))))))
          (message "C-c C-v returns to the text"))
      (unless started
        (dolist (w windows) (when (window-live-p w) (set-window-buffer w tab)))
        (when (buffer-live-p visual) (let (kill-buffer-query-functions) (kill-buffer visual)))
        (delete-directory directory t)))))

(defun ladybug--visual-address (port callback)
  "Ask the browser with DevTools PORT where it is; give CALLBACK a URL or nil."
  (let ((data "") (asked nil) (finished nil) proc timer)
    (cl-labels
        ((finish (url)
           (unless finished
             (setq finished t)
             (when timer (cancel-timer timer))
             (when proc (delete-process proc))
             (funcall callback url)))
         (packets (_ text)
           (setq data (concat data text))
           ;; Packets look like 12:{"json":1}, counted in bytes.
           (while (and (string-match "\\`\\([0-9]+\\):" data)
                       (>= (length data) (+ (match-end 0) (string-to-number (match-string 1 data)))))
             (let* ((start (match-end 0)) (end (+ start (string-to-number (match-string 1 data))))
                    (packet (ignore-errors (ladybug--parse (substring data start end))))
                    (tabs (plist-get packet :tabs)))
               (setq data (substring data end))
               (cond (tabs (finish (plist-get (or (seq-find (lambda (tab) (plist-get tab :selected)) tabs)
                                                  (car (last tabs)))
                                              :url)))
                     ((not asked)
                      (setq asked t)
                      (let ((request "{\"to\":\"root\",\"type\":\"listTabs\"}"))
                        (process-send-string proc (format "%d:%s" (length request) request)))))))))
      (condition-case nil
          (setq proc (make-network-process :name "ladybug-devtools" :host "127.0.0.1" :service port
                                           :coding 'binary :noquery t :filter #'packets
                                           :sentinel (lambda (&rest _) (finish nil)))
                timer (run-at-time 1.5 nil #'finish nil))
        (error (finish nil))))))

(defun ladybug--visual-leave ()
  "Ask the visual view where it is, then end it."
  (let ((visual (current-buffer)))
    (ladybug--visual-address
     (plist-get ladybug--visual-state :port)
     (lambda (url)
       (when (buffer-live-p visual)
         (with-current-buffer visual
           (when (ladybug--origin url)
             (setq ladybug--visual-state (plist-put ladybug--visual-state :url url)))
           ;; Quitting properly writes the cookies out.
           (ghostel-send-key "q" "ctrl")
           (run-at-time 4 nil (lambda () (when (buffer-live-p visual) (kill-buffer visual))))))))))

(defun ladybug--visual-exited (buffer &rest _)
  (with-current-buffer buffer (ladybug--visual-finish)))

(defun ladybug--visual-logs (directory)
  "The logs in /tmp that the visual browser using DIRECTORY may write."
  (cl-loop for pid in (list-system-processes)
           for args = (alist-get 'args (process-attributes pid))
           when (and args (string-search directory args))
           collect (format "/tmp/ladybird-terminal-%d.log" pid)))

(defun ladybug--visual-finish ()
  "Bring the state of this visual view home and show its tab again."
  (when-let* ((state ladybug--visual-state) (tab ladybug--visual-tab) (visual (current-buffer)))
    (setq ladybug--visual-state nil)
    (dolist (log (or (plist-get state :logs) (ladybug--visual-logs (plist-get state :directory))))
      (ignore-errors (delete-file log)))
    (let* ((directory (plist-get state :directory))
           (url (or (plist-get state :url) (plist-get state :start)))
           (delta (condition-case err
                      (ladybug--visual-delta (plist-get state :seed) (ladybug--visual-read directory)
                                             (list url (plist-get state :start)))
                    (error (message "Logins of the visual view were not kept: %s" (error-message-string err))
                           nil))))
      ;; If the view was killed, the browser may take a moment to let go.
      (run-at-time 3 nil (lambda () (ignore-errors (delete-directory directory t))))
      (when delta
        (push (list :delta delta) ladybug--captures)
        (ladybug--vault-save)
        (when ladybug--session
          (setq ladybug--unrestored (append (ladybug--delta-entries delta (list url (plist-get state :start)))
                                            ladybug--unrestored))))
      (when (and (buffer-live-p tab) (eq visual (buffer-local-value 'ladybug--visual tab)))
        (dolist (window (get-buffer-window-list visual nil t)) (set-window-buffer window tab))
        (with-current-buffer tab
          (setq ladybug--visual nil)
          ;; Not a reload, which could send a form again.
          (ladybug--load url)
          (setq ladybug--restore t))))))

(defun ladybug--visual-end-all ()
  "End every visual view before Emacs exits, leaving no profile behind."
  (dolist (buffer (buffer-list))
    (when-let* ((state (buffer-local-value 'ladybug--visual-state buffer)))
      (ignore-errors
        (with-current-buffer (buffer-local-value 'ladybug--visual-tab buffer) (setq ladybug--visual nil))
        (kill-buffer buffer))
      (ignore-errors (delete-directory (plist-get state :directory) t)))))

(add-hook 'kill-emacs-hook #'ladybug--visual-end-all)

(defun ladybug--visual-sweep ()
  "Delete throwaway profiles that a crash left behind."
  (dolist (directory (file-expand-wildcards (expand-file-name "visual-*" ladybug-profile-directory)))
    (when (time-less-p (* 24 60 60) (time-since (file-attribute-modification-time (file-attributes directory))))
      (ignore-errors (delete-directory directory t)))))

(defun ladybug--visual-delta (before after urls)
  "What differs between the vaults BEFORE and AFTER, or nil.
Only sites of URLS or with a saved login count; the rest are third
parties whose cookies nobody will miss."
  (let* ((sites (append (mapcar (lambda (u) (ladybug--site (ladybug--url-host u))) urls)
                        (mapcar (lambda (c) (ladybug--site (plist-get c :domain))) (plist-get before :cookies))
                        (mapcar (lambda (s) (ladybug--site (ladybug--url-host (plist-get s :origin))))
                                (plist-get before :storage))))
         (old (make-hash-table :test #'equal)) (new (make-hash-table :test #'equal))
         changed gone stored)
    (dolist (c (plist-get before :cookies)) (puthash (ladybug--cookie-key c) c old))
    (dolist (c (plist-get after :cookies))
      (let ((was (gethash (ladybug--cookie-key c) old)))
        (puthash (ladybug--cookie-key c) c new)
        (when (and (member (ladybug--site (plist-get c :domain)) sites)
                   (not (and was (equal (plist-get was :value) (plist-get c :value))
                             (eql (and (plist-get was :expiry) (truncate (plist-get was :expiry)))
                                  (plist-get c :expiry)))))
          (push (append c (list :scheme (plist-get was :scheme))) changed))))
    (maphash (lambda (key c) (unless (gethash key new) (push c gone))) old)
    (dolist (origin (delete-dups (mapcar (lambda (s) (plist-get s :origin))
                                         (append (plist-get before :storage) (plist-get after :storage)))))
      (when (member (ladybug--site (ladybug--url-host origin)) sites)
        (cl-flet ((items (vault) (plist-get (cl-find origin (plist-get vault :storage) :test #'equal
                                                     :key (lambda (s) (plist-get s :origin)))
                                            :items)))
          (let ((set (seq-remove (lambda (i) (or (member i (items before)) (> (length (cadr i)) 20000)))
                                 (items after)))
                (unset (seq-remove (lambda (k) (assoc k (items after))) (mapcar #'car (items before)))))
            (when (or set unset) (push (list origin set unset) stored))))))
    (when (or changed gone stored) (list :changed changed :gone gone :stored stored))))

(defun ladybug--vault-apply (vault delta)
  "Return VAULT with DELTA, from `ladybug--visual-delta', applied."
  (let* ((changed (plist-get delta :changed))
         (stale (mapcar #'ladybug--cookie-key (append changed (plist-get delta :gone))))
         (storage (plist-get vault :storage)))
    (pcase-dolist (`(,origin ,set ,unset) (plist-get delta :stored))
      (let* ((entry (cl-find origin storage :key (lambda (s) (plist-get s :origin)) :test #'equal))
             (items (append set (seq-remove (lambda (i) (or (assoc (car i) set) (member (car i) unset)))
                                            (plist-get entry :items)))))
        (setq storage (remq entry storage))
        (when items (push (list :origin origin :items items) storage))))
    (list :cookies (append (mapcar (lambda (c) (append (list :scheme (or (plist-get c :scheme) "https")) c))
                                   (seq-filter (lambda (c) (plist-get c :expiry)) changed))
                           (seq-remove (lambda (c) (member (ladybug--cookie-key c) stale))
                                       (plist-get vault :cookies)))
          :storage storage)))

(defun ladybug--delta-entries (delta urls)
  "Turn DELTA into entries for `ladybug--restore'.
Prefer the origins of URLS, which certainly answer."
  (let ((table (make-hash-table :test #'equal)))
    (cl-flet* ((slot (origin) (or (gethash origin table) (puthash origin (list nil nil nil nil) table)))
               (home (c) (let ((url (seq-find (lambda (u)
                                                (let ((host (ladybug--url-host u)))
                                                  (if (plist-get c :wide) (ladybug--host-within-p host (plist-get c :domain))
                                                    (equal host (plist-get c :domain)))))
                                              urls)))
                           (if url (ladybug--origin url)
                             (format "%s://%s" (or (plist-get c :scheme) "https") (plist-get c :domain))))))
      (dolist (c (plist-get delta :changed)) (push c (nth 0 (slot (home c)))))
      (dolist (c (plist-get delta :gone)) (push (plist-get c :name) (nth 2 (slot (home c)))))
      (pcase-dolist (`(,origin ,set ,unset) (plist-get delta :stored))
        (setf (nth 1 (slot origin)) set (nth 3 (slot origin)) unset)))
    (let (entries) (maphash (lambda (origin data) (push (cons origin data) entries)) table) entries)))

;;;; Buffers as tabs

(defun ladybug-switch ()
  "Switch to another ladybug buffer by title."
  (interactive)
  (let ((names (mapcar #'buffer-name (remq (current-buffer) (ladybug--buffers)))))
    (unless names (user-error "No other ladybug buffer"))
    (pop-to-buffer-same-window (completing-read "Tab: " names nil t))))

(defun ladybug--cycle (step)
  (let* ((tabs (sort (ladybug--buffers) (lambda (a b) (< (buffer-local-value 'ladybug--serial a)
                                                         (buffer-local-value 'ladybug--serial b)))))
         (here (or (cl-position (current-buffer) tabs) 0)))
    (switch-to-buffer (nth (mod (+ here step) (length tabs)) tabs))))

(defun ladybug-next-tab () "Switch to the next ladybug buffer." (interactive) (ladybug--cycle 1))
(defun ladybug-previous-tab () "Switch to the previous ladybug buffer." (interactive) (ladybug--cycle -1))

(defvar ladybug--serials 0)
(defvar-local ladybug--serial 0 "Creation order of this buffer.")

(defun ladybug--killed ()
  "Close this buffer's tab, and the engine if it was the last."
  (when ladybug--spinner (cancel-timer ladybug--spinner))
  (when (buffer-live-p ladybug--visual)
    (let ((visual ladybug--visual))
      (setq ladybug--visual nil)        ; do not come back to a dying buffer
      (kill-buffer visual)))
  (when (and ladybug--tab ladybug--session (ladybug--live-p))
    (ladybug--enqueue ladybug--tab "DELETE" "/window" nil
                      (lambda (&rest _) (setq ladybug--current nil))))
  (unless (remq (current-buffer) (ladybug--buffers))
    (when ladybug--shutdown-timer (cancel-timer ladybug--shutdown-timer))
    (setq ladybug--shutdown-timer
          (run-at-time ladybug-idle-shutdown nil
                       (lambda () (unless (ladybug--buffers) (ladybug-stop)))))))

(defun ladybug--bookmark ()
  `(,(or (plist-get ladybug--page :title) ladybug--url)
    (location . ,ladybug--url) (handler . ladybug-bookmark-jump)))

;;;###autoload
(defun ladybug-bookmark-jump (bookmark)
  "Open the page of BOOKMARK."
  (set-buffer (ladybug (bookmark-prop-get bookmark 'location) t)))

;;;; Mode

(defconst ladybug--bindings
  ;; emacs keys, evil keys, command
  '(("RET" "RET" ladybug-act)
    ("M-RET" "M-RET" ladybug-act-new)
    ("TAB" "TAB" ladybug-next)
    ("<backtab>" "<backtab>" ladybug-previous)
    ("G" "o" ladybug)
    ("N" "O" ladybug-new)
    ("f" "f" ladybug-jump)
    ("i" "gi" ladybug-next-field)
    ("s" "s" ladybug-site-search)
    ("C-c C-c" "C-c C-c" ladybug-submit)
    ("C-c C-k" "C-c C-k" ladybug-cancel)
    ("l" "H" ladybug-back)
    ("r" "L" ladybug-forward)
    ("^" "^" ladybug-up)
    ("g" "gr" ladybug-reload)
    ("." "." ladybug-refresh)
    ("n" "]]" ladybug-next-heading)
    ("p" "[[" ladybug-previous-heading)
    ("t" "gn" ladybug-toggle-navigation)
    ("T" "za" ladybug-toggle-sections)
    ("R" "R" ladybug-toggle-article)
    ("I" "I" ladybug-toggle-images)
    ("C-c C-v" "C-c C-v" ladybug-visual)
    ("S" "S" ladybug-screenshot)
    ("w" "yu" ladybug-copy-url)
    ("d" "d" ladybug-download)
    ("&" "&" ladybug-external)
    ("b" "gb" ladybug-switch)
    ("M-n" "gt" ladybug-next-tab)
    ("M-p" "gT" ladybug-previous-tab)
    ("q" "q" quit-window))
  "Keys of `ladybug-mode': plain, in evil normal state, and command.")

(defvar ladybug-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (pcase-dolist (`(,key ,_ ,command) ladybug--bindings) (keymap-set map key command))
    map))

(define-derived-mode ladybug-mode special-mode "Ladybug"
  "Read the web in one consistent format.
Each buffer is one browser tab.

\\{ladybug-mode-map}
With evil, normal state has its own keys; see `ladybug--bindings'."
  (setq-local header-line-format '(:eval (ladybug--header))
              truncate-lines nil
              word-wrap t
              indent-tabs-mode nil
              bidi-paragraph-direction nil
              revert-buffer-function (lambda (&rest _) (ladybug-reload))
              bookmark-make-record-function #'ladybug--bookmark
              imenu-create-index-function
              (lambda () (mapcar (lambda (h) (cons (concat (make-string (* 2 (max 0 (- (cadr h) 2))) ?\s) (car h))
                                                   (caddr h)))
                                 (ladybug--headings)))
              ladybug--show-images ladybug-images
              ladybug--serial (cl-incf ladybug--serials))
  (buffer-disable-undo)
  (when (fboundp 'display-line-numbers-mode) (display-line-numbers-mode -1))
  (add-hook 'kill-buffer-hook #'ladybug--killed nil t))

(with-eval-after-load 'evil
  (evil-set-initial-state 'ladybug-mode 'normal)
  (pcase-dolist (`(,_ ,key ,command) ladybug--bindings)
    (evil-define-key* 'normal ladybug-mode-map (kbd key) command)))

(provide 'ladybug)
;;; ladybug.el ends here
