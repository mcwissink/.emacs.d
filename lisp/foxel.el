;;; foxel.el --- An opinionated web browser on headless Firefox -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "29.1"))
;; Keywords: hypermedia, web

;;; Commentary:

;; A web browser that never shows you a web page.  Headless Firefox loads
;; the page for real (JavaScript, cookies, logins), foxel.js reduces the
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
;; `foxel-live-mode' instead shows the page as it is, live and laid out for a
;; grid of characters, for applications such as chats; see foxel-live.el.
;; `foxel-screenshot' shows the page as it would look elsewhere; clicking in
;; the picture clicks in the page.
;;
;; Start with M-x foxel.  To use it for links everywhere in Emacs:
;;     (setq browse-url-browser-function #'foxel-browse-url)
;;
;; `foxel-open' hands a link, video or picture to the desktop's own program.
;;
;; `foxel-bookmark' adds the page to foxel-bookmarks.el in the profile
;; directory, which is plain text; `foxel-edit-bookmarks' opens it.
;;
;; The transport is the WebDriver protocol, spoken to geckodriver on a random
;; loopback port.  Images and downloads are fetched with curl.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'url-parse)
(require 'url-util)
(require 'browse-url)
(require 'image-mode)

(declare-function evil-define-key* "evil-core")
(declare-function evil-set-initial-state "evil-core")
(declare-function bookmark-prop-get "bookmark")
(declare-function bookmark-make-record-default "bookmark")

(autoload 'foxel-live-mode "foxel-live" "Show the page as it is, live." t)
(declare-function foxel-live--await "foxel-live")
(declare-function foxel-live-refresh "foxel-live")
(declare-function foxel-live--open "foxel-live")

(defgroup foxel nil
  "Web browser on headless Firefox."
  :group 'hypermedia)

(defcustom foxel-geckodriver-program "geckodriver"
  "The geckodriver executable, through which Firefox is controlled."
  :type 'string)

(defcustom foxel-firefox-program
  (or (seq-find #'file-executable-p       ; rather than the script around it
                '("/usr/lib64/firefox/firefox" "/usr/lib/firefox/firefox"))
      (executable-find "firefox")
      "firefox")
  "The Firefox executable."
  :type 'string)

(defcustom foxel-profile-directory (locate-user-emacs-file "foxel-profile")
  "Directory holding the bookmarks and, in `firefox', the browser profile.
The profile keeps cookies and logins; it is not that of your own Firefox."
  :type 'directory)

(defcustom foxel-search-url "https://noai.duckduckgo.com/?q=%s"
  "Where to send input that is not a URL.  %s is the query."
  :type 'string)

(defcustom foxel-width 88
  "Text is never wider than this many columns."
  :type 'natnum)

(defcustom foxel-proportional t
  "Whether prose is set in a proportional font, on graphical frames.
The font is that of the face `foxel-prose'.  Code, tables and form
fields always keep the default font, so that they line up."
  :type 'boolean)

(defcustom foxel-images t
  "Whether new buffers show content images."
  :type 'boolean)

(defcustom foxel-image-max-size '(640 . 420)
  "Largest (WIDTH . HEIGHT) in pixels at which an image is shown."
  :type '(cons natnum natnum))

(defcustom foxel-download-directory "~/Downloads/"
  "Where `foxel-download' saves files."
  :type 'directory)

(defcustom foxel-idle-shutdown 120
  "Seconds after the last buffer is killed before the engine is stopped."
  :type 'natnum)

(defface foxel-prose '((t :inherit variable-pitch)) "Running text, if `foxel-proportional'.")
(defface foxel-title '((t :inherit bold :height 1.5)) "Page titles.")
(defface foxel-h1 '((t :inherit outline-1 :weight bold :height 1.25)) "Level 1 and 2 headings.")
(defface foxel-h2 '((t :inherit outline-2 :weight bold :height 1.1)) "Level 3 headings.")
(defface foxel-h3 '((t :inherit outline-3 :weight bold)) "Deeper headings.")
(defface foxel-meta '((t :inherit shadow)) "Secondary text.")
(defface foxel-link '((t :inherit link)) "Links.")
(defface foxel-button '((t :inherit (bold font-lock-function-name-face))) "Buttons.")
(defface foxel-field '((t :inherit widget-field)) "Form field values.")
(defface foxel-label '((t :inherit font-lock-variable-name-face)) "Form field labels.")
(defface foxel-section '((t :inherit (bold shadow))) "Fold lines of page regions.")
(defface foxel-code '((t :inherit font-lock-constant-face)) "Inline code.")
(defface foxel-pre '((t :inherit font-lock-string-face)) "Code blocks.")
(defface foxel-pending '((t :inherit highlight)) "The item whose effect is awaited.")
(defface foxel-error '((t :inherit error)) "Problems.")

(defconst foxel--script-file
  (expand-file-name "foxel.js" (file-name-directory (or load-file-name buffer-file-name))))

;;;; Engine

(defvar foxel--process nil "The running driver, or nil.")
(defvar foxel--port nil)
(defvar foxel--session nil "Session path prefix once the engine is ready.")
(defvar foxel--agent "Mozilla/5.0" "User agent the engine reported.")
(defvar foxel--keeper nil "A blank tab that keeps the session alive.")
(defvar foxel--current nil "Tab handle the session is switched to.")
(defvar foxel--queue nil "Jobs waiting, oldest first.")
(defvar foxel--busy nil "Non-nil while a job is in flight.")
(defvar foxel--script nil "foxel.js as a JSON string literal.")
(defvar foxel--shutdown-timer nil)
(defvar-local foxel--tab nil "Engine tab handle of this buffer.")

(defun foxel--json (object)
  "Encode OBJECT as unibyte JSON."
  (encode-coding-string (json-serialize object :null-object nil :false-object :false) 'utf-8))

(defun foxel--parse (string)
  "Decode the JSON in STRING to plists and lists."
  (json-parse-string (if (multibyte-string-p string) string (decode-coding-string string 'utf-8))
                     :object-type 'plist :array-type 'list
                     :null-object nil :false-object nil))

(defun foxel--http (method path body callback)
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
                                (plist-get (foxel--parse (substring raw (+ start 4))) :value)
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
                 :name "foxel-http" :host "127.0.0.1" :service foxel--port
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
           proc (concat method " " path " HTTP/1.1\r\nHost: 127.0.0.1:"
                        (number-to-string foxel--port) "\r\nConnection: close\r\n"
                        (when body
                          (format "Content-Type: application/json\r\nContent-Length: %d\r\n"
                                  (length body)))
                        "\r\n" body)))
      (error (funcall finish (error-message-string err))))))

(defun foxel--live-p ()
  (process-live-p foxel--process))

(defconst foxel--supervisor
  "exec 3<&0; \"$@\" 3<&- & p=$!; { cat <&3 >/dev/null; kill $p; } 2>/dev/null & wait $p"
  "Shell script that runs the driver until its standard input closes.
That happens however Emacs ends, so no engine is ever left behind.")

(defun foxel--firefox-profile ()
  "The profile directory, which is created if need be."
  (let ((directory (expand-file-name "firefox" foxel-profile-directory)))
    (with-file-modes #o700 (make-directory directory t))
    directory))

(defun foxel--launcher ()
  "Write the script through which geckodriver starts Firefox; return its name.
A geckodriver that is killed leaves Firefox running, so something has to
outlive it and end Firefox."
  (let ((file (expand-file-name "foxel-launch.sh" (foxel--firefox-profile)))
        (coding-system-for-write 'utf-8-unix))
    (with-file-modes #o700
      (write-region (format "#!/bin/sh
driver=$PPID browser=$$
{ %s; kill $browser; } </dev/null >/dev/null 2>&1 &
exec %s \"$@\"\n"
                            (if (executable-find "waitpid") "waitpid -c 1 $driver $browser"
                              "while kill -0 $driver && kill -0 $browser; do sleep 2; done")
                            (shell-quote-argument (executable-find foxel-firefox-program)))
                    nil file nil 'silent))
    (set-file-modes file #o700)
    file))

(defun foxel--capabilities ()
  "What to ask of a new session."
  (list :pageLoadStrategy "none" :unhandledPromptBehavior "ignore" :timeouts '(:script 20000)
        :moz:firefoxOptions
        (list :binary (foxel--launcher)
              :args (vector "-headless" "-profile" (foxel--firefox-profile))
              ;; Else clicks do not reach frames of other sites.
              ;; Animations would only be seen as delay.
              :prefs '(:remote.events.async.mouse.enabled t
                       :general.smoothScroll :false :ui.prefersReducedMotion 1))))

(defun foxel--start ()
  "Start the engine unless it runs already."
  (unless (foxel--live-p)
    (dolist (program (list foxel-geckodriver-program foxel-firefox-program))
      (unless (executable-find program)
        (user-error "Cannot find %s, which foxel needs" program)))
    (setq foxel--session nil foxel--current nil foxel--busy nil
          foxel--port nil foxel--keeper nil
          foxel--script
          (with-temp-buffer
            (insert-file-contents foxel--script-file)
            (foxel--json (buffer-string))))
    (let ((output "")
          (default-directory temporary-file-directory))
      (with-file-modes #o700 (make-directory (expand-file-name foxel-profile-directory) t))
      (setq foxel--process
            (make-process
             :name "foxel-engine" :noquery t :connection-type 'pipe
             :command `("sh" "-c" ,foxel--supervisor "sh" ,foxel-geckodriver-program
                        "--port" "0" "--websocket-port" "0")
             :filter (lambda (proc text)
                       (unless foxel--port
                         (setq output (concat output text))
                         (when (and (eq proc foxel--process)
                                    (string-match "Listening on 127\\.0\\.0\\.1:\\([0-9]+\\)" output))
                           (setq foxel--port (string-to-number (match-string 1 output)))
                           (foxel--connect))))
             :sentinel (lambda (proc _)
                         (when (and (eq proc foxel--process) (not (process-live-p proc)))
                           (foxel--engine-gone "The engine stopped"))))))))

(defun foxel--connect ()
  "Open the WebDriver session, then let the queue run."
  (let ((fail (lambda (err)
                (foxel--engine-gone
                 (let ((why (or (plist-get err :message) "No session")))
                   (if (string-search "unexpectedly closed" why)
                       "Firefox did not start; is another Emacs running foxel?"
                     why))))))
    (foxel--http
     "POST" "/session"
     (foxel--json (list :capabilities (list :alwaysMatch (foxel--capabilities))))
     (lambda (value err)
       (if err (funcall fail err)
         (let ((path (concat "/session/" (plist-get value :sessionId))))
           (setq foxel--agent (or (plist-get (plist-get value :capabilities) :userAgent)
                                  foxel--agent))
           (foxel--http
            "POST" (concat path "/window/rect") (foxel--json '(:width 1280 :height 1600))
            (lambda (&rest _)
              (foxel--http
               "GET" (concat path "/window") nil
               (lambda (handle err)
                 (if err (funcall fail err)
                   (setq foxel--session path
                         foxel--keeper handle foxel--current handle)
                   (foxel--pump))))))))))))

(defun foxel--engine-gone (why)
  "Forget the engine and tell every buffer WHY."
  (let ((proc foxel--process) (jobs foxel--queue))
    (setq foxel--process nil foxel--session nil foxel--queue nil
          foxel--busy nil foxel--current nil foxel--port nil)
    (when (process-live-p proc) (delete-process proc))
    (dolist (buffer (foxel--buffers))
      (with-current-buffer buffer
        (setq foxel--tab nil)
        (foxel--idle why)))
    (dolist (job jobs)
      (funcall (plist-get job :callback) nil (list :error "engine" :message why)))))

(defun foxel-stop ()
  "Stop the engine.  Buffers stay readable; the next action restarts it."
  (interactive)
  (when (foxel--live-p)
    (when foxel--session
      (let ((done nil) (end (+ (float-time) 2)))
        (foxel--http "DELETE" foxel--session nil (lambda (&rest _) (setq done t)))
        (while (and (not done) (< (float-time) end))
          (accept-process-output nil 0.05))))
    (foxel--engine-gone "Engine stopped")))

(add-hook 'kill-emacs-hook #'foxel-stop)

;; The session has one "current tab", so jobs run strictly one at a time.

(defun foxel--request (tab method path body callback)
  "Queue METHOD PATH (below the session) with BODY for TAB.
CALLBACK receives a value and an error plist, in the buffer current now."
  (let ((buffer (current-buffer)))
    (foxel--start)
    (foxel--enqueue tab method path body
                    (lambda (value err)
                      (when (buffer-live-p buffer)
                        (with-current-buffer buffer
                          (funcall callback value err)))))))

(defun foxel--enqueue (tab method path body callback)
  "Like `foxel--request', but tied to no buffer."
  (setq foxel--queue
        (append foxel--queue
                (list (list :tab tab :method method :path path :body body :callback callback))))
  (foxel--pump))

(defun foxel--pump ()
  "Run the next job, if the engine is free."
  (when (and foxel--session foxel--queue (not foxel--busy))
    (let* ((job (car foxel--queue)) (tab (or (plist-get job :tab) foxel--keeper)))
      (setq foxel--busy t)
      (if (equal tab foxel--current)
          (foxel--send job)
        (foxel--http "POST" (concat foxel--session "/window")
                     (foxel--json (list :handle tab))
                     (lambda (_ err)
                       (if err (foxel--finish job nil err)
                         (setq foxel--current tab)
                         (foxel--send job))))))))

(defun foxel--send (job)
  (foxel--http
   (plist-get job :method) (concat foxel--session (plist-get job :path)) (plist-get job :body)
   (lambda (value err)
     (if (equal (plist-get err :error) "unexpected alert open")
         ;; Not from here: this is a process filter.
         (run-at-time 0 nil #'foxel--answer-dialog job err)
       (foxel--finish job value err)))))

(defun foxel--finish (job value err)
  (setq foxel--busy nil
        foxel--queue (delq job foxel--queue))
  (unwind-protect (funcall (plist-get job :callback) value err)
    (foxel--pump)))

(defun foxel--answer-dialog (job err)
  "Put the JavaScript dialog described by ERR to the user, then retry JOB."
  (let* ((text (foxel--sanitize (or (plist-get (plist-get err :data) :text) "")))
         (yes (condition-case nil
                  (with-local-quit (y-or-n-p (format "Page says: %s — OK? " text)))
                (quit nil))))
    (foxel--http "POST" (concat foxel--session (if yes "/alert/accept" "/alert/dismiss")) "{}"
                 (lambda (&rest _)
                   (setq foxel--busy nil)
                   (if (memq job foxel--queue) (foxel--pump))))))

(defun foxel--run (op arg callback)
  "Run operation OP of foxel.js with plist ARG in this buffer's tab."
  (foxel--request foxel--tab "POST" "/execute/sync"
                  (concat "{\"script\":" foxel--script ",\"args\":"
                          (foxel--json (vector op (or arg (make-hash-table)))) "}")
                  callback))

;;;; Buffer state

(defvar-local foxel--url nil)
(defvar-local foxel--target nil "URL last asked for, which a failed load never reports.")
(defvar-local foxel--doc nil "Identity of the document last drawn.")
(defvar-local foxel--page nil "Page model last drawn.")
(defvar-local foxel--raw nil "JSON the model was parsed from.")
(defvar-local foxel--message nil "State for the header line.")
(defvar-local foxel--loading nil "What is being waited for, as text, or nil.")
(defvar-local foxel--loading-since 0)
(defvar-local foxel--spinner nil "Timer that animates the loading indicator.")
(defvar-local foxel--mark nil "Overlay on the item that was acted on.")
(defvar-local foxel--watch 0 "Serial number of the current watch.")
(defvar-local foxel--open nil "Kinds of the sections that are unfolded.")
(defvar-local foxel--article nil "Non-nil in article view.")
(defvar-local foxel--live nil "Non-nil while `foxel-live-mode' draws this buffer.")
(defvar-local foxel--show-images t)
(defvar-local foxel--drawn-columns nil "The width this buffer was last drawn for.")
(defvar-local foxel--positions nil "Alist of URL to point, for going back.")
(defvar-local foxel--restore nil "Non-nil if the next page is a revisit.")
(defvar foxel--visited nil "Visited pages, newest first, as (TITLE . URL).")
(defvar foxel-url-history nil "Minibuffer history of `foxel'.")

(defun foxel--buffers ()
  (seq-filter (lambda (b) (eq (buffer-local-value 'major-mode b) 'foxel-mode)) (buffer-list)))

(defun foxel--idle (&optional message)
  (cl-incf foxel--watch)
  (setq foxel--message message)
  (foxel--loaded))

;; The indicator is in two places: beside the item acted on, where the eyes
;; are, and in the header line, which stays put while scrolling.

(defun foxel--busy (what)
  "Show that this buffer waits for WHAT, a short text."
  (unless foxel--loading (setq foxel--loading-since (float-time)))
  (setq foxel--loading what)
  (unless foxel--spinner
    (let ((buffer (current-buffer)) timer)
      (setq timer (run-at-time 0.1 0.1 (lambda ()
                                         (if (buffer-live-p buffer)
                                             (with-current-buffer buffer (foxel--spin))
                                           (cancel-timer timer))))
            foxel--spinner timer)))
  (foxel--spin))

(defun foxel--loaded ()
  "Take the loading indicator down."
  (when foxel--spinner (cancel-timer foxel--spinner))
  (setq foxel--spinner nil foxel--loading nil)
  (foxel--unmark)
  (force-mode-line-update))

(defun foxel--spin ()
  "Show the next step of the animation, if anyone can see it."
  (when (get-buffer-window nil 'visible)
    (when (overlayp foxel--mark)
      (overlay-put foxel--mark 'after-string
                   (propertize (concat " " (foxel--spinner-frame)) 'face 'warning)))
    (force-mode-line-update)))

(defun foxel--spinner-frame ()
  (let ((frames (if (char-displayable-p ?⠋) "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏" "|/-\\")))
    (string (aref frames (mod (truncate (* 10 (float-time))) (length frames))))))

(defun foxel--unmark ()
  (when (overlayp foxel--mark) (delete-overlay foxel--mark))
  (setq foxel--mark nil))

(defun foxel--mark-item (ref)
  "Mark item REF as awaited, preferably where point is."
  (foxel--unmark)
  (cl-flet ((here-p (p) (equal ref (plist-get (get-text-property p 'foxel-item) :ref))))
    (let ((position (if (and (< (point) (point-max)) (here-p (point))) (point) (point-min))))
      (while (and position (not (here-p position)))
        (setq position (next-single-property-change position 'foxel-item)))
      (when position
        (setq foxel--mark
              (make-overlay (if (and (> position (point-min)) (here-p (1- position)))
                                (previous-single-property-change position 'foxel-item nil (point-min))
                              position)
                            (next-single-property-change position 'foxel-item nil (point-max))))
        (overlay-put foxel--mark 'face 'foxel-pending)))))

(defun foxel--loading-text ()
  "The state of loading, for the corner of the header line."
  (let ((seconds (truncate (- (float-time) foxel--loading-since))))
    (concat foxel--loading "…"
            (when (>= seconds 2) (format " %ds" seconds))
            (when (>= seconds 6) "  C-c C-k stops"))))

(defun foxel--sanitize (string)
  "Remove control and direction-override characters from STRING."
  (replace-regexp-in-string "[\u0000-\u0008\u000b-\u001f\u007f-\u009f\u202a-\u202e\u2066-\u2069]" "" string))

(defun foxel--host (url)
  (string-remove-prefix "www." (or (url-host (url-generic-parse-url (or url ""))) "")))

(defun foxel--header ()
  "Header line: state, site and title."
  (let ((escape (lambda (s) (string-replace "%" "%%" (foxel--sanitize (or s ""))))))
    (concat " "
            (cond (foxel--loading (propertize (concat (foxel--spinner-frame) " ") 'face 'warning))
                  ((string-prefix-p "http:" (or foxel--url "")) (propertize "insecure " 'face 'foxel-error)))
            (propertize (funcall escape (foxel--host foxel--url)) 'face 'bold)
            "  " (propertize (funcall escape (plist-get foxel--page :title)) 'face 'foxel-meta)
            (when foxel--article (propertize "  article" 'face 'foxel-meta))
            (cond ((bound-and-true-p foxel-typing-mode)
                   (propertize "  typing, Escape stops" 'face 'success))
                  (foxel--live (propertize "  live" 'face 'foxel-meta)))
            (when foxel--message
              (concat "  " (propertize (funcall escape foxel--message) 'face 'warning)))
            (when foxel--loading
              (let ((text (concat " " (funcall escape (foxel--loading-text)) " ")))
                (concat (propertize " " 'display `(space :align-to (- right ,(string-width text))))
                        (propertize text 'face 'warning)))))))

(defun foxel-forget-site ()
  "Log out of this site: delete its cookies and storage."
  (interactive)
  (foxel--needs-page)
  (foxel--request foxel--tab "DELETE" "/cookie" nil
                  (lambda (&rest _)
                    (foxel--run "forget" nil
                                (lambda (&rest _)
                                  (message "Forgot %s" (foxel--host foxel--url)))))))

;;;; Loading

(defun foxel--resolve (input)
  "Turn INPUT into a URL: as is, with a scheme added, or as a search."
  (let ((input (string-trim input)))
    (cond
     ((string-match-p "\\`\\(https?\\|file\\|data\\|about\\):" input) input)
     ((string-match-p "\\`\\(localhost\\|[0-9]+\\(\\.[0-9]+\\)\\{3\\}\\)\\(:[0-9]+\\)?\\(/\\|\\'\\)" input)
      (concat "http://" input))
     ((string-match-p "\\`[^][:space:]/?]+\\.[[:alpha:]][[:alnum:]-]+\\(:[0-9]+\\)?\\([/?#]\\S-*\\)?\\'" input)
      (concat "https://" input))
     (t (format foxel-search-url (url-hexify-string input))))))

;; Bookmarks are one (CATEGORY TITLE URL) per line in a file meant to be
;; edited by hand, so it is only ever read, never evaluated, and adding to it
;; leaves the rest as it was.

(defconst foxel--bookmarks-header
  ";;; Foxel bookmarks -*- mode: lisp-data -*-
;; One (\"Category\" \"Title\" \"URL\") per line.  Categories are listed in the
;; order in which they first appear.

")

(defconst foxel--title-width 60 "Longest title that is saved or listed, in columns.")

(defun foxel--bookmarks-file ()
  (expand-file-name "foxel-bookmarks.el" foxel-profile-directory))

(defun foxel--bookmarks-scan ()
  "Read the bookmarks in this buffer as a list of (CATEGORY TITLE URL END).
END is the position after the entry.  Signal a `user-error' at a mistake."
  (goto-char (point-min))
  (let (entries start)
    (with-syntax-table emacs-lisp-mode-syntax-table
      (while (progn (forward-comment (buffer-size)) (not (eobp)))
        (setq start (point))
        (let ((entry (ignore-errors (read (current-buffer)))))
          (unless (and (proper-list-p entry) (length= entry 3) (seq-every-p #'stringp entry))
            (user-error "%s, line %d: expected (\"Category\" \"Title\" \"URL\")"
                        (file-name-nondirectory (foxel--bookmarks-file))
                        (line-number-at-pos start)))
          (push (append entry (list (point))) entries))))
    (nreverse entries)))

(defun foxel--bookmarks ()
  "The saved bookmarks, as (CATEGORY TITLE URL END)."
  (let ((file (foxel--bookmarks-file)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (foxel--bookmarks-scan)))))

(defun foxel--short-title (title url)
  "TITLE on one line and not too long, or the host of URL if it is blank."
  (let ((title (string-trim (replace-regexp-in-string
                             "[ \t\n\r]+" " " (foxel--sanitize (or title ""))))))
    (truncate-string-to-width (if (string-empty-p title) (foxel--host url) title)
                              foxel--title-width nil nil "…")))

(defun foxel--bookmarks-add (category title url)
  "Save a bookmark after the others of its CATEGORY."
  (let* ((file (foxel--bookmarks-file))
         (buffer (find-buffer-visiting file))
         (print-escape-newlines t) print-length print-level
         (line (concat "(" (string-pad (prin1-to-string category) 14) " "
                       (string-pad (prin1-to-string title) 44) " "
                       (prin1-to-string url) ")")))
    (when (and buffer (buffer-modified-p buffer))
      (user-error "Save %s first" (buffer-name buffer)))
    (make-directory foxel-profile-directory t)
    (with-temp-buffer
      (if (file-exists-p file) (insert-file-contents file) (insert foxel--bookmarks-header))
      (let ((last (car (last (seq-filter (lambda (b) (equal (car b) category))
                                         (foxel--bookmarks-scan))))))
        (goto-char (if last (nth 3 last) (point-max)))
        (when last (end-of-line))
        (unless (bolp) (insert "\n"))
        (insert line)
        (unless (eq (char-after) ?\n) (insert "\n")))
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region nil nil file nil 'quiet)))
    (when buffer (with-current-buffer buffer (revert-buffer t t t)))))

(defun foxel-bookmark (category)
  "Bookmark this page under CATEGORY, with the title the site gave it."
  (interactive
   (progn
     (unless (and (derived-mode-p 'foxel-mode) foxel--url) (user-error "No page here"))
     (let* ((bookmarks (foxel--bookmarks))
            (old (seq-find (lambda (b) (equal (nth 2 b) foxel--url)) bookmarks)))
       (when old (user-error "Already bookmarked under %s" (car old)))
       (list (completing-read "Bookmark under: " (seq-uniq (mapcar #'car bookmarks)))))))
  (let ((category (string-trim (substring-no-properties category)))
        (title (substring-no-properties
                (foxel--short-title (plist-get foxel--page :title) foxel--url))))
    (when (string-empty-p category) (setq category "Unsorted"))
    (foxel--bookmarks-add category title (substring-no-properties foxel--url))
    (message "Bookmarked under %s: %s" category title)))

(defun foxel-edit-bookmarks ()
  "Edit the bookmarks as text."
  (interactive)
  (let ((file (foxel--bookmarks-file)))
    (find-file file)
    (when (and (not (file-exists-p file)) (zerop (buffer-size)))
      (make-directory foxel-profile-directory t)
      (insert foxel--bookmarks-header)
      (normal-mode))))

(defun foxel--pages ()
  "Pages to offer in the minibuffer, as (GROUP TITLE URL)."
  (let* ((bookmarks (condition-case err (foxel--bookmarks)
                      ;; A typo in the file should not keep anyone from browsing.
                      (user-error (display-warning 'foxel (error-message-string err)) nil)))
         (key (lambda (url) (string-remove-suffix "/" url)))
         (titles (make-hash-table :test #'equal))
         recent seen)
    (pcase-dolist (`(,_ ,title ,url . ,_) bookmarks) (puthash (funcall key url) title titles))
    (pcase-dolist (`(,title . ,url) foxel--visited) (puthash (funcall key url) title titles))
    (dolist (input foxel-url-history)
      (let ((url (foxel--resolve input)))
        (unless (or (member (funcall key url) seen) (length= recent 5))
          (push (funcall key url) seen)
          (push (list "Recent" (or (gethash (funcall key url) titles)
                                   (if (equal input url) "" input))
                      url)
                recent))))
    (dolist (b bookmarks) (push (funcall key (nth 2 b)) seen))
    (append (nreverse recent)
            (mapcar (lambda (b) (seq-take b 3)) (mapcan #'cdr (seq-group-by #'car bookmarks)))
            (let ((seen (make-hash-table :test #'equal)) (known seen))
              (dolist (url known) (puthash url t seen))
              (cl-loop for (title . url) in foxel--visited
                       unless (gethash (funcall key url) seen)
                       collect (list "Visited" title url))))))

(defun foxel--page-candidates ()
  "The titles of `foxel--pages', each different, with the rest as properties."
  (let ((used (make-hash-table :test #'equal)))
    (mapcar (pcase-lambda (`(,group ,title ,url))
              (let* ((title (foxel--short-title title url)) (name title) (n 1))
                (while (gethash name used)
                  (setq name (format "%s<%d>" title (cl-incf n))))
                (puthash name t used)
                (propertize name 'foxel-group group 'foxel-url url)))
            (foxel--pages))))

(defun foxel--page-table (pages)
  "A completion table of PAGES: titles, annotated with URLs that match too."
  (let* ((column (+ 4 (apply #'max 0 (mapcar #'string-width pages))))
         (url (lambda (page) (foxel--sanitize (or (get-text-property 0 'foxel-url page) ""))))
         (affixate
          (lambda (shown)
            (mapcar (lambda (page)
                      (list page ""
                            (concat (propertize " " 'display `(space :align-to ,column))
                                    (propertize (funcall url page)
                                                'face (if (facep 'marginalia-file-name)
                                                          'marginalia-file-name
                                                        'completions-annotations)))))
                    shown))))
    (lambda (string pred action)
      (cond
       ((eq action 'metadata)
        `(metadata (category . foxel-page)
                   (display-sort-function . identity)
                   (cycle-sort-function . identity)
                   (affixation-function . ,affixate)
                   (group-function
                    . ,(lambda (page transform)
                         (if transform page (get-text-property 0 'foxel-group page))))))
       ;; Styles such as orderless pass their patterns in `completion-regexp-list'.
       ;; Try them on the URL as well, though only the title is the candidate.
       ((and (eq action t) completion-regexp-list)
        (let ((regexps completion-regexp-list)
              (completion-regexp-list nil)
              (case-fold-search completion-ignore-case))
          (all-completions
           string pages
           (lambda (page)
             (let ((text (concat page " " (funcall url page))))
               (and (seq-every-p (lambda (regexp) (string-match-p regexp text)) regexps)
                    (or (null pred) (funcall pred page))))))))
       (t (complete-with-action action pages string pred))))))

(defun foxel--read-url (prompt)
  "Ask with PROMPT for a bookmark, a page seen before, a URL or a search."
  (let* ((pages (foxel--page-candidates))
         (input (let ((history-add-new-input nil))
                  (completing-read
                   prompt
                   (foxel--page-table pages)
                   nil nil nil 'foxel-url-history (thing-at-point 'url t))))
         (page (car (member input pages)))
         (url (and page (get-text-property 0 'foxel-url page))))
    (when (string-blank-p input) (user-error "Nothing to open"))
    (let ((history-delete-duplicates t))
      (add-to-history 'foxel-url-history (or url (substring-no-properties input))))
    (or url (foxel--resolve input))))

(defun foxel--new-buffer (&optional tab)
  "Make a buffer for TAB, or for a tab yet to be opened."
  (when foxel--shutdown-timer
    (cancel-timer foxel--shutdown-timer)
    (setq foxel--shutdown-timer nil))
  (let ((buffer (generate-new-buffer "*foxel*")))
    (with-current-buffer buffer
      (foxel-mode)
      (setq foxel--tab tab))
    buffer))

;;;###autoload
(defun foxel (url &optional new)
  "Browse URL, or search the web for it.
Reuse the current foxel buffer unless NEW (the prefix argument)."
  (interactive (list (foxel--read-url "Open or search: ") current-prefix-arg))
  (let ((buffer (if (and (derived-mode-p 'foxel-mode) (not new))
                    (current-buffer)
                  (foxel--new-buffer))))
    (pop-to-buffer-same-window buffer)
    (foxel--load (foxel--resolve url))
    buffer))

(defun foxel-new (url)
  "Browse URL in a new buffer."
  (interactive (list (foxel--read-url "Open in new buffer: ")))
  (foxel url t))

;;;###autoload
(defun foxel-browse-url (url &rest _)
  "Browse URL in a new buffer; for `browse-url-browser-function'.
Links that belong to another program, such as tel:, go to the desktop."
  (interactive (browse-url-interactive-arg "URL: "))
  (if (let ((case-fold-search t))
        (and (string-match-p "\\`[a-z][a-z0-9+-]*:" url)
             (not (string-match-p "\\`\\(?:https?\\|file\\|data\\|about\\|localhost\\):" url))))
      (browse-url-default-browser url)
    (foxel url t)))

(defun foxel--with-tab (callback)
  "Call CALLBACK once this buffer has an engine tab."
  (if (and foxel--tab (foxel--live-p))
      (funcall callback)
    (foxel--busy (if (foxel--live-p) "Opening" "Starting the engine"))
    ;; A window each, so that each can have a size of its own.
    (foxel--request nil "POST" "/window/new" (foxel--json '(:type "window"))
                    (lambda (value err)
                      (if err (foxel--idle (plist-get err :message))
                        (setq foxel--tab (plist-get value :handle))
                        (unless foxel--live (foxel--enlarge))
                        (funcall callback))))))

(defun foxel--enlarge ()
  "Give this buffer's browser window the size that documents are read at."
  (foxel--request foxel--tab "POST" "/window/rect" (foxel--json '(:width 1280 :height 1600)) #'ignore))

(defun foxel--remember-position ()
  (when foxel--url
    (setf (alist-get foxel--url foxel--positions nil nil #'equal) (point))))

(defun foxel--load (url)
  "Navigate this buffer to URL."
  (foxel--remember-position)
  (setq foxel--restore nil foxel--message nil foxel--target url)
  (unless foxel--page
    (setq foxel--url url)
    (with-silent-modifications          ; better than a void
      (erase-buffer)
      (insert (propertize (foxel--sanitize url) 'face 'foxel-meta) "\n")))
  (foxel--busy (foxel--awaiting url))
  (foxel--with-tab
   (lambda () (foxel--navigate url))))

(defun foxel--awaiting (url)
  (concat "Waiting for " (foxel--host url)))

(defun foxel--navigate (url)
  "Send this buffer's tab to URL and watch it arrive."
  (foxel--run "status" nil
              (lambda (before _)
                (let ((old (and before (plist-get (foxel--parse before) :doc))))
                  (foxel--request foxel--tab "POST" "/url" (foxel--json (list :url url))
                                  (lambda (_ err)
                                    (cond (err (foxel--idle (plist-get err :message)))
                                          ;; Only the fragment differs, so that loaded nothing.
                                          ((and (string-search "#" url)
                                                (equal (foxel--no-fragment url) (foxel--no-fragment foxel--url)))
                                           (foxel--request foxel--tab "POST" "/refresh" "{}"
                                                           (lambda (&rest _) (foxel--watch 'document old))))
                                          (t (foxel--watch 'document old)))))))))

(defun foxel--watch (expect old)
  "Follow the tab until it settles, drawing as content arrives.
EXPECT is what the preceding action should cause: `document', a new
document replacing the one identified by OLD; `page', a new document or a
changed URL; `travel', the same but soon, as there may be no history; or
`change', possibly nothing at all."
  (if foxel--live (foxel-live--await expect old)
    (foxel--watch-document expect old)))

(defun foxel--watch-document (expect old)
  "Do `foxel--watch' for EXPECT and OLD in the document view."
  (let* ((serial (cl-incf foxel--watch)) (buffer (current-buffer))
         (start (float-time)) (url foxel--url) (drawn nil) (errors 0) (arrived nil))
    (setq foxel--message nil)
    (foxel--busy (cond ((eq expect 'change) "Working")
                       (foxel--target (foxel--awaiting foxel--target))
                       (t (foxel--awaiting foxel--url))))
    (cl-labels
        ((after (delay function)
           (run-at-time delay nil
                        (lambda ()
                          (when (buffer-live-p buffer)
                            (with-current-buffer buffer
                              (when (= serial foxel--watch) (funcall function)))))))
         (again (delay) (after delay #'tick))
         ;; Applications may fetch what matters long after they look settled.
         (linger (delays)
           (when delays
             (after (car delays)
                    (lambda ()
                      (foxel--run
                       "status" nil
                       (lambda (value err)
                         (when (= serial foxel--watch)
                           (when (and value (not err)
                                      (< (plist-get (foxel--parse value) :quiet)
                                         (* 1000 (+ 1 (car delays)))))
                             (foxel--extract nil))
                           (linger (cdr delays)))))))))
         (tick ()
           (foxel--run "status" nil
                       (lambda (value err)
                         (when (= serial foxel--watch)
                           (if (or err (null value)) (trouble err)
                             (setq errors 0)
                             (step (foxel--parse value)))))))
         (trouble (err)
           ;; Scripts fail briefly while one document replaces another.
           (if (< (cl-incf errors) 12) (again 0.25)
             (foxel--idle (or (plist-get err :message) "The page does not respond"))))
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
               (foxel--busy (if drawn "Finishing" "Loading")))
             (cond
              ((not due)
               (if (< elapsed (pcase expect ('document 40) ('travel 4) (_ 15)))
                   (again (cond ((< elapsed 0.3) 0.03) ((< elapsed 2) 0.1) (t 0.3)))
                 (foxel--idle (if (eq expect 'travel) "No further history"
                                "No new page arrived; d downloads the link at point"))
                 (foxel--extract nil)))
              ((or (and complete (> quiet 0.5)) (> (- elapsed arrived) 9))
               (foxel--extract
                (lambda (page)
                  (when (= serial foxel--watch)
                    (if (and (not (plist-get page :main)) (not (plist-get page :dialog))
                             (< (- elapsed arrived) 8))
                        (again 0.4)     ; an application still starting up
                      (foxel--loaded)
                      (unless (plist-get page :main) (foxel--render)) ; say so
                      (foxel--adopt-popups)
                      (linger '(2.5 3 4 6 9 14 20)))))))
              ((and (not (equal (plist-get status :ready) "loading"))
                    (or (not drawn)
                        ;; Effects of a click should show promptly.
                        (> (- elapsed drawn) (if (or new moved) 1.5 0.5))))
               (setq drawn elapsed)
               (foxel--extract (lambda (_) (again 0.2))))
              (t (again 0.15))))))
      (tick))))

(defun foxel--extract (callback)
  "Fetch the page model, draw it if it changed, and call CALLBACK with it."
  (if foxel--live (foxel-live-refresh)
    (foxel--extract-document callback)))

(defun foxel--extract-document (callback)
  "Do `foxel--extract' with CALLBACK in the document view."
  (foxel--run
   "extract" (list :article (if foxel--article t :false))
   (lambda (value err)
     (let* ((reply (and value (foxel--parse value)))
            (page (plist-get reply :page))
            (failed (plist-get reply :failed))
            (body (and value (string-search "\"page\":" value)))
            (raw (and body (substring value body))))
       (cond
        (err (setq foxel--message (plist-get err :message)))
        ((and failed (not (string-empty-p failed)))
         (when foxel--target (setq foxel--url foxel--target))
         (setq foxel--message "Load failed" foxel--raw nil
               foxel--doc (plist-get reply :doc)
               failed (string-remove-suffix " Show details Try again" failed)
               foxel--page (list :title "This page did not load" :size 1
                                 :main (list (list :t "p" :c (list failed)))))
         (foxel--render t))
        (page
         (let* ((url (plist-get reply :url))
                (fresh (not (and (equal (plist-get reply :doc) foxel--doc)
                                 (equal (foxel--no-fragment url)
                                        (foxel--no-fragment foxel--url))))))
           (setq foxel--url url foxel--doc (plist-get reply :doc))
           (when (or fresh (not (equal raw foxel--raw)))
             (setq foxel--page page foxel--raw raw)
             (foxel--rename)
             (foxel--render fresh)
             (when fresh (foxel--visit))))))
       (force-mode-line-update)
       (when callback (funcall callback page))))))

(defun foxel--no-fragment (url)
  (car (split-string (or url "") "#")))

(defun foxel--rename ()
  (let ((title (truncate-string-to-width
                (foxel--sanitize (string-replace "\n" " " (or (plist-get foxel--page :title) ""))) 50 nil nil "…")))
    (rename-buffer (format "*foxel: %s*" title) t)))

(defun foxel--visit ()
  "Note the page as visited and move to where reading should start."
  (setq foxel--visited
        (seq-take (cons (cons (plist-get foxel--page :title) foxel--url)
                        (cl-delete foxel--url foxel--visited :key #'cdr :test #'equal))
                  500))
  (let ((position (and foxel--restore (alist-get foxel--url foxel--positions nil nil #'equal)))
        (fragment (cadr (split-string foxel--url "#"))))
    (setq foxel--restore nil)
    (cond (position (foxel--goto (min position (point-max))))
          (fragment (foxel--goto-id (url-unhex-string fragment))))))

(defun foxel--goto (position)
  (goto-char position)
  (dolist (window (get-buffer-window-list nil nil t))
    (set-window-point window position)))

(defun foxel--goto-id (id)
  "Move to the block that page fragment ID names; nil if there is none."
  (let ((position (point-min)) found)
    (while (and position (not found))
      (if (member id (get-text-property position 'foxel-ids))
          (setq found position)
        (setq position (next-single-property-change position 'foxel-ids))))
    (when found
      (foxel--goto found)
      (dolist (window (get-buffer-window-list nil nil t))
        (set-window-start window found))
      t)))

(defun foxel--adopt-popups ()
  "Give buffers to tabs the page opened by itself."
  (foxel--request
   foxel--tab "GET" "/window/handles" nil
   (lambda (handles _)
     (let ((known (cons foxel--keeper
                        (mapcar (lambda (b) (buffer-local-value 'foxel--tab b)) (foxel--buffers)))))
       (dolist (handle handles)
         ;; A buffer still waiting for its tab may be the owner.
         (unless (or (member handle known) (memq nil known))
           (let ((buffer (foxel--new-buffer handle)))
             (with-current-buffer buffer (foxel--watch 'document nil))
             (message "The page opened %s" (buffer-name buffer)))))))))

;;;; Drawing

(defvar foxel--indent "" "Prefix of each line being drawn.")
(defvar foxel--first nil "Prefix for the next line only, such as a bullet.")
(defvar foxel--columns 80)
(defvar foxel--label-width 0 "Width that labels of neighbouring fields share.")

(defvar-keymap foxel--mouse-map
  "<mouse-2>" #'foxel-act-mouse)

(defun foxel--active (string item face)
  "Make STRING an activatable ITEM with FACE."
  (add-face-text-property 0 (length string) face t string)
  (add-text-properties 0 (length string)
                       (list 'foxel-item item 'mouse-face 'highlight 'follow-link t
                             'keymap foxel--mouse-map
                             'help-echo (or (plist-get item :href) (plist-get item :label)))
                       string)
  string)

(defun foxel--inline (content)
  "Render inline CONTENT to a propertized string."
  (mapconcat
   (lambda (part)
     (cond
      ((stringp part) (foxel--sanitize part))
      ((plist-get part :field) (foxel--field-string (plist-get part :field)))
      ((plist-get part :btn)
       (if foxel--article ""
         (let ((label (foxel--sanitize (plist-get part :x))))
           (foxel--active
            (pcase (plist-get part :open)
              (1 (concat "▾ " label))
              (0 (concat "▸ " label))
              (_ (format (if (plist-get part :on) "[*%s]" "[%s]") label)))
            (list :type 'button :ref (plist-get part :btn) :label label)
            (if (plist-get part :disabled) 'foxel-meta 'foxel-button)))))
      (t
       (let ((string (foxel--sanitize (plist-get part :x))) faces)
         (when (plist-get part :b) (push 'bold faces))
         (when (plist-get part :i) (push 'italic faces))
         (when (plist-get part :s) (push '(:strike-through t) faces))
         (when (plist-get part :c) (push 'foxel-code faces))
         (when faces (add-face-text-property 0 (length string) faces nil string))
         (if (plist-get part :ref)
             (foxel--active string
                            (list :type 'link :ref (plist-get part :ref) :href (plist-get part :href))
                            (if (plist-get part :dim) 'default 'foxel-link))
           string)))))
   content ""))

(defun foxel--fill (string width)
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

(defvar foxel--prose-frame nil
  "While drawing, the frame prose is measured for; nil for the default font.")
(defvar foxel--widths (make-hash-table :test #'equal)
  "Face to a table of words to their width in pixels.")
(defvar foxel--widths-fonts nil "The fonts `foxel--widths' holds for.")

(defun foxel--prose-setup (window)
  "Prepare to draw prose for WINDOW; return its frame if it is proportional."
  (let ((frame (if window (window-frame window) (selected-frame))))
    (when (and foxel-proportional (display-graphic-p frame))
      (let ((fonts (cons frame (mapcar (lambda (face) (face-font face frame))
                                       '(default foxel-prose foxel-title foxel-h1 foxel-h2 foxel-code)))))
        (unless (equal fonts foxel--widths-fonts)
          (clrhash foxel--widths)
          (setq foxel--widths-fonts fonts)))
      frame)))

(defun foxel--pixels (string start end)
  "Width in pixels of STRING between START and END."
  (let ((total 0))
    (while (< start end)
      (let* ((stop (next-single-property-change start 'face string end))
             (face (get-text-property start 'face string))
             (words (or (gethash face foxel--widths)
                        (puthash face (make-hash-table :test #'equal) foxel--widths)))
             (word (substring-no-properties string start stop)))
        (cl-incf total (or (gethash word words)
                           (puthash word
                                    (with-selected-frame foxel--prose-frame
                                      (string-pixel-width (propertize word 'face face)))
                                    words)))
        (setq start stop)))
    total))

(defun foxel--fill-pixels (string limit)
  "Break STRING, without newlines, into lines at most LIMIT pixels wide."
  (let ((size (length string)) (position 0) (line 0) (end 0) (x 0) lines)
    (while (< position size)
      (let* ((space (string-match "[ \t]*" string position))
             (start (match-end 0))
             (stop (cond ((>= start size) size)
                         ;; Scripts without spaces may break after any letter.
                         ((aref (char-category-set (aref string start)) ?|) (1+ start))
                         (t (or (string-match "[ \t]\\|\\c|" string (1+ start)) size))))
             (gap (if (= line end) 0 (foxel--pixels string space start)))
             (width (foxel--pixels string start stop)))
        (if (and (> end line) (> (+ x gap width) limit))
            (progn (push (substring string line end) lines)
                   (setq line start x width))
          (when (= line end) (setq line start))
          (cl-incf x (+ gap width)))
        (setq end stop position stop)))
    (nreverse (cons (string-trim-right (substring string line end)) lines))))

(defun foxel--prose (string &optional scale)
  "Break STRING, running text, into lines that fit the page.
SCALE is how much larger than the default its font is."
  (if (not foxel--prose-frame)
      (foxel--fill string (round (foxel--width) (or scale 1)))
    (let ((position 0) (size (length string))
          (limit (* (foxel--width) (frame-char-width foxel--prose-frame))))
      (while (< position size)
        (let ((next (next-single-property-change position 'face string size)))
          (unless (memq 'foxel-code (ensure-list (get-text-property position 'face string)))
            (add-face-text-property position next 'foxel-prose t string))
          (setq position next)))
      (mapcan (lambda (paragraph) (foxel--fill-pixels (string-trim paragraph) limit))
              (split-string string "\n")))))

(defun foxel--width ()
  (max 12 (- foxel--columns (string-width foxel--indent))))

(defun foxel--line (string)
  "Insert STRING as one line below the current prefix."
  (insert (or foxel--first foxel--indent) string "\n")
  (setq foxel--first nil))

(defun foxel--gap ()
  "Leave a blank line, unless a bullet waits or nothing precedes."
  (unless (or foxel--first (bobp)
              ;; A quote bar alone counts as blank too.
              (save-excursion (forward-line -1) (looking-at-p "[┃ ]*$")))
    (insert (string-trim-right foxel--indent) "\n")))

(defun foxel--paragraph (string)
  (mapc #'foxel--line (foxel--fill string (foxel--width))))

(defmacro foxel--indented (more &rest body)
  "Draw BODY with MORE added to the line prefix."
  (declare (indent 1))
  `(let ((foxel--indent (concat foxel--indent ,more))) ,@body))

(defun foxel--compact-p (block)
  "Non-nil if BLOCK needs no blank line next to its own kind."
  (equal (plist-get block :t) "field"))

(defun foxel--blocks (blocks &optional tight)
  "Draw BLOCKS; TIGHT omits the blank lines between them."
  (let ((foxel--label-width
         (cl-loop for b in blocks
                  when (and (foxel--compact-p b)
                            (not (member (plist-get b :kind) '("checkbox" "radio"))))
                  maximize (min 28 (string-width (or (plist-get b :label) "")))))
        previous)
    (dolist (block blocks)
      (unless (or tight (and previous (foxel--compact-p previous) (foxel--compact-p block)))
        (foxel--gap))
      (let ((start (point)))
        (foxel--block block)
        (when (and (plist-get block :ids) (< start (point)))
          (put-text-property start (1+ start) 'foxel-ids (plist-get block :ids))))
      (setq previous block))))

(defun foxel--block (block)
  "Draw BLOCK, ending at the start of a line."
  (pcase (plist-get block :t)
    ("p" (let ((text (foxel--inline (plist-get block :c))))
           (unless (string-blank-p text) (mapc #'foxel--line (foxel--prose text)))))
    ("h" (let* ((level (plist-get block :level))
                (text (foxel--inline (plist-get block :c)))
                (face (cond ((<= level 2) 'foxel-h1) ((= level 3) 'foxel-h2) (t 'foxel-h3)))
                (start (point)))
           (add-face-text-property 0 (length text) face t text)
           (mapc #'foxel--line (foxel--prose text (if (<= level 2) 1.25 1.1)))
           (put-text-property start (1+ start) 'foxel-heading level)))
    ("li" (foxel--list block))
    ((or "quote" "dd")
     (foxel--indented (if (equal (plist-get block :t) "dd") "    "
                        (propertize "┃ " 'face 'foxel-meta))
       (foxel--blocks (plist-get block :b) (equal (plist-get block :t) "dd"))))
    ("pre" (dolist (line (split-string (foxel--sanitize (plist-get block :text)) "\n"))
             ;; Code is never refilled; long lines run on.
             (foxel--line (concat "  " (propertize line 'face 'foxel-pre)))))
    ("table" (foxel--table block))
    ("img" (foxel--image block))
    ("hr" (foxel--line (propertize (make-string (min 24 (foxel--width)) ?─) 'face 'foxel-meta)))
    ("field" (unless foxel--article (foxel--paragraph (foxel--field-string block))))
    ("embed" (foxel--line
              (foxel--active
               (format "▶ %s: %s" (capitalize (plist-get block :kind))
                       (let ((label (foxel--sanitize (or (plist-get block :label) ""))))
                         (if (string-empty-p label) (foxel--host (plist-get block :url)) label)))
               (list :type 'external :href (plist-get block :url)
                     ;; What has no address of its own is given as the page.
                     :kind (unless (equal (plist-get block :url) foxel--url) (plist-get block :kind))) 'foxel-link)))))

(defun foxel--list (block)
  (let* ((items (plist-get block :items))
         (number (or (plist-get block :start) 1))
         (ordered (plist-get block :ordered))
         (pad (length (number-to-string (+ number (length items)))))
         (tight (seq-every-p (lambda (item)
                               (seq-every-p (lambda (b) (member (plist-get b :t) '("li" "field"))) (cdr item)))
                             items)))
    (dolist (item items)
      (unless tight (foxel--gap))
      (let* ((bullet (if ordered (concat (string-pad (number-to-string number) pad nil t) ". ") "• "))
             (first (concat (or foxel--first foxel--indent) (propertize bullet 'face 'foxel-meta))))
        (foxel--indented (make-string (length bullet) ?\s)
          (setq foxel--first first)
          (foxel--blocks item tight)
          (setq foxel--first nil)))
      (cl-incf number))))

(defun foxel--table (block)
  "Draw a data table: aligned columns, or records if it cannot fit."
  (let* ((rows (mapcar (lambda (row) (mapcar (lambda (c) (string-replace "\n" " " (foxel--inline c))) row))
                       (plist-get block :rows)))
         (heads (plist-get block :head))
         (count (length (car rows)))
         (space (- (foxel--width) (* 2 (1- count))))
         (widths (cl-loop for x below count
                          collect (max 1 (cl-loop for row in rows maximize (string-width (nth x row)))))))
    (if (and (> (apply #'+ widths) space) (< (/ space (max 1 count)) 9))
        (let ((names (and heads (nth (car heads) rows))))
          (cl-loop for row in rows for y from 0
                   unless (memq y heads)
                   do (foxel--gap)
                   (cl-loop for cell in row for x from 0
                            unless (string-blank-p cell)
                            do (foxel--paragraph
                                (concat (when (and names (not (string-blank-p (nth x names))))
                                          (concat (propertize (substring-no-properties (nth x names)) 'face 'foxel-label) "  "))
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
       do (let* ((cells (cl-loop for cell in row for w in widths collect (foxel--fill cell w)))
                 (height (apply #'max (mapcar #'length cells))))
            (dotimes (i height)
              (let ((line (string-trim-right
                           (cl-loop for cell in cells for w in widths
                                    concat (string-pad (or (nth i cell) "")
                                                       (+ w 2 (- (length (or (nth i cell) ""))
                                                                 (string-width (or (nth i cell) "")))))))))
                (when (memq y heads) (add-face-text-property 0 (length line) 'bold t line))
                (foxel--line line)))
            (when (and heads (= y (car (last heads))))
              (foxel--line (propertize (mapconcat (lambda (w) (make-string w ?─)) widths "  ")
                                       'face 'foxel-meta))))))))

(defun foxel--field-string (field)
  "The one way any form control looks."
  (let* ((kind (plist-get field :kind))
         (label (foxel--sanitize (or (plist-get field :label) "")))
         (value (foxel--sanitize (or (plist-get field :value) "")))
         (box (pcase kind
                ("checkbox" (if (plist-get field :on) "[x]" "[ ]"))
                ("radio" (if (plist-get field :on) "(•)" "( )")))))
    (concat
     (if box
         (foxel--active (concat box " " label) (list :type 'field :field field :ref (plist-get field :ref)) 'default)
       (let ((shown (string-replace "\n" " ⏎ " (truncate-string-to-width value 40 nil nil "…"))))
         (concat (propertize (string-pad label (max (length label) (or foxel--label-width 0)))
                             'face 'foxel-label)
                 (if (string-empty-p label) "" "  ")
                 (foxel--active
                  (concat "▏" (string-pad (cond ((not (string-empty-p shown)) shown)
                                                ((equal kind "file") "choose a file")
                                                (t (foxel--sanitize (or (plist-get field :hint) ""))))
                                          24)
                          (if (equal kind "select") "▾▕" " ▕"))
                  (list :type 'field :field field :ref (plist-get field :ref) :label label)
                  'foxel-field))))
     (when (plist-get field :required) (propertize " required" 'face 'foxel-meta))
     (when (plist-get field :error)
       (propertize (concat "  " (foxel--sanitize (plist-get field :error))) 'face 'foxel-error)))))

(defconst foxel--section-names
  '(("nav" . "Navigation") ("aside" . "Sidebar") ("more" . "More on this page") ("footer" . "Footer")))

(defun foxel--draw-sections ()
  "Draw the folded page regions, always in the same order."
  (pcase-dolist (`(,kind . ,name) foxel--section-names)
    (when-let* ((parts (seq-filter (lambda (s) (equal (plist-get s :kind) kind))
                                   (plist-get foxel--page :sections))))
      (let ((open (member kind foxel--open))
            (links (apply #'+ (mapcar (lambda (s) (plist-get s :links)) parts)))
            (start (point)))
        (when open (foxel--gap))
        (setq start (point))
        (foxel--line
         (concat (foxel--active (concat (if open "▾ " "▸ ") name)
                                (list :type 'section :kind kind :label name :ref kind) 'foxel-section)
                 (when (> links 0)
                   (propertize (format "  %d link%s" links (if (= links 1) "" "s")) 'face 'foxel-meta))))
        (put-text-property start (1+ start) 'foxel-heading 1)
        (when open
          (foxel--indented "  "
            (dolist (part parts)
              (unless (string-empty-p (plist-get part :label))
                (foxel--gap)
                (foxel--line (propertize (foxel--sanitize (plist-get part :label)) 'face 'foxel-label)))
              (foxel--blocks (plist-get part :blocks)
                               (not (string-empty-p (plist-get part :label))))))
          (foxel--gap))))))

(defun foxel--render (&optional fresh)
  "Draw the page model.  Keep point in place unless FRESH."
  (unless foxel--live (foxel--render-document fresh)))

(defun foxel--render-document (fresh)
  "Do `foxel--render', which see for FRESH, in the document view."
  (let* ((inhibit-read-only t)
         (window (get-buffer-window nil t))
         (page foxel--page)
         (foxel--indent "") (foxel--first nil)
         (foxel--prose-frame (foxel--prose-setup window))
         (foxel--columns (setq foxel--drawn-columns (foxel--fit-columns window)))
         (spots (unless fresh
                  (mapcar (lambda (w)
                            (list w (foxel--spot (if w (window-point w) (point)))
                                  (and w (count-screen-lines
                                         (window-start w)
                                         (save-excursion (goto-char (window-point w)) (pos-bol))
                                         nil w))))
                          (or (get-buffer-window-list nil nil t) (list nil))))))
    (foxel--unmark)
    (with-silent-modifications
      (erase-buffer)
      (mapc #'foxel--line
            (foxel--prose (propertize (foxel--sanitize (or (plist-get page :title) "")) 'face 'foxel-title)
                          1.5))
      (foxel--line
       (propertize (foxel--sanitize
                    (string-join (seq-remove (lambda (s) (or (null s) (string-empty-p s)))
                                             (list (foxel--host foxel--url)
                                                   (plist-get page :author) (plist-get page :date)))
                                 " · "))
                   'face 'foxel-meta))
      (when (plist-get page :dialog)
        (foxel--gap)
        (foxel--line (propertize "Dialog" 'face 'foxel-label))
        (foxel--indented (propertize "┃ " 'face 'warning)
          (foxel--blocks (plist-get page :dialog)))
        (insert "\n"))
      (foxel--blocks (plist-get page :main))
      (when (and (null (plist-get page :main)) (null (plist-get page :dialog)) (not foxel--loading))
        (foxel--gap)
        (mapc
         #'foxel--line
         (foxel--prose
          (propertize "Nothing readable here yet. Press . to look again. It may also be a drawing, a video, or a bot check: S shows a screenshot, & opens the page in the desktop browser."
                      'face 'foxel-meta))))
      (unless foxel--article
        (foxel--gap)
        (foxel--draw-sections))
      (goto-char (point-min)))
    (if fresh (foxel--goto (point-min))
      (pcase-dolist (`(,w ,spot ,above) spots)
        (let ((position (foxel--find-spot spot)))
          (if (not (window-live-p w)) (goto-char position)
            (set-window-point w position)
            (with-selected-window w
              (goto-char position)
              (recenter (min (max 0 above) (1- (window-body-height w)))))))))))

(defun foxel--spot (position)
  "Describe POSITION so that it can be found after drawing again."
  (save-excursion
    (goto-char position)
    (let ((ref (plist-get (get-text-property (point) 'foxel-item) :ref)))
      (list ref (buffer-substring-no-properties (pos-bol) (pos-eol))
            (line-number-at-pos) (current-column)))))

(defun foxel--find-spot (spot)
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
              (while (setq p (next-single-property-change p 'foxel-item))
                (when (equal ref (plist-get (get-text-property p 'foxel-item) :ref)) (consider p)))))
          (unless (or best (string-blank-p text))
            (goto-char (point-min))
            (while (re-search-forward (concat "^" (regexp-quote text) "$") nil t)
              (consider (pos-bol)))
            (when best (goto-char best) (move-to-column column) (setq best (point)))))
        (or best guess)))))

;;;; Images

(defvar foxel--image-cache (make-hash-table :test #'equal) "URL to image data, or `failed'.")
(defvar foxel--image-queue nil "Thunks starting further downloads.")
(defvar foxel--image-active 0)
(defconst foxel--image-parallel 6)

(defun foxel--image (block)
  "Draw image BLOCK as a caption line that the picture will cover."
  (let* ((alt (string-replace "\n" " " (foxel--sanitize (or (plist-get block :alt) ""))))
         (src (plist-get block :src))
         (item (if (plist-get block :ref)
                   (list :type 'link :ref (plist-get block :ref) :href (plist-get block :href))
                 (list :type 'image :href src :ref src)))
         (caption (truncate-string-to-width
                   (concat "▣ " (if (string-empty-p alt) "image" alt)) (foxel--width) nil nil "…"))
         (text (foxel--active caption item 'foxel-meta)))
    (put-text-property 0 (length text) 'foxel-image src text)
    (let ((start (point)))
      (foxel--line text)
      (when (and foxel--show-images (display-images-p))
        (let ((data (gethash src foxel--image-cache)))
          (cond ((eq data 'failed))
                (data (foxel--show-image src data start (point)))
                (t (foxel--fetch-image src))))))))

(defun foxel--show-image (src data start end)
  "Cover the captions of SRC between START and END with image DATA."
  (when-let* ((image (ignore-errors
                       (create-image data nil t :scale 1 :ascent 'center
                                     :max-width (car foxel-image-max-size)
                                     :max-height (cdr foxel-image-max-size)))))
    (with-silent-modifications
      (save-excursion
        (goto-char start)
        (while (< (point) end)
          (let ((next (next-single-property-change (point) 'foxel-image nil end)))
            (when (equal src (get-text-property (point) 'foxel-image))
              (put-text-property (point) next 'display image))
            (goto-char next)))))))

(defun foxel--image-arrived (buffer src data)
  (when (> (hash-table-count foxel--image-cache) 300) (clrhash foxel--image-cache))
  (puthash src (if (and data (image-type-from-data data)) data 'failed) foxel--image-cache)
  (when (and (buffer-live-p buffer) (stringp (gethash src foxel--image-cache)))
    (with-current-buffer buffer
      (when foxel--show-images
        (foxel--show-image src data (point-min) (point-max))))))

(defun foxel--referer ()
  (concat (replace-regexp-in-string "\\`\\(https?://[^/]+\\).*" "\\1" (or foxel--url "")) "/"))

(defun foxel--fetch-image (src)
  "Get SRC in the background and show it in this buffer."
  (let ((buffer (current-buffer))
        (referer (foxel--referer)))
    (cond
     ((string-match "\\`data:image/[^,]*;base64," src)
      (let ((data (ignore-errors (base64-decode-string (url-unhex-string (substring src (match-end 0)))))))
        (run-at-time 0 nil #'foxel--image-arrived buffer src data)))
     ((string-match-p "\\`https?://" src)
      (setq foxel--image-queue
            (append foxel--image-queue
                    (list (lambda ()
                            (if (and (buffer-live-p buffer) (not (gethash src foxel--image-cache)))
                                (foxel--curl (list "--max-time" "20" "--max-filesize" "10000000"
                                                   "-H" "Accept: image/webp,image/png,image/svg+xml,image/*;q=0.8"
                                                   "-e" referer "--url" src)
                                             nil
                                             (lambda (ok data)
                                               (cl-decf foxel--image-active)
                                               (foxel--image-arrived buffer src (and ok data))
                                               (foxel--pump-images)))
                              (cl-decf foxel--image-active)
                              (foxel--pump-images))))))
      (foxel--pump-images)))))

(defun foxel--pump-images ()
  (while (and foxel--image-queue (< foxel--image-active foxel--image-parallel))
    (cl-incf foxel--image-active)
    (funcall (pop foxel--image-queue))))

(defun foxel--curl (args config callback)
  "Run curl with ARGS, feeding it CONFIG on standard input.
CALLBACK gets success and the output as a unibyte string."
  (let* ((buffer (generate-new-buffer " *foxel-curl*" t))
         (proc (make-process
                :name "foxel-curl" :buffer buffer :noquery t :connection-type 'pipe
                :coding 'binary :stderr nil
                :command `("curl" "-q" "-fsSLg" "--proto" "=http,https" "-A" ,foxel--agent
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

(defun foxel--item ()
  (or (get-text-property (point) 'foxel-item)
      (and (eolp) (not (bolp)) (get-text-property (1- (point)) 'foxel-item))))

(defconst foxel--file-regexp
  "\\.\\(pdf\\|epub\\|zip\\|gz\\|tgz\\|xz\\|bz2\\|zst\\|7z\\|rar\\|iso\\|dmg\\|exe\\|msi\\|deb\\|rpm\\|jar\\|apk\\|mp3\\|flac\\|docx?\\|xlsx?\\|pptx?\\)\\'")

(defun foxel--file-url-p (url)
  (let ((case-fold-search t))
    (string-match-p foxel--file-regexp (car (split-string url "[?#]")))))

(defun foxel-act (&optional new)
  "Do the obvious thing with the item at point.
Follow a link (in a NEW buffer with a prefix argument), press a button,
edit a field, or fold a section."
  (interactive "P")
  (let* ((item (or (foxel--item) (user-error "Nothing to act on here")))
         (href (plist-get item :href)))
    (pcase (plist-get item :type)
      ('section (foxel--toggle-section (plist-get item :kind)))
      ('button (foxel--click item 'change))
      ('field (foxel--edit (plist-get item :field)))
      ('image (foxel href new))
      ('external (if (string-match-p "\\`https?:" href) (foxel href new)
                   (user-error "Cannot open %s" href)))
      ('link
       (cond
        ((null href) (foxel--click item 'change))
        ((string-prefix-p "mailto:" href) (browse-url-mail href))
        ((not (string-match-p "\\`\\(https?\\|javascript\\|blob\\|file\\|data\\|about\\):" href))
         (user-error "Not opening %s" (foxel--sanitize href)))
        ((and new (string-match-p "\\`https?:" href)) (foxel href t))
        ((and (string-search "#" href)
              (equal (foxel--no-fragment href) (foxel--no-fragment foxel--url))
              (progn (push-mark nil t)
                     (foxel--goto-id (url-unhex-string (cadr (split-string href "#")))))))
        ((and (string-match-p "\\`https?:" href) (foxel--file-url-p href)
              (y-or-n-p (format "Download %s? " (file-name-nondirectory (car (split-string href "[?#]"))))))
         (foxel-download href))
        (t (foxel--click item (if (string-match-p "\\`https?:" href) 'page 'change))))))))

(defun foxel-act-mouse (event)
  "Act on the item clicked in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (foxel-act))

(defun foxel-act-new ()
  "Follow the link at point in a new buffer."
  (interactive)
  (foxel-act t))

(defun foxel--needs-page ()
  "Signal an error, or reload, if the engine no longer holds this page."
  (unless (and foxel--tab (foxel--live-p))
    (if foxel--url (progn (foxel--load foxel--url)
                          (user-error "The engine was restarted; reloading"))
      (user-error "No page here"))))

(defun foxel--perform (op arg expect &optional href)
  "Run OP with ARG and watch for EXPECT.
If the element is gone from the page, go to HREF or draw again."
  (foxel--needs-page)
  (foxel--remember-position)
  (setq foxel--message nil foxel--target href)
  (foxel--mark-item (plist-get arg :ref))
  (foxel--busy (if (and (eq expect 'page) href) (foxel--awaiting href) "Working"))
  (let ((old foxel--doc))
    (foxel--run op arg
                (lambda (value err)
                  (cond (err (foxel--idle (plist-get err :message)))
                        ((plist-get value :invalid)
                         (foxel--watch 'change old)
                         (message "Not sent. %s" (foxel--sanitize (plist-get value :invalid))))
                        ((plist-get value :gone)
                         (if (and href (string-match-p "\\`https?:" href)) (foxel--load href)
                           (message "That changed on the page; showing the current state")
                           (foxel--watch 'change old)))
                        (t (foxel--watch expect old)))))))

(defun foxel--click (item expect)
  (foxel--perform "click" (list :ref (plist-get item :ref)) expect (plist-get item :href)))

(defun foxel--edit (field)
  "Ask for a new value for FIELD and put it in the page."
  (when (plist-get field :disabled) (user-error "This field is disabled"))
  (let* ((ref (plist-get field :ref)) (kind (plist-get field :kind))
         (value (or (plist-get field :value) "")) (options (plist-get field :options))
         (label (plist-get field :label))
         (prompt (format "%s: " (if (string-empty-p (or label "")) kind (foxel--sanitize label))))
         (set (lambda (new &optional submit)
                (foxel--perform "set" (list :ref ref :value new :submit (if submit t :false))
                                (if submit 'page 'change)))))
    (pcase kind
      ((or "checkbox" "radio") (foxel--click (list :ref ref) 'change))
      ("select"
       (let* ((multiple (plist-get field :multiple))
              ;; Distinguish options that share a label.
              (names (cl-loop for o in options for i from 0
                              collect (if (cl-find o options :end i :test #'equal) (format "%s <%d>" o i) o)))
              (choice (if multiple (completing-read-multiple prompt names nil t)
                        (list (completing-read prompt names nil t nil nil value)))))
         (foxel--perform "set" (list :ref ref :indices
                                     (vconcat (delq nil (mapcar (lambda (c) (cl-position c names :test #'equal)) choice))))
                         'change)))
      ("textarea" (foxel--edit-long prompt value set))
      ("rich" (foxel--edit-long prompt value set))
      ("password" (funcall set (read-passwd prompt)))
      ("file" (foxel--upload ref (expand-file-name (read-file-name prompt nil nil t))))
      ("search" (funcall set (read-string prompt value) t))
      (_ (let ((hint (cdr (assoc kind '(("date" . "YYYY-MM-DD") ("time" . "HH:MM") ("month" . "YYYY-MM")
                                        ("week" . "YYYY-Www") ("datetime-local" . "YYYY-MM-DDTHH:MM")
                                        ("color" . "#rrggbb"))))))
           (when hint (setq prompt (format "%s(%s) " prompt hint)))
           (funcall set (if options (completing-read prompt options nil nil value)
                          (read-string prompt value))))))))

(defun foxel--edit-long (prompt value set)
  "Edit VALUE in a buffer of its own, then call SET."
  (let ((buffer (current-buffer)))
    (string-edit prompt value
                 (lambda (new)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer (funcall set new))))
                 :abort-callback #'ignore)))

(defun foxel--upload (ref file)
  "Attach FILE to the file input REF."
  (foxel--needs-page)
  (foxel--run "element" (list :ref ref)
              (lambda (value err)
                (let ((id (and (consp value) (cadr value))))
                  (if (or err (not (stringp id))) (message "The file field is gone")
                    (foxel--request foxel--tab "POST" (format "/element/%s/value" id)
                                    (foxel--json (list :text file))
                                    (lambda (_ err)
                                      (if err (message "%s" (plist-get err :message))
                                        (foxel--watch 'change foxel--doc)))))))))

(defun foxel-submit ()
  "Submit the form around the nearest field at or before point."
  (interactive)
  (foxel--needs-document)
  (let ((position (point)) item)
    (cl-flet ((field-at (p) (let ((i (get-text-property p 'foxel-item)))
                              (and (eq (plist-get i :type) 'field) i))))
      (setq item (field-at position))
      (while (and (not item) (> position (point-min)))
        (setq position (previous-single-property-change position 'foxel-item nil (point-min))
              item (field-at position)))
      (unless item (user-error "No form field before point"))
      (foxel--perform "submit" (list :ref (plist-get item :ref)) 'page))))

(defun foxel-site-search ()
  "Search this site through its own search box."
  (interactive)
  (foxel--needs-page)
  (foxel--run "search" nil
              (lambda (value _)
                (let ((buffer (current-buffer)))
                  (run-at-time
                   0 nil
                   (lambda ()
                     (with-current-buffer buffer
                       (if (not value) (message "No search box on this page")
                         (foxel--perform "set" (list :ref (plist-get value :ref) :submit t
                                                     :value (read-string (format "Search %s: " (foxel--host foxel--url))))
                                         'page)))))))))

(defun foxel--needs-document ()
  "Signal an error in the live view, which has no document to work on."
  (when foxel--live (user-error "Not in the live view; M leaves it")))

(defun foxel--toggle-section (kind)
  (setq foxel--open (if (member kind foxel--open) (remove kind foxel--open)
                      (cons kind foxel--open)))
  (foxel--render))

(defun foxel-toggle-sections ()
  "Unfold every page region, or fold them all."
  (interactive)
  (foxel--needs-document)
  (setq foxel--open (unless foxel--open (mapcar #'car foxel--section-names)))
  (foxel--render))

(defun foxel-toggle-navigation ()
  "Fold or unfold the site navigation and go to it."
  (interactive)
  (foxel--needs-document)
  (unless (seq-some (lambda (s) (equal (plist-get s :kind) "nav")) (plist-get foxel--page :sections))
    (user-error "This page has no navigation"))
  (foxel--toggle-section "nav")
  (when (member "nav" foxel--open)
    (push-mark nil t)
    (goto-char (point-min))
    (while (not (equal (plist-get (get-text-property (point) 'foxel-item) :kind) "nav"))
      (goto-char (next-single-property-change (point) 'foxel-item nil (point-max))))))

;;;; Moving around

(defun foxel--move (direction)
  "Go to the next item in DIRECTION, 1 or -1."
  (let* ((step (if (> direction 0) #'next-single-property-change #'previous-single-property-change))
         (here (plist-get (foxel--item) :ref)) (position (point)) found)
    (while (and (not found) (setq position (funcall step position 'foxel-item)))
      (let ((item (get-text-property position 'foxel-item)))
        (when (and item (not (equal (plist-get item :ref) here)))
          (setq found position))))
    (unless found (user-error "No more items"))
    ;; Land on the start of an item reached from behind.
    (goto-char (if (and (< direction 0) (> found (point-min))
                        (eq (get-text-property (1- found) 'foxel-item) (get-text-property found 'foxel-item)))
                   (previous-single-property-change found 'foxel-item nil (point-min))
                 found))))

(defun foxel-next () "Go to the next link, button or field." (interactive) (foxel--move 1))
(defun foxel-previous () "Go to the previous link, button or field." (interactive) (foxel--move -1))

(defun foxel--headings ()
  "Headings of the buffer as (TEXT LEVEL POSITION)."
  (let ((position (point-min)) result)
    (while position
      (when-let* ((level (get-text-property position 'foxel-heading)))
        (push (list (save-excursion (goto-char position)
                                    (string-trim (buffer-substring-no-properties (pos-bol) (pos-eol))))
                    level position)
              result))
      (setq position (next-single-property-change position 'foxel-heading)))
    (nreverse result)))

(defun foxel-next-heading ()
  "Go to the next heading."
  (interactive)
  (goto-char (or (seq-find (lambda (p) (> p (point))) (mapcar #'caddr (foxel--headings)))
                 (user-error "No heading below"))))

(defun foxel-previous-heading ()
  "Go to the previous heading."
  (interactive)
  (goto-char (or (car (last (seq-filter (lambda (p) (< p (point))) (mapcar #'caddr (foxel--headings)))))
                 (user-error "No heading above"))))

(defun foxel-next-field ()
  "Go to the next form field, starting over at the end."
  (interactive)
  (let ((fields (cl-loop with p = (point-min)
                         while p
                         when (eq (plist-get (get-text-property p 'foxel-item) :type) 'field) collect p
                         do (setq p (next-single-property-change p 'foxel-item)))))
    (goto-char (or (seq-find (lambda (p) (> p (point))) fields) (car fields)
                   (user-error "No form fields on this page")))))

(defun foxel-jump (&optional new)
  "Choose any link or button on the page by name and act on it.
With a prefix argument open it in a NEW buffer."
  (interactive "P")
  (let ((position (point-min)) seen choices)
    (while position
      (let* ((item (get-text-property position 'foxel-item))
             (end (next-single-property-change position 'foxel-item)))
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
      (foxel-act new))))

(defun foxel--travel (path)
  "Go through the engine's history: PATH is /back or /forward."
  (foxel--needs-page)
  (foxel--remember-position)
  (setq foxel--restore t foxel--target nil)
  (foxel--busy (if (equal path "/back") "Going back" "Going forward"))
  (let ((old foxel--doc))
    (foxel--request foxel--tab "POST" path "{}"
                    (lambda (_ err)
                      (if err (foxel--idle (plist-get err :message))
                        (foxel--watch 'travel old))))))

(defun foxel-back () "Go back one page." (interactive) (foxel--travel "/back"))
(defun foxel-forward () "Go forward one page." (interactive) (foxel--travel "/forward"))

(defun foxel-reload ()
  "Load the page again."
  (interactive)
  (unless foxel--url (user-error "No page here"))
  (if (not (and foxel--tab (foxel--live-p))) (foxel--load foxel--url)
    (setf (alist-get foxel--url foxel--positions nil nil #'equal) (point))
    (setq foxel--restore t foxel--target nil)
    (foxel--busy "Reloading")
    (let ((old foxel--doc))
      (foxel--request foxel--tab "POST" "/refresh" "{}"
                      (lambda (_ err)
                        (if err (foxel--idle (plist-get err :message))
                          (foxel--watch 'document old)))))))

(defun foxel-refresh ()
  "Show the page as it is now, without loading it again."
  (interactive)
  (foxel--needs-page)
  (foxel--extract nil))

(defun foxel-cancel ()
  "Stop waiting for the page to settle."
  (interactive)
  (foxel--idle)
  (when (and foxel--tab (foxel--live-p)) (foxel--extract nil)))

(defun foxel-up ()
  "Go to the parent of this URL."
  (interactive)
  (let* ((url (directory-file-name (car (split-string (or foxel--url "") "[?#]"))))
         (up (file-name-directory url)))
    (if (and up (string-match-p "\\`https?://[^/]+/" up)) (foxel--load up)
      (user-error "Already at the top"))))

;;;; Views and export

(defun foxel-toggle-article ()
  "Switch between the whole page and just its article."
  (interactive)
  (when foxel--live (foxel-live-mode -1))
  (setq foxel--article (not foxel--article) foxel--raw nil)
  (if (and foxel--tab (foxel--live-p)) (foxel--extract nil) (foxel--render)))

(defun foxel-toggle-images ()
  "Show or hide images in this buffer."
  (interactive)
  (foxel--needs-document)
  (setq foxel--show-images (not foxel--show-images))
  (foxel--render))

;; A screenshot takes clicks, for what cannot be drawn as text: maps, canvas
;; applications, and frames of other sites.

(defvar-local foxel--shot-page nil "The page buffer this screenshot shows.")
(defvar-local foxel--shot-size nil "Width and height of the screenshot, in pixels.")
(defvar-local foxel--shot-serial 0 "Counts clicks; outdated follow-ups are dropped.")

(defvar-keymap foxel-screenshot-mode-map
  "<down-mouse-1>" #'ignore
  "<mouse-1>" #'foxel-screenshot-click
  "<double-mouse-1>" #'foxel-screenshot-click
  "<triple-mouse-1>" #'foxel-screenshot-click
  "." #'foxel-screenshot-refresh)

(define-derived-mode foxel-screenshot-mode image-mode "Foxel-Shot"
  "A picture of a page.  Clicking in it clicks in the page."
  (setq-local revert-buffer-function (lambda (&rest _) (foxel-screenshot-refresh))))

(defun foxel--shot-draw (data page title)
  "Show the PNG image DATA of the buffer PAGE, titled TITLE, in this buffer."
  (let ((inhibit-read-only t) (known (derived-mode-p 'foxel-screenshot-mode)))
    (unless (and known (equal data (buffer-substring-no-properties (point-min) (point-max))))
      (unless known (fundamental-mode))
      (erase-buffer)
      (set-buffer-multibyte nil)
      (insert data)
      (set-buffer-modified-p nil)
      ;; The mode itself would forget how the image is zoomed and scrolled.
      (if known (image-toggle-display-image) (foxel-screenshot-mode)))
    (cl-flet ((int (at) (cl-loop for i from at below (+ at 4) for n = (aref data i)
                                 then (+ (* 256 n) (aref data i)) finally return n)))
      (setq foxel--shot-size (cons (int 16) (int 20))))
    (setq foxel--shot-page page
          header-line-format
          (concat (string-replace "%" "%%" (foxel--sanitize (or title "")))
                  (propertize "  click works in the page, . looks again, q closes"
                              'face 'foxel-meta)))))

(defun foxel--shoot (callback)
  "Take a screenshot of this page and call CALLBACK in its buffer."
  (let ((page (current-buffer)))
    (foxel--request foxel--tab "GET" "/screenshot" nil
                    (lambda (value err)
                      (if err (message "%s" (plist-get err :message))
                        (let ((title (plist-get foxel--page :title)))
                          (with-current-buffer (get-buffer-create "*foxel-screenshot*")
                            (foxel--shot-draw (base64-decode-string value) page title)
                            (funcall callback))))))))

(defun foxel-screenshot ()
  "Show the page as the engine paints it.  Clicks there reach the page."
  (interactive)
  (foxel--needs-page)
  (foxel--shoot (lambda ()
                  (cl-incf foxel--shot-serial)
                  (pop-to-buffer (current-buffer)))))

(defmacro foxel--in-shot-page (&rest body)
  "Run BODY in the page that this screenshot shows."
  (declare (indent 0))
  `(progn
     (unless (buffer-live-p foxel--shot-page) (user-error "That page is closed"))
     (with-current-buffer foxel--shot-page
       (foxel--needs-page)
       ,@body)))

(defun foxel-screenshot-refresh ()
  "Take the screenshot again."
  (interactive nil foxel-screenshot-mode)
  (foxel--in-shot-page (foxel--shoot #'ignore)))

(defun foxel--shot-point (posn)
  "The place in the page, as (X . Y), at the mouse position POSN."
  (let ((at (posn-object-x-y posn)) (size (posn-object-width-height posn)))
    (when (and (posn-image posn) foxel--shot-size (> (car size) 0) (> (cdr size) 0))
      (cl-flet ((scale (n of real) (max 0 (min (1- real) (/ (* n real) of)))))
        (cons (scale (car at) (car size) (car foxel--shot-size))
              (scale (cdr at) (cdr size) (cdr foxel--shot-size)))))))

(defun foxel-screenshot-click (event)
  "Click in the page where EVENT is in its picture."
  (interactive "e" foxel-screenshot-mode)
  (let ((shot (window-buffer (posn-window (event-start event)))))
    (with-current-buffer shot
      (when-let* ((place (foxel--shot-point (event-start event))))
        (let ((serial (cl-incf foxel--shot-serial)))
          (foxel--in-shot-page
            (foxel--remember-position)
            (setq foxel--message nil foxel--target nil)
            (foxel--busy "Working")
            (let ((old foxel--doc))
              (foxel--request
               foxel--tab "POST" "/actions"
               (foxel--json
                (list :actions
                      (vector (list :type "pointer" :id "mouse"
                                    :parameters '(:pointerType "mouse")
                                    :actions
                                    (vector (list :type "pointerMove" :duration 0
                                                  :x (car place) :y (cdr place))
                                            '(:type "pointerDown" :button 0)
                                            '(:type "pointerUp" :button 0))))))
               (lambda (_ err)
                 (if err (progn (foxel--idle (plist-get err :message))
                                (message "%s" (plist-get err :message)))
                   (foxel--watch 'change old)
                   (foxel--shot-follow shot serial '(0.3 1 2 3 5))))))))))))

(defun foxel--shot-follow (shot serial delays)
  "Update the buffer SHOT after each of DELAYS, unless SERIAL is outdated."
  (when delays
    (run-at-time
     (car delays) nil
     (lambda ()
       (when (and (buffer-live-p shot) (get-buffer-window shot t))
         (with-current-buffer shot
           (when (and (= serial foxel--shot-serial) (buffer-live-p foxel--shot-page))
             (with-current-buffer foxel--shot-page
               (when (and foxel--tab (foxel--live-p))
                 (foxel--shoot
                  (lambda () (foxel--shot-follow shot serial (cdr delays)))))))))))))

(defun foxel--url-at-point ()
  (let ((href (plist-get (foxel--item) :href)))
    (or href foxel--url (user-error "No URL here"))))

(defun foxel-external ()
  "Open the page in the desktop browser."
  (interactive)
  (funcall (or browse-url-secondary-browser-function #'browse-url-default-browser)
           (or foxel--url (user-error "No page here"))))

(defun foxel-copy-url (&optional page)
  "Copy the URL of the link at point, or of the page.
With a prefix argument always take the PAGE."
  (interactive "P")
  (let ((url (if page foxel--url (foxel--url-at-point))))
    (kill-new url)
    (message "Copied %s" url)))

(defun foxel--with-cookies (url callback)
  "Call CALLBACK with curl configuration for the cookies to send to URL.
That is nil unless URL is on the host of this page."
  (if (not (and foxel--tab (foxel--live-p)
                (string-prefix-p "https:" url)
                (equal (url-host (url-generic-parse-url url))
                       (url-host (url-generic-parse-url (or foxel--url ""))))))
      (funcall callback nil)
    (foxel--request
     foxel--tab "GET" "/cookie" nil
     (lambda (cookies _)
       (funcall callback
                ;; For standard input, where other users cannot see it.
                (and cookies
                     (format "header = \"Cookie: %s\"\n"
                             (replace-regexp-in-string
                              "[\\\"]" "\\\\\\&"
                              (mapconcat (lambda (c) (replace-regexp-in-string
                                                      "[\r\n]" ""
                                                      (format "%s=%s" (plist-get c :name) (plist-get c :value))))
                                         cookies "; ")))))))))

(defun foxel-download (url)
  "Save URL, by default the link at point, with the cookies of this page."
  (interactive (list (foxel--url-at-point)))
  (unless (string-match-p "\\`https?://" url) (user-error "Cannot download %s" url))
  (let* ((name (replace-regexp-in-string
                "[/\0]\\|\\`\\.+" "_"
                (url-unhex-string (file-name-nondirectory (car (split-string url "[?#]"))))))
         (directory (file-name-as-directory (expand-file-name foxel-download-directory)))
         (file (read-file-name "Save as: " directory nil nil (if (string-empty-p name) "index.html" name)))
         (file (expand-file-name file))
         (fetch
          (lambda (config)
            (foxel--curl
             (list "-o" file "--url" url) config
             (lambda (ok _)
               (if (not ok) (message "Download of %s failed" url)
                 (message "Saved %s" (abbreviate-file-name file))
                 (when (string-suffix-p ".pdf" file t) (find-file-other-window file))))))))
    (when (and (file-exists-p file) (not (y-or-n-p (format "Overwrite %s? " file))))
      (user-error "Not overwritten"))
    (make-directory (file-name-directory file) t)
    (message "Downloading %s…" (file-name-nondirectory file))
    (foxel--with-cookies url fetch)))

;;;; Opening in other programs

(defconst foxel--media-regexps
  '((image . "\\.\\(jpe?g\\|png\\|gif\\|webp\\|avif\\|svg\\|bmp\\|tiff?\\|jxl\\|heic\\)\\'")
    (video . "\\.\\(mp4\\|m4v\\|webm\\|mkv\\|mov\\|avi\\|ogv\\|mpe?g\\|m3u8\\)\\'")
    (audio . "\\.\\(mp3\\|m4a\\|ogg\\|oga\\|opus\\|flac\\|wav\\|aac\\)\\'")))

(defun foxel--media-kind (url)
  "What URL is by its name: `image', `video', `audio' or nil."
  (let ((case-fold-search t) (name (file-name-nondirectory (car (split-string url "[?#]")))))
    ;; "File:Cat.jpg" is how wikis call the page about a file.
    (unless (string-match-p ":\\|%3A" name)
      (car (seq-find (lambda (kind) (string-match-p (cdr kind) name)) foxel--media-regexps)))))

(defconst foxel--youtube-regexp
  (concat "\\`https?://\\(?:\\(?:www\\.\\|m\\.\\|music\\.\\)?youtube\\(?:-nocookie\\)?\\.com/"
          "\\(?:watch\\?\\(?:.*&\\)?v=\\|\\(?:shorts\\|live\\|embed\\|v\\)/\\)\\|youtu\\.be/\\)[[:alnum:]_-]")
  "Addresses of YouTube videos, which mpv plays by itself through yt-dlp.")

(defun foxel--spawn (program &rest args)
  "Start PROGRAM with ARGS on its own, so that it outlives Emacs."
  (unless (executable-find program) (user-error "%s is not installed" program))
  (let ((default-directory temporary-file-directory))
    (apply #'call-process program nil 0 nil args)))

(defun foxel--open-player (url kind)
  "Stream URL in the desktop's program for KIND, `video' or `audio'.
xdg-open would only see a web address and start the browser."
  (let ((app (and (executable-find "gtk-launch")
                  (with-temp-buffer
                    (ignore-errors
                      (call-process "xdg-mime" nil '(t nil) nil "query" "default"
                                    (if (eq kind 'video) "video/mp4" "audio/mpeg")))
                    (string-trim (buffer-string))))))
    (if (member app '(nil "")) (foxel--spawn "xdg-open" url)
      (foxel--spawn "gtk-launch" app url))
    (message "Opening the %s…" kind)))

(defun foxel--open-image (url)
  "Open the picture at URL in the desktop's program for it."
  (let ((show (lambda (data)
                (let ((type (and data (image-type-from-data data))))
                  (if (not type)        ; a page after all, or refused to curl
                      (if (string-prefix-p "data:" url) (message "Cannot read this picture")
                        (foxel--spawn "xdg-open" url))
                    (let ((file (make-temp-file "foxel-" nil (format ".%s" type)))
                          (coding-system-for-write 'binary))
                      (write-region data nil file nil 'silent)
                      (foxel--spawn "xdg-open" file))))))
        (cached (gethash url foxel--image-cache)))
    (message "Opening the picture…")
    (cond
     ((stringp cached) (funcall show cached))
     ((string-match "\\`data:image/[^,]*;base64," url)
      (funcall show (ignore-errors (base64-decode-string (url-unhex-string (substring url (match-end 0)))))))
     ((string-prefix-p "data:" url) (user-error "Cannot read this picture"))
     (t (let ((referer (foxel--referer)))
          (foxel--with-cookies
           url (lambda (config)
                 (foxel--curl (list "--max-time" "60" "--max-filesize" "100000000"
                                    "-H" "Accept: image/*" "-e" referer "--url" url)
                              config (lambda (ok data) (funcall show (and ok data)))))))))))

(defun foxel--open (url &optional kind)
  "Open URL, a KIND of thing if that is known, outside Emacs."
  ;; The page chose the address; do not let it start just any program.
  (unless (string-match-p (if (eq kind 'image) "\\`\\(https?\\|data\\):" "\\`\\(https?\\|mailto\\):") url)
    (user-error "Not opening %s" (truncate-string-to-width (foxel--sanitize url) 60 nil nil "…")))
  (pcase (or kind (and (string-match-p foxel--youtube-regexp url) (executable-find "mpv") 'youtube)
             (foxel--media-kind url))
    ('youtube (foxel--spawn "mpv" "--player-operation-mode=pseudo-gui" "--" url)
              (message "Opening the video in mpv…"))
    ('image (foxel--open-image url))
    ((and kind (or 'video 'audio)) (foxel--open-player url kind))
    (_ (foxel--spawn "xdg-open" url)
       (message "Opening %s" (foxel--sanitize url)))))

(defun foxel--open-best (link media kind picture page)
  "Open the first there is of a video or sound, a LINK, a picture and PAGE.
MEDIA is the address of something of KIND; PICTURE prefers it to LINK."
  (cond ((and media (or picture (null link) (memq kind '(video audio)))) (foxel--open media kind))
        ((or link page) (foxel--open (or link page)))
        (t (user-error "Nothing to open here"))))

(defun foxel-open (&optional picture)
  "Open what is at point with the desktop's own program for it.
Videos and sound go to the media player, YouTube videos to mpv, pictures
to the image viewer, and links, or the page if there is nothing at point,
to the browser.
A picture that is a link opens the link; with a prefix argument, or
non-nil PICTURE, the picture."
  (interactive "P")
  (if foxel--live (foxel-live--open picture)
    (let* ((item (foxel--item)) (href (plist-get item :href))
           (image (or (get-text-property (point) 'foxel-image)
                      (and (eolp) (not (bolp)) (get-text-property (1- (point)) 'foxel-image))))
           (kind (car (memq (intern (format "%s" (plist-get item :kind))) '(video audio)))))
      (foxel--open-best (and href (string-match-p "\\`\\(https?\\|mailto\\):" href)
                             (not kind) (not (eq (plist-get item :type) 'image)) href)
                        (if kind href image) (or kind 'image) picture foxel--url))))

;;;; Buffers as tabs

(defun foxel-switch ()
  "Switch to another foxel buffer by title."
  (interactive)
  (let ((names (mapcar #'buffer-name (remq (current-buffer) (foxel--buffers)))))
    (unless names (user-error "No other foxel buffer"))
    (pop-to-buffer-same-window (completing-read "Tab: " names nil t))))

(defun foxel--cycle (step)
  (let* ((tabs (sort (foxel--buffers) (lambda (a b) (< (buffer-local-value 'foxel--serial a)
                                                       (buffer-local-value 'foxel--serial b)))))
         (here (or (cl-position (current-buffer) tabs) 0)))
    (switch-to-buffer (nth (mod (+ here step) (length tabs)) tabs))))

(defun foxel-next-tab () "Switch to the next foxel buffer." (interactive) (foxel--cycle 1))
(defun foxel-previous-tab () "Switch to the previous foxel buffer." (interactive) (foxel--cycle -1))

(defvar foxel--serials 0)
(defvar-local foxel--serial 0 "Creation order of this buffer.")

(defun foxel--killed ()
  "Close this buffer's tab, and the engine if it was the last."
  (when foxel--spinner (cancel-timer foxel--spinner))
  (when (and foxel--tab foxel--session (foxel--live-p))
    (foxel--enqueue foxel--tab "DELETE" "/window" nil
                    (lambda (&rest _) (setq foxel--current nil))))
  (unless (remq (current-buffer) (foxel--buffers))
    (when foxel--shutdown-timer (cancel-timer foxel--shutdown-timer))
    (setq foxel--shutdown-timer
          (run-at-time foxel-idle-shutdown nil
                       (lambda () (unless (foxel--buffers) (foxel-stop)))))))

(defun foxel--bookmark ()
  `(,(or (plist-get foxel--page :title) foxel--url)
    (location . ,foxel--url) (handler . foxel-bookmark-jump)))

;;;###autoload
(defun foxel-bookmark-jump (bookmark)
  "Open the page of BOOKMARK."
  (set-buffer (foxel (bookmark-prop-get bookmark 'location) t)))

;;;; Mode

(defconst foxel--bindings
  ;; emacs keys, evil keys, command
  '(("RET" "RET" foxel-act)
    ("M-RET" "M-RET" foxel-act-new)
    ("TAB" "TAB" foxel-next)
    ("<backtab>" "<backtab>" foxel-previous)
    ("G" "o" foxel)
    ("N" "O" foxel-new)
    ("f" "f" foxel-jump)
    ("i" "gi" foxel-next-field)
    ("s" "s" foxel-site-search)
    ("C-c C-c" "C-c C-c" foxel-submit)
    ("C-c C-k" "C-c C-k" foxel-cancel)
    ("l" "H" foxel-back)
    ("r" "L" foxel-forward)
    ("^" "^" foxel-up)
    ("g" "gr" foxel-reload)
    ("." "." foxel-refresh)
    ("n" "]]" foxel-next-heading)
    ("p" "[[" foxel-previous-heading)
    ("t" "gn" foxel-toggle-navigation)
    ("T" "za" foxel-toggle-sections)
    ("R" "R" foxel-toggle-article)
    ("M" "M" foxel-live-mode)
    ("I" "I" foxel-toggle-images)
    ("S" "S" foxel-screenshot)
    ("w" "yu" foxel-copy-url)
    ("d" "d" foxel-download)
    ("&" "&" foxel-external)
    ("o" "gx" foxel-open)
    ("a" "a" foxel-bookmark)
    ("A" "A" foxel-edit-bookmarks)
    ("b" "gb" foxel-switch)
    ("M-n" "gt" foxel-next-tab)
    ("M-p" "gT" foxel-previous-tab)
    ("q" "q" quit-window))
  "Keys of `foxel-mode': plain, in evil normal state, and command.")

(defun foxel--fit-columns (window)
  "How wide to draw in WINDOW, which may be nil."
  (min foxel-width (if window (- (window-body-width window) 2) foxel-width)))

(defun foxel--resized (window)
  "Redraw soon if WINDOW, showing this buffer, now needs another width."
  (let ((buffer (window-buffer window)))
    (run-at-time 0.1 nil
                 (lambda ()
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (when-let* ((window (get-buffer-window nil t)))
                         (when (and foxel--page foxel--drawn-columns
                                    (/= foxel--drawn-columns (foxel--fit-columns window)))
                           (foxel--render)))))))))

(defvar foxel-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (pcase-dolist (`(,key ,_ ,command) foxel--bindings) (keymap-set map key command))
    map))

(define-derived-mode foxel-mode special-mode "Foxel"
  "Read the web in one consistent format.
Each buffer is one browser tab.

\\{foxel-mode-map}
With evil, normal state has its own keys; see `foxel--bindings'."
  (setq-local header-line-format '(:eval (foxel--header))
              truncate-lines nil
              word-wrap t
              indent-tabs-mode nil
              bidi-paragraph-direction nil
              revert-buffer-function (lambda (&rest _) (foxel-reload))
              bookmark-make-record-function #'foxel--bookmark
              imenu-create-index-function
              (lambda () (mapcar (lambda (h) (cons (concat (make-string (* 2 (max 0 (- (cadr h) 2))) ?\s) (car h))
                                                   (caddr h)))
                                 (foxel--headings)))
              foxel--show-images foxel-images
              foxel--serial (cl-incf foxel--serials))
  (buffer-disable-undo)
  (when (fboundp 'display-line-numbers-mode) (display-line-numbers-mode -1))
  (add-hook 'window-size-change-functions #'foxel--resized nil t)
  (add-hook 'kill-buffer-hook #'foxel--killed nil t))

(with-eval-after-load 'evil
  (evil-set-initial-state 'foxel-mode 'normal)
  (pcase-dolist (`(,_ ,key ,command) foxel--bindings)
    (evil-define-key* 'normal foxel-mode-map (kbd key) command))
  (evil-set-initial-state 'foxel-screenshot-mode 'normal)
  (dolist (key '("<down-mouse-1>" "<mouse-1>" "<double-mouse-1>" "<triple-mouse-1>" "."))
    (evil-define-key* 'normal foxel-screenshot-mode-map
      (kbd key) (keymap-lookup foxel-screenshot-mode-map key)))
  (evil-define-key* 'normal foxel-screenshot-mode-map "q" #'quit-window))

(provide 'foxel)
;;; foxel.el ends here
