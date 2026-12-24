;;; eopengrok.el --- opengrok interface for emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Youngjoo Lee

;; Author: Youngjoo Lee <youngker@gmail.com>
;; Version: 1.15.1
;; Keywords: tools
;; Package-Requires: ((emacs "28.1") (s "1.13.1") (dash "2.20.0") (magit "4.7.2"))

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; opengrok interface for Emacs
;;
;; See documentation on https://github.com/youngker/eopengrok.el

;;; Code:

(require 's)
(require 'dash)
(require 'magit)
(require 'cl-lib)
(require 'xref)
(require 'compile)
(require 'json)

(defvar eopengrok-pending-output nil)
(defvar eopengrok-last-filename nil)
(defvar eopengrok-page nil)
(defvar eopengrok-mode-line-status 'not-running)
(defvar eopengrok--line-overlay nil)

(defconst eopengrok-buffer "*eopengrok*")
(defconst eopengrok-indexing-buffer "*eopengrok-indexing*")
(defconst eopengrok-server-buffer "*eopengrok-server*")

(defconst eopengrok-server-version "1.15.1"
  "Version of clj-opengrok to download, it has to match this package.")

(defconst eopengrok--configuration ".opengrok/configuration.xml"
  "File marking the root directory of an indexed project.")

(defconst eopengrok-history-regexp
  "^\\([[:lower:][:upper:]]?:?.*?\\)::[ \t]+\\(\\w+\\)\\(.*\\)")

(defconst eopengrok-source-regexp
  "^\\([[:lower:][:upper:]]?:?.*?\\):\\([0-9]+\\):\\(.*\\)")

(defconst eopengrok-page-separator-regexp
  "^clj-opengrok> \\([0-9]+\\)/\\([0-9]+\\)")

(defgroup eopengrok nil
  "Opengrok interface for EMACS."
  :prefix "eopengrok-"
  :group 'applications)

(defcustom eopengrok-abbreviate-filename 80
  "Abbreviate filename length."
  :type 'number
  :group 'eopengrok)

(defcustom eopengrok-mode-line '(:eval (eopengrok--mode-line-page))
  "Mode line lighter for eopengrok."
  :group 'eopengrok
  :type 'sexp
  :risky t)

(defcustom eopengrok-mode-line-prefix "EOG"
  "Mode line prefix."
  :group 'eopengrok
  :type 'string)

(defcustom eopengrok-ignore-file-or-directory nil
  "Files or directories to ignore when indexing, separated by colons.
For example \"out:*.o:*.jar\".  If nil, use the default list of clj-opengrok,
otherwise this value replaces that list."
  :group 'eopengrok
  :type '(choice (const :tag "Default of clj-opengrok" nil)
                 (string :tag "Colon separated list")))

(defcustom eopengrok-program nil
  "Name or path of the clj-opengrok executable.
If nil, download it to `eopengrok-install-directory' when it is first needed."
  :group 'eopengrok
  :risky t
  :type '(choice (const :tag "Download automatically" nil)
                 (string :tag "Name or path")))

(defcustom eopengrok-install-directory (locate-user-emacs-file "eopengrok/")
  "Directory where clj-opengrok is downloaded to."
  :group 'eopengrok
  :risky t
  :type 'directory)

(defcustom eopengrok-download-url
  "https://github.com/youngker/clj-opengrok/releases/download"
  "URL with a directory of zipped clj-opengrok executables for each version."
  :group 'eopengrok
  :risky t
  :type 'string)

(defcustom eopengrok-server-port 7878
  "Port on 127.0.0.1 where the clj-opengrok server listens."
  :group 'eopengrok
  :type 'integer)

(defcustom eopengrok-server-timeout 30
  "Seconds to wait for the clj-opengrok server to start."
  :group 'eopengrok
  :type 'number)

(defface eopengrok-file-face
  '((t :inherit xref-file-header))
  "Face for files."
  :group 'eopengrok)

(defface eopengrok-info-face
  '((t :inherit xref-line-number))
  "Face for info."
  :group 'eopengrok)

(defface eopengrok-source-face
  '((t nil))
  "Face for source."
  :group 'eopengrok)

(defface eopengrok-highlight-face
  '((t :inherit xref-match))
  "Face for highlight item."
  :group 'eopengrok)

(defface eopengrok-highlight-line-face
  '((t :inherit hl-line))
  "Face for highlight line."
  :group 'eopengrok)

(defun eopengrok-resume ()
  "Resume *eopengrok* buffer."
  (interactive)
  (when (get-buffer eopengrok-buffer)
    (pop-to-buffer eopengrok-buffer)))

(defun eopengrok-quit ()
  "Quit `eopengrok-mode'."
  (interactive)
  (if eopengrok--line-overlay
      (delete-overlay eopengrok--line-overlay))
  (let* ((buf (current-buffer))
         (proc (get-buffer-process buf)))
    (when (process-live-p proc)
      (if (eq (process-type proc) 'network)
          (delete-process proc)
        (kill-process proc)
        (sleep-for 0.1)))
    (kill-buffer buf)))

(defun eopengrok--project-root ()
  "Return the root of the closest indexed project."
  (let ((root (locate-dominating-file (expand-file-name default-directory)
                                      eopengrok--configuration)))
    (if root
        (expand-file-name root)
      (user-error "No index found, run `eopengrok-create-index' first"))))

(defconst eopengrok--option-keys
  '(("-R" . :dir) ("--conf" . :dir)
    ("-d" . :def) ("--def" . :def)
    ("-r" . :ref) ("--ref" . :ref)
    ("-p" . :path) ("--path" . :path)
    ("-h" . :hist) ("--hist" . :hist)
    ("-f" . :text) ("--text" . :text)
    ("-t" . :type) ("--type" . :type)
    ("-o" . :sort) ("--sort" . :sort)
    ("-q" . :quiet) ("--quiet" . :quiet))
  "Command line options of a search and their keys in a server request.")

(defun eopengrok--parse-options (text)
  "Convert command line options in TEXT to a plist of request keys."
  (let ((args (split-string text " " t))
        options)
    (while args
      (let* ((arg (pop args))
             (value nil)
             (key (cdr (assoc arg eopengrok--option-keys))))
        ;; --def=main and -dmain
        (when (and (not key)
                   (or (string-match "\\`\\(--[a-z]+\\)=\\(.+\\)\\'" arg)
                       (string-match "\\`\\(-[a-zA-Z]\\)\\(.+\\)\\'" arg)))
          (setq value (match-string 2 arg)
                key (cdr (assoc (match-string 1 arg) eopengrok--option-keys))))
        (when (or (not key) (and value (eq key :quiet)))
          (user-error "Unknown search option: %s" arg))
        (setq options
              (plist-put options key
                         (or (eq key :quiet)
                             value
                             (pop args)
                             (user-error "Missing value for %s" arg))))))
    options))

(defun eopengrok--search-option (dir text key)
  "Return a plist of search options from DIR, TEXT and KEY.
Without KEY, TEXT holds command line options such as \"-d main -t c\"."
  (if key
      (list :dir dir key text)
    (let ((options (eopengrok--parse-options text)))
      (plist-put options :dir
                 (expand-file-name (or (plist-get options :dir) dir))))))

(defmacro eopengrok--properties-region (props &rest body)
  "Add PROPS and Execute BODY to all the text it insert."
  (let ((start (gensym)))
    `(let ((,start (point)))
       (prog1 (progn ,@body)
         (add-text-properties ,start (point) ,props)))))

(defun eopengrok--get-properties (pos)
  "Get properties at POS."
  (list (get-text-property pos :name)
        (get-text-property pos :info)))

(defun eopengrok--highlight-current-line ()
  "Make overlay in current line."
  (let ((s (line-beginning-position))
        (e (1+ (line-end-position))))
    (if eopengrok--line-overlay
        (move-overlay eopengrok--line-overlay s e (current-buffer))
      (setq eopengrok--line-overlay (make-overlay s e)))
    (overlay-put eopengrok--line-overlay 'face 'eopengrok-highlight-line-face)
    (recenter)))

(defun eopengrok--open-file ()
  "Open with `find-file-other-window'."
  (-when-let ((file number)
              (eopengrok--get-properties (point)))
    (find-file-other-window file)
    (goto-char (point-min))
    (forward-line (1- number))
    (eopengrok--highlight-current-line)))

(defun eopengrok--show-commit (noselect)
  "Display `magit-show-commit' with NOSELECT."
  (-when-let* (((file commit-id) (eopengrok--get-properties (point))))
    (setq default-directory (file-name-directory file))
    (let ((magit-display-buffer-noselect noselect))
      (magit-git-string "rev-parse" "--show-toplevel")
      (magit-show-commit commit-id))))

(defun eopengrok-jump-to-source ()
  "Jump point to the other window."
  (interactive)
  (if (numberp (get-text-property (point) :info))
      (eopengrok--open-file)
    (eopengrok--show-commit nil))
  (delete-overlay eopengrok--line-overlay)
  (xref-push-marker-stack (point-marker)))

(defun eopengrok-move-line (pfn lfn)
  "Move point with PFN and LFN."
  (with-current-buffer (current-buffer)
    (-when-let (pos (funcall pfn (save-excursion
                                   (funcall lfn) (point)) :info))
      (goto-char pos)
      (beginning-of-line)
      (save-selected-window
        (if (numberp (get-text-property (point) :info))
            (eopengrok--open-file)
          (eopengrok--show-commit nil))))))

(defun eopengrok-next-line ()
  "Move point to the next search result, if one exists."
  (interactive)
  (eopengrok-move-line #'next-single-property-change
                       #'end-of-line))

(defun eopengrok-previous-line ()
  "Move point to the previous search result, if one exists."
  (interactive)
  (eopengrok-move-line #'previous-single-property-change
                       #'beginning-of-line))

(defun eopengrok--abbreviate-file (file)
  "Abbreviate FILE name."
  (let* ((start (- (point) (length file)))
         (end (point))
         (amount (if (numberp eopengrok-abbreviate-filename)
                     (- (- end start) eopengrok-abbreviate-filename)
                   999))
         (advance-word (lambda ()
                         "Return the length of the text made invisible."
                         (let ((wend (min end (progn (forward-word 1) (point))))
                               (wbeg (max start (progn (backward-word 1) (point)))))
                           (goto-char wend)
                           (if (<= (- wend wbeg) 1)
                               0
                             (put-text-property (1+ wbeg) wend 'invisible t)
                             (1- (- wend wbeg)))))))
    (goto-char start)
    (while (and (> amount 0) (> end (point)))
      (cl-decf amount (funcall advance-word)))
    (goto-char end)))

(defun eopengrok--unescape-html (text)
  "Replace the HTML entities in TEXT."
  (s-replace-all '(("&lt;" . "<") ("&gt;" . ">") ("&amp;" . "&") ("\r" . ""))
                 text))

(defun eopengrok--format-source (line)
  "Return LINE of HTML as text, highlighting the matches marked with <b>."
  ;; Long lines are cut, maybe inside of a tag or an entity.
  (let ((line (replace-regexp-in-string "\\(?:<[^>]*\\|&[a-z]*\\)\\'" "" line))
        (face 'eopengrok-source-face)
        (pos 0)
        parts)
    (while (string-match "<[^>]*>" line pos)
      (let ((tag (match-string 0 line))
            (end (match-end 0)))
        (push (propertize (eopengrok--unescape-html
                           (substring line pos (match-beginning 0)))
                          'face face)
              parts)
        (setq pos end
              face (if (string= tag "<b>")
                       'eopengrok-highlight-face
                     'eopengrok-source-face))))
    (push (propertize (eopengrok--unescape-html (substring line pos))
                      'face face)
          parts)
    (apply #'concat (nreverse parts))))

(defun eopengrok--handle-mouse (_event)
  "Handle mouse click EVENT."
  (interactive "e")
  (eopengrok-jump-to-source))

(defvar eopengrok-mouse-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'eopengrok--handle-mouse)
    map))

(defun eopengrok--line-properties (line-list &optional history)
  "Decorate LINE-LIST with HISTORY."
  (-when-let* (((file info src) line-list)
               (file (propertize file 'face 'eopengrok-file-face))
               (info (propertize info
                                 'face 'eopengrok-info-face
                                 'mouse-face 'highlight
                                 'keymap eopengrok-mouse-map))
               (src (eopengrok--format-source src))
               ;; Log messages of the indexer look like results.
               (search (string= (buffer-name) eopengrok-buffer)))
    (eopengrok--properties-region
     (list :page eopengrok-page)
     (progn
       (unless (string= file eopengrok-last-filename)
         (insert (format "\n%s\n" file))
         (eopengrok--abbreviate-file file))
       (eopengrok--properties-region
        (list :name (expand-file-name file)
              :info (if history info (string-to-number info)))
        (insert (format "%08s" info) " " src))
       (insert "\n")
       (setq eopengrok-last-filename file)))))

(defun eopengrok--insert-line (line)
  "Insert matching any regex in LINE."
  (cond
   ((string-match eopengrok-history-regexp line)
    (eopengrok--line-properties
     (mapcar (lambda (n) (match-string n line)) '(1 2 3)) t))
   ((string-match eopengrok-source-regexp line)
    (eopengrok--line-properties
     (mapcar (lambda (n) (match-string n line)) '(1 2 3))))
   ((string-match eopengrok-page-separator-regexp line)
    (setq eopengrok-mode-line-status 'running
          eopengrok-page (format "%s/%s" (match-string 1 line)
                                 (match-string 2 line))))
   (t (insert line "\n"))))

(defun eopengrok--process-filter (process output)
  "Process eopengrok output from PROCESS containted in OUTPUT."
  (with-current-buffer (process-buffer process)
    (let ((buffer-read-only nil)
          (pos 0)
          (output (concat eopengrok-pending-output output)))
      (save-excursion
        (while (string-match "\n" output pos)
          (let ((line (substring output pos (match-beginning 0))))
            (setq pos (match-end 0))
            (goto-char (point-max))
            ;;(insert line "\n")
            (eopengrok--insert-line line))))
      (setq eopengrok-pending-output (substring output pos)))))

(defun eopengrok--process-sentinel (process event)
  "Handle eopengrok PROCESS EVENT."
  (let ((buf (process-buffer process)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (cond ((string= "killed\n" event)
               (kill-buffer buf))
              ((or (string= "finished\n" event)
                   ;; The server closes the connection after the last result.
                   (string= "connection broken by remote peer\n" event))
               (setq eopengrok-mode-line-status 'finished)
               (force-mode-line-update))
              (t nil))))))

(defun eopengrok--current-info (process dir &optional search text)
  "Display current information (PROCESS DIR SEARCH TEXT)."
  (let ((buf (process-buffer process)))
    (with-current-buffer buf
      (let ((buffer-read-only nil))
        (erase-buffer)
        (if search
            (insert text)
          (insert "Creating the index"))
        (insert (format "\nDirectory: %s\n" dir))
        (forward-line -2))
      (setq truncate-lines t)
      (setq buffer-read-only t)
      (pop-to-buffer buf))))

(defun eopengrok--init ()
  "Initialize variable."
  (setq eopengrok-last-filename nil
        eopengrok-pending-output nil
        eopengrok-page nil
        eopengrok-mode-line-status 'not-running))

(defun eopengrok--program-name ()
  "Return the file name of the clj-opengrok executable."
  (if (eq system-type 'windows-nt) "clj-opengrok.bat" "clj-opengrok"))

(defun eopengrok--installed-program ()
  "Return where the downloaded clj-opengrok is installed."
  (expand-file-name (eopengrok--program-name) eopengrok-install-directory))

(defun eopengrok--version-file ()
  "Return the file holding the version of the downloaded clj-opengrok."
  (expand-file-name "clj-opengrok-version" eopengrok-install-directory))

(defun eopengrok--installed-p ()
  "Return non-nil if `eopengrok-server-version' is installed."
  (and (file-executable-p (eopengrok--installed-program))
       (file-exists-p (eopengrok--version-file))
       (string= eopengrok-server-version
                (with-temp-buffer
                  (insert-file-contents (eopengrok--version-file))
                  (string-trim (buffer-string))))))

(defun eopengrok--unzip-command (zip dir)
  "Return the command extracting ZIP to DIR."
  (cond
   ((executable-find "unzip")
    (list "unzip" "-qq" "-o" zip "-d" dir))
   ((executable-find "powershell")
    (list "powershell" "-NoProfile" "-NonInteractive" "-Command"
          (format "Expand-Archive -LiteralPath '%s' -DestinationPath '%s'"
                  (s-replace "'" "''" zip) (s-replace "'" "''" dir))))
   (t (user-error "Can't find unzip to install clj-opengrok"))))

(defun eopengrok--release-api-url ()
  "Return the GitHub API URL of the release to download.
Return nil if `eopengrok-download-url' is not on GitHub."
  (when (string-match
         "\\`https://github\\.com/\\([^/]+/[^/]+\\)/releases/download/?\\'"
         eopengrok-download-url)
    (format "https://api.github.com/repos/%s/releases/tags/%s"
            (match-string 1 eopengrok-download-url)
            eopengrok-server-version)))

(defun eopengrok--expected-sha256 (name)
  "Return the SHA-256 GitHub reports for the release file NAME, or nil."
  (let ((url (eopengrok--release-api-url)))
    (when url
      (with-temp-buffer
        (when (eql 0 (call-process "curl" nil '(t nil) nil
                                   "-fsSL" "--max-time" "10" url))
          (goto-char (point-min))
          (let* ((assets (cdr (assq 'assets (ignore-errors (json-read)))))
                 (asset (cl-find name assets :test #'equal
                                 :key (lambda (it) (cdr (assq 'name it)))))
                 (digest (cdr (assq 'digest asset))))
            (when (and (stringp digest) (string-prefix-p "sha256:" digest))
              (substring digest (length "sha256:")))))))))

(defun eopengrok--check-sha256 (zip)
  "Signal an error if ZIP differs from the file GitHub released.
Only warn if GitHub does not tell its SHA-256."
  (let ((expected (eopengrok--expected-sha256
                   (concat (eopengrok--program-name) ".zip"))))
    (if (not expected)
        (message "No SHA-256 available for clj-opengrok %s, not verified"
                 eopengrok-server-version)
      (unless (string= (downcase expected)
                       (with-temp-buffer
                         (set-buffer-multibyte nil)
                         (insert-file-contents-literally zip)
                         (secure-hash 'sha256 (current-buffer))))
        (error "SHA-256 mismatch, the download is corrupt or was modified")))))

(defun eopengrok--install (zip)
  "Install clj-opengrok from ZIP and return its path."
  (let* ((stage (file-name-directory zip))
         (default-directory stage)
         (command (eopengrok--unzip-command zip (directory-file-name stage)))
         (new (expand-file-name (eopengrok--program-name) stage))
         (program (eopengrok--installed-program)))
    (eopengrok--check-sha256 zip)
    (with-temp-buffer
      (unless (and (eql 0 (apply #'call-process (car command) nil t nil
                                 (cdr command)))
                   (file-exists-p new))
        (error "Can't extract %s: %s" zip (string-trim (buffer-string)))))
    (set-file-modes new #o755)
    ;; Moved when complete, so a partial program is never run.
    (rename-file new program t)
    (write-region eopengrok-server-version nil (eopengrok--version-file)
                  nil 'silent)
    program))

(defun eopengrok--download-sentinel (process zip callback)
  "Install ZIP when PROCESS is done, then call CALLBACK with the program."
  (unless (process-live-p process)
    (let ((output (with-current-buffer (process-buffer process)
                    (string-trim (buffer-string))))
          program)
      (kill-buffer (process-buffer process))
      (unwind-protect
          (condition-case err
              (if (and (eq (process-status process) 'exit)
                       (zerop (process-exit-status process)))
                  (setq program (eopengrok--install zip))
                (error "%s" output))
            (error (message "Installing clj-opengrok failed: %s"
                            (error-message-string err))))
        (delete-directory (file-name-directory zip) t))
      (when program
        (message "Installed clj-opengrok %s" eopengrok-server-version)
        (funcall callback program)))))

(defun eopengrok--download (callback)
  "Download and install clj-opengrok, then call CALLBACK with its path."
  (when (get-process "eopengrok-download")
    (user-error "Still downloading clj-opengrok, try again later"))
  (unless (executable-find "java")
    (user-error "Can't find java, which clj-opengrok needs"))
  (eopengrok--unzip-command "" "")
  (let ((curl (or (executable-find "curl")
                  (user-error "Can't find curl to download clj-opengrok")))
        (url (format "%s/%s/%s.zip" eopengrok-download-url
                     eopengrok-server-version (eopengrok--program-name))))
    (make-directory eopengrok-install-directory t)
    (let ((zip (expand-file-name
                "clj-opengrok.zip"
                (make-temp-file (expand-file-name ".download-"
                                                  eopengrok-install-directory)
                                t))))
      (message "Downloading %s..." url)
      (make-process :name "eopengrok-download"
                    :buffer (generate-new-buffer " *eopengrok-download*")
                    :command (list curl "-fsSL" "--connect-timeout" "20"
                                   "--retry" "2" "-o" zip url)
                    :noquery t
                    :sentinel (lambda (process _event)
                                (eopengrok--download-sentinel
                                 process zip callback))))))

(defun eopengrok--with-program (callback)
  "Call CALLBACK with the path of clj-opengrok, downloading it if necessary."
  (if eopengrok-program
      (funcall callback
               (or (executable-find eopengrok-program)
                   (user-error "Can't find %s, customize `eopengrok-program'"
                               eopengrok-program)))
    (if (eopengrok--installed-p)
        (funcall callback (eopengrok--installed-program))
      (eopengrok--download callback))))

(defun eopengrok--open-connection ()
  "Connect to the server, return nil if it is not running."
  (condition-case nil
      (make-network-process :name "eopengrok"
                            :buffer eopengrok-buffer
                            :host "127.0.0.1"
                            :service eopengrok-server-port
                            :coding 'utf-8-unix
                            :noquery t
                            :filter #'eopengrok--process-filter
                            :sentinel #'eopengrok--process-sentinel)
    (file-error nil)))

(defun eopengrok--start-server (program)
  "Start the server with PROGRAM unless this Emacs already runs one."
  (or (get-process "eopengrok-server")
      (let* ((default-directory (expand-file-name "~/"))
             (process-connection-type nil)
             (proc (start-process "eopengrok-server"
                                  eopengrok-server-buffer
                                  program "server" "--port"
                                  (number-to-string eopengrok-server-port))))
        (set-process-query-on-exit-flag proc nil)
        proc)))

(defun eopengrok-start-server ()
  "Start the clj-opengrok server unless this Emacs already runs one."
  (interactive)
  (eopengrok--with-program #'eopengrok--start-server))

(defun eopengrok-stop-server ()
  "Stop the clj-opengrok server started by this Emacs."
  (interactive)
  (let ((proc (get-process "eopengrok-server")))
    (if proc
        (delete-process proc)
      (message "No clj-opengrok server was started by this Emacs"))))

(defun eopengrok--connect (program)
  "Connect to the server, starting it with PROGRAM when necessary."
  (or (eopengrok--open-connection)
      (let ((server (eopengrok--start-server program))
            (deadline (+ (float-time) eopengrok-server-timeout))
            conn)
        (message "Starting clj-opengrok server...")
        (while (not (setq conn (eopengrok--open-connection)))
          (unless (process-live-p server)
            (user-error "The clj-opengrok server exited, see %s"
                        eopengrok-server-buffer))
          (when (> (float-time) deadline)
            (user-error "The clj-opengrok server did not start in time"))
          (accept-process-output server 0.1))
        (message "Starting clj-opengrok server...done")
        conn)))

(defun eopengrok--request (options)
  "Encode OPTIONS, a plist of strings and t, as an EDN map."
  (let ((print-escape-newlines nil)
        (print-escape-nonascii nil))
    (format "{%s}\n"
            (mapconcat (lambda (option)
                         (let ((value (cadr option)))
                           (format "%s %s" (car option)
                                   (if (stringp value)
                                       (prin1-to-string
                                        (substring-no-properties value))
                                     "true"))))
                       (-partition 2 options) " "))))

(defun eopengrok--search (proc title text options)
  "Send a search for OPTIONS to PROC and show it with TITLE and TEXT."
  (with-current-buffer eopengrok-buffer
    (eopengrok-mode t)
    (eopengrok--init)
    (eopengrok--current-info proc (plist-get options :dir)
                             t (concat title text)))
  (process-send-string proc (eopengrok--request options)))

(defmacro eopengrok-define-find (sym &optional key)
  "Make function with SYM and request KEY.
Without KEY, the function reads command line options."
  (let ((fun (intern (format "eopengrok-find-%s" sym)))
        (doc (if key
                 (format "Find TEXT with the search option `%s'." key)
               "Find with command line options in TEXT, e.g. \"-d main -t c\"."))
        (str (format "Find %s: " sym)))
    `(defun ,fun (text) ,doc
            (interactive (list (read-string ,str (thing-at-point 'symbol))))
            (let ((proc (get-process "eopengrok")))
              (when proc
                (delete-process proc)))
            (let* ((root (eopengrok--project-root))
                   (options (eopengrok--search-option root text ,key))
                   (proc (eopengrok--open-connection)))
              (if proc
                  (eopengrok--search proc ,str text options)
                (eopengrok--with-program
                 (lambda (program)
                   (eopengrok--search (eopengrok--connect program)
                                      ,str text options))))))))

(eopengrok-define-find definition :def)
(eopengrok-define-find file :path)
(eopengrok-define-find reference :ref)
(eopengrok-define-find text :text)
(eopengrok-define-find history :hist)
(eopengrok-define-find custom)

(defun eopengrok--index (program dir)
  "Index DIR with PROGRAM."
  (let* ((default-directory (file-name-as-directory dir))
         (proc (apply #'start-process
                      "eopengrok-indexer"
                      eopengrok-indexing-buffer
                      program
                      (append (list "index" "-s" dir)
                              (when eopengrok-ignore-file-or-directory
                                (list "-i" eopengrok-ignore-file-or-directory))))))
    (set-process-filter proc #'eopengrok--process-filter)
    (set-process-sentinel proc #'eopengrok--process-sentinel)
    (with-current-buffer eopengrok-indexing-buffer
      (eopengrok-mode t)
      (eopengrok--init)
      (eopengrok--current-info proc dir)
      (setq eopengrok-mode-line-status 'running))))

(defun eopengrok-create-index (dir)
  "Create an index of DIR."
  (interactive "DRoot directory: ")
  (let ((dir (expand-file-name dir)))
    (eopengrok--with-program
     (lambda (program)
       (eopengrok--index program dir)))))

(defvar eopengrok-mode-map nil
  "Keymap for eopengrok minor mode.")

(unless eopengrok-mode-map
  (setq eopengrok-mode-map (make-sparse-keymap)))

(--each '(("n"        . eopengrok-next-line)
          ("p"        . eopengrok-previous-line)
          ("q"        . eopengrok-quit)
          ("RET"      . eopengrok-jump-to-source))
  (define-key eopengrok-mode-map (read-kbd-macro (car it)) (cdr it)))

(defun eopengrok--mode-line-page ()
  "Return the string of page number."
  (let ((page (or (get-text-property (point) :page)
                  eopengrok-page))
        (status (pcase eopengrok-mode-line-status
                  (`running "*:") (`finished ":") (`not-running ""))))
    (concat " " eopengrok-mode-line-prefix status page)))

(define-minor-mode eopengrok-mode
  "Minor mode for opengrok."
  :keymap eopengrok-mode-map
  :lighter eopengrok-mode-line)

(provide 'eopengrok)

;;; eopengrok.el ends here
