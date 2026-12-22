;; -*- lexical-binding: t; -*-

;; Set custom variables
(setq newsticker-retrieval-interval 3600)  ; Update every hour
(setq newsticker-treeview-treeview-face-fn 'ignore)
(setq newsticker-treeview-date-format "%Y-%m-%d %H:%M")
(setq newsticker-url-list
      '(("Emacs Dyer Dwelling"
         "https://www.emacs.dyerdwelling.family/index.xml" nil nil nil)))

;; Key bindings and configuration
(with-eval-after-load 'newsticker
  (define-key newsticker-treeview-mode-map (kbd "n") 'newsticker-treeview-next-item)
  (define-key newsticker-treeview-mode-map (kbd "p") 'newsticker-treeview-prev-item)
  (define-key newsticker-treeview-mode-map (kbd "m") 'newsticker-treeview-mark-item)
  (newsticker-start)
  (defun my-newsticker-treeview-custom-filter ()
    "Custom filter to show items from the last month."
    (let ((one-month-ago (time-subtract (current-time) (days-to-time 30))))
      (lambda (item)
        (time-less-p one-month-ago (newsticker--age item)))))
  (setq newsticker-treeview-filter-functions (list #'my-newsticker-treeview-custom-filter)))

(define-key my-jump-keymap (kbd "t") #'newsticker-show-news)

(defun csv-parse-buffer (first-line-contains-keys &optional buffer coding-system)
  "Parse a buffer containing CSV data, return data as a list of alists or lists.
The first line in the buffer is interpreted as a header line
if FIRST-LINE-CONTAINS-KEYS is non-nil, resulting in a list of alists.
Otherwise, return a list of lists.

If BUFFER is non-nil it gives the buffer to be parsed.  If it is
nil the current buffer is parsed.

CODING-SYSTEM gives the coding-system for reading the buffer."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (goto-char (point-min))
      (let ((lines (csv-parse-lines))
            header result)
        (when lines
          (if first-line-contains-keys
              (progn
                (setq header (car lines)
                      lines (cdr lines))
                (dolist (line lines)
                  (when line
                    (push (csv-combine-with-header header line) result))))
            (setq result (reverse lines))))
        result))))

(defun csv-parse-lines ()
  "Parse CSV lines in current buffer, returning a list of parsed lines.
Each line is represented as a list of field values."
  (let ((lines nil)
        (in-quoted nil)
        (current-line nil)
        (field-chars nil)
        (previous-char nil))
    (while (not (eobp))
      (let ((char (char-after)))
        (cond
         ;; Handle quoted field
         ((and (eq char ?\") (not (and in-quoted (eq previous-char ?\"))))
          (if in-quoted
              (setq in-quoted nil)
            (setq in-quoted t)))

         ;; Handle escaped quote within quoted field
         ((and (eq char ?\") in-quoted (eq previous-char ?\"))
          (push ?\" field-chars)
          (setq previous-char nil))

         ;; Handle field separator (comma)
         ((and (eq char ?,) (not in-quoted))
          (push (apply #'string (nreverse field-chars)) current-line)
          (setq field-chars nil))

         ;; Handle end of line
         ((and (eq char ?\n) (not in-quoted))
          (push (apply #'string (nreverse field-chars)) current-line)
          (push (nreverse current-line) lines)
          (setq field-chars nil)
          (setq current-line nil))

         ;; Handle carriage return (part of CRLF)
         ((and (eq char ?\r) (not in-quoted))
          nil)

         ;; Accumulate character
         (t
          (push char field-chars)))

        (setq previous-char char)
        (forward-char)))

    ;; Handle any remaining content
    (when (or field-chars current-line)
      (push (apply #'string (nreverse field-chars)) current-line)
      (push (nreverse current-line) lines))

    (nreverse lines)))

(defun csv-combine-with-header (header line)
  "Combine HEADER and LINE into an alist."
  (let ((result nil))
    (dotimes (i (min (length header) (length line)))
      (push (cons (nth i header) (nth i line)) result))
    (reverse result)))

(defun my-icomplete-exit-minibuffer-with-input ()
  "Exit the minibuffer with the current input, without forcing completion."
  (interactive)
  (exit-minibuffer))

(define-key icomplete-minibuffer-map (kbd "M-RET") 'my-icomplete-exit-minibuffer-with-input)

(defun my/quick-window-jump ()
  "Jump to a window by typing its assigned character label.
If there are only two windows, jump directly to the other window.
With a single window, do nothing.  Side windows are ignored."
  (interactive)
  (let* ((window-list (seq-filter (lambda (w)
                                    (not (window-parameter w 'window-side)))
                                  (window-list nil 'no-mini))))
    (cond
     ((= (length window-list) 1)
      (message "Single window"))
     ((= (length window-list) 2)
      (let ((other-window (if (eq (selected-window) (nth 0 window-list))
                              (nth 1 window-list)
                            (nth 0 window-list))))
        (select-window other-window)))
     (t
      (let* ((my/quick-window-overlays nil)
             (sorted-windows (sort window-list
                                   (lambda (w1 w2)
                                     (let ((edges1 (window-edges w1))
                                           (edges2 (window-edges w2)))
                                       (or (< (car edges1) (car edges2))
                                           (and (= (car edges1) (car edges2))
                                                (< (cadr edges1) (cadr edges2))))))))
             (window-keys (seq-take '("j" "k" "l" ";" "a" "s" "d" "f")
                                    (length sorted-windows)))
             (window-map (cl-pairlis window-keys sorted-windows)))
        (setq my/quick-window-overlays
              (mapcar (lambda (entry)
                        (let* ((key (car entry))
                               (window (cdr entry))
                               (start (window-start window))
                               (overlay (make-overlay start start (window-buffer window))))
                          (overlay-put overlay 'after-string
                                       (propertize (format "[%s]" key)
                                                   'face 'highlight))
                          (overlay-put overlay 'window window)
                          overlay))
                      window-map))
        (let ((key (read-key (format "Select window [%s]: " (string-join window-keys ", ")))))
          (mapc #'delete-overlay my/quick-window-overlays)
          (message ".")
          (setq my/quick-window-overlays nil)
          (when-let ((selected-window (cdr (assoc (char-to-string key) window-map))))
            (select-window selected-window))))))))

(defun my/tiling-split ()
  "Split the selected window using a column-aware tiling rule.
The frame grows as vertical columns, modelled on a swaywm dynamic
tiling WM: an empty frame splits side-by-side to start the first
column; a window that spans the full frame height (a column) splits
top-to-bottom to stack a new pane inside it; any shorter pane inside
a column splits side-by-side to start a fresh column to its right.
Focus moves to the new window and all live windows are rebalanced so
they share the frame evenly."
  (interactive)
  (let* ((wins (seq-filter (lambda (w)
                             (not (window-parameter w 'window-side)))
                           (window-list nil 'no-mini)))
         (max-height (apply #'max (mapcar #'window-total-height wins)))
         (new-window
          (cond
           ((= (length wins) 1)                  (split-window-right))
           ((>= (window-total-height) max-height) (split-window-below))
           (t                                    (split-window-right)))))
    (select-window new-window)
    (balance-windows)))

(defun my/tab-bar-push-window (direction)
  "Push the selected window's buffer to the tab DIRECTION tabs away.
DIRECTION is -1 for the left tab and 1 for the right tab."
  (interactive)
  (let* ((buf (window-buffer))
         (current (tab-bar--current-tab-index))
         (tabs (tab-bar-tabs))
         (target (mod (+ current direction) (length tabs))))
    (unless (eq target current)
      (tab-bar-select-tab (1+ target))
      (switch-to-buffer buf)
      (tab-bar-select-tab (1+ current))
      (if (one-window-p)
          (switch-to-buffer (other-buffer buf))
        (delete-window)))))

(defun my/rainbow-mode ()
  "Overlay colors represented as hex values in the current buffer."
  (interactive)
  (remove-overlays (point-min) (point-max) 'my/rainbow t)
  (let ((hex-color-regex "#[0-9a-fA-F]\\{3,6\\}"))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward hex-color-regex nil t)
        (let* ((color (match-string 0))
               (overlay (make-overlay (match-beginning 0) (match-end 0)))
               (fg-color (if (string-greaterp color "#888888") "black" "white")))
          (overlay-put overlay 'my/rainbow t)
          (overlay-put overlay 'face `(:background ,color :foreground ,fg-color))))))
  (when (derived-mode-p 'org-mode)
    (org-set-startup-visibility)))

(defun my/rainbow-mode-clear ()
  "Remove all hex color overlays in the current buffer."
  (interactive)
  (remove-overlays (point-min) (point-max) 'my/rainbow t))

(defvar my/center-buffer-width 120
  "Desired text width in characters when `my/center-buffer-mode' is active.")

(defun my/center-buffer--adjust-margins ()
  "Recalculate window margins to center content at `my/center-buffer-width'.
Walks every window showing the current buffer so it coexists with
packages like `selected-window-accent-mode' that also set margins."
  (when my/center-buffer-mode
    (let ((margin (max 0 (/ (- (window-total-width) my/center-buffer-width) 2))))
      (dolist (win (get-buffer-window-list nil nil t))
        (if (> margin 0)
            (set-window-margins win margin margin)
          (set-window-margins win 0 0))))))

(define-minor-mode my/center-buffer-mode
  "Toggle centered document layout by adjusting window margins."
  :lighter " Center"
  :group 'editing
  (if my/center-buffer-mode
      (progn
        (visual-line-mode 1)
        (add-hook 'window-configuration-change-hook
                  #'my/center-buffer--adjust-margins 90 :local)
        (add-hook 'window-state-change-hook
                  #'my/center-buffer--adjust-margins 90 :local)
        (my/center-buffer--adjust-margins))
    (dolist (win (get-buffer-window-list nil nil t))
      (set-window-margins win 0 0))
    (remove-hook 'window-configuration-change-hook
                 #'my/center-buffer--adjust-margins :local)
    (remove-hook 'window-state-change-hook
                 #'my/center-buffer--adjust-margins :local)))

(defcustom my/locate-command "locate"
  "Program used by `my/find-file-locate' to search the file index.
Set this to \"plocate\" if that is installed without a `locate'
compatibility symlink."
  :type 'string
  :group 'convenience)

(defcustom my/locate-arguments '("-0" "-i" "-b")
  "Arguments passed to `my/locate-command' by `my/find-file-locate'.
The defaults match basenames case-insensitively and separate the
results with NUL characters.  \"-b\" and \"--basename\" are removed
automatically when matching the whole path; add \"-r\" to treat the
prompt as a regular expression."
  :type '(repeat string)
  :group 'convenience)

(defvar my/locate-history nil
  "Minibuffer history for `my/find-file-locate'.")

(defun my/find-file--locate-candidates (pattern arguments)
  "Return files matching PATTERN using the locate ARGUMENTS."
  (let ((program (or (executable-find my/locate-command)
                     (executable-find "locate")
                     (executable-find "plocate"))))
    (unless program
      (user-error "No locate executable found (tried %s, locate, plocate)"
                  my/locate-command))
    (with-temp-buffer
      (apply #'process-file program nil (list (current-buffer) nil) nil
             (append arguments (list "--" pattern)))
      (let ((output (buffer-string)))
        (split-string output
                      (if (string-match-p "\0" output) "\0" "\n")
                      t)))))

(defun my/find-file-locate (pattern &optional whole-path)
  "Find a file anywhere on the system using the locate database.
PATTERN is matched against basenames; with WHOLE-PATH non-nil, or a
slash in PATTERN, match the whole path.  Interactively, prompt for
PATTERN and use a prefix argument for WHOLE-PATH.  The database is
only as current as the last `updatedb' run."
  (interactive
   (list (read-string "Locate: "
                      (or (thing-at-point 'filename t)
                          (thing-at-point 'symbol t))
                      'my/locate-history)
         current-prefix-arg))
  (setq pattern (string-trim pattern))
  (when (string-empty-p pattern)
    (user-error "No locate pattern given"))
  (let* ((arguments (if (or whole-path (string-match-p "/" pattern))
                        (seq-remove (lambda (arg)
                                      (member arg '("-b" "--basename")))
                                    my/locate-arguments)
                      my/locate-arguments))
         (files (my/find-file--locate-candidates pattern arguments)))
    (unless files
      (user-error "No files matching `%s' (is the locate database current?)"
                  pattern))
    (find-file (completing-read
                (format "Locate `%s' (%d): " pattern (length files))
                files nil t))))

(defun my/find-file (&optional arg)
  "Find a file from the current directory or the locate database.
Without a prefix argument, use ripgrep (or `find'/`fd' when ripgrep
is unavailable) to list files under `default-directory'.
With a prefix argument, choose from all available backends, including
a system-wide `locate' search.  `my/find-file-locate' runs that search
directly."
  (interactive "P")
  (let* ((find-options
          (delq nil
                (list (when (executable-find "rg")
                        '("rg --follow --files --null" . :string))
                      (when (executable-find "find")
                        '("find -type f -printf \"$PWD/%p\\0\"" . :string))
                      (when (executable-find "fd")
                        '("fd --absolute-path --type f -0" . :string))
                      (when (or (executable-find my/locate-command)
                                (executable-find "locate")
                                (executable-find "plocate"))
                        '("locate (whole system)" . :locate))
                      (when (fboundp 'find-name-dired)
                        '("find-name-dired" . :command)))))
         (selection
          (if arg
              (completing-read "Select: " find-options)
            (or (car (car (seq-filter
                           (lambda (x) (eq (cdr x) :string))
                           find-options)))
                "find-name-dired")))
         file-list file)
    (pcase (alist-get selection find-options nil nil #'string=)
      (:command
       (call-interactively (intern selection)))
      (:locate
       (call-interactively #'my/find-file-locate))
      (:string
       (setq file-list (split-string (shell-command-to-string selection) "\0" t))
       (setq file (completing-read
                   (format "Find file in %s: "
                           (abbreviate-file-name default-directory))
                   file-list))))
    (when file (find-file (expand-file-name file)))))

(defun my/vc-dir-show-branches-and-tags (&optional branch-separator tag-separator)
  "Show Git branches and tags in the header line of the *vc-dir* buffer.
The current branch is highlighted. If BRANCH-SEPARATOR or TAG-SEPARATOR 
are provided, they are used to separate the branches or tags in the display."
  (interactive)
  (when (and (boundp 'vc-dir-backend) (eq vc-dir-backend 'Git))
    (let* ((default-directory (if (boundp 'vc-dir-directory) 
                                  vc-dir-directory 
                                default-directory))
           ;; Get branches
           (branches (split-string (shell-command-to-string "git branch") "\n" t "\\s-*"))
           ;; Get tags
           (tags (split-string (shell-command-to-string "git tag") "\n" t))
           ;; Get current commit hash
           (current-commit (string-trim (shell-command-to-string "git rev-parse HEAD")))
           ;; Default separators
           (branch-sep (or branch-separator " | "))
           (tag-sep (or tag-separator ", "))
           ;; Format branches
           (styled-branches (mapconcat
                             (lambda (branch)
                               (if (string-prefix-p "* " branch)
                                   (propertize (concat "*" (string-trim-left branch "\\* "))
                                               'face '(:weight bold))
                                 branch))
                             branches branch-sep))
           ;; Check which tags point to the current commit
           (current-tags '())
           (tag-part ""))
      
      ;; Find tags pointing to current commit
      (dolist (tag tags)
        (when (string-prefix-p 
               current-commit
               (string-trim (shell-command-to-string (format "git rev-parse %s" tag))))
          (push tag current-tags)))
      
      ;; Format tag display if we have any
      (when current-tags
        (setq tag-part 
              (concat " [Tags: " 
                      (propertize 
                       (mapconcat 'identity current-tags tag-sep)
                       'face '(:slant italic :foreground "goldenrod"))
                      "]")))
      
      ;; Set the header line
      (setq-local header-line-format
                  (concat "  Branches: " styled-branches tag-part)))))

;; Add the function to vc-dir-mode-hook
(add-hook 'vc-dir-mode-hook #'my/vc-dir-show-branches-and-tags)

;; Define advice function for refreshing branches and tags after switching
(defun my/after-vc-switch-branch (&rest _args)
  "Update branch and tag display in all vc-dir buffers after switching branches."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'vc-dir-mode)
        (my/vc-dir-show-branches-and-tags)))))

;; Add the advice to vc-git-branch function (handles git checkout)
(advice-add 'vc-create-branch :after #'my/after-vc-switch-branch)
(advice-add 'vc-switch-branch :after #'my/after-vc-switch-branch)

;; Let's also add a command to show all tags
(defun my/vc-dir-show-all-tags ()
  "Display all Git tags in a separate buffer."
  (interactive)
  (when (and (derived-mode-p 'vc-dir-mode)
             (eq vc-dir-backend 'Git))
    (let* ((default-directory (if (boundp 'vc-dir-directory) 
                                  vc-dir-directory 
                                default-directory))
           (buffer (get-buffer-create "*git-tags*"))
           (tags (shell-command-to-string "git tag -n"))) ; -n shows annotations
      (with-current-buffer buffer
        (erase-buffer)
        (insert "Git Tags:\n\n")
        (insert tags)
        (goto-char (point-min))
        (special-mode))
      (switch-to-buffer buffer))))

;; Lets show tracked files in Git!!
(defun my/vc-dir-show-tracked-files ()
  "Show all tracked files in the current vc-dir buffer."
  (interactive)
  (when (and (derived-mode-p 'vc-dir-mode)
             (eq vc-dir-backend 'Git))
    (let* ((default-directory (if (boundp 'vc-dir-directory) 
                                  vc-dir-directory 
                                default-directory))
           (files (split-string 
                   (shell-command-to-string "git ls-files")
                   "\n" t)))
      (vc-dir-refresh)
      (let ((buf (get-buffer-create "*vc-tracked-files*")))
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (format "Tracked files in %s:\n\n" default-directory))
            (dolist (file files)
              (insert (format "  %s\n" file)))
            (goto-char (point-min))
            (special-mode)))
        (pop-to-buffer buf)))))

;; Bind keys in vc-dir-mode.
;; Branch commands now live on the lowercase "b" prefix (see
;; vc-git-branch-core in Emacs-vanilla, mirroring Magit), so the
;; single "B" key is free again for this refresh.
(with-eval-after-load 'vc-dir
  (define-key vc-dir-mode-map (kbd "B") 'my/vc-dir-show-branches-and-tags)
  (define-key vc-dir-mode-map (kbd "F") 'my/vc-dir-show-tracked-files)
  (define-key vc-dir-mode-map (kbd "S") 'my/vc-stash-checkout-file))

(defun my/vc-stash-checkout-file (stash-ref file)
  "Restore a single FILE from a git STASH-REF without dropping the stash.
Prompts for the stash and the file to restore interactively."
  (interactive
   (let* ((raw (shell-command-to-string "git stash list"))
          (stashes (split-string raw "\n" t))
          (stash-line (completing-read "Restore file from stash: " stashes nil t))
          (stash-ref (and stash-line
                          (car (split-string stash-line ":")))))
     (unless (and stash-ref (string-match-p "^stash@{" stash-ref))
       (user-error "No stash selected or invalid stash format"))
     (let* ((files (split-string (shell-command-to-string
                                   (format "git stash show --name-only %s --" stash-ref))
                                  "\n" t))
            (file (completing-read "File to restore: " files nil t)))
       (unless file
         (user-error "No file selected"))
       (list stash-ref file))))
  (let ((default-directory (vc-root-dir)))
    (shell-command-to-string (format "git checkout %s -- %s" stash-ref file))
    (message "Restored %s from %s" file stash-ref)))

(setq emacs-solo-dired-gutter-enabled t)

(defvar-local emacs-solo/dired-git-status-overlays nil
  "List of active overlays in Dired for Git status.")

(defun emacs-solo/dired--git-status-face (code)
  "Return a cons cell (STATUS . FACE) for a given Git porcelain CODE."
  (let* ((git-status-modified " M")
         (git-status-modified-alt "M ")
         (git-status-deleted "D ")
         (git-status-added "A ")
         (git-status-renamed "R ")
         (git-status-copied "C ")
         (status (cond
                  ((string-match-p "^ M" code) git-status-modified)
                  ((string-match-p "^M " code) git-status-modified-alt)
                  ((string-match-p "^D" code) git-status-deleted)
                  ((string-match-p "^A" code) git-status-added)
                  ((string-match-p "^R" code) git-status-renamed)
                  ((string-match-p "^C" code) git-status-copied)
                  (t "  ")))
         (face (cond
                ((string= status git-status-modified) 'font-lock-function-name-face)
                ((string= status git-status-modified-alt) 'font-lock-function-name-face)
                ((string= status git-status-deleted) 'error)
                ((string= status git-status-added) 'success)
                (t 'font-lock-keyword-face))))
    (cons status face)))

(defun emacs-solo/dired-git-status-overlay ()
  "Overlay Git status indicators on the first column in Dired."
  (interactive)
  (when (and emacs-solo-dired-gutter-enabled
             (not (file-remote-p default-directory))
             (executable-find "git"))
    (condition-case nil
        (progn
          (require 'vc-git)
          (let ((git-root (ignore-errors (vc-git-root default-directory))))
            (when git-root
              (setq git-root (expand-file-name git-root))
              (let* ((git-status (vc-git--run-command-string
                                  nil "status" "--porcelain"
                                  "--untracked-files=normal"))
                     (status-map (make-hash-table :test 'equal)))
                (mapc #'delete-overlay emacs-solo/dired-git-status-overlays)
                (setq emacs-solo/dired-git-status-overlays nil)
                (when git-status
                  (dolist (line (split-string git-status "\n" t))
                    (when (string-match "^\\(..\\) \\(.+\\)$" line)
                      (let* ((code (match-string 1 line))
                             (file (match-string 2 line))
                             (fullpath (expand-file-name file git-root))
                             (status-face (emacs-solo/dired--git-status-face code)))
                        (puthash fullpath status-face status-map)))))
                (save-excursion
                  (goto-char (point-min))
                  (while (not (eobp))
                    (let* ((file (ignore-errors
                                   (expand-file-name (dired-get-filename nil t)))))
                      (when file
                        (setq file (if (file-directory-p file)
                                       (concat file "/") file))
                        (let* ((status-face (gethash file status-map
                                                     (cons "  " 'font-lock-keyword-face)))
                               (status (car status-face))
                               (face (cdr status-face))
                               (status-str (propertize (format " %s " status)
                                                       'face face))
                               (ov (make-overlay (line-beginning-position)
                                                 (1+ (line-beginning-position)))))
                          (overlay-put ov 'before-string status-str)
                          (push ov emacs-solo/dired-git-status-overlays))))
                    (forward-line 1)))))))
      (error nil))))

(add-hook 'dired-after-readin-hook #'emacs-solo/dired-git-status-overlay)

(defun my/dired-revert-and-refresh (&rest _)
  "Revert dired buffer to refresh git status overlays."
  (when (derived-mode-p 'dired-mode)
    (revert-buffer)))

(with-eval-after-load 'dired
  (advice-add 'dired-do-delete :after #'my/dired-revert-and-refresh)
  (advice-add 'dired-do-rename :after #'my/dired-revert-and-refresh)
  (advice-add 'dired-do-copy :after #'my/dired-revert-and-refresh)
  (advice-add 'dired-do-flagged-delete :after #'my/dired-revert-and-refresh))

(defun my-git-diff-stash (stash-ref)
  "Diff working directory against specified stash"
  (interactive "sStash reference: ")
  (let ((buffer (get-buffer-create "*git-stash-diff*")))
    (with-current-buffer buffer
      (erase-buffer)
      (call-process "git" nil buffer t "diff" (format "stash@{%s}" stash-ref))
      (diff-mode)
      (goto-char (point-min)))
    (switch-to-buffer buffer)))

;; Bind to C-x v S (capital S for stash diff)
(define-key vc-prefix-map (kbd "S") 'my-git-diff-stash)

(defun my/color--linear (channel)
  "Linearize color CHANNEL (0.0-1.0) for WCAG relative luminance."
  (if (<= channel 0.03928)
      (/ channel 12.92)
    (expt (/ (+ channel 0.055) 1.055) 2.4)))

(defun my/color-luminance (color)
  "Return the WCAG relative luminance of COLOR, or nil if unknown.
Colors that the current frame cannot resolve (e.g. on a terminal
frame) are reported as unknown rather than signalled as an error."
  (when-let ((rgb (ignore-errors (color-name-to-rgb color))))
    (+ (* 0.2126 (my/color--linear (nth 0 rgb)))
       (* 0.7152 (my/color--linear (nth 1 rgb)))
       (* 0.0722 (my/color--linear (nth 2 rgb))))))

(defun my/color-contrast-ratio (color1 color2)
  "Return the WCAG contrast ratio between COLOR1 and COLOR2, or nil."
  (let ((l1 (my/color-luminance color1))
        (l2 (my/color-luminance color2)))
    (when (and l1 l2)
      (/ (+ (max l1 l2) 0.05)
         (+ (min l1 l2) 0.05)))))

(defun my/readable-cursor-color (color &optional background)
  "Return a cursor color based on COLOR that is clearly visible on BACKGROUND.
COLOR is kept when its WCAG contrast ratio against BACKGROUND is at
least 3:1; otherwise the higher-contrast of white and black is returned.
BACKGROUND defaults to the `default' face background, i.e. the current
theme's background."
  (let* ((bg (or background (face-background 'default) "#000000"))
         (ratio (my/color-contrast-ratio color bg)))
    (if (and ratio (>= ratio 3.0))
        color
      (if (> (or (my/color-contrast-ratio "white" bg) 0)
             (or (my/color-contrast-ratio "black" bg) 0))
          "white"
        "black"))))

(defvar my/sync-ui-accent-color--current "orange"
  "Current accent color used by `my/sync-ui-accent-color'.
Updated on each call.  Used as the fallback when the function is
called without a COLOR argument (e.g. from theme-change hooks or
startup), so non-interactive callers never prompt.")

(defvar my/divider-color "#606060"
  "Standard middle grey for window borders and dividers.
Kept fixed instead of being derived from the theme foreground, so the
divider looks the same across every theme.")

(defun my/sync-ui-accent-color (&optional color)
  "Synchronize various Emacs UI elements with a chosen accent color.
Affects mode-line, cursor, tab-bar, tab-line (inline tabs), and
other UI elements for a coherent theme.
The cursor colour is contrast-checked against the current theme
background (WCAG ratio >= 3:1), falling back to white or black when the
accent would be hard to see, so a theme change never leaves an invisible
cursor.
When called interactively, prompts for COLOR.  When called from Lisp
without COLOR, reuses `my/sync-ui-accent-color--current'.
The function adjusts:
- Mode-line (active and inactive states)
- Cursor
- Tab-bar (active and inactive tabs, always in `fixed-pitch')
- Tab-line / inline tabs (current and inactive tabs, always in `fixed-pitch')
- Window borders and dividers (fixed middle grey, `my/divider-color')
- Highlighting
- Fringes"
  (interactive (list (read-color "Select accent color: ")))
  (let ((accent-color (or color my/sync-ui-accent-color--current)))
    (when (display-graphic-p)
      (let* ((bg-color (face-background 'default))
             (fg-color (face-foreground 'default))
             (hl-color (face-background 'highlight))
             (inactive-fg-color (face-foreground 'mode-line-inactive))
             (is-dark-theme (not (string-greaterp bg-color "#888888")))
             (adjusted-bg-color (if is-dark-theme
                                    (color-lighten-name bg-color 20)
                                  (color-darken-name bg-color 5))))
        ;; Leave :height alone: `my/apply-main-font-sizes' owns the font
        ;; sizes and applies them as override specs, so the mode line keeps
        ;; its configured size across theme changes.
        (set-face-attribute 'mode-line nil 
                            :underline nil 
                            :overline nil 
                            :box nil
                            :background accent-color 
                            :foreground "#000000")
        (set-face-attribute 'mode-line-inactive nil 
                            :underline nil 
                            :overline nil
                            :background adjusted-bg-color 
                            :foreground "#aaaaaa")
        ;; Tab faces inherit `fixed-pitch' (active labels inherit both
        ;; `highlight' and `fixed-pitch') so a buffer-local
        ;; `variable-pitch-mode' cannot change the tab typeface.
        (if is-dark-theme
            (custom-set-faces
             `(cursor ((t (:background ,(my/readable-cursor-color accent-color bg-color)))))
             `(hl-line ((t (:background ,adjusted-bg-color))))
             `(vertical-border ((t (:foreground ,my/divider-color))))
             `(window-divider ((t (:foreground ,my/divider-color))))
             `(window-divider-first-pixel ((t (:foreground ,my/divider-color))))
             `(window-divider-last-pixel ((t (:foreground ,my/divider-color))))
             `(fringe ((t (:foreground ,bg-color :background ,bg-color))))
             `(tab-bar ((t (:inherit fixed-pitch :background ,bg-color :foreground ,fg-color))))
             `(tab-bar-tab ((t (:inherit (highlight fixed-pitch) :background ,accent-color :foreground "#000000"))))
             `(tab-bar-tab-inactive ((t (:inherit fixed-pitch :background ,bg-color :foreground ,fg-color
                                                  :box (:line-width 1 :color ,bg-color :style flat-button)))))
             `(tab-line ((t (:inherit fixed-pitch :background ,bg-color :foreground ,fg-color))))
             `(tab-line-tab-current ((t (:inherit fixed-pitch :background ,accent-color :foreground "#000000"))))
             `(tab-line-tab ((t (:inherit fixed-pitch :background ,accent-color :foreground "#000000"))))
             `(tab-line-tab-inactive ((t (:inherit fixed-pitch :background ,bg-color :foreground ,fg-color
                                                   :box (:line-width 1 :color ,bg-color :style flat-button)))))
             `(tab-line-highlight ((t (:inherit fixed-pitch :background ,adjusted-bg-color)))))
          (custom-set-faces
           `(cursor ((t (:background ,(my/readable-cursor-color accent-color bg-color)))))
           `(hl-line ((t (:background ,adjusted-bg-color))))
           `(vertical-border ((t (:foreground ,my/divider-color))))
           `(window-divider ((t (:foreground ,my/divider-color))))
           `(window-divider-first-pixel ((t (:foreground ,my/divider-color))))
           `(window-divider-last-pixel ((t (:foreground ,my/divider-color))))
           `(fringe ((t (:foreground ,bg-color :background ,bg-color))))
           `(tab-bar ((t (:inherit fixed-pitch :background "#000000" :foreground ,bg-color))))
           `(tab-bar-tab ((t (:inherit (highlight fixed-pitch) :background ,accent-color))))
           `(tab-bar-tab-inactive ((t (:inherit fixed-pitch :background ,bg-color :foreground ,fg-color
                                                :box (:line-width 1 :color ,bg-color :style flat-button)))))
           `(tab-line ((t (:inherit fixed-pitch :background "#000000" :foreground ,bg-color))))
           `(tab-line-tab-current ((t (:inherit fixed-pitch :background ,accent-color))))
           `(tab-line-tab ((t (:inherit fixed-pitch :background ,accent-color))))
           `(tab-line-tab-inactive ((t (:inherit fixed-pitch :background ,bg-color :foreground ,fg-color
                                                 :box (:line-width 1 :color ,bg-color :style flat-button)))))
           `(tab-line-highlight ((t (:inherit fixed-pitch :background ,adjusted-bg-color))))))))
    ;; Repaint the cursor on every existing graphical frame: the
    ;; `cursor-color' frame parameter is documented as equivalent to the
    ;; `cursor' face background, and setting it explicitly guarantees
    ;; frames pick up the contrast-checked colour.
    (let ((cursor-color (my/readable-cursor-color
                         accent-color (face-background 'default))))
      (dolist (frame (frame-list))
        (when (display-graphic-p frame)
          (set-frame-parameter frame 'cursor-color cursor-color))))
    (setq my/sync-ui-accent-color--current accent-color)))

;; Re-apply the accent (including tab-line faces) after every theme
;; change.  `enable-theme-functions' fires on both `load-theme' and
;; `enable-theme', so this also covers `my/consult-theme' preview
;; steps and its commit path.  Called without COLOR, the sync reuses
;; `my/sync-ui-accent-color--current' and never prompts.  Divider
;; hiding is re-applied afterwards because the accent sync paints the
;; divider faces with `my/divider-color'.
(if (version<= "29.1" emacs-version)
    ;; Emacs 29.1+ — use the official theme hook
    (add-hook 'enable-theme-functions
              (lambda (_theme)
                (my/sync-ui-accent-color)
                (when (and (boundp 'my/window-dividers-hidden)
                           my/window-dividers-hidden)
                  (my/window-dividers--hide t))))
  ;; Older Emacs — fall back to advising load-theme
  (progn
    (defun selected-window-accent-sync-tab-bar-to-theme--after (&rest _)
      (my/sync-ui-accent-color)
      (when (and (boundp 'my/window-dividers-hidden)
                 my/window-dividers-hidden)
        (my/window-dividers--hide t)))
    (advice-add 'load-theme :after
                #'selected-window-accent-sync-tab-bar-to-theme--after)))

(require 'warnings)

(defun my/bury-obsolete-theme-warning (orig type message &rest args)
  "Call ORIG, logging but not displaying obsolete-theme warnings.
TYPE, MESSAGE and ARGS are as for `display-warning'.  Bundled themes
marked obsolete since Emacs 29.1 (e.g. `light-blue') still load, so
keep the warning in *Warnings* but do not pop it up over a theme
preview."
  (if (and (eq type 'initialization)
           (string-match-p "\\`The `[^']+' theme is obsolete" message))
      (let ((warning-suppress-types
             (cons '(initialization) warning-suppress-types)))
        (apply orig type message args))
    (apply orig type message args)))

(advice-add 'display-warning :around #'my/bury-obsolete-theme-warning)

(defun my/consult-theme (theme)
  "Load THEME with live preview during candidate navigation.
A DIY replacement for `consult-theme'.  When called interactively,
previews each candidate as you navigate the `completing-read'.
Each candidate is annotated with an [active] marker for themes
that were enabled when the command was invoked, plus the theme's
summary line where available.
On abort (C-g), restores the themes enabled before the preview began."
  (interactive
   (let* ((_ (require 'cus-theme))
          (themes (mapcar #'symbol-name (custom-available-themes)))
          (saved  (copy-sequence custom-enabled-themes))
          (saved-names (and saved (list (symbol-name (car saved)))))
          (affixate
           (lambda (cands)
             (mapcar
              (lambda (cand)
                (let* ((sym (intern cand))
                       (summary (or (ignore-errors (custom-theme-summary sym)) ""))
                       (family (cond
                                ((string-prefix-p "doom-" cand) "doom")
                                ((string-prefix-p "ef-" cand) "ef")
                                ((string-prefix-p "modus-" cand) "modus")
                                ((string-prefix-p "timu-" cand) "timu")
                                ((string-prefix-p "gruvbox" cand) "gruvbox")
                                (t "built-in")))
                       (prefix (if (member cand saved-names)
                                   (propertize "* " 'face 'success)
                                 "  "))
                       (suffix (concat "  "
                                       (propertize (format "%-10s" family) 'face 'shadow)
                                       "  "
                                       (propertize summary 'face 'completions-annotations))))
                  (list cand prefix suffix)))
              cands)))
          (sort-fn
           (lambda (cands)
             (let (active rest)
               (dolist (c cands)
                 (if (member c saved-names)
                     (push c active)
                   (push c rest)))
               (append (nreverse active)
                       (sort (nreverse rest) #'string<)))))
          (collection
           (lambda (string pred action)
             (if (eq action 'metadata)
                 `(metadata
                   (category . theme)
                   (display-sort-function . ,sort-fn)
                   (cycle-sort-function . ,sort-fn)
                   (affixation-function . ,affixate))
               (complete-with-action action themes string pred))))
          (current nil)
          (preview
           (lambda ()
             (let* ((cand
                     (cond
                      ((and (bound-and-true-p icomplete-mode)
                            completion-all-sorted-completions)
                       (car completion-all-sorted-completions))
                      (t (minibuffer-contents-no-properties))))
                    (match (and cand (car (member cand themes)))))
                (when (and match (not (equal current match)))
                  (setq current match)
                  (condition-case nil
                      (let ((new (intern match))
                            (inhibit-redisplay t))
                        (if (memq new saved)
                            ;; Navigating to an originally-enabled theme:
                            ;; it was never disabled during preview, so just
                            ;; promote it to the front with `enable-theme'
                            ;; (no theme-file re-eval, no flash) instead of
                            ;; reloading it.
                            (enable-theme new)
                          ;; New preview theme: load it on top, then retire
                          ;; the previous preview theme.  Saved themes are
                          ;; left enabled underneath so C-g can restore them
                          ;; by disabling alone (no reload, no flash).
                          ;; inhibit-redisplay keeps theme-change hooks
                          ;; (fringe sync, selected-window-accent, etc.)
                          ;; from drawing an intermediate frame.
                          (load-theme new t)
                          (dolist (th (copy-sequence custom-enabled-themes))
                            (unless (or (eq th new) (memq th saved))
                              (disable-theme th)))))
                    (error nil)))))))
     (unwind-protect
         (list (intern
                (minibuffer-with-setup-hook
                    (lambda ()
                      (add-hook 'post-command-hook preview nil t))
                  (completing-read "Load theme: " collection nil t))))
        ;; Restore originals by disabling anything previewed on top of the
        ;; saved themes.  Saved themes were never disabled during preview,
        ;; so there is nothing to reload here -- disabling the previewed
        ;; themes is enough, which avoids a load-theme (and its
        ;; hook-driven redraw) on abort.  inhibit-redisplay makes it atomic.
        (let ((inhibit-redisplay t))
          (dolist (th (copy-sequence custom-enabled-themes))
            (unless (memq th saved)
              (disable-theme th)))))))
  ;; Commit the chosen theme.  If it is already enabled (e.g. the user
  ;; picked an originally-enabled theme, which was never disabled during
  ;; preview), just promote it to the front with `enable-theme' instead of
  ;; reloading; otherwise load it.  Then retire every other theme.
  ;; inhibit-redisplay keeps theme-change hooks from flashing.
  (let ((inhibit-redisplay t))
    (if (memq theme custom-enabled-themes)
        (enable-theme theme)
      (load-theme theme t))
    (dolist (th (copy-sequence custom-enabled-themes))
      (unless (eq th theme)
        (disable-theme th)))))

(define-key my-overrides-mode-map (kbd "M-0") #'my/consult-theme)

(defun my/random-theme ()
  "Enable a random available theme.
Exclude the currently enabled themes when possible, so repeated invocations
produce a visible change."
  (interactive)
  (require 'cus-theme)
  (let* ((available (custom-available-themes))
         (alternatives (seq-remove (lambda (theme)
                                     (memq theme custom-enabled-themes))
                                   available))
         (candidates (or alternatives available))
         (theme (and candidates
                      (nth (random (length candidates)) candidates))))
    (unless theme
      (user-error "No available themes were found"))
    (let ((inhibit-redisplay t))
      (load-theme theme t)
      (dolist (enabled-theme (copy-sequence custom-enabled-themes))
        (unless (eq enabled-theme theme)
          (disable-theme enabled-theme))))
    (message "Enabled random theme: %s" theme)))

(define-key my-overrides-mode-map (kbd "M-9") #'my/random-theme)

(defvar my/consult-font-history nil
  "Minibuffer history for `my/consult-font'.")

(defvar my/consult-font--monospace-cache nil
  "Cached list of monospaced font families.
Computed on first use of the monospaced-only filter and reused for the
rest of the session.")

(defun my/consult-font--families ()
  "Return the available font families, sorted and without duplicates."
  (sort (delete-dups (font-family-list)) #'string<))

(defun my/consult-font--raw-family (face)
  "Return FACE's explicitly set family, or nil when unspecified."
  (when (facep face)
    (let ((family (face-attribute face :family nil nil)))
      (unless (eq family 'unspecified)
        family))))

(defun my/consult-font--current-family ()
  "Return the family used by the `default' face on the selected frame."
  (or (my/consult-font--raw-family 'default)
      (let ((family (face-attribute 'default :family nil 'default)))
        (unless (eq family 'unspecified)
          family))
      "Monospace"))

(defun my/consult-font--fixed-pitch-p (family)
  "Return non-nil when FAMILY is a fixed-pitch font.
Prefer the XLFD spacing field when the backend reports it.  Some fonts
(notably Noto Sans Mono) leave that field unspecified, so fall back to
comparing the font's maximum and average advance widths: in a
monospaced font every glyph has the same width."
  (let* ((info (ignore-errors (font-info family)))
         (xlfd (and info (aref info 0))))
    (cond
     ((not info) nil)
     ((and (stringp xlfd) (string-match-p "-[mc]-" xlfd)) t)
     ((and (stringp xlfd) (string-match-p "-p-" xlfd)) nil)
     (t (= (aref info 7) (aref info 11))))))

(defun my/consult-font--monospace-families ()
  "Return the available monospaced font families.
The result is cached in `my/consult-font--monospace-cache'."
  (unless my/consult-font--monospace-cache
    (message "Checking font spacing...")
    (setq my/consult-font--monospace-cache
          (seq-filter #'my/consult-font--fixed-pitch-p
                      (my/consult-font--families)))
    (message nil))
  my/consult-font--monospace-cache)

(defun my/consult-font--set-families (default fixed variable)
  "Set the `default', `fixed-pitch' and `variable-pitch' families.
DEFAULT is the family for `default'.  FIXED and VARIABLE are the
explicit families for the pitch faces; nil means restore the face to
`unspecified' so it keeps inheriting from `default'."
  (set-face-attribute 'default nil :family default)
  (when (facep 'fixed-pitch)
    (set-face-attribute 'fixed-pitch nil :family (or fixed 'unspecified)))
  (when (facep 'variable-pitch)
    (set-face-attribute 'variable-pitch nil :family (or variable 'unspecified))))

(defun my/consult-font--preview (family saved-default saved-fixed saved-variable)
  "Preview FAMILY, keeping the pitch faces consistent.
SAVED-DEFAULT is the family active before previewing.  When FAMILY is
that same family, leave the pitch faces untouched.  Return non-nil when
FAMILY is fixed-pitch."
  (let ((mono (my/consult-font--fixed-pitch-p family)))
    (if (equal family saved-default)
        (my/consult-font--set-families family saved-fixed saved-variable)
      (my/consult-font--set-families
       family
       (if mono family saved-fixed)
       (if mono saved-variable family)))
    mono))

(defun my/consult-font (font)
  "Select FONT with live preview during candidate navigation.
A DIY replacement for a `consult'-style font picker.  When called
interactively, preview each font as you navigate the `completing-read';
the font's height and the frame geometry are left unchanged.  With a
prefix argument, offer only monospaced families.

The current font is marked with `*' and every candidate is followed by
a short sample rendered in that family.  Choices are applied to all
existing frames and to future frames.  On abort (C-g), the font that
was active before the preview is restored."
  (interactive
   (let* ((all-fonts (my/consult-font--families))
          (fonts (if current-prefix-arg
                     (my/consult-font--monospace-families)
                   all-fonts))
          (saved-default (my/consult-font--current-family))
          (saved-fixed (my/consult-font--raw-family 'fixed-pitch))
          (saved-variable (my/consult-font--raw-family 'variable-pitch))
          (mono-cache my/consult-font--monospace-cache)
          (affixate
           (lambda (cands)
             (mapcar
              (lambda (cand)
                (let* ((prefix (if (equal cand saved-default)
                                   (propertize "* " 'face 'success)
                                 "  "))
                       (status (cond
                                ((and mono-cache (member cand mono-cache))
                                 (propertize "mono" 'face 'shadow))
                                (mono-cache
                                 (propertize "prop" 'face 'shadow))
                                (t "")))
                       (sample (propertize "AaBb 0123"
                                           'face `(:family ,cand)))
                       (suffix (concat "  " status
                                       (if (string-empty-p status) "" "  ")
                                       sample)))
                  (list cand prefix suffix)))
              cands)))
          (sort-fn
           (lambda (cands)
             (let (active rest)
               (dolist (cand cands)
                 (if (equal cand saved-default)
                     (push cand active)
                   (push cand rest)))
               (append (nreverse active)
                       (sort (nreverse rest) #'string<)))))
          (collection
           (lambda (string pred action)
             (if (eq action 'metadata)
                 `(metadata
                   (category . font)
                   (display-sort-function . ,sort-fn)
                   (cycle-sort-function . ,sort-fn)
                   (affixation-function . ,affixate))
               (complete-with-action action fonts string pred))))
          (current nil)
          (preview
           (lambda ()
             (let* ((cand
                     (cond
                      ((and (bound-and-true-p icomplete-mode)
                            completion-all-sorted-completions)
                       (car completion-all-sorted-completions))
                      (t (minibuffer-contents-no-properties))))
                    (match (and cand (car (member cand fonts)))))
               (when (and match (not (equal current match)))
                 (setq current match)
                 (condition-case nil
                     (let ((inhibit-redisplay t))
                       (my/consult-font--preview
                        match saved-default saved-fixed saved-variable))
                   (error nil)))))))
     (unless fonts
       (user-error "No font families found (a graphical frame is required)"))
     (unwind-protect
         (list
          (minibuffer-with-setup-hook
              (lambda ()
                (add-hook 'post-command-hook preview nil t))
            (completing-read
             (if current-prefix-arg "Monospaced font: " "Font family: ")
             collection nil t nil 'my/consult-font-history)))
       (let ((inhibit-redisplay t))
         (my/consult-font--set-families
          saved-default saved-fixed saved-variable)))))
  (let ((mono (my/consult-font--preview
               font (my/consult-font--current-family)
               (my/consult-font--raw-family 'fixed-pitch)
               (my/consult-font--raw-family 'variable-pitch))))
    (message "Font: %s%s" font (if mono " (monospaced)" ""))))

(define-key my-overrides-mode-map (kbd "M-8") #'my/consult-font)

(defvar my/window-dividers-hidden t
  "Non-nil when window dividers should be painted invisible.
The default is t: dividers start with `window-divider-mode' enabled
but use the frame background colour, so no divider line is visible.")

(defvar my/window-dividers--saved-colors nil
  "Alist of (FRAME . COLOR) saved before hiding window dividers.")

(defconst my/window-dividers--faces
  '(vertical-border
    window-divider
    window-divider-first-pixel
    window-divider-last-pixel)
  "Faces used for window borders and dividers.")

(defun my/window-dividers--set-frame-color (frame color)
  "Set the window divider faces on FRAME to COLOR."
  (dolist (face my/window-dividers--faces)
    (set-face-attribute face frame :foreground color)))

(defun my/window-dividers-hidden-p ()
  "Return non-nil when the divider face uses the frame background colour."
  (let* ((frame (selected-frame))
         (fg (face-foreground 'window-divider frame t))
         (bg (face-background 'default frame)))
    (or (equal fg bg)
        (and fg bg
             (equal (color-values fg) (color-values bg))))))

(defun my/window-dividers--hide (&optional quiet)
  "Enable window dividers and paint them with the frame background.
When QUIET is non-nil, do not echo a status message."
  (unless window-divider-mode
    (window-divider-mode 1))
  (setq my/window-dividers-hidden t)
  (setq my/window-dividers--saved-colors
        (mapcar (lambda (frame)
                  (cons frame
                        (face-foreground 'window-divider frame t)))
                (frame-list)))
  (dolist (frame (frame-list))
    (my/window-dividers--set-frame-color
     frame (face-background 'default frame)))
  (dolist (face my/window-dividers--faces)
    (set-face-attribute face nil :foreground (face-background 'default)))
  (unless quiet
    (message "Window dividers hidden")))

(defun my/window-dividers--show ()
  "Restore the saved window divider colours."
  (unless window-divider-mode
    (window-divider-mode 1))
  (setq my/window-dividers-hidden nil)
  (dolist (face my/window-dividers--faces)
    (set-face-attribute face nil :foreground my/divider-color))
  (dolist (saved my/window-dividers--saved-colors)
    (when (frame-live-p (car saved))
      (my/window-dividers--set-frame-color
       (car saved) (or (cdr saved) my/divider-color))))
  (dolist (frame (frame-list))
    (unless (assq frame my/window-dividers--saved-colors)
      (my/window-dividers--set-frame-color frame my/divider-color)))
  (setq my/window-dividers--saved-colors nil)
  (message "Window dividers shown"))

(defun my/toggle-window-dividers ()
  "Hide or show window dividers by colour instead of disabling the mode.
Hiding enables `window-divider-mode' and paints the divider and
`vertical-border' faces with the frame background, which removes the
residual one-pixel line left when the mode is disabled.  Showing
restores the saved divider colour."
  (interactive)
  (if (my/window-dividers-hidden-p)
      (my/window-dividers--show)
    (my/window-dividers--hide)))

(defun my/set-divider-color-and-show ()
  "Prompt for a divider colour and make window dividers visible."
  (interactive)
  (setq my/window-dividers-hidden nil
        my/window-dividers--saved-colors nil)
  (unless window-divider-mode
    (window-divider-mode 1))
  (call-interactively #'my/set-divider-color)
  (dolist (frame (frame-list))
    (set-face-attribute 'vertical-border frame :foreground
                        (face-foreground 'window-divider frame t))))

;; Dividers start hidden: mode enabled, faces painted with the frame
;; background.  The theme hook re-applies this after every theme load.
(when my/window-dividers-hidden
  (my/window-dividers--hide t))

(require 'transient)

(transient-define-prefix my/appearance-menu ()
  "Appearance — themes, fonts, and colours."
  [["Theme"
    ("t" "choose theme" my/consult-theme)
    ("T" "random theme" my/random-theme)]
   ["Font"
    ("f" "choose font" my/consult-font)
    ("+" "larger" (lambda () (interactive) (my/global-font-size-change 1))
     :transient t)
    ("-" "smaller" (lambda () (interactive) (my/global-font-size-change -1))
     :transient t)
    ("0" "reset zoom" my/reset-display-scale)]
   ["Colours"
    ("a" "accent" my/sync-ui-accent-color)
    ("u" "cursor" set-cursor-color)
    ("U" "foreground" set-foreground-color)
    ("B" "background" set-background-color)
    ("D" "divider colour" my/set-divider-color-and-show)
    ("d" "hide/show dividers" my/toggle-window-dividers :transient t)]])

(define-key my-win-keymap (kbd "a") #'my/appearance-menu)
(define-key my-win-keymap (kbd "d") #'my/toggle-window-dividers)

;;
;; -> org-sell-summary
;;
(defun my/org-sell-summary--format (value)
  "Return VALUE formatted for the summary table.
Numeric values get two decimals; anything else, including nil and
empty strings, is returned as trimmed text."
  (let ((value (and value (string-trim value))))
    (cond ((or (null value) (string= value "")) "")
          ((string-match-p "\\`-?[0-9]+\\(?:\\.[0-9]+\\)?\\'" value)
           (format "%.2f" (string-to-number value)))
          (t value))))

(defun my/org-sell-summary--rows ()
  "Collect summary rows for each heading with a TODO keyword.
Each row is a list (ITEM STATUS TARGET SOLD)."
  (let (rows)
    (org-element-map (org-element-parse-buffer) 'headline
      (lambda (headline)
        (when-let* ((keyword (org-element-property :todo-keyword headline)))
          (push (list (org-element-property :raw-value headline)
                      (format "%s" keyword)
                      (my/org-sell-summary--format (org-element-property :TARGET headline))
                      (my/org-sell-summary--format (org-element-property :SOLD headline)))
                rows))))
    (nreverse rows)))

(defun my/org-sell-summary--sum (rows column)
  "Return the sum of numeric COLUMN in ROWS, formatted with two decimals."
  (format "%.2f"
          (apply #'+ (mapcar (lambda (row) (string-to-number (nth column row)))
                             rows))))

(defun my/org-sell-summary--table ()
  "Build the heading summary table for the current buffer."
  (let* ((rows (my/org-sell-summary--rows))
         (table (append rows
                        (list (list "TOTAL" ""
                                    (my/org-sell-summary--sum rows 2)
                                    (my/org-sell-summary--sum rows 3))))))
    (concat "| Item | Status | Target | Sold |\n"
            "|------+--------+--------+------|\n"
            (mapconcat (lambda (row)
                         (concat "| " (mapconcat #'identity row " | ") " |"))
                       table "\n"))))

(defun org-dblock-write:sell-summary (_params)
  "Write a summary table of the buffer's TODO headings."
  (insert (my/org-sell-summary--table))
  (org-table-align))

(defun my/org-sell-summary--update-on-save ()
  "Refresh `sell-summary' dynamic blocks before saving the buffer."
  (when (and (derived-mode-p 'org-mode)
             (save-excursion
               (goto-char (point-min))
               (re-search-forward "^[ \t]*#\\+BEGIN:[ \t]*sell-summary\\>" nil t)))
    (let ((inhibit-message t))
      (org-update-all-dblocks))))

(add-hook 'before-save-hook #'my/org-sell-summary--update-on-save)

(with-eval-after-load 'org
  (org-dynamic-block-define "sell-summary"
                            (lambda ()
                              (interactive)
                              (org-create-dblock '(:name "sell-summary")))))

;;
;; -> media-management
;;
(defun my/media-run (command &optional dir)
  "Run a shell COMMAND asynchronously in DIR (defaulting to ~/nas)."
  (let* ((default-directory (expand-file-name (or dir "~/nas")))
         (buf-name (format "*media: %s*" command)))
    (async-shell-command command buf-name)
    (pop-to-buffer buf-name)))

(defun my/media-tag-images ()
  "Tag images in current directory using exiftool."
  (interactive)
  (my/media-run "tag_image_out.sh" default-directory))

(defun my/media-tag-videos ()
  "Tag videos in current directory using xmp sidecars."
  (interactive)
  (my/media-run "tag_video_out.sh" default-directory))

(defun my/media-process-images ()
  "Interactive image resizer (art, scans, photos)."
  (interactive)
  (my/media-run "images.sh"))

(defun my/media-verify-photos ()
  "Verify generated photos against the NAS source tree.
Reports missing outputs and any files that images.sh would not
generate from the current source selection."
  (interactive)
  (my/media-run "verify_photos.sh"))

(defun my/media-process-videos ()
  "Resize videos from ~/nas/Photos to ~/DCIM/Videos."
  (interactive)
  (my/media-run "videos.sh"))

(defun my/media-sync-nas ()
  "Sync photos out to NAS."
  (interactive)
  (my/media-run "mysync --photos out"))

(defun my/media-regenerate-thumbnails ()
  "Regenerate missing tagged gallery thumbnails."
  (interactive)
  (my/media-run "tagged_thumbnail_update.sh" "~/DCIM/content/static/tagged"))

(defun my/media-clean-images ()
  "Remove resized jpg files from static image directories."
  (interactive)
  (my/media-run "rm -fr $(find ~/DCIM/content/static/art--gallery ~/DCIM/content/static/scans ~/DCIM/content/static/photos -mindepth 2 -name '*.jpg') 2>/dev/null; echo 'Image directories cleaned'"))

(defun my/media-clean-tagged ()
  "Remove resized jpg files from static/tagged directory."
  (interactive)
  (my/media-run "rm -fr $(find ~/DCIM/content/static/tagged -mindepth 2 -name '*.jpg') 2>/dev/null; echo 'Tagged directory cleaned'"))

(defun my/media-clean-all ()
  "Remove all resized images from static directories."
  (interactive)
  (my/media-run "rm -fr $(find ~/DCIM/content/static/art--gallery ~/DCIM/content/static/scans ~/DCIM/content/static/photos ~/DCIM/content/static/tagged -mindepth 2 -name '*.jpg') 2>/dev/null; echo 'All image directories cleaned'"))

(unless noninteractive
  (require 'transient)

  (transient-define-prefix my/media-menu ()
    "Media — tagging, syncing, cleaning, and web publishing."
    [["Tag"
      ("ti" "tag images"    my/media-tag-images)
      ("tv" "tag videos"   my/media-tag-videos)]
     ["Process & Sync"
      ("p"  "process images"       my/media-process-images)
      ("v"  "process videos"       my/media-process-videos)
      ("s"  "sync to NAS"          my/media-sync-nas)]
     ["Clean & Maint"
      ("ci" "clean image dirs"     my/media-clean-images)
      ("ct" "clean tagged dir"     my/media-clean-tagged)
      ("ca" "clean all"            my/media-clean-all)
      ("V"  "verify photos"        my/media-verify-photos)
      ("r"  "regenerate"           my/media-regenerate-thumbnails)]
     ["Web Publishing"
      ("wu" "web update site…"     (lambda (site)
                                     (interactive (list (completing-read "Site: " '("dyerdwelling" "art" "katieboo85" "emacs") nil t)))
                                     (my/media-run (format "web update %s" site))))
      ("wp" "web publish site…"    (lambda (site)
                                     (interactive (list (completing-read "Site: " '("dyerdwelling" "art" "katieboo85" "emacs") nil t)))
                                     (my/media-run (format "web publish %s" site))))
      ("wa" "web publish all"      (lambda () (interactive) (my/media-run "web publish all")))]])

  (define-key my-overrides-mode-map (kbd "C-c M") #'my/media-menu))

;;
;; -> opencode-sessions
;;
(require 'cl-lib)
(require 'sqlite nil t)

;;; 1. Process launcher helper
(defun opencode-open-session-terminal (session-id directory)
  "Open a terminal at DIRECTORY running opencode connected to SESSION-ID."
  (let* ((default-directory (if (and directory (file-directory-p directory))
                                (file-name-as-directory directory)
                              (expand-file-name "~")))
         (terminal (cond ((executable-find "foot") "foot")
                         ((executable-find "ghostty") "ghostty")
                         ((executable-find "alacritty") "alacritty")
                         ((executable-find "wezterm") "wezterm")
                         (t "xterm")))
         (args (cond
                ((string= terminal "foot") (list "-D" default-directory "opencode" "--session" session-id))
                ((string= terminal "ghostty") (list "--working-directory" default-directory "-e" "opencode" "--session" session-id))
                ((string= terminal "wezterm") (list "start" "--cwd" default-directory "opencode" "--session" session-id))
                (t (list "-e" "opencode" "--session" session-id)))))
    (message "Launching %s for OpenCode session %s..." terminal session-id)
    (apply #'start-process (concat "opencode-" session-id) nil terminal args)))

;;; 2. Robust native session listing (with JSON/data parsing & filtering support)
(cl-defun opencode-list-sessions-native (&optional title-filter)
  "Query the local OpenCode SQLite database and render sessions as Org.
Each session becomes a level-1 headline with a properties drawer, so
folding, `org-goto', `imenu', sparse trees and `org-occur' work natively.
If TITLE-FILTER is provided, filters results matching the session title."
  (interactive)
  (let* ((db-path (expand-file-name "~/.local/share/opencode/opencode.db"))
         (buf (get-buffer-create "*OpenCode Sessions*")))
    (if (not (file-exists-p db-path))
        (error "OpenCode database not found at %s" db-path)
      (unless (fboundp 'sqlite-open)
        (error "Native SQLite support is not available in this Emacs build"))

      (let* ((db (sqlite-open db-path))
             ;; OpenCode v2 stores sessions in `session_v2' and messages in
             ;; `session_message'.  User text lives at .text, assistant text is
             ;; one of the .content blocks, and agent/model are session columns.
             ;; The old `session'/`message'/`part' tables are legacy: they stop
             ;; receiving new rows after the v2 migration.
             (query-base "
               SELECT
                 s.id,
                 s.time_created,
                 s.time_updated,
                 s.title,
                 s.directory,
                 s.path,
                 s.agent,
                 (json_extract(s.model,'$.id') || ' (' ||
                  json_extract(s.model,'$.providerID') || ')') as resolved_model,
                 (SELECT CASE m.type
                           WHEN 'user' THEN json_extract(m.data,'$.text')
                           ELSE (SELECT json_extract(j.value,'$.text')
                                 FROM json_each(m.data,'$.content') j
                                 WHERE json_extract(j.value,'$.type') = 'text'
                                 ORDER BY j.key DESC LIMIT 1)
                         END
                  FROM session_message m
                  WHERE m.session_id = s.id
                    AND m.type IN ('user','assistant')
                    AND (m.type = 'user'
                         OR EXISTS (SELECT 1 FROM json_each(m.data,'$.content') j2
                                    WHERE json_extract(j2.value,'$.type') = 'text'))
                  ORDER BY m.seq DESC LIMIT 1) as last_msg
               FROM session_v2 s
               WHERE s.parent_id IS NULL AND s.time_archived IS NULL ")
             ;; Apply filter if requested (? is bound to a LIKE pattern).
             (filtered (and title-filter (not (string-empty-p title-filter))))
             (query (if filtered
                        (concat query-base
                                "AND s.title LIKE ? ORDER BY s.time_updated DESC LIMIT 20;")
                      (concat query-base "ORDER BY s.time_updated DESC LIMIT 20;")))
             (rows (sqlite-select db query
                                  (and filtered (vector (concat "%" title-filter "%"))))))
        (sqlite-close db)

        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert "#+TITLE: OpenCode Sessions\n")
            (insert "#+STARTUP: overview\n")
            (if title-filter
                (insert (format "#+SUBTITLE: Filter %S — %d match(es), most recent first\n\n"
                                title-filter (length rows)))
              (insert "#+SUBTITLE: Most recent first — TAB folds, org-goto / imenu jumps, Connect opens a terminal\n\n"))

            (if (null rows)
                (insert "No matching sessions found.\n")
              (dolist (row rows)
                (let* ((id (nth 0 row))
                       (created-raw (nth 1 row))
                       (updated-raw (nth 2 row))
                       (title-raw (or (nth 3 row) "Untitled Session"))
                       ;; Headlines, properties and tables must stay single-line.
                       (title (string-trim
                               (replace-regexp-in-string "[ \t\n]+" " " title-raw)))
                       (directory (nth 4 row))
                       (path (nth 5 row))
                       (agent (or (nth 6 row) "primary"))
                       (model (or (nth 7 row) "default"))
                       (last-msg-raw (nth 8 row))

                       (project-root (cond
                                      ((and directory (not (string-empty-p directory))) directory)
                                      ((and path (not (string-empty-p path))) path)
                                      (t "Unknown Workspace")))
                       (project-short (if (string= project-root "Unknown Workspace")
                                          project-root
                                        (abbreviate-file-name project-root)))

                       ;; SQL already extracted the text; normalise whitespace.
                       (msg-snippet
                        (if (and last-msg-raw (not (string-empty-p last-msg-raw)))
                            (let ((text (string-trim
                                         (replace-regexp-in-string "[ \t\n]+" " " last-msg-raw))))
                              (if (> (length text) 400)
                                  (concat (substring text 0 397) "...")
                                text))
                          "No messages yet"))

                       (created-str (if (numberp created-raw)
                                        (format-time-string "%Y-%m-%d %H:%M"
                                                            (seconds-to-time (/ created-raw 1000.0)))
                                      "Unknown"))
                       (updated-str (if (numberp updated-raw)
                                        (format-time-string "%Y-%m-%d %H:%M"
                                                            (seconds-to-time (/ updated-raw 1000.0)))
                                      "Unknown")))

                  ;; Each session is a level-1 Org headline so folding,
                  ;; org-goto, imenu, sparse trees, etc. work natively.
                  (insert (format "* %s\n" title))
                  (insert ":PROPERTIES:\n")
                  (insert (format ":SESSION_ID: %s\n" id))
                  (insert (format ":DIRECTORY: %s\n" project-root))
                  (insert (format ":AGENT: %s\n" agent))
                  (insert (format ":MODEL: %s\n" model))
                  (insert (format ":CREATED: %s\n" created-str))
                  (insert (format ":UPDATED: %s\n" updated-str))
                  (insert ":END:\n")
                  (insert (format "- Directory :: %s\n" project-short))
                  (insert (format "- Agent :: %s (%s)\n" agent model))
                  (insert (format "- Activity :: Created %s, Updated %s\n"
                                  created-str updated-str))
                  (insert (format "- Session :: %s\n" id))
                  (insert (format "- Connect :: [[elisp:(opencode-open-session-terminal %s %s)][Open in terminal]]\n"
                                  (prin1-to-string id)
                                  (prin1-to-string project-root)))
                  (insert "- Last ::\n")
                  (insert "#+BEGIN_QUOTE\n")
                  (insert msg-snippet "\n")
                  (insert "#+END_QUOTE\n\n"))))
            (org-mode)
            ;; Honour #+STARTUP even if the user overrides
            ;; `org-startup-folded' globally.
            (when (fboundp 'org-overview)
              (ignore-errors (org-overview)))
            (read-only-mode 1)
            ;; Keep point/cursor at the top whenever the buffer is (re)built.
            (goto-char (point-min))))
        ;; Display the buffer, focus its window, and park point at the top.
        (let ((win (display-buffer buf)))
          (when (window-live-p win)
            (select-window win)
            (set-window-point win (point-min))))))))

(defface my/grep-search-face
  '((((background dark))
     :background "#f9e2af" :foreground "#1e1e2e" :weight bold)
    (t
     :background "#4c4f69" :foreground "#eff1f5" :weight bold))
  "Face for the `my/grep' search term in the mode line.
An explicit background is used because `mode-line-emphasis' only adds a
bold weight, which is easy to lose against a themed mode line.")

(defun my/grep (search-term &optional directory glob)
  "Run ripgrep (rg) with SEARCH-TERM and optionally DIRECTORY and GLOB.
If ripgrep is unavailable, fall back to Emacs's rgrep command. Highlights SEARCH-TERM in results.
By default, only the SEARCH-TERM needs to be provided. If called with a
universal argument, DIRECTORY and GLOB are prompted for as well."
  (interactive
   (let* ((univ-arg current-prefix-arg)
          (default-search-term
           (cond
            ((use-region-p)
             (buffer-substring-no-properties (region-beginning) (region-end)))
            ((thing-at-point 'symbol t))
            ((thing-at-point 'word t))
            (t ""))))
     (list
      (read-string (if (string-empty-p default-search-term)
                       "Search for: "
                     (format "Search for (default `%s`): " default-search-term))
                   nil nil default-search-term)
      (when univ-arg (read-directory-name "Directory: "))
      (when univ-arg (read-string "File pattern (glob, default: ): " nil nil "")))))
  (let* ((directory (expand-file-name (or directory default-directory)))
         (glob (or glob ""))
         (buffer-name "*grep*"))
    (if (executable-find "rg")
        (let ((buffer (get-buffer-create buffer-name)))
          (with-current-buffer buffer
            (setq default-directory directory)
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert (format "-*- mode: grep; default-directory: \"%s\" -*-\n\n" directory))
              (if (not (string= "" glob))
                  (insert (format "[o] Glob: %s\n\n" glob)))
              (insert "Searching...\n\n"))
            (grep-mode)
            (setq-local my/grep-search-term search-term)
            (setq-local my/grep-directory directory)
            (setq-local my/grep-glob glob)
            ;; Echo the active search term in the mode line, so it stays
            ;; visible while scrolling through the results
            (setq-local mode-line-process
                        (list (propertize (format " [%s]" search-term)
                                          'face 'my/grep-search-face))))
          
          (pop-to-buffer buffer)
          (goto-char (point-min))
          
          (make-process
           :name "ripgrep"
           :buffer buffer
           :command `("rg" "--color=never" "--max-columns=500" 
                      "--column" "--line-number" "--no-heading" 
                      "--smart-case" "-e" ,search-term
                      "--glob" ,glob ,directory)
           :filter (lambda (proc string)
                     (when (buffer-live-p (process-buffer proc))
                       (with-current-buffer (process-buffer proc)
                         (let ((inhibit-read-only t)
                               (moving (= (point) (process-mark proc))))
                           (setq string (replace-regexp-in-string "[\r\0\x01-\x08\x0B-\x0C\x0E-\x1F]" "" string))
                           ;; Replace full directory path with ./ in the incoming output
                           (setq string (replace-regexp-in-string 
                                         (concat "^" (regexp-quote directory))
                                         "./"
                                         string))
                           (save-excursion
                             (goto-char (process-mark proc))
                             (insert string)
                             (set-marker (process-mark proc) (point)))
                           (if moving (goto-char (process-mark proc)))))))
           :sentinel
           (lambda (proc _event)
             (when (memq (process-status proc) '(exit signal))
               (with-current-buffer (process-buffer proc)
                 (let ((inhibit-read-only t))
                   ;; Remove "Searching..." line
                   (goto-char (point-min))
                   (while (re-search-forward "Searching\\.\\.\\.\n\n" nil t)
                     (replace-match "" nil t))

                   ;; Clean up the output - replace full paths with ./
                   (goto-char (point-min))
                   (forward-line 3)
                   (let ((start-pos (point)))
                     (while (re-search-forward (concat "^" (regexp-quote directory)) nil t)
                       (replace-match "./" t t))
                     
                     ;; Check if any results were found
                     (goto-char start-pos)
                     (when (= (point) (point-max))
                       (insert "No results found.\n")))
                   
                   (goto-char (point-max))
                   (insert "\nRipgrep finished\n")

                   ;; Highlight search terms using grep's match face
                   (goto-char (point-min))
                   (forward-line 3)
                   (save-excursion
                     (while (re-search-forward (regexp-quote search-term) nil t)
                       (put-text-property (match-beginning 0) (match-end 0)
                                          'face 'match)
                       (put-text-property (match-beginning 0) (match-end 0)
                                          'font-lock-face 'match))))
                 
                 ;; Set up keybindings
                 (local-set-key (kbd "D") 
                                (lambda () 
                                  (interactive)
                                  (my/grep my/grep-search-term 
                                           (read-directory-name "New search directory: ")
                                           my/grep-glob)))
                 (local-set-key (kbd "S") 
                                (lambda () 
                                  (interactive)
                                  (my/grep (read-string "New search term: "
                                                        nil nil my/grep-search-term)
                                           my/grep-directory
                                           my/grep-glob)))
                 (local-set-key (kbd "o") 
                                (lambda () 
                                  (interactive)
                                  (my/grep my/grep-search-term
                                           my/grep-directory
                                           (read-string "New glob: "))))
                 (local-set-key (kbd "g") 
                                (lambda () 
                                  (interactive)
                                  (my/grep my/grep-search-term my/grep-directory my/grep-glob)))
                 
                 (goto-char (point-min))
                 (message "ripgrep finished."))))
           )
          (message "ripgrep started..."))
      ;; Fallback to rgrep
      (progn
        (setq default-directory directory)
        (message (format "%s : %s : %s" search-term glob directory))
        (rgrep search-term (if (string= "" glob) "*" glob) directory)))))

(defun my-org-reveal-on-next-error ()
  "Reveal the location of search results in an Org file."
  (when (derived-mode-p 'org-mode)
    (org-reveal)))

(add-hook 'next-error-hook 'my-org-reveal-on-next-error)

(setq jinx-languages "en_GB")

;; Legacy engine: the automatic fallback for when jinx or its Enchant
;; module cannot be used.  hunspell works on Windows from the bundled
;; binaries in the vanilla profile.
(setq ispell-local-dictionary "en_GB")
(setq ispell-program-name "hunspell")
(setq ispell-alternate-dictionary
      (expand-file-name "en_GB-words.txt"
                        (file-name-directory (or load-file-name buffer-file-name))))
(setq dictionary-default-dictionary "*")
(setq dictionary-server "dict.org")
(setq dictionary-use-single-buffer t)

(defun my/flyspell-add-word-to-dict ()
  "Add the word under point to the personal dictionary and refresh the errors list."
  (interactive)
  (when-let ((button (button-at (point))))
    (let* ((word (button-label button))
           (target-buffer (button-get button 'buffer))
           (target-pos (button-get button 'position)))

      ;; Switch to the source buffer, go to the word, and add it to dictionary
      (with-current-buffer target-buffer
        (save-excursion
          (goto-char target-pos)
          ;; Use ispell to add the word to the personal dictionary
          (ispell-send-string (concat "*" word "\n"))
          ;; Tell ispell we're done and the buffer hasn't changed
          (ispell-send-string "#\n")
          (when-let ((proc (get-process "ispell")))
            (accept-process-output proc 0.5))
          (message "Added '%s' to the dictionary." word)))

      (with-current-buffer target-buffer
        (pop-to-buffer target-buffer)
        (my/collect-flyspell-errors)))))

(defun my/collect-flyspell-errors ()
  "Collect all flyspell errors in the current buffer and display them in a separate buffer with clickable links."
  (interactive)
  ;; Store the buffer name and buffer itself for later reference
  (let* ((source-buffer (current-buffer))
         (source-buffer-name (buffer-name))
         (error-list nil))
    
    ;; Ensure the buffer is fully spell-checked
    (flyspell-buffer)
    
    ;; Collect all misspelled words and their positions
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((overlays (overlays-at (point)))
              (moved nil))
          (dolist (overlay overlays)
            (when (overlay-get overlay 'flyspell-overlay)
              (let ((start (overlay-start overlay))
                    (end (overlay-end overlay))
                    (word (buffer-substring-no-properties 
                           (overlay-start overlay) 
                           (overlay-end overlay)))
                    (line-num (line-number-at-pos (overlay-start overlay))))
                ;; Store the buffer name string rather than buffer object
                (push (list word start end line-num) error-list)
                (goto-char end)
                (setq moved t))))
          (unless moved
            (forward-char 1)))))
    
    ;; Sort by position in buffer
    (setq error-list (nreverse error-list))
    
    ;; Create and populate the errors buffer
    (let ((errors-buffer (get-buffer-create "*Flyspell Errors*")))
      (with-current-buffer errors-buffer
        (let ((inhibit-read-only t))
          (pop-to-buffer errors-buffer)
          (visual-line-mode 1)
          (erase-buffer)
          (insert (format "Flyspell Errors in %s (%d found)\n\n" 
                          source-buffer-name
                          (length error-list)))
          
          ;; Add all the errors with buttons
          (dolist (error-info error-list)
            (let ((word (nth 0 error-info))
                  (start (nth 1 error-info)))
              
              ;; Store position as a text property for the button
              (insert-button word
                             'follow-link t
                             'help-echo "Click to jump to this misspelled word"
                             'buffer source-buffer
                             'position start
                             'action (lambda (button)
                                       (switch-to-buffer (button-get button 'buffer))
                                       (goto-char (button-get button 'position))
                                       (recenter)))
              (insert " ")))
          
          (special-mode)

          ;; keybindings
          (local-set-key (kbd "g") 
                         (lambda () 
                           (interactive)
                           (let ((button (button-at (point))))
                             (with-current-buffer (button-get button 'buffer)
                               (my/collect-flyspell-errors)))))
          (local-set-key (kbd "a") 'my/flyspell-add-word-to-dict)
          (local-set-key (kbd "q") 'quit-window))))))

;; Collated list of misspellings, jinx edition: the restored
;; *Flyspell Errors* workflow (clickable words, a = add to dictionary,
;; g = refresh, q = quit), driven by jinx overlays.
(declare-function jinx--force-overlays "jinx")
(declare-function jinx--save-personal "jinx")
(declare-function jinx--recheck-overlays "jinx")
(declare-function jinx--load-module "jinx")

(defun my/jinx-add-word-to-dict ()
  "Add the word at point to jinx's personal dictionary and refresh the errors list."
  (interactive)
  (when-let ((button (button-at (point))))
    (let* ((word (button-label button))
           (target-buffer (button-get button 'buffer))
           (target-pos (button-get button 'position)))

      ;; Switch to the source buffer, go to the word, and add it to
      ;; the Enchant personal dictionary -- the same save the
      ;; correction menu's @word candidate performs.
      (with-current-buffer target-buffer
        (save-excursion
          (goto-char target-pos)
          (jinx--save-personal 'add ?@ word)
          (jinx--recheck-overlays)
          (message "Added '%s' to the dictionary." word)))

      (with-current-buffer target-buffer
        (pop-to-buffer target-buffer)
        (my/collect-jinx-errors)))))

(defun my/collect-jinx-errors ()
  "Collect all jinx misspellings in the current buffer and display them in a separate buffer with clickable links."
  (interactive)
  ;; Store the buffer name and buffer itself for later reference
  (let* ((source-buffer (current-buffer))
         (source-buffer-name (buffer-name))
         ;; Force a full-buffer check, like `flyspell-buffer' did.  A
         ;; clean buffer user-errors into an empty list.  Keep jinx's
         ;; returned order: it starts after point, the same order C-,
         ;; steps through with `jinx-next'.
         (overlays (condition-case nil
                       (jinx--force-overlays (point-min) (point-max))
                     (user-error nil)))
         (error-list nil))

    ;; Collect all misspelled words and their positions
    (dolist (overlay overlays)
      (push (list (buffer-substring-no-properties
                   (overlay-start overlay) (overlay-end overlay))
                  (overlay-start overlay)
                  (overlay-end overlay)
                  (line-number-at-pos (overlay-start overlay)))
            error-list))
    (setq error-list (nreverse error-list))

    ;; Create and populate the errors buffer
    (let ((errors-buffer (get-buffer-create "*Jinx Errors*")))
      (with-current-buffer errors-buffer
        (let ((inhibit-read-only t))
          (pop-to-buffer errors-buffer)
          (visual-line-mode 1)
          (erase-buffer)
          (insert (format "Jinx Errors in %s (%d found)\n\n"
                          source-buffer-name
                          (length error-list)))

          ;; Add all the errors with buttons
          (dolist (error-info error-list)
            (let ((word (nth 0 error-info))
                  (start (nth 1 error-info)))

              ;; Store position as a text property for the button
              (insert-button word
                             'follow-link t
                             'help-echo "Click to jump to this misspelled word"
                             'buffer source-buffer
                             'position start
                             'action (lambda (button)
                                       (switch-to-buffer (button-get button 'buffer))
                                       (goto-char (button-get button 'position))
                                       (recenter)))
              (insert " ")))

          (special-mode)

          ;; keybindings
          (local-set-key (kbd "g")
                         (lambda ()
                           (interactive)
                           (let ((button (button-at (point))))
                             (with-current-buffer (button-get button 'buffer)
                               (my/collect-jinx-errors)))))
          (local-set-key (kbd "a") 'my/jinx-add-word-to-dict)
          (local-set-key (kbd "q") 'quit-window))))))

(defvar my/jinx-status 'unknown
  "Cached jinx availability: t, nil, or `unknown' before the first check.")

(defun my/jinx-available-p ()
  "Return non-nil if jinx and its Enchant module can be used.
Checked once on the first `spelling-menu' invocation and cached.
When nil, the spelling menu falls back to the legacy flyspell
workflow with the local hunspell dictionary."
  (if (eq my/jinx-status 'unknown)
      (setq my/jinx-status
            (and (require 'jinx nil t)
                 (condition-case nil
                     (progn (jinx--load-module) t)
                   (error nil))))
    my/jinx-status))

(defun spelling-menu ()
  "Menu for spelling."
  (interactive)
  (let* ((jinx-p (my/jinx-available-p))
         (key (read-key
               (propertize
                (format "------- Spelling [q] Quit: (%s) -------
[s] Spelling
[l] Summary
[c] Collated"
                        (if jinx-p "jinx" "flyspell"))
                'face 'minibuffer-prompt))))
    (pcase key
      ;; Toggle spell checking in this buffer
      (?s (if jinx-p
              (call-interactively #'jinx-mode)
            (flyspell-buffer)
            (call-interactively 'flyspell-mode)))
      ;; Line-oriented summary of every misspelling
      (?l (cond
           ((and jinx-p (bound-and-true-p jinx-mode))
            (call-interactively #'jinx-occur))
           (jinx-p
            (message "Spelling is off; press s to enable it first."))
           (t (call-interactively 'my/collect-flyspell-errors))))
      ;; Collated buffer of misspelled words
      (?c (cond
           ((and jinx-p (bound-and-true-p jinx-mode))
            (call-interactively 'my/collect-jinx-errors))
           (jinx-p
            (message "Spelling is off; press s to enable it first."))
           (t (call-interactively 'my/collect-flyspell-errors))))
      ;; Quit
      (?q (message "Quit menu."))
      (?\C-g (message "Quit menu."))
      ;; Default Invalid Key
      (_ (message "Invalid key: %c" key)))))

(global-set-key (kbd "C-c s") #'spelling-menu)
;; Correct the misspelled word before point.  The completion menu
;; offers numbered suggestions, plus entries to save the word for the
;; session, in the personal dictionary, or as a file-/directory-local
;; word (M-x jinx-remove-word undoes a save).
(global-set-key (kbd "M-1") #'jinx-correct)
;; Replaces the old C-. auto-correct cycling; M-n / M-p jump
;; between misspellings from inside the correction prompt.
(global-set-key (kbd "C-.") #'jinx-correct)
;; jinx only autoloads jinx-correct/jinx-languages; declare jinx-next
;; so the C-, binding works from a cold start, before jinx is loaded.
(declare-function jinx-next "jinx" (&optional n))
(autoload #'jinx-next "jinx" "Go to next misspelled word." t)
;; Step through misspellings with C-,; a prefix argument skips N
;; words and jinx-previous is the reverse (inside the correction
;; prompt M-n / M-p do the same).
(global-set-key (kbd "C-,") #'jinx-next)
;; Org binds C-, to org-cycle-agenda, shadowing the global binding
;; in Org buffers; take C-, back for stepping through misspellings.
;; Agenda file cycling remains available on C-'.
(with-eval-after-load 'org
  (define-key org-mode-map (kbd "C-,") #'jinx-next))
;; Spell-check everywhere without going through the menu:
;; (add-hook 'emacs-startup-hook #'global-jinx-mode)

(require 'cl-lib)
(require 'color)

(defun my/color-hex-to-rgb (hex-color)
  "Convert a HEX-COLOR string to a list of RGB values."
  (unless (string-match "^#[0-9a-fA-F]\\{6\\}$" hex-color)
    (error "Invalid hex color: %s" hex-color))
  (mapcar (lambda (x) (/ (string-to-number x 16) 255.0))
          (list (substring hex-color 1 3)
                (substring hex-color 3 5)
                (substring hex-color 5 7))))

(defun my/color-rgb-to-hex (rgb)
  "Convert a list of RGB values to a hex color string."
  (format "#%02x%02x%02x"
          (round (* 255 (nth 0 rgb)))
          (round (* 255 (nth 1 rgb)))
          (round (* 255 (nth 2 rgb)))))

(defun my/color-adjust-brightness (hex-color delta)
  "Adjust the brightness of HEX-COLOR by DELTA (-1.0 to 1.0)."
  (let* ((rgb (my/color-hex-to-rgb hex-color))
         (adjusted-rgb (mapcar (lambda (c) (min 1.0 (max 0.0 (+ c delta)))) rgb)))
    (my/color-rgb-to-hex adjusted-rgb)))

(defun my/color-adjust-saturation (hex-color delta)
  "Adjust the saturation of HEX-COLOR by DELTA (-1.0 to 1.0)."
  (let* ((rgb (my/color-hex-to-rgb hex-color))
         (max (apply 'max rgb))
         (adjusted-rgb (mapcar
                        (lambda (c)
                          (if (= max 0.0)
                              c
                            (+ (* c (+ 1 delta)) (* max (- delta)))))
                        rgb)))
    (my/color-rgb-to-hex adjusted-rgb)))

(defun my/color-adjust-hue (hex-color delta)
  "Adjust the hue of HEX-COLOR by DELTA (in degrees)."
  (let* ((rgb (my/color-hex-to-rgb hex-color))
         (hsl (color-rgb-to-hsl (nth 0 rgb) (nth 1 rgb) (nth 2 rgb)))
         (new-h (mod (+ (nth 0 hsl) (/ delta 360.0)) 1.0)) ;; Wrap hue around
         (new-rgb (apply 'color-hsl-to-rgb (list new-h (nth 1 hsl) (nth 2 hsl)))))
    (my/color-rgb-to-hex new-rgb)))

(defun my/replace-color-at-point (transform-fn &rest args)
  "Replace the hex color code at point using TRANSFORM-FN with ARGS."
  (let ((bounds (bounds-of-thing-at-point 'sexp))
        (original (thing-at-point 'sexp t)))
    (if (and bounds (string-match "^#[0-9a-fA-F]\\{6\\}$" original))
        (let ((new-color (apply transform-fn original args)))
          (delete-region (car bounds) (cdr bounds))
          (insert new-color))
      (error "No valid hex color code at point"))))

(define-key my-overrides-mode-map (kbd "M-<up>") 
                (lambda () 
                  (interactive) 
                  (my/replace-color-at-point 'my/color-adjust-brightness 0.02) 
                  (my/rainbow-mode)))
(define-key my-overrides-mode-map (kbd "M-<down>") 
                (lambda () 
                  (interactive) 
                  (my/replace-color-at-point 'my/color-adjust-brightness -0.02) 
                  (my/rainbow-mode)))
(define-key my-overrides-mode-map (kbd "M-<prior>") 
                (lambda () 
                  (interactive) 
                  (my/replace-color-at-point 'my/color-adjust-saturation 0.02) 
                  (my/rainbow-mode)))
(define-key my-overrides-mode-map (kbd "M-<next>") 
                (lambda () 
                  (interactive) 
                  (my/replace-color-at-point 'my/color-adjust-saturation -0.02) 
                  (my/rainbow-mode)))
(define-key my-overrides-mode-map (kbd "M-<left>") 
                (lambda () 
                  (interactive) 
                  (my/replace-color-at-point 'my/color-adjust-hue -5) 
                  (my/rainbow-mode)))
(define-key my-overrides-mode-map (kbd "M-<right>") 
                (lambda () 
                  (interactive) 
                  (my/replace-color-at-point 'my/color-adjust-hue 5) 
                  (my/rainbow-mode)))
(define-key my-overrides-mode-map (kbd "M-<home>") 'my/insert-random-color-at-point)

(global-set-key (kbd "M-g o") #'org-goto)
(setq org-goto-interface 'outline-path-completion)
(setq org-outline-path-complete-in-steps nil)

(defun my/import-bash-history-to-eshell ()
  "Import bash history into eshell history file, once per session."
  (unless (bound-and-true-p my/bash-history-imported)
    (let ((bash-history-file "~/.bash_history")
          (eshell-history-file (expand-file-name "eshell/history" user-emacs-directory)))
      (when (file-exists-p bash-history-file)
        (with-temp-buffer
          (insert-file-contents bash-history-file)
          (append-to-file (buffer-string) nil eshell-history-file))))
    (setq my/bash-history-imported t)))

(add-hook 'eshell-mode-hook #'my/import-bash-history-to-eshell)

(defun my/eshell-history-completing-read ()
  "Search eshell history using completing-read"
  (interactive)
  (insert
   (completing-read "Eshell history: "
                    (delete-dups
                     (ring-elements eshell-history-ring)))))

(setq eshell-history-size 10000)
(setq eshell-save-history-on-exit t)
(setq eshell-hist-ignoredups t)

(defun my/setup-eshell-keybindings ()
  "Setup eshell keybindings with version compatibility checks and fallbacks."
  ;; Try modern mode-specific maps first
  (with-eval-after-load 'em-hist
    (if (boundp 'eshell-hist-mode-map)
        (progn
          (define-key eshell-hist-mode-map (kbd "M-r") #'my/eshell-history-completing-read)
          (define-key eshell-hist-mode-map (kbd "M-s") nil))
      ;; Fallback to eshell-mode-map if specific mode maps don't exist
      (when (boundp 'eshell-mode-map)
        (define-key eshell-mode-map (kbd "M-r") #'my/eshell-history-completing-read)
        (define-key eshell-mode-map (kbd "M-s") nil))))
  (with-eval-after-load 'em-cmpl
    ;; Add completion category overrides
    (add-to-list 'completion-category-overrides
                 '(eshell-history (styles basic substring initials)))
    ;; Try modern completion map first, fallback to general map
    (if (boundp 'eshell-cmpl-mode-map)
        (define-key eshell-cmpl-mode-map (kbd "C-M-i") #'completion-at-point)
      (when (boundp 'eshell-mode-map)
        (define-key eshell-mode-map (kbd "C-M-i") #'completion-at-point)))))

(add-hook 'eshell-mode-hook #'my/setup-eshell-keybindings)

(defun my/load-bash-history ()
  "Load commands from .bash_history into shell history ring."
  (interactive)
  (let* ((bash-history-file (expand-file-name "~/.bash_history"))
         (existing-history (ring-elements comint-input-ring))
         (bash-history
          (when (file-exists-p bash-history-file)
            (with-temp-buffer
              (insert-file-contents bash-history-file)
              (split-string (buffer-string) "\n" t)))))
    ;; Add bash history entries to comint history ring
    (when bash-history
      (dolist (cmd (reverse bash-history))
        (unless (member cmd existing-history)
          (comint-add-to-input-history cmd))))))

(add-hook 'shell-mode-hook 'my/load-bash-history)

(defun my/shell-history-complete ()
  "Search shell history with completion."
  (interactive)
  (let* ((history (ring-elements comint-input-ring))
         (selection (completing-read "Shell history: " 
                                     (delete-dups history)
                                     nil 
                                     t)))
    (when selection
      (delete-region (comint-line-beginning-position)
                     (line-end-position))
      (insert selection))))

(define-key shell-mode-map (kbd "M-r") #'my/shell-history-complete)

(defun my-icomplete-copy-candidate ()
  "Copy the current Icomplete candidate to the kill ring."
  (interactive)
  (let ((candidate (car completion-all-sorted-completions)))
    (when candidate
      (kill-new (substring-no-properties candidate))
      (let ((copied-text candidate))
        (run-with-timer 0 nil (lambda () 
                                (message "Copied: %s" copied-text)))
        (abort-recursive-edit)))))

(global-set-key (kbd "C-c ,") 'find-file-at-point)
(define-key minibuffer-local-completion-map (kbd "C-c ,") 'my-icomplete-copy-candidate)

(defvar my/popper-last-buffer nil
  "The most recently shown or hidden popup buffer.
Used by `my/popper-toggle-current' to re-show the last popup.")

(defvar-local my/popper-popup nil
  "When non-nil, this buffer is managed as a popper popup.
Set by `my/shell-menu' when creating shell/term buffers.")

(defun my/popper-matching-buffers ()
  "Return live popup buffers tagged via `my/popper-popup', most-recent-first."
  (seq-filter (lambda (buf)
                (buffer-local-value 'my/popper-popup buf))
              (buffer-list)))

(defun my/popper-visible-window ()
  "Return a window currently displaying a popup buffer, or nil."
  (seq-find (lambda (win)
              (member (window-buffer win) (my/popper-matching-buffers)))
            (window-list)))

(defun my/popper-show (buffer)
  "Display BUFFER as a bottom popup and remember it as the last popup.
If a popup window is already visible, reuse it in place rather than
opening a second one.  Otherwise height is left to `display-buffer-alist'."
  (setq my/popper-last-buffer buffer)
  (let ((win (my/popper-visible-window)))
    (if win
        ;; Reuse the existing popup window: swap its dedicated buffer in place.
        (progn
          (set-window-dedicated-p win nil)
          (set-window-buffer win buffer)
          (set-window-dedicated-p win t)
          (select-window win))
      (when (setq win (display-buffer
                       buffer
                       '((display-buffer-reuse-window display-buffer-at-bottom)
                         (inhibit-same-window . t))))
        (set-window-dedicated-p win t)
        (select-window win))))
  (message "Popup: %s" (buffer-name buffer)))

(defun my/popper-hide (window)
  "Hide popup WINDOW, remembering its buffer as the last popup."
  (let ((buf (window-buffer window)))
    (setq my/popper-last-buffer buf)
    (set-window-dedicated-p window nil)
    (delete-window window)
    (message "Hid popup: %s" (buffer-name buf))))

(defun my/popper-toggle-current ()
  "Toggle the last popup buffer.
If a popup is visible, hide it.  Otherwise re-show the last popup
(`my/popper-last-buffer'), falling back to the most recent match."
  (interactive)
  (let ((win (my/popper-visible-window)))
    (if win
        (my/popper-hide win)
      (let ((buf (or (and (buffer-live-p my/popper-last-buffer)
                          my/popper-last-buffer)
                     (car (my/popper-matching-buffers)))))
        (if buf
            (my/popper-show buf)
          (message "No popup buffers available"))))))

(defun my/popper-cycle-popup ()
  "Show the next popup buffer in a stable, name-sorted order."
  (interactive)
  (let* ((buffers (sort (my/popper-matching-buffers)
                        (lambda (a b)
                          (string< (buffer-name a) (buffer-name b)))))
         (win (my/popper-visible-window)))
    (if (null buffers)
        (message "No popup buffers available")
      (let* ((current (and win (window-buffer win)))
             (pos (and current (seq-position buffers current)))
             (next (nth (mod (1+ (or pos -1)) (length buffers)) buffers)))
        (when win (delete-window win))
        (my/popper-show next)))))

;; Toggle the last/visible popup.
(define-key my-overrides-mode-map (kbd "C-x j") #'my/popper-toggle-current)

;; Cycle through popups in a stable order.
(define-key my-overrides-mode-map (kbd "C-M-<return>") #'my/popper-cycle-popup)

(defun my/shell-menu-new-eshell ()
  "Create a named eshell buffer tagged as a popup, uniquifying the name."
  (interactive)
  (let* ((name (generate-new-buffer-name
                (read-string "Eshell buffer name: " "*eshell*")))
         (buf (get-buffer-create name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'eshell-mode)
        (eshell-mode))
      (setq-local my/popper-popup t))
    (my/popper-show buf)))

(defun my/shell-menu-new-shell ()
  "Create a named comint shell buffer tagged as a popup, uniquifying the name."
  (interactive)
  (let* ((name (generate-new-buffer-name
                (read-string "Shell buffer name: " "*shell*")))
         (buf (shell name)))
    (with-current-buffer buf
      (setq-local my/popper-popup t))
    (my/popper-show buf)))

(defun my/shell-menu-new-ansi-term ()
  "Create a named ansi-term buffer tagged as a popup, uniquifying the name."
  (interactive)
  (let* ((base-name (read-string "Ansi-term buffer name: " "*ansi-term*"))
         (temp-name (replace-regexp-in-string
                     "\\`\\*\\|\\*\\'" ""
                     (generate-new-buffer-name "*ansi-term-temp*")))
         (shell-prog (or explicit-shell-file-name shell-file-name "/bin/bash"))
         (buf (ansi-term shell-prog temp-name)))
    (with-current-buffer buf
      (rename-buffer (generate-new-buffer-name base-name))
      (setq-local my/popper-popup t))
    (my/popper-show buf)))

(defun my/shell-menu--existing-children (_)
  "Return dynamic transient suffixes numbered 1-9 for each tagged popup buffer."
  (let ((bufs (my/popper-matching-buffers)))
    (if (null bufs)
        (list (transient-parse-suffix 'my/shell-menu '("-" "(no shells open)" ignore)))
      (cl-loop for buf in bufs
               for i from 1 to 9
               collect (let* ((name (buffer-name buf))
                              (sym (intern (format "my/shell-menu--switch-%d" i))))
                         (fset sym (lambda () (interactive)
                                      (my/popper-show (get-buffer name))))
                         (transient-parse-suffix
                          'my/shell-menu
                          `(,(number-to-string i) ,name ,sym)))))))

(require 'transient)
(transient-define-prefix my/shell-menu ()
  "Shell popup manager — switch by number or create a new shell."
  ["Shells"
   :class transient-column
   :setup-children my/shell-menu--existing-children]
  [["New"
    ("e" "eshell"     my/shell-menu-new-eshell)
    ("s" "shell"      my/shell-menu-new-shell)
    ("a" "ansi-term"  my/shell-menu-new-ansi-term)]])

(define-key my-overrides-mode-map (kbd "M-[") #'my/shell-menu)

(defun my/md-to-org-convert-buffer ()
  "Convert the current buffer from Markdown to Org-mode format."
  (interactive)
  (save-excursion
    ;; First, protect code blocks by replacing them with placeholders
    (let ((code-blocks '())
          (counter 0))
      ;; Collect and replace code blocks with placeholders
      (goto-char (point-min))
      (while (re-search-forward "^\\([ \t]*\\)```\\([^\n]*\\)\n\\(\\(?:.*\n\\)*?\\)\\1```" nil t)
        (let ((indent (match-string 1))
              (lang (match-string 2))
              (code (match-string 3)))
          (push (list counter indent lang code) code-blocks)
          (replace-match (format "<<<CODE-BLOCK-%d>>>" counter))
          (setq counter (1+ counter))))

      ;; Also protect inline code
      (let ((inline-codes '())
            (inline-counter 0))
        (goto-char (point-min))
        (while (re-search-forward "`\\([^`\n]+\\)`" nil t)
          (push (cons inline-counter (match-string 1)) inline-codes)
          (replace-match (format "<<<INLINE-CODE-%d>>>" inline-counter))
          (setq inline-counter (1+ inline-counter)))

        ;; Now do all the conversions safely

        ;; Lists: -, *, + -> - (before headers so the * headings made
        ;; below are not rewritten back into list items)
        (goto-char (point-min))
        (while (re-search-forward "^\\([ \t]*\\)[*+-] " nil t)
          (replace-match "\\1- "))

        ;; Headers: # -> *
        (goto-char (point-min))
        (while (re-search-forward "^\\(#+\\) " nil t)
          (replace-match (concat (make-string (length (match-string 1)) ?*) " ")))

        ;; Bold: **text** -> *text*
        (goto-char (point-min))
        (while (re-search-forward "\\*\\*\\(.+?\\)\\*\\*" nil t)
          (replace-match "*\\1*"))

        ;; Italics: _text_ or *text* (single) -> /text/
        ;; Only match _text_ to avoid conflicting with bold
        (goto-char (point-min))
        (while (re-search-forward "\\_<_\\([^_]+\\)_\\_>" nil t)
          (replace-match "/\\1/"))

        ;; Images: ![alt](url) -> [[url]] (must come before links)
        (goto-char (point-min))
        (while (re-search-forward "!\\[\\(?:[^]]*\\)\\](\\([^)]+\\))" nil t)
          (replace-match "[[\\1]]"))

        ;; Links: [text](url) -> [[url][text]]
        (goto-char (point-min))
        (while (re-search-forward "\\[\\([^]]+\\)\\](\\([^)]+\\))" nil t)
          (replace-match "[[\\2][\\1]]"))

        ;; Horizontal rules
        (goto-char (point-min))
        (while (re-search-forward "^[ \t]*\\(-\\{3,\\}\\|\\*\\{3,\\}\\|_\\{3,\\}\\)[ \t]*$" nil t)
          (replace-match "-----"))

        ;; Blockquotes: > text -> : text (simple version)
        (goto-char (point-min))
        (while (re-search-forward "^> \\(.*\\)$" nil t)
          (replace-match ": \\1"))

        ;; Fix encoding issues
        (goto-char (point-min))
        (while (re-search-forward "â€" nil t)
          (replace-match "—"))

        ;; Restore inline code as =code=
        (dolist (item inline-codes)
          (goto-char (point-min))
          (when (search-forward (format "<<<INLINE-CODE-%d>>>" (car item)) nil t)
            (replace-match (format "=%s=" (cdr item)) t t))))

      ;; Restore code blocks as #+begin_src ... #+end_src
      (dolist (item code-blocks)
        (let ((n (nth 0 item))
              (indent (nth 1 item))
              (lang (nth 2 item))
              (code (nth 3 item)))
          (goto-char (point-min))
          (when (search-forward (format "<<<CODE-BLOCK-%d>>>" n) nil t)
            (replace-match (format "%s#+begin_src %s\n%s%s#+end_src"
                                   indent lang code indent)
                           t t)))))))

(defun my/md-to-org-convert-file (input-file output-file)
  "Convert a Markdown file INPUT-FILE to an Org-mode file OUTPUT-FILE."
  (with-temp-buffer
    (insert-file-contents input-file)
    (my/md-to-org-convert-buffer)
    (write-file output-file)))

(defun my/convert-markdown-clipboard-to-org ()
  "Convert Markdown content from clipboard to Org format and insert it at point."
  (interactive)
  (let ((markdown-content (current-kill 0))
        (original-buffer (current-buffer)))
    (with-temp-buffer
      (insert markdown-content)
      (my/md-to-org-convert-buffer)
      (let ((org-content (buffer-string)))
        (with-current-buffer original-buffer
          (insert org-content))))))

(defun my/yank-md-to-org (orig-fun &optional arg)
  "Yank Markdown converted to Org when given a universal argument.
With a plain \\[universal-argument] prefix (e.g. \\[universal-argument] \\[yank]),
`my/convert-markdown-clipboard-to-org' converts the kill/clipboard text
from Markdown to Org before it is inserted at point.  Plain yanks and
numeric arguments pass straight through to the original `yank', and
`yank-pop' is unaffected."
  (interactive "*P")
  (if (consp arg)
      (let ((yank-undo-function nil))
        ;; Mirror `yank''s mark and undo bookkeeping so `M-y' rotates
        ;; the kill ring over the converted text as after a plain yank.
        (setq yank-window-start (window-start))
        (setq this-command t)
        (push-mark)
        (my/convert-markdown-clipboard-to-org)
        (if (eq this-command t)
            (setq this-command 'yank)))
    (funcall orig-fun arg)))

(advice-add 'yank :around #'my/yank-md-to-org)

(defun my/org-promote-all-headings (&optional arg)
  "Promote all headings in the current Org buffer along with their subheadings."
  (interactive "p")
  (org-map-entries
   (lambda () 
     (dotimes (_ arg) (org-promote)))))

(defvar my/popup-max 8
  "Maximum visible candidates in popup.")

(defvar my/popup-width 70
  "Maximum width of popup candidates in characters.")

(defface my/popup-face
  '((((background dark))
     :background "#1e1e2e" :foreground "#bac2de" :extend t)
    (t
     :background "#eff1f5" :foreground "#4c4f69" :extend t))
  "Face for popup completion candidates.")

(defface my/popup-current-face
  '((((background dark))
     :background "#45475a" :foreground "#cdd6f4" :extend t)
    (t
     :background "#ccd0da" :foreground "#4c4f69" :extend t))
  "Face for selected popup candidate.")

(defvar-local my/popup--ovs nil "List of popup overlays.")
(defvar-local my/popup--cands nil "Completion candidates.")
(defvar-local my/popup--idx 0 "Selected index.")
(defvar-local my/popup--beg nil "Start of completion prefix.")
(defvar-local my/popup--table nil "Completion table.")
(defvar-local my/popup--pred nil "Completion predicate.")
(defvar-local my/popup--plist nil "Capf extra properties.")
(defvar-local my/popup--scroll 0 "Scroll offset.")
(defvar-local my/popup--source "" "Name of the capf that provided candidates.")
(defvar-local my/popup--base-size 0
  "Number of leading chars of the prefix that completion must keep.")

(defvar my/popup-active-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-n") #'my/popup-next)
    (define-key map (kbd "C-p") #'my/popup-prev)
    (define-key map (kbd "RET") #'my/popup-insert)
    (define-key map (kbd "TAB") #'my/popup-insert)
    (define-key map (kbd "C-g") #'my/popup-abort)
    map)
  "Keymap for active popup.")

(define-minor-mode my/popup-active-mode
  "Transient minor mode active while popup is showing."
  :keymap my/popup-active-map)

(defun my/popup--get-candidates (prefix table pred)
  "Get sorted candidates matching PREFIX from TABLE with PRED.
Return a cons (CANDIDATES . BASE-SIZE), where BASE-SIZE is the
number of leading characters of PREFIX that completion must keep
\(e.g. the directory part when completing file names)."
  (let* ((md (completion-metadata prefix table pred))
         (all (completion-all-completions
               prefix table pred (length prefix) md))
         (base-size (or (cdr (last all)) 0))
         (sort-fn (or (completion-metadata-get
                       md 'display-sort-function)
                      #'identity)))
    (when (consp all)
      (setcdr (last all) nil)
      (setq all (cl-remove-if
                 (lambda (s)
                   (or (not (stringp s))
                       (zerop (string-width
                               (string-trim (substring-no-properties s))))))
                 all))
      (cons (funcall sort-fn all) base-size))))

(defun my/popup--ann-fn ()
  "Get annotation function from metadata or capf plist."
  (or (completion-metadata-get
       (completion-metadata
        (buffer-substring-no-properties my/popup--beg (point))
        my/popup--table my/popup--pred)
       'annotation-function)
      (plist-get my/popup--plist :annotation-function)))

(defun my/popup--render ()
  "Display popup by overlaying existing lines below point."
  (my/popup--hide)
  (when my/popup--cands
    (let* ((col (save-excursion
                  (goto-char my/popup--beg)
                  (current-column)))
           (n (length my/popup--cands))
           (_ (cond
               ((>= my/popup--idx
                    (+ my/popup--scroll my/popup-max))
                (setq my/popup--scroll
                      (1+ (- my/popup--idx my/popup-max))))
               ((< my/popup--idx my/popup--scroll)
                (setq my/popup--scroll my/popup--idx))))
           (end-idx (min n (+ my/popup--scroll my/popup-max)))
           (visible (seq-subseq my/popup--cands
                                my/popup--scroll end-idx))
           (ann-fn (my/popup--ann-fn))
           (widest (if visible
                       (apply #'max
                              (mapcar #'string-width visible))
                     10))
           (w my/popup-width)
           (popup-lines
            (cl-loop
             for c in visible
             for i from my/popup--scroll
             for sel = (= i my/popup--idx)
             for face = (if sel
                            'my/popup-current-face
                          'my/popup-face)
             for ann = (replace-regexp-in-string
                        "[\n\r]" ""
                        (if ann-fn (or (funcall ann-fn c) "") ""))
             for tag = (if (string= my/popup--source "") ""
                         (concat "(" my/popup--source ")"))
             for left = (concat " "
                                (substring-no-properties c)
                                " " ann)
             for left-trunc = (truncate-string-to-width
                               left (- w (1+ (length tag))) 0 ?\s)
             for raw = (concat left-trunc " " tag)
             for text = (truncate-string-to-width raw w 0 ?\s)
             collect (propertize text 'face face)))
           (counter-line
            (propertize
             (truncate-string-to-width
              (format " [%d/%d %s]" (1+ my/popup--idx) n my/popup--source)
              w 0 ?\s)
             'face 'my/popup-face))
           (all-lines (if counter-line
                          (append popup-lines
                                  (list counter-line))
                        popup-lines)))
      (save-excursion
        (let ((past-end nil)
              (extra-lines nil))
          (dolist (pline all-lines)
            (if (and (not past-end)
                     (zerop (forward-line 1)))
                (let* ((bol (line-beginning-position))
                       (eol (line-end-position))
                       (end (min (1+ eol) (point-max)))
                       (orig (buffer-substring
                              bol eol))
                       (prefix
                        (truncate-string-to-width
                         orig col 0 ?\s))
                       (ov (make-overlay bol end)))
                  (overlay-put ov 'display
                               (concat prefix pline
                                       (if (< eol (point-max)) "\n" "")))
                  (overlay-put ov 'priority 1000)
                  (push ov my/popup--ovs))
              (setq past-end t)
              (push pline extra-lines)))
          (when extra-lines
            (let* ((pad (make-string col ?\s))
                   (str (mapconcat
                         (lambda (l) (concat pad l))
                         (nreverse extra-lines) "\n"))
                   (ov (make-overlay (point-max)
                                     (point-max))))
              (overlay-put ov 'after-string
                           (concat "\n" str))
              (overlay-put ov 'priority 1000)
              (push ov my/popup--ovs)))))
      (my/popup-active-mode 1))))

(defun my/popup--hide ()
  "Remove all popup overlays."
  (dolist (ov my/popup--ovs)
    (when (overlayp ov) (delete-overlay ov)))
  (setq my/popup--ovs nil))

(defun my/popup-next ()
  "Select next candidate."
  (interactive)
  (when my/popup--cands
    (setq my/popup--idx
          (mod (1+ my/popup--idx)
               (length my/popup--cands)))
    (my/popup--render)))

(defun my/popup-prev ()
  "Select previous candidate."
  (interactive)
  (when my/popup--cands
    (setq my/popup--idx
          (mod (1- my/popup--idx)
               (length my/popup--cands)))
    (my/popup--render)))

(defun my/popup-insert ()
  "Insert selected candidate, run exit-function, and close."
  (interactive)
  (when (and my/popup--cands my/popup--beg)
    (let ((chosen (nth my/popup--idx my/popup--cands))
          (exit-fn (plist-get my/popup--plist :exit-function)))
      (when chosen
        (delete-region (+ my/popup--beg (or my/popup--base-size 0))
                       (point))
        (insert chosen)
        (when exit-fn
          (funcall exit-fn chosen 'finished)))))
  (my/popup-abort))

(defun my/popup-abort ()
  "Dismiss the popup."
  (interactive)
  (my/popup--hide)
  (my/popup-active-mode -1)
  (setq my/popup--cands nil
        my/popup--idx 0
        my/popup--beg nil
        my/popup--table nil
        my/popup--pred nil
        my/popup--plist nil
        my/popup--ovs nil
        my/popup--scroll 0
        my/popup--source ""
        my/popup--base-size 0))

(defun my/popup--start (beg cands table pred plist &optional base-size)
  "Start popup with BEG, CANDS, TABLE, PRED, and PLIST.
BASE-SIZE is the number of leading chars of the prefix to keep."
  (setq my/popup--beg beg
        my/popup--base-size (or base-size 0)
        my/popup--cands cands
        my/popup--table table
        my/popup--pred pred
        my/popup--plist plist
        my/popup--idx 0
        my/popup--scroll 0)
  (if (= (length cands) 1)
      (progn
        (delete-region (+ beg (or base-size 0)) (point))
        (insert (car cands))
        (let ((exit-fn (plist-get plist :exit-function)))
          (when exit-fn
            (funcall exit-fn (car cands) 'finished))))
    (my/popup--render)))

(defun my/popup-completion-in-region (beg end table &optional pred)
  "Show popup for region BEG..END using TABLE and PRED.
Picks up extra capf properties via `completion-extra-properties'."
  (my/popup-abort)
  (let* ((prefix (buffer-substring-no-properties beg end))
         (plist (bound-and-true-p completion-extra-properties))
         (res (my/popup--get-candidates prefix table pred)))
    (when res
      (setq my/popup--source "completion")
      (my/popup--start beg (car res) table pred plist (cdr res)))))

(defun my/popup--refresh ()
  "Re-query candidates after prefix changed."
  (when (and my/popup--beg my/popup--table
             (>= (point) my/popup--beg))
    (let* ((prefix (buffer-substring-no-properties
                    my/popup--beg (point)))
           (res (my/popup--get-candidates
                 prefix my/popup--table my/popup--pred)))
      (if res
          (let ((cands (car res)))
            (setq my/popup--cands cands
                  my/popup--base-size (cdr res)
                  my/popup--idx
                  (min my/popup--idx (1- (length cands)))
                  my/popup--scroll
                  (min my/popup--scroll
                       (max 0 (- (length cands)
                                 my/popup-max))))
            (my/popup--render))
        (my/popup-abort)))))

(defun my/popup--post-command ()
  "Handle live filtering and popup dismissal."
  (when my/popup-active-mode
    (cond
     ((memq this-command
            '(my/popup-next my/popup-prev
                            my/popup-insert my/popup-abort
                            my/popup-complete completion-at-point))
      nil)
     ((and my/popup--beg (>= (point) my/popup--beg)
           (or (eq this-command 'self-insert-command)
               (get this-command 'delete-selection)
               (memq this-command
                     '(delete-backward-char
                       backward-delete-char-untabify
                       c-electric-backspace
                       org-self-insert-command))))
      (my/popup--refresh))
     (t (my/popup-abort)))))

(add-hook 'post-command-hook #'my/popup--post-command)

(defun my/popup--capf-name (fn)
  "Return a short display name for capf function FN."
  (let ((name (symbol-name fn)))
    (cond
     ((string-match-p "dabbrev" name) "dabbrev")
     ((string-match-p "eglot" name) "eglot")
     ((string-match-p "elisp" name) "elisp")
     ((string-match-p "eshell" name) "eshell")
     ((string-match-p "shell" name) "shell")
     ((string-match-p "ispell" name) "ispell")
     ((string-match-p "tag" name) "tags")
     ((string-match-p "file" name) "file")
     (t (replace-regexp-in-string
         "\\(?:-capf\\|-completion-at-point\\)" "" name)))))

(defun my/popup-complete ()
  "Trigger popup completion at point by querying capf directly."
  (interactive)
  (my/popup-abort)
  (let ((data nil)
        (source ""))
    (cl-loop for fn in completion-at-point-functions
             when (and (functionp fn)
                       (setq data (funcall fn)))
             do (progn
                  (setq source (my/popup--capf-name fn))
                  (cl-return)))
    (if (and data (>= (length data) 3))
        (let* ((beg (nth 0 data))
               (end (nth 1 data))
               (table (nth 2 data))
               (plist (nthcdr 3 data))
               (pred (plist-get plist :predicate))
               (prefix (buffer-substring-no-properties beg end))
               (res (my/popup--get-candidates
                     prefix table pred)))
          (if res
              (progn
                (setq my/popup--source source)
                (my/popup--start beg (car res) table pred plist (cdr res)))
            (message "No completions for '%s'" prefix)))
      (message "No completion backend at point"))))

(defun my/dabbrev-capf ()
  "Completion-at-point function using dabbrev as a fallback."
  (let ((bounds (bounds-of-thing-at-point 'symbol)))
    (when bounds
      (let* ((beg (car bounds))
             (end (cdr bounds))
             (prefix (buffer-substring-no-properties beg end))
             (inhibit-message t)
             (message-log-max nil))
        (ignore-errors
          (dabbrev--reset-global-variables)
          (let ((completions (dabbrev--find-all-expansions prefix nil)))
            (when completions
              (list beg end completions
                    :exclusive 'no
                    :annotation-function
                    (lambda (_) " (dabbrev)")))))))))

(add-hook 'completion-at-point-functions #'my/dabbrev-capf 100)

(setq tab-always-indent 'complete)
(setq completion-in-region-function #'my/popup-completion-in-region)
;; C-c TAB / C-c <tab> left unbound so Org's org-table-toggle-column-width works
(define-key my-overrides-mode-map (kbd "C-M-i") #'my/popup-complete)

(defun my/eshell-history-capf ()
  "Completion-at-point function for eshell history."
  (let* ((beg (save-excursion
                (eshell-bol)
                (point)))
         (end (point))
         (prefix (buffer-substring-no-properties beg end))
         (candidates (delete-dups
                      (ring-elements eshell-history-ring))))
    (list beg end candidates
          :exclusive 'no
          :annotation-function
          (lambda (_) " (history)"))))

(defun my/setup-eshell-history-completion ()
  "Setup eshell history completion."
  (add-hook 'completion-at-point-functions #'my/eshell-history-capf nil t))

(add-hook 'eshell-mode-hook #'my/setup-eshell-history-completion)

(defun my/shell-history-capf ()
  "Completion-at-point function for shell history completion."
  (let* ((beg (comint-line-beginning-position))
         (end (point))
         (prefix (buffer-substring-no-properties beg end))
         (history (ring-elements comint-input-ring))
         (matching-history
          (cl-remove-if-not
           (lambda (cmd)
             (string-prefix-p prefix cmd))
           history)))
    (list beg end matching-history
          :exclusive 'no
          :annotation-function
          (lambda (_) " (history)"))))

(defun my/setup-shell-history-completion ()
  "Setup shell history completion."
  (add-hook 'completion-at-point-functions #'my/shell-history-capf nil t))

(add-hook 'shell-mode-hook #'my/setup-shell-history-completion)

(with-eval-after-load 'shell
  (add-to-list 'completion-category-overrides
               '(shell-history (styles basic substring initials))))

(defvar my/etags-excluded-dirs
  '(".cache" ".gnupg" ".local" ".mozilla" ".thunderbird" ".wine" "Games"
    "cache" "chromium" "elpa" "nas" "syncthing" "Image-Line" ".cargo"
    ".git" ".svn" ".themes" "themes" "objs" "ArtRage")
  "Directory basenames to prune (not descend into) when generating a TAGS file.")

(defvar my/etags-excluded-paths '("/home/jdyer/examples/CPPrograms/nil")
  "Absolute directory paths to prune when generating a TAGS file.")

(defconst my/etags-extension-regexp
  (concat
   "\\(?:"
   "\\.ad[absm]$\\|\\.[CFHMSacfhlmpsty]$\\|\\.def$\\|\\.in[cs]$\\|\\.s[as]$\\|\\.src$"
   "\\|\\.cc$\\|\\.hh$\\|\\.[chy]\\+\\+$\\|\\.[ch]pp$\\|\\.[ch]xx$\\|\\.pdb$\\|\\.[ch]s$"
   "\\|\\.[Cc][Oo][Bb]$\\|\\.[eh]rl$\\|\\.f90$\\|\\.for$\\|\\.java$\\|\\.[cem]l$"
   "\\|\\.clisp$\\|\\.lisp$\\|\\.[Ll][Ss][Pp]$\\|\\.pas$\\|\\.[Pp][LlMm]$\\|\\.psw$"
   "\\|\\.lm$\\|\\.pc$\\|\\.prolog$\\|\\.oak$\\|\\.p[sy]$\\|\\.sch$\\|\\.scheme$"
   "\\|\\.[Ss][Cc][Mm]$\\|\\.[Ss][Mm]$\\|\\.bib$\\|\\.cl[os]$\\|\\.ltx$\\|\\.sty$"
   "\\|\\.TeX$\\|\\.tex$\\|\\.texi$\\|\\.texinfo$\\|\\.txi$\\|\\.x[bp]m$\\|\\.yy$"
   "\\|\\.[Ss][Qq][Ll]$\\|^[Mm]akefile"
   "\\)")
  "File name regexp for files `etags' should parse.
Mirrors the extension case statement of the original
=my-generate-etags.sh= bash script.")

(defun my/etags-include-dir-p (dir)
  "Return non-nil if the subdirectory DIR should be descended into.
Prunes `my/etags-excluded-dirs' basenames and `my/etags-excluded-paths'."
  (not (or (member (file-name-nondirectory (directory-file-name dir))
                   my/etags-excluded-dirs)
           (member (expand-file-name dir) my/etags-excluded-paths))))

(defun my/etags-shebang-p (file)
  "Return non-nil if the first line of FILE is a `#!' interpreter line."
  (when (and (file-regular-p file) (file-readable-p file))
    (with-temp-buffer
      (ignore-errors (insert-file-contents file nil 0 256))
      (goto-char (point-min))
      (looking-at-p "#!"))))

(defun my/generate-etags (&optional root)
  "Generate a TAGS file for source files found under ROOT.
ROOT defaults to `default-directory'.  Files are collected by
`my/etags-extension-regexp' or by a `#!' interpreter line, directories
are pruned by `my/etags-include-dir-p', and the resulting file list is
handed to a single `etags' process reading file names from stdin.  With
a prefix argument, prompt for the root directory."
  (interactive (list (if current-prefix-arg
                         (read-directory-name "Root directory: ")
                       default-directory)))
  (setq root (expand-file-name (or root default-directory)))
  (unless (executable-find "etags")
    (user-error "The etags program is not available on this system"))
  (message "Collecting source files under %s..." root)
  (let* ((tags-file (expand-file-name "TAGS" root))
         (candidates (directory-files-recursively root ".*" nil
                                                  #'my/etags-include-dir-p))
         (source-files
          (delq nil
                (mapcar
                 (lambda (file)
                   (cond
                    ((file-equal-p file tags-file) nil)
                    ((string-match-p my/etags-extension-regexp
                                     (file-name-nondirectory file))
                     file)
                    ((my/etags-shebang-p file) file)))
                 candidates))))
    (if (not source-files)
        (message "No source files found under %s" root)
      (message "Found %d source files, running etags..." (length source-files))
      (let ((start-time (current-time))
            (default-directory root))
        (with-temp-buffer
          (dolist (file source-files)
            (insert (file-relative-name file root) "\n"))
          (call-process-region (point-min) (point-max) "etags" nil
                               "*etags*" nil "-o" tags-file "-"))
        (if (file-exists-p tags-file)
            (message "TAGS generated for %d files in %.1f seconds: %s"
                     (length source-files)
                     (time-to-seconds (time-since start-time))
                     tags-file)
          (message "etags failed to create %s, see the *etags* buffer"
                   tags-file))))))

(defun my/etags-load ()
  "Load TAGS file from the first it can find up the directory stack."
  (interactive)
  (let ((my-tags-file (locate-dominating-file default-directory "TAGS")))
    (when my-tags-file
      (message "Loading tags file: %s" my-tags-file)
      (visit-tags-table my-tags-file))))

(defun my/etags-update ()
  "Regenerate the TAGS file for the current directory tree.
Replaces the old my-generate-etags.sh bash script with a pure elisp
implementation, compatible with both Windows and Linux."
  (interactive)
  (my/generate-etags))

(global-set-key (kbd "C-x p l") 'my/etags-load)
(global-set-key (kbd "C-x p u") 'my/etags-update)

(defun my/dired-async-shell-command-nohup (orig-fun command &optional arg file-list)
  "Wrap COMMAND with `nohup' so the process survives Emacs exit.
Redirect stdout and stderr to /dev/null so `nohup' does not create a
nohup.out file in the current directory."
  (funcall orig-fun (concat "nohup " command " >/dev/null 2>&1") arg file-list))

(with-eval-after-load 'dired
  (advice-add 'dired-do-async-shell-command :around #'my/dired-async-shell-command-nohup)
  (define-key dired-mode-map (kbd "W") 'dired-do-async-shell-command)
  (setq dired-guess-shell-alist-user
        '(("\\.\\(jpg\\|jpeg\\|png\\|gif\\|bmp\\)$" "gthumb")
          ("\\.\\(mp4\\|mkv\\|avi\\|mov\\|wmv\\|flv\\|mpg\\)$" "mpv")
          ("\\.\\(mp3\\|wav\\|ogg\\|\\)$" "mpv")
          ("\\.\\(kra\\)$" "krita")
          ("\\.\\(xcf\\)$" "gimp")
          ("\\.\\(odt\\|ods\\|doc\\|docx\\)$" "libreoffice")
          ("\\.\\(html\\|htm\\)$" "firefox")
          ("\\.\\(pdf\\|epub\\)$" "xournalpp"))))

(defvar my/async-transfer-rsync-jobs nil
  "Live rsync processes tracked for the async-transfer header-line.")

(defvar my/async-transfer-rsync-progress nil
  "Most recent parsed rsync progress fragment (e.g. \"[87% 12.3MB/s]\").")

(defvar my/async-transfer-timer nil
  "Repeating timer that refreshes the async-transfer header-line.")

(defun my/async-transfer-count ()
  "Return plist (:rsync N :dired-async M) of active transfer jobs."
  (setq my/async-transfer-rsync-jobs
        (seq-filter #'process-live-p my/async-transfer-rsync-jobs))
  (list :rsync (length my/async-transfer-rsync-jobs)
        :dired-async (if (fboundp 'dired-async-processes)
                         (length (dired-async-processes)) 0)))

(defun my/async-transfer-header-update ()
  "Refresh a global header-line describing active rsync/dired-async jobs."
  (let* ((c (my/async-transfer-count))
         (r (plist-get c :rsync))
         (d (plist-get c :dired-async))
         (total (+ r d))
         (face (if (facep 'dired-async-mode-message)
                   'dired-async-mode-message 'mode-line-highlight)))
    (setq-default header-line-format
                  (when (> total 0)
                    (propertize
                     (concat
                      " ⟳"
                      (when (> r 0)
                        (format " %d rsync%s" r
                                (if my/async-transfer-rsync-progress
                                    ;; Mode-line specs treat %X as a construct; escape % → %%.
                                    (concat " "
                                            (replace-regexp-in-string
                                             "%" "%%"
                                             my/async-transfer-rsync-progress))
                                  "")))
                      (when (and (> r 0) (> d 0)) " +")
                      (when (> d 0) (format " %d dired-async" d))
                      " running ")
                     'face face)))
    (force-mode-line-update t)
    (when (and my/async-transfer-timer (zerop total))
      (cancel-timer my/async-transfer-timer)
      (setq my/async-transfer-timer nil))))

(defun my/async-transfer-header-start (&rest _)
  "Start the 0.5 s refresh timer if not already running."
  (unless my/async-transfer-timer
    (setq my/async-transfer-timer
          (run-at-time 0 0.5 #'my/async-transfer-header-update))))

(with-eval-after-load 'dired-async
  (advice-add 'dired-async--modeline-mode :after
              (lambda (&rest _)
                (if (bound-and-true-p dired-async--modeline-mode)
                    (my/async-transfer-header-start)
                  (my/async-transfer-header-update))))
  (setq dired-async-message-function
        (lambda (text face &rest args)
          (message "%s" (propertize (apply #'format text args) 'face face)))))

(defun my/dired-rsync--tramp-translate (path)
  "Translate a local or /ssh: TRAMP PATH into an rsync-compatible form.
On Windows with cwrsync, convert drive-letter paths (c:/...) to
Cygwin-style (/cygdrive/c/...) so rsync can resolve them."
  (cond
   ((and (fboundp 'tramp-tramp-file-p)
         (tramp-tramp-file-p path)
         (string-match "\\`/ssh[^:]*:\\([^:]+\\):\\(.*\\)\\'" path))
    (format "%s:%s" (match-string 1 path) (match-string 2 path)))
   ((and (eq system-type 'windows-nt)
         (string-match "\\`\\([a-zA-Z]\\):[/\\]" path))
    (concat "/cygdrive/" (downcase (match-string 1 path)) "/"
            (replace-regexp-in-string "\\\\" "/" (substring path (match-end 0)))))
   (t (expand-file-name path))))

(defun my/dired-rsync--filter (proc chunk)
  "Append CHUNK to PROC's buffer and capture the latest progress line.
rsync --info=progress2 emits lines like \"   32.77M   6%   98.52MB/s  0:00:04\"
separated by CRs, so a single CHUNK can contain several updates — we keep the
last match. The character class covers both upper and lower case unit prefixes
(rsync uses lower case =k= for small speeds, upper case =M=/=G= for larger)."
  (when (buffer-live-p (process-buffer proc))
    (with-current-buffer (process-buffer proc)
      (goto-char (point-max))
      (insert chunk)))
  (let ((pos 0) (last nil))
    (while (string-match
            "\\([0-9]+\\)%[ \t]+\\([0-9.]+[kKMmGgTt]?B/s\\)"
            chunk pos)
      (setq last (cons (match-string 1 chunk) (match-string 2 chunk))
            pos  (match-end 0)))
    (when last
      (setq my/async-transfer-rsync-progress
            (format "[%s%% %s]" (car last) (cdr last))))))

(defun my/dired-rsync--remove-empty-dirs (dir)
  "Delete empty directories under DIR, bottom-up."
  (when (file-directory-p dir)
    (dolist (entry (directory-files dir t nil t))
      (let ((fname (file-name-nondirectory entry)))
        (unless (or (string= fname ".") (string= fname ".."))
          (my/dired-rsync--remove-empty-dirs entry))))
    (when (directory-empty-p dir)
      (delete-directory dir))))

(defun my/dired-rsync--prune-empty-parents (src relbase)
  "Delete empty ancestor directories of SRC up to (excluding) RELBASE."
  (let ((top (directory-file-name (expand-file-name relbase)))
        (dir (directory-file-name
              (file-name-directory
               (directory-file-name (expand-file-name src))))))
    (while (and (not (string= dir top))
                (string-prefix-p (file-name-as-directory top)
                                 (file-name-as-directory dir))
                (file-directory-p dir)
                (ignore-errors (directory-empty-p dir)))
      (delete-directory dir)
      (setq dir (directory-file-name (file-name-directory dir))))))

(defun my/dired-rsync--sentinel (proc _event)
  "Sentinel: notify on completion, refresh dired buffers, and clean up dirs.
When the rsync transfer used `--remove-source-files`, any
directories that held the now-deleted files remain as empty
shells.  This sentinel removes them bottom-up so the rename
behaves like a true mv(1)."
  (when (memq (process-status proc) '(exit signal))
    (let ((status (process-exit-status proc))
          (label (process-get proc 'rsync-label))
          (dest (process-get proc 'rsync-dest))
          (src-list (process-get proc 'rsync-src-list))
          (delete-after (process-get proc 'rsync-delete-after))
          (is-robocopy (process-get proc 'rsync-robocopy)))
      (setq my/async-transfer-rsync-progress nil)
      (my/async-transfer-header-update)
      (if (or (zerop status)
              (and is-robocopy (<= status 7)))
          (progn
            (message "rsync %s: done" label)
            (when delete-after
              (dolist (src src-list)
                (my/dired-rsync--remove-empty-dirs src))
              (let ((rb (process-get proc 'rsync-relbase)))
                (when rb
                  (dolist (src src-list)
                    (my/dired-rsync--prune-empty-parents src rb)))))
            (when dest
              (find-file-other-window dest)))
        (message "rsync %s: FAILED (%d) — see %s"
                 label status (buffer-name (process-buffer proc))))
      (dolist (b (buffer-list))
        (when (and (buffer-live-p b)
                   (with-current-buffer b (derived-mode-p 'dired-mode)))
          (with-current-buffer b (ignore-errors (revert-buffer nil t))))))))

(defun my/dired-rsync-start (src-list dest &optional delete-after relbase)
  "Asynchronously copy SRC-LIST (list of paths) into DEST.
Uses rsync on Linux, robocopy on Windows.
When DELETE-AFTER is non-nil, delete sources after a successful transfer.
When RELBASE is a directory containing SRC-LIST, recreate each source
under DEST relative to it, so a collapsed dired entry like RELBASE/a/b
lands as DEST/a/b instead of DEST/b."
  (cond
   ((eq system-type 'windows-nt)
    (unless (executable-find "robocopy")
      (user-error "robocopy executable not found on PATH"))
    (let* ((label (format "→ %s" (abbreviate-file-name dest)))
           (dest-dir (file-name-as-directory (expand-file-name dest)))
           (common-args '("/COPY:DAT" "/R:0" "/W:0" "/NP" "/NJH" "/NJS"
                          "/NDL" "/NFL" "/BYTES")))
      (dolist (src src-list)
        (let* ((rel (if (and relbase (file-directory-p relbase))
                        (file-relative-name
                         (expand-file-name src)
                         (file-name-as-directory (expand-file-name relbase)))
                      (file-name-nondirectory (directory-file-name src))))
               ;; A source outside RELBASE falls back to basename.
               (rel (if (or (string-prefix-p "../" rel)
                            (file-name-absolute-p rel))
                        (file-name-nondirectory (directory-file-name src))
                      rel))
               (target (expand-file-name rel dest-dir))
               (_ (make-directory (file-name-directory target) t))
               (args
                (if (file-directory-p src)
                    (append (list (directory-file-name src) target "/E")
                            common-args
                            (when delete-after '("/MOVE"))
                            '("/MT:8"))
                  (append (list (file-name-directory src)
                                (file-name-directory target)
                                (file-name-nondirectory src))
                          common-args
                          (when delete-after '("/MOV")))))
               (buf (generate-new-buffer
                     (format "*robocopy %s*" rel)))
               (proc (apply #'start-process "robocopy" buf "robocopy" args)))
          (process-put proc 'rsync-label label)
          (process-put proc 'rsync-dest dest)
          (process-put proc 'rsync-src-list (list src))
          (process-put proc 'rsync-delete-after delete-after)
          (process-put proc 'rsync-relbase relbase)
          (process-put proc 'rsync-robocopy t)
          (set-process-filter proc #'my/dired-rsync--filter)
          (set-process-sentinel proc #'my/dired-rsync--sentinel)
          (push proc my/async-transfer-rsync-jobs)))
      (my/async-transfer-header-start)
      (message "robocopy %s: started (%d item%s)" label
               (length src-list) (if (= 1 (length src-list)) "" "s"))
      (car my/async-transfer-rsync-jobs)))
   (t
    (unless (executable-find "rsync")
      (user-error "rsync executable not found on PATH"))
    (let* ((label (format "→ %s" (abbreviate-file-name dest)))
           (buf (generate-new-buffer (format "*rsync %s*" label)))
           (rdest (my/dired-rsync--tramp-translate dest))
           ;; Anchor sources at RELBASE so collapsed dired entries keep
           ;; their relative structure under DEST (rsync --relative with
           ;; a BASE/./rel anchor). A plain child has rel = basename,
           ;; so non-collapsed behavior is unchanged. Note the anchor
           ;; must be assembled after translation: expand-file-name
           ;; would normalize the /./ away.
           (relbase (when (and relbase (file-directory-p relbase))
                      (file-name-as-directory (expand-file-name relbase))))
           (trelbase (when relbase
                       (my/dired-rsync--tramp-translate relbase)))
           (srcs (if relbase
                     (mapcar (lambda (s)
                               (concat trelbase "/./"
                                       (file-relative-name
                                        (expand-file-name s) relbase)))
                             src-list)
                   (mapcar #'my/dired-rsync--tramp-translate src-list)))
           ;; -a includes owner/group preservation, but chown/chgrp
           ;; fail on NAS/NFS targets with foreign uid/gid mapping
           ;; (rsync: chgrp "..." failed: Operation not permitted).
           (args (append '("-ah" "--info=progress2" "--no-o" "--no-g")
                         (when relbase '("--relative"))
                         (when delete-after '("--remove-source-files"))
                         srcs
                         (list rdest)))
           (proc (apply #'start-process "rsync" buf "rsync" args)))
      (process-put proc 'rsync-label label)
      (process-put proc 'rsync-dest dest)
      (process-put proc 'rsync-src-list src-list)
      (process-put proc 'rsync-delete-after delete-after)
      (process-put proc 'rsync-relbase relbase)
      (set-process-filter proc #'my/dired-rsync--filter)
      (set-process-sentinel proc #'my/dired-rsync--sentinel)
      (push proc my/async-transfer-rsync-jobs)
      (my/async-transfer-header-start)
      (message "rsync %s: started (%d item%s)" label
               (length src-list) (if (= 1 (length src-list)) "" "s"))
      proc))))

(defun my/dired-rsync-do-copy (&optional arg)
  "Replacement for `dired-do-copy' using rsync asynchronously.
With prefix ARG, delete sources after a successful transfer (a move).
Collapsed dired entries keep their displayed structure: copying
BASE/a/b into DEST creates DEST/a/b, not DEST/b."
  (interactive "P")
  (let* ((files (dired-get-marked-files))
         (default-dest (and (fboundp 'dired-dwim-target-directory)
                            (dired-dwim-target-directory)))
         (dest (read-directory-name
                (format "rsync %d file%s → "
                        (length files) (if (= 1 (length files)) "" "s"))
                default-dest))
         ;; Anchor at the dired directory so relative structure is
         ;; recreated under DEST; void when a source escapes it.
         (base (file-name-as-directory (expand-file-name default-directory)))
         (relbase (unless (catch 'outside
                            (dolist (f files nil)
                              (when (string-prefix-p
                                     "../" (file-relative-name
                                             (expand-file-name f) base))
                                (throw 'outside t))))
                    base)))
    (my/dired-rsync-start files dest arg relbase)))

(defun my/dired-rsync-do-rename ()
  "Replacement for `dired-do-rename' using rsync + --remove-source-files.
Empty source directories are cleaned up afterwards so this
behaves like a true mv(1)."
  (interactive)
  (my/dired-rsync-do-copy t))

;; Optional: rebind C / R in dired to the rsync variants.
(with-eval-after-load 'dired
  (define-key dired-mode-map (kbd "C") #'my/dired-rsync-do-copy)
  (define-key dired-mode-map (kbd "R") #'my/dired-rsync-do-rename))

(defun my/rsync (dest)
  "Rsync copy."
  (interactive
   (list
    (expand-file-name (read-file-name "rsync to:"
                                      (dired-dwim-target-directory)))))
  (let ((files (dired-get-marked-files nil current-prefix-arg))
        (command "rsync -arvz --progress --no-g "))
    (dolist (file files)
      (setq command (concat command (shell-quote-argument file) " ")))
    (setq command (concat command (shell-quote-argument dest)))
    (async-shell-command command "*rsync*")
    (dired-unmark-all-marks)
    (other-window 1)
    (sleep-for 1)
    (dired-revert)
    (revert-buffer nil t nil)))

(require 'dabbrev)

(defun simple-autosuggest--get-completion (input &optional bounds)
  "Core function handling suggestion logic for INPUT with optional BOUNDS."
  (let* ((bounds (or bounds
                     (cond ((derived-mode-p 'comint-mode)
                            (when-let ((proc-mark (process-mark (get-buffer-process (current-buffer)))))
                              (and (>= (point) proc-mark) (cons proc-mark (line-end-position)))))
                           ((derived-mode-p 'eshell-mode)
                            (when (>= (point) eshell-last-output-end)
                              (cons (save-excursion (eshell-bol) (point)) (point-max))))
                           (t (bounds-of-thing-at-point 'symbol)))))
         (input (or input (and bounds (buffer-substring-no-properties (car bounds) (cdr bounds)))))
         (min-length (cond ((derived-mode-p 'comint-mode) 0)
                           ((derived-mode-p 'eshell-mode) 0)
                           (t 2)))
         (suggestion (and input (>= (length input) min-length)
                          (memq last-command '(org-self-insert-command self-insert-command yank))
                          (cond ((derived-mode-p 'comint-mode)
                                 (when-let ((ring comint-input-ring))
                                   (seq-find (lambda (h) (string-prefix-p input h t))
                                             (ring-elements ring))))
                                ((derived-mode-p 'eshell-mode)
                                 (when-let ((ring eshell-history-ring))
                                   (seq-find (lambda (h) (string-prefix-p input h t))
                                             (ring-elements ring))))
                                (t (let ((dabbrev-case-fold-search t)
                                         (dabbrev-case-replace nil)
                                         (inhibit-message t)
                                         (message-log-max nil))
                                     (ignore-errors
                                       (dabbrev--reset-global-variables)
                                       (dabbrev--find-expansion input 0 t))))))))
    (when (and suggestion (not (string= input suggestion)))
      (let ((suffix (substring suggestion (length input))))
        (put-text-property 0 1 'cursor 0 suffix)
        (overlay-put simple-autosuggest--overlay 'after-string
                     (propertize suffix 'face '(:inherit shadow)))
        (move-overlay simple-autosuggest--overlay (point) (point))
        suggestion))))

(defun simple-autosuggest-end-of-line (arg)
  "Move to end of line, accepting suggestion first if available.
Works with both standard `move-end-of-line` and `org-end-of-line`."
  (interactive "^p")
  (if-let ((overlay simple-autosuggest--overlay)
           (suggestion (overlay-get overlay 'after-string)))
      (progn
        (insert (substring-no-properties suggestion))
        (overlay-put overlay 'after-string nil))
    ;; Detect whether we're in org-mode and use the appropriate function
    (if (and (eq major-mode 'org-mode)
             (fboundp 'org-end-of-line))
        (org-end-of-line arg)
      (move-end-of-line arg))))

(defun simple-autosuggest-update ()
  "Update the auto-suggestion overlay."
  (when simple-autosuggest--overlay
    (unless (simple-autosuggest--get-completion nil nil)
      (overlay-put simple-autosuggest--overlay 'after-string nil))))

(define-minor-mode simple-autosuggest-mode
  "Minor mode for showing auto-suggestions from history or dabbrev completion."
  :lighter " SAM"
  :keymap (let ((map (make-sparse-keymap)))
            ;; Use a unified function for both cases
            (define-key map [remap move-end-of-line] #'simple-autosuggest-end-of-line)
            (when (fboundp 'org-end-of-line)
              ;; If org-mode is loaded, also remap org-end-of-line
              (define-key map [remap org-end-of-line] #'simple-autosuggest-end-of-line))
            ;; Explicitly bind C-e which is commonly used
            (define-key map (kbd "C-e") #'simple-autosuggest-end-of-line)
            map)
  (if simple-autosuggest-mode
      (progn
        (setq-local simple-autosuggest--overlay (make-overlay (point) (point) nil t t))
        (add-hook 'post-command-hook #'simple-autosuggest-update nil t))
    (remove-hook 'post-command-hook #'simple-autosuggest-update t)
    (when simple-autosuggest--overlay
      (delete-overlay simple-autosuggest--overlay)
      (setq simple-autosuggest--overlay nil))))

(provide 'simple-autosuggest)

(defgroup simple-autosuggest nil
  "Inline auto-suggestions from history or dabbrev."
  :group 'convenience)

(defcustom simple-autosuggest-allowed-modes '(eshell-mode)
  "Modes that always get `simple-autosuggest-mode'.
Auto-suggestions stay on in these modes even when `C-c S' has
switched them off everywhere else.  Add e.g. `comint-mode' to also
cover shell-like buffers.  The minor mode itself can still be
toggled manually anywhere."
  :type '(repeat symbol)
  :group 'simple-autosuggest)

(defvar my/autosuggest-other-buffers nil
  "Non-nil means `simple-autosuggest-mode' runs outside eshell too.
Toggled by `my/toggle-autosuggest' (bound to \\[my/toggle-autosuggest]).")

(defun simple-autosuggest--always-p ()
  "Return non-nil if the current buffer always uses auto-suggestions."
  (and (not (minibufferp))
       (apply #'derived-mode-p simple-autosuggest-allowed-modes)))

(defun simple-autosuggest--allowed-p ()
  "Return non-nil if the current buffer may use auto-suggestions."
  (and (not (minibufferp))
       (or my/autosuggest-other-buffers
           (apply #'derived-mode-p simple-autosuggest-allowed-modes))))

(defun simple-autosuggest--maybe-enable ()
  "Enable `simple-autosuggest-mode' if the current buffer is allowed."
  (when (simple-autosuggest--allowed-p)
    (simple-autosuggest-mode 1)))

(define-globalized-minor-mode global-simple-autosuggest-mode
  simple-autosuggest-mode       ;; The mode to be globalized
  (lambda ()                    ;; A function to enable the mode
    (simple-autosuggest--maybe-enable)))

;; The globalized mode stays enabled so that new buffers are handled
;; by `after-change-major-mode-hook'; `simple-autosuggest--allowed-p'
;; decides which ones actually get suggestions.
(global-simple-autosuggest-mode 1)

(defun my/toggle-autosuggest ()
  "Toggle inline auto-suggestions in every buffer except eshell.
Eshell always keeps auto-suggestions (see
`simple-autosuggest-allowed-modes')."
  (interactive)
  (setq my/autosuggest-other-buffers (not my/autosuggest-other-buffers))
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (cond
       ((minibufferp))
       ((or (simple-autosuggest--always-p)
            my/autosuggest-other-buffers)
        (simple-autosuggest-mode 1))
       (t
        (simple-autosuggest-mode -1)))))
  (message "Inline auto-suggestions %s (eshell always on)"
           (if my/autosuggest-other-buffers
               "enabled in all buffers"
             "disabled outside eshell")))

(global-set-key (kbd "C-c S") #'my/toggle-autosuggest)

(defvar my/dired-icons-map
  '(("el" . "λ") ("rb" . "◆") ("js" . "○") ("ts" . "●") ("json" . "◎") ("md" . "■")
    ("txt" . "□") ("html" . "▲") ("css" . "▼") ("png" . "◉") ("jpg" . "◉")
    ("pdf" . "▣") ("zip" . "▢") ("py" . "∆") ("c" . "◇") ("sql" . "▦")
    ("mp3" . "♪") ("mp4" . "▶") ("exe" . "▪")))

(defvar-local my/dired-icon-overlays nil
  "List of icon overlays in current dired buffer.")

(defun my/dired-add-icons ()
  "Add file type icon overlays in dired."
  (when (derived-mode-p 'dired-mode)
    (mapc #'delete-overlay my/dired-icon-overlays)
    (setq my/dired-icon-overlays nil)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (condition-case nil
            (when-let ((filename (dired-get-filename 'no-dir t)))
              (when (dired-move-to-filename t)
                (let* ((is-dir (file-directory-p (dired-get-filename nil t)))
                       (icon (cond (is-dir "▶")
                                   ((string-match "\\.\\([^.]+\\)$" filename)
                                    (or (cdr (assoc (downcase (match-string 1 filename))
                                                    my/dired-icons-map))
                                        "◦"))
                                   (t "◦")))
                       (ov (make-overlay (point) (point))))
                  (overlay-put ov 'before-string (concat icon " "))
                  (overlay-put ov 'my/dired-icon t)
                  (push ov my/dired-icon-overlays))))
          (error nil))
        (forward-line)))))

(add-hook 'dired-after-readin-hook #'my/dired-add-icons)

(defun my/dired-collapse--deepest (dir)
  "Return the deepest single-child descendant directory of DIR.
Walks the directory chain as long as each directory contains exactly
one entry which is itself an accessible directory.  Stops after 100
iterations to guard against symlink cycles."
  (let ((current dir)
        (depth 0))
    (catch 'done
      (while (< depth 100)
        (let ((entries (condition-case nil
                           (directory-files current t
                                            directory-files-no-dot-files-regexp
                                            t)
                         (error nil))))
          (if (and entries
                   (null (cdr entries))
                   (file-directory-p (car entries))
                   (file-accessible-directory-p (car entries)))
              (setq current (car entries)
                    depth (1+ depth))
            (throw 'done current)))))
    current))

(defun my/dired-collapse ()
  "Collapse single-child directory chains in the current dired buffer.
A DIY replacement for `dired-collapse-mode' from the dired-hacks
package.  Rewrites the filename portion of each line in place and
reapplies the `dired-filename' text property so that standard dired
navigation still resolves to the deepest directory."
  (when (derived-mode-p 'dired-mode)
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (condition-case nil
              (let ((file (dired-get-filename nil t)))
                (when (and file
                           (file-directory-p file)
                           (not (member (file-name-nondirectory
                                         (directory-file-name file))
                                        '("." "..")))
                           (file-accessible-directory-p file))
                  (let ((deepest (my/dired-collapse--deepest file)))
                    (unless (string= deepest file)
                      (when (dired-move-to-filename)
                        (let* ((start (point))
                               (end (dired-move-to-end-of-filename t))
                               (displayed (buffer-substring-no-properties
                                           start end))
                               (suffix (substring deepest
                                                  (length file)))
                               (new (concat displayed suffix)))
                          (delete-region start end)
                          (goto-char start)
                          (insert (propertize new
                                              'face 'dired-directory
                                              'mouse-face 'highlight
                                              'dired-filename t))))))))
            (error nil))
          (forward-line))))))

(add-hook 'dired-after-readin-hook #'my/dired-collapse)

(defun my/dired-collapse--find-hit (target-dir)
  "Return (BUFFER . POS) of a dired buffer with a collapsed line covering TARGET-DIR.
TARGET-DIR is an absolute directory name (trailing slash added if
missing).  A collapsed line \"covers\" TARGET-DIR when the line's
deepest path lies anywhere along the chain between the buffer's
`default-directory' (strict ancestor) and TARGET-DIR — in particular
when the collapsed chain's deepest path is equal to TARGET-DIR or a
descendant of it."
  (let ((target (file-name-as-directory (expand-file-name target-dir)))
        hit)
    (dolist (buf (buffer-list))
      (unless hit
        (with-current-buffer buf
          (when (and (derived-mode-p 'dired-mode)
                     (stringp default-directory))
            (let ((buf-dir (file-name-as-directory
                            (expand-file-name default-directory))))
              (when (and (string-prefix-p buf-dir target)
                         (not (string= buf-dir target)))
                (save-excursion
                  (goto-char (point-min))
                  (catch 'found
                    (while (not (eobp))
                      (let ((line-file (ignore-errors
                                         (dired-get-filename nil t))))
                        (when (and line-file
                                   (file-directory-p line-file))
                          (let ((line-dir (file-name-as-directory
                                           (expand-file-name line-file))))
                            (when (string-prefix-p target line-dir)
                              (setq hit (cons buf (point)))
                              (throw 'found nil)))))
                      (forward-line))))))))))
    hit))

(defun my/dired-collapse--up-advice (orig-fn &optional other-window)
  "Around-advice for `dired-up-directory' restoring collapsed round-trip.
When the literal parent of `default-directory' is not already open as a
dired buffer but an existing dired buffer shows the current directory
inside a collapsed chain, pop to that buffer and place point on the
collapsed line instead of opening a fresh dired for the literal parent."
  (let* ((dir (and (derived-mode-p 'dired-mode)
                   (stringp default-directory)
                   (expand-file-name default-directory)))
         (up (and dir (file-name-directory (directory-file-name dir))))
         (parent-buf (and up (dired-find-buffer-nocreate up)))
         (hit (and dir (null parent-buf)
                   (my/dired-collapse--find-hit dir))))
    (if hit
        (let ((buf (car hit))
              (pos (cdr hit)))
          (if other-window
              (switch-to-buffer-other-window buf)
            (pop-to-buffer-same-window buf))
          (goto-char pos)
          (dired-move-to-filename))
      (funcall orig-fn other-window))))

(advice-add 'dired-up-directory :around #'my/dired-collapse--up-advice)

(defun tiny-diminish (mode &optional replacement)
  "Hide or replace modeline display of minor MODE with REPLACEMENT."
  (when-let ((entry (assq mode minor-mode-alist)))
    (setcdr entry (list (or replacement "")))))

(tiny-diminish 'abbrev-mode)
(tiny-diminish 'visual-line-mode)
(tiny-diminish 'org-indent-mode)

(defun thanos/wtype-text (text)
  "Process TEXT for wtype, handling newlines properly."
  (let* ((has-final-newline (string-match-p "\n$" text))
         (lines (split-string text "\n"))
         (last-idx (1- (length lines))))
    (string-join
     (cl-loop for line in lines
              for i from 0
              collect (cond
                       ;; Last line without final newline
                       ((and (= i last-idx) (not has-final-newline))
                        (format "wtype -s 350 \"%s\"" 
                                (replace-regexp-in-string "\"" "\\\\\"" line)))
                       ;; Any other line
                       (t
                        (format "wtype -s 350 \"%s\" && wtype -k Return" 
                                (replace-regexp-in-string "\"" "\\\\\"" line)))))
     " && ")))

(define-minor-mode thanos/type-mode
  "Minor mode for inserting text via wtype."
  :keymap `((,(kbd "C-c C-c") . ,(lambda () (interactive)
                                   (call-process-shell-command
                                    (thanos/wtype-text (buffer-string))
                                    nil 0)
                                   (delete-frame)))
            (,(kbd "C-c C-k") . ,(lambda () (interactive)
                                   (kill-buffer (current-buffer))))))

(defun thanos/type ()
  "Launch a temporary frame with a clean buffer for typing."
  (interactive)
  (let ((frame (make-frame '((name . "emacs-float")
                             (fullscreen . 0)
                             (undecorated . t)
                             (width . 70)
                             (height . 20))))
        (buf (get-buffer-create "emacs-float")))
    (select-frame frame)
    (switch-to-buffer buf)
    (with-current-buffer buf
      (erase-buffer)
      (org-mode)
      (jinx-mode)
      (thanos/type-mode)
      (setq-local header-line-format
                  (format " %s to insert text or %s to cancel."
                          (propertize "C-c C-c" 'face 'help-key-binding)
			              (propertize "C-c C-k" 'face 'help-key-binding)))
      ;; Make the frame more temporary-like
      (set-frame-parameter frame 'delete-before-kill-buffer t)
      (set-window-dedicated-p (selected-window) t))))

(server-start)

(defun rsvp-minibuffer ()
  "Display words from point (or mark to point) in minibuffer using RSVP.
Use f/s for speed, [/] for size, b/n to skip, SPC to pause, q to quit."
  (interactive)
  (let* ((start (if (region-active-p) (region-beginning) (point)))
         (end (if (region-active-p) (region-end) (point-max)))
         (text (buffer-substring-no-properties start end))
         (wpm 350) (font-size 200) (orp-column 20)
         (word-positions '()) (pos 0) (i 0)
         (message-log-max nil))  ; Disable message logging
    ;; Build word positions list
    (dolist (word (split-string text))
      (unless (string-blank-p word)
        (when-let ((word-start (string-match (regexp-quote word) text pos)))
          (push (cons word (+ start word-start)) word-positions)
          (setq pos (+ word-start (length word))))))
    (setq word-positions (nreverse word-positions))
    ;; Display loop
    (while (< i (length word-positions))
      (let* ((word (car (nth i word-positions)))
             (word-pos (cdr (nth i word-positions)))
             (word-len (length word))
             (delay (* (/ 60.0 wpm)
                      (cond ((< word-len 3) 0.8) ((> word-len 8) 1.3) (t 1.0))
                      (if (string-match-p "[.!?]$" word) 1.5 1.0)))
             (orp-pos (min (/ word-len 3) (1- word-len)))
             (face-mono `(:height ,font-size :family "monospace"))
             (face-orp `(:foreground "red" :weight normal ,@face-mono))
             (padded-word (concat
                          (propertize (make-string (max 0 (- orp-column orp-pos)) ?\s) 'face face-mono)
                          (propertize (substring word 0 orp-pos) 'face face-mono)
                          (propertize (substring word orp-pos (1+ orp-pos)) 'face face-orp)
                          (propertize (substring word (1+ orp-pos)) 'face face-mono))))
        (goto-char (+ word-pos word-len))
        (message "%s" padded-word)
        (pcase (read-event nil nil delay)
          (?f (setq wpm (min 1000 (+ wpm 50))))
          (?s (setq wpm (max 50 (- wpm 50))))
          (?\[ (setq font-size (max 100 (- font-size 20))))
          (?\] (setq font-size (min 400 (+ font-size 20))))
          (?b (setq i (max 0 (- i 10))))
          (?n (setq i (min (1- (length word-positions)) (+ i 10))))
          (?\s (read-event (format "%s [PAUSED - WPM: %d]" padded-word wpm)))
          (?q (setq i (length word-positions)))
          (_ (setq i (1+ i))))))))

;; Optional: bind to a key
;; (global-set-key (kbd "C-c r") 'rsvp-minibuffer)

;; Part 1: free annotations for commands, variables, faces (Emacs 28+)
(when (boundp 'completions-detailed)
  (setq completions-detailed t))

;; Part 2: annotations for buffer, file and bookmark categories

(defun tiny-marginalia--ann (str)
  "Format STR as a right-padded completion annotation."
  (propertize (concat "    " str) 'face 'completions-annotations))

(defun tiny-marginalia-annotate-buffer (candidate)
  "Annotate buffer CANDIDATE with its major mode and file path."
  (when-let ((buf (get-buffer candidate)))
    (tiny-marginalia--ann
     (format "%-25s %s"
             (with-current-buffer buf (symbol-name major-mode))
             (abbreviate-file-name (or (buffer-file-name buf) ""))))))

(defun tiny-marginalia-annotate-file (candidate)
  "Annotate file CANDIDATE with its size and modification date."
  (let* ((path (expand-file-name candidate default-directory))
         (attrs (ignore-errors (file-attributes path))))
    (when attrs
      (tiny-marginalia--ann
       (format "%6s  %s"
               (file-size-human-readable (file-attribute-size attrs))
               (format-time-string "%Y-%m-%d"
                                   (file-attribute-modification-time attrs)))))))

(defun tiny-marginalia-annotate-bookmark (candidate)
  "Annotate bookmark CANDIDATE with its target file."
  (require 'bookmark)
  (when-let* ((rec (assoc candidate bookmark-alist))
              (file (bookmark-prop-get rec 'filename)))
    (tiny-marginalia--ann (abbreviate-file-name file))))

(defun tiny-marginalia--setup ()
  "Inject an annotation function based on the current completion category."
  (unless (plist-get completion-extra-properties :annotation-function)
    (let* ((metadata (completion-metadata
                      (buffer-substring-no-properties
                       (minibuffer-prompt-end) (point-max))
                      minibuffer-completion-table
                      minibuffer-completion-predicate))
           (category (completion-metadata-get metadata 'category))
           (fn (pcase category
                 ('buffer   #'tiny-marginalia-annotate-buffer)
                 ('file     #'tiny-marginalia-annotate-file)
                 ('bookmark #'tiny-marginalia-annotate-bookmark))))
      (when fn
        (setq-local completion-extra-properties
                    (plist-put (copy-sequence completion-extra-properties)
                               :annotation-function fn))))))

(add-hook 'minibuffer-setup-hook #'tiny-marginalia--setup)

;;
;; -> notes
;;
(defvar my/notes-file (expand-file-name "notes" user-emacs-directory)
  "Default file used by `my/open-notes'.
Set this in the top-level init to use a different base notes file.")

(defun my/open-notes (&optional file)
  "Open FILE, or `my/notes-file', at the end for a new entry.
FILE defaults to `my/notes-file'.  With a prefix argument, prompt for
a file."
  (interactive
   (list (when current-prefix-arg
           (read-file-name "Notes file: " my/notes-file))))
  (find-file (or file my/notes-file))
  (when (eq major-mode 'fundamental-mode)
    (org-mode))
  (goto-char (point-max)))

;; M-l l opens the default notes file at the end.
(define-key my-jump-keymap (kbd "l") #'my/open-notes)

;;
;; -> gh-release
;;
(defvar my/gh-release-buffer "*GitHub Releases*"
  "Buffer name for displaying GitHub releases.")

(defvar-local my/gh-release--header-timer nil)

(defun my/gh-release--set-header-line (buf msg face &optional clear-after)
  "Set BUF's header-line to colored MSG with FACE.
When CLEAR-AFTER (seconds) is given, clear header-line after that delay."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when my/gh-release--header-timer
        (cancel-timer my/gh-release--header-timer))
      (setq header-line-format
            (concat (propertize " ● " 'face face)
                    (propertize msg 'face face)
                    (propertize " ●" 'face face)))
      (force-mode-line-update t)
      (when clear-after
        (setq my/gh-release--header-timer
              (run-with-timer
               clear-after nil
               (lambda (b)
                 (when (buffer-live-p b)
                   (with-current-buffer b
                     (setq header-line-format nil
                           my/gh-release--header-timer nil))))
               buf))))))

(defun my/gh-release--ensure-gh ()
  "Check that gh CLI is available."
  (unless (executable-find "gh")
    (user-error "GitHub CLI (gh) not found in PATH")))

(defun my/gh-release--ensure-repo ()
  "Check that we are in a git repo."
  (unless (locate-dominating-file default-directory ".git")
    (user-error "Not in a git repository")))

(defun my/gh-release--tag-at-point ()
  "Extract the release tag from the current line.
The gh release list format is: TITLE\\tLATEST\\tTAG\\tDATE."
  (let ((line (buffer-substring-no-properties
               (line-beginning-position) (line-end-position))))
    (let ((fields (split-string line "\t")))
      (when (>= (length fields) 3)
        (string-trim (nth 2 fields))))))

(defun my/gh-release-list ()
  "List GitHub releases for the current repository."
  (interactive)
  (my/gh-release--ensure-gh)
  (my/gh-release--ensure-repo)
  (let ((default-directory (locate-dominating-file default-directory ".git")))
    (with-current-buffer (get-buffer-create my/gh-release-buffer)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "GitHub Releases" 'face 'bold) "\n")
        (insert (propertize (format "Repository: %s\n\n"
                                    (string-trim
                                     (shell-command-to-string
                                      "gh repo view --json nameWithOwner -q .nameWithOwner 2>/dev/null || git remote get-url origin")))
                            'face 'font-lock-comment-face))
        (let ((output (shell-command-to-string
                       "gh release list --limit 30 2>&1")))
          (if (string-match-p "no releases" output)
              (insert "No releases found.\n")
            (let ((lines (split-string output "\n" t))
                  rows cols)
              (dolist (line lines)
                (push (split-string line "\t") rows))
              (setq rows (nreverse rows))
              (setq cols (apply #'max (mapcar #'length rows)))
              (let* ((widths (make-vector cols 0)))
                (dolist (row rows)
                  (dotimes (i (length row))
                    (aset widths i (max (aref widths i)
                                        (length (nth i row))))))
                (aset widths 1 0)
                (dolist (row rows)
                  (dotimes (i (length row))
                    (insert (propertize
                             (format (format "%%-%ds  " (aref widths i))
                                     (nth i row))
                             'face (if (= i 0) 'bold 'default))))
                   (insert "\n"))))))
        (goto-char (point-min)))
      (my/gh-release-mode)
      (pop-to-buffer (current-buffer)))))

(defun my/gh-release-browse ()
  "Open the release at point in a browser."
  (interactive)
  (let ((tag (my/gh-release--tag-at-point)))
    (if tag
        (shell-command (format "gh release view %s --web" (shell-quote-argument tag)))
      (user-error "No release tag found on this line"))))

(defun my/gh-release-view ()
  "View release details at point in a buffer."
  (interactive)
  (let ((tag (my/gh-release--tag-at-point)))
    (if tag
        (let* ((default-directory (locate-dominating-file default-directory ".git"))
               (output (shell-command-to-string
                        (format "gh release view %s 2>&1" (shell-quote-argument tag)))))
          (with-current-buffer (get-buffer-create "*GitHub Release View*")
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert output)
              (goto-char (point-min)))
            (special-mode)
            (pop-to-buffer (current-buffer))))
      (user-error "No release tag found on this line"))))

(defun my/gh-release-delete ()
  "Delete the release at point after confirmation."
  (interactive)
  (let ((tag (my/gh-release--tag-at-point)))
    (if tag
        (when (yes-or-no-p (format "Delete release %s? " tag))
          (message "Deleting release %s..." tag)
          (shell-command-to-string
           (format "gh release delete %s --yes --cleanup-tag 2>&1"
                   (shell-quote-argument tag)))
          (message "Deleted release %s" tag)
          (my/gh-release-list))
      (user-error "No release tag found on this line"))))

(defun my/gh-release-create (tag title notes files)
  "Create a new GitHub release.
TAG is the release tag, TITLE is the release title,
NOTES is the release notes text, and FILES is a list of file paths to attach."
  (interactive
   (let* ((default-file (when (derived-mode-p 'dired-mode)
                           (dired-get-filename nil t)))
          (tag (read-string "Release tag (e.g. v1.0): "))
          (title (read-string "Release title: " tag))
          (notes (read-string "Release notes: " ""))
          (files-str (read-string "Files to attach (space-separated, empty for none): "
                                  (when default-file
                                    (file-name-unquote default-file))))
          (files (if (string-empty-p files-str) nil
                   (mapcar #'expand-file-name (split-string files-str)))))
     (list tag title notes files)))
  (my/gh-release--ensure-gh)
  (my/gh-release--ensure-repo)
  (let* ((default-directory (locate-dominating-file default-directory ".git"))
         (git-root default-directory)
         (file-args (mapconcat (lambda (f) (shell-quote-argument (expand-file-name f)))
                                files " "))
         (cmd (format "gh release create %s --title %s --notes %s %s 2>&1"
                      (shell-quote-argument tag)
                      (shell-quote-argument title)
                      (shell-quote-argument notes)
                      file-args))
         (rel-buf (or (get-buffer my/gh-release-buffer)
                      (current-buffer)))
         (output-buffer "*gh-release-create*"))
    (my/gh-release--set-header-line rel-buf
      (format "Creating release %s..." tag) 'warning)
    (message "Creating release %s..." tag)
    (with-current-buffer (get-buffer-create output-buffer)
      (erase-buffer))
    (set-process-sentinel
     (start-process-shell-command "gh-release-create" output-buffer cmd)
     (lambda (proc event)
       (cond
        ((string-match "finished" event)
         (my/gh-release--set-header-line rel-buf
           (format "✓ Release %s created" tag) 'success 6)
         (message "Release %s created successfully" tag)
         (when (buffer-live-p rel-buf)
           (let ((default-directory git-root))
             (my/gh-release-list))))
        ((string-match "exited abnormally" event)
         (let* ((err-text (with-current-buffer output-buffer
                            (buffer-substring (point-min) (line-end-position))))
                (reason (if (string-match ": \\(.+\\)" err-text)
                            (match-string 1 err-text)
                          (string-trim (car (split-string err-text "\n"))))))
           (my/gh-release--set-header-line rel-buf
             (format "✗ %s: %s" tag (truncate-string-to-width reason 40 nil nil t))
             'error 8)
           (message "Release %s failed — %s" tag reason)
           (display-buffer output-buffer))))))))

(defun my/gh-release-download ()
  "Download assets from the release at point."
  (interactive)
  (let ((tag (my/gh-release--tag-at-point)))
    (if tag
        (let* ((default-directory (locate-dominating-file default-directory ".git"))
               (dir (read-directory-name "Download to: " default-directory))
               (rel-buf (or (get-buffer my/gh-release-buffer)
                            (current-buffer))))
          (my/gh-release--set-header-line rel-buf
            (format "Downloading assets for %s..." tag) 'warning)
          (message "Downloading assets for %s..." tag)
          (set-process-sentinel
           (start-process-shell-command
            "gh-release-download" "*gh-release-download*"
            (format "gh release download %s --dir %s 2>&1"
                    (shell-quote-argument tag)
                    (shell-quote-argument dir)))
           (lambda (proc event)
             (cond
              ((string-match "finished" event)
               (my/gh-release--set-header-line rel-buf
                 (format "✓ Downloaded assets for %s" tag) 'success 6)
               (message "Download complete for %s" tag))
              ((string-match "exited abnormally" event)
               (my/gh-release--set-header-line rel-buf
                 (format "✗ Download failed for %s" tag) 'error 6)
               (message "Download failed for %s" tag))))))
      (user-error "No release tag found on this line"))))

(defun my/gh-release-edit ()
  "Edit the release at point (title and notes)."
  (interactive)
  (let ((tag (my/gh-release--tag-at-point)))
    (if tag
        (let* ((default-directory (locate-dominating-file default-directory ".git"))
               (title (read-string "New title (empty to keep): "))
               (notes (read-string "New notes (empty to keep): "))
               (args (concat
                      (unless (string-empty-p title)
                        (format " --title %s" (shell-quote-argument title)))
                      (unless (string-empty-p notes)
                        (format " --notes %s" (shell-quote-argument notes))))))
          (when (string-empty-p args)
            (user-error "Nothing to change"))
          (shell-command-to-string
           (format "gh release edit %s%s 2>&1" (shell-quote-argument tag) args))
          (message "Updated release %s" tag)
          (when (get-buffer my/gh-release-buffer)
            (my/gh-release-list)))
      (user-error "No release tag found on this line"))))

(defun my/gh-release-menu ()
  "Menu for GitHub release commands."
  (interactive)
  (my/gh-release--ensure-gh)
  (my/gh-release--ensure-repo)
  (let ((key (read-key
              (propertize
               "--- GitHub Releases [q] Quit: ---
[l] List Releases    [c] Create Release
[v] View Details     [e] Edit Release
[b] Browse in Browser[d] Delete Release
[w] Download Assets"
               'face 'minibuffer-prompt))))
    (pcase key
      (?l (my/gh-release-list))
      (?c (call-interactively #'my/gh-release-create))
      (?v (my/gh-release-view))
      (?e (my/gh-release-edit))
      (?b (my/gh-release-browse))
      (?d (my/gh-release-delete))
      (?w (my/gh-release-download))
      (?q (message "Quit GitHub Releases menu."))
      (?\C-g (message "Quit GitHub Releases menu."))
      (_ (message "Invalid key: %c" key)))))

(defvar my/gh-release-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'quit-window)
    (define-key map (kbd "c") #'my/gh-release-create)
    (define-key map (kbd "d") #'my/gh-release-delete)
    (define-key map (kbd "v") #'my/gh-release-view)
    (define-key map (kbd "e") #'my/gh-release-edit)
    (define-key map (kbd "w") #'my/gh-release-download)
    (define-key map (kbd "g") #'my/gh-release-list)
    (define-key map (kbd "b") #'my/gh-release-browse)
    (define-key map (kbd "RET") #'my/gh-release-browse)
    map))

(define-derived-mode my/gh-release-mode special-mode "GH-Releases"
  "Major mode for viewing GitHub releases.
\\{my/gh-release-mode-map}")

(global-set-key (kbd "C-c G") 'my/gh-release-menu)

;;
;; -> org-export-docx
;;
(defun my/org-export-docx (&optional arg)
  "Export the current Org file to DOCX via ODT and LibreOffice.
With a prefix argument ARG, export only the current subtree.  The
intermediate ODT is left next to the DOCX."
  (interactive "P")
  (unless (derived-mode-p 'org-mode)
    (user-error "Not an Org buffer"))
  (require 'ox-odt)
  (let ((org-odt-preferred-output-format "docx"))
    (org-odt-export-to-odt nil (and arg t))))

(global-set-key (kbd "C-c X") #'my/org-export-docx)

;;
;; -> mpv-player
;;
(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'url)
(require 'url-util)

(defcustom my/mpv-program "mpv"
  "Path to the mpv executable."
  :type 'string
  :group 'convenience)

(defcustom my/mpv-socket-file
  (expand-file-name (format "emacs-mpv-%s.sock" (user-login-name))
                    (or (getenv "XDG_RUNTIME_DIR") temporary-file-directory))
  "Unix socket used to control the Emacs mpv instance."
  :type 'file
  :group 'convenience)

(defcustom my/mpv-extra-arguments nil
  "Extra command-line arguments passed when starting mpv."
  :type '(repeat string)
  :group 'convenience)

(defcustom my/mpv-library-dir (expand-file-name "~/nas/Music/MyMusicLibrary")
  "Root directory of the local music library."
  :type 'directory
  :group 'convenience)

(defcustom my/mpv-audio-extensions
  '("mp3" "flac" "ogg" "oga" "opus" "m4a" "aac" "wav" "wma")
  "Audio file extensions recognised in the music library."
  :type '(repeat string)
  :group 'convenience)

(defcustom my/mpv-volume-step 5
  "Percentage step used by `my/mpv-volume-up' and `my/mpv-volume-down'."
  :type 'integer
  :group 'convenience)

(defcustom my/mpv-random-count 100
  "Default number of tracks picked by `my/mpv-play-random'."
  :type 'integer
  :group 'convenience)

(defcustom my/mpv-cover-cache-dir
  (expand-file-name "emacs-mpv-covers"
                    (or (getenv "XDG_CACHE_HOME")
                        (expand-file-name "~/.cache")))
  "Directory where mpv cover art thumbnails are cached."
  :type 'directory
  :group 'convenience)

(defcustom my/mpv-cover-size 160
  "Maximum width and height in pixels of mpv cover art in the panel."
  :type 'integer
  :group 'convenience)

(defcustom my/mpv-stations
  '(("SomaFM Christmas Lounge" "https://ice1.somafm.com/christmas-128-mp3" "Christmas")
    ("SomaFM Xmas in Frisko" "https://ice1.somafm.com/xmasinfrisko-128-mp3" "Christmas")
    ("SomaFM Department Store Christmas"
     "https://ice2.somafm.com/deptstore-128-aac" "Christmas")
    ("Classical Christmas FM" "https://christmasfm.cdnstream1.com/2550_128.mp3" "Christmas")
    ("Christmas Vinyl HD" "https://icecast.walmradio.com:8443/christmas" "Christmas")
    ("181.FM Christmas Classics"
     "https://listen.181fm.com/181-xtraditional_128k.mp3" "Christmas")
    ("181.FM Christmas Rock" "https://listen.181fm.com/181-xrock_128k.mp3" "Christmas")
    ("181.FM Christmas Standards"
     "https://listen.181fm.com/181-xstandards_128k.mp3" "Christmas")
    ("181.FM Christmas Smooth Jazz"
     "http://listen.181fm.com/181-xsmooth_128k.mp3" "Christmas")
    ("181.FM Christmas Oldies"
     "https://listen.181fm.com/181-xoldies_128k.mp3" "Christmas")
    ("181.FM Christmas Kids" "https://listen.181fm.com/181-xkids_128k.mp3" "Christmas")
    ("Smooth Christmas" "https://media-ice.musicradio.com/SmoothXmasMP3" "Christmas")
    ("Christmas FM Non-stop" "https://xmas-node1.zip.wf/live.aac" "Christmas")
    ("SomaFM Groove Salad" "https://ice1.somafm.com/groovesalad-128-mp3" "Radio")
    ("SomaFM Lush" "https://ice1.somafm.com/lush-128-mp3" "Radio")
    ("Radio Paradise Main Mix" "https://stream.radioparadise.com/aac-128" "Radio")
    ("Classic FM" "https://media-ice.musicradio.com/ClassicFMMP3" "Radio"))
  "Internet radio stations offered by `my/mpv-play-station'.
Each entry is a list of NAME, STREAM-URL and CATEGORY."
  :type '(repeat (list (string :tag "Name")
                       (string :tag "URL")
                       (string :tag "Category")))
  :group 'convenience)

(defvar my/mpv--process nil
  "The mpv process started by Emacs, or nil.")

(defvar my/mpv--last-label nil
  "Human-readable label for the last item loaded into mpv.")

(defvar my/mpv--last-url nil
  "Most recent stream URL played from Emacs.")

(defvar my/mpv--last-search nil
  "Most recent Radio Browser search string.")

(defvar my/mpv--library-cache nil
  "Cached scan of `my/mpv-library-dir' as (DIR . TRACKS).")

(defvar my/mpv-panel-buffer-name "*mpv*"
  "Buffer name of the mpv control panel.")

(defvar-local my/mpv--panel-timer nil
  "Refresh timer for the mpv control panel.")

(defvar my/mpv--cover-cache (make-hash-table :test 'equal)
  "Map of cover cache keys to thumbnail paths or `none'.")

(defvar my/mpv--cover-image-cache (make-hash-table :test 'equal)
  "Map of cover thumbnail paths to Emacs image objects.")

(defvar my/mpv--ipc-busy nil
  "Non-nil while Emacs is waiting for an mpv IPC reply.")

;;
;; -> mpv-player: IPC and process management
;;
(defun my/mpv--running-p ()
  "Return non-nil when the Emacs-owned mpv process is running."
  (and (process-live-p my/mpv--process)
       (file-exists-p my/mpv-socket-file)))

(defun my/mpv--sentinel (proc _event)
  "Clean up after the mpv process PROC exits."
  (unless (process-live-p proc)
    (when (eq proc my/mpv--process)
      (setq my/mpv--process nil)
      (when (file-exists-p my/mpv-socket-file)
        (ignore-errors (delete-file my/mpv-socket-file))))))

(defun my/mpv--send-raw (line &optional timeout)
  "Send LINE over the mpv IPC socket and return the parsed JSON response.
Wait at most TIMEOUT seconds for a reply."
  (let* ((timeout (or timeout 2.0))
         (out "")
         (my/mpv--ipc-busy t)
         (proc (make-network-process
                :name "my-mpv-ipc"
                :family 'local
                :service my/mpv-socket-file
                :coding 'utf-8
                :noquery t
                :filter (lambda (_proc chunk)
                          (setq out (concat out chunk))))))
    (unwind-protect
        (progn
          (process-send-string proc (concat line "\n"))
          (let ((deadline (+ (float-time) timeout))
                response)
            (while (and (not response) (< (float-time) deadline))
              (while (and (not response) (string-search "\n" out))
                (let* ((eol (string-search "\n" out))
                       (text (string-trim (substring out 0 eol))))
                  (setq out (substring out (1+ eol)))
                  (unless (string-empty-p text)
                    (let ((message (json-parse-string
                                    text
                                    :object-type 'hash-table
                                    :array-type 'list
                                    :false-object nil
                                    :null-object nil)))
                      ;; mpv can deliver asynchronous event lines before the
                      ;; command response; only responses carry "error".
                      (when (gethash "error" message)
                        (setq response message))))))
              (when (and (not response) (< (float-time) deadline))
                (accept-process-output proc 0.02)))
            (unless response
              (error "mpv IPC timed out"))
            response))
      (ignore-errors (delete-process proc)))))

(defun my/mpv--bool (value)
  "Return VALUE encoded as a JSON boolean."
  (if value t :json-false))

(defun my/mpv--request (command &rest args)
  "Send COMMAND with ARGS over the mpv IPC socket and return the response."
  (unless (file-exists-p my/mpv-socket-file)
    (error "mpv IPC socket is not available"))
  (my/mpv--send-raw
   (json-encode (list (cons 'command (vconcat (cons command args)))
                      (cons 'request_id 1)))
   2.0))

(defun my/mpv--command (command &rest args)
  "Send COMMAND with ARGS to mpv and signal an error unless it succeeds."
  (let* ((response (apply #'my/mpv--request command args))
         (status (gethash "error" response)))
    (unless (equal status "success")
      (user-error "mpv %s failed: %s" command status))
    (gethash "data" response)))

(defun my/mpv--get (property)
  "Return the current value of mpv PROPERTY, or nil if unavailable."
  (when (my/mpv--running-p)
    (condition-case nil
        (let* ((response (my/mpv--request "get_property" property))
               (status (gethash "error" response)))
          (when (equal status "success")
            (gethash "data" response)))
      (error nil))))

(defun my/mpv--wait-for-socket (&optional timeout)
  "Wait up to TIMEOUT seconds for the mpv IPC socket to accept commands."
  (let ((deadline (+ (float-time) (or timeout 3.0)))
        (ready nil))
    (while (and (not ready) (< (float-time) deadline))
      (when (file-exists-p my/mpv-socket-file)
        (condition-case nil
            (progn
              (my/mpv--send-raw
               (json-encode '((command . ["get_version"]))) 0.5)
              (setq ready t))
          (error nil)))
      (unless ready (sleep-for 0.05)))
    ready))

(defun my/mpv--ensure-server ()
  "Start the persistent mpv process unless it is already running."
  (unless (my/mpv--running-p)
    (when (process-live-p my/mpv--process)
      (ignore-errors (delete-process my/mpv--process)))
    (setq my/mpv--process nil)
    (unless (executable-find my/mpv-program)
      (user-error "Cannot find mpv executable: %s" my/mpv-program))
    (when (file-exists-p my/mpv-socket-file)
      (ignore-errors (delete-file my/mpv-socket-file)))
    (setq my/mpv--process
          (make-process
           :name "my-mpv"
           :buffer (generate-new-buffer-name " *my-mpv-process*")
           :command (append
                     (list my/mpv-program
                           "--no-video" "--audio-display=no" "--force-window=no"
                           "--idle=yes" "--no-terminal" "--keep-open=no"
                           "--save-position-on-quit=no" "--resume-playback=no")
                     my/mpv-extra-arguments
                     (list (concat "--input-ipc-server=" my/mpv-socket-file)))
           :coding 'utf-8
           :noquery t
           :sentinel #'my/mpv--sentinel))
    (unless (my/mpv--wait-for-socket)
      (when (process-live-p my/mpv--process)
        (ignore-errors (delete-process my/mpv--process)))
      (setq my/mpv--process nil)
      (user-error "mpv failed to start (socket %s not ready)" my/mpv-socket-file)))
  my/mpv--process)

(defun my/mpv--require-running ()
  "Signal a user error unless the Emacs mpv process is running."
  (unless (my/mpv--running-p)
    (user-error "mpv is not running (play a station or track first)")))

(defun my/mpv--shutdown ()
  "Stop the Emacs-owned mpv process when Emacs exits."
  (when (process-live-p my/mpv--process)
    (ignore-errors (my/mpv--request "quit"))
    (ignore-errors (delete-process my/mpv--process)))
  (setq my/mpv--process nil)
  (when (file-exists-p my/mpv-socket-file)
    (ignore-errors (delete-file my/mpv-socket-file))))

(add-hook 'kill-emacs-hook #'my/mpv--shutdown)

;;
;; -> mpv-player: status and panel formatting
;;
(defun my/mpv--metadata-value (metadata key)
  "Return KEY from mpv METADATA hash table."
  (and (hash-table-p metadata)
       (gethash key metadata)))

(defun my/mpv--format-time (seconds)
  "Format SECONDS as mm:ss or h:mm:ss."
  (and (numberp seconds)
       (let* ((total (max 0 (round seconds)))
              (h (/ total 3600))
              (m (/ (% total 3600) 60))
              (s (% total 60)))
         (if (> h 0)
             (format "%d:%02d:%02d" h m s)
           (format "%d:%02d" m s)))))

(defun my/mpv--state ()
  "Return a plist describing the current mpv state."
  (list :idle (my/mpv--get "idle-active")
        :pause (my/mpv--get "pause")
        :title (my/mpv--get "media-title")
        :metadata (my/mpv--get "metadata")
        :path (my/mpv--get "path")
        :time-pos (my/mpv--get "time-pos")
        :duration (my/mpv--get "duration")
        :volume (my/mpv--get "volume")
        :mute (my/mpv--get "mute")
        :playlist-pos (my/mpv--get "playlist-pos")
        :playlist-count (my/mpv--get "playlist-count")
        :playlist (my/mpv--get "playlist")
        :loop-playlist (my/mpv--get "loop-playlist")
        :loop-file (my/mpv--get "loop-file")))

(defun my/mpv--repeat-mode (&optional state)
  "Return the mpv repeat mode: `off', `all', or `one'.
When STATE is non-nil read the loop properties from STATE."
  (let ((loop-file (if state
                       (plist-get state :loop-file)
                     (my/mpv--get "loop-file")))
        (loop-playlist (if state
                           (plist-get state :loop-playlist)
                         (my/mpv--get "loop-playlist"))))
    (cond
     ((or (equal loop-file "inf") (eq loop-file t)) 'one)
     ((or (equal loop-playlist "inf") (eq loop-playlist t)) 'all)
     (t 'off))))

(defun my/mpv--url-p (string)
  "Return non-nil when STRING looks like a URL."
  (and (stringp string)
       (string-match-p "\\`[a-zA-Z][a-zA-Z0-9+.-]*://" string)))

(defun my/mpv--state-title (state)
  "Return a human-readable title for STATE."
  (let* ((metadata (plist-get state :metadata))
         (icy (my/mpv--metadata-value metadata "icy-title"))
         (artist (my/mpv--metadata-value metadata "artist"))
         (title (my/mpv--metadata-value metadata "title"))
         (media-title (plist-get state :title))
         (path (plist-get state :path)))
    (cond
     ((and (stringp icy) (not (string-empty-p icy))) icy)
     ((and (stringp artist) (stringp title))
      (format "%s — %s" artist title))
     ((and (stringp title) (not (string-empty-p title))) title)
     ((and (stringp path) (my/mpv--url-p path) my/mpv--last-label)
      my/mpv--last-label)
     ((and (stringp media-title) (not (string-empty-p media-title))
           (not (my/mpv--url-p media-title)))
      media-title)
     ((and (stringp path) (not (string-empty-p path)))
      (file-name-nondirectory path))
     (my/mpv--last-label)
     ((and (stringp media-title) (not (string-empty-p media-title))) media-title))))

(defun my/mpv--file-nonempty-p (file)
  "Return non-nil when FILE exists and is not empty."
  (and (file-exists-p file)
       (> (or (file-attribute-size (file-attributes file)) 0) 0)))

(defun my/mpv--truename-as-directory (file)
  "Return FILE resolved through symlinks with a trailing slash."
  (file-name-as-directory (file-truename file)))

(defun my/mpv--cover-key (path)
  "Return the cover cache key for audio PATH."
  (let* ((file (expand-file-name path))
         (dir (my/mpv--truename-as-directory (file-name-directory file)))
         (root (my/mpv--truename-as-directory my/mpv-library-dir)))
    (if (equal dir root) (file-truename file) dir)))

(defun my/mpv--find-folder-cover (path)
  "Return a cover image file near audio PATH, or nil."
  (let* ((root (my/mpv--truename-as-directory my/mpv-library-dir))
         (dir (my/mpv--truename-as-directory
               (file-name-directory (expand-file-name path))))
         (case-fold-search t)
         (found nil)
         (depth 0))
    (while (and (not found) (<= depth 2) (string-prefix-p root dir))
      (let ((case-fold-search t))
        (setq found
              (cl-find-if
               (lambda (file)
                 (string-match-p
                  "\\`\\(?:cover\\|folder\\|front\\|album\\)\\.\\(?:jpe?g\\|png\\|webp\\)\\'"
                  (file-name-nondirectory file)))
               (directory-files dir t))))
      (setq depth (1+ depth)
            dir (file-name-directory (directory-file-name dir))))
    found))

(defun my/mpv--extract-cover-raw (path output)
  "Extract embedded cover art from audio PATH into OUTPUT.
Return non-nil when artwork was written."
  (ignore-errors (delete-file output))
  (let ((exiftool (executable-find "exiftool")))
    (cond
     ((and exiftool
           (with-temp-buffer
             (set-buffer-multibyte nil)
             (let ((status (call-process exiftool nil t nil "-b" "-Picture" path)))
               (and (eql status 0)
                    (> (buffer-size) 0)
                    (progn
                      (write-region (point-min) (point-max) output nil 'silent)
                      (my/mpv--file-nonempty-p output))))))
      t)
     ((executable-find "ffmpeg")
      (let ((status (call-process (executable-find "ffmpeg") nil nil nil
                                  "-v" "error" "-nostdin" "-i" path
                                  "-map" "0:v:0" "-frames:v" "1"
                                  "-c:v" "mjpeg" "-f" "image2" "-y"
                                  output)))
        (and (eql status 0)
             (my/mpv--file-nonempty-p output))))
     (t nil))))

(defun my/mpv--make-thumbnail (source output)
  "Write a cover thumbnail from SOURCE to OUTPUT using ImageMagick."
  (let ((program (or (executable-find "magick")
                     (executable-find "convert"))))
    (when program
      (let ((status (call-process program nil nil nil
                                  source "-thumbnail"
                                  (format "%dx%d" my/mpv-cover-size
                                          my/mpv-cover-size)
                                  "-strip" "-quality" "85" output)))
        (and (eql status 0)
             (my/mpv--file-nonempty-p output))))))

(defun my/mpv--build-cover-thumbnail (path key)
  "Extract and cache a cover thumbnail for audio PATH under KEY."
  (let* ((cache-dir (file-name-as-directory
                     (expand-file-name my/mpv-cover-cache-dir)))
         (hash (md5 key))
         (final (expand-file-name (concat hash ".jpg") cache-dir))
         (raw (expand-file-name (concat hash "-raw.img") cache-dir)))
    (make-directory cache-dir t)
    (if (file-exists-p final)
        final
      (let ((raw-source nil)
            (folder (my/mpv--find-folder-cover path))
            result)
        (when (my/mpv--extract-cover-raw path raw)
          (setq raw-source raw))
        (when (and raw-source (my/mpv--make-thumbnail raw-source final))
          (setq result final))
        (when (and (not result) folder
                   (my/mpv--make-thumbnail folder final))
          (setq result final))
        (when (and (not result) raw-source
                   (not (or (executable-find "magick")
                            (executable-find "convert"))))
          (setq result raw-source))
        (when (and raw-source (not (equal result raw-source))
                   (file-exists-p raw))
          (ignore-errors (delete-file raw)))
        result))))

(defun my/mpv--cover-thumbnail-for-path (path)
  "Return a cached cover thumbnail path for audio PATH, or nil."
  (when (and (stringp path)
             (not (my/mpv--url-p path))
             (file-readable-p path))
    (condition-case nil
        (let* ((key (my/mpv--cover-key path))
               (cached (gethash key my/mpv--cover-cache 'unknown)))
          (cond
           ((and (stringp cached) (file-exists-p cached)) cached)
           ((eq cached 'none) nil)
           (t
            (let ((thumb (my/mpv--build-cover-thumbnail path key)))
              (puthash key (or thumb 'none) my/mpv--cover-cache)
              thumb))))
      (error nil))))

(defun my/mpv--cover-image (state)
  "Return an Emacs image object for STATE's cover art, or nil."
  (when (and state
             (not (plist-get state :idle))
             (stringp (plist-get state :path)))
    (let ((thumbnail (my/mpv--cover-thumbnail-for-path
                      (plist-get state :path))))
      (when (and thumbnail (file-exists-p thumbnail))
        (or (gethash thumbnail my/mpv--cover-image-cache)
            (condition-case nil
                (let* ((type (cond
                               ((string-match-p "\\.jpe?g\\'" thumbnail) 'jpeg)
                               ((string-match-p "\\.png\\'" thumbnail) 'png)
                               (t nil)))
                       (image (create-image thumbnail type nil)))
                  (when image
                    (puthash thumbnail image my/mpv--cover-image-cache)
                    image))
              (error nil)))))))

(defun my/mpv--cover-display (state)
  "Return a propertized cover image string for STATE, or empty string."
  (if (not (display-images-p))
      ""
    (let ((image (my/mpv--cover-image state)))
      (if image
          (concat (propertize " " 'display image) "\n\n")
        ""))))

(defun my/mpv--volume-bar (volume)
  "Return a ten-cell ASCII volume bar for VOLUME."
  (let* ((pct (max 0 (min 100 (round volume))))
         (filled (/ (+ pct 5) 10)))
    (format "[%s%s]" (make-string filled ?#) (make-string (- 10 filled) ?-))))

(defun my/mpv--truncate-string (string width)
  "Truncate STRING to at most WIDTH characters with an ellipsis."
  (if (and (stringp string) (> width 0) (> (length string) width))
      (concat (substring string 0 (1- width)) "…")
    string))

(defun my/mpv--playlist-entries (state)
  "Return the playlist entries list stored in STATE."
  (let ((playlist (plist-get state :playlist)))
    (cond ((listp playlist) playlist)
          ((vectorp playlist) (append playlist nil))
          (t nil))))

(defun my/mpv--playlist-entry-label (entry)
  "Return a display label for playlist ENTRY."
  (let* ((filename (and (hash-table-p entry) (gethash "filename" entry)))
         (title (and (hash-table-p entry) (gethash "title" entry))))
    (cond
     ((and (stringp title) (not (string-empty-p title))) title)
     ((and (stringp filename) (not (string-empty-p filename)))
      (if (my/mpv--url-p filename)
          filename
        (let* ((path (expand-file-name filename))
               (root (file-name-as-directory
                      (expand-file-name my/mpv-library-dir)))
               (rel (if (string-prefix-p root path)
                        (file-relative-name path root)
                      (file-name-nondirectory path))))
          (replace-regexp-in-string
           "_" " " (file-name-sans-extension rel)))))
     (t "?"))))

(defun my/mpv--playlist-lines (state)
  "Return propertized playlist entry lines for STATE."
  (let* ((playlist (my/mpv--playlist-entries state))
         (idle (plist-get state :idle))
         (pos (plist-get state :playlist-pos))
         (lines nil))
    (dotimes (i (length playlist))
      (let* ((entry (nth i playlist))
             (label (my/mpv--playlist-entry-label entry))
             (current (and (not idle) (eql i pos)))
             (line (format "%s %3d. %s"
                           (if current "▶" " ") (1+ i) label)))
        (setq line (if current
                       (propertize line 'face 'highlight
                                   'my/mpv-playlist-index i)
                     (propertize line 'my/mpv-playlist-index i)))
        (push line lines)))
    (nreverse lines)))

(defun my/mpv--panel-content (state)
  "Return the mpv panel text for STATE, or a not-running notice."
  (if (not state)
      (concat "mpv — not running\n"
              "----------------------------------------\n"
              "Press r for a radio station, a for a NAS album, "
              "z for random songs, or c for Christmas music.\n")
    (let* ((idle (plist-get state :idle))
           (paused (plist-get state :pause))
           (status (cond (idle "Stopped") (paused "Paused") (t "Playing")))
           (title (if idle "—" (or (my/mpv--state-title state) "—")))
           (metadata (plist-get state :metadata))
           (album (my/mpv--metadata-value metadata "album"))
           (volume (or (plist-get state :volume) 0))
           (mute (plist-get state :mute))
           (pos (plist-get state :time-pos))
           (dur (plist-get state :duration))
           (pl-pos (plist-get state :playlist-pos))
           (pl-count (plist-get state :playlist-count))
           (playlist-lines (my/mpv--playlist-lines state)))
      (concat
       (format "mpv — %s\n" status)
       "----------------------------------------\n"
       (my/mpv--cover-display state)
       (format "Title:  %s\n" title)
       (when (and album (stringp album) (not (string= album title)))
         (format "Album:  %s\n" album))
       (if idle
           "Time:   —\n"
         (format "Time:   %s\n"
                 (if (numberp dur)
                     (format "%s / %s" (my/mpv--format-time pos)
                             (my/mpv--format-time dur))
                   "live stream")))
       (format "Volume: %d%%  %s%s\n"
               (round volume) (my/mpv--volume-bar volume)
               (if mute "  [muted]" ""))
       (format "Repeat: %s\n"
               (pcase (my/mpv--repeat-mode state)
                 ('all "all")
                 ('one "one")
                 (_ "off")))
       (when pl-count (> pl-count 0)
         (format "Queue:  %s / %d\n"
                 (if (integerp pl-pos) (1+ pl-pos) "—")
                 pl-count))
       (when playlist-lines
         (concat "\n"
                 (mapconcat #'identity playlist-lines "\n")
                 "\n"))))))

(defun my/mpv--panel-redraw ()
  "Redraw the mpv panel buffer if it exists and is in `my/mpv-panel-mode'."
  (when-let* ((buf (get-buffer my/mpv-panel-buffer-name)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (derived-mode-p 'my/mpv-panel-mode)
          (let ((inhibit-read-only t)
                (pos (point))
                (state (and (my/mpv--running-p) (my/mpv--state))))
            (erase-buffer)
            (insert (my/mpv--panel-content state))
            (goto-char (min pos (point-max)))))))))

(defun my/mpv--panel-tick ()
  "Refresh the mpv panel if it is visible in a window.
Skip the refresh while another IPC request is waiting for a reply."
  (unless my/mpv--ipc-busy
    (let ((my/mpv--ipc-busy t))
      (when-let* ((buf (get-buffer my/mpv-panel-buffer-name)))
        (when (and (buffer-live-p buf)
                   (get-buffer-window buf t))
          (my/mpv--panel-redraw))))))

(defun my/mpv--panel-ensure-timer ()
  "Ensure the mpv panel refresh timer is running."
  (unless (timerp my/mpv--panel-timer)
    (setq my/mpv--panel-timer
          (run-at-time 1 1 #'my/mpv--panel-tick))))

(defun my/mpv--panel-cancel-timer ()
  "Cancel the mpv panel refresh timer."
  (when (timerp my/mpv--panel-timer)
    (cancel-timer my/mpv--panel-timer))
  (setq my/mpv--panel-timer nil))

;;
;; -> mpv-player: playback and library commands
;;
(defun my/mpv--play-items (items &optional shuffle label)
  "Replace mpv's playlist with ITEMS and start playing the first.
With SHUFFLE non-nil shuffle the playlist before playing.  LABEL is
an optional description used in messages and as a title fallback."
  (unless items
    (user-error "No playable items"))
  (let ((label (or label (file-name-nondirectory (car items)))))
    (my/mpv--ensure-server)
    ;; `playlist-clear' keeps the current entry playing; stop it first.
    (my/mpv--command "stop")
    (my/mpv--command "playlist-clear")
    (dolist (item items)
      (my/mpv--command "loadfile" item "append"))
    (when shuffle
      (my/mpv--command "playlist-shuffle"))
    (my/mpv--command "set_property" "pause" (my/mpv--bool nil))
    (my/mpv--command "set_property" "playlist-pos" 0)
    (setq my/mpv--last-label label)
    (my/mpv--panel-redraw)
    (message "mpv ▶ %s%s" label
             (cond ((and shuffle (> (length items) 1)) " (shuffled)")
                   ((> (length items) 1) (format " (%d tracks)" (length items)))
                   (t "")))))

(defun my/mpv-play-station ()
  "Play an internet radio station from `my/mpv-stations'."
  (interactive)
  (let ((choices nil)
        (entries (make-hash-table :test 'equal)))
    (dolist (station my/mpv-stations)
      (let* ((name (nth 0 station))
             (url (nth 1 station))
             (category (or (nth 2 station) "Radio"))
             (choice (format "[%s] %s" category name)))
        (puthash choice (cons url name) entries)
        (push choice choices)))
    (unless choices
      (user-error "No stations configured in `my/mpv-stations'"))
    (let* ((choice (completing-read "Station: " (nreverse choices) nil t))
           (entry (gethash choice entries)))
      (my/mpv--play-items (list (car entry)) nil (cdr entry))
      (setq my/mpv--last-url (car entry)))))

(defun my/mpv-play-url (url)
  "Play stream or file URL in mpv."
  (interactive
   (list (read-string "Stream URL: " nil nil
                      (or my/mpv--last-url
                          (let ((clip (car kill-ring)))
                            (and (stringp clip)
                                 (my/mpv--url-p clip)
                                 clip))))))
  (setq url (string-trim url))
  (unless (my/mpv--url-p url)
    (user-error "Not a URL: %s" url))
  (let ((label (if (string-match "\\`[a-zA-Z][a-zA-Z0-9+.-]*://\\([^/]+\\)" url)
                   (match-string 1 url)
                 url)))
    (my/mpv--play-items (list url) nil label)
    (setq my/mpv--last-url url)))

(defun my/mpv--radio-browser-search (query)
  "Search radio-browser.info for stations matching QUERY.
Return a list of station hash tables."
  (let* ((url (concat "https://de1.api.radio-browser.info/json/stations/search"
                      "?hidebroken=true&order=clickcount&reverse=true&limit=40&name="
                      (url-hexify-string query)))
         (url-request-extra-headers
          '(("User-Agent" . "emacs-mpv-interface/1.0")
            ("Accept" . "application/json")))
         (buf (url-retrieve-synchronously url t t 10)))
    (unless buf
      (user-error "Radio Browser request timed out"))
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (unless (re-search-forward "\r?\n\r?\n" nil t)
            (user-error "Malformed response from Radio Browser"))
          (condition-case err
              (json-parse-buffer :object-type 'hash-table
                                 :array-type 'list
                                 :false-object nil
                                 :null-object nil)
            (error
             (user-error "Could not parse Radio Browser response: %s"
                         (error-message-string err)))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun my/mpv-search-station (query)
  "Search radio-browser.info for QUERY and play a chosen station."
  (interactive (list (read-string "Search radio stations: " nil nil
                                  my/mpv--last-search)))
  (let ((query (string-trim query)))
    (when (string-empty-p query)
      (user-error "Empty search"))
    (setq my/mpv--last-search query)
    (let ((stations (my/mpv--radio-browser-search query))
          (choices nil)
          (seen (make-hash-table :test 'equal))
          (entries (make-hash-table :test 'equal)))
      (unless stations
        (user-error "No stations found for %s" query))
      (dolist (station stations)
        (let* ((name (or (gethash "name" station) "Unnamed"))
               (url (or (gethash "url_resolved" station)
                        (gethash "url" station)))
               (country (or (gethash "country" station) "?"))
               (codec (or (gethash "codec" station) ""))
               (bitrate (gethash "bitrate" station))
               (details (concat country
                                (when (and (stringp codec)
                                           (not (string-empty-p codec)))
                                  (format ", %s" codec))
                                (when (and (numberp bitrate) (> bitrate 0))
                                  (format " %dk" bitrate)))))
          (when (and (stringp url) (not (string-empty-p url)))
            (let ((base (format "%s — %s" name details))
                  (label nil)
                  (n 1))
              (setq label base)
              (while (gethash label seen)
                (setq n (1+ n)
                      label (format "%s (%d)" base n)))
              (puthash label t seen)
              (puthash label (cons url name) entries)
              (push label choices)))))
      (unless choices
        (user-error "No playable stations found for %s" query))
      (let* ((choice (completing-read "Station: " (nreverse choices) nil t))
             (entry (gethash choice entries)))
        (my/mpv--play-items (list (car entry)) nil (cdr entry))
        (setq my/mpv--last-url (car entry))))))

(defun my/mpv--audio-regexp ()
  "Return a regexp matching files with `my/mpv-audio-extensions'."
  (concat "\\.\\(?:"
          (mapconcat #'regexp-quote my/mpv-audio-extensions "\\|")
          "\\)\\'"))

(defun my/mpv--library-tracks (&optional refresh)
  "Return all audio tracks under `my/mpv-library-dir'.
The scan is cached; REFRESH forces a new scan."
  (when (or refresh
            (null my/mpv--library-cache)
            (not (equal (car my/mpv--library-cache) my/mpv-library-dir)))
    (unless (file-directory-p my/mpv-library-dir)
      (user-error "Music library not found: %s" my/mpv-library-dir))
    (let ((case-fold-search t))
      (setq my/mpv--library-cache
            (cons my/mpv-library-dir
                  (sort (directory-files-recursively
                         my/mpv-library-dir (my/mpv--audio-regexp))
                        #'string<)))))
  (cdr my/mpv--library-cache))

(defun my/mpv--library-albums (&optional refresh)
  "Return an alist of (ALBUM . TRACKS) for `my/mpv-library-dir'.
Each direct subdirectory containing audio files is an album; loose
files in the library root are grouped under \"[Loose tracks]\"."
  (let* ((tracks (my/mpv--library-tracks refresh))
         (root (file-name-as-directory (expand-file-name my/mpv-library-dir)))
         (albums (make-hash-table :test 'equal))
         (order nil))
    (dolist (file tracks)
      (let* ((rel (file-relative-name file root))
             (slash (string-search "/" rel)))
        (if slash
            (let ((name (substring rel 0 slash)))
              (unless (gethash name albums)
                (push name order))
              (push file (gethash name albums)))
          (unless (gethash "[Loose tracks]" albums)
            (push "[Loose tracks]" order))
          (push file (gethash "[Loose tracks]" albums)))))
    (mapcar (lambda (name)
              (cons name (sort (gethash name albums) #'string<)))
            (sort order #'string<))))

(defun my/mpv-play-nas-album (&optional shuffle)
  "Play an album from the NAS music library.
With a prefix argument SHUFFLE the album's tracks are shuffled."
  (interactive "P")
  (let ((choices nil)
        (entries (make-hash-table :test 'equal)))
    (dolist (album (my/mpv--library-albums))
      (let* ((name (car album))
             (tracks (cdr album))
             (choice (format "%s (%d tracks)" name (length tracks))))
        (puthash choice album entries)
        (push choice choices)))
    (unless choices
      (user-error "No albums found in %s" my/mpv-library-dir))
    (let* ((prompt (if shuffle "Shuffle album: " "Album: "))
           (choice (completing-read prompt (nreverse choices) nil t))
           (album (gethash choice entries)))
      (my/mpv--play-items (cdr album) (and shuffle t) (car album)))))

(defun my/mpv-play-nas-track ()
  "Play a single audio track from the NAS music library."
  (interactive)
  (let* ((tracks (my/mpv--library-tracks))
         (root (file-name-as-directory (expand-file-name my/mpv-library-dir)))
         (choices (mapcar (lambda (file) (file-relative-name file root)) tracks)))
    (unless choices
      (user-error "No tracks found in %s" my/mpv-library-dir))
    (let* ((choice (completing-read "Track: " choices nil t))
           (file (expand-file-name choice root)))
      (my/mpv--play-items (list file) nil choice))))

(defun my/mpv--christmas-p (file)
  "Return non-nil when FILE's path looks like Christmas music."
  (let ((case-fold-search t))
    (and (string-match-p
          (concat "christmas\\|xmas\\|\\bnoel\\b\\|jingle\\|santa\\|\\bholly\\b"
                  "\\|frosty\\|rudolph\\|weihnacht\\|silent[-_ ]night"
                  "\\|deck[-_ ]the[-_ ]halls")
          file)
         (not (string-match-p "feat[._ ]+noel\\b" file)))))

(defun my/mpv-play-christmas ()
  "Play all Christmas tracks from the NAS music library, shuffled."
  (interactive)
  (let ((tracks (cl-remove-if-not #'my/mpv--christmas-p
                                  (my/mpv--library-tracks))))
    (unless tracks
      (user-error "No Christmas tracks found in %s" my/mpv-library-dir))
    (my/mpv--play-items tracks t
                        (format "Christmas (%d tracks)" (length tracks)))))

(defun my/mpv--random-tracks (count)
  "Return COUNT distinct tracks chosen randomly from the NAS library."
  (let* ((tracks (my/mpv--library-tracks))
         (total (length tracks)))
    (when (<= total 0)
      (user-error "No tracks found in %s" my/mpv-library-dir))
    (let ((vec (vconcat tracks))
          (n (min count total)))
      (dotimes (i n)
        (let* ((j (+ i (random (- total i))))
               (tmp (aref vec i)))
          (aset vec i (aref vec j))
          (aset vec j tmp)))
      (let (chosen)
        (dotimes (i n)
          (push (aref vec i) chosen))
        (nreverse chosen)))))

(defun my/mpv-play-random (&optional count)
  "Play COUNT random tracks from the NAS music library, shuffled.
COUNT defaults to `my/mpv-random-count'.  With a prefix argument,
prompt for the number of tracks; a numeric prefix uses that number."
  (interactive "P")
  (let ((n (cond ((integerp count) count)
                 (count (read-number "Number of random tracks: "
                                     my/mpv-random-count))
                 (t my/mpv-random-count))))
    (when (<= n 0)
      (user-error "Number of tracks must be positive"))
    (let ((tracks (my/mpv--random-tracks n)))
      (unless tracks
        (user-error "No tracks found in %s" my/mpv-library-dir))
      (my/mpv--play-items tracks t
                          (format "Random mix (%d tracks)" (length tracks))))))

(defun my/mpv-play-directory (directory &optional shuffle)
  "Play all audio files under DIRECTORY.
With a prefix argument SHUFFLE the tracks are shuffled."
  (interactive
   (list (read-directory-name "Directory: " my/mpv-library-dir)
         current-prefix-arg))
  (let ((case-fold-search t))
    (let ((files (sort (directory-files-recursively
                        (expand-file-name directory)
                        (my/mpv--audio-regexp))
                       #'string<)))
      (my/mpv--play-items files (and shuffle t)
                          (file-name-nondirectory
                           (directory-file-name (expand-file-name directory)))))))

(defun my/mpv-refresh-library ()
  "Rescan the NAS music library and report its size."
  (interactive)
  (let ((tracks (my/mpv--library-tracks t)))
    (message "mpv library: %d tracks in %d albums"
             (length tracks) (length (my/mpv--library-albums)))))

;;
;; -> mpv-player: playback controls
;;
(defun my/mpv-toggle-pause ()
  "Pause or resume mpv playback."
  (interactive)
  (my/mpv--require-running)
  (when (my/mpv--get "idle-active")
    (user-error "mpv is idle"))
  (if (my/mpv--get "pause")
      (progn
        (my/mpv--command "set_property" "pause" (my/mpv--bool nil))
        (message "mpv ▶ Playing"))
    (my/mpv--command "set_property" "pause" (my/mpv--bool t))
    (message "mpv ⏸ Paused"))
  (my/mpv--panel-redraw))

(defun my/mpv-stop ()
  "Stop mpv playback."
  (interactive)
  (my/mpv--require-running)
  (my/mpv--command "stop")
  (my/mpv--panel-redraw)
  (message "mpv stopped"))

(defun my/mpv-next ()
  "Play the next entry in the mpv playlist."
  (interactive)
  (my/mpv--require-running)
  (my/mpv--command "playlist-next")
  (my/mpv--panel-redraw)
  (message "mpv next"))

(defun my/mpv-prev ()
  "Play the previous entry in the mpv playlist."
  (interactive)
  (my/mpv--require-running)
  (my/mpv--command "playlist-prev")
  (my/mpv--panel-redraw)
  (message "mpv previous"))

(defun my/mpv--adjust-volume (delta)
  "Adjust mpv volume by DELTA percentage points."
  (my/mpv--require-running)
  (let* ((current (or (my/mpv--get "volume") 100))
         (new (max 0 (min 100 (+ current delta)))))
    (my/mpv--command "set_property" "volume" new)
    (my/mpv--panel-redraw)
    (message "mpv volume: %d%%" (round new))))

(defun my/mpv-volume-up ()
  "Increase mpv volume by `my/mpv-volume-step' percent."
  (interactive)
  (my/mpv--adjust-volume my/mpv-volume-step))

(defun my/mpv-volume-down ()
  "Decrease mpv volume by `my/mpv-volume-step' percent."
  (interactive)
  (my/mpv--adjust-volume (- my/mpv-volume-step)))

(defun my/mpv-toggle-mute ()
  "Toggle mpv audio mute."
  (interactive)
  (my/mpv--require-running)
  (let ((muted (my/mpv--get "mute")))
    (my/mpv--command "set_property" "mute" (my/mpv--bool (not muted)))
    (my/mpv--panel-redraw)
    (message "mpv %s" (if muted "unmuted" "muted"))))

(defun my/mpv-cycle-repeat ()
  "Cycle mpv repeat mode: off, all (playlist), one (current track)."
  (interactive)
  (my/mpv--require-running)
  (let ((next (pcase (my/mpv--repeat-mode)
                ('off 'all)
                ('all 'one)
                (_ 'off))))
    (pcase next
      ('off
       (my/mpv--command "set_property" "loop-file" "no")
       (my/mpv--command "set_property" "loop-playlist" "no"))
      ('all
       (my/mpv--command "set_property" "loop-file" "no")
       (my/mpv--command "set_property" "loop-playlist" "inf"))
      ('one
       (my/mpv--command "set_property" "loop-playlist" "no")
       (my/mpv--command "set_property" "loop-file" "inf")))
    (my/mpv--panel-redraw)
    (message "mpv repeat: %s"
             (pcase next
               ('off "off")
               ('all "all (playlist)")
               ('one "one (current track)")))))

(defun my/mpv--seek (delta)
  "Seek mpv playback by DELTA seconds."
  (my/mpv--require-running)
  (my/mpv--command "seek" delta "relative")
  (my/mpv--panel-redraw)
  (message "mpv seek %s%ds" (if (> delta 0) "+" "") delta))

(defun my/mpv-seek-forward ()
  "Seek forward ten seconds."
  (interactive)
  (my/mpv--seek 10))

(defun my/mpv-seek-backward ()
  "Seek backward ten seconds."
  (interactive)
  (my/mpv--seek -10))

(defun my/mpv-status ()
  "Show mpv playback status in the echo area."
  (interactive)
  (if (not (my/mpv--running-p))
      (message "mpv: not running")
    (let* ((state (my/mpv--state))
           (idle (plist-get state :idle))
           (paused (plist-get state :pause))
           (volume (plist-get state :volume))
           (mute (plist-get state :mute))
           (pos (plist-get state :time-pos))
           (dur (plist-get state :duration))
           (pl-pos (plist-get state :playlist-pos))
           (pl-count (plist-get state :playlist-count))
           (parts nil))
      (when (and (not idle) (numberp pos) (numberp dur))
        (push (format "%s / %s" (my/mpv--format-time pos)
                      (my/mpv--format-time dur))
              parts))
      (when (and (not idle) (null dur))
        (push "live" parts))
      (when (numberp volume)
        (push (format "vol %d%%%s" (round volume) (if mute " muted" "")) parts))
      (when (and (not idle) pl-count (> pl-count 0))
        (push (format "%d/%d" (1+ (or pl-pos 0)) pl-count) parts))
      (let ((repeat (my/mpv--repeat-mode state)))
        (unless (eq repeat 'off)
          (push (format "repeat %s" repeat) parts)))
      (message "mpv %s%s%s"
               (cond (idle "stopped") (paused "paused") (t "playing"))
               (if idle "" (format ": %s"
                                   (or (my/mpv--state-title state) "?")))
               (if parts
                   (concat "  [" (string-join (nreverse parts) " · ") "]")
                 "")))))

;;
;; -> mpv-player: control panel
;;
(defvar my/mpv-panel-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "SPC") #'my/mpv-toggle-pause)
    (define-key map (kbd "RET") #'my/mpv-play-playlist-entry)
    (define-key map (kbd "n") #'my/mpv-next)
    (define-key map (kbd "p") #'my/mpv-prev)
    (define-key map (kbd "x") #'my/mpv-stop)
    (define-key map (kbd "f") #'my/mpv-seek-forward)
    (define-key map (kbd "b") #'my/mpv-seek-backward)
    (define-key map (kbd "+") #'my/mpv-volume-up)
    (define-key map (kbd "-") #'my/mpv-volume-down)
    (define-key map (kbd "m") #'my/mpv-toggle-mute)
    (define-key map (kbd "e") #'my/mpv-cycle-repeat)
    (define-key map (kbd "r") #'my/mpv-play-station)
    (define-key map (kbd "R") #'my/mpv-search-station)
    (define-key map (kbd "u") #'my/mpv-play-url)
    (define-key map (kbd "a") #'my/mpv-play-nas-album)
    (define-key map (kbd "A")
      (lambda () (interactive) (my/mpv-play-nas-album '(4))))
    (define-key map (kbd "t") #'my/mpv-play-nas-track)
    (define-key map (kbd "c") #'my/mpv-play-christmas)
    (define-key map (kbd "z") #'my/mpv-play-random)
    (define-key map (kbd "d") #'my/mpv-play-directory)
    (define-key map (kbd "L") #'my/mpv-refresh-library)
    (define-key map (kbd "s") #'my/mpv-status)
    (define-key map (kbd "l") #'my/mpv-panel)
    (define-key map (kbd "?") #'my/mpv-menu)
    (define-key map (kbd "g") #'my/mpv-panel-refresh)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `my/mpv-panel-mode'.")

(define-derived-mode my/mpv-panel-mode special-mode "mpv"
  "Major mode for the mpv control panel.
\\{my/mpv-panel-mode-map}"
  (setq-local revert-buffer-function
              (lambda (_ignore-auto _noconfirm) (my/mpv-panel-refresh)))
  (add-hook 'kill-buffer-hook #'my/mpv--panel-cancel-timer nil t))

(defun my/mpv-panel-refresh ()
  "Refresh the mpv control panel."
  (interactive)
  (my/mpv--panel-redraw))

(defun my/mpv-panel ()
  "Open or focus the mpv control panel."
  (interactive)
  (let ((buf (get-buffer-create my/mpv-panel-buffer-name)))
    (with-current-buffer buf
      (unless (derived-mode-p 'my/mpv-panel-mode)
        (my/mpv-panel-mode))
      (my/mpv--panel-ensure-timer)
      (let ((inhibit-read-only t)
            (state (and (my/mpv--running-p) (my/mpv--state))))
        (erase-buffer)
        (insert (my/mpv--panel-content state))
        (goto-char (point-min))))
    (pop-to-buffer buf)))

(defun my/mpv--playlist-index-at-point ()
  "Return the zero-based playlist index at point, or nil."
  (or (get-text-property (point) 'my/mpv-playlist-index)
      (get-text-property (line-beginning-position) 'my/mpv-playlist-index)))

(defun my/mpv-play-playlist-entry (&optional index)
  "Play the playlist entry at point, or the zero-based INDEX."
  (interactive)
  (my/mpv--require-running)
  (let ((idx (or index (my/mpv--playlist-index-at-point))))
    (unless (integerp idx)
      (user-error "No playlist entry at point"))
    (let* ((pos (my/mpv--get "playlist-pos"))
           (same (and (integerp pos) (eql pos idx)))
           (entries (my/mpv--playlist-entries
                     (list :playlist (my/mpv--get "playlist"))))
           (entry (nth idx entries))
           (label (if entry
                      (my/mpv--playlist-entry-label entry)
                    (format "entry %d" (1+ idx)))))
      (my/mpv--command "set_property" "pause" (my/mpv--bool nil))
      (unless same
        (my/mpv--command "set_property" "playlist-pos" idx)
        (setq my/mpv--last-label label))
      (my/mpv--panel-redraw)
      (message "mpv ▶ %s" label))))

(defun my/mpv-playlist ()
  "Open or focus the mpv panel, where the playlist is shown."
  (interactive)
  (my/mpv-panel))

(unless noninteractive
  (require 'transient)

  (transient-define-prefix my/mpv-menu ()
    "mpv — internet radio and NAS music."
    [["Playback"
      ("SPC" "play/pause" my/mpv-toggle-pause)
      ("n"   "next" my/mpv-next)
      ("p"   "previous" my/mpv-prev)
      ("x"   "stop" my/mpv-stop)
      ("f"   "seek +10s" my/mpv-seek-forward)
      ("b"   "seek -10s" my/mpv-seek-backward)
      ("+"   "volume up" my/mpv-volume-up)
      ("-"   "volume down" my/mpv-volume-down)
      ("m"   "mute/unmute" my/mpv-toggle-mute)
      ("e"   "cycle repeat" my/mpv-cycle-repeat)]
     ["Radio"
      ("r" "play station…" my/mpv-play-station)
      ("R" "search Radio Browser…" my/mpv-search-station)
      ("u" "play URL…" my/mpv-play-url)]
     ["NAS collection"
      ("a" "play album…" my/mpv-play-nas-album)
      ("A" "shuffle album…"
       (lambda () (interactive) (my/mpv-play-nas-album '(4))))
      ("t" "play track…" my/mpv-play-nas-track)
      ("c" "play Christmas music" my/mpv-play-christmas)
      ("z" "play random songs" my/mpv-play-random)
      ("d" "play directory…" my/mpv-play-directory)]
     ["Panel"
      ("l" "open player panel" my/mpv-panel)
      ("s" "show status" my/mpv-status)
      ("L" "rescan NAS library" my/mpv-refresh-library)]])

  (define-key my-overrides-mode-map (kbd "C-c x") #'my/mpv-menu))
