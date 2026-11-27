;;; conf-worktrees.el --- Worktree overview with agent-shell buffers -*- lexical-binding: t; -*-
;;; Commentary:
;;
;; `conf/agent-shell-worktrees' spawns a buffer listing every git
;; worktree of the current repository, most recently active first,
;; with the agent-shell buffers running in each worktree underneath
;; (listed like `agent-shell-list-and-select-project', most recently
;; used first).
;;
;; In the overview buffer, RET on a shell line switches to that
;; agent shell, RET on a worktree line opens magit status there,
;; and g refreshes.
;;
;;; Code:

(require 'magit)
(require 'map)
(require 'subr-x)

(defvar agent-shell--state)             ; agent-shell internal, from conf-agent-shell.el

(defvar conf-worktrees-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "RET") #'conf-worktrees-visit)
    (define-key map "g" #'conf-worktrees-refresh)
    map)
  "Keymap for `conf-worktrees-mode'.")

(define-derived-mode conf-worktrees-mode special-mode "Worktrees"
  "Major mode for worktree overview buffers.

\\{conf-worktrees-mode-map}"
  (setq buffer-read-only t)
  (setq truncate-lines t))

(defvar-local conf-worktrees--repo-root nil
  "Main worktree path of the repository shown in this buffer.")

(defvar-local conf-worktrees--current-dir nil
  "Worktree containing the directory the command was invoked from.")

(defun conf--worktrees--branch-name (wt)
  "Return a display branch name for `magit-list-worktrees' entry WT."
  (let ((branch (nth 2 wt)))
    (cond ((and branch (string-prefix-p "refs/heads/" branch))
           (substring branch (length "refs/heads/")))
          (branch branch)
          ((nth 4 wt) "detached")
          (t "HEAD"))))

(defun conf--worktrees--git-time (path)
  "Return the most recent git-side activity time in worktree PATH.

Considers the HEAD committer date and the mtime of the HEAD file in
the worktree's gitdir (bumped only on checkout/branch switch), as a
float epoch.  The index file is deliberately ignored: `git status'
refreshes and rewrites it on every run, so its mtime says nothing
about actual work."
  (let* ((default-directory (file-name-as-directory path))
         (commit (magit-git-string "log" "-1" "--format=%ct"))
         (gitdir (magit-git-string "rev-parse" "--absolute-git-dir"))
         (best (if (and commit (string-match-p "\\`[0-9]+\\'" commit))
                   (string-to-number commit)
                 0)))
    (when gitdir
      (when-let* ((attr (file-attributes (expand-file-name "HEAD" gitdir))))
        (setq best (max best (float-time (file-attribute-modification-time attr))))))
    best))

(defun conf--worktrees--entries ()
  "Return worktree entries for `conf-worktrees--repo-root'.

Each entry is a plist with :path, :branch and :time (float epoch of
the worktree's most recent git activity: HEAD commit date or branch
checkout in its gitdir).  Prunable or deleted worktrees are skipped.

Git metadata can hold several registrations for the same path
(stale duplicates from re-adding a worktree in place, each with a
different branch); only the one whose commit matches the directory's
actual HEAD is kept, so each path appears once."
  (let* ((default-directory (file-name-as-directory conf-worktrees--repo-root))
         (wts (magit-list-worktrees))
         (by-path (make-hash-table :test 'equal)))
    (dolist (wt wts)
      (let ((path (directory-file-name (expand-file-name (nth 0 wt)))))
        (unless (or (nth 6 wt)          ; prunable
                    (not (file-directory-p path)))
          (let ((head (let ((default-directory (file-name-as-directory path)))
                        (magit-rev-parse "HEAD"))))
            (when (or (null (gethash path by-path))
                      (equal (nth 1 wt) head))
              (puthash path (list :path path
                                  :branch (conf--worktrees--branch-name wt)
                                  :time 0.0)
                       by-path))))))
    (dolist (path (hash-table-keys by-path))
      (plist-put (gethash path by-path) :time (conf--worktrees--git-time path)))
    (hash-table-values by-path)))

(defun conf--worktrees--matching-worktree (dir paths)
  "Return the longest worktree path in PATHS containing DIR, or nil."
  (let ((dir (file-name-as-directory (expand-file-name dir)))
        best)
    (dolist (p paths)
      (when (and (string-prefix-p (file-name-as-directory (expand-file-name p)) dir)
                 (or (null best) (> (length p) (length best))))
        (setq best p)))
    best))

(defun conf--worktrees--shells-by-worktree (paths all-shells)
  "Return an alist (PATH . SHELLS) for worktree PATHS.

SHELLS are the agent-shell buffers whose `default-directory' is
under PATH, in the recency order of ALL-SHELLS (a list of buffers
as returned by `agent-shell-buffers')."
  (let ((by-wt (mapcar (lambda (p) (cons p nil)) paths)))
    (dolist (buf all-shells)
      (when-let* ((wt (conf--worktrees--matching-worktree
                       (expand-file-name (buffer-local-value 'default-directory buf))
                       paths)))
        (setf (cdr (assoc wt by-wt))
              (append (cdr (assoc wt by-wt)) (list buf)))))
    by-wt))

(defun conf--worktrees--collect ()
  "Return worktree entries for the current overview, most recent first.

Each entry is a plist with :path, :branch, :time (float epoch of the
worktree's most recent activity; live agent shells do not affect it)
and :shells (agent-shell buffers in that worktree, most recently used
first)."
  (let* ((entries (conf--worktrees--entries))
         (paths (mapcar (lambda (e) (plist-get e :path)) entries))
         (all-shells (agent-shell-buffers))
         (by-wt (conf--worktrees--shells-by-worktree paths all-shells)))
    (dolist (e entries)
      (plist-put e :shells (cdr (assoc (plist-get e :path) by-wt))))
    (sort entries
          (lambda (a b)
            (> (plist-get a :time) (plist-get b :time))))))

(defun conf--worktrees--shell-line (buf name-width)
  "Return a propertized display line for agent-shell buffer BUF.

The buffer name is padded to NAME-WIDTH columns so that the titles
align across the worktree's shells."
  (with-current-buffer buf
    (let* ((name (buffer-name buf))
           (title (string-trim (or (map-nested-elt agent-shell--state '(:session :title))
                                   "")))
           (title (if (> (length title) 60)
                      (concat (substring title 0 57) "...")
                    title)))
      (format "%s %s%s%s"
              (agent-shell--status-propertized (agent-shell-status))
              (propertize name 'face 'font-lock-function-name-face)
              (make-string (max 0 (- name-width (length name))) ?\s)
              (if (string-empty-p title)
                  ""
                (concat "  " (propertize title 'face '(:foreground "gray70"))))))))

(defun conf-worktrees-refresh ()
  "Rebuild the worktree overview in the current buffer.

Point keeps its line and column across the refresh."
  (interactive)
  (let ((inhibit-read-only t)
        (line (line-number-at-pos))
        (col (- (point) (line-beginning-position))))
    (erase-buffer)
    (let ((entries (conf--worktrees--collect)))
      (insert (propertize (format "Worktrees of %s\n"
                                  (abbreviate-file-name conf-worktrees--repo-root))
                          'face 'bold))
      (insert (propertize "RET: visit · g: refresh · q: quit\n\n" 'face 'shadow))
      (if (null entries)
          (insert "No worktrees found.\n")
        (dolist (entry entries)
          (let* ((path (plist-get entry :path))
                 (current (and conf-worktrees--current-dir
                               (string-prefix-p
                                (file-name-as-directory path)
                                (file-name-as-directory (expand-file-name conf-worktrees--current-dir)))))
                 (start (point)))
            (insert (format "%s %s  %s  %s\n"
                            (if current (propertize "▶" 'face 'success) " ")
                            (propertize (abbreviate-file-name path) 'face 'bold)
                            (propertize (format "(%s)" (plist-get entry :branch))
                                        'face 'font-lock-type-face)
                            (propertize (conf--agent-shell--relative-time
                                         (format-time-string
                                          "%Y-%m-%dT%H:%M:%S"
                                          (seconds-to-time (plist-get entry :time))))
                                        'face '(:foreground "cyan"))))
            (put-text-property start (1- (point)) 'conf-worktrees--item
                               (list 'worktree path))
            (if (null (plist-get entry :shells))
                (insert "  (no agent shells)\n")
              (let* ((shells (plist-get entry :shells))
                     (name-width (apply #'max 0 (mapcar (lambda (b) (length (buffer-name b)))
                                                        shells))))
                (dolist (buf shells)
                  (let ((s (point)))
                    (insert "  " (conf--worktrees--shell-line buf name-width) "\n")
                    (put-text-property s (1- (point)) 'conf-worktrees--item
                                       (list 'shell buf)))))))))
    ;; Keep point at the same line and column.
    (goto-char (point-min))
    (forward-line (1- (min line (line-number-at-pos (point-max)))))
    (move-to-column col))))

(defun conf-worktrees-visit ()
  "Visit the item at point.

On an agent-shell line, switch to that shell (like
`agent-shell-list-and-select-project').  On a worktree line, open
magit status in that worktree."
  (interactive)
  (when-let* ((item (get-text-property (point) 'conf-worktrees--item)))
    (pcase (car item)
      ('shell
       (let* ((buf (cadr item))
              (text (agent-shell--context :shell-buffer buf)))
         (agent-shell--display-buffer buf)
         (when text
           (agent-shell--insert-to-shell-buffer :text text :shell-buffer buf))))
      ('worktree
       (magit-status-setup-buffer (cadr item))))))

;;;###autoload
(defun conf/agent-shell-worktrees ()
  "Show the git worktrees of the current repository in a dedicated buffer.

The current working git directory determines the repository.
Worktrees are sorted by most recent git activity first (last commit
or branch checkout in the worktree), and each worktree lists its
agent-shell buffers, most recently used first.

In the overview buffer, \\<conf-worktrees-mode-map>\\[conf-worktrees-visit]
switches to the agent shell at point (or opens magit status on a
worktree line) and \\[conf-worktrees-refresh] refreshes."
  (interactive)
  (let* ((cur (magit-toplevel))
         (repo (when cur
                 (let ((default-directory cur))
                   (car (car (magit-list-worktrees))))))) ; main worktree
    (unless repo
      (user-error "Not in a git repository"))
    (let* ((name (file-name-nondirectory (directory-file-name (expand-file-name repo))))
           (buf (get-buffer-create (format "*Worktrees: %s*" name))))
      (with-current-buffer buf
        (unless (derived-mode-p 'conf-worktrees-mode)
          (conf-worktrees-mode))
        (setq conf-worktrees--repo-root (directory-file-name (expand-file-name repo))
              conf-worktrees--current-dir (directory-file-name (expand-file-name cur)))
        (conf-worktrees-refresh))
      (pop-to-buffer buf)
      buf)))

(provide 'conf-worktrees)
;;; conf-worktrees.el ends here
