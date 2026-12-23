;;; git-tools.el --- Some git tools and workflows -*- lexical-binding: t -*-
;;
;; Copyright (C) 2025 Todd Ornett
;;
;; Author: Todd Ornett <toddgh@acquirus.com>
;; Maintainer: Todd Ornett <toddgh@acquirus.com>
;; Created: April 02, 2025
;; Modified: December 3, 2026
;; Version: 0.0.1
;; Keywords: vc tools convenience files
;; Package-Requires: ((emacs "29.1"))
;; Homepage: https://github.com/toddaornett/dotconfig
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; This package provides some git tools and workflows.
;;
;;; Code:

(require 'magit)
(require 'vc-git)
(require 'subr-x)
(require 'json)

;; Keep `user-full-name'/`user-mail-address' in sync with the current
;; repo's git config (falling back to Emacs' original values outside
;; a repo).  This matters because a few things read those variables
;; directly and need per-repo values, not one global identity:
;;   - the `emacs-lisp-mode' `__package' yasnippet template, which
;;     stamps `(user-full-name)'/`(user-email)' into Author/Maintainer
;;     and copyright header lines when scaffolding a new elisp file
;;   - `insert-random-uuid-into-buffer.el', which reads `(user-full-name)'
;; See `git-tools-set-user-from-git-or-default', added below to the
;; relevant hooks.

;; Save Emacs' original identity
(defvar git-tools-original-user-full-name user-full-name)
(defvar git-tools-original-user-mail-address user-mail-address)

;; Cache: (ROOT . (NAME . EMAIL))
(defvar git-tools-git-identity-cache (make-hash-table :test #'equal))

(defgroup git-tools nil
  "Git tools and workflows."
  :group 'tools)

(defcustom git-tools-review-home
  (or (getenv "GIT_TOOLS_REVIEW_HOME") "~/code-review")
  "Base directory for parallel code-review clones.
Each review repository is cloned to HOME/OWNER/REPO, derived from
the origin remote URL of the repository under review, so different
repositories can be reviewed in parallel without sharing a working
tree.  The clone is created on demand by
`git-tools-review-directory' and `git-tools-review-start', and the
source repository's project/user git settings (local config, hooks,
`info/exclude') are copied into it; see
`git-tools--copy-review-repo-settings'.  Set from the
GIT_TOOLS_REVIEW_HOME environment variable when present."
  :type 'directory
  :group 'git-tools)

(defcustom git-tools-worktree-home
  (getenv "GIT_TOOLS_WORKTREE_HOME")
  "Base directory for worktrees made by `git-tools-worktree-create'.
When nil or empty, use a `worktree' directory next to the main
worktree of the repository, e.g. ~/dev/worktree for ~/dev/MyProjects.
Each worktree is created at BASE/REPO/BRANCH, where any `/' in
BRANCH is replaced with `-'.  Set from the GIT_TOOLS_WORKTREE_HOME
environment variable when present."
  :type '(choice (const :tag "Sibling `worktree' directory" nil)
           directory)
  :group 'git-tools)

(defcustom git-tools-worktree-init-submodules t
  "Non-nil means initialize submodules in new worktrees.
`git-tools-worktree-create' does this for each worktree it makes."
  :type 'boolean
  :group 'git-tools)

(defcustom git-tools-last-repository nil
  "Git repository used by the last worktree or JIRA branch operation.
Set by `git-tools-resolve-repository', which the worktree commands and
`jira-todo-fetch' use, so a command started from a buffer outside any
project repository, such as an org tasks file, operates on the
repository last worked in.  Add this variable to
`savehist-additional-variables' to keep it across sessions."
  :type '(choice (const :tag "None" nil) directory)
  :group 'git-tools)

(defun git-tools--project-root ()
  "Return the root directory of the current git project, or nil if none.
Delegates to `magit-toplevel', which also handles worktrees and
submodules correctly."
  (when-let* ((root (magit-toplevel)))
    (file-name-as-directory root)))

;;;###autoload
(defun git-tools-project-name (&optional path)
  "Return the git repo directory containing specified PATH.
If PATH is nil, use `default-directory'.  When called interactively,
prompt for a directory and print the project name."
  (interactive (list (read-directory-name "Directory: " default-directory)))
  (let* ((target-path (or path default-directory))
          (clean-path (string-trim target-path))
          ;; Find the actual git root if a random file/folder was passed
          (true-root (or (vc-git-root clean-path)
                       (if (file-directory-p clean-path) clean-path (file-name-directory clean-path))))
          (root-dir (directory-file-name true-root))
          (basename (file-name-nondirectory root-dir))
          (result (if (string-suffix-p ".git" basename t)
                    (file-name-sans-extension basename)
                    (if (string-prefix-p ".git" basename)
                      (file-name-nondirectory (directory-file-name (file-name-directory root-dir)))
                      basename))))
    (when (called-interactively-p 'interactive)
      (message "Git working directory: %s" result))
    result))

(defun git-tools--project-relative-path (root)
  "The function gets the ROOT path relative to a natural base.

If ROOT is under the user's home directory, the base is `~', so the
result includes everything between the home directory and ROOT — e.g.
\"dev/MyProjects\" for ~/dev/MyProjects, or just \"MyProjects\" for ~/MyProjects,
or \"\" if ROOT is the home directory itself.

Otherwise, the base is `/', so the result is ROOT's absolute path with
the leading slash stripped — e.g. \"opt/repos/MyProjects\" for
/opt/repos/MyProjects."
  (let* ((root (directory-file-name (expand-file-name root)))
          (home (directory-file-name (expand-file-name "~"))))
    (cond
      ((string= root home) "")
      ((string-prefix-p (concat home "/") root)
        (substring root (1+ (length home))))
      (t (string-remove-prefix "/" root)))))

(defun git-tools--project-files (root)
  "Return absolute paths of all files tracked by git in repo ROOT.
Backed by `git ls-files' so it works without projectile or a
`project.el' backend that indexes the tree."
  (let ((default-directory root))
    (mapcar (lambda (f) (expand-file-name f root))
      (git-tools--nonempty-lines
        (shell-command-to-string "git ls-files")))))

(defun git-tools-git-config-value (key)
  "Return git config value for KEY in current repo, or nil."
  (when (and (not (file-remote-p default-directory))
          (locate-dominating-file default-directory ".git"))
    (let ((default-directory
            (locate-dominating-file default-directory ".git")))
      (condition-case nil
        (car (process-lines "git" "config" "--get" key))
        (error nil)))))

(defun git-tools-git-identity-for-root (root)
  "Return (NAME . EMAIL) for git repo ROOT, using cache."
  (or (gethash root git-tools-git-identity-cache)
    (let ((name  (git-tools-git-config-value "user.name"))
           (email (git-tools-git-config-value "user.email")))
      (let ((pair (cons name email)))
        (puthash root pair git-tools-git-identity-cache)
        pair))))

(defun git-tools-set-user-from-git-or-default ()
  "Set user identity from git config, or fall back to original values."
  (let ((root (and (not (file-remote-p default-directory))
                (locate-dominating-file default-directory ".git"))))
    (if root
      (pcase-let ((`(,name . ,email)
                    (git-tools-git-identity-for-root root)))
        (setq user-full-name (or name git-tools-original-user-full-name)
          user-mail-address (or email git-tools-original-user-mail-address)))
      ;; Not in a repo → restore defaults
      (setq user-full-name git-tools-original-user-full-name
        user-mail-address git-tools-original-user-mail-address))))

;; Update when opening files
(add-hook 'find-file-hook #'git-tools-set-user-from-git-or-default)

;; Refresh identity after switching projects with built-in `project.el'.
(defun git-tools--after-project-switch (&rest _)
  "Refresh git user identity after `project-switch-project'."
  (git-tools-set-user-from-git-or-default))

(advice-add 'project-switch-project :after #'git-tools--after-project-switch)

(defun git-tools-remote-origin-url ()
  "Return HTTPS URL derived from git remote origin."
  (when-let* ((default-directory (locate-dominating-file default-directory ".git"))
               (remote (string-trim
                         (shell-command-to-string
                           "git config --get remote.origin.url"))))
    (setq remote
      (cond
        ((string-match "\\`git@\\([^:]+\\):\\(.+\\)\\'" remote)
          (format "https://%s/%s"
            (match-string 1 remote)
            (match-string 2 remote)))
        (remote)))
    (replace-regexp-in-string "\\.git\\'" "" remote)))

(defvar git-tools-project-directory nil
  "Cached fallback git project directory.
Used by `git-tools-branch-create-from-main' when its DIR
argument (or `default-directory') is not inside a git
repository.  Set interactively the first time a prompt is
needed, and reused for the remainder of the Emacs session.")

(defun git-tools--git-repo-p (dir)
  "Return non-nil if DIR is inside a git repository."
  (let ((default-directory (file-name-as-directory dir)))
    (magit-toplevel)))

(defun git-tools--ensure-project-directory (dir)
  "Return a git repository directory derived from DIR.
DIR defaults to `default-directory' when nil.  If the
resulting directory is not inside a git repository, fall back
to `git-tools-project-directory' if that is still valid, or
else prompt for a directory via `read-directory-name' and
cache the answer in `git-tools-project-directory' for later
calls in this session."
  (let ((candidate (or dir default-directory)))
    (cond
      ((git-tools--git-repo-p candidate) candidate)
      ((and git-tools-project-directory
         (git-tools--git-repo-p git-tools-project-directory))
        git-tools-project-directory)
      (t
        (let ((chosen (read-directory-name
                        "Select git project directory: " nil nil t)))
          (unless (git-tools--git-repo-p chosen)
            (user-error "%s is not a git repository" chosen))
          (setq git-tools-project-directory chosen)
          chosen)))))

;;;###autoload
(defun git-tools-current-branch-name (&optional dir)
  "Return the current branch name for the repository in DIR (or current directory).
Return nil if DIR is not inside a git repository, if git is not
available, or if the repository is in a detached HEAD state.
When called interactively, also display the result in the echo area."
  (interactive)
  (let* ((default-directory (or dir default-directory))
          (git (executable-find "git"))
          (branch (when git
                    (with-temp-buffer
                      (if (zerop (call-process git nil t nil
                                   "rev-parse" "--abbrev-ref" "HEAD"))
                        (let ((b (string-trim (buffer-string))))
                          (if (or (string-empty-p b)
                                (string= b "HEAD"))
                            nil
                            b))
                        nil)))))
    (when (called-interactively-p 'interactive)
      (message (if branch
                 (format "Current branch: %s" branch)
                 "Not on a branch (detached HEAD or not a git repo)")))
    branch))

;;;###autoload
(defun git-tools-main-branch-name (&optional dir)
  "Return the main branch name for the repository in DIR (or current directory).
Tries several names or falls back to the default branch from git symbolic-ref.
When called interactively, also display the result in the echo area."
  (interactive)
  (let* ((default-directory (or dir default-directory))
          (branch (cond
                    ((magit-branch-p "main") "main")
                    ((magit-branch-p "master") "master")
                    ((magit-branch-p "develop") "develop")
                    ((magit-branch-p "trunk") "trunk")
                    (t (condition-case nil
                         (string-trim
                           (shell-command-to-string "git symbolic-ref refs/remotes/origin/HEAD | sed 's@^refs/remotes/origin/@@'"))
                         (error nil))))))
    (when (called-interactively-p 'interactive)
      (message (if branch
                 (format "Main branch: %s" branch)
                 "No main branch found")))
    branch))

;;;###autoload
(defun git-tools-commits-ahead-of-main (&optional dir branch)
  "Return how many commits BRANCH is ahead of the main branch in DIR.
DIR defaults to `default-directory'.  BRANCH defaults to the current
branch in DIR.  The comparison base is `git-tools-main-branch-name'
\(typically `main' or `master').
Return 0 if BRANCH is the main branch, or if the count cannot be
determined.
When called interactively, also display the result in the echo area."
  (interactive)
  (let* ((default-directory (file-name-as-directory
                              (or dir default-directory)))
          (main (git-tools-main-branch-name default-directory))
          (branch (or branch
                    (git-tools-current-branch-name default-directory)))
          (git (executable-find "git"))
          (count
            (cond
              ((not (and git main branch)) nil)
              ((string= main branch) 0)
              (t
                (with-temp-buffer
                  (when (zerop (call-process git nil t nil
                                 "rev-list" "--count"
                                 (format "%s..%s" main branch)))
                    (string-to-number (string-trim (buffer-string)))))))))
    (when (called-interactively-p 'interactive)
      (cond
        ((and count main branch)
          (message "%s is %d commit%s ahead of %s"
            branch count (if (= count 1) "" "s") main))
        (t
          (message "Could not determine commits ahead of main"))))
    (or count 0)))

;;;###autoload
(defun git-tools-branch-p (branch &optional dir)
  "Return non-nil if BRANCH exists in DIR.
DIR defaults to `default-directory'.  Matches a local branch or
the corresponding origin remote-tracking branch."
  (let ((default-directory (file-name-as-directory
                             (or dir default-directory))))
    (or (magit-branch-p branch)
      (magit-branch-p (concat "origin/" branch)))))

(defun git-tools-normalize-branch-name (branch)
  "Return BRANCH with every `_-' sequence collapsed to `_'.

Branch names built by joining a ticket key and a summary with `_'
keep a leading `-' from the summary when it begins with a
non-alphanumeric character, as bracketed ticket prefixes do
\(\"[ENG-1234] Fix thing\" yields \"ENG-1234_-fix-thing\").
Collapsing the `_-' run gives \"ENG-1234_fix-thing\".  BRANCH is
otherwise returned unchanged."
  (replace-regexp-in-string "_-" "_" branch))

;;;###autoload
(defun git-tools-branch-create-from-main (branch &optional dir)
  "Create BRANCH with starting point at main for repo in DIR.
DIR defaults to `default-directory' when nil.  If the
resulting directory is not a git repository, prompt for one
via `git-tools--ensure-project-directory' (see that function
for caching behavior).

BRANCH is passed through `git-tools-normalize-branch-name', so a
branch whose name carries a `_'-`-' run is created with `_'
separators instead.

If BRANCH already exists locally or as origin/BRANCH, do not
create it again; return nil after messaging.  Otherwise return
non-nil after creating and checking out BRANCH.

Signal a `user-error' if the repository has uncommitted or
unstaged changes.  Otherwise, update the local main branch
from \"origin\", create BRANCH from it, and check out BRANCH.
MAIN is set to track origin/MAIN first when it had no upstream,
and the new BRANCH is configured to track origin/BRANCH once
pushed (not origin/MAIN it was created from)."
  (interactive "sBranch name: ")
  (let* ((default-directory (git-tools--ensure-project-directory dir))
          (requested branch)
          (branch (git-tools-normalize-branch-name requested))
          (main-branch (git-tools-main-branch-name default-directory)))
    (unless main-branch
      (user-error "Could not determine main branch for repo in %s"
        default-directory))
    (cond
      ;; A branch created before normalization existed keeps the
      ;; requested spelling; skip it rather than create a second one.
      ((git-tools-branch-p requested default-directory)
        (message "Branch `%s' already exists; skipping create" requested)
        nil)
      ((git-tools-branch-p branch default-directory)
        (message "Branch `%s' already exists; skipping create" branch)
        nil)
      ((magit-anything-modified-p)
        (user-error
          "Repository is not clean; commit or stash changes first"))
      (t
        ;; Track origin/MAIN before pulling, so a repo whose main
        ;; branch never tracked origin still updates (and keeps
        ;; tracking origin afterwards).
        (git-tools--ensure-branch-tracks-origin
          default-directory main-branch t)
        (if (equal (magit-get-current-branch) main-branch)
          (magit-run-git "pull" "origin" main-branch)
          (magit-run-git "fetch" "origin"
            (format "%s:%s" main-branch main-branch)))
        (magit-run-git "checkout" "-b" branch main-branch)
        ;; The new branch tracks its own future origin/BRANCH,
        ;; not origin/MAIN it was created from.
        (git-tools--configure-new-branch-origin-tracking
          default-directory branch)
        (message "Created and checked out `%s' from `%s'"
          branch main-branch)
        t))))

;;;###autoload
(defun git-tools-empty-commit-message (&optional message dir)
  "Create an empty commit with MESSAGE for repo in DIR.
MESSAGE defaults to \"chore: trigger CI\" when nil or empty.
DIR defaults to `default-directory' when nil.  If the
resulting directory is not a git repository, prompt for one
via `git-tools--ensure-project-directory' (see that function
for caching behavior).

This does not require or check for a clean working tree, since
an empty commit records no tree changes regardless of what else
is going on in the repo."
  (interactive
    (list (read-string "Commit message: " nil nil "chore: trigger CI")))
  (let ((default-directory (git-tools--ensure-project-directory dir))
         (message (if (and message (not (string-empty-p (string-trim message))))
                    message
                    "chore: trigger CI")))
    (if (string-equal (magit-get-current-branch) (git-tools-main-branch-name))
      (message (format "Error - will not create empty message on %s branch" (git-tools-main-branch-name)))
      (magit-run-git "commit" "--allow-empty" "-m" message)
      (message "Created empty commit: %s" message))))

(defun git-tools-discard-unstaged-changes (&optional parent-dir force)
  "Discard all unstaged commits in git subdirectories under PARENT-DIR.

If PARENT-DIR is nil, defaults to `~/Projects'.  If FORCE is non-nil,
the function skips the confirmation prompt; otherwise, it asks for
confirmation for each repository with options: `y' (yes), `n' (no),
or `!' (yes to all remaining).  The results are displayed in the
`*Git Discarded Unstaged Changes*' buffer.  Untracked files and
staged changes are not affected."
  (interactive "P")
  (let* ((parent-dir (or parent-dir
                       (expand-file-name
                         (read-string (concat "Git discard unstaged changes in "
                                        "all sub-directories under path "
                                        "(default '~/Projects'): ")
                           nil
                           nil
                           "~/Projects"))))
          (default-directory (expand-file-name parent-dir))
          (dirs (directory-files default-directory nil "^[^.]" t)) ; Exclude . and ..
          (buffer (get-buffer-create "*Git Discarded Unstaged Changes*"))
          (discarded-dirs nil)
          (yes-to-all nil))
    (unless (file-directory-p default-directory)
      (error "Parent directory '%s' does not exist" default-directory))
    (dolist (dir dirs)
      (let ((full-path (expand-file-name dir default-directory)))
        (when (and (file-directory-p full-path)
                (not (file-symlink-p full-path))
                (file-exists-p (expand-file-name ".git" full-path)))
          (let ((status (shell-command-to-string
                          (format "cd %s && git status --porcelain" full-path))))
            (when (string-match-p "^.M" status)
              (let ((proceed
                      (or force
                        yes-to-all
                        (let ((response (read-string
                                          (format
                                            "Discard unstaged changes in %s? (y/n/!): "
                                            full-path))))
                          (cond
                            ((string= response "!") (setq yes-to-all t) t)
                            ((string-match-p "^[yY]" response) t)
                            (t nil))))))
                (when proceed
                  (let ((restore-result (shell-command
                                          (format "cd %s && git restore ." full-path))))
                    (if (= restore-result 0)
                      (setq discarded-dirs (cons dir discarded-dirs))
                      (message "Failed to discard changes in %s" full-path))))))))))
    (with-current-buffer buffer
      (erase-buffer)
      (if discarded-dirs
        (progn
          (insert (format "Discarded unstaged changes in %d git projects under %s:\n\n"
                    (length discarded-dirs)
                    parent-dir))
          (insert (mapconcat #'identity (sort discarded-dirs) "\n")))
        (insert "No git projects with unstaged changes were found."))
      (goto-char (point-min))
      (display-buffer buffer))))

(defun git-tools-show-untracked (&optional parent-dir)
  "List subdirectories under PARENT-DIR with untracked files.

List subdirectories under PARENT-DIR (default '~/Projects')
with files untracked by git.  Displays results in a new buffer."
  (interactive)
  (let* ((parent-dir (or parent-dir
                       (expand-file-name
                         (read-string (concat "Git show untracked files in all "
                                        "sub-directories under path "
                                        "(default '~/Projects'): ")
                           nil
                           nil
                           "~/Projects"))))
          (default-directory (expand-file-name parent-dir))
          (dirs (directory-files default-directory
                  nil
                  "^[^.]"
                  t))  ; Exclude . and ..
          (buffer (get-buffer-create "*Git Untracked Files*"))
          (changed-dirs nil))
    ;; Ensure parent directory exists
    (unless (file-directory-p default-directory)
      (error "Parent directory '%s' does not exist" default-directory))
    ;; Check each subdirectory for untracked files
    (dolist (dir dirs)
      (let ((full-path (expand-file-name dir default-directory)))
        (when (and (file-directory-p full-path)
                (file-exists-p (expand-file-name ".git" full-path)))
          (let ((status (shell-command-to-string
                          (format
                            "cd %s && git status --porcelain --untracked-files=all"
                            full-path))))
            (when (string-match-p "^\\?\\?" status)
              (push dir changed-dirs))))))
    ;; Display results
    (with-current-buffer buffer
      (erase-buffer)
      (if changed-dirs
        (progn
          (insert (format "Files untracked by git in %d projects under the %s directory:\n\n"
                    (length changed-dirs)
                    parent-dir))
          (insert (mapconcat #'identity (sort changed-dirs) "\n")))
        (insert "No projects with files untracked by git were found."))
      (goto-char (point-min))
      (display-buffer buffer))))

(defun git-tools-show-unstaged (&optional parent-dir)
  "List subdirectories under PARENT-DIR with work.

List subdirectories under PARENT-DIR (default '~/Projects')
with unstaged Git changes.  Displays results in a new buffer."
  (interactive)
  (let* ((parent-dir (or parent-dir
                       (expand-file-name
                         (read-string (concat "Git show unstaged commits in all "
                                        "sub-directories under path "
                                        "(default '~/Projects'): ")
                           nil nil "~/Projects"))))
          (default-directory (expand-file-name parent-dir))
          (dirs (directory-files default-directory nil "^[^.]" t)) ; Exclude . and ..
          (buffer (get-buffer-create "*Git Unstaged Files*"))
          (changed-dirs nil))
    ;; Ensure parent directory exists
    (unless (file-directory-p default-directory)
      (error "Parent directory '%s' does not exist" default-directory))
    ;; Check each subdirectory for Git changes
    (dolist (dir dirs)
      (let ((full-path (expand-file-name dir default-directory)))
        (when (and (file-directory-p full-path)
                (not (file-symlink-p full-path))
                (file-exists-p (expand-file-name ".git" full-path)))
          (let ((status (shell-command-to-string
                          (format "cd %s && git status --porcelain" full-path))))
            (unless (string-empty-p status)
              (push dir changed-dirs))))))
    ;; Display results
    (with-current-buffer buffer
      (erase-buffer)
      (insert (format "Uncommitted git changes in %d projects under the %s directory:\n\n"
                (length changed-dirs)
                parent-dir))
      (if changed-dirs
        (insert (mapconcat #'identity (sort changed-dirs) "\n"))
        (insert "No git projects with uncommitted changes were found."))
      (goto-char (point-min))
      (display-buffer buffer))))

(defun git-tools-show-non-main-branches (&optional parent-dir)
  "List subdirectories under PARENT-DIR with non-main branches.

List subdirectories under PARENT-DIR (default '~/Projects')
with non-main branches.  Displays results in a new buffer."
  (interactive)
  (let* ((parent-dir (or parent-dir
                       (expand-file-name
                         (read-string (concat "Git show non-main branches in all "
                                        "sub-directories under path "
                                        "(default '~/Projects'): ")
                           nil nil "~/Projects"))))
          (default-directory (file-truename (expand-file-name parent-dir)))
          (dirs (directory-files default-directory nil "^[^.]" t)) ; Exclude . and ..
          (buffer (get-buffer-create "*Git Non-main Branches*"))
          (results nil))
    ;; Ensure parent directory exists
    (unless (file-directory-p default-directory)
      (error "Parent directory '%s' does not exist" default-directory))
    ;; Check each subdirectory for non-main branches
    (dolist (dir dirs)
      (let ((full-path (expand-file-name dir default-directory)))
        (when (and (file-directory-p full-path)
                (not (file-symlink-p full-path))
                (file-exists-p (expand-file-name ".git" full-path)))
          (let* ((branch-names-raw (shell-command-to-string
                                     (format "cd %s && git branch --list" full-path)))
                  (branch-names (split-string branch-names-raw "\n" t))
                  (filtered-branches (mapcar
                                       (lambda (branch)
                                         (string-trim (string-replace "*" "" branch)))
                                       (seq-remove
                                         (lambda (branch)
                                           (let ((clean-branch (string-trim (string-replace "*" "" branch))))
                                             (or (string-empty-p clean-branch)
                                               (string= clean-branch "main")
                                               (string= clean-branch "master")
                                               (string= clean-branch "develop"))))
                                         branch-names))))
            (when filtered-branches
              (push (cons dir filtered-branches) results))))))
    ;; Display results
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Non-main git branches in %d projects under the %s directory:\n\n"
                  (length results)
                  parent-dir))
        (if results
          (dolist (entry (sort results (lambda (a b) (string< (car a) (car b)))))
            (insert (format "%s:\n" (car entry)))
            (dolist (branch (cdr entry))
              (insert (format "  - %s\n" branch))))
          (insert "No git projects with non-main branches found."))
        (goto-char (point-min))
        (display-buffer buffer)))))

(defun git-tools-pull-all-main (root-dir &optional force-pull)
  "Iterate through all subdirectories in ROOT-DIR and pull.
With prefix argument FORCE-PULL, pull even if there are unstaged changes.
Skips non-Git directories and symbolic links.  A main branch with
no upstream is first set to track origin/MAIN (fetching it) and
then pulled; only a repo with no origin/MAIN is skipped."
  (interactive "DDirectory: ~/Projects \nP")
  (let ((default-directory root-dir)
         (error-count 0)
         (skipped-repos nil)
         (success-repos nil))
    (dolist (dir (directory-files root-dir t "\\`[^.]"))
      (when (and (file-directory-p dir)
              (not (file-symlink-p dir))
              (file-exists-p (expand-file-name ".git" dir)))
        (let ((default-directory dir))
          (message "Processing: %s" dir)
          (let ((main-branch (git-tools-main-branch-name)))
            (if main-branch
              (condition-case err
                (progn
                  (message "Switching to %s in %s" main-branch dir)
                  (if (and (not force-pull) (magit-anything-unstaged-p))
                    (progn
                      (message "Skipping pull in %s: unstaged changes detected" dir)
                      (push dir skipped-repos))
                    (unless (string-equal (magit-get-current-branch) main-branch)
                      (magit-run-git "checkout" main-branch))
                    ;; Set up tracking instead of skipping a repo
                    ;; whose main branch never tracked origin.
                    (git-tools--ensure-branch-tracks-origin
                      dir main-branch t)
                    (if (git-tools--branch-upstream-name main-branch)
                      (progn
                        (magit-run-git "pull")
                        (message "Successfully pulled %s in %s" main-branch dir)
                        (push dir success-repos))
                      (message "Skipping pull in %s: no upstream branch configured" dir)
                      (push dir skipped-repos))))
                (error
                  (message "Error in %s: %s" dir (error-message-string err))
                  (setq error-count (1+ error-count))))
              (message "No valid main branch found in %s" dir)
              (push dir skipped-repos))))))
    (message "\n=== Pull Summary ===")
    (message "Successfully pulled: %d repos" (length success-repos))
    (dolist (repo success-repos)
      (message "  - %s" repo))
    (message "Skipped: %d repos" (length skipped-repos))
    (dolist (repo skipped-repos)
      (message "  - %s" repo))
    (if (> error-count 0)
      (message "Completed with %d errors" error-count)
      (message "Completed successfully with no errors"))))

(defun git-tools-update-yaml-file (current-file file variable value)
  "Set all instances of VARIABLE to VALUE in YAML FILE.
Scans FILE line by line for lines containing
VARIABLE.  The next line must start
with `value: '.  Replaces everything after `value: ' with
VALUE, preserving formatting.  Edits FILE in place.
CURRENT-FILE is expected to prevent killing open buffer,

Return t if any changes made, nil otherwise."
  (with-current-buffer (find-file-noselect file)
    (goto-char (point-min))
    (let ((found nil))
      (let ((variable-line (concat (regexp-quote variable) ":")))
        (while (re-search-forward variable-line nil t)
          (setq found t)
          (forward-line 1)
          (when (looking-at-p "^[ \t]*value: ")
            (re-search-forward "^[ \t]*value: " (line-end-position) t)
            (delete-region (point) (line-end-position))
            (insert value))))
      (when found
        (progn
          (save-buffer)
          (message "Updated YAML file: %s" (file-name-nondirectory file))))
      (unless (string= current-file file)
        (kill-buffer))
      found)))

(defun git-tools-set-yaml-and-commit (variable value)
  "Update VARIABLE to VALUE in the current YAML file and commit."
  (interactive
    (let* ((default-variable
             (or
               (when (and (eq major-mode 'yaml-mode)
                       (thing-at-point 'symbol))
                 (let ((symbol (thing-at-point 'symbol t)))
                   (if (string-match-p "^[a-zA-Z0-9_-]+$" symbol)
                     symbol
                     nil)))
               ""))
            (default-value
              (when (eq major-mode 'yaml-mode)
                (save-excursion
                  (forward-line 1)
                  (when (looking-at "[ \t]*value: \\(.*\\)")
                    (let ((val (string-trim (match-string 1))))
                      (cond
                        ((string= val "true") "false")
                        ((string= val "false") "true")
                        (t val)))))))
            (variable (read-string "Set variable: " default-variable))
            (value (read-string "Set to: " default-value)))
      (list variable value)))
  (let* ((project-root (or (git-tools--project-root)
                         (error "No project root found; ensure a project is active")))
          (project-name (git-tools-project-name project-root))
          (project-files (git-tools--project-files project-root))
          (updates-made nil)
          (git-main-branch (git-tools-main-branch-name))
          (target-branch (concat "build/update-env-" (string-replace "_" "-" (downcase  variable)))))
    (message "Setting %s to %s in project %s" variable value project-name)

    ;; Check for any working files for git and make branch from main
    (when (and git-main-branch (not (magit-branch-p target-branch)))
      (progn
        (when (magit-anything-unstaged-p)
          (error "Commit or discard changes first"))
        (let ((process-buffer (magit-process-buffer)))
          (unless (string= (magit-get-current-branch) git-main-branch)
            (magit-run-git "checkout" git-main-branch))
          ;; Track origin/MAIN before pulling when MAIN had no
          ;; upstream, so the pull below is not silently skipped.
          (git-tools--ensure-branch-tracks-origin
            project-root git-main-branch t)
          (let ((upstream (git-tools--branch-upstream-name
                            git-main-branch)))
            (when upstream
              (magit-run-git "pull" "origin" git-main-branch)))
          (when (and process-buffer (buffer-live-p process-buffer))
            (kill-buffer process-buffer)))))

    ;; find yaml files in project to process
    (dolist (file project-files)
      (when (and (file-exists-p file)
              (string-equal-ignore-case
                (or (file-name-extension file) "")
                "yaml"))
        (when (git-tools-update-yaml-file (or buffer-file-name "") file variable value)
          (setq updates-made t))))

    ;; update branch and commit
    (if updates-made
      (let ((process-buffer (magit-process-buffer))
            (new-branch (not (magit-branch-p target-branch))))
        (when new-branch
          (magit-run-git "branch" target-branch git-main-branch))
        (unless (string-equal-ignore-case (magit-get-current-branch) target-branch)
          (magit-run-git "checkout" target-branch))
        (if new-branch
            (git-tools--configure-new-branch-origin-tracking
              project-root target-branch)
          (git-tools--ensure-branch-tracks-origin
            project-root target-branch))
        (let ((commit-message (format "build(config): update %s\n\nset %s to %s" variable variable value)))
          (condition-case err
            (progn
              (magit-run-git "add" ".")
              (magit-run-git "commit" "-m" commit-message)
              (message "Committed changes with message 'build: update variable'"))
            (error
              (message "Failed to commit: %s" (error-message-string err))
              (magit-run-git "reset")))
          (when (and process-buffer (buffer-live-p process-buffer))
            (kill-buffer process-buffer)))))))

;;;###autoload
(defun git-tools-open-all-conflict-files ()
  "Open all files with merge conflicts in the current git repo."
  (interactive)
  (let ((files (magit-unmerged-files)))
    (if (null files)
      (message "No conflicting files found.")
      (dolist (file files)
        (find-file (expand-file-name file (magit-toplevel))))
      (message "Opened %d conflicting file(s)." (length files)))))

(defun git-tools--default-directory ()
  "Return the directory of the current buffer's file, or `default-directory'."
  (if buffer-file-name
    (file-name-directory buffer-file-name)
    default-directory))

(defun git-tools--resolve-directory (&optional directory)
  "Resolve DIRECTORY to a valid git repository directory, or nil.
If DIRECTORY is nil, use `(git-tools--default-directory)'.
If DIRECTORY is a file, use its directory.
Returns the directory name (ending in a slash) if it is inside
a git repository, or nil otherwise."
  (let* ((raw-dir (or directory (git-tools--default-directory)))
          (expanded (expand-file-name raw-dir))
          (dir (if (file-directory-p expanded)
                 (file-name-as-directory expanded)
                 (file-name-directory expanded))))
    (when (and dir
            (file-directory-p dir)
            (or (locate-dominating-file dir ".git")
              (vc-git-root dir)
              (and (fboundp 'magit-toplevel)
                (git-tools--git-repo-p dir))))
      dir)))

(defun git-tools--repo-root (&optional directory)
  "Return the git toplevel directory for DIRECTORY, or nil."
  (when-let* ((dir (git-tools--resolve-directory directory)))
    (file-name-as-directory
      (or (vc-git-root dir)
        (let ((default-directory dir))
          (and (fboundp 'magit-toplevel)
            (magit-toplevel)))
        dir))))

(defun git-tools--git-names (&rest args)
  "Return repo-relative paths from git ARGS, split on NUL bytes."
  (with-temp-buffer
    (when (zerop (apply #'call-process "git" nil t nil args))
      (split-string (buffer-string) "\0" t))))

(defun git-tools--changed-files (&optional directory)
  "Return unique repo-relative paths from DIRECTORY's git change list.
Includes files on HEAD versus the main branch (see
`git-tools-main-branch-name'), plus staged, unstaged, and untracked
working-tree paths."
  (when-let* ((root (git-tools--repo-root directory)))
    (let* ((default-directory root)
            (main (git-tools-main-branch-name default-directory))
            (files (and main
                     (git-tools--git-names "diff" "-z" "--name-only"
                       (concat main "...HEAD")))))
      (delete-dups
        (append files
          (git-tools--git-names "diff" "-z" "--name-only" "--cached")
          (git-tools--working-changed-files))))))

(defun git-tools--author-weights (&optional directory pathspec)
  "Return an alist of (EMAIL . PLIST) for DIRECTORY.

EMAIL is the author's email address, deduplicated so each email
appears once even when its commits use different display names.
PATHSPEC is a git path relative to DIRECTORY, defaulting to \".\".
PLIST has keys `:commits' \(commit count touching PATHSPEC, the
same total as `git shortlog -s -n -- PATHSPEC' from DIRECTORY,
not the whole repo if DIRECTORY is a subdirectory of a larger
repository), `:first' \(author-date of the author's earliest such
commit, a Unix timestamp or nil), `:last' \(author-date of the
latest such commit, or nil), and `:name' \(the author's display
name from the most recent such commit, or nil)."
  (when-let* ((dir (git-tools--resolve-directory directory)))
    (let* ((default-directory dir)
            (pathspec (or pathspec "."))
            (table (make-hash-table :test 'equal)))
      (with-temp-buffer
        (when (zerop (call-process "git" nil t nil
                       "log" "--format=%aN%x09%aE%x09%at" "--" pathspec))
          (dolist (line (split-string (buffer-string) "\n" t))
            (let* ((fields (split-string line "\t"))
                    (name (nth 0 fields))
                    (email (nth 1 fields))
                    (time (and (nth 2 fields)
                            (string-to-number (nth 2 fields)))))
              (when email
                (let ((entry (or (gethash email table)
                               (list :commits 0 :first nil :last nil
                                 :name nil))))
                  (setq entry (plist-put entry :commits
                                (1+ (or (plist-get entry :commits) 0))))
                  (when time
                    (unless (and (plist-get entry :first)
                              (< (plist-get entry :first) time))
                      (setq entry (plist-put entry :first time)))
                    (unless (and (plist-get entry :last)
                              (> (plist-get entry :last) time))
                      (setq entry (plist-put entry :last time)
                        entry (plist-put entry :name name))))
                  (puthash email entry table)))))))
      (let (result)
        (maphash (lambda (k v) (push (cons k v) result)) table)
        result))))

(defun git-tools--author-display (name email)
  "Return a display string for author NAME and EMAIL, email first.
The email appears first, followed by the display name, e.g.
\"alice@example.com (Alice)\". When EMAIL is nil or empty, just
return NAME."
  (if (and email (not (string-empty-p email)))
    (format "%s (%s)" email name)
    name))

(defun git-tools--time-asc (a b)
  "Return non-nil if author time A (a Unix timestamp or nil) sorts before B.
A nil (unknown) time always sorts last."
  (cond
    ((null a) nil)
    ((null b) t)
    (t (< a b))))

(defun git-tools--time-desc (a b)
  "Return non-nil if A sorts before B in descending order; nil sorts last."
  (cond
    ((null a) nil)
    ((null b) t)
    (t (> a b))))

(defun git-tools--normalize-sort (sort)
  "Return a canonical sort key from SORT.

Accepts the symbols `commits', `name', `created-asc',
`created-desc', `updated-asc' and `updated-desc'; the boolean t as
`name' and nil as `commits'."
  (cond
    ((eq sort t) 'name)
    ((null sort) 'commits)
    ((memq sort '(commits name created-asc created-desc updated-asc updated-desc))
      sort)
    (t 'commits)))

(defconst git-tools--author-sort-options
  '(("commits (descending)" . commits)
     ("author name (ascending)" . name)
     ("first commit, oldest first" . created-asc)
     ("first commit, newest first" . created-desc)
     ("last commit, oldest first" . updated-asc)
     ("last commit, newest first" . updated-desc)))

(defun git-tools--author-sort-label (sort-key)
  "Return a human-readable label for SORT-KEY."
  (pcase sort-key
    ('name "author name, ascending")
    ('created-asc "first commit, oldest first")
    ('created-desc "first commit, newest first")
    ('updated-asc "last commit, oldest first")
    ('updated-desc "last commit, newest first")
    (_ "commits, descending")))

(defconst git-tools-authors-top-n 5
  "Number of authors kept per change-path prefix and in the merged result.")

(defun git-tools--author-sort-predicate (sort-key)
  "Return a comparing function for author-weight alists using SORT-KEY."
  (pcase sort-key
    ('name (lambda (a b) (string-lessp (plist-get (cdr a) :name)
                           (plist-get (cdr b) :name))))
    ('created-asc (lambda (a b) (git-tools--time-asc
                                  (plist-get (cdr a) :first)
                                  (plist-get (cdr b) :first))))
    ('created-desc (lambda (a b) (git-tools--time-desc
                                   (plist-get (cdr a) :first)
                                   (plist-get (cdr b) :first))))
    ('updated-asc (lambda (a b) (git-tools--time-asc
                                  (plist-get (cdr a) :last)
                                  (plist-get (cdr b) :last))))
    ('updated-desc (lambda (a b) (git-tools--time-desc
                                   (plist-get (cdr a) :last)
                                   (plist-get (cdr b) :last))))
    (_ (lambda (a b)
         (if (= (plist-get (cdr a) :commits) (plist-get (cdr b) :commits))
           (string-lessp (plist-get (cdr a) :name)
             (plist-get (cdr b) :name))
           (> (plist-get (cdr a) :commits)
             (plist-get (cdr b) :commits)))))))

(defun git-tools--sorted-author-weights (&optional directory sort pathspec)
  "Return author weights for DIRECTORY, sorted by SORT.
SORT is a symbol selecting the sort key and direction; see
`git-tools--normalize-sort'.  PATHSPEC is passed to
`git-tools--author-weights'.  Each element is (EMAIL . PLIST) with
`:commits', `:first', `:last' and `:name' keys."
  (let* ((sort-key (git-tools--normalize-sort sort))
          (alist (git-tools--author-weights directory pathspec))
          (pred (git-tools--author-sort-predicate sort-key)))
    (sort alist pred)))

(defun git-tools--common-prefix-components (lists)
  "Return the shared leading components of LISTS of strings."
  (when lists
    (let* ((first (car lists))
            (limit (apply #'min (mapcar #'length lists)))
            (i 0)
            (ok t))
      (while (and ok (< i limit))
        (let ((elt (nth i first)))
          (setq ok (not (catch 'different
                          (dolist (lst (cdr lists))
                            (unless (string= (nth i lst) elt)
                              (throw 'different t)))
                          nil)))
          (when ok
            (setq i (1+ i)))))
      (take i first))))

(defun git-tools--change-path-prefixes (files)
  "Return unique path prefixes covering FILES from a git change list.

FILES are repo-relative paths.  Prefixes are one component past the
longest prefix shared by every file: sibling directories after that
fork are each kept, including a directory that contains only one
changed file.  A file at that same fork (for example `Cargo.lock'
beside `rust/grs/') is not its own prefix, because `git shortlog'
on the file is that file's whole history.  When every remaining
component is a filename in the same directory, return that
directory instead."
  (let* ((files (delq nil
                  (mapcar (lambda (f)
                            (and (stringp f) (not (string-empty-p f)) f))
                    files)))
          (parts-list (mapcar (lambda (f) (split-string f "/" t)) files)))
    (cond
      ((null parts-list) nil)
      ((= (length parts-list) 1)
        (let* ((parts (car parts-list))
                (dir-parts (if (> (length parts) 1) (butlast parts) parts)))
          (list (if dir-parts (string-join dir-parts "/") "."))))
      (t
        (let* ((prefix (git-tools--common-prefix-components parts-list))
                (prefix-len (length prefix))
                (dir-nexts nil))
          (dolist (parts parts-list)
            (let ((rest-len (- (length parts) prefix-len)))
              (when (> rest-len 1)
                (let ((next (nth prefix-len parts)))
                  (unless (member next dir-nexts)
                    (push next dir-nexts))))))
          (cond
            ;; No deeper path, or only files remain in this directory.
            ((null dir-nexts)
              (list (if prefix (string-join prefix "/") ".")))
            ;; Directory children are the change.  Drop file siblings.
            (t
              (mapcar (lambda (next)
                        (string-join (append prefix (list next)) "/"))
                (nreverse dir-nexts)))))))))

(defun git-tools--directory-pathspec (directory)
  "Return a repo-relative pathspec for DIRECTORY, or \".\"."
  (let* ((root (git-tools--repo-root directory))
          (dir (and directory (git-tools--resolve-directory directory))))
    (cond
      ((not (and root dir)) ".")
      (t
        (let ((rel (directory-file-name (file-relative-name dir root))))
          (if (or (string-empty-p rel) (string= rel ".")
                (string-prefix-p ".." rel))
            "."
            rel))))))

(defun git-tools--merge-author-weight-alists (alists)
  "Merge author-weight ALISTS by email, summing `:commits'.
`:first' is the earliest timestamp, `:last' the latest, and `:name'
comes from the latest commit."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (alist alists)
      (dolist (entry alist)
        (let* ((email (car entry))
                (plist (cdr entry))
                (prev (gethash email table)))
          (if (not prev)
            (puthash email
              (list :commits (plist-get plist :commits)
                :first (plist-get plist :first)
                :last (plist-get plist :last)
                :name (plist-get plist :name))
              table)
            (let* ((commits (+ (or (plist-get prev :commits) 0)
                              (or (plist-get plist :commits) 0)))
                    (first-a (plist-get prev :first))
                    (first-b (plist-get plist :first))
                    (first (cond
                             ((null first-a) first-b)
                             ((null first-b) first-a)
                             (t (min first-a first-b))))
                    (last-a (plist-get prev :last))
                    (last-b (plist-get plist :last))
                    (name (cond
                            ((and last-a last-b)
                              (if (>= last-b last-a)
                                (plist-get plist :name)
                                (plist-get prev :name)))
                            (last-b (plist-get plist :name))
                            (t (plist-get prev :name))))
                    (last (cond
                            ((null last-a) last-b)
                            ((null last-b) last-a)
                            (t (max last-a last-b)))))
              (puthash email
                (list :commits commits :first first :last last :name name)
                table))))))
    (let (result)
      (maphash (lambda (k v) (push (cons k v) result)) table)
      result)))

(defun git-tools--author-display-entries (weights)
  "Map author WEIGHTS (EMAIL . PLIST) to (DISPLAY-STRING . COMMITS)."
  (mapcar (lambda (entry)
            (cons (git-tools--author-display (plist-get (cdr entry) :name)
                    (car entry))
              (plist-get (cdr entry) :commits)))
    weights))

(defun git-tools--change-prefixes-for-authors (&optional directory files)
  "Return (ROOT . PREFIXES) covering FILES in DIRECTORY's repository.
FILES defaults to `git-tools--changed-files'.  When that list is
empty, PREFIXES is DIRECTORY itself relative to the repo root."
  (when-let* ((root (git-tools--repo-root directory)))
    (let* ((files (or files (git-tools--changed-files root)))
            (prefixes (git-tools--change-path-prefixes files)))
      (cons root
        (or prefixes
          (list (git-tools--directory-pathspec (or directory root))))))))

(defun git-tools--merged-change-author-weights (&optional directory sort files)
  "Return merged author weights for change-path prefixes in DIRECTORY.

FILES defaults to `git-tools--changed-files' in DIRECTORY.  Each
prefix contributes its top `git-tools-authors-top-n' authors
sorted by SORT; those lists are merged by email with commit
counts summed.  The merged alist is sorted by SORT.  Returns nil
when DIRECTORY is not in a git repository."
  (when-let* ((pair (git-tools--change-prefixes-for-authors directory files))
               (root (car pair))
               (prefixes (cdr pair))
               (sort-key (git-tools--normalize-sort sort))
               (pred (git-tools--author-sort-predicate sort-key)))
    (let (alists)
      (dolist (prefix prefixes)
        (let ((weights (git-tools--sorted-author-weights root sort-key prefix)))
          (when weights
            (push (take git-tools-authors-top-n weights) alists))))
      (sort (git-tools--merge-author-weight-alists (nreverse alists)) pred))))

(defun git-tools--authors-interactive-args ()
  "Read interactive arguments for git authors commands."
  (list (read-directory-name "Git repository directory: "
          (git-tools--default-directory) nil t)
    (if current-prefix-arg
      (cdr (assoc (completing-read "Sort by: " git-tools--author-sort-options)
             git-tools--author-sort-options))
      'commits)))

;;;###autoload
(defun git-tools-authors-insert (&optional directory sort)
  "Insert the top 5 authors by commit count for DIRECTORY.

Counts match `git shortlog -s -n -- .' run in DIRECTORY: every
commit that touches that tree, not added and deleted line totals.
Each line is \"email (name)\" plus the commit count in a new,
uniquely-named buffer.  SORT is a symbol selecting the sort key
and direction; see `git-tools--normalize-sort'."
  (interactive (git-tools--authors-interactive-args))
  (let* ((target-dir (or directory (git-tools--default-directory)))
          (resolved (git-tools--resolve-directory target-dir))
          (sort-key (git-tools--normalize-sort sort))
          (weights (and resolved
                     (git-tools--sorted-author-weights resolved sort-key ".")))
          (entries (take git-tools-authors-top-n
                     (git-tools--author-display-entries weights))))
    (if (null entries)
      (message "No authors found or not a git repository: %s" target-dir)
      (let ((buf (generate-new-buffer
                   (format "*Git Authors: %s*"
                     (abbreviate-file-name resolved)))))
        (with-current-buffer buf
          (insert (format "Authors in: %s\n" (abbreviate-file-name resolved)))
          (insert (format "Top %d authors (sorted by %s)\n"
                    git-tools-authors-top-n
                    (git-tools--author-sort-label sort-key)))
          (insert (make-string 40 ?=) "\n")
          (dolist (entry entries)
            (insert (format "%-50s %6d commits\n"
                      (car entry) (cdr entry))))
          (goto-char (point-min))
          (read-only-mode 1)
          (pop-to-buffer buf))))))

;;;###autoload
(defun git-tools-authors-list (&optional directory sort)
  "Return the top 5 authors as (AUTHOR-STRING . COMMIT-COUNT) for DIRECTORY.

AUTHOR-STRING is \"email (name)\", with each author deduplicated by
email using the most recent display name.

Counts match `git shortlog -s -n -- .' run in DIRECTORY: every
commit that touches that tree.  SORT is a symbol selecting the
sort key and direction; see `git-tools--normalize-sort'.  When
called interactively, also prints the authors and summary in the
echo area."
  (interactive (git-tools--authors-interactive-args))
  (let* ((target-dir (or directory (git-tools--default-directory)))
          (resolved (git-tools--resolve-directory target-dir))
          (sort-key (git-tools--normalize-sort sort))
          (weights (and resolved
                     (git-tools--sorted-author-weights resolved sort-key ".")))
          (entries (take git-tools-authors-top-n
                     (git-tools--author-display-entries weights))))
    (if (null entries)
      (progn
        (message "No authors found or not a git repository: %s" target-dir)
        nil)
      (when (called-interactively-p 'interactive)
        (let ((lines (mapconcat
                       (lambda (entry)
                         (format "%-50s %6d commits" (car entry) (cdr entry)))
                       entries "\n")))
          (message "Authors in %s (%d found, sorted by %s):\n%s"
            (abbreviate-file-name resolved)
            (length entries)
            (git-tools--author-sort-label sort-key)
            lines)))
      entries)))

;;;###autoload
(defun git-tools-commit-amend-no-edit ()
  "Git amend commit automatically without editor."
  (interactive)
  (let ((proc
          (magit-run-git-with-editor
            "commit" "--amend" "--no-edit")))
    (set-process-sentinel
      proc
      (lambda (process _event)
        (when (eq (process-status process) 'exit)
          (magit-refresh-all))))))

(defun git-tools--remote-url (&optional directory)
  "Return the origin remote URL for the repository in DIRECTORY, or nil.
DIRECTORY defaults to the current buffer's directory."
  (let ((default-directory
          (file-name-as-directory
            (expand-file-name (or directory (git-tools--default-directory))))))
    (let ((url (ignore-errors (magit-git-string "remote" "get-url" "origin"))))
      (and (stringp url) (not (string-empty-p url)) url))))

(defun git-tools-remote-identity (&optional directory)
  "Parse the origin remote of the repository in DIRECTORY into (HOST OWNER REPO).

DIRECTORY defaults to the current buffer's directory.  Handles
HTTPS, git, and ssh URLs (\"https://github.com/owner/repo.git\",
\"ssh://git@host:2222/owner/repo\") and the scp-like form
\(\"git@github-lb:owner/repo.git\" where `github-lb` is a Host
alias in ~/.ssh/config).  OWNER may itself contain `/` for hosts
that group repositories, as GitLab subgroup paths do.  The `.git`
suffix is stripped.  Return nil when there is no origin remote or
it cannot be parsed."
  (when-let* ((url (git-tools--remote-url directory)))
    (let (host owner repo)
      (cond
        ((string-match
           "\\`\\(?:https?\\|git\\|ssh\\)://\\(?:[^@/]+@\\)?\\([^:/]+\\)\\(?::[0-9]+\\)?/\\([^/]+\\)/\\(.+\\)\\'"
           url)
          (setq host (match-string 1 url)
            owner (match-string 2 url)
            repo (match-string 3 url)))
        ((string-match
           "\\`\\(?:[^@/]+@\\)?\\([^:/]+\\):\\([^/]+\\)/\\(.+\\)\\'" url)
          (setq host (match-string 1 url)
            owner (match-string 2 url)
            repo (match-string 3 url))))
      (when (and host owner repo)
        (setq repo (string-remove-suffix "/" repo))
        (setq repo (string-remove-suffix ".git" repo))
        (unless (string-empty-p repo)
          (list host owner repo))))))

(defun git-tools-review-base-directory ()
  "Return the expanded base directory for parallel review clones."
  (file-name-as-directory
    (expand-file-name
      (if (and (stringp git-tools-review-home)
            (not (string-empty-p git-tools-review-home)))
        git-tools-review-home
        "~/code-review"))))

(defun git-tools-review-repo-path (owner repo)
  "Return the review clone path for OWNER/REPO under the review base.
The base is `git-tools-review-base-directory'.  The path is
computed, not created."
  (expand-file-name (concat owner "/" repo)
    (git-tools-review-base-directory)))

(defun git-tools-review-clone-candidates (owner repo)
  "Return existing review clones for OWNER/REPO under the review base.
Scans the layout created by `git-tools-review-repo-path' under
`git-tools-review-base-directory', so the clone of a given
repository can be found without knowing its remote host.  Returns
a list of directory names, or nil."
  (let ((base (git-tools-review-base-directory))
         (names (delete-dups (list repo (capitalize repo) (upcase repo))))
         dirs)
    (when (and (file-directory-p base) (stringp owner)
            (not (string-empty-p owner))
            (stringp repo) (not (string-empty-p repo)))
      (dolist (name names)
        (let ((dir (expand-file-name (concat owner "/" name) base)))
          (when (file-directory-p dir)
            (push (directory-file-name dir) dirs)))))
    dirs))

(defconst git-tools--review-config-skip-regexp
  (concat "\\`\\(?:remote\\|branch\\|submodule\\)\\."
    "\\|\\`core\\.\\(?:repositoryformatversion\\|bare\\|worktree\\|"
    "filemode\\|logallrefupdates\\|ignorecase\\|precomposeunicode\\|"
    "symlinks\\|trustctime\\|checkstat\\)\\'")
  "Local git config keys not copied into a review clone.
These are the settings that `git clone' already establishes for the
clone itself (remotes, branch tracking, submodules) or that describe
the source checkout's on-disk layout, so copying them would be
wrong.")

(defun git-tools--local-config-alist (&optional directory)
  "Return DIRECTORY's local git config as an alist of (KEY . VALUE)."
  (let ((default-directory
          (file-name-as-directory
            (expand-file-name (or directory (git-tools--default-directory))))))
    (mapcar (lambda (item)
              (if (string-match "\n" item)
                (cons (substring item 0 (match-beginning 0))
                  (substring item (match-end 0)))
                (cons item "")))
      (magit-git-items "config" "--local" "--list" "-z"))))

(defun git-tools--copy-local-config (source dest)
  "Add SOURCE's local git config entries to DEST's local git config.
Keys matching `git-tools--review-config-skip-regexp' are skipped, so
the clone keeps the remotes and branch tracking that `git clone'
set up.  Return the number of entries copied."
  (let ((default-directory
          (file-name-as-directory (expand-file-name dest)))
         (count 0))
    (dolist (pair (git-tools--local-config-alist source))
      (let ((key (car pair)))
        (unless (string-match-p git-tools--review-config-skip-regexp key)
          (when (magit-git-success "config" "--local" "--add" key (cdr pair))
            (setq count (1+ count))))))
    count))

(defun git-tools--copy-git-dir-files (source dest)
  "Copy SOURCE's git-directory extras into DEST's git directory.
Copies `info/exclude', plus the `hooks' directory unless
`core.hooksPath' is set (in which case the hooks live at that path,
inside the worktree or elsewhere, and are handled by the clone and
the config copy).  Return the number of files copied."
  (let ((src (magit-gitdir (file-name-as-directory (expand-file-name source))))
         (dst (magit-gitdir (file-name-as-directory (expand-file-name dest))))
         (count 0))
    (when (and src dst)
      (let ((exclude (expand-file-name "info/exclude" src)))
        (when (file-exists-p exclude)
          (let ((target (expand-file-name "info/exclude" dst)))
            (make-directory (file-name-directory target) t)
            (copy-file exclude target t t)
            (setq count (1+ count)))))
      (unless (git-tools-git-config-value "core.hooksPath")
        (let ((hooks (expand-file-name "hooks" src)))
          (when (file-directory-p hooks)
            (dolist (file (directory-files hooks t "\\`[^.]"))
              (when (file-regular-p file)
                (let ((target (expand-file-name (file-name-nondirectory file)
                                (expand-file-name "hooks" dst))))
                  (make-directory (file-name-directory target) t)
                  (copy-file file target t t)
                  (setq count (1+ count)))))))))
    count))

(defun git-tools--copy-review-repo-settings (source dest)
  "Copy SOURCE's project/user git settings into the fresh clone DEST.
Copies DEST's local git config from SOURCE (minus the clone-owned
keys), its `info/exclude', and its hooks.  SOURCE is expected to be
the repository the review clone was cloned from.  Return the number
of settings copied."
  (let ((default-directory
          (file-name-as-directory (expand-file-name source))))
    (+ (git-tools--copy-local-config source dest)
      (git-tools--copy-git-dir-files source dest))))

(defun git-tools--url-split-last (url)
  "Split URL into (PREFIX . LAST) at its last `/', or at its last `:'.
PREFIX keeps the separator, so (concat PREFIX LAST) restores URL.
The `:' fallback covers scp-like URLs with no slash, such as
\"git@github-lb:repo.git\".  A trailing `/' is ignored.  Return nil
when URL has neither separator."
  (let ((url (string-remove-suffix "/" url)))
    (cond
      ((string-match "\\`\\(.*/\\)\\([^/]*\\)\\'" url)
        (cons (match-string 1 url) (match-string 2 url)))
      ((string-match "\\`\\(.*:\\)\\([^:]*\\)\\'" url)
        (cons (match-string 1 url) (match-string 2 url))))))

;;;###autoload
(defun  git-tools-copy-user-and-origin-config (source &optional dest)
  "Copy local git `user.*' and `remote.origin.*' config from SOURCE to DEST.

SOURCE is any directory inside the source repository.  DEST defaults
to the current git project (see `git-tools--project-root').

Only the repository-local config of SOURCE is read, so values SOURCE
merely inherits from your global config are not copied.

`user.*' keys: any existing local `user.*' key in DEST that SOURCE
also defines is replaced; other keys in DEST are left alone.

`remote.origin.*' keys: copied the same way, except that in
`remote.origin.url' and `remote.origin.pushurl' everything after the
last `/' (or the last `:' for scp-like URLs without a slash) is
replaced with the corresponding part of DEST's existing origin URL.
This keeps SOURCE's host alias and owner while DEST keeps its own
repository name.  If DEST has no origin URL, the remote block is
skipped.

Interactively, prompt for SOURCE."
  (interactive
    (list (read-directory-name
            "Copy git user/origin config from repository: "
            (let ((root (git-tools--project-root)))
              (and root (file-name-directory (directory-file-name root))))
            nil t)))
  (let* ((dest-root (or (and dest (git-tools--repo-root dest))
                      (git-tools--project-root)
                      (user-error "Current directory is not inside a git repository")))
          (source-root (or (git-tools--repo-root source)
                         (user-error "%s is not inside a git repository" source))))
    (when (file-equal-p source-root dest-root)
      (user-error "Source and destination are the same repository: %s" dest-root))
    (let* ((all-pairs (git-tools--local-config-alist source-root))
            (user-pairs (seq-filter
                          (lambda (pair) (string-prefix-p "user." (car pair)))
                          all-pairs))
            (origin-pairs (seq-filter
                            (lambda (pair)
                              (string-prefix-p "remote.origin." (car pair)))
                            all-pairs))
            (default-directory dest-root)
            ;; Read DEST's existing origin URL before touching anything.
            (dest-last (let* ((url (magit-git-string "config" "--local" "--get"
                                     "remote.origin.url"))
                               (split (and url (git-tools--url-split-last url))))
                         (cdr split)))
            (remote-skipped nil)
            (count 0))
      (when (and origin-pairs (not dest-last))
        (setq origin-pairs nil
          remote-skipped t))
      (unless (or user-pairs origin-pairs)
        (user-error "No local user.* or remote.origin.* config set in %s"
          source-root))
      ;; Rewrite url/pushurl values to point at DEST's repo name.
      (setq origin-pairs
        (mapcar
          (lambda (pair)
            (if (member (car pair) '("remote.origin.url" "remote.origin.pushurl"))
              (let ((split (git-tools--url-split-last (cdr pair))))
                (cons (car pair)
                  (if split
                    (concat (car split) dest-last)
                    (cdr pair))))
              pair))
          origin-pairs))
      (let ((pairs (append user-pairs origin-pairs)))
        ;; Clear first so multi-valued keys are replaced, not appended to.
        (dolist (key (delete-dups (mapcar #'car pairs)))
          (magit-git-success "config" "--local" "--unset-all" key))
        (dolist (pair pairs)
          (when (magit-git-success "config" "--local" "--add"
                  (car pair) (cdr pair))
            (setq count (1+ count))))
        ;; A copied remote.origin.* set may still lack the fetch
        ;; refspec `git fetch origin BRANCH' needs to update
        ;; refs/remotes/origin/BRANCH.
        (git-tools--ensure-origin-fetch-refspec dest-root)
        ;; Make `user-full-name'/`user-mail-address' pick up the change.
        (clrhash git-tools-git-identity-cache)
        (git-tools-set-user-from-git-or-default)
        (message "Copied %d setting(s) (%s) from %s to %s%s"
          count
          (mapconcat #'identity (delete-dups (mapcar #'car pairs)) ", ")
          (abbreviate-file-name source-root)
          (abbreviate-file-name dest-root)
          (if remote-skipped
            "; skipped remote.origin.* (destination has no origin URL)"
            ""))
        count))))

(defun git-tools--rewrite-origin-url (url repo)
  "Return URL with the last path component replaced by REPO.

A trailing `.git' on URL is kept.  Return nil when URL has no
path separator to split on.  URL is a git remote URL.  REPO is
the repository name without a `.git' suffix."
  (when-let* ((split (and (stringp url) (git-tools--url-split-last url))))
    (concat (car split)
      (if (string-suffix-p ".git" (cdr split))
        (concat repo ".git")
        repo))))

(defun git-tools--review-owner-origin-url (owner)
  "Return an origin URL from any review clone of OWNER, or nil.

Looks under `git-tools-review-base-directory'/OWNER for an
existing git repository with an origin remote.  OWNER is a GitHub
organization or user name."
  (let ((owner-dir (expand-file-name owner (git-tools-review-base-directory)))
         url)
    (when (file-directory-p owner-dir)
      (dolist (child (directory-files owner-dir t "\\`[^.]"))
        (when (and (null url)
                (file-directory-p child)
                (git-tools--git-repo-p child))
          (setq url (git-tools--remote-url child)))))
    url))

(defun git-tools--clone-url (owner repo &optional source)
  "Return a git clone URL for OWNER/REPO.

When SOURCE is a git repository whose origin owner is OWNER, reuse
that origin URL with the last path component replaced by REPO, so
SSH host aliases are kept.  Otherwise try an origin URL from an
existing review clone under OWNER.  Fall back to
https://github.com/OWNER/REPO.git."
  (or (when-let* ((url (and source (git-tools--remote-url source)))
                   (id (git-tools-remote-identity source)))
        (and (string= (downcase (nth 1 id)) (downcase owner))
          (git-tools--rewrite-origin-url url repo)))
    (when-let* ((url (git-tools--review-owner-origin-url owner)))
      (git-tools--rewrite-origin-url url repo))
    (format "https://github.com/%s/%s.git" owner repo)))

(defun git-tools--ensure-origin-fetch-refspec (&optional dir remote)
  "Ensure REMOTE (default \"origin\") in DIR has the standard fetch refspec.
Adds `+refs/heads/*:refs/remotes/REMOTE/*' to `remote.REMOTE.fetch'
when it is missing, so `git fetch REMOTE BRANCH' updates
`refs/remotes/REMOTE/BRANCH' (without the refspec it only updates
FETCH_HEAD).  Return non-nil when REMOTE exists in DIR and the
refspec is present afterwards; nil when DIR has no such remote.
Reads are uncached (`git-tools--git-output'), so a refspec just
added is seen by the next caller."
  (let* ((default-directory
           (file-name-as-directory
            (expand-file-name (or dir default-directory))))
         (remote (or remote "origin"))
         (fetch-key (format "remote.%s.fetch" remote))
         (refspec (format "+refs/heads/*:refs/remotes/%s/*" remote)))
    (when (zerop (car (git-tools--git-output
                        "config" "--local" "--get"
                        (format "remote.%s.url" remote))))
      (let ((values (split-string
                     (cdr (git-tools--git-output
                           "config" "--local" "--get-all" fetch-key))
                     "\n" t)))
        (if (member refspec values)
            t
          (magit-git-success "config" "--local" "--add"
            fetch-key refspec))))))

(defun git-tools--branch-upstream-name (branch)
  "Return BRANCH's upstream branch name in `default-directory', or nil.
Derived uncached from `branch.BRANCH.remote' and
`branch.BRANCH.merge': REMOTE/REMOTE-BRANCH, or REMOTE-BRANCH
alone when REMOTE is \".\".  Unlike `magit-get-upstream-branch'
this does not require the remote-tracking ref to exist, so it
also reports tracking configured for a not-yet-pushed branch."
  (let* ((remote (cdr (git-tools--git-output
                       "config" "--local" "--get"
                       (format "branch.%s.remote" branch))))
         (merge (cdr (git-tools--git-output
                      "config" "--local" "--get"
                      (format "branch.%s.merge" branch)))))
    (when (and (not (string-empty-p remote))
               (not (string-empty-p merge)))
      (let ((short (string-remove-prefix "refs/heads/" merge)))
        (if (string= remote ".") short (format "%s/%s" remote short))))))

(defun git-tools--ref-exists-p (ref)
  "Return non-nil when REF resolves in `default-directory'."
  (zerop (car (git-tools--git-output
               "rev-parse" "--verify" "--quiet" ref))))

(defun git-tools--set-branch-tracking-to-origin
    (dir branch &optional remote-branch remote)
  "Point BRANCH in DIR at REMOTE/REMOTE-BRANCH, tracking origin by default.
REMOTE defaults to \"origin\" and REMOTE-BRANCH to BRANCH.  Sets
`branch.BRANCH.remote' to REMOTE and `branch.BRANCH.merge' to
`refs/heads/REMOTE-BRANCH' directly, so it also works when the
local branch or the remote-tracking ref does not exist yet (a new
branch awaiting its first push).  Ensures REMOTE's fetch refspec
first (see `git-tools--ensure-origin-fetch-refspec').  Return
non-nil when REMOTE exists in DIR and both keys were set."
  (let* ((default-directory
           (file-name-as-directory (expand-file-name dir)))
         (remote (or remote "origin"))
         (remote-branch (or remote-branch branch)))
    (when (git-tools--ensure-origin-fetch-refspec dir remote)
      (and (magit-git-success "config" "--local"
             (format "branch.%s.remote" branch) remote)
           (magit-git-success "config" "--local"
             (format "branch.%s.merge" branch)
             (format "refs/heads/%s" remote-branch))
           t))))

(defun git-tools--ensure-branch-tracks-origin
    (dir branch &optional fetch remote)
  "Make BRANCH in DIR track REMOTE/BRANCH (REMOTE defaults to \"origin\").
Only fills in missing tracking: a BRANCH that already has an
upstream on any remote is left alone.  When FETCH is non-nil and
`refs/remotes/REMOTE/BRANCH' is missing, fetch BRANCH from REMOTE
first so the remote-tracking ref exists.  Return non-nil when
BRANCH tracks REMOTE/BRANCH afterwards, nil otherwise (no REMOTE,
no remote-tracking ref, or an upstream on another remote/branch)."
  (let* ((default-directory
           (file-name-as-directory (expand-file-name dir)))
         (remote (or remote "origin"))
         (upstream (format "%s/%s" remote branch))
         ;; Uncached read: reflects tracking just set up by an
         ;; earlier call in this same command.
         (current (git-tools--branch-upstream-name branch)))
    (when (git-tools--ensure-origin-fetch-refspec dir remote)
      (cond
        (current (equal current upstream))
        ((or (git-tools--ref-exists-p (format "refs/remotes/%s" upstream))
             (and fetch
                  (magit-git-success "fetch" remote branch)
                  (git-tools--ref-exists-p
                    (format "refs/remotes/%s" upstream))))
         (magit-git-success "branch"
           (format "--set-upstream-to=%s" upstream) branch))
        (t nil)))))

(defun git-tools--configure-new-branch-origin-tracking
    (dir branch &optional remote)
  "Set up BRANCH in DIR to track its REMOTE counterpart once pushed.
REMOTE defaults to \"origin\".  Sets `branch.BRANCH.remote' and
`branch.BRANCH.merge' to REMOTE and `refs/heads/BRANCH', sets
`branch.BRANCH.pushRemote' to REMOTE, and turns on
`push.autoSetupRemote' unless it is already on.  Use for a branch
just created from a remote branch (e.g. origin/main): it must not
track the branch it was created from, only its own future
origin/BRANCH.  Return non-nil when REMOTE exists in DIR."
  (let* ((default-directory
           (file-name-as-directory (expand-file-name dir)))
         (remote (or remote "origin")))
    (when (git-tools--set-branch-tracking-to-origin
            dir branch branch remote)
      (magit-git-success "config" "--local"
        (format "branch.%s.pushRemote" branch) remote)
      (unless (equal (cdr (git-tools--git-output
                           "config" "--type=bool" "--get"
                           "push.autoSetupRemote"))
                "true")
        (magit-git-success "config" "--local"
          "push.autoSetupRemote" "true"))
      t)))

(defun git-tools--clone-review-repo (url dest &optional source)
  "Clone URL into DEST and copy SOURCE git settings when present.

DEST's parent directories are created as needed.  SOURCE is an
optional local repository; when it is a git repository, copy its
project/user git settings into DEST after the clone (see
`git-tools--copy-review-repo-settings').  The clone's checked-out
branch is set to track origin, with origin's fetch refspec ensured
(see `git-tools--set-branch-tracking-to-origin'), so the clone can
pull even when cloned with unusual options.  Return DEST as a
directory name.  Signal a `user-error' when the clone fails."
  (make-directory (file-name-directory dest) t)
  (message "git-tools-review: cloning %s into %s" url dest)
  (if (magit-git-success "clone" url dest)
    (progn
      (when (and source (git-tools--git-repo-p source))
        (git-tools--copy-review-repo-settings source dest)
        (message "git-tools-review: copied project git settings into %s"
          dest))
      (when-let* ((branch (let* ((default-directory
                                   (file-name-as-directory dest))
                                  (out (cdr (git-tools--git-output
                                              "branch" "--show-current"))))
                             (unless (string-empty-p out) out))))
        (git-tools--set-branch-tracking-to-origin dest branch))
      (file-name-as-directory dest))
    (ignore-errors (delete-directory dest t))
    (user-error "The git clone failed: %s" url)))

(defun git-tools--ensure-review-repo-for (owner repo &optional source)
  "Return the review clone for OWNER/REPO, cloning origin when missing.

OWNER and REPO name the GitHub repository.  SOURCE is an optional
local repository used as the clone URL template and as the source
of project git settings copied by
`git-tools--copy-review-repo-settings'.  The clone lives at
`git-tools-review-repo-path'.  When it does not exist, clone from
origin: SOURCE's origin URL with REPO substituted, else a sibling
review clone's origin, else https://github.com/OWNER/REPO.git.
Signal a `user-error' when the computed path exists but is not a
git repository, or when cloning fails."
  (let ((dest (directory-file-name
                (git-tools-review-repo-path owner repo))))
    (cond
      ((git-tools--git-repo-p (file-name-as-directory dest))
        ;; Fill in missing origin tracking for the checked-out
        ;; branch; no fetch here, this is only a path lookup.
        (when-let* ((branch (let* ((default-directory
                                     (file-name-as-directory dest))
                                    (out (cdr (git-tools--git-output
                                                "branch" "--show-current"))))
                               (unless (string-empty-p out) out))))
          (git-tools--ensure-branch-tracks-origin dest branch))
        (file-name-as-directory dest))
      ((file-exists-p dest)
        (user-error "Review path exists but is not a git repository: %s"
          dest))
      (t
        (git-tools--clone-review-repo
          (git-tools--clone-url owner repo source)
          dest
          source)))))

(defun git-tools--review-source (directory owner)
  "Return a local repo from DIRECTORY usable as clone template for OWNER.

DIRECTORY is tried first, then the current buffer's directory.
A candidate is used only when it is a git repository whose origin
owner equals OWNER, ignoring case.  OWNER is a GitHub organization
or user name."
  (catch 'found
    (dolist (dir (delq nil (list directory (git-tools--default-directory))))
      (when (and (git-tools--git-repo-p dir)
              (when-let* ((id (git-tools-remote-identity dir)))
                (string= (downcase (nth 1 id)) (downcase owner))))
        (throw 'found
          (directory-file-name (expand-file-name dir)))))))

(defun git-tools--ensure-review-repo (&optional directory)
  "Return the parallel review clone for the repository in DIRECTORY.
DIRECTORY defaults to the current buffer's directory.  The clone
lives at `git-tools-review-repo-path' for the origin remote's
OWNER/REPO.  When the clone is missing its parent directories
are created and the repository is cloned from its origin, after
which DIRECTORY's project/user git settings are copied into the
clone (see `git-tools--copy-review-repo-settings').  Return nil when
the repository has no parsable origin remote.  Signal a `user-error'
when the computed path exists but is not a git repository, or when
cloning fails."
  (let* ((source (or directory (git-tools--default-directory)))
          (identity (git-tools-remote-identity source)))
    (when identity
      (git-tools--ensure-review-repo-for
        (nth 1 identity) (nth 2 identity) source))))

;;;###autoload
(defun git-tools-review-directory (&optional directory)
  "Return the git working directory to use for review commands.
By default, the parallel review clone for the repository in
DIRECTORY (or the current buffer's repository): the origin remote
is parsed into OWNER/REPO and the clone lives under
`git-tools-review-home', created on demand.  When that repository
has no parsable origin remote, fall back to DIRECTORY, then
`git-tools--project-root', then `default-directory'.
When called interactively, also display the result in the echo area."
  (interactive)
  (let* ((source (or directory (git-tools--default-directory)))
          (dir (file-name-as-directory
                 (or (git-tools--ensure-review-repo source)
                   (and directory (expand-file-name directory))
                   (git-tools--project-root)
                   default-directory))))
    (when (called-interactively-p 'interactive)
      (message "Git review directory: %s" dir))
    dir))

(defun git-tools--pr-owner-repo (directory)
  "Return (OWNER . REPO) parsed from origin's remote URL in DIRECTORY, or nil.
Handles HTTPS URLs (https://github.com/owner/repo.git) and SSH
URLs, including SSH config host aliases `(e.g.
git@github-lb:owner/repo.git where `github-lb' is a Host alias in
~/.ssh/config, not the literal github.com).  See
`git-tools-remote-identity'."
  (when-let* ((identity (git-tools-remote-identity directory)))
    (cons (nth 1 identity) (nth 2 identity))))

(defun git-tools--pr-head-branch-via-gh (owner repo pr-number)
  "Look up the head branch of PR-NUMBER in OWNER/REPO using the `gh' CLI, or nil."
  (when (executable-find "gh")
    (with-temp-buffer
      (when (zerop (call-process "gh" nil t nil
                     "pr" "view" (format "%s" pr-number)
                     "--repo" (format "%s/%s" owner repo)
                     "--json" "headRefName"
                     "-q" ".headRefName"))
        (let ((name (string-trim (buffer-string))))
          (unless (string-empty-p name) name))))))

(defun git-tools--pr-head-branch-via-api (owner repo pr-number)
  "Look up PR-NUMBER in head of OWNER?REPO via GitHub REST API, or nil."
  (condition-case nil
    (let (result)
      (with-current-buffer
        (url-retrieve-synchronously
          (format "https://api.github.com/repos/%s/%s/pulls/%s"
            owner repo pr-number)
          t t 10)
        (goto-char (point-min))
        (when (re-search-forward "\n\n" nil t)
          (let* ((json-object-type 'alist)
                  (data (json-read))
                  (head (alist-get 'head data))
                  (ref (alist-get 'ref head)))
            (when (stringp ref) (setq result ref))))
        (kill-buffer))
      result)
    (error nil)))

(defun git-tools--pr-head-branch (directory pr-number)
  "Return PR-NUMBER's actual head branch name for the repo in DIRECTORY.
Tries `gh' first, then the GitHub REST API.  Returns nil if both fail."
  (let* ((owner-repo (git-tools--pr-owner-repo directory))
          (owner (car owner-repo))
          (repo (cdr owner-repo)))
    (when (and owner repo)
      (or (git-tools--pr-head-branch-via-gh owner repo pr-number)
        (git-tools--pr-head-branch-via-api owner repo pr-number)))))

(defun git-tools--json-read-string (string)
  "Parse STRING as JSON with alist objects and vector arrays."
  (let ((json-object-type 'alist)
        (json-array-type 'vector)
        (json-key-type 'symbol))
    (json-read-from-string string)))

(defun git-tools--pr-comment-field (comment key)
  "Return COMMENT's value for KEY, or nil for a missing/`null' value.
COMMENT is an alist from `json-read' with symbol keys.  A JSON
`null' reads as `:json-null', which callers should see as nil."
  (let ((value (alist-get key comment)))
    (unless (eq value :json-null)
      value)))

(defun git-tools--normalize-pr-comment (comment kind)
  "Return COMMENT normalized as an alist, or nil when it has no body.
KIND is `issue', `review' or `inline'.  COMMENT uses either the
`gh pr view' shape (`author'.login, `url', `createdAt') or the
REST shape (`user'.login, `html_url', `created_at'); both are
read.  The result has keys `kind', `author', `body', `url',
`id', `created-at', `path' and `line' (`path'/`line' only occur
on inline comments, and `line' falls back to `start_line')."
  (let ((body (git-tools--pr-comment-field comment 'body)))
    (when (and (stringp body) (not (string-empty-p (string-trim body))))
      (let* ((author-obj (git-tools--pr-comment-field comment 'author))
             (user-obj (git-tools--pr-comment-field comment 'user))
             (author (or (and (listp author-obj)
                           (alist-get 'login author-obj))
                      (and (listp user-obj)
                        (alist-get 'login user-obj))))
             ;; REST objects carry both an API `url' and the web
             ;; `html_url'; `gh pr view' objects only carry `url',
             ;; which there is already the web URL.  Prefer web.
             (url (or (git-tools--pr-comment-field comment 'html_url)
                    (git-tools--pr-comment-field comment 'url)))
             (created (or (git-tools--pr-comment-field comment 'createdAt)
                        (git-tools--pr-comment-field comment 'created_at)
                        (git-tools--pr-comment-field comment 'submittedAt)
                        (git-tools--pr-comment-field comment 'submitted_at))))
        `((kind . ,kind)
          (author . ,(if (stringp author) author ""))
          (body . ,body)
          (url . ,(if (stringp url) url ""))
          (id . ,(git-tools--pr-comment-field comment 'id))
          (created-at . ,(if (stringp created) created ""))
          (path . ,(git-tools--pr-comment-field comment 'path))
          (line . ,(or (git-tools--pr-comment-field comment 'line)
                    (git-tools--pr-comment-field comment 'start_line))))))))

(defun git-tools--pr-comments-normalized (comments kind)
  "Return COMMENTS (a JSON array) normalized with KIND, dropping empty bodies."
  (delq nil (seq-map (lambda (comment)
                       (git-tools--normalize-pr-comment comment kind))
              (or comments []))))

(defun git-tools--pr-list-via-gh (owner repo number suffix kind)
  "Return one `gh api' comment list for PR NUMBER in OWNER/REPO.
Return nil on failure.  SUFFIX is a format string like
\"pulls/%s/comments\" taking NUMBER.  Uses `--paginate --slurp', so
every page is returned.  Entries are normalized with KIND, as in
`git-tools--normalize-pr-comment'."
  (when (executable-find "gh")
    (with-temp-buffer
      (when (zerop (ignore-errors
                     (call-process "gh" nil t nil
                       "api" (format "repos/%s/%s/%s?per_page=100"
                               owner repo (format suffix number))
                       "--paginate" "--slurp")))
        (let ((pages (ignore-errors
                       (git-tools--json-read-string (buffer-string)))))
          (when (vectorp pages)
            (apply #'append
              (seq-map (lambda (page)
                         (git-tools--pr-comments-normalized page kind))
                pages))))))))

(defun git-tools-pr-comments-via-gh (owner repo number)
  "Return every comment on PR NUMBER in OWNER/REPO via `gh', or nil.
Nil when `gh' is unavailable or its pull-request lookup fails.
Conversation comments come from `gh pr view'; review and inline
comments come from `gh api' lists, whose entries carry comment
URLs (falling back to the `gh pr view' reviews, which have
none).  A failed list lookup drops only that list."
  (when (executable-find "gh")
    (with-temp-buffer
      (when (zerop (ignore-errors
                     (call-process "gh" nil t nil
                       "pr" "view" (format "%s" number)
                       "--repo" (format "%s/%s" owner repo)
                       "--json" "comments,reviews")))
        (let ((data (ignore-errors
                      (git-tools--json-read-string (buffer-string)))))
          (when data
            (append
              (git-tools--pr-comments-normalized
                (alist-get 'comments data) 'issue)
              (or (git-tools--pr-list-via-gh
                    owner repo number "pulls/%s/reviews" 'review)
                (git-tools--pr-comments-normalized
                  (alist-get 'reviews data) 'review))
              (git-tools--pr-list-via-gh
                owner repo number "pulls/%s/comments" 'inline))))))))

(defun git-tools--pr-comment-list-via-api (owner repo number suffix kind)
  "Return PR NUMBER comments from OWNER/REPO's REST list endpoint.
Return nil on failure.  SUFFIX is a format string like
\"issues/%s/comments\" taking
NUMBER; `?per_page=100' is appended, so only the first 100
entries are returned.  KIND is passed to
`git-tools--normalize-pr-comment'."
  (condition-case nil
      (let (result)
        (with-current-buffer
            (url-retrieve-synchronously
              (format "https://api.github.com/repos/%s/%s/%s?per_page=100"
                owner repo (format suffix number))
              t t 30)
          (unwind-protect
              (progn
                (goto-char (point-min))
                (when (re-search-forward "\n\n" nil t)
                  (let* ((json-object-type 'alist)
                          (json-array-type 'vector)
                          (json-key-type 'symbol)
                          (data (json-read)))
                    (when (vectorp data)
                      (setq result
                        (git-tools--pr-comments-normalized data kind))))))
            (kill-buffer)))
        result)
    (error nil)))

(defun git-tools-pr-comments-via-api (owner repo number)
  "Return every comment on PR NUMBER in OWNER/REPO via the GitHub REST API.

Unauthenticated, like `git-tools--pr-head-branch-via-api', so
this is only a fallback for public repositories (or hosts whose
API needs no auth); prefer `git-tools-pr-comments-via-gh'.
Only the first 100 entries of each list (issue comments, inline
review comments, reviews) are returned.  Nil when every lookup
fails."
  (append
    (git-tools--pr-comment-list-via-api
      owner repo number "issues/%s/comments" 'issue)
    (git-tools--pr-comment-list-via-api
      owner repo number "pulls/%s/comments" 'inline)
    (git-tools--pr-comment-list-via-api
      owner repo number "pulls/%s/reviews" 'review)))

;;;###autoload
(defun git-tools-pr-comments (owner repo number)
  "Return every comment on PR NUMBER in OWNER/REPO, oldest lists first.

Tries `git-tools-pr-comments-via-gh' (authenticated, all pages)
first, then `git-tools-pr-comments-via-api' (unauthenticated,
first 100 entries per list).  Each entry is an alist as in
`git-tools--normalize-pr-comment'; state-only reviews with an
empty body are omitted.  Return nil when no comments could be
fetched, or the pull request has none.  Callers that need
chronological order across kinds should sort by `created-at'."
  (or (git-tools-pr-comments-via-gh owner repo number)
    (git-tools-pr-comments-via-api owner repo number)))

;;;###Autoload
(defun git-tools-review-prompt (directory branch pr-url main)
  "Return the code-review prompt for DIRECTORY on BRANCH from PR-URL into MAIN."
  (concat
    (format "In the directory %s, " directory)
    (format "please review the latest commits in the current branch %s " branch)
    (format "from %s " pr-url)
    (format "to be merged into %s " main)
    (format "and start with a simple Approve 'Yes' or 'No' and ")
    (format "if not approved, provide concise list of critical problems. ")
    (format "Also provide a short list of a few comments for improvement if applicable. ")
    (format "If possible, include filenames and line numbers for the problem and improvement lists.")))

;;;###autoload
(defun git-tools-review-start (&optional directory)
  "Start reviewing a GitHub pull request in a dedicated review clone.

DIRECTORY is an optional local repository used as the origin URL
template and as the source of project git settings.  The pull
request URL is taken from the clipboard, or prompted for.  OWNER
and REPO come from that URL.  The review clone lives under
`git-tools-review-home' as OWNER/REPO and is cloned from origin
when it does not exist.

In that clone:
1. Clean the working tree (`git reset --hard' + `git clean -fd',
   discarding local changes and untracked files).
2. Check out the main branch, per `git-tools-main-branch-name'.
3. Pull the latest changes from origin, first setting MAIN up
   to track origin/MAIN when it had no upstream.
4. Fetch that PR from origin and check it out into a local branch
   using the PR's actual head branch name (looked up via `gh' or the
   GitHub API), falling back to `review/pr-NUMBER' if that lookup
   fails.  When the head branch is on origin, the local branch
   tracks origin/HEAD-BRANCH; a fork head (and the fallback) has
   no origin counterpart to track.
5. Add prompt to the kill ring."
  (interactive)
  (let* ((pr-url (git-tools--github-pr-url-from-clipboard-or-prompt))
          (parts (or (git-tools--github-pr-parts pr-url)
                   (user-error "Not a GitHub pull request URL: %s" pr-url)))
          (owner (nth 0 parts))
          (repo (nth 1 parts))
          (pr-number (nth 2 parts))
          (source (git-tools--review-source directory owner))
          (default-directory
            (git-tools--ensure-review-repo-for owner repo source))
          (main-branch (or (git-tools-main-branch-name)
                         (user-error "Could not determine main branch for %s"
                           default-directory))))
    (unless (file-directory-p default-directory)
      (user-error "Directory does not exist: %s" default-directory))
    (message "git-tools-review: preparing %s" default-directory)
    ;; 1. Clean the working tree.
    (magit-run-git "reset" "--hard" "HEAD")
    (magit-run-git "clean" "-fd")
    ;; 2. Switch to the main/master branch.
    (unless (string= (magit-get-current-branch) main-branch)
      (magit-run-git "checkout" main-branch))
    ;; 3. Pull the latest from origin, first setting MAIN up to
    ;; track origin/MAIN when it had no upstream.
    (git-tools--ensure-branch-tracks-origin
      default-directory main-branch t)
    (if (git-tools--branch-upstream-name main-branch)
      (magit-run-git "pull" "origin" main-branch)
      (magit-run-git "fetch" "origin" (format "%s:%s" main-branch main-branch)))
    ;; 4. Fetch and check out the PR, using its real branch name if we can find it.
    (let* ((head-branch (git-tools--pr-head-branch
                          default-directory pr-number))
            (review-branch
             (or head-branch (format "review/pr-%s" pr-number)))
            (output (git-tools-review-prompt
                      default-directory review-branch pr-url
                      (git-tools-main-branch-name default-directory))))
      (git-tools--ensure-origin-fetch-refspec default-directory)
      (magit-run-git "fetch" "origin"
        (format "pull/%s/head:%s" pr-number review-branch))
      (magit-run-git "checkout" review-branch)
      ;; A same-repo PR's head branch exists on origin, so track
      ;; it; a fork PR's head has no origin ref to track.
      (when head-branch
        (git-tools--ensure-branch-tracks-origin
          default-directory review-branch t))
      (kill-new output)
      (message "git-tools-review: checked out PR #%s as `%s' in %s"
        pr-number review-branch default-directory)
      (file-name-as-directory default-directory))))

(defun git-tools--clipboard-string ()
  "Return the current system clipboard contents as a string, or nil."
  (or (ignore-errors (gui-get-selection 'CLIPBOARD 'STRING))
    (ignore-errors (current-kill 0 t))))

(defun git-tools--github-pr-parts (url)
  "Return (OWNER REPO NUMBER) when URL is a GitHub pull-request URL.

URL is trimmed.  Return nil when URL is nil, empty, or not a
GitHub pull-request URL."
  (let ((trimmed (and (stringp url) (string-trim url))))
    (when (and trimmed
            (not (string-empty-p trimmed))
            (string-match
              "\\`https?://github\\.com/\\([^/]+\\)/\\([^/]+\\)/pull/\\([0-9]+\\)/?\\'"
              trimmed))
      (list (match-string 1 trimmed)
        (match-string 2 trimmed)
        (match-string 3 trimmed)))))

(defun git-tools--github-pr-number (url)
  "Return the PR number as a string if URL looks like a GitHub PR URL.
Return nil otherwise (including when URL is nil or empty)."
  (nth 2 (git-tools--github-pr-parts url)))

(defun git-tools--github-pr-url-from-clipboard-or-prompt ()
  "Return a GitHub pull-request URL from the clipboard or a prompt.

If the clipboard holds a GitHub pull-request URL, return it.
Otherwise prompt until one is entered."
  (let ((clip (git-tools--clipboard-string)))
    (if (git-tools--github-pr-parts clip)
      (string-trim clip)
      (let (url)
        (while (not url)
          (let ((typed (string-trim
                         (read-string "GitHub pull request URL: "))))
            (if (git-tools--github-pr-parts typed)
              (setq url typed)
              (message "That doesn't look like a GitHub pull request URL; try again.")
              (sit-for 1))))
        url))))

(defun git-tools--pr-number-from-clipboard-or-prompt ()
  "Return a GitHub PR number, taken from the clipboard if possible.
If the clipboard holds a string that looks like a GitHub pull
request URL, extract and return its PR number.  Otherwise (empty
clipboard, or a URL that doesn't match), prompt interactively,
re-prompting until a valid GitHub PR URL is entered."
  (nth 2 (git-tools--github-pr-parts
           (git-tools--github-pr-url-from-clipboard-or-prompt))))

(defun git-tools--default-copy-dir ()
  "Compute the default destination directory: ~/wip/RELATIVE-PATH/BRANCH.
RELATIVE-PATH is the git repo's root expressed relative to the user's
home directory (or to `/' if the repo is outside the home directory),
preserving any intermediate directories — see
`git-tools--project-relative-path'.  BRANCH is the current branch."
  (let* ((root (or (git-tools--project-root)
                 (error "Not inside a git repository")))
          (default-directory root)
          (relative-path (git-tools--project-relative-path root))
          (branch (magit-get-current-branch))
          (subdir (if (string-empty-p relative-path)
                    branch
                    (concat relative-path "/" branch))))
    (expand-file-name subdir "~/wip")))

(defun git-tools--nonempty-lines (str)
  "Split STR into lines, trimmed, dropping empty lines."
  (delq nil
    (mapcar (lambda (line)
              (setq line (string-trim line))
              (unless (string-empty-p line) line))
      (split-string str "\n"))))

(defun git-tools--commit-list (commit-count)
  "Return the last COMMIT-COUNT commit hashes on HEAD, oldest first."
  (git-tools--nonempty-lines
    (shell-command-to-string
      (format "git log --reverse --format=%%H -%d" commit-count))))

(defun git-tools--commit-files (commit)
  "Return list of files (relative paths) touched by COMMIT."
  (git-tools--nonempty-lines
    (shell-command-to-string
      (format "git diff-tree --no-commit-id --name-only -r --root %s"
        (shell-quote-argument commit)))))

(defun git-tools--copy-object (spec dest)
  "Write the content of the git object at SPEC to DEST.
SPEC is anything `git show' accepts for a single blob, e.g.
\"HEAD:path/to/file\" for a commit, or \":path/to/file\" for the
current index (staged content).  Creates parent directories of DEST
as needed.  Returns t on success, or nil if SPEC does not resolve to
a blob (e.g. the file was deleted, or is not staged)."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let* ((coding-system-for-read 'no-conversion)
            (coding-system-for-write 'no-conversion)
            (exit-code (call-process "git" nil t nil "show" spec)))
      (when (zerop exit-code)
        (make-directory (file-name-directory dest) t)
        (write-region (point-min) (point-max) dest nil 'quiet nil nil)
        t))))

(defun git-tools--copy-blob (commit file dest)
  "Write the content of FILE as of COMMIT to DEST.
See `git-tools--copy-object' for return value and directory handling."
  (git-tools--copy-object (format "%s:%s" commit file) dest))

(defun git-tools--staged-files ()
  "Return list of files (relative paths) with staged changed files."
  (git-tools--nonempty-lines
    (shell-command-to-string "git diff --cached --name-only")))

(defun git-tools--working-changed-files ()
  "Return list of files (relative paths) that are modified or untracked.
\"Modified\" means the working tree differs from the index — i.e.
unstaged edits to an already-tracked file, whether or not it also has
separate staged changes.  Untracked files are included too.  Files
that are only unstaged-deleted are included as well; callers should
expect `file-exists-p' to fail for those and skip them."
  (let* ((output (shell-command-to-string
                   "git status --porcelain --untracked-files=all"))
          (lines (split-string output "\n" t)))
    (delete-dups
      (delq nil
        (mapcar
          (lambda (line)
            (when (>= (length line) 4)
              (let* ((xy (substring line 0 2))
                      (worktree-status (aref line 1))
                      (path (string-trim (substring line 3))))
                (when (string-match " -> " path)
                  (setq path (car (last (split-string path " -> ")))))
                (when (or (string= xy "??")
                        (memq worktree-status '(?M ?A ?D)))
                  path))))
          lines)))))

;;;###autoload
(defun git-tools-copy-commits (&optional dir commit-count)
  "Copy files from the latest commit or COMMIT-COUNT commits to DIR.

Commits are walked oldest to newest, and each touched file is written
as it existed in that commit, overwriting anything already copied to
DIR from an earlier commit in the range.  A file deleted by a commit
in the range is simply skipped (existing copies of it in DIR are left
alone).

If DIR is omitted, use ~/wip concatenated with the project name and
current branch.  For example, if the git repo is in ~/Projects/myproj
and the current branch is `main', the default destination is
~/wip/myproj/main.

If COMMIT-COUNT is omitted, copy files from the single latest commit.

Interactively:
- No prefix argument: use both defaults (latest commit, default dir).
- Numeric prefix argument N (e.g. `C-u 3 \\[git-tools-copy-commits]'):
  copy files touched by the latest N commits, to the default directory.
- Plain `\\[universal-argument]' (non-numeric prefix): prompt for the
  destination directory, copying only the latest commit.

To specify both a custom directory and a custom commit count, call
this function from Lisp, e.g.:
  (git-tools-copy-commits \"/tmp/out\" 3)"
  (interactive
    (list
      (when (consp current-prefix-arg)
        (read-directory-name "Copy commits to directory: "))
      (unless (consp current-prefix-arg)
        (prefix-numeric-value current-prefix-arg))))
  (let* ((commit-count (max 1 (or commit-count 1)))
          (root (or (git-tools--project-root)
                  (error "Not inside a git repository")))
          (default-directory root)
          (dir (or dir (git-tools--default-copy-dir)))
          (commits (git-tools--commit-list commit-count))
          (copied 0)
          (skipped 0))
    (unless commits
      (user-error "No commits found"))
    (dolist (commit commits)
      (dolist (file (git-tools--commit-files commit))
        (if (git-tools--copy-blob commit file (expand-file-name file dir))
          (setq copied (1+ copied))
          (setq skipped (1+ skipped)))))
    (message "Copied %d file(s) from %d commit(s) to %s%s"
      copied (length commits) dir
      (if (> skipped 0) (format " (%d skipped, likely deleted)" skipped) ""))))

;;;###autoload
(defun git-tools-copy-staged (&optional dir)
  "Copy currently staged files to DIR, using their staged (index) content.

Each file is written as it exists in the index right now — i.e. what
`git commit' would record — not the working-tree version, so any
additional unstaged edits on top of the staged version are not
included.  A staged deletion is skipped (there is no content to copy).

If DIR is omitted, use ~/wip concatenated with the project name and
current branch, same as `git-tools-copy-commits'.

Interactively, a prefix argument (e.g. `\\[universal-argument]
\\[git-tools-copy-staged]') prompts for the destination directory;
with no prefix argument, the default directory is used."
  (interactive
    (list
      (when current-prefix-arg
        (read-directory-name "Copy staged files to directory: "))))
  (let* ((root (or (git-tools--project-root)
                 (error "Not inside a git repository")))
          (default-directory root)
          (dir (or dir (git-tools--default-copy-dir)))
          (files (git-tools--staged-files))
          (copied 0)
          (skipped 0))
    (unless files
      (user-error "No staged files found"))
    (dolist (file files)
      (if (git-tools--copy-object (concat ":" file) (expand-file-name file dir))
        (setq copied (1+ copied))
        (setq skipped (1+ skipped))))
    (message "Copied %d staged file(s) to %s%s"
      copied dir
      (if (> skipped 0) (format " (%d skipped, likely deleted)" skipped) ""))))

;;;###autoload
(defun git-tools-copy-working-changes (&optional dir)
  "Copy modified and untracked working-tree files to DIR.

Copies the current on-disk content of any file that has unstaged
modifications relative to the index, or that is untracked by git, per
`git status'.  This includes files that also have separate staged
changes, since the point is what's currently on disk.  A file that is
unstaged-deleted is skipped, since it no longer exists on disk.

If DIR is omitted, use ~/wip concatenated with the project name and
current branch, same as `git-tools-copy-commits'.

Interactively, a prefix argument (e.g. `\\[universal-argument]
\\[git-tools-copy-working-changes]') prompts for the destination
directory; with no prefix argument, the default directory is used."
  (interactive
    (list
      (when current-prefix-arg
        (read-directory-name "Copy working changes to directory: "))))
  (let* ((root (or (git-tools--project-root)
                 (error "Not inside a git repository")))
          (default-directory root)
          (dir (or dir (git-tools--default-copy-dir)))
          (files (git-tools--working-changed-files))
          (copied 0)
          (skipped 0))
    (unless files
      (user-error "No modified or untracked files found"))
    (dolist (file files)
      (let ((src (expand-file-name file root))
             (dest (expand-file-name file dir)))
        (if (file-exists-p src)
          (progn
            (make-directory (file-name-directory dest) t)
            (copy-file src dest t)
            (setq copied (1+ copied)))
          (setq skipped (1+ skipped)))))
    (message "Copied %d modified/untracked file(s) to %s%s"
      copied dir
      (if (> skipped 0) (format " (%d skipped, likely deleted)" skipped) ""))))

;;;###autoload
(defun git-tools-set-upstream (&optional dir remote)
  "Set the upstream of the current branch to REMOTE/BRANCH in DIR.
DIR is any directory inside the repository and defaults to the
current buffer's directory.  REMOTE defaults to \"origin\".

The branch is the current branch of the repository containing DIR.
If REMOTE/BRANCH already exists (after a quick fetch), the branch is
set to track it with `git branch --set-upstream-to'.  If it does not
exist on the remote yet, offer to publish the branch with
`git push --set-upstream'.

Signal a `user-error' when DIR is not in a git repository, HEAD is
detached, or the push is declined.

Interactively, a prefix argument (e.g. `\\[universal-argument]
\\[git-tools-set-upstream]') prompts for the git directory; with no
prefix argument, the current buffer's repository is used."
  (interactive
    (list
      (when current-prefix-arg
        (read-directory-name "Git repository directory: "
          (git-tools--default-directory) nil t))))
  (let* ((root (or (git-tools--repo-root dir)
                 (user-error "Not inside a git repository: %s"
                   (or dir (git-tools--default-directory)))))
          (default-directory root)
          (remote (or remote "origin"))
          (branch (or (git-tools-current-branch-name root)
                    (user-error "Not on a branch (detached HEAD)")))
          (upstream (format "%s/%s" remote branch))
          (current (magit-get-upstream-branch branch)))
    (if (equal current upstream)
      (message "Branch `%s' already tracks `%s'" branch upstream)
      ;; Refresh the remote-tracking ref; failure just means the
      ;; branch is not on the remote yet.  Ensure the fetch
      ;; refspec first, or the fetch would not update the
      ;; remote-tracking ref this checks below.
      (git-tools--ensure-origin-fetch-refspec root remote)
      (magit-git-success "fetch" remote branch)
      (cond
        ((magit-rev-verify (format "refs/remotes/%s" upstream))
          (magit-run-git "branch"
            (format "--set-upstream-to=%s" upstream) branch)
          (message "Branch `%s' now tracks `%s' in %s"
            branch upstream (abbreviate-file-name root)))
        ((y-or-n-p (format "`%s' does not exist; push `%s' and set upstream? "
                     upstream branch))
          (magit-run-git "push" "--set-upstream" remote branch)
          (message "Pushed `%s' and set upstream to `%s' in %s"
            branch upstream (abbreviate-file-name root)))
        (t
          (user-error "Upstream not set: `%s' does not exist" upstream))))))

(defun git-tools--git-output (&rest args)
  "Run git with ARGS in `default-directory'.
Return (EXIT-CODE . OUTPUT), where OUTPUT is trimmed stdout+stderr."
  (with-temp-buffer
    (let ((code (apply #'call-process "git" nil t nil args)))
      (cons code (string-trim (buffer-string))))))

(defun git-tools--worktree-entries (&optional directory)
  "Return the worktrees of the repository containing DIRECTORY.
Each element is a plist with keys `:path', `:head', `:branch' (a full
ref such as \"refs/heads/main\", or nil), `:bare', `:detached',
`:locked' and `:prunable'.  The first element is the main worktree.
Return nil when DIRECTORY is not in a git repository."
  (when-let* ((root (git-tools--repo-root directory)))
    (let ((default-directory root)
           entries current)
      (let ((result (git-tools--git-output "worktree" "list" "--porcelain")))
        (when (zerop (car result))
          (dolist (line (append (split-string (cdr result) "\n") (list "")))
            (cond
              ((string-empty-p line)
                (when current
                  (push current entries)
                  (setq current nil)))
              ((string-prefix-p "worktree " line)
                (setq current (list :path (substring line 9))))
              ((string-prefix-p "HEAD " line)
                (setq current (plist-put current :head (substring line 5))))
              ((string-prefix-p "branch " line)
                (setq current (plist-put current :branch (substring line 7))))
              ((string= line "bare")
                (setq current (plist-put current :bare t)))
              ((string= line "detached")
                (setq current (plist-put current :detached t)))
              ((string-prefix-p "locked" line)
                (setq current (plist-put current :locked t)))
              ((string-prefix-p "prunable" line)
                (setq current (plist-put current :prunable t)))))))
      (nreverse entries))))

(defun git-tools--worktree-branch-name (entry)
  "Return the short branch name of worktree ENTRY, or nil."
  (when-let* ((ref (plist-get entry :branch)))
    (string-remove-prefix "refs/heads/" ref)))

(defun git-tools--worktree-label (entry)
  "Return a one-line description of worktree ENTRY."
  (let ((branch (git-tools--worktree-branch-name entry))
         (head (plist-get entry :head)))
    (format "%-24s %-8s %s%s%s"
      (cond (branch branch)
        ((plist-get entry :bare) "(bare)")
        (t "(detached)"))
      (if head (substring head 0 (min 7 (length head))) "")
      (abbreviate-file-name (plist-get entry :path))
      (if (plist-get entry :locked) " [locked]" "")
      (if (plist-get entry :prunable) " [prunable]" ""))))

(defun git-tools--worktree-has-submodules-p (path)
  "Return non-nil if the worktree at PATH declares submodules."
  (file-exists-p (expand-file-name ".gitmodules" path)))

(defun git-tools--worktree-dirty-p (path)
  "Return non-nil if the worktree at PATH, or a submodule in it, is dirty.
Submodules count as dirty for uncommitted changes, untracked files, or
a checked-out commit that differs from the one the worktree records."
  (let* ((default-directory (file-name-as-directory path))
          (result (git-tools--git-output
                    "status" "--porcelain" "--ignore-submodules=none")))
    (and (zerop (car result))
      (not (string-empty-p (cdr result))))))

;;;###autoload
(defun git-tools-worktree-list (&optional directory)
  "Return the git worktrees for the repository in DIRECTORY.
DIRECTORY defaults to the repository chosen by
`git-tools-resolve-repository': the current buffer's repository, except
in an org notes buffer, otherwise the repository last worked in.  The
result is a list of plists as described in
`git-tools--worktree-entries'; the first is the main worktree.  When
called interactively, also show the worktrees in the `*Git Worktrees*'
buffer."
  (interactive)
  (let* ((directory (or directory (git-tools-resolve-repository nil t)))
          (root (git-tools--repo-root directory))
          (entries (git-tools--worktree-entries directory)))
    (when (called-interactively-p 'interactive)
      (if (null entries)
        (message "No worktrees found or not a git repository: %s"
          (or directory (git-tools--default-directory)))
        (let ((buffer (get-buffer-create "*Git Worktrees*")))
          (with-current-buffer buffer
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert (format "Worktrees for %s (%d):\n\n"
                        (abbreviate-file-name root) (length entries)))
              (dolist (entry entries)
                (insert (git-tools--worktree-label entry) "\n"))
              (goto-char (point-min))
              (special-mode)))
          (display-buffer buffer))))
    entries))

(defun git-tools--worktree-main-root (root)
  "Return the main worktree path for the repository containing ROOT.
Falls back to ROOT.  This keeps the default location stable when a
command is run from inside a linked worktree."
  (file-name-as-directory
    (or (plist-get (car (git-tools--worktree-entries root)) :path)
      root)))

(defun git-tools--buffer-repository-candidate-p ()
  "Return non-nil when the current buffer's repository may be used implicitly.
False for buffers in or under `org-directory': that repository holds
notes and tasks, not the project worktrees belong to."
  (not (and (boundp 'org-directory)
         (stringp org-directory)
         (not (string-empty-p org-directory))
         (ignore-errors
           (let ((dir (file-name-as-directory
                        (file-truename (git-tools--default-directory))))
                  (org (file-name-as-directory
                         (file-truename (expand-file-name org-directory)))))
             (string-prefix-p org dir))))))

(defun git-tools-resolve-repository (&optional directory include-buffer)
  "Return the git repository root to use for git-tools work.

DIRECTORY, when inside a git repository, wins.  When INCLUDE-BUFFER
is non-nil, the current buffer's repository is considered next, unless
the buffer is under `org-directory'; an org tasks file lives in the
notes repository, which is not the project being worked on.  Then come
`git-tools-last-repository', the repository last used by the worktree
commands or `jira-todo-fetch', and `git-tools-project-directory'.
When none is a repository, ask for a directory, defaulting to the last
known one.

The chosen repository is remembered in `git-tools-last-repository'
and `git-tools-project-directory', returned as the main worktree root
as a directory name."
  (let* ((buffer-root (and include-buffer
                        (git-tools--buffer-repository-candidate-p)
                        (git-tools--repo-root
                          (git-tools--default-directory))))
          (repo (or (and directory (git-tools--repo-root directory))
                  buffer-root
                  (and git-tools-last-repository
                    (git-tools--repo-root git-tools-last-repository))
                  (and git-tools-project-directory
                    (git-tools--repo-root git-tools-project-directory)))))
    (unless repo
      (let* ((default (or (cl-find-if
                            (lambda (dir)
                              (and (stringp dir) (not (string-empty-p dir))
                                (file-directory-p (expand-file-name dir))))
                            (list git-tools-last-repository
                              git-tools-project-directory
                              directory
                              (git-tools--default-directory)))
                        default-directory))
              (chosen (read-directory-name
                        "Git repository: " default nil t)))
        (setq repo (or (git-tools--repo-root chosen)
                     (user-error "%s is not inside a git repository" chosen)))))
    (setq repo (file-name-as-directory
                 (file-truename (git-tools--worktree-main-root repo)))
      git-tools-last-repository repo
      git-tools-project-directory repo)
    repo))

;;;###autoload
(defun git-tools-set-repository (directory)
  "Remember DIRECTORY's git repository for the worktree commands.
The value goes in `git-tools-last-repository', which `jira-todo-fetch'
also uses and `savehist' can keep across sessions.  Signal a
`user-error' when DIRECTORY is not inside a git repository."
  (interactive
    (list (read-directory-name "Git repository: "
            (or (and (stringp git-tools-last-repository)
                  (file-directory-p git-tools-last-repository)
                  git-tools-last-repository)
              default-directory)
            nil t)))
  (let ((repo (git-tools--repo-root directory)))
    (unless repo
      (user-error "%s is not inside a git repository" directory))
    (setq git-tools-last-repository
      (file-name-as-directory (file-truename repo))
      git-tools-project-directory git-tools-last-repository)
    (message "Git repository set to %s"
      (abbreviate-file-name git-tools-last-repository))
    git-tools-last-repository))

(defun git-tools-worktree-base-directory (&optional root)
  "Return the expanded base directory for worktrees of the repo at ROOT.
ROOT defaults to the repository chosen by
`git-tools-resolve-repository'."
  (let ((root (or root (git-tools-resolve-repository nil t))))
    (file-name-as-directory
      (if (and (stringp git-tools-worktree-home)
            (not (string-empty-p git-tools-worktree-home)))
        (expand-file-name git-tools-worktree-home)
        (expand-file-name
          "worktree"
          (file-name-directory
            (directory-file-name (git-tools--worktree-main-root root))))))))

(defun git-tools--worktree-default-path (root branch)
  "Return the default worktree path for BRANCH of the repo at ROOT."
  (expand-file-name
    (concat (git-tools-project-name (git-tools--worktree-main-root root))
      "/"
      (replace-regexp-in-string "[/\\\\]" "-" branch))
    (git-tools-worktree-base-directory root)))

;;;###autoload
(defun git-tools-worktree-create (branch &optional dir directory)
  "Create a worktree for BRANCH and return its directory name.

BRANCH is passed through `git-tools-normalize-branch-name'.  DIR is
the worktree location and defaults to
`git-tools-worktree-base-directory'/REPO/BRANCH (see
`git-tools-worktree-default-path').  DIRECTORY is any directory in
the source repository, resolved by `git-tools-resolve-repository': the
current buffer's repository, except in an org notes buffer, otherwise
the repository last worked in.

If BRANCH exists locally, it is checked out in the new worktree.  If
it only exists as origin/BRANCH, a local tracking branch is created.
Otherwise a new branch is created from the main branch (preferring
origin's copy, after a fetch).  A local BRANCH with no upstream is
set to track origin/BRANCH when that remote-tracking ref is
already known, and a new BRANCH is configured to track
origin/BRANCH (not origin/MAIN) so its first push creates the
remote branch with tracking in place.

Signal a `user-error' when BRANCH is already checked out in another
worktree, DIR exists and is not empty, or git fails.

Interactively, a prefix argument prompts for the worktree directory."
  (interactive
    (list (read-string "Worktree branch: ")
      (when current-prefix-arg
        (read-directory-name "Worktree directory: "
          (git-tools-worktree-base-directory
            (git-tools-resolve-repository nil t))))))
  (let* ((root (git-tools-resolve-repository directory t))
          (default-directory root)
          (branch (git-tools-normalize-branch-name (string-trim branch)))
          (_ (when (string-empty-p branch)
               (user-error "Branch name is empty")))
          (dest (directory-file-name
                  (expand-file-name
                    (or dir (git-tools--worktree-default-path root branch)))))
          (in-use (seq-find
                    (lambda (entry)
                      (equal (git-tools--worktree-branch-name entry) branch))
                    (git-tools--worktree-entries root))))
    (when in-use
      (user-error "Branch `%s' is already checked out in %s"
        branch (plist-get in-use :path)))
    (when (and (file-exists-p dest)
            (not (and (file-directory-p dest)
                   (null (directory-files dest nil "\\`[^.]\\|\\`\\.[^.]" t)))))
      (user-error "Worktree path exists and is not empty: %s" dest))
    (make-directory (file-name-directory dest) t)
    (let* ((action (cond ((magit-branch-p branch) 'local)
                           ((magit-branch-p (concat "origin/" branch))
                            'remote)
                           (t 'new)))
            (args
             (cond
               ((eq action 'local)
                 (list "worktree" "add" dest branch))
               ((eq action 'remote)
                 (list "worktree" "add" "--track" "-b" branch dest
                   (concat "origin/" branch)))
               (t
                 (let ((main (or (git-tools-main-branch-name root)
                               (user-error
                                 "Could not determine main branch for %s" root))))
                   (git-tools--ensure-origin-fetch-refspec root)
                   (magit-git-success "fetch" "origin")
                   ;; --no-track: a new branch must not inherit
                   ;; tracking of origin/MAIN; it is configured
                   ;; below to track origin/BRANCH instead.
                   (list "worktree" "add" "--no-track" "-b" branch dest
                     (if (magit-branch-p (concat "origin/" main))
                       (concat "origin/" main)
                       main))))))
            (result (apply #'git-tools--git-output args)))
      (unless (zerop (car result))
        (user-error "Add git worktree failed: %s" (cdr result)))
      (pcase action
        ('local
         ;; Track origin/BRANCH when already known locally and
         ;; BRANCH had no upstream; no fetch on this path.
         (git-tools--ensure-branch-tracks-origin root branch))
        ('remote
         (git-tools--ensure-branch-tracks-origin root branch))
        ('new
         (git-tools--configure-new-branch-origin-tracking dest branch)))
      (when (and git-tools-worktree-init-submodules
              (git-tools--worktree-has-submodules-p dest))
        (let* ((default-directory (file-name-as-directory dest))
                (sub (git-tools--git-output
                       "submodule" "update" "--init" "--recursive")))
          (unless (zerop (car sub))
            (message "Worktree created, but submodule init failed: %s"
              (cdr sub)))))
      (when (fboundp 'magit-refresh)
        (magit-refresh))
      (message "Created worktree for `%s' at %s"
        branch (abbreviate-file-name dest))
      (file-name-as-directory dest))))

;;;###autoload
(defun git-tools-worktree-delete
    (&optional path force directory force-branch)
  "Remove the worktree at PATH.

PATH defaults to a worktree chosen with `completing-read' from the
linked worktrees of the repository in DIRECTORY, resolved by
`git-tools-resolve-repository' (the main worktree is never offered).
Refuse to remove the worktree containing `default-directory'.  When
FORCE is non-nil, pass `--force' so a
dirty or locked worktree is removed; otherwise, if git refuses,
offer to retry with force.  FORCE-BRANCH likewise force-deletes
the local branch with `git branch -D' without asking.

After removal, kill buffers visiting files under PATH and offer to
delete the worktree's local branch with `git branch -d'; if that
refuses (for example, the branch is not fully merged), offer to
force-delete it with `-D'.

Interactively, confirm first, a prefix argument sets FORCE, and a
double prefix argument also sets FORCE-BRANCH."
  (interactive
    (list nil current-prefix-arg nil
      (and (>= (prefix-numeric-value current-prefix-arg) 16) t)))
  (let* ((interactive-p (called-interactively-p 'interactive))
          (buffer-directory (git-tools--default-directory))
          (root (git-tools-resolve-repository directory t))
          (default-directory (file-name-as-directory root))
          (linked (seq-remove (lambda (entry) (plist-get entry :bare))
                    (cdr (git-tools--worktree-entries root))))
          (choices (mapcar (lambda (entry)
                             (cons (git-tools--worktree-label entry) entry))
                     linked))
          (entry (cond
                   (path
                     (or (seq-find (lambda (e)
                                     (file-equal-p (plist-get e :path) path))
                           linked)
                       (user-error "%s is not a linked worktree" path)))
                   ((null choices)
                     (user-error "No linked worktrees in %s" root))
                   (t (cdr (assoc (completing-read "Delete worktree: "
                                    (mapcar #'car choices) nil t)
                             choices)))))
          (target (plist-get entry :path))
          (branch (git-tools--worktree-branch-name entry)))
    (when (file-in-directory-p (expand-file-name buffer-directory) target)
      (user-error "Cannot delete the worktree you are currently in: %s" target))
    (when (and interactive-p
            (not (y-or-n-p (format "Remove worktree %s? "
                             (abbreviate-file-name target)))))
      (user-error "Worktree not removed"))
    (let* ((submodules (git-tools--worktree-has-submodules-p target))
            (force-now (or force submodules)))
      (when (and submodules (not force)
              (git-tools--worktree-dirty-p target)
              (not (y-or-n-p
                     (format "%s has uncommitted changes (possibly in a submodule).  Remove anyway? "
                       (abbreviate-file-name target)))))
        (user-error "Worktree not removed"))
      (let ((result (apply #'git-tools--git-output
                      (append '("worktree" "remove")
                        (and force-now '("--force"))
                        (list target)))))
        (when (and (not (zerop (car result))) (not force-now)
                (y-or-n-p (format "%s\nForce removal? " (cdr result))))
          (setq result (git-tools--git-output
                         "worktree" "remove" "--force" target)))
        (unless (zerop (car result))
          (user-error "Remove git worktree failed: %s" (cdr result)))))
    ;; Don't leave buffers pointing at files that no longer exist.
    (dolist (buf (buffer-list))
      (when-let* ((file (buffer-file-name buf)))
        (when (file-in-directory-p file target)
          (kill-buffer buf))))
    (message "Removed worktree %s" (abbreviate-file-name target))
    (when (and branch (magit-branch-p branch)
            (or force-branch
              (y-or-n-p (format "Also delete local branch `%s'? " branch))))
      (let* ((result (git-tools--git-output
                       "branch" (if force-branch "-D" "-d") branch)))
        (cond
          ((zerop (car result))
            (message "Removed worktree and deleted branch `%s'%s"
              branch (if force-branch " (forced)" "")))
          ((and (not force-branch)
             (y-or-n-p
               (format "%s\nForce-delete branch `%s' anyway? "
                 (cdr result) branch)))
            (let ((forced (git-tools--git-output "branch" "-D" branch)))
              (if (zerop (car forced))
                  (message "Removed worktree and force-deleted branch `%s'"
                    branch)
                (message "Worktree removed; branch `%s' kept: %s"
                  branch (cdr forced)))))
          (t
            (message "Worktree removed; branch `%s' kept: %s"
              branch (cdr result))))))
    (when (fboundp 'magit-refresh)
      (magit-refresh))
    t))

(provide 'git-tools)
;;; git-tools.el ends here
