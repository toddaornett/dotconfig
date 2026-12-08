;;; term-tools.el --- Prevent system from sleeping -*- lexical-binding: t -*-
;;; Copyright (C) 2025 Todd Ornett
;;
;; Author: Todd Ornett <toddgh@acquirus.com>
;; Maintainer: Todd Ornett <toddgh@acquirus.com>
;; Created: December 8, 2026
;; Modified: December 8, 2026
;; Version: 0.0.1
;; Keywords: terminals, processes, convenience, files, vterm
;; Package-Requires: ((emacs "29.1"))
;; Homepage: https://github.com/toddaornett/dotconfig
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; terminal conveniences
;;
;;; Code:

(defun term-tools--directory-at-point ()
  "Return the resolved directory for the file or folder path at point."
  (let* ((raw-path (thing-at-point 'filename t))
          (expanded (and raw-path (expand-file-name raw-path))))
    (cond
      ((and expanded (file-directory-p expanded))
        (file-name-as-directory expanded))
      ((and expanded (file-exists-p expanded))
        (file-name-directory expanded))
      (t (user-error "No valid path found at point")))))

;;;###autoload
(defun term-tools-vterm (&optional arg)
  "Open vterm in the current directory, or at point with prefix ARG."
  (interactive "P")
  (let ((default-directory
          (if arg
            (term-tools--directory-at-point)
            default-directory)))
    (+vterm/toggle t)))

(provide 'term-tools)
;;; term-tools.el ends here
