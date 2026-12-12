;;; cjrl-lean.el --- Personal Lean 4 editing commands -*- lexical-binding: t -*-

;;; Commentary:

;; Small commands used from lean.org.  They live in their own file so
;; they can be unit-tested (see test/cjrl-lean-test.el, `make test').

;;; Code:

(require 'compile)
(require 'subr-x)

(declare-function lean4-project-root "lean4-mode")
(declare-function ansi-color-compilation-filter "ansi-color")

;;;; #check / #eval toggling

(defconst cjrl-lean--command-regexp "#\\(check\\|eval\\)\\_>[ \t]*"
  "Matches a leading #check or #eval command and the space after it.")

(defun cjrl-lean--toggle-command (command)
  "Toggle COMMAND (\"check\" or \"eval\") at the start of the current line.
If the line starts with #COMMAND, remove it.  If it starts with the
other command, replace it with #COMMAND.  Otherwise insert #COMMAND.
Indentation is preserved, and point stays on the same text."
  (save-excursion
    (back-to-indentation)
    (if (looking-at cjrl-lean--command-regexp)
        (if (equal (match-string 1) command)
            (replace-match "")
          (replace-match (concat "#" command " ")))
      (insert "#" command " "))))

(defun lean-toggle-check ()
  "Toggle a #check command at the start of the current line."
  (interactive)
  (cjrl-lean--toggle-command "check"))

(defun lean-toggle-eval ()
  "Toggle an #eval command at the start of the current line."
  (interactive)
  (cjrl-lean--toggle-command "eval"))

;;;; Mathlib CI checks

(defun cjrl-lean--module-name (file root)
  "Return the Lean module name of FILE inside project ROOT."
  (string-replace "/" "."
                  (file-name-sans-extension (file-relative-name file root))))

(defun cjrl-lean--ci-command (module)
  "Return the shell command running Mathlib's pre-push checks on MODULE."
  (format "lake build && lake exe lint-style --fix && lake exe runLinter %s"
          (shell-quote-argument module)))

(defun cjrl-lean--revert-unmodified (root)
  "Revert buffers under ROOT whose files changed on disk.
Buffers with unsaved edits are left alone."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (and buffer-file-name
                 (file-in-directory-p buffer-file-name root)
                 (not (buffer-modified-p))
                 (not (verify-visited-file-modtime buf)))
        (revert-buffer t t t)))))

(defun mathlib4-run-ci-checks ()
  "Run lake build, the style linter (with --fix) and the environment linters.
The linters run on the current file's module, in the project root.
Output goes to a compilation buffer docked at the bottom.  Files
rewritten by `lint-style --fix' are reverted when it finishes."
  (interactive)
  (unless buffer-file-name
    (user-error "This buffer is not visiting a file"))
  (require 'ansi-color)
  (let* ((root (lean4-project-root))
         (default-directory root)
         (module (cjrl-lean--module-name buffer-file-name root))
         (display-buffer-alist
          (cons '("\\*mathlib CI\\*"
                  (display-buffer-reuse-window display-buffer-at-bottom)
                  (window-height . 0.3))
                display-buffer-alist)))
    (save-some-buffers (not compilation-ask-about-save))
    (with-current-buffer (compilation-start (cjrl-lean--ci-command module) nil
                                            (lambda (_) "*mathlib CI*"))
      (add-hook 'compilation-filter-hook #'ansi-color-compilation-filter nil t)
      (add-hook 'compilation-finish-functions
                (lambda (&rest _) (cjrl-lean--revert-unmodified root))
                nil t))))

(provide 'cjrl-lean)
;;; cjrl-lean.el ends here
