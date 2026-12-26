;;; startup-gui.el --- Check a real startup in a window -*- lexical-binding: t -*-

;;; Commentary:

;; Usage: xvfb-run -a emacs -l test/startup-gui.el   (or `make gui')
;;
;; A normal, graphical startup: early-init.el hides the first frame and
;; init.el holds back drawing until the end, so a mistake there can leave
;; Emacs running with no window to see.  Batch mode skips all of that.
;; Prints its results to stderr; exits non-zero if a check fails.

;;; Code:

(require 'seq)

(defvar startup-gui-failures 0)

(defun startup-gui-check (what ok &optional detail)
  "Report check WHAT, which passed if OK; print DETAIL on failure."
  (princ (format "%s %s%s\n" (if ok "  ok  " "  FAIL") what
                 (if (or ok (not detail)) "" (format "  -- %S" detail)))
         #'external-debugging-output)
  (unless ok (setq startup-gui-failures (1+ startup-gui-failures))))

(defun startup-gui-run ()
  "Run the checks, then exit."
  (let ((warnings (and (get-buffer "*Warnings*")
                       (with-current-buffer "*Warnings*" (buffer-string)))))
    (startup-gui-check "init.el ran to its end"
                       (and (not init-file-had-error)
                            (advice-member-p #'lsp-booster--advice-final-command
                                             'lsp-resolve-final-command)))
    (startup-gui-check "no package failed to set up"
                       (not (and warnings (string-match-p "Error (" warnings)))
                       warnings))
  (startup-gui-check "the window is visible" (eq (frame-visible-p (selected-frame)) t))
  (startup-gui-check "Emacs is drawing" (not inhibit-redisplay))
  (startup-gui-check "the theme's background is set"
                     (equal (frame-parameter nil 'background-color) "#002b36")
                     (frame-parameter nil 'background-color))
  (startup-gui-check "no menu bar, tool bar or scroll bar"
                     (seq-every-p (lambda (bar) (memq (frame-parameter nil bar) '(0 nil)))
                                  '(menu-bar-lines tool-bar-lines vertical-scroll-bars)))
  (startup-gui-check "evil is on in the first buffer" (bound-and-true-p evil-local-mode))
  (setq kill-emacs-hook nil
        confirm-kill-emacs nil)
  (kill-emacs (if (zerop startup-gui-failures) 0 1)))

;; After `window-setup-hook', which ends startup, and one redisplay.
(add-hook 'window-setup-hook (lambda () (run-with-timer 1 nil #'startup-gui-run)) 95)

;;; startup-gui.el ends here
