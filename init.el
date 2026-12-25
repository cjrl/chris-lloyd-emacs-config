;; -*- lexical-binding: t; -*-

;; early-init.el keeps the first frame hidden.  An X window is black until
;; Emacs paints it, so give it the theme's background before showing it.
(when (display-graphic-p)
  (unwind-protect
      (ignore-errors
        (call-process (expand-file-name "scripts/x-window-background.py"
                                        user-emacs-directory)
                      nil nil nil
                      (frame-parameter nil 'outer-window-id) "002b36"))
    (make-frame-visible))

  ;; Then draw nothing until startup is over, so the mode line and the theme
  ;; appear once, finished, rather than changing shape along the way.
  (unless init-file-debug
    (setq inhibit-redisplay t)
    (defun my-reveal-frame (&rest _)
      "Start drawing; also called early if Emacs needs to ask something."
      (when inhibit-redisplay
        (setq inhibit-redisplay nil)
        (remove-hook 'minibuffer-setup-hook #'my-reveal-frame)
        (redraw-display)))
    (add-hook 'window-setup-hook #'my-reveal-frame 90)
    (add-hook 'minibuffer-setup-hook #'my-reveal-frame)
    ;; In case startup stops and waits for anything else.
    (run-with-timer 12 nil #'my-reveal-frame)))

(setq package-enable-at-startup nil)

;; pdf-tools loads package.el itself, which makes straight warn about duplicate
;; packages.  There are none: ~/.emacs.d/elpa holds only signing keys.
(require 'warnings)
(add-to-list 'warning-suppress-log-types '(straight package))
;; Only errors open the *Warnings* window; milder ones are just logged there.
(setq warning-minimum-level :error)

(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name
	"straight/repos/straight.el/bootstrap.el"
	(or (bound-and-true-p straight-base-dir)
	    user-emacs-directory)))
      (bootstrap-version 7))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
	(url-retrieve-synchronously
	 "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
	 'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

(straight-use-package 'use-package)
(setq straight-use-package-by-default t)
(setq straight-fix-flycheck-ld-library-path t)

(straight-use-package '(cond-let :type git :host github :repo "tarsius/cond-let"))
(require 'cond-let)
(straight-use-package '(transient :type git :host github :repo "magit/transient"))
;; (eval-after-load "transient" '(debug))

(use-package org)

(use-package solarized-theme
  :straight t
  :config
  (load-theme 'solarized-dark t))


(org-babel-load-file "~/.emacs.d/config.org")
(org-babel-load-file "~/.emacs.d/lean.org")

;; Performance settings (Lean-specific settings live in lean.org).

;;; ============================================================================
;;; EMACS CORE PERFORMANCE SETTINGS
;;; ============================================================================

;; Increase garbage collection threshold dramatically (default is ~800KB)
;; Set to 100MB during normal operation, 1GB during startup
(setq gc-cons-threshold 100000000) ; 100MB
(setq gc-cons-percentage 0.6)

;; Increase during startup, then reset
(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold 100000000
                  gc-cons-percentage 0.6)))

;; Increase the amount of data Emacs reads from processes
(setq read-process-output-max (* 1024 1024 4)) ; 4MB (default is 4KB)

;; Maximum output from a single LSP response
(setq lsp-response-timeout 60) ; Give LSP more time for complex operations

;;; ============================================================================
;;; LSP-MODE PERFORMANCE SETTINGS
;;; ============================================================================

(with-eval-after-load 'lsp-mode
  ;; Increase LSP file watch limit
  ;; (setq lsp-file-watch-threshold 10000)
  
  ;; Disable some expensive features that may not be needed
  ;; (setq lsp-enable-file-watchers t) ; Keep enabled but with high threshold
  ;; (setq lsp-enable-text-document-color nil) ; Disable unless you need it
  
  ;; Aggressive lens and semantic tokens
  (setq lsp-lens-enable t)
  ;; (setq lsp-semantic-tokens-enable t)
  
  ;; Speed up modeline updates
  (setq lsp-modeline-diagnostics-enable t)
  (setq lsp-modeline-code-actions-enable t)
  (setq lsp-headerline-breadcrumb-enable t)
  
  ;; Increase completion timeout
  (setq lsp-completion-provider :none) ; We'll configure company separately
  ;; (setq lsp-completion-show-detail t)
  ;; (setq lsp-completion-show-kind t)
  
  ;; Aggressive idle delays (make LSP update faster)
  (setq lsp-idle-delay 0.5) 
  
  ;; Enable aggressive logging for debugging (disable if not needed)
  (setq lsp-log-io nil) ; Set to t only for debugging
  
  ;; Increase workspace settings
  (setq lsp-restart 'auto-restart)
  (setq lsp-session-file (expand-file-name ".lsp-session-v1" user-emacs-directory))
  
  ;; Enable all features - we have the resources
  ;; (setq lsp-enable-snippet t)
  ;; (setq lsp-enable-folding t)
  ;; (setq lsp-enable-imenu t)
  ;; (setq lsp-enable-on-type-formatting t)
  ;; (setq lsp-enable-indentation t))
  )
;;; ============================================================================
;;; COMPANY-MODE PERFORMANCE SETTINGS
;;; ============================================================================

(with-eval-after-load 'company
  ;; Aggressive completion settings
  (setq company-minimum-prefix-length 2) ; Start completing after 1 char
  ;; (setq company-idle-delay 0.0) ; Show completions immediately
  ;; (setq company-tooltip-idle-delay 0.0) ; Show tooltip immediately
  
  ;; Increase candidate limits
  ;; (setq company-tooltip-limit 5) ; Show more candidates
  ;; (setq company-candidates-length 1000) ; Cache more candidates
  
  ;; Performance optimizations
  (setq company-async-timeout 10) ; Give async backends more time
  (setq company-async-wait 0.1)
  
  ;; Better completion experience
  (setq company-tooltip-align-annotations t)
  (setq company-require-match nil)
  (setq company-selection-wrap-around t)
  
  ;; Transformers for better sorting
  (setq company-transformers '(company-sort-by-occurrence
			       company-sort-by-backend-importance))
  
  ;; Make company faster by disabling some features if needed
  ;; (setq company-dabbrev-downcase nil)
  ;; (setq company-dabbrev-ignore-case t)
  )

;;; ============================================================================
;;; FLYCHECK PERFORMANCE (if using)
;;; ============================================================================

(with-eval-after-load 'flycheck
  ;; Aggressive checking
  (setq flycheck-check-syntax-automatically '(save mode-enabled idle-change))
  (setq flycheck-idle-change-delay 2) ; Check after 0.5s of idle
  (setq flycheck-idle-buffer-switch-delay 2)
  
  ;; Display errors faster
  (setq flycheck-display-errors-delay 2))

;;; ============================================================================
;;; ADDITIONAL EMACS OPTIMIZATIONS
;;; ============================================================================

;; Faster font rendering
;; (setq inhibit-compacting-font-caches t)

;; Reduce cursor lag
(setq auto-window-vscroll nil)

;; Faster scrolling
;; (setq fast-but-imprecise-scrolling t)
;; (setq scroll-conservatively 101)
;; (setq scroll-margin 0)
;; (setq scroll-preserve-screen-position t)

;; Don't use dialog boxes (they're slow)
(setq use-dialog-box nil)

;; Increase undo limits (we have RAM to spare)
(setq undo-limit 800000)
(setq undo-strong-limit 12000000)
(setq undo-outer-limit 120000000)

;; Bidirectional text performance (if not using RTL languages)
;; (setq-default bidi-display-reordering nil)
;; (setq bidi-inhibit-bpa t)

;;; ============================================================================
;;; NATIVE COMPILATION (if using Emacs 28+)
;;; ============================================================================

(when (and (fboundp 'native-comp-available-p)
           (native-comp-available-p))
  (setq native-comp-async-report-warnings-errors nil)
  (setq native-comp-deferred-compilation t)
  (setq native-comp-speed 2)) ; Maximum optimization

;;; ============================================================================
;;; DEBUGGING HELPERS
;;; ============================================================================

;; Uncomment these to diagnose performance issues:
;; (setq lsp-log-io t) ; Log all LSP communication
;; (setq eglot-events-buffer-config (quote (:size 2000000 :format full))) ; log Lean traffic

;; Add this to see GC statistics
;; (setq garbage-collection-messages t)

(defun lsp-booster--advice-json-parse (old-fn &rest args)
  "Try to parse bytecode instead of json."
  (or
   (when (equal (following-char) ?#)
     (let ((bytecode (read (current-buffer))))
       (when (byte-code-function-p bytecode)
         (funcall bytecode))))
   (apply old-fn args)))
(advice-add (if (progn (require 'json)
                       (fboundp 'json-parse-buffer))
                'json-parse-buffer
              'json-read)
            :around
            #'lsp-booster--advice-json-parse)

(defun lsp-booster--advice-final-command (old-fn cmd &optional test?)
  "Prepend emacs-lsp-booster command to lsp CMD."
  (let ((orig-result (funcall old-fn cmd test?)))
    (if (and (not test?)                             ;; for check lsp-server-present?
             (not (file-remote-p default-directory)) ;; see lsp-resolve-final-command, it would add extra shell wrapper
             lsp-use-plists
             (not (functionp 'json-rpc-connection))  ;; native json-rpc
             (executable-find "emacs-lsp-booster"))
        (progn
          (when-let ((command-from-exec-path (executable-find (car orig-result))))  ;; resolve command from exec-path (in case not found in $PATH)
            (setcar orig-result command-from-exec-path))
          (message "Using emacs-lsp-booster for %s!" orig-result)
          (cons "emacs-lsp-booster" orig-result))
      orig-result)))
(advice-add 'lsp-resolve-final-command :around #'lsp-booster--advice-final-command)
