;;; startup-smoke.el --- Load the real config and exercise the Lean setup -*- lexical-binding: t -*-

;;; Commentary:

;; Usage: emacs -Q --batch -l test/startup-smoke.el   (or `make smoke')
;;
;; Loads ~/.emacs.d/init.el exactly as a normal startup would, then opens
;; a file in a throwaway Lake project and checks that lean4-mode, Eglot,
;; diagnostics, the goal buffer and the personal settings all work
;; together.  Exits non-zero on the first failure.

;;; Code:

(require 'cl-lib)

(defvar smoke-failures 0)
(defvar smoke-timeout 90)

(defun smoke-check (what ok &optional detail)
  "Report check WHAT, which passed if OK; print DETAIL on failure."
  (princ (format "%s %s%s\n" (if ok "  ok  " "  FAIL") what
                 (if (or ok (not detail)) "" (format "  -- %S" detail))))
  (unless ok (cl-incf smoke-failures))
  ok)

(defun smoke-wait (pred)
  "Process events until PRED is non-nil or `smoke-timeout' passes."
  (let ((deadline (+ (float-time) smoke-timeout)) result)
    (while (and (not (setq result (ignore-errors (funcall pred))))
                (< (float-time) deadline))
      (accept-process-output nil 0.1))
    result))

;;;; 1. Load the config

(load (expand-file-name "early-init.el" user-emacs-directory) t t)
(setq user-init-file (expand-file-name "init.el" user-emacs-directory))
(let ((t0 (float-time))
      (err (condition-case e (progn (load user-init-file nil t) nil)
             (error e))))
  (smoke-check (format "init.el loads (%.1fs)" (- (float-time) t0)) (null err) err))

(require 'lean4-mode)
(smoke-check "lean4-mode comes from the cjrl fork"
             (string-match-p "cjrl/lean4-mode"
                             (shell-command-to-string
                              (format "git -C %s remote get-url origin"
                                      (shell-quote-argument
                                       (file-name-directory
                                        (file-truename (locate-library "lean4-mode.el"))))))))
(smoke-check "Flymake keeps its global auto-start default"
             (default-value 'flymake-start-on-flymake-mode))
(smoke-check "lean.org settings applied"
             (and (eq lean4-info-plain nil)
                  (equal lean4-server-arguments '("-M" "24000" "-j" "12"))))
(smoke-check "eglot traffic logging disabled"
             (equal (plist-get eglot-events-buffer-config :size) 0))
(smoke-check "helper commands autoloaded"
             (cl-every #'fboundp '(lean-toggle-check lean-toggle-eval mathlib4-run-ci-checks)))
(smoke-check "czm advice installed on the info buffer"
             (advice-member-p #'czm-lean4-info-buffer-redisplay 'lean4-info-buffer-redisplay))

;;;; 2. Open a Lean project

(defvar smoke-project (file-name-as-directory (make-temp-file "lean-smoke-" t)))
(add-hook 'kill-emacs-hook (lambda () (delete-directory smoke-project t)))

(let ((version (with-temp-buffer
                 (call-process "lean" nil t nil "--version")
                 (goto-char (point-min))
                 (and (re-search-forward "version \\([0-9][^ ,]*\\)" nil t)
                      (match-string 1)))))
  (with-temp-file (expand-file-name "lean-toolchain" smoke-project)
    (insert "leanprover/lean4:v" version "\n")))
(with-temp-file (expand-file-name "lakefile.toml" smoke-project)
  (insert "name = \"smoke\"\n\n[[lean_lib]]\nname = \"Smoke\"\n"))
(with-temp-file (expand-file-name "Smoke.lean" smoke-project)
  (insert "theorem swap (p q : Prop) (hp : p) (hq : q) : q ∧ p := by\n"
          "  constructor\n  · exact hq\n  · exact hp\n\n"
          "def oops : Nat := missing\n"))

(let ((buf (find-file-noselect (expand-file-name "Smoke.lean" smoke-project))))
  (set-window-buffer (selected-window) buf)
  (with-current-buffer buf
    (smoke-check "lean4-mode active" (derived-mode-p 'lean4-mode))
    (smoke-check "evil-lean4-mode on: `it' is a tactic, `ia' its own, not evil-args'"
                 (and (bound-and-true-p evil-lean4-mode)
                      (save-excursion
                        (goto-char (point-min))
                        (search-forward "exact hq")
                        (evil-normal-state)
                        (and (eq (key-binding ")") #'evil-lean4-forward-step)
                             (progn (evil-operator-state)
                                    (prog1 (eq (key-binding "ia") #'evil-lean4-inner-item)
                                      (evil-normal-state)))
                             (equal (seq-take (evil-lean4-inner-step 1) 2)
                                    (list (- (point) (length "exact hq")) (point)))))))
    (smoke-check "abbreviations on, no input method in the way"
                 (and lean4-abbrev-mode (not current-input-method)
                      (not (bound-and-true-p evil-input-method))))
    (smoke-check "company backends set" (equal company-backends '((company-capf company-dabbrev))))

    (smoke-check "compile-command is lake build" (string-prefix-p "lake build" compile-command))
    (smoke-check "no eldoc popup follows the cursor, but it can be asked for"
                 (and (not (bound-and-true-p eldoc-box-hover-mode))
                      (commandp 'eldoc-box-help-at-point)))
    (smoke-check "aggressive-indent off" (not (bound-and-true-p aggressive-indent-mode)))

    (run-hooks 'post-command-hook)      ; eglot-ensure connects from here
    (let* ((t0 (float-time))
           (connected (smoke-wait #'eglot-current-server))
           (t1 (float-time))
           (diags (smoke-wait (lambda ()
                                (seq-some (lambda (d) (string-match-p "missing" (flymake-diagnostic-text d)))
                                          (flymake-diagnostics))))))
      (smoke-check (format "server connects (%.2fs)" (- t1 t0)) connected)
      (smoke-check (format "diagnostics arrive (%.2fs after connect)" (- (float-time) t1)) diags)
      (smoke-check "server got -M/-j"
                   (member "24000" (process-command (jsonrpc--process (eglot-current-server))))))

    ;; Widget-mode goals, through the czm advice.
    (let ((lean4-info-refresh-even-if-invisible t))
      (lean4-ensure-info-buffer lean4-info-buffer-name)
      (goto-char (point-min))
      (search-forward "exact hq")
      (goto-char (match-beginning 0))
      (with-current-buffer lean4-info-buffer-name
        (let ((inhibit-read-only t)) (erase-buffer)))
      (let* ((t0 (float-time))
             (shown (progn (lean4-info-buffer-refresh)
                           (smoke-wait (lambda ()
                                         (with-current-buffer lean4-info-buffer-name
                                           (string-match-p "⊢ q" (buffer-string))))))))
        (smoke-check (format "goal buffer shows the goal (%.2fs)" (- (float-time) t0)) shown)))

    ;; Type in evil's insert state, as you would, with key-chord active.
    (save-excursion
      (goto-char (point-max))
      (when (fboundp 'evil-insert-state) (evil-insert-state))
      (dolist (c (string-to-list "-- \\alpha \\to \\<x"))
        (let ((last-command-event c) (this-command 'self-insert-command))
          (self-insert-command 1 c)
          (run-hooks 'post-command-hook)))
      (when (fboundp 'evil-normal-state) (evil-normal-state))
      (smoke-check "\\alpha \\to \\<x typed in evil insert state"
                   (string-suffix-p "-- α → ⟨x⟩" (buffer-substring (line-beginning-position) (line-end-position)))
                   (buffer-substring (line-beginning-position) (line-end-position)))
      (smoke-check "key-chord still owns input-method-function"
                   (or (not (bound-and-true-p key-chord-mode))
                       (eq input-method-function #'key-chord-input-method)))
      (delete-region (line-beginning-position) (line-end-position))
      ;; Eglot sends edits from an idle timer, which batch mode never runs.
      (eglot--signal-textDocument/didChange)
      (smoke-check "diagnostics still current after editing"
                   (smoke-wait (lambda ()
                                 (seq-some (lambda (d) (string-match-p "missing" (flymake-diagnostic-text d)))
                                           (flymake-diagnostics))))))

    ;; RET indents from context in evil's insert state.
    (save-excursion
      (goto-char (point-min))
      (search-forward ":= by")
      (when (fboundp 'evil-insert-state) (evil-insert-state))
      (let ((this-command 'lean4-newline-and-indent))
        (call-interactively (key-binding (kbd "RET"))))
      (smoke-check "RET after `:= by' indents by 2 in evil insert state"
                   (and (eq (key-binding (kbd "RET")) #'lean4-newline-and-indent)
                        (= (current-column) 2))
                   (list (key-binding (kbd "RET")) (current-column)))
      ;; Undo the newline and indentation we just inserted.
      (delete-region (line-end-position 0) (line-end-position))
      (when (fboundp 'evil-normal-state) (evil-normal-state)))
    ;; After a top-level line (here an import), RET and evil's o stay at column 0.
    (save-excursion
      (goto-char (point-min))
      (insert "public import Mathlib.LinearAlgebra.Matrix.Notation\n")
      (forward-line -1)
      (end-of-line)
      (when (fboundp 'evil-insert-state) (evil-insert-state))
      (call-interactively (key-binding (kbd "RET")))
      (let ((ret-col (current-column)))
        (delete-region (line-end-position 0) (line-end-position))
        (when (fboundp 'evil-normal-state) (evil-normal-state))
        (let ((o-col (when (fboundp 'evil-open-below)
                       (let ((this-command 'evil-open-below))
                         (evil-open-below 1)
                         (prog1 (current-column)
                           (delete-region (line-end-position 0) (line-end-position))
                           (evil-normal-state))))))
          (smoke-check "RET and evil's o after an import line stay at column 0"
                       (and (= ret-col 0) (member o-col '(0 nil)))
                       (list :ret ret-col :o o-col))))
      (goto-char (point-min))
      (delete-region (point) (line-beginning-position 2)))
    (set-buffer-modified-p nil)
    ;; Import completion is local.
    (let ((t0 (float-time))
          (mods (lean4-imports-modules (expand-file-name smoke-project))))
      (smoke-check (format "import module list (%d modules, %.0f ms)"
                           (length mods) (* 1000 (- (float-time) t0)))
                   (seq-contains-p mods "Init")))

    ;; Abbreviations in isearch (evil's / uses it) and the hover hint.
    (goto-char (point-min))
    (isearch-mode t)
    (dolist (c (string-to-list "\\and p"))
      (isearch-process-search-string (string c) (string c)))
    (smoke-check "isearch: \\and p finds ∧ p"
                 (and (equal isearch-string "∧ p") isearch-success) isearch-string)
    (isearch-done)
    (smoke-check "minibuffer abbreviations hooked"
                 (memq #'lean4-abbrev--minibuffer-setup minibuffer-setup-hook))
    (smoke-check "typing hint comes after the server's hover in eldoc"
                 (let ((fns (seq-filter #'symbolp eldoc-documentation-functions)))
                   (and (memq #'lean4-abbrev-eldoc-function fns)
                        (memq #'eglot-hover-eldoc-function fns)
                        (< (seq-position fns #'eglot-hover-eldoc-function)
                           (seq-position fns #'lean4-abbrev-eldoc-function))))
                 eldoc-documentation-functions)

    ;; The VS Code infoview, hosted by lean4-mode, in headless Chrome.
    (require 'lean4-infoview)              ; before let-binding its options
    (let* ((chrome (seq-find #'executable-find '("google-chrome" "chromium")))
           (driver-js (expand-file-name "straight/repos/lean4-mode/test/infoview-driver.mjs"
                                        user-emacs-directory))
           (lines nil)
           (lean4-infoview-display 'none))
      (if (or (equal (getenv "SMOKE_INFOVIEW") "no")
              (not (and chrome (executable-find "node") (file-exists-p driver-js))))
          (princ "  skip infoview (SMOKE_INFOVIEW=no, or no Chrome/node)\n")
        (goto-char (point-min))
        (search-forward "exact hq")
        (goto-char (match-beginning 0))
        (let* ((url (lean4-infoview-open))
               (driver (make-process :name "smoke-driver" :connection-type 'pipe :noquery t
                                     :command (list "node" driver-js url chrome)
                                     :stderr (get-buffer-create " *smoke-driver-stderr*")
                                     :filter (lambda (_ s) (setq lines (append lines (split-string s "\n" t))))))
               (ask (lambda (cmd &rest args)
                      (when args
                        (process-send-string driver (concat (json-serialize (append (list :cmd cmd) args)) "\n")))
                      (smoke-wait (lambda () lines))
                      (when lines       ; none if Chrome didn't start
                        (json-parse-string (pop lines) :object-type 'plist :false-object nil)))))
          (smoke-check "headless Chrome starts" (funcall ask "ready"))
          (smoke-check "infoview shows the goals"
                       (plist-get (funcall ask "waitFor" :code "window.leanKeys && leanKeys.text().includes('hq : q')" :timeout 60000) :ok))
          (funcall ask "eval" :code "(() => { leanKeys.first(); for (let i = 0; i < 50 && leanKeys.current() !== 'q'; i++) leanKeys.next(); return leanKeys.current() })()")
          (lean4-infoview-hover)
          (smoke-check "infoview hover opened from an Emacs command"
                       (plist-get (funcall ask "waitFor" :code "leanKeys.depth() === 1" :timeout 15000) :ok))
          (ignore-errors (process-send-string driver "{\"cmd\":\"quit\"}\n"))
          (smoke-wait (lambda () (not (process-live-p driver))))
          (lean4-infoview-stop))))

    (let ((server (eglot-current-server)))
      (kill-buffer buf)
      (smoke-check "server shuts down with its last buffer (eglot-autoshutdown)"
                   (smoke-wait (lambda () (not (process-live-p (jsonrpc--process server)))))))))

(princ (if (zerop smoke-failures) "\nAll smoke checks passed.\n"
         (format "\n%d smoke check(s) failed.\n" smoke-failures)))
(kill-emacs (if (zerop smoke-failures) 0 1))

;;; startup-smoke.el ends here
