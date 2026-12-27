;;; config-test.el --- Tests for the whole configuration -*- lexical-binding: t -*-

;;; Commentary:

;; Usage: emacs -Q --batch -l test/config-test.el -f ert-run-tests-batch-and-exit
;; (or `make config').
;;
;; Loads ~/.emacs.d/init.el the way a normal startup does, then checks that
;; nothing failed on the way, that every key leads to a command that exists,
;; and that the keys used every day do what they should.  No Lean needed;
;; startup-smoke.el covers the Lean server.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'bytecomp)

(defvar config-test-load-error nil
  "The error that stopped init.el, or nil.")

(load (expand-file-name "early-init.el" user-emacs-directory) nil t)
(setq user-init-file (expand-file-name "init.el" user-emacs-directory))
(condition-case err
    (load user-init-file nil t)
  (error (setq config-test-load-error err)))

;; `make config' may run in the Emacs folder in daily use: don't save the
;; tests' files and commands to its history.
(setq kill-emacs-hook nil)
;; Defines functions the configuration uses only once it is loaded.
(mapc #'require '(python hippie-exp reftex))

;;;; Things known to be missing

;; A test fails when something not listed here is missing, and also when
;; something listed here turns up: then delete it from the list.

(defconst config-test-missing-commands
  '(haskell-evil-open-below haskell-evil-open-above ; haskell-mode: not installed
    haskell-process-load-file)
  "Commands that keys are bound to although nothing defines them.")

;;;; Helpers

(defun config-test-forms (file)
  "Return all Lisp forms in FILE of the configuration."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file user-emacs-directory))
    (let (forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file (nreverse forms))))))

(defconst config-test-binding-functions
  '(my-leader-def general-define-key evil-define-key evil-define-key*
    key-chord-define define-key global-set-key bind-key bind-key*))

(defun config-test-bindings (form)
  "Return the (KEY . COMMAND) pairs that FORM binds, at any depth."
  (let (found)
    (cl-labels
        ((key-p (x) (or (stringp x) (eq (car-safe x) 'kbd)))
         (collect (list)
           ;; A quoted symbol right after a key is that key's command.
           (cl-loop for (a b) on list
                    when (and (key-p a) (memq (car-safe b) '(quote function))
                              (cadr b) (symbolp (cadr b)))
                    do (push (cons (if (stringp a) a (cadr a)) (cadr b)) found)
                    when (eq (car-safe b) 'general-key-dispatch)
                    do (collect b)))
         (walk (x)
           (when (proper-list-p x)
             (if (memq (car x) config-test-binding-functions)
                 (collect x)
               (mapc #'walk x)))))
      (walk form))
    (nreverse found)))

(defmacro config-test-in-mode (mode content &rest body)
  "Run BODY in evil's normal state in a displayed MODE buffer with CONTENT."
  (declare (indent 2))
  `(save-window-excursion
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (insert ,content)
       (goto-char (point-min))
       (funcall ,mode)
       (evil-normal-state)
       (unwind-protect (progn ,@body)
         (set-buffer-modified-p nil)))))

(defun config-test-should-bind (&rest keys)
  "Check KEYS, a list of KEY COMMAND …, in the current buffer.
Report every wrong key at once."
  (should-not
   (cl-loop for (key command) on keys by #'cddr
            for actual = (key-binding (kbd key))
            ;; Evil and Ivy remap some commands to their own version.
            unless (and (memq actual (list command (command-remapping command)))
                        (commandp actual))
            collect (list key :expected command :got actual))))

;;;; Loading

(ert-deftest config-loads ()
  "init.el runs to its end without an error."
  (should-not config-test-load-error))

(ert-deftest config-no-package-errors ()
  "No package's setup failed.
use-package catches such errors, so init.el itself still loads."
  (should-not
   (when (get-buffer "*Warnings*")
     (with-current-buffer "*Warnings*"
       (seq-filter (lambda (line) (string-match-p "\\(Error\\|Emergency\\) (" line))
                   (split-string (buffer-string) "\n" t))))))

(ert-deftest config-modes-on ()
  "The global modes the configuration turns on are on."
  (should-not
   (seq-remove (lambda (mode) (and (boundp mode) (symbol-value mode)))
               '(evil-mode ivy-mode counsel-mode ivy-posframe-mode which-key-mode
                 key-chord-mode evil-commentary-mode global-evil-surround-mode
                 smartparens-global-mode dirvish-override-dired-mode
                 yas-global-mode global-company-mode global-flycheck-mode
                 global-diff-hl-mode recentf-mode winner-mode
                 global-auto-revert-mode doom-modeline-mode))))

(ert-deftest config-theme-on ()
  (should (memq 'solarized-dark custom-enabled-themes)))

;;;; Keys lead somewhere

(ert-deftest config-keys-run-existing-commands ()
  "Every key bound in config.org and lean.org has a command behind it."
  (let ((bindings (mapcan (lambda (file)
                            (mapcan #'config-test-bindings (config-test-forms file)))
                          (list "config.el" "lean.el"))))
    ;; Guards against the search itself breaking and finding nothing.
    (should (> (length bindings) 100))
    (should-not (seq-remove (lambda (binding)
                              (or (commandp (cdr binding))
                                  (memq (cdr binding) config-test-missing-commands)))
                            bindings))
    ;; Fixed or no longer bound?  Then drop it from the list above.
    (should-not (seq-filter (lambda (command)
                              (or (commandp command)
                                  (not (rassq command bindings))))
                            config-test-missing-commands))))

(ert-deftest config-functions-exist ()
  "The configuration's own code calls no function that isn't defined."
  (let ((dir (make-temp-file "config-test-" t))
        missing)
    (unwind-protect
        (dolist (file '("config.el" "lean.el"))
          (let ((copy (expand-file-name file dir))
                (byte-compile-warnings t)
                (byte-compile-log-warning-function
                 (lambda (message &rest _)
                   ;; `general-key-dispatch' defines these while loading.
                   (when (and (string-match-p "not known to be defined" message)
                              (not (string-match-p "general-dispatch-" message)))
                     (push message missing)))))
            (copy-file (expand-file-name file user-emacs-directory) copy)
            (let ((inhibit-message t)) (byte-compile-file copy))))
      (delete-directory dir t))
    (should-not missing)))

;;;; Everyday keys

(ert-deftest config-keys-everywhere ()
  (config-test-in-mode #'text-mode "one two\n"
    (config-test-should-bind
     "SPC SPC" 'avy-goto-char
     "SPC l"   'avy-goto-line
     "SPC m"   'magit-status
     "SPC x"   'counsel-M-x
     "SPC y"   'counsel-yank-pop
     "SPC /"   'swiper-all
     "SPC :"   'eval-expression
     "SPC b b" 'switch-to-buffer
     "SPC b k" 'kill-buffer
     "SPC f f" 'counsel-find-file
     "SPC f r" 'counsel-recentf
     "SPC f s" 'save-buffer
     "SPC f d" 'dirvish
     "SPC f t" 'dirvish-side
     "SPC h k" 'describe-key
     "SPC s f" 'sp-slurp-hybrid-sexp
     "g a"     'evil-forward-arg
     "g A"     'evil-backward-arg
     "g c"     'evil-commentary
     "z ="     'mk-flyspell-correct-previous
     "M-/"     'hippie-expand
     "M-c"     'mk-flyspell-correct-previous
     "C-c c"   'org-capture)))

(ert-deftest config-keys-lean ()
  (config-test-in-mode #'lean4-mode "example : True := trivial\n"
    (config-test-should-bind
     "SPC l b" 'lean4-lake-build
     "SPC l c" 'lean-toggle-check
     "SPC l e" 'lean-toggle-eval
     "SPC l l" 'lean4-toggle-info
     "SPC l i" 'lean4-infoview-toggle
     "SPC l s" 'lean4-find
     "SPC l o" 'lean4-find-file
     "SPC l n" 'lean4-find-leansearch
     "SPC l k" 'lean4-describe-input
     "SPC l R" 'lean4-restart-server
     "SPC c"   'mathlib4-run-ci-checks
     "SPC ?"   'eldoc-box-help-at-point
     ;; The leader still works for everything else.
     "SPC f f" 'counsel-find-file
     "SPC m"   'magit-status)))

(ert-deftest config-keys-org ()
  (config-test-in-mode #'org-mode "* One\n** Two\n* Three\n"
    (config-test-should-bind
     "SPC RET" 'my-evil-org-insert-subheading
     "SPC o"   'my-evil-org-insert-heading-after
     "SPC T"   'org-todo
     "SPC e"   'org-edit-special
     "SPC c b" 'org-babel-execute-src-block
     ;; Ours, not evil-org-mode's.
     "g h"     'outline-up-heading
     "g j"     'org-forward-heading-same-level
     "g k"     'org-backward-heading-same-level
     "g l"     'outline-next-visible-heading
     "g J"     'my-org-hide-current-body)))

(ert-deftest config-keys-magit ()
  "N opens Forge in Magit, directly and from the menu."
  (config-test-in-mode #'magit-status-mode ""
    (config-test-should-bind "N"     'forge-dispatch
                             "SPC m" 'magit-status))
  (should (eq (plist-get (cdr (transient-get-suffix 'magit-dispatch "N")) :command)
              'forge-dispatch)))

(ert-deftest config-keys-dired ()
  "Evil's dired keys work, and SPC is the leader there too."
  (save-window-excursion
    (let ((buffer (dired-noselect user-emacs-directory)))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (evil-normal-state)
            (config-test-should-bind
             "RET"     'dired-find-file
             "j"       'dired-next-line
             "SPC f f" 'counsel-find-file
             "q"       'dirvish-quit
             "TAB"     'dirvish-subtree-toggle))
        (kill-buffer buffer)))))

(ert-deftest config-keys-ivy ()
  (should (eq (keymap-lookup ivy-mode-map "C-j") 'ivy-next-line))
  (should (eq (keymap-lookup ivy-mode-map "C-k") 'ivy-previous-line)))

(ert-deftest config-chord-jk ()
  "Typing jk leaves insert, replace and visual state."
  (dolist (map (list evil-insert-state-map evil-replace-state-map
                     evil-visual-state-map))
    (should (eq (lookup-key map [key-chord ?j ?k]) 'evil-normal-state)))
  (should (eq (lookup-key ivy-minibuffer-map [key-chord ?j ?k])
              'keyboard-escape-quit)))

;;;; Pressing keys

(ert-deftest config-press-window-keys ()
  "SPC w v splits, SPC w u undoes nothing else, SPC w k closes."
  (config-test-in-mode #'text-mode "text\n"
    (delete-other-windows)
    (execute-kbd-macro (kbd "SPC w v"))
    (should (= (count-windows) 2))
    (should (window-in-direction 'right))
    (execute-kbd-macro (kbd "SPC w k"))
    (should (= (count-windows) 1))
    (execute-kbd-macro (kbd "SPC w h"))
    (should (window-in-direction 'below))
    (execute-kbd-macro (kbd "SPC w SPC"))
    (should (= (count-windows) 1))))

(ert-deftest config-press-editing-keys ()
  "Text objects for arguments, commenting and Lean's brackets work."
  (config-test-in-mode #'emacs-lisp-mode "(f one two)\n"
    (execute-kbd-macro (kbd "g c c"))
    (should (string-match-p "\\`;+ (f one two)" (buffer-string))))
  (config-test-in-mode #'python-mode "f(one, two)\n"
    (search-forward "tw")
    (execute-kbd-macro (kbd "d a a"))
    (should (equal (buffer-string) "f(one)\n")))
  (config-test-in-mode #'text-mode "word\n"
    (execute-kbd-macro (kbd "y s i w )"))
    (should (equal (buffer-string) "( word )\n"))))

(ert-deftest config-press-go ()
  "g o shows a definition in another window; the cursor stays put."
  (config-test-in-mode #'emacs-lisp-mode "(recentf-mode 1)\n"
    (delete-other-windows)
    (search-forward "(recentf")
    (let ((window (selected-window)) (place (point)))
      (execute-kbd-macro (kbd "g o"))
      (should (eq (selected-window) window))
      (should (= (point) place))
      (should (= (count-windows) 2))
      (should (string-prefix-p "recentf.el" (buffer-name (window-buffer (next-window)))))))
  ;; In Lean, it is the same as gD.
  (config-test-in-mode #'lean4-mode "example : True := trivial\n"
    (let (called)
      (cl-letf (((symbol-function 'lean4-show-definition-other-window)
                 (lambda () (interactive) (setq called t))))
        (execute-kbd-macro (kbd "g o")))
      (should called))))

;; Clicks as Emacs reports them, sent through evil's own mouse handling.
(defun config-test-double-click (pos)
  "Double-click the left button on POS in the selected window."
  (let ((posn (list (selected-window) pos '(0 . 0) 0 nil pos)))
    (execute-kbd-macro
     (vector (list 'down-mouse-1 posn 1) (list 'mouse-1 posn 1)
             (list 'double-down-mouse-1 posn 2) (list 'double-mouse-1 posn 2)))))

(ert-deftest config-double-click-goes-to-definition ()
  "Double-clicking a name in code is the same as g d on it."
  (config-test-in-mode #'emacs-lisp-mode
      "(defun config-test-target ())\n\n(config-test-target)\n"
    (config-test-double-click (- (point-max) 5))
    (should (evil-normal-state-p))
    (should (= (line-number-at-pos) 1)))
  ;; In Lean too, with point on the name clicked.
  (config-test-in-mode #'lean4-mode "example : True := trivial\n"
    (let (called)
      (cl-letf (((symbol-function 'evil-goto-definition)
                 (lambda () (interactive) (setq called (point)))))
        (config-test-double-click 13))
      (should (equal called 13)))))

(ert-deftest config-double-click-selects-elsewhere ()
  "In prose, and off any name in code, a double click still selects."
  (config-test-in-mode #'text-mode "one two one\n"
    (config-test-double-click 10)
    (should (evil-visual-state-p))
    (evil-exit-visual-state))
  (config-test-in-mode #'emacs-lisp-mode "(one   two)\n"
    (config-test-double-click 6)
    (should (evil-visual-state-p))
    (evil-exit-visual-state)))

(ert-deftest config-press-lean-toggle ()
  (config-test-in-mode #'lean4-mode "Nat.succ\n"
    (execute-kbd-macro (kbd "SPC l c"))
    (should (equal (buffer-string) "#check Nat.succ\n"))
    (execute-kbd-macro (kbd "SPC l e"))
    (should (equal (buffer-string) "#eval Nat.succ\n"))))

(ert-deftest config-press-org-subheading ()
  "SPC RET adds a subheading and is ready to type its title."
  (config-test-in-mode #'org-mode "* One\n"
    (execute-kbd-macro (kbd "SPC RET"))
    (should (evil-insert-state-p))
    (should (equal (buffer-substring (line-beginning-position)
                                     (line-end-position))
                   "** "))))

;;;; Modes

(ert-deftest config-lean-files ()
  "A .lean file opens in lean4-mode, with the company setup for Lean."
  (let* ((dir (make-temp-file "config-test-" t))
         (buffer (find-file-noselect (expand-file-name "A.lean" dir))))
    (unwind-protect
        (should (eq (buffer-local-value 'major-mode buffer) 'lean4-mode))
      (kill-buffer buffer)
      (delete-directory dir t)))
  (config-test-in-mode #'lean4-mode ""
    (should (equal company-backends '((company-capf company-dabbrev))))
    (should-not (bound-and-true-p aggressive-indent-mode))
    (should (bound-and-true-p evil-lean4-mode))))

(provide 'config-test)
;;; config-test.el ends here
