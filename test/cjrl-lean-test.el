;;; cjrl-lean-test.el --- Tests for cjrl-lean.el -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'cjrl-lean)

(defmacro cjrl-lean-test-with-line (content &rest body)
  "Run BODY in a buffer holding CONTENT, with point at \"|\" (removed)."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,content)
     (goto-char (point-min))
     (search-forward "|")
     (delete-char -1)
     ,@body))

(ert-deftest cjrl-lean-test-toggle-check-inserts ()
  (cjrl-lean-test-with-line "Nat.su|cc"
    (lean-toggle-check)
    (should (equal (buffer-string) "#check Nat.succ"))
    ;; Point stays on the same text.
    (should (looking-at "cc"))))

(ert-deftest cjrl-lean-test-toggle-check-removes ()
  (cjrl-lean-test-with-line "#check   Nat|.succ"
    (lean-toggle-check)
    (should (equal (buffer-string) "Nat.succ"))))

(ert-deftest cjrl-lean-test-toggle-swaps-commands ()
  (cjrl-lean-test-with-line "#eval 1 +| 1"
    (lean-toggle-check)
    (should (equal (buffer-string) "#check 1 + 1"))
    (lean-toggle-eval)
    (should (equal (buffer-string) "#eval 1 + 1"))))

(ert-deftest cjrl-lean-test-toggle-keeps-indentation ()
  (cjrl-lean-test-with-line "  foo| x"
    (lean-toggle-eval)
    (should (equal (buffer-string) "  #eval foo x"))
    (lean-toggle-eval)
    (should (equal (buffer-string) "  foo x"))))

(ert-deftest cjrl-lean-test-toggle-ignores-longer-words ()
  "#checkpoint is not a #check command."
  (cjrl-lean-test-with-line "#checkpoint|"
    (lean-toggle-check)
    (should (equal (buffer-string) "#check #checkpoint"))))

(ert-deftest cjrl-lean-test-module-name ()
  (should (equal (cjrl-lean--module-name "/p/mathlib4/Mathlib/Topology/Basic.lean"
                                         "/p/mathlib4/")
                 "Mathlib.Topology.Basic")))

(ert-deftest cjrl-lean-test-ci-command ()
  (should (equal (cjrl-lean--ci-command "Mathlib.Topology.Basic")
                 (concat "lake build && lake exe lint-style --fix"
                         " && lake exe runLinter Mathlib.Topology.Basic"))))

(ert-deftest cjrl-lean-test-ci-runs-in-project-root ()
  (let ((root (file-name-as-directory (make-temp-file "cjrl-lean-" t)))
        ran-in ran-command)
    (unwind-protect
        (cl-letf (((symbol-function 'lean4-project-root) (lambda () root))
                  ((symbol-function 'save-some-buffers) #'ignore)
                  ((symbol-function 'compilation-start)
                   (lambda (command &rest _)
                     (setq ran-in default-directory ran-command command)
                     (get-buffer-create " *fake CI*"))))
          (with-temp-buffer
            (setq buffer-file-name (expand-file-name "Mathlib/Foo/Bar.lean" root))
            (mathlib4-run-ci-checks)
            (setq buffer-file-name nil))
          (should (equal ran-in root))
          (should (string-suffix-p "runLinter Mathlib.Foo.Bar" ran-command))
          (with-current-buffer " *fake CI*"
            (should (memq #'ansi-color-compilation-filter compilation-filter-hook))))
      (when (get-buffer " *fake CI*") (kill-buffer " *fake CI*"))
      (delete-directory root t))))

(ert-deftest cjrl-lean-test-ci-requires-file ()
  (with-temp-buffer
    (should-error (mathlib4-run-ci-checks) :type 'user-error)))

(provide 'cjrl-lean-test)
;;; cjrl-lean-test.el ends here
