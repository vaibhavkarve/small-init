;;; ci-startup.el --- Load the whole config and fail on errors  -*- lexical-binding: t -*-

;;; Commentary:
;; Run with the repository at ~/.emacs.d:
;;     emacs --batch -l ~/.emacs.d/test/ci-startup.el
;; Exits with status 1 if anything below fails.

;;; Code:

(require 'warnings)

(defvar ci-problems nil "Everything that went wrong, newest first.")

;; `use-package' reports failed installs and configs as warnings, not signals.
(advice-add 'display-warning :before
            (lambda (type message &optional level &rest _)
              (when (memq level '(:error :emergency))
                (push (format "%s: %s" type message) ci-problems))))

(defmacro ci-step (name &rest body)
  "Run BODY, recording an error or a nil result under NAME."
  (declare (indent 1))
  `(condition-case err
       (unless (progn ,@body)
         (push (format "%s: check failed" ,name) ci-problems))
     (error (push (format "%s: %s" ,name (error-message-string err)) ci-problems))))

(ci-step "load init.el"
  (load "~/.emacs.d/init.el" nil nil t))

(ci-step "after-init hooks"
  (run-hooks 'after-init-hook 'emacs-startup-hook)
  t)

;; These load only when first used, so ask for them.
(dolist (feature '(magit forge agent-shell copilot copilot-chat
                   flymake-mypy flymake-ruff projectile markdown-mode))
  (ci-step (format "require %s" feature)
    (require feature)))

(ci-step "open a Python file"
  (let ((file (make-temp-file "ci" nil ".py" "import os\n")))
    (find-file file)
    (and (eq major-mode 'python-ts-mode)
         (treesit-language-available-p 'python))))

(ci-step "draw the dashboard"
  (with-current-buffer (vk-home-buffer)
    (let ((sections (nth 3 (vk-home--parse))))
      (and sections (seq-every-p #'cdr sections)))))

(ci-step "dashboard logos exist"
  (with-temp-buffer
    (insert-file-contents vk-home-file)
    (let ((ok t))
      (while (re-search-forward "](\\(home-logos/[^)]+\\))" nil t)
        (unless (file-exists-p (expand-file-name (match-string 1) "~/.emacs.d/"))
          (message "Missing %s" (match-string 1))
          (setq ok nil)))
      ok)))

(if (not ci-problems)
    (message "Startup check passed.")
  (message "Startup check failed:\n- %s"
           (string-join (reverse ci-problems) "\n- ")))
(kill-emacs (if ci-problems 1 0))

;;; ci-startup.el ends here
