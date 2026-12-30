;;; init-home.el --- Project dashboard shown at startup  -*- lexical-binding: t -*-

;;; Commentary:
;; Renders project-home.md, which links to everything in ~/projects.

;;; Code:

(use-package markdown-mode
  :custom
  (markdown-max-image-size '(44 . 44)))

(defconst vk-home-file
  (expand-file-name "project-home.md" (file-name-directory (file-truename load-file-name)))
  "The dashboard file.  Its links are relative to this repository.")

(defun vk-home--keys ()
  "Make TAB and RET work on links, in the dashboard buffer only."
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (current-local-map))
    (define-key map (kbd "TAB") #'markdown-next-link)
    (define-key map (kbd "<tab>") #'markdown-next-link)
    (define-key map (kbd "<backtab>") #'markdown-previous-link)
    (define-key map (kbd "RET") #'markdown-follow-thing-at-point)
    (use-local-map map)))

(defun vk-home-buffer ()
  "Return the dashboard buffer, rendered but not displayed.
Used for `initial-buffer-choice', which displays the buffer itself."
  (with-current-buffer (find-file-noselect vk-home-file)
    (gfm-view-mode)
    (display-line-numbers-mode -1)
    (vk-home--keys)
    (when (display-images-p)  ;; A terminal Emacs cannot show the logos.
      (markdown-display-inline-images))
    (goto-char (point-min))
    (current-buffer)))

(defun vk-home-screen ()
  "Show the project dashboard."
  (interactive)
  (switch-to-buffer (vk-home-buffer)))

(global-set-key (kbd "C-c h") #'vk-home-screen)

(provide 'init-home)
;;; init-home.el ends here
