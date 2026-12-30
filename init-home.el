;;; init-home.el --- Project dashboard shown at startup  -*- lexical-binding: t -*-

;;; Commentary:
;; Draws project-home.md as two columns.  Edit that file to change what is
;; listed.  Each project there is a "###" line (logo and folder link), a
;; description line and a line of links, under a "##" section.

;;; Code:

(use-package markdown-mode)

(defconst vk-home-file
  (expand-file-name "project-home.md" (file-name-directory (file-truename load-file-name)))
  "The list of projects.  Its links are relative to this repository.")

(defconst vk-home-buffer-name "*home*")

(defvar-local vk-home--width nil "Window width the dashboard was last drawn for.")

(defun vk-home--follow (target)
  "Open TARGET, a web address or a path relative to the dashboard file."
  (if (string-match-p "\\`https?:" target)
      (browse-url target)
    (find-file (expand-file-name target (file-name-directory vk-home-file)))))

(defun vk-home--link (label target &optional face)
  "Return LABEL as a button that opens TARGET, shown in FACE."
  (buttonize (propertize label 'face (or face 'link)) #'vk-home--follow target))

(defun vk-home--agent (dir)
  "Start a new Claude Code agent-shell session in the project folder DIR."
  (let ((default-directory (file-name-as-directory
                            (expand-file-name dir (file-name-directory vk-home-file)))))
    (agent-shell-anthropic-start-claude-code)))

(defun vk-home--agent-button (dir)
  "Return the icon that starts an agent in DIR."
  (buttonize (if (display-images-p)
                 (propertize " " 'display
                             (create-image (expand-file-name "home-logos/agent.svg"
                                                             (file-name-directory vk-home-file))
                                           nil nil :width 28 :height 28 :ascent 'center))
               "[agent]")
             #'vk-home--agent dir
             (concat "Start Claude Code in " dir)))

(defun vk-home--logo (file)
  "Return the image in FILE as a string, or \"\" if it cannot be shown."
  (if (display-images-p)
      (concat (propertize " " 'display
                          (create-image (expand-file-name file (file-name-directory vk-home-file))
                                        nil nil :width 36 :height 36 :ascent 'center))
              " ")
    ""))

(defun vk-home--links (line)
  "Turn the markdown links in LINE into a row of buttons."
  (let ((start 0) links)
    (while (string-match "\\(?:^\\|[^!]\\)\\[\\([^]]+\\)\\](\\([^)]+\\))" line start)
      (setq start (match-end 0))
      (push (vk-home--link (match-string 1 line) (match-string 2 line)) links))
    (string-join (nreverse links) " · ")))

(defun vk-home--parse ()
  "Read `vk-home-file'.
Return (TITLE HINT START SECTIONS), where each section is (NAME . CARDS)
and each card is a list of three lines."
  (with-temp-buffer
    (insert-file-contents vk-home-file)
    (let (title hint start sections)
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties (point) (line-end-position))))
          (cond
           ((string-match "\\`# \\(.*\\)" line) (setq title (match-string 1 line)))
           ((string-prefix-p "Press " line) (setq hint (string-replace "**" "" line)))
           ((string-prefix-p "**Start:**" line) (setq start (vk-home--links line)))
           ((string-match "\\`## \\(.*\\)" line)
            (push (list (match-string 1 line)) sections))
           ((string-match "\\`### !\\[\\](\\([^)]+\\)) \\[\\([^]]+\\)\\](\\([^)]+\\))" line)
            (let ((logo (match-string 1 line))
                  (name (match-string 2 line))
                  (dir (match-string 3 line)))
              (forward-line)
              (let ((blurb (string-trim (buffer-substring-no-properties
                                         (point) (line-end-position)))))
                (forward-line)
                (push (list (concat (vk-home--logo logo)
                                    (vk-home--link name dir '(:inherit link :weight bold :height 1.2 :underline nil))
                                    "  "
                                    (vk-home--agent-button dir))
                            blurb
                            (vk-home--links (buffer-substring-no-properties
                                             (point) (line-end-position))))
                      (cdr (car sections))))))))
        (forward-line))
      (list title hint start
            (mapcar (lambda (s) (cons (car s) (reverse (cdr s)))) (nreverse sections))))))

(defun vk-home--column (sections width)
  "Return the lines that draw SECTIONS in a column WIDTH characters wide."
  (let (lines)
    (dolist (section sections)
      (push (propertize (car section) 'face '(:inherit warning :weight bold :height 1.3)) lines)
      (dolist (card (cdr section))
        (dolist (line card) (push line lines))
        (push (propertize (make-string (- width 6) ?─) 'face 'shadow) lines)))
    (nreverse lines)))

(defun vk-home--draw (width)
  "Draw the dashboard for a window WIDTH characters wide."
  (pcase-let* ((`(,title ,hint ,start ,sections) (vk-home--parse))
               (inhibit-read-only t)
               (two (>= width 120))
               (column (if two (/ width 2) width))
               (left (vk-home--column (if two (list (car sections)) sections) column))
               (right (and two (vk-home--column (cdr sections) column))))
    (erase-buffer)
    (insert (propertize title 'face '(:inherit font-lock-keyword-face :weight bold :height 1.6))
            "\n" (propertize hint 'face 'shadow)
            "\n" (propertize "Start: " 'face 'bold) start "\n\n")
    (while (or left right)
      (insert (or (pop left) ""))
      (when two
        (insert (propertize " " 'display `(space :align-to ,column)) (or (pop right) "")))
      (insert "\n"))
    (setq vk-home--width width)
    (goto-char (point-min))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-point window (point-min)))))

(defun vk-home--resize (window)
  "Redraw the dashboard when WINDOW changes width."
  (with-current-buffer (window-buffer window)
    (unless (eql vk-home--width (window-width window))
      (vk-home--draw (window-width window)))))

(define-derived-mode vk-home-mode special-mode "Home"
  "Major mode for the project dashboard."
  (display-line-numbers-mode -1)
  (setq-local global-hl-line-mode nil
              truncate-lines t
              left-margin-width 3)
  (add-hook 'window-size-change-functions #'vk-home--resize nil t))

(define-key vk-home-mode-map (kbd "TAB") #'forward-button)
(define-key vk-home-mode-map (kbd "<backtab>") #'backward-button)

(defun vk-home-buffer ()
  "Return the dashboard buffer, drawn but not displayed.
Used for `initial-buffer-choice', which displays the buffer itself."
  (with-current-buffer (get-buffer-create vk-home-buffer-name)
    (vk-home-mode)
    (setq default-directory (file-name-directory vk-home-file))
    (vk-home--draw (frame-width))
    (current-buffer)))

(defun vk-home-screen ()
  "Show the project dashboard."
  (interactive)
  (switch-to-buffer (vk-home-buffer))
  (vk-home--draw (window-width)))

(global-set-key (kbd "C-c h") #'vk-home-screen)

(provide 'init-home)
;;; init-home.el ends here
