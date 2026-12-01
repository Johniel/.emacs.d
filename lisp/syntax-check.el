;;; syntax-check.el --- Show flycheck errors read-only until q -*- lexical-binding: t -*-

;;; Commentary:

;; `syntax-check' runs flycheck, waits for the result, and shows it in
;; `syntax-check-mode'.  The buffer stays read-only until `q', so the
;; errors never go out of date.

;;; Code:

(require 'flycheck)

(defvar-local syntax-check--read-only nil)

(defvar syntax-check--cursor-shapes '(box hollow bar (hbar . 3)))

(defvar syntax-check--cursor-color "orange")

(defvar syntax-check--saved-cursor-color nil)

(defun syntax-check--update-cursor-color (&rest _)
  "Make the cursor orange only while the selected buffer is in `syntax-check-mode'."
  (when syntax-check--saved-cursor-color
    (let ((color (if (buffer-local-value 'syntax-check-mode
                                         (window-buffer (selected-window)))
                     syntax-check--cursor-color
                   syntax-check--saved-cursor-color)))
      (unless (equal color (frame-parameter nil 'cursor-color))
        (set-cursor-color color)))))

(define-minor-mode syntax-check-mode
  "Show flycheck errors without editing until `q'."
  :lighter " Check"
  :keymap (define-keymap
            "n" #'flycheck-next-error
            "h" #'flycheck-previous-error
            "l" #'flycheck-list-errors
            "q" (lambda () (interactive) (syntax-check-mode -1)))
  (if syntax-check-mode
      (progn
        (setq syntax-check--read-only buffer-read-only)
        (setq buffer-read-only t))
    ;; flycheck-mode を切るだけでは、表示中のメッセージが消えない
    (flycheck-clear-displayed-errors)
    (flycheck-mode -1)
    (setq buffer-read-only syntax-check--read-only))
  (syntax-check--update-cursor-color))

;; バッファを切り替えたときにカーソルの色を合わせる
(add-hook 'window-selection-change-functions #'syntax-check--update-cursor-color)
(add-hook 'window-buffer-change-functions #'syntax-check--update-cursor-color)

(defun syntax-check ()
  "Run flycheck, wait for the result, and show it in `syntax-check-mode'."
  (interactive)
  (when syntax-check-mode
    (syntax-check-mode -1))
  (setq syntax-check--saved-cursor-color (frame-parameter nil 'cursor-color))
  (flycheck-mode 1)
  (unless (flycheck-get-checker-for-buffer)
    (flycheck-mode -1)
    (user-error "No checker for this buffer"))
  (flycheck-buffer)
  ;; 検査中はカーソルの色を変え、形を順に変える
  (let ((blink blink-cursor-mode)
        (i 0))
    (blink-cursor-mode -1)
    (set-cursor-color syntax-check--cursor-color)
    (unwind-protect
        (condition-case nil
            (while (flycheck-running-p)
              (setq-local cursor-type
                          (nth (% i (length syntax-check--cursor-shapes))
                               syntax-check--cursor-shapes))
              ;; cursor-typeの変更だけでは再描画されない
              (force-window-update (selected-window))
              (redisplay)
              (setq i (1+ i))
              (accept-process-output nil 0.08))
          (quit (flycheck-mode -1)
                (signal 'quit nil)))
      (kill-local-variable 'cursor-type)
      (set-cursor-color syntax-check--saved-cursor-color)
      (when blink (blink-cursor-mode 1))))
  (cond
   ((not (eq flycheck-last-status-change 'finished))
    (flycheck-mode -1)
    (user-error "Check failed: %s" flycheck-last-status-change))
   ((null flycheck-current-errors)
    (flycheck-mode -1)
    (message "No errors"))
   (t
    (syntax-check-mode 1))))

(provide 'syntax-check)

;;; syntax-check.el ends here
