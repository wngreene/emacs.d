;;; Miscellaneous config.

;; Misc stuff.
(setq inhibit-startup-screen t)
(setq use-file-dialog nil)

;; Auto refresh.
(global-auto-revert-mode t)
(setq auto-revert-interval 0.1)

;; desktop-save
;; Code below allows desktop-save to restore buffer/window layout when in
;; terminal mode.
(setq desktop-restore-forces-onscreen nil)
(add-hook 'desktop-after-read-hook
          (lambda ()
            (frameset-restore
             desktop-saved-frameset
             :reuse-frames (eq desktop-restore-reuses-frames t)
             :cleanup-frames (not (eq desktop-restore-reuses-frames 'keep))
             :force-display desktop-restore-in-current-display
                 :force-onscreen desktop-restore-forces-onscreen)))

;; Functions to undo fill-paragraph.
(defun unfill-paragraph ()
  (interactive)
  (let ((fill-column (point-max)))
    (fill-paragraph nil)))

(defun unfill-region ()
  (interactive)
  (let ((fill-column (point-max)))
        (fill-region (region-beginning) (region-end) nil)))

(global-set-key (kbd "M-Q") 'unfill-paragraph)

;; Insert the current date and time at point.
(defun insert-timestamp ()
  "Insert the current time in [YYYY-MM-DD HH:MM:SS] format."
  (interactive)
  (insert (format-time-string "[%Y-%m-%d %H:%M:%S]")))

(global-set-key (kbd "C-c t") #'insert-timestamp)

;; Dired settings.
(setq delete-by-moving-to-trash t) ;; Move to trash instead of deleting.
(when (eq system-type 'darwin)
  (setq insert-directory-program "gls"))
(setq dired-listing-switches "-alh --group-directories-first") ;; Set dired switches.
(setq dired-recursive-deletes 'always) ;; Allow for recursive trashing.

;; which-key
(use-package which-key
  :ensure t
  :init (which-key-mode 1)
  :config
  (setq which-key-idle-delay 0.1))
