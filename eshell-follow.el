;;; eshell-follow.el --- Directory-specific eshell buffers -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Laluxx
;; Version: 1.0.0
;; Package-Requires: ((emacs "24.1"))
;; Keywords: terminals, processes, convenience
;; URL: https://github.com/laluxx/eshell-follow

;;; Commentary:

;; Key Features:
;;   • Directory-specific buffers: Each directory gets its own named eshell buffer
;;   • Origin tracking: Remembers where you opened each eshell and returns you there
;;   • Horizontal layout optimization: Keeps code at top, eshells balanced in bottom half
;;   • Auto-balance: Only balances eshell windows, leaves code windows untouched
;;
;;  Window Behavior:
;;   • First toggle: Creates top/bottom split (code above, eshell below)
;;   • Additional toggles: Adds eshells horizontally in bottom section
;;   • Auto-balance: Keeps all eshell windows equal width
;;   • Smart return: Closing eshell returns to original window+buffer if possible
;;
;; Usage:
;;   M-x eshell-follow-mode to enable globally
;;   Or add (eshell-follow-mode 1) to your init file
;;   
;;   Use C-c C-j to toggle eshell for current directory

;; TODO This SHOULD happen
;; ┌─────────┬─────────┐
;; │  Code   │  Code   │
;; │  Left   │ Right   │
;; │         │         │
;; │   █     │         │
;; │         │         │
;; └─────────┴─────────┘

;; ┌─────────┬─────────┐
;; │  Code   │  Code   │
;; │  Left   │ Right   │
;; ├─────────┤         │
;; │ Eshell1 │         │
;; │ █       │         │
;; └─────────┴─────────┘

;; ┌─────────┬─────────┐
;; │   new * │  Code   │
;; │  buffer │ Right   │
;; ├─────────┼─────────┤
;; │ Eshell1 │ Eshell2 │
;; │         │    █    │
;; └─────────┴─────────┘

;; ┌─────────┬─────────┐
;; │  Code   │  new *  │
;; │  Left   │ buffer  │
;; ├─────┬───┴──┬──────┤
;; │Esh1 │ Esh2 │ Esh3 │
;; │     │      │  █   │
;; └─────┴──────┴──────┘

;;; Code:

(defgroup eshell-follow nil
  "Directory-specific eshell buffers."
  :group 'eshell
  :prefix "eshell-follow-")

(defcustom eshell-follow-key-binding "C-c C-j"
  "Key binding for toggling eshell-follow."
  :type 'string
  :group 'eshell-follow)

(defcustom eshell-follow-window-height nil
  "Height of eshell window. If nil, split window in half."
  :type '(choice (const :tag "Split in half" nil)
                 (integer :tag "Fixed height"))
  :group 'eshell-follow)

(defcustom eshell-follow-buffer-name-format "*eshell:%s*"
  "Format string for eshell buffer names. %s will be replaced with directory name."
  :type 'string
  :group 'eshell-follow)

(defvar eshell-follow--buffer-alist nil
  "Alist mapping directories to their eshell buffers.")

(defvar eshell-follow--window-origins nil
  "Alist mapping eshell buffers to their original calling windows and buffers.
Format: ((eshell-buffer . (origin-window . origin-buffer)) ...)")

(defun eshell-follow--get-directory-name ()
  "Get a clean directory name for buffer naming."
  (let ((dir (abbreviate-file-name default-directory)))
    (if (string= dir "~/")
        "home"
      (replace-regexp-in-string "^.*/\\([^/]+\\)/?$" "\\1" dir))))

(defun eshell-follow--get-buffer-name ()
  "Generate buffer name for current directory."
  (format eshell-follow-buffer-name-format (eshell-follow--get-directory-name)))

(defun eshell-follow--get-or-create-eshell ()
  "Get or create eshell buffer for current directory."
  (let* ((dir default-directory)
         (buffer-name (eshell-follow--get-buffer-name))
         (existing-buffer (get-buffer buffer-name)))
    
    (if (and existing-buffer (buffer-live-p existing-buffer))
        existing-buffer
      ;; Clean up dead buffer from alist
      (setq eshell-follow--buffer-alist 
            (assoc-delete-all dir eshell-follow--buffer-alist))
      
      ;; Create new eshell buffer
      (let ((eshell-buffer-name buffer-name)
            (default-directory dir))  ; Set default-directory before creating eshell
        (save-window-excursion
          ;; Run directory change hook BEFORE creating eshell so venv activates first
          (let ((default-directory dir))
            (run-hooks 'eshell-directory-change-hook))
          
          (let ((buf (eshell)))  ; eshell will inherit the correct directory AND activated venv
            ;; Store in alist
            (push (cons dir buf) eshell-follow--buffer-alist)
            buf))))))

(defun eshell-follow--split-window ()
  "Split window appropriately for eshell."
  (let* ((windows (window-list))
         (frame-height (frame-height))
         (has-horizontal-split (eshell-follow--has-horizontal-split-p)))
    
    (cond
     ;; If we have a horizontal split (top/bottom layout), add to bottom area
     (has-horizontal-split
      (let ((bottom-eshell-windows (eshell-follow--get-bottom-eshell-windows)))
        (if bottom-eshell-windows
            ;; Split rightmost bottom eshell window and balance
            (progn
              (select-window (car (last bottom-eshell-windows)))
              (split-window-right)
              (other-window 1)
              ;; Balance only the eshell windows
              (eshell-follow--balance-eshell-windows))
          ;; No eshell windows in bottom, split current window
          (split-window-right)
          (other-window 1))))
     
     ;; Default case: create initial horizontal split
     (t
      (if eshell-follow-window-height
          (split-window-below (- eshell-follow-window-height))
        (split-window-below))
      (other-window 1)))))

(defun eshell-follow--has-horizontal-split-p ()
  "Check if frame has a horizontal split (windows stacked vertically)."
  (let ((windows (window-list)))
    (and (> (length windows) 1)
         ;; Check if any two windows have different top positions (stacked vertically)
         (cl-some (lambda (win1)
                    (cl-some (lambda (win2)
                               (and (not (eq win1 win2))
                                    (/= (window-top-line win1) (window-top-line win2))))
                             windows))
                  windows))))

(defun eshell-follow--get-bottom-windows ()
  "Get all windows in the bottom section of a horizontal split."
  (let* ((windows (window-list))
         (max-top (apply #'max (mapcar #'window-top-line windows))))
    ;; Return windows that are at the maximum top position (bottom section)
    (cl-remove-if-not (lambda (win)
                        (= (window-top-line win) max-top))
                      windows)))

(defun eshell-follow--balance-eshell-windows ()
  "Balance only the windows containing eshell-follow buffers."
  (let* ((eshell-windows (eshell-follow--get-eshell-windows))
         (bottom-eshell-windows (if (eshell-follow--has-horizontal-split-p)
                                    (eshell-follow--get-bottom-eshell-windows)
                                  eshell-windows)))
    (when (> (length bottom-eshell-windows) 1)
      ;; Calculate total width and target width for each window
      (let* ((total-width (apply #'+ (mapcar #'window-total-width bottom-eshell-windows)))
             (target-width (/ total-width (length bottom-eshell-windows))))
        
        ;; Resize each window except the last one
        (cl-loop for win in (butlast bottom-eshell-windows)
                 do (let ((current-width (window-total-width win)))
                      (unless (= current-width target-width)
                        (condition-case nil
                            (window-resize win (- target-width current-width) t)
                          (error nil)))))))))

(defun eshell-follow--get-bottom-eshell-windows ()
  "Get eshell-follow windows in the bottom section of a horizontal split."
  (let ((bottom-windows (eshell-follow--get-bottom-windows)))
    (cl-remove-if-not (lambda (win)
                        (eshell-follow--is-eshell-follow-buffer-p (window-buffer win)))
                      bottom-windows)))

(defun eshell-follow--is-eshell-follow-buffer-p (&optional buffer)
  "Check if BUFFER (or current buffer) is an eshell-follow buffer."
  (let ((buf (or buffer (current-buffer))))
    (with-current-buffer buf
      (and (eq major-mode 'eshell-mode)
           (string-match-p (format eshell-follow-buffer-name-format ".*") 
                           (buffer-name buf))))))

(defun eshell-follow--get-eshell-windows ()
  "Get all windows displaying eshell-follow buffers."
  (cl-remove-if-not (lambda (win)
                      (eshell-follow--is-eshell-follow-buffer-p (window-buffer win)))
                    (window-list)))

;;;###autoload
(defun eshell-follow-toggle ()
  "Toggle eshell buffer for current directory in a split window."
  (interactive)
  (let ((target-buffer (eshell-follow--get-or-create-eshell))
        (origin-window (selected-window))
        (origin-buffer (current-buffer)))
    (cond
     ;; If we're in the target eshell buffer, close it and return to origin
     ((eq (current-buffer) target-buffer)
      (let* ((origin-info (cdr (assoc target-buffer eshell-follow--window-origins)))
             (origin-window (car origin-info))
             (origin-buffer (cdr origin-info)))
        ;; Remove from origins alist
        (setq eshell-follow--window-origins
              (assoc-delete-all target-buffer eshell-follow--window-origins))
        ;; Delete window
        (delete-window)
        ;; Balance remaining eshell windows
        (eshell-follow--balance-eshell-windows)
        ;; Try to return to original window and buffer
        (cond
         ;; Best case: both window and buffer are still alive
         ((and origin-window (window-live-p origin-window)
               origin-buffer (buffer-live-p origin-buffer))
          (select-window origin-window)
          (switch-to-buffer origin-buffer))
         ;; Window alive but buffer is gone: just go to the window
         ((and origin-window (window-live-p origin-window))
          (select-window origin-window))
         ;; Window is gone but buffer is alive: find buffer in any window
         ((and origin-buffer (buffer-live-p origin-buffer))
          (let ((buffer-window (get-buffer-window origin-buffer)))
            (if buffer-window
                (select-window buffer-window)
              ;; Buffer exists but not visible, switch to it in current window
              (switch-to-buffer origin-buffer))))
         ;; Both gone: stay where we are
         (t nil))))
     
     ;; If target buffer is visible in current frame, switch to it
     ((get-buffer-window target-buffer)
      (select-window (get-buffer-window target-buffer)))
     
     ;; Otherwise, split and show the buffer
     (t
      ;; Store origin window AND buffer for this eshell buffer
      (push (cons target-buffer (cons origin-window origin-buffer)) eshell-follow--window-origins)
      (eshell-follow--split-window)
      (switch-to-buffer target-buffer)))))

;;;###autoload
(defun eshell-follow-kill-all ()
  "Kill all eshell-follow buffers."
  (interactive)
  (dolist (entry eshell-follow--buffer-alist)
    (when (buffer-live-p (cdr entry))
      (kill-buffer (cdr entry))))
  (setq eshell-follow--buffer-alist nil)
  (message "All eshell-follow buffers killed."))

;;;###autoload
(defun eshell-follow-list-buffers ()
  "List all active eshell-follow buffers."
  (interactive)
  (if eshell-follow--buffer-alist
      (let ((buffers (mapcar (lambda (entry)
                              (format "%s -> %s" 
                                      (car entry) 
                                      (buffer-name (cdr entry))))
                            eshell-follow--buffer-alist)))
        (message "Eshell-follow buffers:\n%s" (string-join buffers "\n")))
    (message "No eshell-follow buffers active.")))

(defvar eshell-follow-mode-map
  (let ((map (make-sparse-keymap)))
    map)
  "Keymap for eshell-follow-mode.")

;;;###autoload
(define-minor-mode eshell-follow-mode
  "Toggle directory-specific eshell buffers."
  :global t
  :keymap eshell-follow-mode-map
  :group 'eshell-follow
  (if eshell-follow-mode
      (progn
        (global-set-key (kbd eshell-follow-key-binding) #'eshell-follow-toggle)
        (message "Eshell-follow mode enabled. Use %s to toggle eshell." 
                 eshell-follow-key-binding))
    (global-unset-key (kbd eshell-follow-key-binding))
    (message "Eshell-follow mode disabled.")))

;; Clean up dead buffers periodically
(defun eshell-follow--cleanup-dead-buffers ()
  "Remove dead buffers from the alist."
  (setq eshell-follow--buffer-alist
        (seq-filter (lambda (entry)
                     (buffer-live-p (cdr entry)))
                   eshell-follow--buffer-alist)))

;; Hook to clean up when buffers are killed
(add-hook 'kill-buffer-hook
          (lambda ()
            (when (eshell-follow--is-eshell-follow-buffer-p)
              (eshell-follow--cleanup-dead-buffers)
              ;; Clean up window origins
              (setq eshell-follow--window-origins
                    (assoc-delete-all (current-buffer) eshell-follow--window-origins))
              ;; Balance remaining eshell windows
              (eshell-follow--balance-eshell-windows))))

(provide 'eshell-follow)

;;; eshell-follow.el ends here
