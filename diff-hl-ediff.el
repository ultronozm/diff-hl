;;; diff-hl-ediff.el --- Ediff highlighting without comparison windows -*- lexical-binding: t -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; This file is part of GNU Emacs.
;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Toggle `diff-hl-ediff-mode' to highlight changes in the working buffer
;; using a hidden Ediff session.  Diff-hl navigation selects and refines
;; the corresponding Ediff difference without changing the window layout.
;; Edits and diff-hl updates refresh the comparison after a short idle delay.

;;; Code:

(require 'diff-hl)
(eval-when-compile (require 'ediff-util))
(declare-function ediff-really-quit "ediff-util")
(declare-function ediff-diff-at-point "ediff-util")
(declare-function ediff-unselect-and-select-difference "ediff-util")

(defvar diff-hl-ediff-mode)
(defvar diff-hl-ediff--active nil
  "Non-nil while operating on an owned background Ediff session.")
(defvar-local diff-hl-ediff--control nil)
(defvar-local diff-hl-ediff--reference nil)
(defvar-local diff-hl-ediff--signature nil)
(defvar-local diff-hl-ediff--timer nil)
(defvar-local diff-hl-ediff--suspended nil)

(defun diff-hl-ediff--preserve-mode-line (function)
  "Call FUNCTION without changing the source buffer's mode line."
  (let ((state (mapcar (lambda (symbol)
                         (list symbol (local-variable-p symbol)
                               (symbol-value symbol)))
                       '(mode-line-format mode-line-buffer-identification))))
    (unwind-protect
        (funcall function)
      (dolist (entry state)
        (if (nth 1 entry)
            (set (make-local-variable (car entry)) (nth 2 entry))
          (kill-local-variable (car entry)))))))

;; Ediff has no windowless setup.  Gate this private-API advice dynamically
;; so ordinary Ediff sessions, including sessions in other buffers, are intact.
(defun diff-hl-ediff--setup-windows (original &rest args)
  (unless diff-hl-ediff--active
    (apply original args)))

(defun diff-hl-ediff--ordinary-session (original &rest args)
  "Pause background highlighting for buffers used by an ordinary Ediff.
ARGS are the arguments to `ediff-setup'; ORIGINAL performs its setup."
  (if diff-hl-ediff--active
      (apply original args)
    (let ((sources (delete-dups
                    (cl-remove-if-not
                     (lambda (buffer)
                       (and (buffer-live-p buffer)
                            (buffer-local-value 'diff-hl-ediff-mode buffer)))
                     (list (nth 0 args) (nth 2 args) (nth 4 args)))))
          control)
      (dolist (source sources)
        (with-current-buffer source
          (setq diff-hl-ediff--suspended t)
          (when (timerp diff-hl-ediff--timer)
            (cancel-timer diff-hl-ediff--timer))
          (setq diff-hl-ediff--timer nil)
          (diff-hl-ediff--stop)))
      (unwind-protect
          (progn
            (setq control (apply original args))
            (when sources
              (with-current-buffer control
                ;; This runs after Ediff has removed its session from the
                ;; source buffers and finished its normal cleanup hooks.
                (add-hook 'ediff-after-quit-hook-internal
                          (lambda ()
                            (dolist (source sources)
                              (diff-hl-ediff--resume source)))
                          nil t)))
            control)
        (unless (buffer-live-p control)
          (dolist (source sources)
            (diff-hl-ediff--resume source)))))))

(defun diff-hl-ediff--resume (source)
  "Schedule background highlighting in SOURCE after ordinary Ediff."
  (when (buffer-live-p source)
    (with-current-buffer source
      (when diff-hl-ediff-mode
        (diff-hl-ediff--schedule)))))

(defun diff-hl-ediff--stop ()
  "Stop the owned session, preserving the source mode line."
  (diff-hl-ediff--preserve-mode-line #'diff-hl-ediff--stop-1))

(defun diff-hl-ediff--stop-1 ()
  "Dispose of the owned session without invoking window restoration hooks."
  (when (buffer-live-p diff-hl-ediff--control)
    (let ((diff-hl-ediff--active t))
      (save-excursion
        (with-current-buffer diff-hl-ediff--control
          ;; `ediff-cleanup-mess' displays both variants.  Dispose of the
          ;; session's private buffers ourselves instead.
          (let ((ediff-quit-hook nil)
                (ediff-cleanup-hook nil)
                (ediff-keep-variants t)
                (ediff-grab-mouse nil)
                (buffers (list ediff-diff-buffer ediff-custom-diff-buffer
                               ediff-fine-diff-buffer ediff-error-buffer
                               (current-buffer))))
            (ediff-really-quit nil)
            (dolist (buffer buffers)
              (when (buffer-live-p buffer)
                (kill-buffer buffer))))))))
  (setq diff-hl-ediff--control nil)
  (when (buffer-live-p diff-hl-ediff--reference)
    (kill-buffer diff-hl-ediff--reference))
  (setq diff-hl-ediff--reference nil
        diff-hl-ediff--signature nil))

(defun diff-hl-ediff--select ()
  "Select a difference while preserving the source mode line."
  (diff-hl-ediff--preserve-mode-line #'diff-hl-ediff--select-1))

(defun diff-hl-ediff--select-1 ()
  "Select the Ediff difference nearest point without moving any windows."
  (when (buffer-live-p diff-hl-ediff--control)
    (let ((pos (point))
          (diff-hl-ediff--active t))
      (save-excursion
        (with-current-buffer diff-hl-ediff--control
          (when (> ediff-number-of-differences 0)
            (ediff-unselect-and-select-difference
             (1- (max 1 (ediff-diff-at-point 'B pos))) nil t)))))))

(defun diff-hl-ediff--refresh ()
  "Refresh the background comparison unless ordinary Ediff owns the buffer."
  (when (and diff-hl-ediff--suspended
             (not (cl-some #'buffer-live-p ediff-this-buffer-ediff-sessions)))
    (setq diff-hl-ediff--suspended nil))
  (unless diff-hl-ediff--suspended
    (diff-hl-ediff--refresh-1)))

(defun diff-hl-ediff--refresh-1 ()
  "Refresh the background comparison and select the hunk at point."
  (let* ((source (current-buffer))
         (base (diff-hl--ediff-reference-buffer
                (or buffer-file-name
                    (buffer-file-name (buffer-base-buffer)))))
         (text (with-current-buffer base
                 (save-restriction
                   (widen)
                   (buffer-substring-no-properties (point-min) (point-max)))))
         (signature (list (buffer-chars-modified-tick) text)))
    (unless (and (buffer-live-p diff-hl-ediff--control)
                 (equal signature diff-hl-ediff--signature))
      (diff-hl-ediff--stop)
      (when (bound-and-true-p ediff-this-buffer-ediff-sessions)
        (user-error "Finish the existing Ediff session before enabling diff-hl Ediff"))
      (setq diff-hl-ediff--reference
            (generate-new-buffer " *diff-hl Ediff base*"))
      (with-current-buffer diff-hl-ediff--reference
        (insert text)
        (setq buffer-read-only t)
        (set-buffer-modified-p nil))
      (let ((diff-hl-ediff--active t)
            ;; Background sessions must not run display-oriented user hooks.
            (ediff-before-setup-hook nil)
            (ediff-startup-hook nil)
            (ediff-prepare-buffer-hook nil)
            (ediff-make-buffers-readonly-at-startup nil)
            (ediff-select-control-window-on-setup nil))
        (diff-hl-ediff--preserve-mode-line
         (lambda ()
           (save-excursion
             (setq diff-hl-ediff--control
                   (ediff-buffers diff-hl-ediff--reference source))))))
      (setq diff-hl-ediff--signature signature))
    (diff-hl-ediff--select)))

(defun diff-hl-ediff--refresh-safely (buffer)
  "Refresh BUFFER, disabling the mode if the comparison fails."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (timerp diff-hl-ediff--timer)
        (cancel-timer diff-hl-ediff--timer))
      (setq diff-hl-ediff--timer nil)
      (when diff-hl-ediff-mode
        (condition-case err
            (diff-hl-ediff--refresh)
          (error
           (diff-hl-ediff-mode -1)
           (message "Diff-hl Ediff disabled: %s" (error-message-string err))))))))

(defun diff-hl-ediff--schedule (&rest _)
  "Schedule a refresh after editing or an indicator update."
  (when (timerp diff-hl-ediff--timer)
    (cancel-timer diff-hl-ediff--timer))
  (setq diff-hl-ediff--timer
        (run-with-idle-timer 0.3 nil #'diff-hl-ediff--refresh-safely
                             (current-buffer))))

(defun diff-hl-ediff--navigate ()
  "Refresh immediately when navigating, including after unsaved edits."
  (diff-hl-ediff--refresh-safely (current-buffer)))

(defun diff-hl-ediff--parent-mode-changed ()
  "Disable background highlighting when diff-hl is disabled."
  (unless diff-hl-mode
    (diff-hl-ediff-mode -1)))

(defun diff-hl-ediff--disable ()
  "Remove local hooks, timers, and the owned session."
  (setq diff-hl-ediff-mode nil
        diff-hl-ediff--suspended nil)
  (when (timerp diff-hl-ediff--timer)
    (cancel-timer diff-hl-ediff--timer))
  (setq diff-hl-ediff--timer nil)
  (remove-hook 'after-change-functions #'diff-hl-ediff--schedule t)
  (remove-hook 'diff-hl-after-update-hook #'diff-hl-ediff--schedule t)
  (remove-hook 'diff-hl-after-navigation-hook #'diff-hl-ediff--navigate t)
  (remove-hook 'diff-hl-mode-hook #'diff-hl-ediff--parent-mode-changed t)
  (remove-hook 'kill-buffer-hook #'diff-hl-ediff--disable t)
  (remove-hook 'change-major-mode-hook #'diff-hl-ediff--disable t)
  (diff-hl-ediff--stop)
  (unless (cl-some (lambda (buffer)
                     (buffer-local-value 'diff-hl-ediff-mode buffer))
                   (buffer-list))
    (advice-remove 'ediff-setup-windows #'diff-hl-ediff--setup-windows)
    (advice-remove 'ediff-setup #'diff-hl-ediff--ordinary-session)))

;;;###autoload
(define-minor-mode diff-hl-ediff-mode
  "Show Ediff highlights in this buffer without comparison windows.
Diff-hl hunk navigation also selects the corresponding Ediff difference,
including word-level refinement.  Changes refresh after 0.3 idle seconds.
The comparison uses the same base as `diff-hl-ediff-current-hunk'.
Enable `diff-hl-mode' first.  Ordinary Ediff temporarily pauses background
highlighting in its buffers; highlighting resumes after that session quits."
  :group 'diff-hl
  :lighter " hlEdiff"
  (if (not diff-hl-ediff-mode)
      (diff-hl-ediff--disable)
    (condition-case err
        (progn
          (unless diff-hl-mode
            (user-error "Enable diff-hl-mode first"))
          (require 'ediff)
          (require 'ediff-util)
          (advice-add 'ediff-setup-windows :around #'diff-hl-ediff--setup-windows)
          (advice-add 'ediff-setup :around #'diff-hl-ediff--ordinary-session)
          (diff-hl-ediff--refresh)
          (add-hook 'after-change-functions #'diff-hl-ediff--schedule nil t)
          (add-hook 'diff-hl-after-update-hook #'diff-hl-ediff--schedule nil t)
          (add-hook 'diff-hl-after-navigation-hook #'diff-hl-ediff--navigate nil t)
          (add-hook 'diff-hl-mode-hook #'diff-hl-ediff--parent-mode-changed nil t)
          (add-hook 'kill-buffer-hook #'diff-hl-ediff--disable nil t)
          (add-hook 'change-major-mode-hook #'diff-hl-ediff--disable nil t))
      (error
       (setq diff-hl-ediff-mode nil)
       (diff-hl-ediff--disable)
       (signal (car err) (cdr err))))))

(provide 'diff-hl-ediff)
;;; diff-hl-ediff.el ends here
