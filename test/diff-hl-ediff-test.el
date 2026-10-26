;;; diff-hl-ediff-test.el --- Background Ediff tests -*- lexical-binding: t -*-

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

;;; Code:

(require 'ert)
(require 'diff-hl-ediff)
(require 'ediff)
(require 'ediff-util)

(defun diff-hl-ediff-test--layout ()
  (mapcar (lambda (window)
            (list window (window-buffer window) (window-edges window)
                  (window-point window) (window-start window)))
          (window-list)))

(defmacro diff-hl-ediff-test--with-file (&rest body)
  "Run BODY in a modified file in a temporary Git repository."
  (declare (indent 0))
  `(let* ((directory (make-temp-file "diff-hl-ediff-test-" t))
          (default-directory directory)
          (file (expand-file-name "sample" directory))
          buffer)
     (unwind-protect
         (save-window-excursion
           (with-temp-file file
             (insert "first old word\nunchanged\nunchanged\nunchanged\nlast old word\n"))
           (dolist (args '(("init" "-q") ("add" "sample")
                           ("-c" "user.name=Test" "-c" "user.email=test@example.org"
                            "commit" "-qm" "Initial")))
             (should (zerop (apply #'call-process "git" nil nil nil args))))
           (setq buffer (find-file-noselect file))
           (switch-to-buffer buffer)
           (erase-buffer)
           (insert "first new word\nunchanged\nunchanged\nunchanged\nlast new word\n")
           (goto-char (point-min))
           (diff-hl-mode 1)
           ,@body)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (diff-hl-ediff-mode -1)
           (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory directory t))))

(ert-deftest diff-hl-ediff-windowless-navigation-and-cleanup ()
  (diff-hl-ediff-test--with-file
    (set-window-buffer (split-window-right) (get-buffer-create "*scratch*"))
    (let ((layout (diff-hl-ediff-test--layout))
          (mode-line mode-line-format)
          (identification mode-line-buffer-identification)
          (contents (buffer-string))
          (before-hook (lambda () (ert-fail "Display hook ran")))
          control reference)
      (let ((ediff-before-setup-hook (list before-hook))
            (ediff-startup-hook (list before-hook))
            (ediff-quit-hook (list before-hook))
            (ediff-cleanup-hook (list before-hook)))
        (diff-hl-ediff-mode 1)
        (setq control diff-hl-ediff--control
              reference diff-hl-ediff--reference)
        (should (equal layout (diff-hl-ediff-test--layout)))
        (should (equal mode-line mode-line-format))
        (should (equal identification mode-line-buffer-identification))
        (should (= (buffer-local-value 'ediff-current-difference control) 0))
        (diff-hl-ediff--navigate)
        (should (eq control diff-hl-ediff--control))
        ;; Supply the same line overlays navigation uses, independent of
        ;; asynchronous VC indicator updates.
        (diff-hl-remove-overlays)
        (diff-hl--update-overlays '((1 1 1 change) (5 1 1 change)) nil)
        (let ((diff-hl-next-previous-hunk-auto-recenter nil))
          (diff-hl-next-hunk)
          (should (= (buffer-local-value 'ediff-current-difference control) 1))
          (diff-hl-previous-hunk)
          (should (= (buffer-local-value 'ediff-current-difference control) 0)))
        (diff-hl-ediff-mode -1))
      (should (equal layout (diff-hl-ediff-test--layout)))
      (should (equal mode-line mode-line-format))
      (should (equal identification mode-line-buffer-identification))
      (should (equal contents (buffer-string)))
      (should (buffer-modified-p))
      (should-not (buffer-live-p control))
      (should-not (buffer-live-p reference))
      (should-not ediff-this-buffer-ediff-sessions)
      (should-not (cl-find-if (lambda (o) (overlay-get o 'ediff))
                              (overlays-in (point-min) (point-max)))))))

(ert-deftest diff-hl-ediff-refreshes-text-and-index ()
  (diff-hl-ediff-test--with-file
    (let ((diff-hl-show-staged-changes nil)
          (diff-hl-highlight-reference-function nil))
      (diff-hl-ediff-mode 1)
      (let ((old-control diff-hl-ediff--control))
        (goto-char (point-max))
        (insert "another change\n")
        (diff-hl-ediff--navigate)
        (should-not (buffer-live-p old-control))
        (should (buffer-live-p diff-hl-ediff--control)))
      (save-buffer)
      (should (zerop (call-process "git" nil nil nil "add" "sample")))
      (run-hooks 'diff-hl-after-update-hook)
      (should (timerp diff-hl-ediff--timer))
      (cancel-timer diff-hl-ediff--timer)
      (diff-hl-ediff--refresh-safely (current-buffer))
      (should diff-hl-ediff-mode)
      (should (= (buffer-local-value 'ediff-number-of-differences
                                     diff-hl-ediff--control) 0)))))

(ert-deftest diff-hl-ediff-cleans-up-on-buffer-kill ()
  (diff-hl-ediff-test--with-file
    (diff-hl-ediff-mode 1)
    (let ((control diff-hl-ediff--control)
          (reference diff-hl-ediff--reference))
      (set-buffer-modified-p nil)
      (kill-buffer (current-buffer))
      (should-not (buffer-live-p control))
      (should-not (buffer-live-p reference)))))

(ert-deftest diff-hl-ediff-disables-with-parent-mode ()
  (diff-hl-ediff-test--with-file
    (diff-hl-ediff-mode 1)
    (let ((control diff-hl-ediff--control))
      (diff-hl-mode -1)
      (should-not diff-hl-ediff-mode)
      (should-not (buffer-live-p control))
      (should-not (advice-member-p #'diff-hl-ediff--setup-windows
                                  'ediff-setup-windows)))))

(ert-deftest diff-hl-ediff-pauses-for-ordinary-session ()
  (diff-hl-ediff-test--with-file
    (diff-hl-ediff-mode 1)
    (let* ((source (current-buffer))
           (background diff-hl-ediff--control)
           (contents (buffer-string))
           (ediff-window-setup-function #'ediff-setup-windows-plain)
           (ordinary (diff-hl-ediff-current-hunk)))
      (unwind-protect
          (progn
            (should (buffer-live-p ordinary))
            (should-not (buffer-live-p background))
            (should (window-live-p
                     (buffer-local-value 'ediff-window-B ordinary)))
            (with-current-buffer source
              (should diff-hl-ediff-mode)
              (should diff-hl-ediff--suspended)
              ;; Indicator updates and navigation must not restart the hidden
              ;; session while ordinary Ediff is still using this buffer.
              (run-hooks 'diff-hl-after-update-hook)
              (diff-hl-ediff--navigate)
              (should-not diff-hl-ediff--control))
            (with-current-buffer ordinary
              (let ((ediff-keep-variants t))
                (ediff-really-quit nil)))
            (with-current-buffer source
              (should (timerp diff-hl-ediff--timer))
              (diff-hl-ediff--refresh-safely source)
              (should diff-hl-ediff-mode)
              (should-not diff-hl-ediff--suspended)
              (should (buffer-live-p diff-hl-ediff--control))
              (should (equal contents (buffer-string)))
              (should (buffer-modified-p))))
        (when (buffer-live-p ordinary)
          (with-current-buffer ordinary
            (let ((ediff-keep-variants t))
              (ediff-really-quit nil))))))))

(ert-deftest diff-hl-ediff-does-not-pause-for-unrelated-session ()
  (diff-hl-ediff-test--with-file
    (diff-hl-ediff-mode 1)
    (let ((source (current-buffer))
          (background diff-hl-ediff--control)
          (a (generate-new-buffer " *diff-hl-test-A*"))
          (b (generate-new-buffer " *diff-hl-test-B*"))
          (ediff-window-setup-function #'ediff-setup-windows-plain)
          ordinary)
      (unwind-protect
          (progn
            (with-current-buffer a (insert "old\n"))
            (with-current-buffer b (insert "new\n"))
            (setq ordinary (ediff-buffers a b))
            (with-current-buffer source
              (should-not diff-hl-ediff--suspended)
              (should (eq background diff-hl-ediff--control))
              (should (buffer-live-p background))))
        (when (buffer-live-p ordinary)
          (with-current-buffer ordinary
            (let ((ediff-keep-variants t))
              (ediff-really-quit nil))))
        (kill-buffer a)
        (kill-buffer b)))))

(provide 'diff-hl-ediff-test)
;;; diff-hl-ediff-test.el ends here
