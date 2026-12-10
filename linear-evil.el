;;; linear-evil.el --- Evil & evil-collection integration for linear.el -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: linear.el contributors
;; Keywords: tools, emulation

;;; Commentary:

;; First-class `evil' and `evil-collection'-style integration for `linear.el'.
;; Automatically activates when `evil' is loaded; safe to require when `evil'
;; is not installed.

;;; Code:

(require 'linear-list)
(require 'linear-issue)
(require 'linear-edit)
(require 'linear-transient)
(require 'linear-share)

(declare-function evil-set-initial-state "evil-core" (mode state))
(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(declare-function evil-exit-visual-state "evil-states" (&optional buffer message))
(declare-function linear-set-project "linear" (&optional force-refresh))

(defcustom linear-evil-enable t
  "When non-nil, configure Evil bindings for `linear.el' modes automatically."
  :type 'boolean
  :group 'linear)

(defun linear-evil-mark-visual (beg end)
  "Mark issues in Evil visual selection BEG..END and return to normal state."
  (interactive "r")
  (linear-list-mark beg end)
  (when (fboundp 'evil-exit-visual-state)
    (evil-exit-visual-state)))

(defun linear-evil-unmark-visual (beg end)
  "Unmark issues in Evil visual selection BEG..END and return to normal state."
  (interactive "r")
  (linear-list-unmark beg end)
  (when (fboundp 'evil-exit-visual-state)
    (evil-exit-visual-state)))

(defun linear-evil-flag-delete-visual (beg end)
  "Flag issues in Evil visual selection BEG..END for soft-delete."
  (interactive "r")
  (linear-list-flag-delete beg end)
  (when (fboundp 'evil-exit-visual-state)
    (evil-exit-visual-state)))

(defun linear-evil-setup ()
  "Configure Evil initial states and `evil-collection'-style keybindings."
  (when (and linear-evil-enable (featurep 'evil))
    ;; Initial states
    (evil-set-initial-state 'linear-list-mode 'normal)
    (evil-set-initial-state 'linear-issue-mode 'normal)

    ;; `linear-list-mode' — normal state (evil-collection-dired + evil-collection-magit)
    (evil-define-key* 'normal linear-list-mode-map
      (kbd "RET")       #'linear-list-open-at-point
      (kbd "TAB")       #'linear-list-toggle-section
      (kbd "<tab>")     #'linear-list-toggle-section
      (kbd "<backtab>") #'linear-list-toggle-all-sections
      ;; Evil folding
      (kbd "za")        #'linear-list-toggle-section
      (kbd "zo")        #'linear-list-open-section
      (kbd "zc")        #'linear-list-close-section
      (kbd "zR")        #'linear-list-expand-all-sections
      (kbd "zM")        #'linear-list-collapse-all-sections
      ;; Section jumping
      (kbd "gj")        #'linear-list-next-section
      (kbd "gk")        #'linear-list-previous-section
      (kbd "]]")        #'linear-list-next-section
      (kbd "[[")        #'linear-list-previous-section
      ;; Dired marking & soft delete
      (kbd "m")         #'linear-list-mark
      (kbd "u")         #'linear-list-unmark
      (kbd "U")         #'linear-list-unmark-all
      (kbd "t")         #'linear-list-toggle-marks
      (kbd "d")         #'linear-list-flag-delete
      (kbd "x")         #'linear-list-execute-flagged
      ;; Refresh, browse, copy, quit
      (kbd "r")         #'linear-list-refresh
      (kbd "gx")        #'linear-list-browse-at-point
      (kbd "Y")         #'linear-share-transient
      (kbd "q")         #'quit-window
      ;; Scope & Transient prefixes
      (kbd "P")         #'linear-set-project
      (kbd "?")         #'linear-dispatch
      (kbd "c")         #'linear-create-transient
      (kbd "e")         #'linear-edit-transient
      (kbd "s")         #'linear-set-state
      (kbd "L")         #'linear-link-transient
      (kbd "f")         #'linear-filter-transient
      (kbd "S")         #'linear-sort-transient)

    ;; `linear-list-mode' — visual state for bulk marking ranges
    (evil-define-key* 'visual linear-list-mode-map
      (kbd "m")         #'linear-evil-mark-visual
      (kbd "u")         #'linear-evil-unmark-visual
      (kbd "d")         #'linear-evil-flag-delete-visual)

    ;; `linear-issue-mode' — normal state
    (evil-define-key* 'normal linear-issue-mode-map
      (kbd "RET")       #'linear-issue-follow-at-point
      (kbd "C-o")       #'linear-issue-back
      (kbd "^")         #'linear-issue-back
      (kbd "r")         #'linear-issue-refresh
      (kbd "gx")        #'linear-issue-browse
      (kbd "Y")         #'linear-share-transient
      (kbd "q")         #'quit-window
      (kbd "e")         #'linear-edit-transient
      (kbd "s")         #'linear-set-state
      (kbd "L")         #'linear-link-transient
      (kbd "C")         #'linear-issue-add-comment
      (kbd "c")         #'linear-create-transient
      (kbd "d")         #'linear-issue-archive
      (kbd "u")         #'linear-issue-unlink-at-point
      (kbd "?")         #'linear-dispatch)

    ;; `linear-edit-mode' — ZZ / ZQ (with-editor / evil-collection convention)
    (evil-define-key* 'normal linear-edit-mode-map
      (kbd "ZZ")        #'linear-edit-commit
      (kbd "ZQ")        #'linear-edit-cancel)))

(with-eval-after-load 'evil
  (linear-evil-setup))

(provide 'linear-evil)
;;; linear-evil.el ends here
