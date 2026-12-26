;;; navbar-item.el --- Items for navbar.el  -*- lexical-binding: t; -*-

;; Copyright (C) 2015  papaeye

;; Author: papaeye <papaeye@gmail.com>
;; Keywords: convenience

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
;; See the GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see  <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Built-in and optional navbar items.

;;; Code:

(require 'navbar)
(require 'format-spec)


;;; Glue

(navbar-define-item navbar-item-glue
  "Navbar item for glue."
  :value 'glue)


;;; version

(defface navbar-item-version
  '((t :inherit navbar-item))
  "Face of `navbar-item-version'."
  :group 'navbar)

(navbar-define-item navbar-item-version
  "Navbar item for `navbar-version'."
  :value (propertize
	  "\u00bb\u00bb"
	  'face 'navbar-item-version
	  'help-echo (concat "navbar " navbar-version)))


;;; time

;; This navbar item displays `display-time-string' in the navbar buffer
;; instead of the mode line.

;; time.el; Emacs attached Elisp package
(require 'time)

(defvar navbar-item-time--installed-hook nil
  "Non-nil if navbar installed its own clock update hook.")

(defvar navbar-item-time--mode-string-position nil
  "Original position of the time entry removed from `global-mode-string'.")

(defface navbar-item-time
  '((t :inherit navbar-item))
  "Face of `navbar-item-time'."
  :group 'navbar)

(defun navbar-item-time-get ()
  "Return the clock text with padding and a face, or nil if empty."
  (when (and (stringp display-time-string) (> (length display-time-string) 0))
    (list (substring-no-properties display-time-string)
          :padding navbar-item-padding
          :propertize '(face navbar-item-time))))

(defun navbar-item-time-on ()
  "Move the clock from the mode line to the navbar."
  (unless (memq #'navbar-item-time-update display-time-hook)
    (setq navbar-item-time--mode-string-position
          (cl-position 'display-time-string global-mode-string))
    (when navbar-item-time--mode-string-position
      (setq global-mode-string (remq 'display-time-string global-mode-string)))
    (add-hook 'display-time-hook #'navbar-item-time-update)
    (setq navbar-item-time--installed-hook t))
  (display-time-update))

(defun navbar-item-time-off ()
  "Remove the navbar clock hook and restore the mode-line clock."
  (when navbar-item-time--installed-hook
    (remove-hook 'display-time-hook #'navbar-item-time-update)
    (setq navbar-item-time--installed-hook nil))
  (when (and navbar-item-time--mode-string-position
             (not (memq 'display-time-string global-mode-string)))
    (let ((index (min navbar-item-time--mode-string-position
                      (length global-mode-string))))
      (setq global-mode-string
            (append (cl-subseq global-mode-string 0 index)
                    (list 'display-time-string)
                    (nthcdr index global-mode-string)))))
  (setq navbar-item-time--mode-string-position nil)
  (force-mode-line-update t)
  (navbar-item-time-update))

;;;###autoload (autoload 'navbar-item-time "navbar-item")
(navbar-define-item navbar-item-time
  "Navbar item for `display-time-mode' support."
  :get (lambda (&optional _force) (navbar-item-time-get))
  :mode display-time-mode
  :mode-on #'navbar-item-time-on
  :mode-off #'navbar-item-time-off)


;;; mew

;; mew.el
(defvar mew-biff-string)
(defvar mew-biff-function)

(defface navbar-item-mew
  '((t :inherit navbar-item))
  "Face of `navbar-item-mew'."
  :group 'navbar)

(defvar navbar-item-mew-biff-function-original nil)
(defvar navbar-item-mew--installed nil
  "Non-nil when the navbar installed its Mew callback.")

(defun navbar-item-mew-biff-function (n)
  "Pass N to the original Mew callback and refresh the navbar item."
  (when (functionp navbar-item-mew-biff-function-original)
    (funcall navbar-item-mew-biff-function-original n))
  (navbar-item-mew-update))

(defun navbar-item-mew-get ()
  "Return the Mew notification text with padding and a face."
  (and (boundp 'mew-biff-string) mew-biff-string
       (list mew-biff-string
	     :padding-left navbar-item-padding
	     :propertize '(face navbar-item-mew))))

(defun navbar-item-mew-delete-mode-string ()
  "Remove the Mew notification from the mode line."
  (setq global-mode-string (remq 'mew-biff-string global-mode-string)))

(defun navbar-item-mew-on ()
  "Install the Mew callback and hooks used by the navbar."
  (unless navbar-item-mew--installed
    (setq navbar-item-mew-biff-function-original mew-biff-function
          mew-biff-function #'navbar-item-mew-biff-function
          navbar-item-mew--installed t))
  (add-hook 'mew-status-update-hook #'navbar-item-mew-delete-mode-string)
  (add-hook 'mew-pop-sentinel-hook #'navbar-item-mew-update)
  (add-hook 'mew-imap-sentinel-hook #'navbar-item-mew-update))

(defun navbar-item-mew-off ()
  "Remove the navbar Mew hooks and restore the previous callback."
  (when navbar-item-mew--installed
    (when (eq mew-biff-function #'navbar-item-mew-biff-function)
      (setq mew-biff-function navbar-item-mew-biff-function-original))
    (setq navbar-item-mew-biff-function-original nil
          navbar-item-mew--installed nil))
  (remove-hook 'mew-status-update-hook #'navbar-item-mew-delete-mode-string)
  (remove-hook 'mew-pop-sentinel-hook #'navbar-item-mew-update)
  (remove-hook 'mew-imap-sentinel-hook #'navbar-item-mew-update))

;;;###autoload (autoload 'navbar-item-mew "navbar-item")
(navbar-define-item navbar-item-mew
  "Navbar item for Mew support."
  :enable mew-init-p
  :get (lambda (&optional _force) (navbar-item-mew-get))
  :initialize #'navbar-item-mew-on
  :deinitialize #'navbar-item-mew-off
  :hooks (list (cons 'mew-init-hook #'navbar-item-mew-on)
	       (cons 'mew-quit-hook #'navbar-item-mew-off)))


;;; elscreen

;; This navbar item displays tabs of ElScreen in the navbar buffer
;; instead of the header line.
;;
;; This uses the following faces and variable of ElScreen for the look
;; and feel of tabs:
;;
;; * `elscreen-tab-current-screen-face'
;; * `elscreen-tab-other-screen-face'
;; * `elscreen-tab-display-kill-screen'

;; format-spec.el; Emacs attached package
(declare-function format-spec "format-spec")

;; elscreen.el
(defvar elscreen-tab-display-kill-screen)
(declare-function elscreen-kill "elscreen")
(declare-function elscreen-kill-screen-and-buffers "elscreen")
(declare-function elscreen-goto "elscreen")
(declare-function elscreen-screen-modified-p "elscreen")
(declare-function elscreen-get-screen-list "elscreen")
(declare-function elscreen-get-screen-to-name-alist "elscreen")
(declare-function elscreen-get-current-screen "elscreen")
(declare-function elscreen-get-previous-screen "elscreen")
(declare-function elscreen-tab-update "elscreen")
(defvar elscreen-screen-update-hook)

(defcustom navbar-item-elscreen-tab-truncate 16
  "Width to truncate the tab body."
  :type 'integer
  :group 'navbar)

(defcustom navbar-item-elscreen-tab-body-format
  (concat "%s\u00bb" navbar-item-padding "%n")
  "String to be formatted using `format-spec' and shown in the tab body.

The following characters are replaced:
%s:	screen number
%n:	screen name"
  :type 'string
  :group 'navbar)

(defface navbar-item-elscreen-tab-previous-screen
  '((t :inherit elscreen-tab-other-screen-face))
  "Face for the previous screen."
  :group 'navbar)

(defun navbar-item-elscreen-screen-command (command)
  "Return a mouse handler for COMMAND on the clicked screen."
  (lambda (event)
    (interactive "e")
    (let* ((position (event-start event))
	   (point (posn-point position))
	   (window (posn-window position))
	   (screen (navbar-property-at point 'navbar-item-elscreen-screen window)))
      (when (integerp screen)
        (funcall command screen)))))

(defun navbar-item-elscreen-kill-screen-help (window _object pos)
  "Return help text for the screen tab at POS in WINDOW."
  (let ((screen (navbar-property-at pos 'navbar-item-elscreen-screen window)))
    (when (integerp screen)
      (format "mouse-1: kill screen %d, M-mouse-1: kill screen %d and buffers on it"
              screen screen))))

(defvar navbar-item-elscreen-kill-screen-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "<mouse-1>") (navbar-item-elscreen-screen-command
				       'elscreen-kill))
    (define-key map (kbd "M-<mouse-1>") (navbar-item-elscreen-screen-command
					 'elscreen-kill-screen-and-buffers))
    map))

(defvar navbar-item-elscreen-tab-body-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "<mouse-1>") (navbar-item-elscreen-screen-command
				       'elscreen-goto))
    map))

(defvar navbar-item-elscreen-kill-screen
  (concat (propertize "[\u00d7]"
		      'keymap navbar-item-elscreen-kill-screen-map
		      'help-echo 'navbar-item-elscreen-kill-screen-help)
	  ;; Reset the keymap for the right item
	  (propertize " " 'display '(space :width 0))))

(defun navbar-item-elscreen-get (&optional force)
  "Return the ElScreen tabs, or keep the prior value if unchanged.
Non-nil FORCE refreshes tabs even when the screens have not changed."
  (cond
   ((not (featurep 'elscreen)) nil)
   ((or (window-minibuffer-p)
        ;; Query the change tracker even on a forced refresh.
        (not (or (elscreen-screen-modified-p 'navbar-item-elscreen-get) force)))
    'unchanged)
   (t
    (let ((screen-list (sort (copy-sequence (elscreen-get-screen-list)) '<))
          (screen-to-name-alist (elscreen-get-screen-to-name-alist))
          (current-screen (elscreen-get-current-screen))
          (previous-screen (elscreen-get-previous-screen))
          deactivate-mark)
      (mapcar
       (lambda (screen)
         (let* ((screen-name (or (cdr (assq screen screen-to-name-alist)) ""))
                (tab-face (cond
                           ((eql screen current-screen)
                            'elscreen-tab-current-screen-face)
                           ((eql screen previous-screen)
                            'navbar-item-elscreen-tab-previous-screen)
                           (t
                            'elscreen-tab-other-screen-face)))
                (tab-body (list (format-spec navbar-item-elscreen-tab-body-format
                                             `((?s . ,screen)
                                               (?n . ,screen-name)))
                                :truncate navbar-item-elscreen-tab-truncate
                                :propertize
                                (list 'help-echo screen-name
                                      'keymap navbar-item-elscreen-tab-body-map)
                                :padding navbar-item-padding)))
           (list (cond
                  ((not elscreen-tab-display-kill-screen)
                   (list tab-body))
                  ((eq elscreen-tab-display-kill-screen 'right)
                   (list tab-body navbar-item-elscreen-kill-screen))
                  (t
                   (list navbar-item-elscreen-kill-screen tab-body)))
                 :propertize (list 'face tab-face
                                   'pointer 'hand
                                   'navbar-item-elscreen-screen screen))))
       screen-list)))))

(defvar navbar-item-elscreen--restore-tab-update nil)

(defun navbar-item-elscreen-on ()
  "Use the navbar to refresh ElScreen tabs when ElScreen is loaded."
  (when (featurep 'elscreen)
    (when (and (boundp 'elscreen-screen-update-hook)
               (memq #'elscreen-tab-update elscreen-screen-update-hook))
      (setq navbar-item-elscreen--restore-tab-update t)
      (remove-hook 'elscreen-screen-update-hook #'elscreen-tab-update))
    (add-hook 'elscreen-screen-update-hook #'navbar-item-elscreen-update)
    (navbar-item-elscreen-update 'force)))

(defun navbar-item-elscreen--after-load (_file)
  "Set up ElScreen integration if ElScreen is loaded."
  (when (featurep 'elscreen)
    (remove-hook 'after-load-functions #'navbar-item-elscreen--after-load)
    (navbar-item-elscreen-on)))

(defun navbar-item-elscreen-off ()
  "Restore ElScreen's original tab update hook if navbar removed it."
  (remove-hook 'elscreen-screen-update-hook #'navbar-item-elscreen-update)
  (when navbar-item-elscreen--restore-tab-update
    (add-hook 'elscreen-screen-update-hook #'elscreen-tab-update)
    (setq navbar-item-elscreen--restore-tab-update nil)))

;;;###autoload (autoload 'navbar-item-elscreen "navbar-item")
(navbar-define-item navbar-item-elscreen
  "Navbar item for ElScreen support."
  :get #'navbar-item-elscreen-get
  :initialize #'navbar-item-elscreen-on
  :deinitialize #'navbar-item-elscreen-off
  :hooks (list (cons 'after-load-functions #'navbar-item-elscreen--after-load)))

(provide 'navbar-item)
;;; navbar-item.el ends here
