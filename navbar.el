;;; navbar.el --- Navigation bar for Emacs           -*- lexical-binding: t; -*-

;; Copyright (C) 2015       papaeye
;; Copyright (C) 2018-2019  Naoya Yamashita
;; Copyright (C) 2019       ROCKTAKEY

;; Author: papaeye <papaeye@gmail.com>
;; Maintainer: Naoya Yamashita <conao3@gmail.com>
;; Maintainer: ROCKTAKEY <rocktakey@gmail.com>
;; Keywords: convenience
;; Version: 0.1.0
;; URL: https://github.com/conao3/navbar.el
;; Package-Requires: ((emacs "24.4"))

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

;; navbar.el is a navigation bar for Emacs.
;; Just like the navbar component of Bootstrap <http://getbootstrap.com/>,
;; navbar.el can contain various components called navbar items.
;;
;; navbar.el requires Emacs 24.4 or later.

;;; Code:

(defconst navbar-version "0.1.0")

(require 'cl-lib)
(require 'subr-x)

;;; Customization

(defgroup navbar nil
  "Navigation bar for Emacs."
  :group 'environment)

(defvar navbar-mode)

(defun navbar-custom-set-item-list (sym val)
  "Set SYM as VAL and call `navbar-sync'."
  (set-default sym val)
  (when (bound-and-true-p navbar-mode)
    (navbar-sync)))

(defcustom navbar-item-list nil
  "List of navbar items.
It is necessary to run `navbar-sync' to reflect the change of this."
  :set #'navbar-custom-set-item-list
  :type '(repeat (choice (string :tag "Literal text")
			 (plist :tag "Literal property list")
			 (function :tag "Factory function")))
  :group 'navbar)

(defcustom navbar-item-separator
  (propertize " "
	      'display '(space :width 0.2)
	      'face `(:background ,(face-background 'default)))
  "String to separate navbar items."
  :type 'string
  :group 'navbar)

(defcustom navbar-item-padding
  (propertize " " 'display '(space :width 0.5))
  "String used to pad a navbar item."
  :type 'string
  :group 'navbar)

(defcustom navbar-position 'top
  "Edge of the frame where the navigation bar appears.
Run `navbar-sync' after changing this with `setq'."
  :type '(choice (const :tag "Top" top) (const :tag "Bottom" bottom))
  :set #'navbar-custom-set-item-list
  :group 'navbar)

(defcustom navbar-display-function #'navbar-display
  "Function to display a list of navbar items in a buffer.
It receives two arguments: the list of navbar items and the buffer."
  :type 'function
  :group 'navbar)

(defcustom navbar-lighter " nav"
  "The `navbar-mode' lighter."
  :type 'string
  :group 'navbar)

(defface navbar
  '((t :inherit fringe))
  "Face of the navbar buffer."
  :group 'navbar)

(defface navbar-item
  '((t :foreground "#eee8d5" :background "#b58900"))
  "Default face of the navbar item."
  :group 'navbar)

(defconst navbar-font-lock-keywords
  '(("(\\(navbar-define-item\\)\\>\\s-*\\(\\(?:\\sw\\|\\s_\\)+\\)?"
     (1 font-lock-keyword-face)
     (2 font-lock-function-name-face nil t))))

;;; Polyfills

(defun navbar-delete-side-window (window)
  "Delete side window WINDOW.  Polyfill of `delete-side-window'."
  (let ((window-combination-resize
         (window-parameter (window-parent window) 'window-side))
        (ignore-window-parameters t))
    (delete-window window)))

(defun navbar-property-at (point prop window)
  "Return the text property PROP at POINT in WINDOW's buffer.
Return nil when POINT is not a buffer position or WINDOW is not live."
  (when (markerp point)
    (setq point (marker-position point)))
  (when (and (window-live-p window) (integerp point))
    (with-current-buffer (window-buffer window)
      (when (<= (point-min) point (point-max))
        (get-text-property point prop)))))

;;; Features

(defvar navbar-item-alist nil)
(defvar navbar--installed-item-hooks nil)

(defmacro navbar-define-item (item doc &rest args)
  "Define a navbar item ITEM.
A navbar item is a plain property list.
This macro defines a function ITEM which returns a property list.
If :get property described below is supplied in ARGS, this macro also
defines a function ITEM-update which updates the navbar buffer cleverly.

DOC is a doc string for function ITEM.

:enable
	VALUE should be a symbol of a variable.
	If the symbol value is nil, the navbar item is not displayed.
:get	VALUE should be a function which returns the current value of
	the navbar item.
	It should return symbol `unchanged' if the value is not updated.
:initialize
	VALUE should be a function which is run by `navbar-initialize'
	if ENABLE is non-nil at that time.
:deinitialize
	VALUE should be a function which is run by `navbar-deinitialize'.
:hooks	VALUE should be a list of cons:
	CAR is a symbol of a hook and CDR is a function.
	Each function is added to the corresponding hook by
	`navbar-initialize' and removed from it by `navbar-deinitialize'.
:mode	VALUE should be a symbol of a mode.
:mode-on
	VALUE should be a function added to MODE-on-hook.
	It is removed from the hook by `navbar-deinitialize'.
	This is also run by `navbar-initialize'
	if the mode is enabled at that time.
:mode-off
	VALUE should be a function added to MODE-off-hook.
	It is removed from the hook by `navbar-deinitialize'.
	This is also run by `navbar-deinitialize'."
  (declare (indent defun) (doc-string 2))
  (let ((key `(quote ,item))
	(item-update (intern (concat (symbol-name item) "-update")))
	(enable t)
	getter
	get
	initialize
	deinitialize
	hooks
	;; for mode
	mode
	mode-on-hook
	mode-on-func
	mode-off-hook
	mode-off-func
	mode-hooks
	;; for extra keywords
	extra-keywords
	keyword)

    (while (keywordp (setq keyword (car args)))
      (setq args (cdr args))
      (pcase keyword
	(`:enable (setq enable `(quote ,(pop args))))
	(`:get (setq getter (pop args)))
	(`:initialize (setq initialize (list :initialize (pop args))))
	(`:deinitialize (setq deinitialize (list :deinitialize (pop args))))
	(`:hooks (setq hooks (list :hooks (pop args))))
	(`:mode (setq mode (pop args)))
	(`:mode-on (setq mode-on-func (pop args)))
	(`:mode-off (setq mode-off-func (pop args)))
	(_ (push keyword extra-keywords)
	   (push (pop args) extra-keywords))))

    (when getter
      (setq get (list :get getter)))

    (when mode
      (setq enable `(quote ,mode))
      (setq mode-on-hook (intern (concat (symbol-name mode) "-on-hook")))
      (setq mode-off-hook (intern (concat (symbol-name mode) "-off-hook")))
      (when mode-on-func
	(setq initialize (list :initialize mode-on-func))
	(push (list 'cons `(quote ,mode-on-hook) mode-on-func) mode-hooks))
      (when mode-off-func
	(setq deinitialize (list :deinitialize mode-off-func))
	(push (list 'cons `(quote ,mode-off-hook) mode-off-func) mode-hooks))
      (when mode-hooks
        (setq hooks (list :hooks
                          `(append ,(cadr hooks)
                                   (list ,@(nreverse mode-hooks)))))))

    `(progn
       ,(when getter
	  `(defun ,item-update (&optional force)
             ,(format "Update the navbar item `%s', passing through FORCE." item)
	     (when (navbar-item-update ,key force)
	       (navbar-update))))
       (defun ,item ()
	 ,doc
	 (list :key ,key :enable ,enable
	       ,@get
	       ,@initialize
	       ,@deinitialize
	       ,@hooks
	       ,@(nreverse extra-keywords))))))

(defun navbar-item-value-get (key)
  "Return KEY's :value property value."
  (plist-get (cdr (assq key navbar-item-alist))
	     :value))

(defun navbar-item-enabled-p (key)
  "Return non-nil if KEY names an enabled item."
  (let ((entry (assq key navbar-item-alist)))
    (and entry (navbar--item-enabled-p (cdr entry)))))

(defun navbar--item-enabled-p (item)
  "Return non-nil if ITEM is enabled."
  (if (not (plist-member item :enable))
      t
    (let ((flag (plist-get item :enable)))
      (and (symbolp flag) (boundp flag) (symbol-value flag)))))

(defun navbar-item-update (key &optional force)
  "Update KEY's value by calling its :get function if it has one.
Pass optional non-nil FORCE through to the getter.  Return non-nil if
the value changed.  A getter can return `unchanged' to keep the previous
value.  If a getter signals an error, warn and keep its previous value."
  (navbar--update-entry (assq key navbar-item-alist) force))

(defun navbar--update-entry (entry &optional force)
  "Refresh ENTRY directly, passing non-nil FORCE to its getter."
  (let* ((item (cdr entry))
         (getter (plist-get item :get)))
    (when getter
      (condition-case err
          (let ((value (when (navbar--item-enabled-p item)
                         (if force (funcall getter force) (funcall getter)))))
            (unless (or (eq value 'unchanged)
                        (equal-including-properties value (plist-get item :value)))
              (setcdr entry (plist-put item :value value))
              t))
        (error
         (display-warning 'navbar
                          (format "Cannot update %S: %s" (car entry)
                                  (error-message-string err)))
         nil)))))

(defun navbar--item-propertize (value &rest properties)
  "Apply display and padding PROPERTIES to item VALUE."
  (let ((plist properties)
	p v)
    (while plist
      (setq p (pop plist))
      (setq v (pop plist))
      (pcase p
	(`:truncate (setq value (truncate-string-to-width value v nil nil t)))
	(`:propertize (setq value (apply #'propertize value v)))
	(`:padding (setq value (concat v value v)))
	(`:padding-left (setq value (concat v value)))
	(`:padding-right (setq value (concat value v))))))
  value)

(defun navbar--item-value-serialize (value)
  "Convert item VALUE to a string.
VALUE can be a string, a cons of a string and a property list
or a list of them.  If it is a list, this uses `concat'
to concatenate the elements of the list."
  (cond
   ((null value) nil)
   ((stringp value) value)
   ((keywordp (cadr value))
    (apply #'navbar--item-propertize
	   (navbar--item-value-serialize (car value))
	   (cdr value)))
   (t
    (concat (navbar--item-value-serialize (car value))
	    (navbar--item-value-serialize (cdr value))))))

(defun navbar--item-serialize (item)
  "Convert ITEM to a string if possible.
If an item value is a symbol, the symbol is returned as is.
If ITEM has multiple string values,
they are concatenated with `navbar-item-separator'."
  (let ((value (plist-get item :value)))
    (if (and (symbolp value) value)
	value
      (apply #'navbar--item-propertize
	     (mapconcat #'navbar--item-value-serialize
                        (if (or (stringp value) (keywordp (cadr value)))
                            (list value)
                          value)
			navbar-item-separator)
	     item))))

(defun navbar--serialize (item-list)
  "Convert ITEM-LIST to strings and layout markers, skipping hidden items."
  (let (parts result)
    (cl-labels ((flush ()
                  (when parts
                    (push (mapconcat #'identity (nreverse parts) navbar-item-separator)
                          result)
                    (setq parts nil))))
      (dolist (item item-list)
        (when (navbar--item-enabled-p item)
          (let ((value (navbar--item-serialize item)))
            (cond
             ((eq value 'glue) (flush) (push value result))
             ((and (stringp value) (> (length value) 0))
              (push value parts))))))
      (flush))
    (nreverse result)))

(defun navbar--expand-glues (values window)
  "Distribute unused width in WINDOW among the glue markers in VALUES.
When WINDOW is nil or there is no space left, drop the markers."
  (let* ((strings (cl-remove-if-not #'stringp values))
         (count (cl-count 'glue values)))
    (if (or (zerop count) (not (window-live-p window)))
        strings
      (let* ((frame (window-frame window))
             (graphic (display-graphic-p frame))
             (text (apply #'concat strings))
             (width (if graphic
                        (if (fboundp 'string-pixel-width)
                            (with-selected-frame frame (string-pixel-width text))
                          (* (string-width text) (frame-char-width frame)))
                      (string-width text)))
             (space (- (window-body-width window graphic) width)))
        (if (<= space 0)
            strings
          (let ((each (/ space count))
                (extra (% space count)))
            (mapcar
             (lambda (value)
               (if (eq value 'glue)
                   (let ((size (+ each (if (> extra 0) 1 0))))
                     (setq extra (1- extra))
                     (if (and graphic (> size 0))
                         (propertize " " 'display `(space :width (,size)))
                       (make-string size ?\s)))
                 value))
             values)))))))

(defun navbar-display (item-list buffer)
  "Display serialized ITEM-LIST in BUFFER."
  (let* ((values (navbar--serialize item-list))
         (window (get-buffer-window buffer t))
         (text (apply #'concat (navbar--expand-glues values window))))
    (with-current-buffer buffer
      (unless (equal-including-properties (buffer-string) text)
        (let (deactivate-mark)
          (erase-buffer)
          (insert text))))))

(defvar navbar--suspend-display nil)

(defun navbar-update (&optional frame)
  "Refresh the existing navbar window on FRAME, or on all frames if nil."
  (when (and navbar-mode (not navbar--suspend-display))
    (dolist (target (if frame (list frame) (navbar-frame-list)))
      (let ((window (navbar--window target)))
        (when window
          (with-selected-frame target
            (funcall navbar-display-function
                     (mapcar #'cdr navbar-item-alist)
                     (window-buffer window))))))))

(defun navbar--normalize-item (item)
  "Resolve ITEM into a private copy of its property list."
  (when (functionp item)
    (setq item (funcall item)))
  (when (stringp item)
    (setq item (list :key t :value item)))
  (let ((rest item))
    (while (and (consp rest) (keywordp (car rest)) (consp (cdr rest)))
      (setq rest (cddr rest)))
    (when rest
      (error "Invalid navbar item: %S" item)))
  (copy-sequence item))

(defun navbar-initialize ()
  "Rebuild `navbar-item-alist', set up hooks and populate dynamic items."
  (let* ((items (mapcar #'navbar--normalize-item navbar-item-list))
         (navbar--suspend-display t)
         reached initialized)
    (navbar-deinitialize)
    (unwind-protect
        (progn
          (dolist (item items)
            (push (cons (plist-get item :key) item) navbar-item-alist))
          (setq navbar-item-alist (nreverse navbar-item-alist))
          (dolist (entry navbar-item-alist)
            (push entry reached)
            (let* ((item (cdr entry))
                   (init (plist-get item :initialize)))
              (dolist (hook (plist-get item :hooks))
                (let* ((name (car hook))
                       (fn (cdr hook))
                       (value (and (default-boundp name) (default-value name))))
                  (unless (or (equal fn value) (and (listp value) (member fn value)))
                    (add-hook name fn)
                    (push hook navbar--installed-item-hooks))))
              (when (and init (navbar--item-enabled-p item))
                (funcall init))
              (navbar--update-entry entry)))
          (setq initialized t))
      (unless initialized
        (setq navbar-item-alist (nreverse reached))
        (navbar-deinitialize)))))

(defun navbar-deinitialize ()
  "Remove item hooks and release resources acquired by navbar items."
  (let ((navbar--suspend-display t))
    (dolist (hook navbar--installed-item-hooks)
      (remove-hook (car hook) (cdr hook)))
    (setq navbar--installed-item-hooks nil)
    (unwind-protect
        (dolist (entry navbar-item-alist)
          (let* ((item (cdr entry))
                 (fn (plist-get item :deinitialize)))
            (when fn
              (condition-case err
                  (funcall fn)
                (error
                 (display-warning 'navbar
                                  (format "Cannot clean up %S: %s" (car entry)
                                          (error-message-string err))))))))
      (setq navbar-item-alist nil))))

(defun navbar-sync ()
  "Reinitialize navbar items and refresh all eligible frames.
When `navbar-mode' is disabled, changes take effect on next activation."
  (interactive)
  (when navbar-mode
    (navbar-initialize)
    (mapc #'navbar--show-frame (navbar-frame-list))))

;;; GUI

(defvar navbar-base-map
  (let ((map (make-sparse-keymap)))
    (dolist (mouse '("mouse-1" "mouse-2" "mouse-3"))
      (dolist (kind '("" "drag-" "down-"))
	(dolist (repeat '("" "double-" "triple-"))
	  (dolist (modifier '("" "A-" "C-" "H-" "M-" "S-" "s-"))
	    (define-key map
	      (kbd (concat modifier "<" repeat kind mouse ">"))
	      'ignore)))))
    map)
  "Keymap ignoring all mouse events.")

(defun navbar-get-buffer-name (&optional frame)
  "Return the navbar buffer name for FRAME, defaulting to the selected frame."
  (let* ((frame (or frame (selected-frame)))
         (buffer (frame-parameter frame 'navbar--buffer))
         (printed (prin1-to-string frame)))
    (if (buffer-live-p buffer)
        (buffer-name buffer)
      (concat " *navbar "
              (if (string-match " \\([^ ]+\\)>\\'" printed)
                  (match-string 1 printed)
                printed)
              "*"))))

(defun navbar-get-buffer (&optional frame)
  "Return the navbar buffer for FRAME, creating it if necessary."
  (let* ((frame (or frame (selected-frame)))
         (buffer (frame-parameter frame 'navbar--buffer)))
    (unless (buffer-live-p buffer)
      (setq buffer (generate-new-buffer (navbar-get-buffer-name frame)))
      (set-frame-parameter frame 'navbar--buffer buffer)
      (with-current-buffer buffer
        (setq-local mode-line-format nil)
        (setq-local header-line-format nil)
        (setq-local cursor-type nil)
        (setq-local truncate-lines t)
        (setq-local window-size-fixed 'height)
        (use-local-map navbar-base-map)
        (buffer-face-set 'navbar)))
    buffer))

(defvar navbar-display-table
  (let ((table (make-display-table)))
    ;; Don't display the truncation indicator `$'
    (set-display-table-slot table 'truncation ?\n)
    table)
  "Display table for navbar.el.")

(defvar navbar--inhibit-window-filter nil)

(defun navbar--owned-window-p (window)
  "Return non-nil if WINDOW still displays its frame's navbar buffer."
  (and (window-live-p window)
       (window-parameter window 'navbar-get-window)
       (eq (window-buffer window)
           (frame-parameter (window-frame window) 'navbar--buffer))))

(defun navbar--release-reused-windows (frame)
  "Clear navbar parameters on side windows reused by other buffers on FRAME."
  (let ((navbar--inhibit-window-filter t))
    (dolist (window (window-list frame 'no-minibuf))
      (when (and (window-parameter window 'navbar-get-window)
                 (not (navbar--owned-window-p window)))
        (set-window-parameter window 'navbar-get-window nil)
        (dolist (pair '((delete-window . ignore) (no-other-window . t)
                        (no-delete-other-windows . t)))
          (when (eq (window-parameter window (car pair)) (cdr pair))
            (set-window-parameter window (car pair) nil)))))))

(defun navbar--window (frame)
  "Find the existing navbar window on FRAME without creating one."
  (when (frame-live-p frame)
    (let ((navbar--inhibit-window-filter t))
      (cl-find-if #'navbar--owned-window-p
                  (window-list frame 'no-minibuf)))))

(defun navbar--eligible-frame-p (frame)
  "Return non-nil if FRAME can display a navbar."
  (and (frame-live-p frame)
       (not (frame-parameter frame 'parent-frame))
       (not (window-minibuffer-p (frame-root-window frame)))))

(defun navbar-get-window (&optional frame)
  "Return or create the navbar window on FRAME, if the edge is available."
  (let* ((frame (or frame (selected-frame)))
         (old (navbar--window frame))
         (navbar--inhibit-window-filter t))
    (when (navbar--eligible-frame-p frame)
      (if (and old (eq navbar-position (window-parameter old 'window-side)))
          old
        (when old
          (navbar-kill-buffer-and-window frame))
        ;; Emacs may reuse another side window when it cannot split one.
        ;; Do not take over a window owned by another package.
        (unless (cl-find-if
                 (lambda (window) (eq navbar-position (window-parameter window 'window-side)))
                 (window-list frame 'no-minibuf))
          (with-selected-frame frame
            (let ((window (display-buffer-in-side-window
                           (navbar-get-buffer frame)
                           `((side . ,navbar-position) (window-height . 1)
                             (window-parameters
                              . ((delete-window . ignore) (no-other-window . t)
                                 (no-delete-other-windows . t) (navbar-get-window . t)))))))
              (when (window-live-p window)
                (set-window-fringes window 0 0)
                (set-window-display-table window navbar-display-table)
                window))))))))

(defun navbar-kill-buffer-and-window (&optional frame)
  "Remove the navbar window and its buffer from FRAME if they exist."
  (let* ((frame (or frame (selected-frame)))
         (window (navbar--window frame))
         (buffer (frame-parameter frame 'navbar--buffer))
         (navbar--inhibit-window-filter t))
    (unwind-protect
        (when window
          (navbar-delete-side-window window))
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (set-frame-parameter frame 'navbar--buffer nil))))

(defun navbar--delete-frame (frame)
  "Release FRAME's navbar buffer before FRAME is deleted."
  (let ((buffer (frame-parameter frame 'navbar--buffer)))
    (when (buffer-live-p buffer)
      (kill-buffer buffer))))

(defun navbar-frame-list ()
  "Return the live non-child frames that can display a navbar."
  (cl-remove-if-not #'navbar--eligible-frame-p (frame-list)))

(defun navbar--show-frame (frame)
  "Display and update the navbar on FRAME if enabled and eligible."
  (when navbar-mode
    (navbar--release-reused-windows frame)
    (when (navbar-get-window frame)
      (navbar-update frame))))

;;; Advice

(defvar navbar-advice-list '((next-window . navbar-advice-next-window)
                             (window-list . navbar-advice-window-list))
  "List of functions and their corresponding navbar advice.")

(defun navbar-advice-next-window (fn &optional window minibuf all-frames)
  "Call FN with WINDOW, MINIBUF and ALL-FRAMES, skipping navbar windows."
  (let* ((first (funcall fn window minibuf all-frames))
         (next first))
    (unless navbar--inhibit-window-filter
      (while (and (navbar--owned-window-p next)
                  (progn
                    (setq next (funcall fn next minibuf all-frames))
                    (not (eq next first))))))
    next))

(defun navbar-advice-window-list (fn &rest args)
  "Call FN with ARGS and filter navbar windows from its result."
  (let ((windows (apply fn args)))
    (if navbar--inhibit-window-filter
        windows
      (cl-remove-if #'navbar--owned-window-p
                    windows))))

(defun navbar-advice-add ()
  "Install the advice in `navbar-advice-list'."
  (dolist (pair navbar-advice-list)
    (advice-add (car pair) :around (cdr pair))))

(defun navbar-advices-remove ()
  "Remove the advice in `navbar-advice-list'."
  (dolist (pair navbar-advice-list)
    (advice-remove (car pair) (cdr pair))))

;;; Minor mode

(defun navbar-setup ()
  "Start updating the navbar and display it on existing frames."
  (navbar-initialize)
  (navbar-advice-add)
  (add-hook 'after-make-frame-functions #'navbar--show-frame)
  (add-hook 'delete-frame-functions #'navbar--delete-frame)
  (add-hook 'window-size-change-functions #'navbar-update)
  (font-lock-add-keywords 'emacs-lisp-mode navbar-font-lock-keywords)
  (mapc #'navbar--show-frame (navbar-frame-list)))

(defun navbar-teardown ()
  "Remove all navbar buffers and windows and stop refreshing the navbar."
  (remove-hook 'after-make-frame-functions #'navbar--show-frame)
  (remove-hook 'delete-frame-functions #'navbar--delete-frame)
  (remove-hook 'window-size-change-functions #'navbar-update)
  (navbar-advices-remove)
  (font-lock-remove-keywords 'emacs-lisp-mode navbar-font-lock-keywords)
  (navbar-deinitialize)
  (dolist (frame (frame-list))
    (navbar--release-reused-windows frame)
    (when (or (frame-parameter frame 'navbar--buffer) (navbar--window frame))
      (navbar-kill-buffer-and-window frame))))

;;;###autoload
(define-minor-mode navbar-mode
  "Toggle the navigation bar on all eligible frames."
  :global t
  :group 'navbar
  :lighter navbar-lighter
  (if navbar-mode
      (let (ready)
        (unwind-protect
            (progn (navbar-setup)
                   (setq ready t))
          (unless ready
            (setq navbar-mode nil)
            (navbar-teardown))))
    (navbar-teardown)))

(provide 'navbar)
;;; navbar.el ends here
