;;; navbar-tests.el --- Tests for navbar.el           -*- lexical-binding: t; -*-

;; Copyright (C) 2015       papaeye
;; Copyright (C) 2018-2019  Naoya Yamashita

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Offline regressions for the navbar window, layout and item lifecycle.

;;; Code:

(require 'ert)
(require 'navbar-item)

(defvar elscreen-screen-update-hook nil)
(defvar mew-biff-function nil)
(defvar navbar-test--hook nil)
(defvar navbar-test--flag nil)

(define-minor-mode navbar-test--mode
  "Test minor mode for navbar hooks."
  :global t
  :group 'navbar)

(navbar-define-item navbar-test--mode-item
  "Exercise combining an existing hook and mode callbacks."
  :mode navbar-test--mode
  :mode-on #'ignore
  :mode-off #'ignore
  :hooks (list (cons 'navbar-test--hook #'ignore)))

(defmacro navbar-test--with-mode (items &rest body)
  "Enable the navbar with ITEMS while running BODY, then clean up."
  (declare (indent 1) (debug t))
  `(save-window-excursion
     (let ((navbar-item-list ,items)
           (navbar-position 'top)
           (navbar-item-separator "|")
           (window-sides-slots '(nil nil nil nil))
           (navbar-mode nil))
       (unwind-protect
           (progn (navbar-mode 1) ,@body)
         (navbar-mode -1)))))

(defun navbar-test--text ()
  "Return the selected frame's navbar text without properties."
  (with-current-buffer (window-buffer (navbar--window (selected-frame)))
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest navbar-test-static-serialization ()
  (should (equal
           (let ((navbar-item-separator "|"))
             (navbar--serialize
              '((:value "first") (:value nil) (:value "")
                (:value "hidden" :enable navbar-test--flag)
                (:value "unbound" :enable navbar-test--unbound)
                (:value unknown-marker)
                (:value ("second" "third")) (:value glue)
                (:value "last"))))
           '("first|second|third" glue "last")))
  (let ((value (navbar--item-serialize
                '(:value (("foo" :propertize (face bold)) "bar") :padding "."))))
    (should (equal value ".foo bar."))
    (should (eq (get-text-property 1 'face value) 'bold))
    (should-not (get-text-property 0 'face value))))

(ert-deftest navbar-test-unshown-buffer-and-unknown-markers ()
  (with-temp-buffer
    (navbar-display '((:value glue) (:value unknown) (:value "visible"))
                    (current-buffer))
    (should (equal (buffer-string) "visible"))))

(ert-deftest navbar-test-initializes-dynamic-plist-without-mutating-config ()
  (let* ((cfg (list :key 'test :get (lambda () "fresh")))
         (navbar-item-list (list cfg))
         (navbar-item-alist nil))
    (unwind-protect
        (progn
          (navbar-initialize)
          (should (equal (navbar-item-value-get 'test) "fresh"))
          (should-not (plist-member cfg :value))
          (should-not (navbar-item-enabled-p 'missing)))
      (navbar-deinitialize))))

(ert-deftest navbar-test-getter-equality-force-and-disable ()
  (let ((navbar-test--flag t)
        (navbar-item-alist nil)
        (calls 0))
    (setq navbar-item-alist
          (list (list 'test :enable 'navbar-test--flag
                      :get (lambda (&optional force)
                             (cl-incf calls)
                             (or force 'unchanged))
                      :value "initial")))
    (should-not (navbar-item-update 'test))
    (should-not (navbar-item-update 'test "initial"))
    (should (navbar-item-update 'test (propertize "initial" 'face 'bold)))
    (should (eq (get-text-property 0 'face (navbar-item-value-get 'test)) 'bold))
    (setq navbar-test--flag nil)
    (should (navbar-item-update 'test))
    (should-not (navbar-item-value-get 'test))
    (should (= calls 3))))

(ert-deftest navbar-test-getter-error-preserves-last-value ()
  (let ((navbar-item-alist
         (list (list 'test :value "last known" :get (lambda () (error "Oops")))))
        warning)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type message &rest _) (setq warning message))))
      (should-not (navbar-item-update 'test))
      (should (equal warning "Cannot update test: Oops"))
      (should (equal (navbar-item-value-get 'test) "last known")))))

(ert-deftest navbar-test-item-hooks-and-initializer-see-new-state ()
  (let ((navbar-test--hook nil)
        (navbar-item-alist nil)
        (initialized 0)
        (deinitialized 0))
    (let ((navbar-item-list
           (list (list :key 'test :get (lambda () "ready")
                       :initialize (lambda ()
                                     (should (navbar-item-enabled-p 'test))
                                     (should (memq #'ignore navbar-test--hook))
                                     (cl-incf initialized))
                       :deinitialize (lambda () (cl-incf deinitialized))
                       :hooks '((navbar-test--hook . ignore))))))
      (unwind-protect
          (progn
            (navbar-initialize)
            (should (= initialized 1))
            (should (equal (navbar-item-value-get 'test) "ready"))
            (navbar-initialize)
            (should (= deinitialized 1)))
        (navbar-deinitialize))
      (should-not navbar-test--hook)
      (should (= initialized 2))
      (should (= deinitialized 2)))))

(ert-deftest navbar-test-mode-item-retains-explicit-hooks ()
  (let ((hooks (plist-get (navbar-test--mode-item) :hooks)))
    (should (equal hooks '((navbar-test--hook . ignore)
                           (navbar-test--mode-on-hook . ignore)
                           (navbar-test--mode-off-hook . ignore))))))

(ert-deftest navbar-test-deinitialize-preserves-preexisting-hook ()
  (let ((navbar-test--hook (list #'ignore))
        (navbar-item-list '((:key test :hooks ((navbar-test--hook . ignore)))))
        (navbar-item-alist nil))
    (unwind-protect (navbar-initialize) (navbar-deinitialize))
    (should (equal navbar-test--hook '(ignore)))))

(ert-deftest navbar-test-mode-renders-and-cleans-up ()
  (let ((editing-window (selected-window)) buffer window)
    (navbar-test--with-mode '("hello" "world")
      (setq window (navbar-get-window)
            buffer (window-buffer window))
      (should (equal (navbar-test--text) "hello|world"))
      (should (= (window-total-height window) 1))
      (should (eq (selected-window) editing-window))
      (should (eq window (navbar-get-window)))
      (should (eq (next-window editing-window 'no-minibuf) editing-window))
      (should-not (memq window (window-list)))
      (should (memq #'navbar-update window-size-change-functions))
      (with-current-buffer buffer
        (should-not mode-line-format)
        (should-not header-line-format))
      (navbar-mode 1)
      (should (eq window (navbar-get-window))))
    (should-not (window-live-p window))
    (should-not (buffer-live-p buffer))
    (should-not (memq #'navbar-update window-size-change-functions))
    (should-not (memq #'navbar--show-frame after-make-frame-functions))
    (should-not (memq #'navbar--delete-frame delete-frame-functions))
    (should-not (advice-member-p #'navbar-advice-next-window 'next-window))
    (should-not (advice-member-p #'navbar-advice-window-list 'window-list))
    (navbar-update)
    (navbar-sync)
    (should-not (frame-parameter nil 'navbar--buffer))))

(ert-deftest navbar-test-sidebar-lookalike-is-not-hidden-or-killed ()
  (save-window-excursion
    (let ((buffer (generate-new-buffer " *navbar lookalike*")))
      (unwind-protect
          (let ((window (split-window-below)))
            (set-window-buffer window buffer)
            (navbar-test--with-mode '("real")
              (should (memq window (window-list)))
              (should (eq (next-window (selected-window) 'no-minibuf) window)))
            (should (eq (window-buffer window) buffer)))
        (kill-buffer buffer)))))

(ert-deftest navbar-test-position-sync-recreates-at-bottom ()
  (navbar-test--with-mode '("top")
    (let ((old-window (navbar-get-window))
          (old-buffer (navbar-get-buffer)))
      (setq navbar-position 'bottom
            navbar-item-list '("bottom"))
      (navbar-sync)
      (should-not (window-live-p old-window))
      (should-not (buffer-live-p old-buffer))
      (should (eq (window-parameter (navbar-get-window) 'window-side) 'bottom))
      (should (equal (navbar-test--text) "bottom")))))

(ert-deftest navbar-test-reused-side-window-preserves-other-buffer ()
  (let ((other (generate-new-buffer " *navbar-test replacement*"))
        window buffer)
    (unwind-protect
        (progn
          (with-current-buffer other (insert "user text"))
          (navbar-test--with-mode '("bar")
            (setq window (navbar-get-window)
                  buffer (window-buffer window))
            (should (eq window (display-buffer-in-side-window
                                other '((side . top)))))
            (navbar-update)
            (should (equal (with-current-buffer other (buffer-string)) "user text"))
            (should (memq window (window-list)))
            (navbar-sync)
            (should-not (navbar--window (selected-frame)))
            (navbar-mode -1)
            (should (eq (window-buffer window) other))
            (should-not (window-parameter window 'navbar-get-window))
            (should-not (window-parameter window 'delete-window))
            (should-not (buffer-live-p buffer))))
      (kill-buffer other))))

(ert-deftest navbar-test-sync-releases-reused-side-window ()
  (with-temp-buffer
    (let ((other (current-buffer)))
      (navbar-test--with-mode '("bar")
        (let ((window (navbar-get-window)))
          (should (eq window (display-buffer-in-side-window other '((side . top)))))
          (set-window-parameter window 'navbar-test-extra 'keep)
          (navbar-sync)
          (should navbar-mode)
          (should (eq (window-buffer window) other))
          (should (eq (window-parameter window 'navbar-test-extra) 'keep))
          (dolist (param '(navbar-get-window delete-window no-other-window
                                             no-delete-other-windows))
            (should-not (window-parameter window param))))))))

(ert-deftest navbar-test-occupied-edge-is-not-taken-over ()
  (save-window-excursion
    (let ((buffer (generate-new-buffer " *navbar-test other side*")))
      (unwind-protect
          (let ((occupied
                 (display-buffer-in-side-window
                  buffer '((side . top) (window-height . 1)))))
            (navbar-test--with-mode '("hello")
              (should-not (navbar--window (selected-frame)))
              (should (eq (window-buffer occupied) buffer))
              (should-not (frame-parameter nil 'navbar--buffer))))
        (kill-buffer buffer)))))

(ert-deftest navbar-test-unavailable-side-does-not-error-or-leak ()
  (save-window-excursion
    (let ((navbar-mode nil)
          (navbar-position 'top)
          (window-sides-slots '(nil 0 nil nil)))
      (unwind-protect
          (progn
            (navbar-mode 1)
            (should-not (navbar--window (selected-frame))))
        (navbar-mode -1))
      (should-not (frame-parameter nil 'navbar--buffer)))))

(ert-deftest navbar-test-terminal-glue-distributes-spare-columns ()
  (skip-unless (not (display-graphic-p)))
  ;; Older batch Emacs versions can report a ten-column side window.
  (navbar-test--with-mode '("L" navbar-item-glue "M" navbar-item-glue "R")
    (let* ((width (window-body-width (navbar-get-window)))
           (text (navbar-test--text))
           (overflow (make-string width ?A)))
      (should (string-match-p "L +M +R" text))
      (should (= (string-width text) width))
      (setq navbar-item-list (list overflow #'navbar-item-glue "B"))
      (navbar-sync)
      (should (equal (navbar-test--text) (concat overflow "B"))))))

(ert-deftest navbar-test-initializer-error-rolls-back-mode ()
  (let ((navbar-test--hook nil)
        (navbar-item-list '((:key failing :hooks ((navbar-test--hook . ignore))
                            :initialize (lambda () (error "Initialization failed"))))))
    (should-error (navbar-mode 1))
    (should-not navbar-mode)
    (should-not navbar-test--hook)
    (should-not navbar-item-alist)
    (should-not (navbar--window (selected-frame)))
    (should-not (memq #'navbar-update window-size-change-functions))))

(ert-deftest navbar-test-time-restores-mode-line-on-teardown ()
  (let ((global-mode-string '("before" "after"))
        (display-time-mode nil)
        (display-time-timer nil)
        (display-time-string "")
        (display-time-hook nil))
    (cl-letf (((symbol-function 'display-time-mail-present-p) #'ignore))
      (unwind-protect
          (progn
            (display-time-mode 1)
            (should (memq 'display-time-string global-mode-string))
            (navbar-test--with-mode '(navbar-item-time)
              (should-not (memq 'display-time-string global-mode-string))
              (should (memq #'navbar-item-time-update display-time-hook))
              (should (> (length (navbar-test--text)) 0)))
            (should (equal global-mode-string '("before" "after" display-time-string)))
            (should-not (memq #'navbar-item-time-update display-time-hook)))
        (display-time-mode -1)))))

(ert-deftest navbar-test-time-tracks-display-time-mode-toggles ()
  (let ((global-mode-string nil)
        (display-time-mode nil)
        (display-time-timer nil)
        (display-time-string "")
        (display-time-hook nil))
    (cl-letf (((symbol-function 'display-time-mail-present-p) #'ignore))
      (navbar-test--with-mode '(navbar-item-time)
        (unwind-protect
            (progn
              (should (equal (navbar-test--text) ""))
              (display-time-mode 1)
              (should-not (memq 'display-time-string global-mode-string))
              (should (> (length (navbar-test--text)) 0))
              (display-time-mode -1)
              (should (equal (navbar-test--text) ""))
              (should-not (memq #'navbar-item-time-update display-time-hook)))
          (display-time-mode -1))))))

(ert-deftest navbar-test-optional-items-are-safe-without-packages ()
  (skip-unless (and (not (featurep 'elscreen)) (not (featurep 'mew))))
  (let ((mew-biff-function #'ignore))
    (navbar-test--with-mode '(navbar-item-elscreen navbar-item-mew "ready")
      (should (equal (navbar-test--text) "ready")))
    (should (eq mew-biff-function #'ignore))
    (should-not (memq #'navbar-item-elscreen--after-load after-load-functions))))

(ert-deftest navbar-test-elscreen-restores-only-owned-tab-hook ()
  (let ((real-featurep (symbol-function 'featurep))
        (elscreen-screen-update-hook '(ignore elscreen-tab-update))
        (navbar-item-elscreen--restore-tab-update nil)
        (navbar-item-alist nil))
    (cl-letf (((symbol-function 'featurep)
               (lambda (feature &optional subfeature)
                 (or (eq feature 'elscreen)
                     (funcall real-featurep feature subfeature))))
              ((symbol-function 'navbar-item-elscreen-update) #'ignore))
      (navbar-item-elscreen-on)
      (should-not (memq 'elscreen-tab-update elscreen-screen-update-hook))
      (navbar-item-elscreen-off)
      (should (memq 'elscreen-tab-update elscreen-screen-update-hook))
      (setq elscreen-screen-update-hook '(ignore))
      (navbar-item-elscreen-on)
      (navbar-item-elscreen-off)
      (should (equal elscreen-screen-update-hook '(ignore))))))

(ert-deftest navbar-test-keyless-entries-initialize-independently ()
  (let ((items '((:get (lambda () "A")) (:get (lambda () "B")))))
    (navbar-test--with-mode items
      (should (equal (navbar-test--text) "A|B"))
      (should (equal (navbar-item-value-get nil) "A"))
      (should-not (plist-member (car items) :value)))))

(ert-deftest navbar-test-rollback-only-cleans-reached-items ()
  (let* (seen cleaned
         (navbar-item-list
          (list (list :key 'first :deinitialize (lambda () (push 'first cleaned)))
                (list :key 'second
                      :initialize (lambda ()
                                    (setq seen (mapcar #'car navbar-item-alist))
                                    (error "Partial setup"))
                      :deinitialize (lambda () (push 'second cleaned)))
                (list :key 'third :deinitialize (lambda () (push 'third cleaned))))))
    (should-error (navbar-initialize))
    (should (equal seen '(first second third)))
    (should (equal cleaned '(second first)))
    (should-not navbar-item-alist)))


(ert-deftest navbar-test-forced-clock-and-mail-refresh ()
  (let ((display-time-mode t)
        (display-time-string "12:00")
        (navbar-item-alist (list (cons 'navbar-item-time (navbar-item-time))
                                 (cons 'navbar-item-mew (navbar-item-mew)))))
    (cl-progv '(mew-init-p mew-biff-string) '(t "Mail")
      (cl-letf (((symbol-function 'navbar-update) #'ignore))
        (navbar-item-time-update t)
        (navbar-item-mew-update t)
        (should (equal (navbar-item-value-get 'navbar-item-time) (navbar-item-time-get)))
        (should (equal (navbar-item-value-get 'navbar-item-mew) (navbar-item-mew-get)))))))

(ert-deftest navbar-test-clock-hook-ownership-without-clock-position ()
  (let ((global-mode-string nil))
    (cl-letf (((symbol-function 'display-time-update) #'ignore))
      (dolist (original '(nil (navbar-item-time-update)))
        (let ((display-time-hook original))
          (navbar-item-time-on)
          (should (memq #'navbar-item-time-update display-time-hook))
          (navbar-item-time-off)
          (should (equal display-time-hook original)))))))

(ert-deftest navbar-test-property-positions ()
  (save-window-excursion
    (let ((window (split-window)))
      (with-temp-buffer
        (set-window-buffer window (current-buffer))
        (insert (propertize "x" 'face 'bold))
        (should (eq (navbar-property-at 1 'face window) 'bold))
        (should (eq (navbar-property-at (copy-marker 1) 'face window) 'bold))
        (should-not (navbar-property-at (make-marker) 'face window))
        (delete-window window)
        (should-not (navbar-property-at 1 'face window))))))

(ert-deftest navbar-test-styled-runs-preserve-separators-and-glue ()
  (let* ((navbar-item-separator (propertize "|" 'face 'italic))
         (items '((:value "A") (:value "") (:enable nil :value "hidden")
                  (:value "B") (:value glue) (:value glue) (:value "C"))))
    (should (equal-including-properties
             (navbar--serialize items)
             (list (concat "A" navbar-item-separator "B") 'glue 'glue "C")))))

(load "cort-test" nil t)
(declare-function cort-test-test "cort-test" (test))
(declare-function cort-test-run "cort-test" ())
(defvar cort-test-test-cases)
(defvar cort-test-debug)
(defvar navbar-test--counter 0)

(ert-deftest navbar-test-cort-requires-matching-signal ()
  (should-not (cort-test-test '(sample :cort-error error nil)))
  (should-not (cort-test-test '(sample :cort-error error 1)))
  (should (cort-test-test '(sample :cort-error error (error "Expected"))))
  (should-error (cort-test-test '(sample :cort-error user-error (error "Other")))))

(ert-deftest navbar-test-cort-reports-first-result ()
  (let ((navbar-test--counter 0)
        (cort-test-debug t)
        (cort-test-test-cases '((sample :equal 0 (cl-incf navbar-test--counter)))))
    (should (string-match-p "Returned:\n1\n" (with-output-to-string (cort-test-run))))
    (should (= navbar-test--counter 1))))

(provide 'navbar-tests)
;;; navbar-tests.el ends here
