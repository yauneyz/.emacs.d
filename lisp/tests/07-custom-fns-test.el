;;; 07-custom-fns-test.el --- Tests for custom window helpers -*- lexical-binding: t; -*-

(require 'ert)
(require '07-custom-fns)

(defun my/test-window-layout ()
  "Return each window with its buffer and edges."
  (mapcar (lambda (w) (list w (window-buffer w) (window-edges w)))
          (window-list nil 'nomini (frame-first-window))))

(defmacro my/test-with-splits (&rest body)
  "Run BODY in a frame with uneven splits and a protected side window."
  `(save-window-excursion
     (let ((my/maximized-windows nil)
           (ignore-window-parameters t))
       (delete-other-windows)
       (switch-to-buffer "*scratch*")
       (split-window-right 30)
       (split-window-below 6)
       (setq ignore-window-parameters nil)
       (with-current-buffer (get-buffer-create " *side*")
         (let ((side (display-buffer-in-side-window
                      (current-buffer) '((side . left) (window-width . 15)))))
           (set-window-parameter side 'no-delete-other-windows t)
           ,@body)))))

(ert-deftest my/toggle-maximize-window-round-trips ()
  (my/test-with-splits
   (let ((before (my/test-window-layout))
         (selected (selected-window)))
     (should (= (length before) 4))
     (my/toggle-maximize-window)
     (should (one-window-p t))
     (should (eq (selected-window) selected))
     (my/toggle-maximize-window)
     (should (equal (my/test-window-layout) before))
     (should (eq (selected-window) selected)))))

(ert-deftest my/toggle-maximize-window-handles-side-window ()
  (my/test-with-splits
   (let ((before (my/test-window-layout)))
     (select-window side)
     (my/toggle-maximize-window)
     (should (one-window-p t))
     (my/toggle-maximize-window)
     (should (equal (my/test-window-layout) before))
     (should (eq (window-parameter side 'window-side) 'left)))))

(ert-deftest my/toggle-maximize-window-restores-after-popup-and-keeps-point ()
  (my/test-with-splits
   (with-temp-buffer
     (insert (make-string 50 ?x))
     (switch-to-buffer (current-buffer))
     (goto-char 5)
     (let ((before (my/test-window-layout)))
       (my/toggle-maximize-window)
       (goto-char 20)
       (split-window-below)
       (my/toggle-maximize-window)
       (should (equal (my/test-window-layout) before))
       (should (= (window-point) 20))))))

(ert-deftest my/toggle-maximize-window-is-bound ()
  (should (eq (lookup-key global-map (kbd "C-S-f")) #'my/toggle-maximize-window)))
