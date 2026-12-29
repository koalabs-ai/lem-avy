(defpackage :lem-avy/tests
  (:use :cl :rove :lem-avy)
  (:import-from :lem-fake-interface #:with-fake-interface))
(in-package :lem-avy/tests)

;; messages on screen start a timer, and the fake screen has no timer service
(defclass quiet-timers (lem/common/timer:timer-manager) ())
(defmethod lem/common/timer:send-timer-notification ((manager quiet-timers) continue)
  (declare (ignore continue)))

(defmacro with-text ((buffer text) &body body)
  `(lem/common/timer:with-timer-manager (make-instance 'quiet-timers)
     (with-fake-interface ()
       ;; Lem 2.3.0 keeps the current buffer of the previous fake screen
       (setf (lem:current-buffer) (lem:window-buffer (lem:current-window)))
       (let ((,buffer (lem:make-buffer "avy-test")) (lem-avy::*history* '()))
         (unwind-protect
              (progn (lem:switch-to-buffer ,buffer)
                     (lem:insert-string (lem:current-point) ,text)
                     (lem:buffer-start (lem:current-point))
                     (lem:redraw-display)
                     ,@body)
           (lem:delete-other-windows)
           (lem:switch-to-buffer (lem:make-buffer "avy-end"))
           (lem:delete-buffer ,buffer))))))

(defun keys (string)
  (map 'list (lambda (char)
               (if (char= char #\Escape) (lem:make-key :sym "Escape") (lem:make-key :sym (string char))))
       string))

(defun typing (command string)
  "Run COMMAND as if STRING was typed. :cancelled when it was cancelled."
  (let ((lem-core::*unread-keys* (keys string)))
    (handler-case (progn (funcall command) (assert (null lem-core::*unread-keys*)) :done)
      (lem:editor-abort () :cancelled))))

(defun place ()
  (list (lem:line-number-at-point (lem:current-point)) (lem:point-charpos (lem:current-point))))

(deftest labels
  (ok (equal '("a" "b") (lem-avy::make-labels 2 "abc")))
  (dolist (count '(1 3 4 9 10 28 81 82 500 5000))
    (let ((labels (lem-avy::make-labels count)))
      (ok (= count (length labels) (length (remove-duplicates labels :test #'equal))))
      (ok (apply #'<= (mapcar #'length labels)))
      (when (<= count 500)
        (ok (loop :for (label . rest) :on labels
                  :never (some (lambda (other) (uiop:string-prefix-p label other)) rest))
            "no label starts another"))))
  (ok (equal '(("" . 1) ("b" . 2)) (lem-avy::narrow-labels '(("a" . 1) ("ab" . 2) ("c" . 3)) #\a))))

(deftest matches
  (ok (equal '(0 1 5) (lem-avy::occurrences "l" "Ll ñ l")))
  (ok (null (lem-avy::occurrences "" "abc")))
  (let ((*case-fold* nil)) (ok (equal '(1 5) (lem-avy::occurrences "l" "Ll ñ l"))))
  (ok (equal '(1 5 9) (lem-avy::word-starts "(foo-bar ñu)")))
  (ok (equal (list 5 9) (lem-avy::word-starts "(foo-bar b" #\b))))

(deftest writes-labels
  (ok (equal "ab a ab" (lem-avy::write-labels "xx a xx" '((5 . "ab") (0 . "ab")))))
  (ok (equal "aab" (lem-avy::write-labels "xxx" '((0 . "ab") (1 . "ab")))) "overlapping labels")
  (ok (equal "xas" (lem-avy::write-labels "xx" '((1 . "as")))) "past the end")
  (multiple-value-bind (text column) (lem-avy::columns-of (format nil "a~Cb" #\Tab) 8)
    (ok (equal "a       b" text))
    (ok (equal '(0 1 8 9) (mapcar column '(0 1 2 3))))))

(deftest goes-to-a-character
  (with-text (b (format nil "one two~%three two~%"))
    (ok (eq :done (typing 'avy-goto-char "ts")))
    (ok (equal '(2 0) (place)) "second closest gets the second letter")
    (ok (equal (format nil "one two~%three two~%") (lem:buffer-text b)) "the text is the same")
    (ok (eq b (lem:current-buffer)))
    (ok (eq b (lem:window-buffer (lem:current-window))))
    (typing 'avy-back "")
    (ok (equal '(1 0) (place)) "and back")))

(deftest one-match-needs-no-letters
  (with-text (b (format nil "one two~%three~%"))
    (typing 'avy-goto-char-2 "hr")
    (ok (equal '(2 1) (place)))))

(deftest cancel-changes-nothing
  (with-text (b (format nil "~{~A~%~}" (loop :for i :below 200 :collect "text here")))
    (lem:move-to-line (lem:current-point) 100)
    (lem:move-to-line (lem:window-view-point (lem:current-window)) 95)
    (let ((tick (lem:buffer-modified-tick b)))
      (ok (eq :cancelled (typing 'avy-goto-word-0 (string #\Escape))))
      (ok (eql tick (lem:buffer-modified-tick b)) "the text was not touched"))
    (ok (equal '(100 0) (place)))
    (ok (= 95 (lem:line-number-at-point (lem:window-view-point (lem:current-window)))))))

(deftest goes-to-a-line
  (with-text (b (format nil "one~%~%~Cthree" #\Tab))
    (typing 'avy-goto-line "s")
    (ok (equal '(2 0) (place)) "an empty line")
    (typing 'avy-goto-line "d")
    (ok (equal '(3 0) (place)) "a last line without end")))

(deftest wrong-letter-asks-again
  (with-text (b "to to to")
    (typing 'avy-goto-word-1 "tzs")
    (ok (equal '(1 3) (place)))))

(deftest nothing-found
  (with-text (b "one")
    (ok (signals (typing 'avy-goto-char "z") 'lem:editor-error))
    (ok (equal '(1 0) (place)))))

(deftest text-with-timer
  (with-text (b "alpha beta alphabet")
    (let ((lem-core::*unread-keys*
            (append (keys "alphab") (list (lem:make-key :sym "Return")))))
      (avy-goto-char-timer))
    (ok (equal '(1 11) (place)))
    (ok (null (lem-core::buffer-overlays b)) "no marks left")))

(deftest goes-to-another-window
  (with-text (b (format nil "~{~A~%~}" (loop :for i :below 60 :collect "text")))
    (let ((other (lem:make-buffer "avy-other")) (first (lem:current-window)))
      (unwind-protect
           (progn
             (lem:split-window-vertically (lem:current-window))
             (lem:with-current-window (second (lem:window-list))
               (lem:switch-to-buffer other)
               (lem:insert-string (lem:current-point) (format nil "~%~%  zeta"))
               (lem:buffer-start (lem:current-point)))
             (typing 'avy-goto-char "z")
             (ok (eq other (lem:current-buffer)))
             (ok (equal '(3 2) (place)))
             (typing 'avy-back "")
             (ok (eq first (lem:current-window)))
             (ok (equal '(1 0) (place)))
             (let ((*all-windows* nil))
               (ok (signals (typing 'avy-goto-char "z") 'lem:editor-error))))
        (lem:delete-other-windows)
        (lem:switch-to-buffer b)
        (lem:delete-buffer other)))))

(deftest same-buffer-in-two-windows
  (with-text (b (format nil "~{~A~%~}" (loop :for i :below 100 :collect "text")))
    (lem:split-window-vertically (lem:current-window))
    (let ((second (second (lem:window-list))))
      (lem:with-current-window second
        (lem:move-to-line (lem:current-point) 60)
        (lem:move-to-line (lem:window-view-point second) 55))
      (lem:redraw-display)
      (let ((view (lem:line-number-at-point (lem:window-view-point second)))
            (point (lem:line-number-at-point (lem:window-point second)))
            (here (place)))
        (typing 'avy-goto-char (format nil "t~C" #\Escape))
        (ok (equal here (place)))
        (ok (= view (lem:line-number-at-point (lem:window-view-point second))))
        (ok (= point (lem:line-number-at-point (lem:window-point second))))))))

(deftest colors-only-the-letters
  (with-text (b (format nil "one~%~%two~%x~%"))
    (let* ((labels (lem-avy::make-labels 3))
           (copy (lem-avy::make-copy (lem:current-window)
                                     (mapcar #'cons labels
                                             (lem-avy::find-targets
                                              (lambda (text) (unless (equal text "x") '(0))))))))
      (unwind-protect
           (ok (equal (sort (copy-list labels) #'string<)
                      (sort (mapcar (lambda (overlay)
                                      (lem:points-to-string (lem:overlay-start overlay)
                                                            (lem:overlay-end overlay)))
                                    (lem-core::buffer-overlays copy))
                            #'string<)))
        (lem:delete-buffer copy)))))
