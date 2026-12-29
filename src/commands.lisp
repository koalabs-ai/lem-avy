(in-package :lem-avy)

(defvar *timeout* 0.5
  "Seconds without typing after which `avy-goto-char-timer' shows the letters.")
(defvar *case-fold* t
  "When true, upper and lower case letters are the same.")
(defvar *jump-if-single* t
  "When true and there is only one target, go there without asking.")

(defvar *history* '() "Where the last jumps started, newest first.")
(defparameter +history-length+ 50)

;;; keys

(defun read-char-key (&optional timeout)
  "The next key as a character, or :backspace, :return, or NIL after TIMEOUT seconds.
C-g and Escape cancel."
  (let ((key (if (and timeout (null lem-core::*unread-keys*))
                 (loop :for event := (receive-event timeout)
                       :until (or (null event) (key-p event))
                       :finally (return event))
                 (read-key))))
    (cond ((null key) nil)
          ((or (abort-key-p key) (match-key key :sym "Escape")) (error 'editor-abort))
          ((match-key key :sym "Return") :return)
          ((match-key key :sym "Backspace") :backspace)
          ((match-key key :sym "Space") #\Space)
          ((let ((char (key-to-char key)))
             (and char (graphic-char-p char) char)))
          (t (error 'editor-abort)))))

(defun ask-char (prompt)
  (message "~A" prompt)
  (redraw-display)
  (let ((char (read-char-key)))
    (if (characterp char) char (error 'editor-abort))))

;;; choose and jump

(defun choose (targets &key (labels (make-labels (length targets))) (other-key (constantly nil)))
  "Ask for one of TARGETS by its letters. OTHER-KEY may take a key that is not in any label:
when it returns true, that is the result."
  (cond ((null targets) (editor-error "Nothing to jump to"))
        ((and *jump-if-single* (null (rest targets))) (first targets))
        (t (call-with-copies
            (lambda (show)
              (let ((labelled (mapcar #'cons labels targets)))
                (message nil)
                (funcall show labelled)
                (loop
                  (let* ((char (read-char-key))
                         (left (and (characterp char) (narrow-labels labelled char))))
                    (cond ((and (characterp char) (null left))
                           (let ((other (funcall other-key char)))
                             (when other (return other)))
                           (message "No label starts with ~A" char)
                           (redraw-display))
                          ((null left))
                          ((equal "" (car (first left))) (return (cdr (first left))))
                          (t (setf labelled left)
                             (funcall show labelled)))))))))))

(defun remember-place ()
  (push (copy-point (current-point) :right-inserting) *history*)
  (when (< +history-length+ (length *history*))
    (let ((old (car (last *history*))))
      (when (alive-point-p old) (delete-point old))
      (setf *history* (butlast *history*)))))

(defun jump (target)
  (remember-place)
  (switch-to-window (target-window target))
  (move-point (current-point) (target-point target)))

;;; what to look for

(defun occurrences (string text)
  "Where STRING starts in TEXT."
  (when (plusp (length string))
    (loop :with test := (if *case-fold* #'char-equal #'char=)
          :for start := 0 :then (1+ found)
          :for found := (search string text :start2 start :test test)
          :while found :collect found)))

(defun word-starts (text &optional char)
  "Where words start in TEXT, only those that start with CHAR if there is one."
  (if (and char (not (alphanumericp char)))
      (occurrences (string char) text)
      (loop :for i :from 0 :below (length text)
            :when (and (alphanumericp (char text i))
                       (or (zerop i) (not (alphanumericp (char text (1- i)))))
                       (or (null char)
                           (if *case-fold*
                               (char-equal char (char text i))
                               (char= char (char text i)))))
            :collect i)))

(defun goto-positions (positions)
  (jump (choose (closest-first (find-targets positions)))))

;;; commands

(define-command avy-goto-char () ()
  "Type a character, then the letters shown on the one to go to."
  (let ((char (ask-char "Go to character: ")))
    (goto-positions (lambda (text) (occurrences (string char) text)))))

(define-command avy-goto-char-2 () ()
  "Type two characters, then the letters shown on the place to go to."
  (let* ((first (ask-char "Go to two characters: "))
         (string (coerce (list first (ask-char (format nil "Go to two characters: ~A" first)))
                         'string)))
    (goto-positions (lambda (text) (occurrences string text)))))

(defun mark-matches (string)
  "Show where STRING is on screen. Returns the overlays."
  (loop :for target :in (find-targets (lambda (text) (occurrences string text)))
        :collect (with-point ((end (target-point target)))
                   (character-offset end (length string))
                   (make-overlay (target-point target) end 'match-attribute))))

(defun read-text-with-timer ()
  "Read characters until there is a pause of `*timeout*' seconds."
  (let ((string "") (overlays '()))
    (unwind-protect
         (loop
           (message "Go to text: ~A" string)
           (redraw-display)
           (let ((char (read-char-key (and (plusp (length string)) *timeout*))))
             (case char
               ((nil :return) (return string))
               (:backspace (setf string (subseq string 0 (max 0 (1- (length string))))))
               (t (setf string (format nil "~A~C" string char))))
             (mapc #'delete-overlay overlays)
             (setf overlays (mark-matches string))))
      (mapc #'delete-overlay overlays))))

(define-command avy-goto-char-timer () ()
  "Type any text; after a short pause, type the letters shown on the place to go to."
  (let ((string (read-text-with-timer)))
    (goto-positions (lambda (text) (occurrences string text)))))

(define-command avy-goto-word-0 () ()
  "Type the letters shown on the word to go to."
  (goto-positions #'word-starts))

(define-command avy-goto-word-1 () ()
  "Type the first character of a word, then the letters shown on the one to go to."
  (let ((char (ask-char "Go to word starting with: ")))
    (goto-positions (lambda (text) (word-starts text char)))))

(define-command avy-goto-line () ()
  "Type the letters shown on the line to go to, or a line number."
  (let* ((targets (find-targets (constantly '(0))))
         (choice (choose targets :other-key #'digit-char-p)))
    (if (target-p choice)
        (jump choice)
        (let ((line (prompt-for-integer "Go to line: " :initial-value choice :min 1)))
          (remember-place)
          (move-to-line (current-point) (min line (buffer-nlines (current-buffer))))))))

(define-command avy-back () ()
  "Go back to where the last jump started."
  (loop :for point := (pop *history*)
        :while (and point (not (alive-point-p point)))
        :finally (unless point (editor-error "No earlier place"))
                 (let* ((buffer (point-buffer point))
                        (window (find buffer (cons (current-window) (window-list))
                                      :key #'window-buffer)))
                   (if window (switch-to-window window) (switch-to-buffer buffer))
                   (move-point (current-point) point)
                   (delete-point point))))
