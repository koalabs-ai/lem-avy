(in-package :lem-avy)

;;; Lem cannot draw one text over another. While the letters are on screen,
;;; each window shows a dimmed copy of its visible lines with the letters
;;; written in it. The buffer of the user is never changed.

(define-attribute label-attribute
  (t :foreground "white" :background "#c4204f" :bold t))
(define-attribute background-attribute
  (:light :foreground "#8a8a8a")
  (:dark :foreground "#6c6c6c"))
(define-attribute match-attribute
  (:light :background "#ffd9a0")
  (:dark :background "#7a4a00"))

(defvar *all-windows* t
  "When true, look for targets in every window; otherwise only in the current one.")

(defparameter +max-padding+ 20000
  "Blank lines added at most to a copy so that its line numbers stay right.")

(defstruct target window point)

(defun windows ()
  (if *all-windows*
      (cons (current-window) (remove (current-window) (window-list)))
      (list (current-window))))

(defun visible-end (window)
  "A temporary point just after the last text WINDOW shows."
  (let ((point (copy-point (window-view-point window) :temporary)))
    (if (loop :repeat (lem-core::window-height-without-modeline window)
              :always (move-to-next-virtual-line point 1 window))
        point
        (buffer-end point))))

(defun map-visible-lines (function window)
  "Call FUNCTION with a point at the start of each line, its text, and the visible part of it."
  (let ((view (window-view-point window)) (end (visible-end window)))
    (with-point ((point view))
      (line-start point)
      (loop :while (point< point end)
            :do (let ((text (line-string point)))
                  (funcall function point text
                           (if (same-line-p point view) (point-charpos view) 0)
                           (if (same-line-p point end) (point-charpos end) (length text))))
            :while (line-offset point 1)))))

(defun find-targets (positions)
  "Targets on screen. POSITIONS gets the text of a line and returns the places in it."
  (loop :for window :in (windows)
        :append (let ((found '()))
                  (map-visible-lines
                   (lambda (point text from to)
                     (dolist (position (funcall positions text))
                       (when (or (< (1- from) position to) (= from to position))
                         (let ((place (copy-point point :temporary)))
                           (line-offset place 0 position)
                           (push (make-target :window window :point place) found)))))
                   window)
                  (nreverse found))))

(defun closest-first (targets)
  "TARGETS ordered by distance to the cursor; those of other windows go last."
  (flet ((distance (target)
           (let ((point (target-point target)) (cursor (current-point)))
             (if (eq (target-window target) (current-window))
                 (+ (* 1000 (abs (- (line-number-at-point point) (line-number-at-point cursor))))
                    (min 999 (abs (- (point-charpos point) (point-charpos cursor)))))
                 most-positive-fixnum))))
    (mapcar #'cdr (stable-sort (mapcar (lambda (target) (cons (distance target) target)) targets)
                               #'< :key #'car))))

;;; the copies

(defun columns-of (text tab-width)
  "TEXT with its tabs as spaces, and a function from a place in TEXT to one in the result."
  (let ((places (make-array (1+ (length text)))) (column 0))
    (values (with-output-to-string (out)
              (loop :for char :across text :for i :from 0
                    :do (setf (aref places i) column)
                        (let ((width (if (char= char #\Tab) (- tab-width (mod column tab-width)) 1)))
                          (if (char= char #\Tab)
                              (loop :repeat width :do (write-char #\Space out))
                              (write-char char out))
                          (incf column width)))
              (setf (aref places (length text)) column))
            (lambda (place) (aref places (min place (length text)))))))

(defun write-labels (text labels)
  "TEXT with LABELS, a list of (column . label), written over it; and their (start . end)."
  (let* ((labels (sort (copy-list labels) #'< :key #'car))
         (end (loop :for (column . label) :in labels :maximize (+ column (length label))))
         (result (make-string (max (length text) (or end 0)) :initial-element #\Space)))
    (replace result text)
    ;; from left to right: the first letter of every label stays visible
    (loop :for (column . label) :in labels :do (replace result label :start1 column))
    (values result (loop :for (column . label) :in labels
                         :collect (cons column (+ column (length label)))))))

(defun make-copy (window labelled)
  "A buffer like the visible part of WINDOW with LABELLED written in it.
Also returns the places in it of the view and of the cursor."
  (let* ((source (window-buffer window))
         (copy (make-buffer (buffer-name source) :temporary t :enable-undo-p nil))
         (view (window-view-point window))
         (cursor (window-point window))
         (tab-width (variable-value 'tab-width :default source))
         (before (min +max-padding+ (1- (line-number-at-point view))))
         (out (copy-point (buffer-point copy) :left-inserting))
         (places '()) view-place cursor-place)
    (flet ((blank-lines (count)
             (insert-string out (make-string count :initial-element #\Newline)))
           (place (column)
             (let ((point (copy-point out :temporary)))
               (line-offset point 0 column)
               point)))
      (blank-lines before)
      (map-visible-lines
       (lambda (point text from to)
         (declare (ignore from to))
         (multiple-value-bind (plain column) (columns-of text tab-width)
           (multiple-value-bind (line spans)
               (write-labels plain
                             (loop :for (label . target) :in labelled
                                   :when (and (eq window (target-window target))
                                              (same-line-p point (target-point target)))
                                   :collect (cons (funcall column (point-charpos (target-point target)))
                                                  label)))
             (insert-string out line :attribute 'background-attribute)
             (loop :for (start . end) :in spans
                   ;; the end must stay when more text is added right after it
                   :do (make-overlay (place start) (place end) 'label-attribute
                                     :end-point-kind :right-inserting))
             (when (same-line-p point view)
               (setf view-place (place (funcall column (point-charpos view)))))
             (when (same-line-p point cursor)
               (setf cursor-place (place (funcall column (point-charpos cursor)))))
             (push line places)
             (insert-character out #\Newline))))
       window)
      (blank-lines (max 0 (min +max-padding+ (- (buffer-nlines source) before (length places) 1))))
      (delete-point out)
      (let ((start (or view-place (copy-point (buffer-start-point copy) :temporary))))
        (values copy start (or cursor-place start))))))

(defun show-buffer (window buffer view cursor)
  (with-current-window window
    (lem-core::%switch-to-buffer buffer nil nil)
    (move-point (window-view-point window) view)
    (move-point (window-point window) cursor)))

(defun call-with-copies (function)
  "Call FUNCTION with a function that shows labels, then put every window back as it was."
  (let* ((current (current-window))
         (cursor (copy-point (current-point) :temporary))
         (saved (mapcar (lambda (window)
                          (list window (window-buffer window)
                                (copy-point (window-view-point window) :temporary)
                                (copy-point (window-point window) :temporary)))
                        (windows)))
         (copies '()))
    (labels ((put-back ()
               (loop :for (window buffer view point) :in saved
                     :do (show-buffer window buffer view point))
               (setf (current-window) current
                     (current-buffer) (window-buffer current))
               (move-point (current-point) cursor)
               (mapc #'delete-buffer copies)
               (setf copies '()))
             (show (labelled)
               (put-back)
               (loop :for (window . values)
                       :in (loop :for (window) :in saved
                                 :collect (cons window (multiple-value-list
                                                        (make-copy window labelled))))
                     :do (push (first values) copies)
                         (apply #'show-buffer window values))
               (redraw-display)))
      (unwind-protect (funcall function #'show)
        (put-back)))))
