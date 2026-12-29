(in-package :lem-avy)

(defvar *keys* "asdfghjkl"
  "The letters used in the labels, easiest to reach first.")

(defun make-labels (count &optional (keys *keys*))
  "COUNT different labels, shortest first. No label is the start of another."
  (let ((queue (list "")) (length 1))
    ;; replace the shortest label with its children until there are enough
    (loop :while (or (equal (first queue) "") (< length count))
          :for prefix := (pop queue)
          :do (setf queue (append queue
                                  (map 'list (lambda (key) (format nil "~A~C" prefix key)) keys)))
              (incf length (1- (length keys))))
    (subseq queue 0 count)))

(defun narrow-labels (labelled key)
  "Of LABELLED, a list of (label . target), what is left after typing KEY."
  (loop :for (label . target) :in labelled
        :when (and (plusp (length label)) (char= key (char label 0)))
        :collect (cons (subseq label 1) target)))
