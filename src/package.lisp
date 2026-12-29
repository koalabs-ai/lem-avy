(uiop:define-package :lem-avy
  (:use :cl :lem)
  (:documentation "Jump to any visible text: every match gets letters, type them to go there.")
  (:export
   ;; options
   #:*keys* #:*timeout* #:*all-windows* #:*case-fold* #:*jump-if-single*
   #:label-attribute #:background-attribute #:match-attribute
   ;; commands
   #:avy-goto-char #:avy-goto-char-2 #:avy-goto-char-timer
   #:avy-goto-word-0 #:avy-goto-word-1 #:avy-goto-line #:avy-back))
