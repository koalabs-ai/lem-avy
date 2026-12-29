;;;; An example of ~/.config/lem/init.lisp with lem-avy.
;;;; Copy what you like: everything after the installation is optional.

(in-package :lem-user)

;;; Install: use ONE of these two.

;; Lem 2.3.0, after: git clone https://github.com/koalabs-ai/lem-avy ~/.config/lem/lem-avy
(asdf:load-asd (merge-pathnames "lem-avy/lem-avy.asd" (lem-home)))
(asdf:load-system :lem-avy)

;; The development version of Lem downloads it by itself:
;; (lem-extension-manager:lem-use-package "lem-avy"
;;   :source (:type :git :url "https://github.com/koalabs-ai/lem-avy"))

;;; Keys, the usual ones of avy. In Lem, M-g is goto-line; here it becomes a prefix.

(undefine-key *global-keymap* "M-g")
(define-key *global-keymap* "M-g g" 'lem-core/commands/move:goto-line)
(define-key *global-keymap* "M-g c" 'lem-avy:avy-goto-char-timer)
(define-key *global-keymap* "M-g w" 'lem-avy:avy-goto-word-1)
(define-key *global-keymap* "M-g l" 'lem-avy:avy-goto-line)
(define-key *global-keymap* "M-g b" 'lem-avy:avy-back)

;;; Behavior

(setf lem-avy:*timeout* 0.35)        ; shorter pause after the text
;; (setf lem-avy:*all-windows* nil)  ; only the current window
;; (setf lem-avy:*jump-if-single* nil)

;; Letters under the fingers of a Dvorak keyboard:
;; (setf lem-avy:*keys* "aoeuhtns")

;;; Colors

(set-attribute 'lem-avy:label-attribute :foreground "white" :background "#1f5fbf" :bold t)
