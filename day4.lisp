(ql:quickload "fset")
(ql:quickload "str")
(defpackage :day4
  (:use :cl :fset2
        :misc-extensions.gmap :misc-extensions.mvlet)  ; explained in next section
  (:shadowing-import-from :fset2
                          ;; Shadowed type/constructor names
                          #:set #:map
                          ;; Shadowed set operations
                          #:union #:intersection #:set-difference #:complement
                          ;; Shadowed sequence operations
                          #:first #:last #:subseq #:reverse #:sort #:stable-sort
                          #:reduce
                          #:find #:find-if #:find-if-not
                          #:count #:count-if #:count-if-not
                          #:position #:position-if #:position-if-not
                          #:remove #:remove-if #:remove-if-not
                          #:substitute #:substitute-if #:substitute-if-not
                          #:some #:every #:notany #:notevery
                          #:search #:mismatch))
(in-package :day4)
(require "str")

(defun create-input-seq ()
  (let ((in (open "day4input.txt"))
        (s (empty-seq)))
    (loop for line = (read-line in nil)
          while line do (setf s (with-last s (seq ($ line)))))
    (close in)
    s))
;; (create-input-seq)

(defun create-single-seq ()
  (reduce #'concat (create-input-seq)))
;;(create-single-seq)

(defun bind (curr instr)
  "If curr is bindable based on prior instructions, returns non-nil"
  (cond ((eq curr #\?) instr) ;; if current is ? accept any
        ((eq curr instr) instr) ;; if current is same as instr keep
        ((and (eq instr #\?) curr) curr) ;; if instr is ?, keep curr
        (t nil) ;; otherwise, we are unbound
        ))

(bind #\? #\r) ;; r
(bind #\? #\g) ;; g
(bind #\g #\g) ;; g
(bind #\g #\r) ;; nil
(bind #\o #\?) ;; o

(defun num-printer-instructions (barcode)
  (let ((num-instrs 1)
        (done nil))
    (loop for i from 1 to (size barcode) until done ;; i = number of instructions needed so far
          collect
          (progn
            (setq num-instrs i)
            ;; When all offsets are bindable, break early
            (when (every #'identity
                         (loop for offset from 0 to i
                               collect (reduce #'bind
                                               (loop for x from offset to (- (size barcode) 1) by i collect (@ barcode x))
                                               :initial-value #\?)))
              (setq done t))))
    num-instrs))

(num-printer-instructions (seq ($ "???")))
;; => 1 (1 bit, #x1, #o1, #b1)
(num-printer-instructions (seq ($ "o??v???y")))
;; => 5 (3 bits, #x5, #o5, #b101)
(num-printer-instructions (seq ($ "??bg?v??")))
;; => 4 (3 bits, #x4, #o4, #b100)
(num-printer-instructions (seq ($ "??b?????")))
;; => 1 (1 bit, #x1, #o1, #b1)

(reduce #'+
        (gmap (:result seq) #'num-printer-instructions (:arg seq (create-input-seq))))
;; => 8027 (13 bits, #x1F5B)

(num-printer-instructions (create-single-seq))
;; => 1696 (11 bits, #x6A0)

;;(num-printer-instructions (seq ($ "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r")))
