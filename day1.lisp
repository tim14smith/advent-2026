(ql:quickload "fset")
(defpackage :day1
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
(in-package :day1)

;; Use fset's provided user package for easy import magic
;;(in-package :fset2-user)

(defun create-input-bag ()
  (let ((in (open "day1input.txt"))
        (b (empty-bag)))
    (labels ((inc-freq (id) (setf b (with b id)))) ;; Add id to multiset (bag)
      (loop for line = (read-line in nil)
            while line do (inc-freq line)))
    (close in)
    b))

(defvar thebag (create-input-bag))

(defun compare-second (a b)
  "Sort compare for decreasing order by second item"
  (> (second a) (second b)))
;; (sort '(("101" 4) ("102" 5)) #'compare-second)
;; => (("102" 5) ("101" 4))

(defun ans (out)
  "Get the answer to puzzle, multiply the IDs (top 3, bottom 3) as integers"
  (labels ((mul-parse-first (v a) (* (parse-integer (first a)) v)))
    (reduce #'mul-parse-first out :initial-value 1)))

(defun top-3-r (a el mul)
  "Get top 3 pairs (el mul) by multiplicity, a = accumulator for reduce"
  (if (= (length a) 3)
      (butlast (sort (cons (list el mul) a) #'compare-second)) ;; Drop worst item
      (sort (cons (list el mul) a) #'compare-second))) ;; Add new item in right place, can actually skip sort here

(defun bottom-3-r (a el mul)
  "Same as top-3-r but for bottom 3"
  (if (= (length a) 3)
      (butlast (sort (cons (list el mul) a) (complement #'compare-second)))
      (sort (cons (list el mul) a) (complement #'compare-second))))
;; You can see the structural duplication here between top-3-r and bottom-3-r; I was lazy.

(defun get-answers ()
  (let* ((top3 (reduce #'top-3-r thebag :initial-value '() :pairs? t))
         (top3ans (ans top3))
         (bottom3 (reduce #'bottom-3-r thebag :initial-value '() :pairs? t))
         (bottom3ans (ans bottom3)))
    (format t "top3 ~S~% top3ans ~A~% bottom3 ~S~% bottom3ans ~A~%" top3 top3ans bottom3 bottom3ans)))

(get-answers)
;;  top3 (("590" 7) ("655" 6) ("535" 6))
;;  top3ans 206750750
;;  bottom3 (("424" 1) ("409" 1) ("145" 2))
;;  bottom3ans 25145320
