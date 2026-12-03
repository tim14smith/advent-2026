(ql:quickload "fset")
(ql:quickload "str")
(defpackage :day3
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
(in-package :day3)
(require "str")

(defun create-input-matrix ()
  (let ((in (open "day3input.txt"))
        (s (empty-seq)))
    (loop for line = (read-line in nil)
          while line do (setf s (with-last s (seq ($ line)))))
    (close in)
    s))

(defun to-seq (s)
  (seq ($ s)))

(defun to-matrix (s)
  (to-seq (mapcar #'to-seq (str:lines s))))

;; (create-input-matrix)

(defun is-tree? (matrix i j)
  (eq (@ (@ matrix i) j) #\#))

(defun is-square? (matrix i j sqedgesize rotation)
  (let ((matrix-edge (- (size matrix) 1)))
    (when (and (>= (- (+ j sqedgesize) rotation) 0)
               (>= (- (+ i sqedgesize) rotation) 0)
               (<= (+ i rotation) matrix-edge)
               (<= (+ j rotation) matrix-edge))
      (and (is-tree? matrix i (+ j rotation))
           (is-tree? matrix (+ i rotation) (+ j sqedgesize))
           (is-tree? matrix (- (+ i sqedgesize) rotation) j)
           (is-tree? matrix (+ i sqedgesize) (- (+ j sqedgesize) rotation))))))

(defun num-squares (matrix)
  (let ((matrix-size (size matrix))
        (matrix-edge (- (size matrix) 1))
        (res 0)
        (locs (empty-seq)))
    (loop for i from 0 to matrix-edge do
      (loop for j from 0 to matrix-edge do
        (loop for sqedgesize from 1 to (min (- matrix-size i 1) (- matrix-size j 1)) do
          (loop for rotation from 0 to (- sqedgesize 1) do
            (when (is-square? matrix i j sqedgesize rotation)
              (setq res (+ 1 res))
              (setf locs (with-last locs (list i j sqedgesize rotation))))))))
    (values res locs)))

(num-squares (create-input-matrix))

(defun num-squares-s (s)
  (num-squares (to-matrix s)))

;; (num-squares-s "#...#
;; .....
;; .....
;; .....
;; #...#")

;; (num-squares-s ".#..#
;; .....
;; .....
;; .#..#
;; .....")

;; (num-squares-s ".....
;; .....
;; .##..
;; .##..
;; .....")

;; (num-squares-s "#.###
;; .##.#
;; ##.##
;; .#.#.
;; .##.#")

;; (num-squares-s "#####
;; #####
;; #####
;; #####
;; #####")

;; (num-squares-s "#.###
;; .##.#
;; ##.##
;; .#.#.
;; .##.#")

;; (num-squares-s "#######
;; #######
;; #######
;; #######
;; #######
;; #######
;; #######")

;; (num-squares-s "..#..
;; .....
;; #...#
;; .....
;; ..#..")

;; (num-squares-s "#...#
;; .....
;; .....
;; .....
;; #...#")

;; (defun tree-locs (matrix)
;;   (let ((matrix-edge (- (size matrix) 1)))
;;     (loop for i from 0 to matrix-edge
;;           collect (loop for j from 0 to matrix-edge
;;                         collect (when (is-tree? matrix i j)
;;                                   (list i j))))))

;; (tree-locs (to-matrix "#...#
;; .....
;; .....
;; .....
;; #...#"))
;; ;; 0,0 0,4 4,0 4,4
;; ;; => (((0 0) NIL NIL NIL (0 4)) (NIL NIL NIL NIL NIL) (NIL NIL NIL NIL NIL)
;; ;; (NIL NIL NIL NIL NIL) ((4 0) NIL NIL NIL (4 4)))

;; (tree-locs (to-matrix ".#...
;; ....#
;; .....
;; #....
;; ...#."))
;; ;; 0,1 1,4 3,0 4,3
;; ;; => ((NIL (0 1) NIL NIL NIL) (NIL NIL NIL NIL (1 4)) (NIL NIL NIL NIL NIL)
;; ;; ((3 0) NIL NIL NIL NIL) (NIL NIL NIL (4 3) NIL))

;; (num-squares-s ".#...
;; ....#
;; .....
;; #....
;; ...#.")

;; (num-squares-s "..#..
;; .....
;; #...#
;; .....
;; ..#..")
