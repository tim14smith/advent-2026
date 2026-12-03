(ql:quickload "fset")
(in-package :fset2-user)

(defvar distances
  (map (#\r (map (#\r 6) (#\o 1) (#\y 2) (#\g 3) (#\b 4) (#\v 5)))
       (#\o (map (#\o 6) (#\y 1) (#\g 2) (#\b 3) (#\v 4) (#\r 5)))
       (#\y (map (#\y 6) (#\g 1) (#\b 2) (#\v 3) (#\r 4) (#\o 5)))
       (#\g (map (#\g 6) (#\b 1) (#\v 2) (#\r 3) (#\o 4) (#\y 5)))
       (#\b (map (#\b 6) (#\v 1) (#\r 2) (#\o 3) (#\y 4) (#\g 5)))
       (#\v (map (#\v 6) (#\r 1) (#\o 2) (#\y 3) (#\g 4) (#\b 5)))))

(defun load-instructions ()
  (let ((in (open "day2input.txt"))
        (s (empty-seq)))
    (labels ((inc-freq (id) (setf b (with b id)))) ;; Add id to multiset (bag)
      (loop for line = (read-line in nil)
            while line do (setq s (concat s line))))
    (close in)
    s))

;;(load-instructions)

(defun add-distance (acc el)
  (let ((distance (@ (@ distances
                        (@ acc :loc)) ;; Current location
                     el))) ;; Where to
    (map (:loc el) (:distance (+ (@ acc :distance) distance)))))

(defun get-distance (in)
  (@ (reduce #'add-distance
             in
             :initial-value (map (:loc #\r) (:distance 0)))
     :distance))

;; Test cases
(get-distance (seq ($ "roygbv")))
;; => 11, T, :DISTANCE
(get-distance (seq ($ "vbgyor")))
;; => 30, T, :DISTANCE
(get-distance (seq ($ "vvvvvv")))
;; => 35, T, :DISTANCE

(get-distance (load-instructions))
;; => 3665, T, :DISTANCE

(defvar instruction-bag (convert 'bag (load-instructions)))

(defun compare-cdr (a b)
  "Sort compare for decreasing order by second item"
  (> (cdr a) (cdr b)))

(defun -optimize-helper (acc b loc)
  (if (empty? b)
      acc
      (let* ((m (@ distances loc))
             (srtd (sort (convert 'seq m) #'compare-cdr))
             (done nil))
        (loop until done
              do (if (multiple-value-bind (_ present) (@ b (first (first srtd)))
                       present)
                     (setq done t) ;; It was in the bag
                     (setf srtd (less-first srtd)))) ;; We go to the next best option
        (let ((instruction (first (first srtd))))
          (-optimize-helper (with-last acc instruction)
                            (less b instruction)
                            instruction)))))

(defun optimize-instructions (in loc)
  (let ((b (convert 'bag in)))
    ;; Get the highest distance for this position which is in the bag,
    ;; remove 1 from bag, add it to new instructions, go to position,
    ;; repeat until bag empty
    (-optimize-helper (empty-seq) b loc)))

(optimize-instructions (seq ($ "vrvbvg")) #\r)
(get-distance (optimize-instructions (seq ($ "vrvbvg")) #\r))
;; => #"rvvvbg"
(optimize-instructions (seq ($ "groovyyoyo")) #\r)
;; => #"rvgyyyoooo"
(get-distance (optimize-instructions (seq ($ "groovyyoyo")) #\r))
;; => 55, T, :DISTANCE
(get-distance (optimize-instructions (seq ($ "roygbvroygbvroygbv")) #\r))
;; => 103, T, :DISTANCE

(get-distance (optimize-instructions (load-instructions) #\r))
;; => 6031, T, :DISTANCE
