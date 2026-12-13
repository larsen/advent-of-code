(in-package #:advent-of-code)

(defun robot-roygbv-distance (pos target)
  (case pos
    (#\r (case target (#\r 6) (#\o 1) (#\y 2) (#\g 3) (#\b 4) (#\v 5)))
    (#\o (case target (#\r 5) (#\o 6) (#\y 1) (#\g 2) (#\b 3) (#\v 4)))
    (#\y (case target (#\r 4) (#\o 5) (#\y 6) (#\g 1) (#\b 2) (#\v 3)))
    (#\g (case target (#\r 3) (#\o 4) (#\y 5) (#\g 6) (#\b 1) (#\v 2)))
    (#\b (case target (#\r 2) (#\o 3) (#\y 4) (#\g 5) (#\b 6) (#\v 1)))
    (#\v (case target (#\r 1) (#\o 2) (#\y 3) (#\g 4) (#\b 5) (#\v 6)))))

(defun aoc2026/day2/solution1 ()
  (let* ((program (read-input-file "inputs/2026/day2"))
         (program-as-list (coerce program 'list)))
    (loop for (pos . target) in (zip #'cons (cons #\r program-as-list)
                                     program-as-list)
          sum (robot-roygbv-distance pos target))))

;; (defun remove-an-occurrence-of (elem lst)
;;   (cond
;;     ((null lst) NIL)
;;     ((equal elem (car lst)) (cdr lst))
;;     (t (cons (car lst) (remove-an-occurrence-of elem (cdr lst))))))

(defun aoc2026/day2/solution2 ()
  ;; Since we can pick the instruction we want,
  ;; it is sufficient to cound how many instruction we have of a certain type,
  ;; and multiply the fixed value for each quantity
  ;; We start on R so the value of R is 6,
  ;; from R, the max value is V, so we cound again 5 + ((#V - 1) * 6), and so on (R V B G Y O)
  (let* ((program (read-input-file "inputs/2026/day2"))
         (program-as-list (coerce program 'list)))
    (+ (* 6 (count #\r program-as-list))
       (+ 5 (* 6 (- (count #\v program-as-list) 1)))
       (+ 5 (* 6 (- (count #\b program-as-list) 1)))
       (+ 5 (* 6 (- (count #\g program-as-list) 1)))
       (+ 5 (* 6 (- (count #\y program-as-list) 1)))
       (+ 5 (* 6 (- (count #\o program-as-list) 1))))))
