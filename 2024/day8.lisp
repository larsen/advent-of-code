(in-package #:advent-of-code)

(defun get-antennas-from-grid (grid)
  (let* ((size (array-dimensions grid))
         (size-x (first size))
         (size-y (second size)))
    (loop with antennas = (make-hash-table)
          for x from 0 below size-x
          do (loop for y from 0 below size-y
                   for c = (aref grid x y)
                   do (when (not (char= #\. c))
                        (push (v! x y)
                              (gethash c antennas '()))))
          finally (return antennas))))

#+sbcl
(sb-ext:define-hash-table-test v:= (lambda (x) x))

(defun printable-v (v)
  (format nil "~a" v))

(defun aoc2024/day8/solution1 ()
  (let* ((grid (read-grid "inputs/2024/day8"))
         (antennas-by-frequency (get-antennas-from-grid grid)))
    (length
     (unique
      (mapcar #'printable-v
              (loop for antennas being the hash-values of antennas-by-frequency
                    append (loop for (a b) in (pairs antennas)
                                 for antinode-1 = (v:+ a (v:* (v:- b a) 2))
                                 for antinode-2 = (v:+ b (v:* (v:- a b) 2))
                                 when (array-in-bounds-p grid
                                                         (floor (v:x antinode-1))
                                                         (floor (v:y antinode-1)))
                                   collect antinode-1
                                 when (array-in-bounds-p grid
                                                         (floor (v:x antinode-2))
                                                         (floor (v:y antinode-2)))
                                   collect antinode-2)))
      :test #'equal))))

(defun aoc2024/day8/solution2 ()
  )
