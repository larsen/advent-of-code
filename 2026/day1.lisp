(in-package #:advent-of-code)

(defun read-container-ids ()
  (mapcar #'parse-integer (read-input-file-as-lines "inputs/2026/day1")))

(defun aoc2026/day1/solution1 ()
  (let ((grouped (serapeum:runs (sort (read-container-ids) #'>))))
    (reduce #'* (mapcar #'first (serapeum:take 3 (sort grouped #'> :key #'length))))))

(defun aoc2026/day1/solution2 ()
  (let ((grouped (serapeum:runs (sort (read-container-ids) #'>))))
    (reduce #'* (mapcar #'first (serapeum:take 3 (sort grouped #'< :key #'length))))))
