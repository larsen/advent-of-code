(in-package #:advent-of-code)

(defun read-rogue-traps ()
  (read-input-file "inputs/2016/day18"))

(defun process-traps-row (traps-row)
  (let ((extended (format nil ".~a." traps-row)))
    (coerce (loop for idx from 1 to (length traps-row)
                  ;; LCR stands for left-center-right,
                  ;; as in the problem description
                  for lcr = (subseq extended (- idx 1) (+ idx 2))
                  collect (if (or (string= lcr "^^.")
                                  (string= lcr ".^^")
                                  (string= lcr "^..")
                                  (string= lcr "..^"))
                              #\^
                              #\.))
            'string)))

(defun count-safe-tiles (traps-row)
  (count #\. traps-row))

(defun aoc2016/day18/solution1 ()
  (loop for row = (read-rogue-traps)
          then (process-traps-row row)
        repeat 40
        sum (count-safe-tiles row)))

(defun aoc2016/day18/solution2 ()
  (loop for row = (read-rogue-traps)
          then (process-traps-row row)
        repeat 400000
        sum (count-safe-tiles row))  )
