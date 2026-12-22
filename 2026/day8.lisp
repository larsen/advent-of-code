(in-package #:advent-of-code)

(defun read-seed-parameters ()
  (let ((lines (read-input-file-as-lines "inputs/2026/day8")))
    (loop for l in lines
          collect (second (split ": " l)))))

(defun expand-seed (seed n)
  (concatenate 'string seed (reverse (subseq seed (- n 1) (+ n (- n 1))))))

(defun aoc2026/day8/solution1 ()
  (destructuring-bind (seed password-start-raw password-length-raw)
      (read-seed-parameters)
    (loop with res = seed
          with password-start = (parse-integer password-start-raw)
          with password-length = (parse-integer password-length-raw)
          for n from 1
          do (setq res (expand-seed res n))
          until (>= (length res) (+ password-start password-length))
          finally (return (subseq res
                                  (- password-start 1)
                                  (+ password-length                                   (- password-start 1)))))))

(defun aoc2026/day8/solution2 ()
  )
