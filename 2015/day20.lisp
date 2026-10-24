(in-package #:advent-of-code)

(defun aoc2015/day20/solution1 ()
  (loop for n from 1 below 1000000
        for presents-count = (* 10 (apply #'+ (divisors n)))
        when (> presents-count 36000000)
          return n))
