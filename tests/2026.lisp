(in-package #:advent-of-code/test)

(define-test aoc2026)

(define-test aoc2026/day1 :parent aoc2026
  (is = 114404778 (advent-of-code:aoc2026/day1/solution1))
  (is = 301848182 (advent-of-code:aoc2026/day1/solution2)))
