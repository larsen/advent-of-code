(in-package #:advent-of-code/test)

(define-test aoc2026)

(define-test aoc2026/day1 :parent aoc2026
  (is = 114404778 (advent-of-code:aoc2026/day1/solution1))
  (is = 301848182 (advent-of-code:aoc2026/day1/solution2)))

(define-test aoc2026/day2 :parent aoc2026
  (is = 3475 (advent-of-code:aoc2026/day2/solution1))
  (is = 5677 (advent-of-code:aoc2026/day2/solution2)))

(define-test aoc2026/day4 :parent aoc2026
  (is = 7823 (advent-of-code:aoc2026/day4/solution1))
  (is = 1803 (advent-of-code:aoc2026/day4/solution2)))

(define-test aoc2026/day5 :parent aoc2026
  (is = 23672 (advent-of-code:aoc2026/day5/solution1)))

(define-test aoc2026/day7 :parent aoc2026
  (is string= "17179,18476" (advent-of-code:aoc2026/day7/solution1)))

(define-test aoc2026/day8 :parent aoc2026
  (is string= "sjgdckfjgdpsdcsj" (advent-of-code:aoc2026/day8/solution1)))
