(in-package #:advent-of-code)

(defun read-crab-decks ()
  (let ((raw (read-input-file-as-lines "inputs/2020/day22")))
    (destructuring-bind (raw-p1 raw-p2)
        (split-sequence "" raw :test 'equal)
      (values (mapcar #'parse-integer (cdr raw-p1))
              (mapcar #'parse-integer (cdr raw-p2))))))

(defun aoc2020/day22/solution1 ()
  (multiple-value-bind (p1-deck p2-deck)
      (read-crab-decks)
    (loop until (or (= 0 (length p1-deck))
                    (= 0 (length p2-deck)))
          for (c1 . p1-deck-rest) = p1-deck
          for (c2 . p2-deck-rest) = p2-deck
          do (if (> c1 c2)
                 (progn
                   (setf p1-deck (concatenate 'list p1-deck-rest (list c1 c2)))
                   (setf p2-deck p2-deck-rest))
                 (progn
                   (setf p2-deck (concatenate 'list p2-deck-rest (list c2 c1)))
                   (setf p1-deck p1-deck-rest)))
          finally (return (loop for c in (reverse (or p1-deck p2-deck))
                                for mul from 1
                                summing (* c mul))))))

(defun aoc2020/day22/solution2 ()
  )
