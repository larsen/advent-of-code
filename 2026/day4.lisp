(in-package #:advent-of-code)

(defun print-groups (gs)
  (dolist (g gs)
    (format t "~a~%" g)))

(defun verify-barcode-instructions (batches)
  ;; Pad the last element in batches, in case it is shorter
  (loop with batch-length = (length (first batches))
        with adjusted-batches = (mapcar (lambda (str)
                                          (format nil "~va" batch-length str))
                                        batches)
        for idx from 0 below batch-length
        ;; There can be only one non-* character
        always (<= (length (unique (remove-if (lambda (c) (or (char= c #\?)
                                                              (char= c #\Space)))
                                              (mapcar (lambda (str) (char str idx)) adjusted-batches)))) 1)))

(defun aoc2026/day4/solution1 ()
  (loop for barcode in (read-input-file-as-lines "inputs/2026/day4")
        sum (loop for l from 1 to (length barcode)
                  when (verify-barcode-instructions (serapeum:batches barcode l))
                    return l)))

(defun aoc2026/day4/solution2 ()
  (loop with barcode = (apply #'serapeum:concat (read-input-file-as-lines "inputs/2026/day4"))
        for l from 1 to (length barcode)
                  when (verify-barcode-instructions (serapeum:batches barcode l))
                    return l))
