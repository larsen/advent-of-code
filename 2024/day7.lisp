(in-package #:advent-of-code)

(defun read-equations ()
  (loop for line in (read-input-file-as-lines "inputs/2024/day7")
       collect (register-groups-bind (result operands)
                    ("(\\d+): (.+)" line)
                  (list (parse-integer result)
                        (mapcar #'parse-integer (split " " operands))))))

(defun intersperse-ops (operands ops)
  (loop for (item . rest) on operands
        for o in (concatenate 'list ops '(1))
        if (null rest)
          collect item
        else collect item
             and collect o))

(defun intersperse-ops (operands ops)
  (loop for index from 1 by 2 below (length operands)
        for op in ops
        do (setf operands
                 (list
                  (subseq operands 0 (- index 1))
                  op
                  (nthcdr index operands)))
        finally (return operands)))

(defun calculate-equation (operations)
  (labels ((%calculate (acc operations)
             (if (emptyp operations)
                 acc
                 (ctypecase (car operations)
                   (integer (%calculate (car operations) (cdr operations)))
                   (symbol (%calculate (apply (symbol-function (car operations))
                                              (list acc (car (cdr operations))))
                                       (cddr operations)))))))
    (%calculate 0 operations)))

(defun check-equation (result operands)
  (block :main
    (labels ((%check-equation (result operands ops)
               (if (= (- (length operands) 1)
                      (length ops))
                   ;; Check the operations
                   (when (= (calculate-equation (intersperse-ops operands ops)) result)
                     (return-from :main T))
                   ;; Otherwise, we call recursively
                   (progn
                     (%check-equation result operands (concatenate 'list ops (list '+)))
                     (%check-equation result operands (concatenate 'list ops (list '*)))))))
      (%check-equation result operands '()))))

(defun aoc2024/day7/solution1 ()
  (loop for (result operands) in (read-equations)
        when (check-equation result operands)
          sum result))

(defun aoc2024/day7/solution2 ()
  )
