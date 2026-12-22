(in-package #:advent-of-code)

(defun read-microwave-buttons ()
  (split #\Space (chomp (read-input-file "inputs/2026/day5"))))

(defun process-microwave-button-sequence (button-sequence)
  (loop with value = 0
        for button in button-sequence
        do
           ;; [A]: When pressed, appends A to the displayed value
           (do-register-groups (digit)
               ("\\[(\\d)\\]" button)
             (setq value (+ (* value 10) (parse-integer digit))))
           ;; [*A]: When pressed, multiplies the displayed value by A
           (do-register-groups (digit)
               ("\\[\\*(\\d)\\]" button)
             (setq value (* value (parse-integer digit))))
           ;; [/A]: When pressed, divides the displayed value by A, rounded down
           (do-register-groups (digit)
               ("\\[\\/(\\d)\\]" button)
             (setq value (floor value (parse-integer digit))))
           ;; [A->B]: When pressed, replaces all instances of A in the displayed value with B
           (do-register-groups (from-digit to-digit)
               ("\\[(\\d)->(\\d)\\]" button)
             (setq value (parse-integer
                          (substitute (char to-digit 0)
                                      (char from-digit 0)
                                      (format nil "~d" value)))))
           ;; [oct]: When pressed, replaces the displayed value with
           ;; the digits of its octal representation
           (do-register-groups (_)
               ("\\[(oct)\\]" button)
             (declare (ignore _))
             (setq value (parse-integer (format nil "~o" value))))
           ;; [bksp]: When pressed, removes the rightmost digit of the displayed value
           (do-register-groups (_)
               ("\\[(bksp)\\]" button)
             (declare (ignore _))
             (setq value (or (parse-integer (chop (format nil "~d" value)) :junk-allowed T)
                             0)))
        finally (return value)))

(defun )

(defun aoc2026/day5/solution1 ()
  (sum  (unique (loop for len from 1 to 3
                      append (mapcar
                              (lambda (bs)
                                ;; (format T "~a ~a~%" bs (process-microwave-button-sequence bs))
                                (process-microwave-button-sequence bs))
                              (extractions (read-microwave-buttons) len))))))

(defun aoc2026/day5/solution2 ()
  )
