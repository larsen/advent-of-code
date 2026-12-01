(in-package #:advent-of-code)

(defun read-dial-rotations ()
  (loop for l in (read-input-file-as-lines "inputs/2025/day1")
        collect (register-groups-bind (direction (#'parse-integer steps))
                    ("(.)(\\d+)" l)
                  (list (char direction 0) steps))))

(defun dial-apply-rotation (dial direction steps)
  (let* ((new-direction (+ dial (if (char= #\L direction)
                                    (* -1 steps)
                                    steps)))
         (new-direction-wrapped (mod new-direction 100)))
    (values new-direction-wrapped
            new-direction)))

(defun aoc2025/day1/solution1 ()
  (loop with rotations = (read-dial-rotations)
        with p = 50
        with password = 0
        for (direction steps) in rotations
        do (setf p (dial-apply-rotation p direction steps))
        when (= p 0)
          do (incf password)
        finally (return password)))

(defun step-left (p)
  (if (= p 0)
      99
      (- p 1)))

(defun step-right (p)
  (if (= p 99)
      0
      (+ p 1)))

(defun dial-apply-rotation2 (dial direction steps)
  (let ((counter 0))
    (loop repeat steps
          do (setq dial (if (char= #\L direction)
                            (step-left dial)
                            (step-right dial)))
             (when (= dial 0)
               (incf counter)))
    (values dial counter)))

(defun aoc2025/day1/solution2 ()
  (loop with rotations = (read-dial-rotations)
        with p = 50
        with password = 0
        for (direction steps) in rotations
        do (multiple-value-bind (new-direction
                                 counter)
               (dial-apply-rotation2 p direction steps)
             (setf p new-direction)
             (incf password counter))
        finally (return password)))
