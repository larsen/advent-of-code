(in-package #:advent-of-code)

(defvar +aoc2016/day16/input+ "01000100010010111")

(defun dragon-checksum (digits)
  (labels ((checksum-step (digits)
             (loop for (a b) in (partition digits 2)
                   collect (if (char= a b) #\1 #\0))))
    (loop for res = digits then (checksum-step res)
          until (oddp (length res))
          finally (return res))))

(defun flip (digits)
  (loop for d in digits
        collect (if (char= #\0 d) #\1 #\0)))

(defun dragon-process (digits)
  (let* ((reversed (reverse digits))
         (flipped (flip reversed)))
    (concatenate 'list digits (list #\0) flipped)))

(defun aoc2016/day16/solution1 ()
  (loop with input = (coerce +aoc2016/day16/input+ 'list)
        for result = input then (dragon-process result)
        until (>= (length result) 272)
        finally (return (coerce (dragon-checksum
                                 (subseq result 0 272))
                                'string))))

(defun dragon-checksum-fast (digits)
  (let ((vdigits (coerce digits 'vector)))
    (labels ((checksum-step (vdigits)
               (coerce (loop for idx from 0 below (length vdigits) by 2
                             for a = (aref vdigits idx)
                             for b = (aref vdigits (+ 1 idx))
                             collect (if (char= a b) #\1 #\0))
                       'vector)))
      (loop for res = vdigits then (checksum-step res)
            until (oddp (length res))
            finally (return (coerce res 'list))))))

(defun aoc2016/day16/solution2 ()
  (loop with input = (coerce +aoc2016/day16/input+ 'list)
        for result = input then (dragon-process result)
        until (>= (length result) 35651584)
        finally (return (coerce (dragon-checksum-fast
                                 (subseq result 0 35651584))
                                'string))))
