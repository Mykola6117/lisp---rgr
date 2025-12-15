(defun compute-F ()
  (labels
      ((segment (start end f-prev rule)
         (if (> start end)
             '()
             (let* ((f-next (funcall rule f-prev start)))
               (cons f-next
                     (segment (1+ start) end f-next rule))))))
    (let* ((f1 1.0)
           ;; i = 2..9
           (first-segment
            (cons f1
                  (segment 2 9 f1
                           (lambda (f-prev i)
                             (+ (* 5 (sin f-prev))
                                (log i))))))
           ;; F10 = 1
           (f10 1.0)
           ;; i = 11..20
           (second-segment
            (cons f10
                  (segment 11 20 f10
                           (lambda (f-prev i)
                            (abs
                             (+ (log f-prev)
                                (* 3 (sin i))))))))
           (results (append first-segment second-segment)))
      (format t "Результати обчислень:~%")
      (loop for i from 1 to 20
            for f in results
            do (format t "F(~2d) = ~f~%" i f))
      results)))

  (defun test-compute-F ()
  (let* ((expected
          '(1.0
            2.1487212
            4.7816725
            3.2618165
            0.4897486
            1.8234389
            3.0135586
            3.4615934
            2.9199898
            1.0
            1.4325168
            0.8135661
            2.0234742
            1.7425795
            1.2161081
            1.0739212
            1.4635582
            1.1647379
            0.6101428
            1.1318223))
         (results (compute-F)))
    (every (lambda (x y) (< (abs (- x y)) 1e-4))
           results expected)))


 (test-compute-f)
