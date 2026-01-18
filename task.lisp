(defun selection-sort-hof (lst &key (key #'identity) (test #'<))
  (labels
      ((decorate (l)
         (mapcar (lambda (x) (cons (funcall key x) x)) l))

       (undecorate (l)
         (mapcar #'cdr l))

       (select-sort (l)
         (if (null l)
             nil
             (let* ((min-pair
                     (reduce (lambda (a b)
                               (if (funcall test (car a) (car b)) a b))
                             l))
                    (rest (remove min-pair l :count 1)))
               (cons min-pair (select-sort rest))))))
    (undecorate (select-sort (decorate lst)))))

(defun check-sort-hof (name input expected &rest args)
  (format t "~:[FAILED~;passed~] ~a~%"
          (equal (apply #'selection-sort-hof input args) expected)
          name))

(defun test-selection-sort-hof ()
  (check-sort-hof "numbers" '(3 1 2) '(1 2 3))
  (check-sort-hof "reverse" '(3 1 2) '(3 2 1) :test #'>)
  (check-sort-hof "key test"
                  '((a . 3) (b . 1) (c . 2))
                  '((b . 1) (c . 2) (a . 3))
                  :key #'cdr))

(defun add-next-reducer (&key transform)
  (let ((next nil))
    (lambda (current acc)
      (let* ((cur-val (if transform
                          (funcall transform current)
                          current))
             (pair (cons cur-val next)))
        (setf next cur-val)
        (cons pair acc)))))

(defun test-add-next-reducer ()
  (format t "~a~%"
          (reduce (add-next-reducer)
                  '(1 2 3)
                  :from-end t
                  :initial-value nil))

  (format t "~a~%"
          (reduce (add-next-reducer :transform #'1+)
                  '(1 2 3)
                  :from-end t
                  :initial-value nil)))
