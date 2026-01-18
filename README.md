<p align="center"><b>МОНУ НТУУ КПІ ім. Ігоря Сікорського ФПМ СПіСКС</b></p>
<p align="center">
<b>Звіт з лабораторної роботи 4</b><br/>
"Функції вищого порядку та замикання"<br/>
дисципліни "Вступ до функціонального програмування"
</p>
<p align="right"><b>Студент(-ка)</b>: Міндер Вадим Юрійович КВ-22</p>
<p align="right"><b>Рік</b>: 2026</p>

## Загальне завдання

1. Переписати функціональну реалізацію алгоритму сортування з лабораторної
роботи 3 з такими змінами:

   -використати функції вищого порядку для роботи з послідовностями (де/якщо
це доречно, в разі, якщо функції вищого порядку не були використані при
реалізації л.р. No3);

   -додати до інтерфейсу функції (та використання в реалізації) два ключових
параметра: key та test , що працюють аналогічно до того, як працюють
параметри з такими назвами в функціях, що працюють з послідовностями (р.
12). При цьому key має виконатись мінімальну кількість разів.

2. Реалізувати функцію, що створює замикання, яке працює згідно із завданням за
варіантом (див. п 4.1.2). Використання псевдофункцій не забороняється, але, за
можливості, має бути зменшене до необхідного мінімуму.
## Варіант першої частини <16>
Алгоритм сортування вибором за незменшенням.

## Лістинг реалізації першої частини завдання
```lisp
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
```
### Тестові набори та утиліти першої частини
```lisp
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

```
### Тестування першої частини
```lisp
* (test-selection-sort-hof)
passed numbers
passed reverse
passed key test
NIL
```
## Варіант другої частини <16>
Написати функцію add-next-reducer , яка має один ключовий параметр — функцію
transform . add-next-reducer має повернути функцію, яка при застосуванні в якості
першого аргументу reduce робить наступне: кожен елемент списку-аргументу reduce
перетворюється на точкову пару, де в комірці CAR знаходиться значення поточного
елемента, а в комірці CDR знаходиться значення наступного елемента списку (тобто
того, що знаходиться "справа"). Якщо функція transform передана, тоді значення
поточного і наступного елементів, що потраплять у результат, мають бути змінені згідно

transform . Обмеження, які накладаються на використання функції-результату add-
next-reducer при передачі у reduce визначаються розробником (тобто, наприклад,

необхідно чітко визначити, якими мають бути значення ключових параметрів функції
reduce from-end та initial-value ). transform має виконатись мінімальну кількість
разів.
```lisp
CL-USER> (reduce (add-next-reducer)

'(1 2 3)
:from-end ...
:initial-value ...)

((1 . 2) (2 . 3) (3 . NIL))
CL-USER> (reduce (add-next-reducer :transform #'1+)

'(1 2 3)
:from-end ...
:initial-value ...)

((2 . 3) (3 . 4) (4 . NIL))
```
## Лістинг реалізації другої частини завдання
```lisp
(defun add-next-reducer (&key transform)
  (let ((next nil))
    (lambda (current acc)
      (let* ((cur-val (if transform
                          (funcall transform current)
                          current))
             (pair (cons cur-val next)))
        (setf next cur-val)
        (cons pair acc)))))
```
### Тестові набори та утиліти другої частини
```lisp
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
```
### Тестування другої частини
```lisp
* (test-add-next-reducer)
((1 . 2) (2 . 3) (3))
((2 . 3) (3 . 4) (4))
NIL
```